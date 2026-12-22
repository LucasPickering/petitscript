//! Runtime values

mod array;
#[cfg(feature = "buffer")]
mod buffer;
pub(crate) mod function;
mod json;
mod macros;
mod number;
mod object;
mod promise;
mod string;

pub use array::Array;
#[cfg(feature = "buffer")]
pub use buffer::Buffer;
pub use function::{FromPetitArgs, Function, IntoPetitResult};
pub use number::Number;
pub use object::Object;
pub use promise::Promise;
pub use string::PetitString;

use crate::{
    error::{RuntimeErrorKind, ValueError},
    util::{
        assert_send_sync,
        indent::{DisplayIndent, Indenter, impl_display},
    },
    value::macros::{
        impl_value_conversions, impl_value_from, impl_value_numeric_binary_op,
    },
};
use indexmap::IndexMap;
use std::{
    borrow::Cow,
    cmp::Ordering,
    fmt::{self, Display},
    ops::{Add, Div, Mul, Neg, Not, Rem, Sub},
    path::PathBuf,
    sync::Arc,
};

/// Any PetitScript value
///
/// Values are reference-counted, which means they are immutable and can be
/// cheaply cloned and shared.
#[derive(Clone, Debug, Default, PartialEq)]
#[non_exhaustive]
pub enum Value {
    /// The empty value
    ///
    /// Use this in most cases where an empty value is needed. This value
    /// serializes as `None`.
    Null,
    /// The *other* empty value
    ///
    /// While PetitScript removes a lot of the thorns and oddities of
    /// JavaScript, `undefined` remains. Its prevalence in the semantics of
    /// the language make it too hard to avoid.
    ///
    /// Unlike `null`, `undefined` is not representable in JSON. It will be
    /// converted to `null`. With `serde` this value serializes as the unit
    /// value `()`.
    #[default]
    Undefined,
    /// `true` or `false`
    Boolean(bool),
    /// A float or integer
    Number(Number),
    /// A string of UTF-8 characters
    String(PetitString),
    /// An ordered list: `[1, "a", false]`
    Array(Array),
    /// An ordered key-value mapping: `{ a: 1, b: false }`
    ///
    /// Object keys must be strings.
    Object(Object),
    /// A callable procedure
    Function(Function),
    /// A deferred computation
    ///
    /// See [`Promise`].
    Promise(Promise),
    /// An immutable byte buffer
    #[cfg(feature = "buffer")]
    Buffer(Buffer),
}

assert_send_sync!(Value);
#[cfg(test)]
// Value is used a LOT, so changes to its size should be intentional
static_assertions::assert_eq_size!(Value, [u8; 16]);

impl Value {
    /// Build a new array from an iterator of elements
    ///
    /// ```
    /// # use petitscript::value::{Array, Value};
    /// assert_eq!(
    ///     Value::array([1, 2]),
    ///     Value::Array(Array::new().push(1).push(2))
    /// );
    /// ```
    pub fn array(elements: impl IntoIterator<Item = impl Into<Value>>) -> Self {
        Self::Array(elements.into_iter().map(Into::into).collect())
    }

    /// Build an object from an iterator of properties
    ///
    /// ```
    /// # use petitscript::value::{Object, Value};
    /// assert_eq!(
    ///     Value::object([("a", 1), ("b", 2)]),
    ///     Value::Object(Object::new().insert("a", 1).insert("b", 2))
    /// );
    /// ```
    pub fn object(
        properties: impl IntoIterator<Item = (impl Into<String>, impl Into<Value>)>,
    ) -> Self {
        Self::Object(
            properties
                .into_iter()
                .map(|(k, v)| (k.into(), v.into()))
                .collect(),
        )
    }

    /// Create a new byte buffer
    #[cfg(feature = "buffer")]
    pub fn buffer(bytes: impl Into<bytes::Bytes>) -> Self {
        Self::Buffer(Buffer::from(bytes.into()))
    }

    /// Is this value [`Value::Null`] or [`Value::Undefined`]?
    pub fn is_nullish(&self) -> bool {
        matches!(self, Value::Null | Value::Undefined)
    }

    /// Coerce this value to a boolean
    ///
    /// Values are coerced as follows:
    /// - `undefined` and `null` => `false`
    /// - Boolean `b` => `b`
    /// - Number `n` => `n != 0 && n != NaN`
    /// - String `s` => `s != ""`
    /// - Array, object, function, or buffer => `true`
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Boolean#boolean_coercion>
    pub fn to_bool(&self) -> bool {
        match self {
            Self::Undefined | Self::Null => false,
            Self::Boolean(b) => *b,
            Self::Number(number) => number.to_bool(),
            Self::String(s) => !s.is_empty(),
            Self::Array(_)
            | Self::Object(_)
            | Self::Function(_)
            | Self::Promise(_) => true,
            #[cfg(feature = "buffer")]
            Self::Buffer(_) => true,
        }
    }

    /// Coerce this value to a number
    ///
    /// Rules are as follows:
    /// - `undefined` => `NaN`
    /// - `null` => `0`
    /// - `false` => `0`
    /// - `true` => `1`
    /// - Number `n` => `n`
    /// - String `s` => Parse `s` as a number, `NaN` if parsing fails
    /// - Array, object, function, or buffer => `NaN`
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Number#number_coercion>
    pub fn to_number(&self) -> Option<Number> {
        match self {
            Self::Undefined => Some(Number::NAN),
            Self::Null => Some(0.into()),
            Self::Boolean(false) => Some(0.into()),
            Self::Boolean(true) => Some(1.into()),
            Self::Number(number) => Some(*number),
            Self::String(s) => s.parse().ok(),
            Self::Array(_)
            | Self::Object(_)
            | Self::Function(_)
            | Self::Promise(_) => None,
            #[cfg(feature = "buffer")]
            Self::Buffer(_) => None,
        }
    }

    /// Return `true` if this value is NaN. See [`Number::NAN`]
    pub fn is_nan(&self) -> bool {
        if let Self::Number(n) = self {
            n.is_nan()
        } else {
            false
        }
    }

    /// Coerce this value to a string
    ///
    /// This intentionally shadows [`ToString::to_string`] to prevent
    /// accidentally using display rules for coercion. The [`Display`] impl
    /// is intended just for debug printing in Rust. This coercion
    /// implementation aims to match JS's semantics for string coercion. If you
    /// specifically want the display implementation, use `format!("{value}")`
    /// instead.
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/String>
    pub fn to_string(&self) -> PetitString {
        match self {
            Self::Undefined => "undefined".into(),
            Self::Null => "null".into(),
            Self::Boolean(false) => "false".into(),
            Self::Boolean(true) => "true".into(),
            Self::Number(number) => format!("{number}").into(),
            Self::String(string) => string.clone(),
            Self::Array(array) => {
                let mut buf = String::new();
                for (i, element) in array.iter().enumerate() {
                    if i > 0 {
                        buf.push(',');
                    }
                    buf.push_str(&element.to_string());
                }
                buf.into()
            }
            // lol. This is stupid but it matches JS
            Self::Object(_) => "[Object object]".into(),
            Self::Function(function) => format!("{function}").into(),
            Self::Promise(promise) => format!("{promise}").into(),
            #[cfg(feature = "buffer")]
            Self::Buffer(_) => "[Buffer buffer]".into(),
        }
    }

    /// Generate a JSON string representing this value
    pub fn to_json(&self) -> String {
        let mut s = String::new();
        json::write_json(&mut s, self);
        s
    }

    /// Parse a JSON string into a PetitScript value
    pub fn from_json(json: &str) -> Result<Self, RuntimeErrorKind> {
        json::parse_json(json)
            .map_err(|error| RuntimeErrorKind::JsonParse { error })
    }

    /// If this value is a string, get the inner string. Otherwise return a type
    /// error. This will not perform any type coercion.
    pub fn try_into_string(self) -> Result<PetitString, ValueError> {
        if let Self::String(string) = self {
            Ok(string)
        } else {
            Err(ValueError::Type {
                expected: ValueType::String,
                actual: self.type_(),
            })
        }
    }

    /// If this value is a string, return a reference to the inner `str`. If
    /// not, return `None`
    pub fn as_str(&self) -> Option<&str> {
        if let Self::String(string) = self {
            Some(string)
        } else {
            None
        }
    }

    /// If this value is a byte buffer, get the inner bytes. Otherwise return a
    /// type error.
    #[cfg(feature = "buffer")]
    pub fn try_into_buffer(self) -> Result<Buffer, ValueError> {
        if let Self::Buffer(buffer) = self {
            Ok(buffer)
        } else {
            Err(ValueError::Type {
                expected: ValueType::Buffer,
                actual: self.type_(),
            })
        }
    }

    /// If this value is an array, get the inner array. Otherwise return a type
    /// error.
    pub fn try_into_array(self) -> Result<Array, ValueError> {
        if let Self::Array(array) = self {
            Ok(array)
        } else {
            Err(ValueError::Type {
                expected: ValueType::Array,
                actual: self.type_(),
            })
        }
    }

    /// If this value is an object, get the inner object. Otherwise return a
    /// type error.
    pub fn try_into_object(self) -> Result<Object, ValueError> {
        if let Self::Object(object) = self {
            Ok(object)
        } else {
            Err(ValueError::Type {
                expected: ValueType::Object,
                actual: self.type_(),
            })
        }
    }

    /// If this value is a function, get the inner function. Otherwise return a
    /// type error.
    pub fn try_into_function(self) -> Result<Function, ValueError> {
        if let Self::Function(function) = self {
            Ok(function)
        } else {
            Err(ValueError::Type {
                expected: ValueType::Function,
                actual: self.type_(),
            })
        }
    }

    /// Get the type of this value
    pub fn type_(&self) -> ValueType {
        match self {
            Self::Undefined => ValueType::Undefined,
            Self::Null => ValueType::Null,
            Self::Boolean(_) => ValueType::Boolean,
            Self::Number(_) => ValueType::Number,
            Self::String(_) => ValueType::String,
            Self::Array(_) => ValueType::Array,
            Self::Object(_) => ValueType::Object,
            Self::Function(_) => ValueType::Function,
            Self::Promise(_) => ValueType::Promise,
            #[cfg(feature = "buffer")]
            Self::Buffer(_) => ValueType::Buffer,
        }
    }

    /// Logical AND operator (`&&`)
    ///
    /// If `self` is falsy, return `self`. Otherwise return `other`. This is
    /// *not* strictly for boolean operations.
    #[must_use]
    pub fn and(self, other: Self) -> Value {
        if self.to_bool() { other } else { self }
    }

    /// Logical OR operator (`||`)
    ///
    /// If `self` is truthy, return `self`. Otherwise return `other`. This is
    /// *not* strictly for boolean operations.
    #[must_use]
    pub fn or(self, other: Self) -> Value {
        if self.to_bool() { self } else { other }
    }

    /// Apply nullish coalescing (`??`)
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Nullish_coalescing>
    #[must_use]
    pub fn coalesce(self, other: Self) -> Self {
        if self.is_nullish() { other } else { self }
    }
}

impl DisplayIndent for &Value {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            Value::Undefined => write!(ind.formatter, "undefined"),
            Value::Null => write!(ind.formatter, "null"),
            Value::Boolean(b) => write!(ind.formatter, "{b}"),
            Value::Number(number) => write!(ind.formatter, "{number}"),
            Value::String(string) => write!(ind.formatter, "{string}"),
            Value::Array(array) => DisplayIndent::fmt(array, ind),
            Value::Object(object) => DisplayIndent::fmt(object, ind),
            Value::Function(function) => write!(ind.formatter, "{function}"),
            Value::Promise(promise) => write!(ind.formatter, "{promise}"),
            #[cfg(feature = "buffer")]
            Value::Buffer(buffer) => write!(ind.formatter, "{buffer}"),
        }
    }
}

impl_display!(Value);

impl Not for Value {
    type Output = Self;

    /// Apply boolean negation to this value. The value will be cast to a
    /// boolean according to [`Value::to_bool`], then negated.
    fn not(self) -> Self::Output {
        (!self.to_bool()).into()
    }
}

impl Neg for Value {
    type Output = Self;

    /// Apply arithmetic negation to this value. The value will be cast to a
    /// number according to [`Value::to_number`], then negated. If the value
    /// cannot be cast to a number, the result is `NaN`.
    fn neg(self) -> Self::Output {
        if let Some(number) = self.to_number() {
            Self::Number(-number)
        } else {
            Self::Number(Number::NAN)
        }
    }
}

impl Add for Value {
    type Output = Self;

    /// Add two values together. The semantics on this replicate those of JS
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Addition>
    fn add(self, rhs: Self) -> Self::Output {
        // Add is unique from the other mathematical operations. If either side
        // is a string, do string concat.
        match (self, rhs) {
            // If either side is a string, do string concatenation
            (Self::String(s), other) => (s + other.to_string()).into(),
            (other, Self::String(s)) => (other.to_string() + s).into(),
            // Attempt to convert both to numbers and add them. Otherwise fall
            // back to string concat again
            (a, b) => match (a.to_number(), b.to_number()) {
                (Some(a), Some(b)) => (a + b).into(),
                _ => (a.to_string() + b.to_string()).into(),
            },
        }
    }
}

impl Add<PetitString> for Value {
    type Output = Self;

    /// Perform string concatenation
    fn add(self, rhs: PetitString) -> Self::Output {
        (self.to_string() + rhs).into()
    }
}

impl PartialOrd for Value {
    /// Compare two values. This is a best attempt at following the semantics
    /// defined [for the comparison operators in MDN](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Less_than).
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        match (self, other) {
            (Value::Undefined, Value::Undefined)
            | (Value::Null, Value::Null) => Some(Ordering::Equal),
            (Value::Boolean(b1), Value::Boolean(b2)) => b1.partial_cmp(b2),
            (Value::Number(n1), Value::Number(n2)) => n1.partial_cmp(n2),
            (Value::String(s1), Value::String(s2)) => s1.partial_cmp(s2),
            _ => match (self.to_number(), other.to_number()) {
                // Try to cast both to numbers
                (Some(n1), Some(n2)) => n1.partial_cmp(&n2),
                // Last resort: cast both to strings
                _ => self.to_string().partial_cmp(&other.to_string()),
            },
        }
    }
}

impl_value_numeric_binary_op!(Sub, sub, -);
impl_value_numeric_binary_op!(Mul, mul, *);
impl_value_numeric_binary_op!(Div, div, /);
impl_value_numeric_binary_op!(Rem, rem, %);

// Two-way conversions: `From<T> for Value` and `FromPetit for T``
impl_value_conversions!(bool, Boolean);
impl_value_conversions!(Number, Number);
impl_value_conversions!(i8, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(u8, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(i16, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(u16, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(i32, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(u32, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(i64, Number, to_petit: fallible, from_petit: fallible);
impl_value_conversions!(u64, Number, to_petit: fallible, from_petit: fallible);
impl_value_conversions!(i128, Number, to_petit: fallible, from_petit: fallible);
impl_value_conversions!(u128, Number, to_petit: fallible, from_petit: fallible);
impl_value_conversions!(f32, Number, to_petit: infallible, from_petit: fallible);
impl_value_conversions!(f64, Number, to_petit: infallible, from_petit: infallible);
impl_value_conversions!(String, String);
impl_value_conversions!(PetitString, String);
impl_value_conversions!(Array, Array);
impl_value_conversions!(Object, Object);
impl_value_conversions!(IndexMap<String, Value>, Object);
impl_value_conversions!(Function, Function);
impl_value_conversions!(Promise, Promise);

// One-way conversions: `From<T> for Value`
impl_value_from!(&str, String);
impl_value_from!(Cow<'_, str>, String);
impl_value_from!(char, String);

// These generic conversions can't be done easily with macros
impl<const N: usize, T: Into<Value>> From<[T; N]> for Value {
    /// Convert an array of elements to [`Value::Array`]
    fn from(value: [T; N]) -> Self {
        Value::Array(value.into())
    }
}

impl<T: Into<Value>> From<Vec<T>> for Value {
    /// Convert a vector of elements to [`Value::Array`]
    fn from(value: Vec<T>) -> Self {
        Value::Array(value.into())
    }
}

impl<const N: usize, T: Into<Value>> From<[(&str, T); N]> for Value {
    /// Convert an array of property `[(name, value)]` pairs to
    /// [`Value::Object`]
    fn from(value: [(&str, T); N]) -> Self {
        Self::Object(value.into())
    }
}

impl<T: Into<Value>> From<IndexMap<&str, T>> for Value {
    /// Convert a map of properties to [`Value::Object`]
    fn from(map: IndexMap<&str, T>) -> Self {
        Self::Object(map.into())
    }
}

// Can't implement From<Future> for Value because it conflicts with other
// blanket implementations

/// Possible types for a [`Value`]
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
#[non_exhaustive]
pub enum ValueType {
    Undefined,
    Null,
    Boolean,
    Number,
    String,
    Array,
    Object,
    Function,
    Promise,
    #[cfg(feature = "buffer")]
    Buffer,
}

impl Display for ValueType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Undefined => write!(f, "undefined"),
            Self::Null => write!(f, "null"),
            Self::Boolean => write!(f, "boolean"),
            Self::Number => write!(f, "number"),
            Self::String => write!(f, "string"),
            Self::Array => write!(f, "array"),
            Self::Object => write!(f, "object"),
            Self::Function => write!(f, "function"),
            Self::Promise => write!(f, "promise"),
            #[cfg(feature = "buffer")]
            Self::Buffer => write!(f, "buffer"),
        }
    }
}

/// Fallibly convert to [`Value`]
///
/// This is conceptually similar to `TryFrom<T> for Value`, but is its own trait
/// so that PetitScript can provide blanket implementations on many types.
pub trait IntoPetit {
    /// Convert this value to [`Value`]
    ///
    /// Return `Err(ValueError)` for values that can't convert.
    fn into_petit(self) -> Result<Value, ValueError>;
}

impl<T: Into<Value>> IntoPetit for T {
    fn into_petit(self) -> Result<Value, ValueError> {
        Ok(self.into())
    }
}

impl IntoPetit for () {
    fn into_petit(self) -> Result<Value, ValueError> {
        Ok(Value::Undefined)
    }
}

impl IntoPetit for PathBuf {
    fn into_petit(self) -> Result<Value, ValueError> {
        // Attempt to convert the path to UTF-8
        let string =
            String::from_utf8(self.into_os_string().into_encoded_bytes())?;
        Ok(string.into())
    }
}

/// Fallibly convert from [`Value`]
///
/// See [`IntoPetit`] for why this is not just `TryFrom<Value>`.
pub trait FromPetit: Sized {
    /// Convert this value to `Self`
    ///
    /// Return `Err(ValueError)` for values that can't convert.
    fn from_petit(value: Value) -> Result<Self, ValueError>;
}

impl<T: From<Value>> FromPetit for T {
    fn from_petit(value: Value) -> Result<Self, ValueError> {
        Ok(value.into())
    }
}

impl FromPetit for PathBuf {
    fn from_petit(value: Value) -> Result<Self, ValueError> {
        let string = String::from_petit(value)?;
        Ok(string.into())
    }
}

impl<T: FromPetit> FromPetit for Vec<T> {
    fn from_petit(value: Value) -> Result<Self, ValueError> {
        let array = value.try_into_array()?;
        array.into_iter().map(T::from_petit).collect()
    }
}

/// Perform an optimistic mutation on a value in an `Arc`
///
/// If this is the only reference to the Arc, it will be mutated in place and
/// returned. Otherwise, the inner value will be cloned, mutated, and wrapped
/// in a new `Arc`.
fn with_mut<T: Clone>(mut arc: Arc<T>, f: impl FnOnce(&mut T)) -> Arc<T> {
    if let Some(value) = Arc::get_mut(&mut arc) {
        // If we're the only owner of the arc, we can mutate in place
        f(value);
        arc
    } else {
        // The arc is aliased; we have to clone the contents before mutating
        let mut value = (*arc).clone();
        f(&mut value);
        Arc::new(value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        World,
        value::Value::{Null, Undefined},
    };
    use std::cell::LazyCell;
    use test_case::test_case;

    fn get_thunk() -> Function {
        // Use a thread local so the function is shared when possible. This
        // makes the equality test pass
        thread_local! {
            static THUNK: LazyCell<Function> = LazyCell::new(
                || Function::native("thunk", thunk)
            );
        }
        THUNK.with(|cell| (*cell).clone())
    }

    fn thunk(_world: &World, (): ()) {}

    /// Test boolean coercion
    #[test_case(Undefined, false; "undefined")]
    #[test_case(Null, false; "null")]
    #[test_case(false, false; "bool_false")]
    #[test_case(true, true; "bool_true")]
    #[test_case(0, false; "int_false")]
    #[test_case(-3, true; "int_true")]
    #[test_case(0.0, false; "float_false")]
    #[test_case(-3.0, true; "float_true")]
    // Number has more extensive test cases for this
    #[test_case("", false; "string_empty")]
    #[test_case("test", true; "string")]
    #[test_case(Array::default(), true; "array_empty")]
    #[test_case([1,2], true; "array")]
    #[test_case(Object::default(), true; "object_empty")]
    #[test_case([("a", 1)], true; "object")]
    #[test_case(get_thunk(), true; "function")]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::default(), true; "buffer_empty"),
    )]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::from([1, 2]), true; "buffer"),
    )]
    fn to_bool(value: impl Into<Value>, expected: bool) {
        assert_eq!(value.into().to_bool(), expected);
    }

    /// Test number coercion
    #[test_case(Undefined, Some(Number::NAN); "undefined")]
    #[test_case(Null, Some(0); "null")]
    #[test_case(false, Some(0); "bool_false")]
    #[test_case(true, Some(1); "bool_true")]
    #[test_case(-3, Some(-3); "int")]
    #[test_case(17.8, Some(17.8); "float")]
    #[test_case("3", Some(3); "string_int_positive")]
    #[test_case("-3", Some(-3); "string_int_negative")]
    #[test_case("-3.5", Some(-3.5); "string_float")]
    #[test_case("test", None::<Number>; "string")]
    #[test_case(Array::default(), None::<Number>; "array_empty")]
    #[test_case([1], None::<Number>; "array_1")]
    #[test_case([1, 2], None::<Number>; "array_2")]
    #[test_case(Object::default(), None::<Number>; "object_empty")]
    #[test_case([("a", 1)], None::<Number>; "object")]
    #[test_case(get_thunk(), None::<Number>; "function")]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::default(), None::<Number>; "buffer_empty"),
    )]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::from([1, 2]), None::<Number>; "buffer"),
    )]
    fn to_number(value: impl Into<Value>, expected: Option<impl Into<Number>>) {
        let actual = value.into().to_number();
        let expected = expected.map(Into::into);
        // NaN != NaN, so we need to use a different check if that's what we're
        // looking for
        if expected.is_some_and(Number::is_nan) {
            assert!(actual.is_some_and(Number::is_nan), "Expected NaN");
        } else {
            assert_eq!(actual, expected);
        }
    }

    /// Test string coercion (NOT string displaying)
    #[test_case(Undefined, "undefined"; "undefined")]
    #[test_case(Null, "null"; "null")]
    #[test_case(false, "false"; "bool_false")]
    #[test_case(true, "true"; "bool_true")]
    #[test_case(-3, "-3"; "int")]
    #[test_case(17.8, "17.8"; "float")]
    #[test_case("test", "test"; "string")]
    #[test_case([1, 2], "1,2"; "array")]
    #[test_case([("a", 1)], "[Object object]"; "object")]
    #[test_case(get_thunk(), "[Function `thunk` (native)]"; "function")]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::from([1, 2]), "[Buffer buffer]"; "buffer"),
    )]
    fn to_string(value: impl Into<Value>, expected: &str) {
        assert_eq!(&*value.into().to_string(), expected);
    }

    /// Test value equality
    #[test_case(Undefined, Undefined; "undefined")]
    #[test_case(Null, Null; "null")]
    #[test_case(false, false; "bool_false")]
    #[test_case(true, true; "bool_true")]
    #[test_case(3, 3; "int")]
    #[test_case(3.5, 3.5; "float")]
    #[test_case(3, 3.0; "int float")]
    #[test_case("", ""; "string_empty")]
    #[test_case("hello", "hello"; "string")]
    #[test_case([1, 2], [1, 2]; "array")]
    #[test_case([("a", 1)], [("a", 1)]; "object")]
    #[test_case(get_thunk(), get_thunk(); "function native")]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::from([1u8, 2u8]), [1u8, 2u8].as_slice(); "buffer")
    )]
    fn equal(a: impl Into<Value>, b: impl Into<Value>) {
        assert_eq!(a.into(), b.into());
    }

    /// Test value inequality
    #[test_case(Undefined, Null; "undefined_null")]
    #[test_case(Null, "null"; "null_string")]
    #[test_case(true, "true"; "bool_string")]
    #[test_case(Number::NAN, Number::NAN; "nan")]
    #[test_case("hello", "HELLO"; "string")]
    #[test_case(1, "1"; "number string")]
    #[test_case([1], [1, 2]; "array")]
    #[test_case([("a", 1)], [("a", 2)]; "object")]
    #[test_case(
        // These look equal, but two separate Arcs to the same underlying fn
        // makes them different
        Function::native("f", thunk), Function::native("f", thunk);
        "function"
    )]
    #[cfg_attr(
        feature = "buffer",
        test_case(Buffer::from([1, 2]), Buffer::from([1, 3]); "buffer"),
    )]
    fn unequal(a: impl Into<Value>, b: impl Into<Value>) {
        assert_ne!(a.into(), b.into());
    }

    /// Test addition operations that return a number. These should all be
    /// commutative (`a+ b == b + a`).
    #[test_case(Undefined, Undefined, Number::NAN; "undefined undefined")]
    #[test_case(Null, Null, 0; "null null")]
    #[test_case(Undefined, Null, Number::NAN; "undefined null")]
    #[test_case(Undefined, true, Number::NAN; "undefined bool")]
    #[test_case(Undefined, 3, Number::NAN; "undefined int")]
    #[test_case(Undefined, 3.5, Number::NAN; "undefined float")]
    #[test_case(false, true, 1; "bool bool")]
    #[test_case(true, 6.5, 7.5; "bool float")]
    #[test_case(true, 6, 7; "bool int")]
    #[test_case(-6, 13, 7; "int int")]
    #[test_case(-5, 12.5, 7.5; "int float")]
    #[test_case(3.2, 170.6, 3.2 + 170.6; "float float")]
    #[test_case(3, Number::NAN, Number::NAN; "nan")]
    fn add_numeric(
        a: impl Into<Value>,
        b: impl Into<Value>,
        expected: impl Into<Number>,
    ) {
        let a = a.into();
        let b = b.into();
        let expected: Number = expected.into();
        let a_plus_b = a.clone() + b.clone();
        let b_plus_a = b + a;
        // NaN != NaN, so we need to use a different check if that's what we're
        // looking for
        if expected.is_nan() {
            assert!(a_plus_b.is_nan(), "Expected NaN but received {a_plus_b}");
            assert!(b_plus_a.is_nan(), "Expected NaN but received {b_plus_a}");
        } else {
            assert_eq!(a_plus_b, Value::Number(expected));
            assert_eq!(b_plus_a, Value::Number(expected));
        }
    }

    /// Test addition operations that return a string. Since string
    /// concatenation is not commutative, this takes two expected values:
    /// `a + b` and `b + a`
    #[test_case(Undefined, "s", "undefineds", "sundefined"; "undefined string")]
    #[test_case(Null, "s", "nulls", "snull"; "null string")]
    #[test_case(true, "s", "trues", "strue"; "boolean string")]
    #[test_case(3, "1", "31", "13"; "number string")]
    #[test_case("s1", "s2", "s1s2", "s2s1"; "string string")]
    #[test_case([1], [1, 2], "11,2", "1,21"; "array array")]
    #[test_case([1], "s", "1s", "s1"; "array string")]
    #[test_case([1, 2, 3], "s", "1,2,3s", "s1,2,3"; "long_array string")]
    #[test_case(
        [("a", 1), ("b", 2)], "s", "[Object object]s", "s[Object object]";
        "object string"
    )]
    #[test_case(
        get_thunk(), "s",
        "[Function `thunk` (native)]s", "s[Function `thunk` (native)]";
        "function string"
    )]
    #[cfg_attr(
        feature = "buffer",
        test_case(
            Buffer::from([1, 2]), "s", "[Buffer buffer]s", "s[Buffer buffer]";
            "buffer string"
        ),
    )]
    fn add_string(
        a: impl Into<Value>,
        b: impl Into<Value>,
        expected1: &str,
        expected2: &str,
    ) {
        let a = a.into();
        let b = b.into();
        assert_eq!(a.clone() + b.clone(), expected1.into());
        assert_eq!(b + a, expected2.into());
    }

    /// Test binary logical operators: `&&`, `||`, and `??`
    #[test_case(Value::and, 0, 1, 0; "and falsy")]
    #[test_case(Value::and, 1, 2, 2; "and truthy")]
    #[test_case(Value::or, 0, 1, 1; "or falsy")]
    #[test_case(Value::or, 1, 2, 1; "or truthy")]
    #[test_case(Value::coalesce, Value::Undefined, 1, 1; "coalesce undefined")]
    #[test_case(Value::coalesce, Value::Null, 1, 1; "coalesce null")]
    #[test_case(Value::coalesce, false, 1, false; "coalesce falsy")]
    #[test_case(Value::coalesce, true, 1, true; "coalesce truthy")]
    fn binary_logical(
        operator: impl FnOnce(Value, Value) -> Value,
        lhs: impl Into<Value>,
        rhs: impl Into<Value>,
        expected: impl Into<Value>,
    ) {
        assert_eq!(operator(lhs.into(), rhs.into()), expected.into());
    }
}
