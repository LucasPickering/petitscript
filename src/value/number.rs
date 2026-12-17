use crate::error::ValueError;
use std::{
    cmp::Ordering,
    fmt::{self, Display},
    ops::{Add, Div, Mul, Neg, Rem, Sub},
    str::FromStr,
};

/// A 64-bit float or 64-bit signed integer
///
/// Big ints are *not* supported. JS treats all numbers as floats, but PS has
/// native support for integers. This makes serialization/deserialization easier
/// because it avoids a lot of thorny issues around int<->float conversions.
#[derive(Copy, Clone, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(untagged))]
#[non_exhaustive]
pub enum Number {
    Int(i64),
    Float(f64),
}

impl Number {
    /// Not a Number
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/NaN>
    pub const NAN: Self = Self::Float(f64::NAN);

    /// `false` if this value is 0 or `NaN`, `true` otherwise
    pub fn to_bool(self) -> bool {
        match self {
            Number::Int(i) => i != 0,
            Number::Float(f) => f != 0.0 && !f.is_nan(),
        }
    }

    /// Return `true` if this value is NaN. See [`Number::NAN`]
    pub fn is_nan(self) -> bool {
        if let Self::Float(f) = self {
            f.is_nan()
        } else {
            false
        }
    }
}

impl Display for Number {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Number::Int(i) => write!(f, "{i}"),
            Number::Float(n) => write!(f, "{n}"),
        }
    }
}

impl PartialEq for Number {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Int(l0), Self::Int(r0)) => l0 == r0,
            (Self::Float(l0), Self::Float(r0)) => l0 == r0,
            (Self::Float(f), Self::Int(i)) | (Self::Int(i), Self::Float(f)) => {
                (*i as f64) == *f
            }
        }
    }
}

impl PartialOrd for Number {
    fn partial_cmp(&self, rhs: &Self) -> Option<Ordering> {
        match (self, rhs) {
            (Number::Int(a), Number::Int(b)) => a.partial_cmp(b),
            (Number::Float(a), Number::Float(b)) => a.partial_cmp(b),
            // i64 -> f64 is infallible. There might be loss of precision, but
            // the range of f64 is much larger
            (Number::Int(a), Number::Float(b)) => (*a as f64).partial_cmp(b),
            (Number::Float(a), Number::Int(b)) => a.partial_cmp(&(*b as f64)),
        }
    }
}

impl Neg for Number {
    type Output = Self;

    /// Apply arithmetic negation to this number
    fn neg(self) -> Self::Output {
        match self {
            Self::Int(i) => Self::Int(-i),
            Self::Float(f) => Self::Float(-f),
        }
    }
}

impl FromStr for Number {
    /// This is only used in `to_number()` which doesn't need an error
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        // Try as int first, then float
        i64::from_str(s)
            .map(Self::Int)
            .or_else(|_| f64::from_str(s).map(Self::Float))
            .map_err(|_| ())
    }
}

/// Implement a numeric binary operator for `Number`
macro_rules! impl_numeric_binary_op {
    ($trait:ident, $func:ident, $op:tt) => {
        /// Apply this arithmetic operation between two numbers. If both numbers
        /// are ints, keep them as ints. If either is a float, cast both to
        /// floats and apply the operation.
        impl $trait for Number {
            type Output = Self;

            fn $func(self, rhs: Self) -> Self::Output {
                match (self, rhs) {
                    (Number::Int(lhs), Number::Int(rhs)) => {
                        // This intentionally adopts Rust's overflow semantics:
                        // panic in debug, wrap at runtime. It's simple.
                        (lhs $op rhs).into()
                    }
                    (Number::Int(lhs), Number::Float(rhs)) => {
                        ((lhs as f64) $op rhs).into()
                    }
                    (Number::Float(lhs), Number::Int(rhs)) => {
                        (lhs $op (rhs as f64)).into()
                    }
                    (Number::Float(lhs), Number::Float(rhs)) => {
                        (lhs $op rhs).into()
                    }
                }
            }
        }
    };
}

/// Implement `From<T> for Number`, for infallible conversions
macro_rules! impl_from {
    ($type:ty, $variant:ident) => {
        impl From<$type> for $crate::value::Number {
            fn from(value: $type) -> Self {
                Self::$variant(value.into())
            }
        }
    };
}

/// Implement `TryFrom<T> for Number`, for number types that may be out of range
macro_rules! impl_try_from {
    ($type:ty, $variant:ident) => {
        impl TryFrom<$type> for Number {
            type Error = ValueError;

            fn try_from(value: $type) -> Result<Self, Self::Error> {
                let value = value.try_into().map_err(ValueError::other)?;
                Ok(Self::$variant(value))
            }
        }
    };
}

/// Implement `TryFrom<Number> for T`
///
/// This is implemented for all numeric types, because converting from `Number`
/// is always fallible. The `Number` could be an int and the output a float, or
/// vice versa.
macro_rules! impl_try_from_number {
    ($type:ty, int) => {
        impl TryFrom<Number> for $type {
            type Error = ValueError;

            fn try_from(number: Number) -> Result<Self, Self::Error> {
                match number {
                    Number::Int(i) => {
                        // This cast may not actually be fallible, but this
                        // allows us to use the same code for all int types
                        i.try_into().map_err(|_| ValueError::Number {
                            expected: std::any::type_name::<$type>(),
                            number,
                            description: "Value out of range",
                        })
                    }
                    Number::Float(_) => Err(ValueError::Number {
                        expected: std::any::type_name::<$type>(),
                        number,
                        description: "Expected int",
                    }),
                }
            }
        }
    };
    ($type:ty, float) => {
        impl TryFrom<Number> for $type {
            type Error = ValueError;

            fn try_from(number: Number) -> Result<Self, Self::Error> {
                match number {
                    Number::Int(_) => Err(ValueError::Number {
                        expected: std::any::type_name::<$type>(),
                        number,
                        description: "Expected float",
                    }),
                    // Rust doesn't provide any fallible conversions for
                    // f64->f32, so we just have to cast and round
                    Number::Float(f) => Ok(f as $type),
                }
            }
        }
    };
}

impl_numeric_binary_op!(Add, add, +);
impl_numeric_binary_op!(Sub, sub, -);
impl_numeric_binary_op!(Mul, mul, *);
impl_numeric_binary_op!(Div, div, /);
impl_numeric_binary_op!(Rem, rem, %);

impl_from!(i8, Int);
impl_from!(u8, Int);
impl_from!(i16, Int);
impl_from!(u16, Int);
impl_from!(i32, Int);
impl_from!(u32, Int);
impl_from!(i64, Int);
impl_from!(f32, Float);
impl_from!(f64, Float);

impl_try_from!(u64, Int);
impl_try_from!(i128, Int);
impl_try_from!(u128, Int);

impl_try_from_number!(u8, int);
impl_try_from_number!(i8, int);
impl_try_from_number!(u16, int);
impl_try_from_number!(i16, int);
impl_try_from_number!(u32, int);
impl_try_from_number!(i32, int);
impl_try_from_number!(u64, int);
impl_try_from_number!(i64, int);
impl_try_from_number!(u128, int);
impl_try_from_number!(i128, int);
impl_try_from_number!(f32, float);
impl_try_from_number!(f64, float);

#[cfg(test)]
mod tests {
    use super::*;
    use test_case::test_case;

    #[test_case(3i64, 7i64, 10i64; "int int")]
    #[test_case(3i64, 7.0f64, 10.0f64; "int float")]
    #[test_case(3.0f64, 7i64, 10.0f64; "float int")]
    #[test_case(3.0f64, 7.0f64, 10.0f64; "float float")]
    fn add(
        a: impl Into<Number>,
        b: impl Into<Number>,
        expected: impl Into<Number>,
    ) {
        assert_eq!(a.into() + b.into(), expected.into());
    }

    /// Test boolean coercion
    #[test_case(0i64, false; "int zero")]
    #[test_case(-1i64, true; "int negative")]
    #[test_case(1i64, true; "int position")]
    #[test_case(0.0f64, false; "float zero")]
    #[test_case(-0.0f64, false; "float negative zero")]
    #[test_case(Number::NAN, false; "float nan")]
    #[test_case(-1.0f64, true; "float negative")]
    #[test_case(1.0f64, true; "float position")]
    fn to_bool(n: impl Into<Number>, expected: bool) {
        assert_eq!(n.into().to_bool(), expected);
    }
}
