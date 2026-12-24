//! Native module construction

#[cfg(feature = "serde")]
use crate::error::ValueError;
use crate::{
    util::MaybeSend,
    value::{
        FromPetitArgs, IntoPetitResult, Object, Value, function::Function,
    },
};
use indexmap::IndexMap;
use std::fmt::{self, Display};

/// A builder for native modules
///
/// Use this to build a module of functions and values, then pass it to
/// [`EnvironmentBuilder::module`] to add it to the execution environment.
///
/// # Example
///
/// ```
/// use petitscript::{Environment, ModuleBuilder, Program, World};
///
/// let mut module = ModuleBuilder::new()
///     .value("bigNumber", 7)
///     .function("add", |(a, b): (f64, f64)| a + b);
///
/// let program = Program::parse(
///     "
///     import { bigNumber, add } from 'math';
///     export default add(bigNumber, bigNumber);
///     ",
/// )
/// .unwrap();
/// let env = Environment::stdlib().fork().module("math", module).build();
/// let world = World::with_env(env, program);
/// let exports = world.run().unwrap();
/// assert_eq!(exports.into_default(), Some(14.into()));
/// ```
///
/// You can also capture external data in your native functions. This can be
/// used to share any program context you want, as long as it's `'static`. If
/// the `send` crate feature is enabled, it must also be `Send + Sync`.
///
/// ```
/// # use petitscript::{Environment, ModuleBuilder, Program, World};
/// # use std::sync::atomic::{AtomicU32, Ordering};
/// #[derive(Debug)]
/// struct Counter(AtomicU32);
///
/// // Define your native module
/// let counter = Counter(0.into());
/// let module = ModuleBuilder::new().function("counter", move |()| {
///     // Module funtions must be Fn (not FnMut), so the captured data is
///     // immutable. Therefore, we have to use an atomic primitive.
///     counter.0.fetch_add(1, Ordering::Relaxed)
/// });
///
/// let env = Environment::stdlib()
///     .fork()
///     .module("counter", module)
///     .build();
///
/// let program = Program::parse(
///     "import { counter } from 'counter';
///     export default [counter(), counter(), counter()];",
/// )
/// .unwrap();
/// let mut world = World::with_env(env, program);
///
/// let exports = world.run().unwrap();
/// assert_eq!(exports.into_default(), Some([0, 1, 2].into()));
/// ```
///
/// See [`Self::function`] for more examples.
#[derive(Clone, Debug, Default)]
pub struct ModuleBuilder {
    values: IndexMap<String, Value>,
}

impl ModuleBuilder {
    /// Create a new empty module builder
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a native function and export it with the given name
    ///
    /// The given function must take two arguments: `(world, args)`. `world`
    /// is the [`World`](crate::World) executing the function, and `args` is a
    /// list of arguments passed by the caller.
    ///
    /// `args` must implement [`FromPetitArgs`], which is implemented for tuples
    /// of individual values implementing
    /// [`FromPetit`](crate::value::FromPetit).
    ///
    /// The return value must implement [`IntoPetitResult`]. This can be any
    /// value that implements [`IntoPetit`](crate::value::IntoPetit), or a
    /// `Result` where `T` implements [`IntoPetit`](crate::value::IntoPetit)
    /// and `E` implements `Into` for
    /// [`RuntimeErrorKind`](crate::error::RuntimeErrorKind::other). In most
    /// cases, you'll want to define your own error type and implement
    /// `From<MyError> for RuntimeErrorKind`, mapping it with
    /// [`RuntimeErrorKind::other`](crate::error::RuntimeErrorKind::other).
    ///
    /// ```
    /// use petitscript::{ModuleBuilder, Value, error::ValueError, value::Number};
    /// let mut module = ModuleBuilder::new()
    ///     // All functions take two arguments: world and args. Use tuples to
    ///     // unpack the args
    ///     .function("args0", |()| Value::Null)
    ///     .function("args1", |(arg,): (Value,)| arg)
    ///     .function("args2", |(arg0, arg1)| -> [Value; 2] { [arg0, arg1] })
    ///     // You can restrict the arg and return type:
    ///     .function("add", |(a, b): (Number, Number)| a + b)
    ///     // You can return errors:
    ///     .function(
    ///         "fallible",
    ///         |(input,): (Number,)| -> Result<Number, ValueError> {
    ///             if input < 10.into() {
    ///                 Ok(input)
    ///             } else {
    ///                 Err(ValueError::Other("error!".into()))
    ///             }
    ///         },
    ///     );
    /// ```
    ///
    /// Here's an example of a custom error type:
    ///
    /// ```
    /// use petitscript::{
    ///     ModuleBuilder, Value,
    ///     error::{RuntimeErrorKind, ValueError},
    ///     value::Number,
    /// };
    ///
    /// #[derive(Debug)]
    /// struct MyError;
    ///
    /// impl std::fmt::Display for MyError {
    ///     fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
    ///         write!(f, "oh no!")
    ///     }
    /// }
    ///
    /// impl std::error::Error for MyError {}
    ///
    /// impl From<MyError> for RuntimeErrorKind {
    ///     fn from(error: MyError) -> RuntimeErrorKind {
    ///         RuntimeErrorKind::other(error)
    ///     }
    /// }
    ///
    /// let module = ModuleBuilder::new().function(
    ///     "customError",
    ///     |input: Number| -> Result<Number, MyError> {
    ///         if input < 10.into() {
    ///             Ok(input)
    ///         } else {
    ///             Err(MyError)
    ///         }
    ///     },
    /// );
    /// ```
    pub fn function<F, Args, Out>(
        mut self,
        name: impl Into<String>,
        function: F,
    ) -> Self
    where
        F: 'static + Fn(Args) -> Out + MaybeSend,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        // Use the name as the key and also attach it to the function for
        // printing
        let name = name.into();
        self.values
            .insert(name.clone(), Function::native(name, function).into());
        self
    }

    /// Create a native async function and export it with the given name
    ///
    /// This is the same as [`Self::function`] except the given function
    /// returns a future instead of a value.
    pub fn function_async<F, Args, Fut>(
        mut self,
        name: impl Into<String>,
        function: F,
    ) -> Self
    where
        F: 'static + Fn(Args) -> Fut + MaybeSend,
        Args: FromPetitArgs,
        Fut: 'static + Future + MaybeSend,
        Fut::Output: IntoPetitResult,
    {
        // Use the name as the key and also attach it to the function for
        // printing
        let name = name.into();
        self.values.insert(
            name.clone(),
            Function::native_async(name, function).into(),
        );
        self
    }

    /// Export a constant value
    pub fn value(
        mut self,
        name: impl Into<String>,
        value: impl Into<Value>,
    ) -> Self {
        self.values.insert(name.into(), value.into());
        self
    }

    /// Wrap this value into exports for a native module
    pub(crate) fn into_exports(self) -> Exports {
        Exports {
            default: None,
            named: self.values,
        }
    }

    /// Wrap this value map into an object
    ///
    /// Use this for stdlib "modules" that are actually just objects rather than
    /// exports.
    pub(crate) fn into_object(self) -> Object {
        Object::from(self.values)
    }
}

/// Values exported from a module
///
/// This is the output of executing a world.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Exports {
    /// Default exported value
    default: Option<Value>,
    /// Named exported values
    named: IndexMap<String, Value>,
}

impl Exports {
    /// Create a set of exports with an optional default and a set of named
    /// values
    pub fn new(
        default: Option<impl Into<Value>>,
        named: impl IntoIterator<Item = (impl Into<String>, impl Into<Value>)>,
    ) -> Self {
        let named = named
            .into_iter()
            .map(|(name, value)| (name.into(), value.into()))
            .collect();
        Self {
            default: default.map(Into::into),
            named,
        }
    }

    /// Export some values as named exports. This allows the exports to be
    /// imported as a native module like so:
    ///
    /// ```notrust
    /// import { add } from "module";
    ///
    /// add(1, 2);
    /// ```
    pub fn named<K, V>(exports: impl IntoIterator<Item = (K, V)>) -> Self
    where
        K: Into<String>,
        V: Into<Value>,
    {
        Self::new(None::<Value>, exports)
    }

    /// Get the default export
    pub fn get_default(&self) -> Option<&Value> {
        self.default.as_ref()
    }

    /// Get a named export
    ///
    /// Return `None` if the name isn't exported.
    pub fn get_named(&self, name: &str) -> Option<&Value> {
        self.named.get(name)
    }

    /// Get a named export deserialized to type `T`
    ///
    /// If the name isn't exported, the value will be treated as
    /// [`Value::Undefined`]. Return `Err` if the deserialization fails.
    #[cfg(feature = "serde")]
    pub fn get_named_deserialize<'de, T>(
        &self,
        name: &str,
    ) -> Result<T, ValueError>
    where
        T: serde::Deserialize<'de>,
    {
        let value = self.named.get(name).cloned().unwrap_or(Value::Undefined);
        crate::serde::from_value(value)
    }

    /// Consume the `Exports`, returning the `(default, named)` exports
    pub fn into_exports(self) -> (Option<Value>, IndexMap<String, Value>) {
        (self.default, self.named)
    }

    /// Consume the `Exports`, returning the default export
    pub fn into_default(self) -> Option<Value> {
        self.default
    }

    /// Consume the `Exports`, returning an array of named exports
    ///
    /// The returned values correspond to a given list of static names.
    ///
    /// ```
    /// # use petitscript::Exports;
    /// let exports = Exports::named([("a", 1), ("b", 2), ("c", 3)]);
    /// assert_eq!(exports.into_named(["a", "c"]), [1.into(), 3.into()]);
    /// ```
    ///
    /// # Panics
    ///
    /// Panic if any of the given names are not in the exports.
    pub fn into_named<const N: usize>(
        mut self,
        names: [&str; N],
    ) -> [Value; N] {
        names.map(|name| {
            self.named
                .swap_remove(name)
                .unwrap_or_else(|| panic!("unknown export `{name}`"))
        })
    }

    /// Set the default export
    pub(crate) fn set_default(&mut self, value: Value) {
        self.default = Some(value);
    }

    /// Set a named export
    pub(crate) fn set_named(&mut self, name: String, value: Value) {
        self.named.insert(name, value);
    }
}

impl Display for Exports {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(default) = &self.default {
            writeln!(f, "(default): {default}")?;
        }
        for (name, value) in &self.named {
            writeln!(f, "{name}: {value}")?;
        }
        Ok(())
    }
}
