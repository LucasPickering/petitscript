//! Code execution and evaluation

mod scope;
pub mod vm;

pub use scope::{GlobalEnvironment, Prototype};

#[cfg(feature = "serde")]
use crate::error::ValueError;
use crate::{
    Engine,
    asm::Program,
    error::{DuplicateAppData, RuntimeError, RuntimeErrorKind, UnknownAppData},
    execute::vm::VirtualMachine,
    name::NativeModuleName,
    value::{FromPetitArgs, IntoPetitResult, Value, function::Function},
};
use indexmap::IndexMap;
use std::{
    any::{self, Any, TypeId},
    collections::HashMap,
    fmt::{self, Display},
    sync::Arc,
};

/// Instantiated [`Program`] that can be executed
///
/// A `World` is how PetitScript programs are invoked. There are two ways to
/// invoke:
/// - [`run`](Self::run): Run the program from its entrypoint
/// - [`call`](Self::call): Call a [`Function`] that was previously returned by
///   this world
///
/// # Cloning
///
/// Like most PetitScript types, this is cheaply cloneable because it uses
/// reference-counted values internally.
///
/// # App Data
///
/// App data is arbitrary data attached to the world. This is available to all
/// [native functions](crate#native-functions), so you can use it to share
/// contextual data with native functions. See the [example in the crate
/// root](crate#app-data).
#[derive(Clone, Debug)]
pub struct World {
    /// Engine to execute under
    ///
    /// This provides globals and native modules.
    engine: Engine,
    /// Program we'll be executing
    program: Arc<Program>,
    /// Arbitrary user-defined data attached to this world
    app_data: AppData,
}

#[cfg(test)]
static_assertions::assert_impl_all!(World: Send, Sync);

impl World {
    /// Initialize a new world that can execute the given program
    pub(crate) fn new(engine: Engine, program: Program) -> Self {
        Self {
            engine,
            program: program.into(),
            app_data: AppData::default(),
        }
    }

    /// Get a reference to the program
    pub fn program(&self) -> &Program {
        &self.program
    }

    /// Get user-defined app data attached to the world
    ///
    /// App data is stored and fetched by type, meaning **there can only be one
    /// piece of app data per type**. See [`set_app_data`](Self::set_app_data)
    /// for more info, and the [example in the crate root](crate#app-data).
    ///
    /// # Errors
    ///
    /// Return [`UnknownAppData`] if there is no app data of type `T`.
    pub fn app_data<T: Any + Send + Sync>(&self) -> Result<&T, UnknownAppData> {
        self.app_data.get()
    }

    /// Attach arbitrary data of a statically known type to this world
    ///
    /// This data will be accessible to all subsequent executions of this
    /// world. The world is passed as a parameter to all native functions, so
    /// app data is available there.
    ///
    /// App data is keyed by its type, meaning **only one instance of any given
    /// type can be stored.**
    ///
    /// See the [example in the crate root](crate#app-data).
    ///
    /// # Errors
    ///
    /// Return [`DuplicateAppData`] if there is already app data of type
    /// `T` registered.
    pub fn set_app_data<T: Any + Send + Sync>(
        &mut self,
        data: T,
    ) -> Result<(), DuplicateAppData> {
        self.app_data.set(data)
    }

    /// Spawn a new [`VirtualMachine`] to execute this program
    pub fn spawn(&self) -> VirtualMachine {
        VirtualMachine::module(self.clone())
    }

    /// Execute the loaded program and return its exported values
    ///
    /// This will invoke the program from its entrypoint, which is the top of
    /// the root module. The exports from the *root* module only are returned.
    ///
    /// # Errors
    ///
    /// Return an error if the execution fails. See [`RuntimeError`] for
    /// possible errors.
    pub fn run(&self) -> Result<Exports, RuntimeError> {
        self.spawn().run()
    }

    /// Call a function that originated from this world
    ///
    /// TODO what happens if you pass it a function from another world?
    ///
    /// # Errors
    ///
    /// Return an error if the execution fails. See [`RuntimeError`] for
    /// possible errors.
    pub fn call(
        &self,
        function: Function,
        arguments: impl IntoIterator<Item = impl Into<Value>>,
    ) -> Result<Value, RuntimeError> {
        let arguments: Vec<_> = arguments.into_iter().map(Into::into).collect();
        VirtualMachine::call(self.clone(), function, arguments)
    }

    /// Look up a native module by name
    fn native_module(
        &self,
        name: &NativeModuleName,
    ) -> Result<&Exports, RuntimeErrorKind> {
        self.engine.modules.get(name).ok_or_else(|| {
            RuntimeErrorKind::UnknownModule { name: name.clone() }
        })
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
    /// let exports = Exports::new_named([("a", 1), ("b", 2), ("c", 3)]);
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

    /// Create a native function and export it with the given name
    ///
    /// The given function must take two arguments: `(world, args)`. `world`
    /// is the [`World`] executing the function, and `args` is a list of
    /// arguments passed by the caller.
    ///
    /// `args` must implement [`FromPetitArgs`], which is implemented for tuples
    /// of individual values implementing
    /// [`FromPetit`](crate::value::FromPetit).
    ///
    /// The return value must implement [`IntoPetitResult`]. This can be any
    /// value that implements [`IntoPetit`](crate::value::IntoPetit), or a
    /// `Result` where `T` implements [`IntoPetit`](crate::value::IntoPetit)
    /// and `E` implements `Into` for [`RuntimeErrorKind`]. In most cases,
    /// you'll want to define your own error type and implement `From<MyError>
    /// for RuntimeErrorKind`, mapping it with [`RuntimeErrorKind::other`].
    ///
    /// ```
    /// use petitscript::{
    ///     Exports, Value,
    ///     error::{RuntimeErrorKind, ValueError},
    ///     value::Number,
    /// };
    ///
    /// let mut module = Exports::default();
    /// // All functions take two arguments: world and args. Use tuples to
    /// // unpack the args
    /// module.export_fn("args0", |_, ()| Value::Null);
    /// module.export_fn("args1", |_, (arg,): (Value,)| arg);
    /// module.export_fn("args2", |_, (arg0, arg1)| -> [Value; 2] { [arg0, arg1] });
    ///
    /// // You can restrict the arg and return type:
    /// module.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    ///
    /// // You can return errors:
    /// module.export_fn(
    ///     "fallible",
    ///     |_, (input,): (Number,)| -> Result<Number, ValueError> {
    ///         if input < 10.into() {
    ///             Ok(input)
    ///         } else {
    ///             Err(ValueError::Other("error!".into()))
    ///         }
    ///     },
    /// );
    ///
    /// // And use a custom error type:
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
    /// module.export_fn(
    ///     "customError",
    ///     |_, (input,): (Number,)| -> Result<Number, MyError> {
    ///         if input < 10.into() {
    ///             Ok(input)
    ///         } else {
    ///             Err(MyError)
    ///         }
    ///     },
    /// );
    /// ```
    pub fn export_fn<F, Args, Out>(
        &mut self,
        name: impl Into<String>,
        function: F,
    ) where
        F: 'static + Fn(&World, Args) -> Out + Send + Sync,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        // Use the naem as the and also attach it to the function for printing
        let name = name.into();
        self.named
            .insert(name.clone(), Function::native(name, function).into());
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

/// Arbitrary data that a user can attach to a world
///
/// Multiple pieces of data can be attached, but data is retrieved by its type,
/// meaning **only one entry can existing for any type**.
#[derive(Clone, Debug, Default)]
struct AppData(
    /// Inner arc is necessary so app data can be shared when a world is cloned
    HashMap<TypeId, Arc<dyn Any + Send + Sync>>,
);

impl AppData {
    fn get<T: Any + Send + Sync>(&self) -> Result<&T, UnknownAppData> {
        let data =
            self.0
                .get(&TypeId::of::<T>())
                .ok_or_else(|| UnknownAppData {
                    type_name: any::type_name::<T>(),
                })?;
        // Downcast can never fail because the key and value are derived from
        // the same original type T
        Ok(data.downcast_ref().expect("Incorrect type for app data"))
    }

    fn set<T: Any + Send + Sync>(
        &mut self,
        data: T,
    ) -> Result<(), DuplicateAppData> {
        use std::collections::hash_map::Entry;
        match self.0.entry(TypeId::of::<T>()) {
            Entry::Vacant(entry) => {
                entry.insert(Arc::new(data));
                Ok(())
            }
            Entry::Occupied(_) => Err(DuplicateAppData {
                type_name: any::type_name::<T>(),
            }),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Engine, Program};
    use std::sync::LazyLock;
    use test_case::test_case;

    static ENGINE: LazyLock<Engine> = LazyLock::new(Engine::default);

    /// Test expression evaluation
    #[test_case("true", true; "literal boolean")]
    #[test_case("3", 3; "literal number")]
    #[test_case("[1, ...[2, 3]]", [1, 2, 3]; "literal array")]
    #[test_case(
        "({ a: 1, b: [2, 3], ...{ c: 'asdf' } })",
        [("a", Value::from(1)), ("b", [2, 3].into()), ("c", "asdf".into())];
        "literal object"
    )]
    #[test_case("1 + 2", 3; "add")]
    #[test_case("1 - 2", -1; "subtract")]
    #[test_case("1 * 2", 2; "multiply")]
    #[test_case("4 / 2", 2; "divide")]
    #[test_case("15 % 4", 3; "modulus")]
    // Property access
    #[test_case("({a:1}).a", 1; "property object")]
    #[test_case("({a:1})['a']", 1; "property object dynamic")]
    #[test_case("({}).a", Value::Undefined; "property object missing")]
    #[test_case("null?.a", Value::Null; "property null optional")]
    #[test_case("null?.['a']", Value::Null; "property null optional dynamic")]
    #[test_case("[1,2,3][2]", 3; "property array")]
    #[test_case("[1,2,3][2.0]", 3; "property array float whole")]
    #[test_case("[1,2,3][2.1]", Value::Undefined; "property array float fract")]
    #[test_case("[1,2,3][-2]", Value::Undefined; "property array float negative")]
    fn expression(expression_source: &str, expected: impl Into<Value>) {
        let program =
            Program::parse(format!("export default {expression_source};"))
                .unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    /// Test statement execution
    #[test_case("const x = 3; export default x;", 3; "declaration")]
    #[test_case(
        "const [a, b, , ...rest] = [1, 2, 3, 4, 5]; \
        export default { a, b, rest };",
        [("a", Value::from(1)), ("b", 2.into()), ("rest", [4, 5].into())];
        "array binding"
    )]
    #[test_case(
        // init expression applies if the undefined is explicit or implied
        "const [a=1, b=2, c] = [undefined]; export default { a, b, c };",
        [("a", 1.into()), ("b", 2.into()), ("c", Value::Undefined)];
        "array binding short"
    )]
    #[test_case(
        "const [a, b] = [1, 2, 3]; export default { a, b };",
        [("a", 1), ("b", 2)];
        "array binding long"
    )]
    #[test_case(
        "const {a, b, ...rest} = {a: 1, b: 2, c: 3}; \
        export default { a, b, rest };",
        [("a", Value::from(1)), ("b", 2.into()), ("rest", [("c", 3)].into())];
        "object binding"
    )]
    #[test_case(
        // init expression applies if the undefined is explicit or implied
        "const {a=1, b=2, c} = {a: undefined}; \
        export default { a, b, c };",
        [("a", 1.into()), ("b", 2.into()), ("c", Value::Undefined)];
        "object binding missing"
    )]
    #[test_case(
        "const {a, b} = {a: 1, b: 2, c: 3}; export default { a, b };",
        [("a", 1), ("b", 2)];
        "object binding extra"
    )]
    fn statement(source: &str, expected: impl Into<Value>) {
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    #[test]
    fn export_named() {
        let source = "
export const x = 3, y = 4;
export const z = x * y;";
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports, Exports::named([("x", 3), ("y", 4), ("z", 12)]));
    }

    /// Spawn a VM to call a function directly
    #[test]
    fn call_direct() {
        let program = Program::parse(
            "
            export function local(...args) {
                return args;
            }
            export const native = Boolean;
            export const bound = ' hi '.trim;
            ",
        )
        .unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();

        // Try each function kind
        let [local, native, bound] =
            exports.into_named(["local", "native", "bound"]);
        let local = local.try_into_function().unwrap();
        let native = native.try_into_function().unwrap();
        let bound = bound.try_into_function().unwrap();
        assert_eq!(world.call(local, [1, 2, 3]).unwrap(), [1, 2, 3].into());
        assert_eq!(world.call(native, [1]).unwrap(), true.into());
        assert_eq!(world.call(bound, [] as [Value; 0]).unwrap(), "hi".into());
    }
}
