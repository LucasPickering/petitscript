//! Code execution and evaluation

use crate::{
    asm::Program,
    environment::Environment,
    error::{RuntimeError, UnknownAppData},
    module::Exports,
    util::assert_send_sync,
    value::{Value, function::Function},
    vm::VirtualMachine,
};
use std::any::{self, Any};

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
/// [native functions](crate#native-modules), so you can use it to share
/// contextual data with native functions. See the [example in the crate
/// root](crate#app-data).
#[derive(Clone, Debug)]
pub struct World {
    /// Globals, prototypes, and native modules
    environment: Environment,
    /// Program we'll be executing
    program: Program,
}

assert_send_sync!(World);

impl World {
    /// Initialize a new world that can execute the given program in the default
    /// environment
    ///
    /// This uses [`Environment::stdlib`] as the execution environment.
    pub fn new(program: Program) -> Self {
        Self::with_env(Environment::stdlib(), program)
    }

    /// Initialize a new world that can execute the given program
    pub fn with_env(environment: Environment, program: Program) -> Self {
        Self {
            environment,
            program,
        }
    }

    /// Get the execution environment
    pub fn environment(&self) -> &Environment {
        &self.environment
    }

    /// Get a reference to the program
    pub fn program(&self) -> &Program {
        &self.program
    }

    /// Get user-defined app data from the environment
    ///
    /// App data is stored and fetched by type, meaning **there can only be one
    /// piece of app data per type**. See
    /// [`EnvironmentBuilder::app_data`](crate::EnvironmentBuilder::app_data)
    /// for more info, and the [example in the crate root](crate#app-data).
    ///
    /// # Errors
    ///
    /// Return [`UnknownAppData`] if there is no app data of type `T`.
    pub fn app_data<T: Any>(&self) -> Result<&T, UnknownAppData> {
        self.environment
            .app_data::<T>()
            .ok_or_else(|| UnknownAppData {
                type_name: any::type_name::<T>(),
            })
    }

    /// Spawn a new [`VirtualMachine`] to execute this program
    pub fn spawn(&self) -> VirtualMachine<'_> {
        VirtualMachine::module(self)
    }

    /// Execute the loaded program and return its exported values
    ///
    /// This will invoke the program from its entrypoint, which is the top of
    /// the root module. The exports from the *root* module only are returned.
    ///
    /// `await` expressions are **not** allowed in this execution. They will
    /// trigger a runtime error.
    ///
    /// # Errors
    ///
    /// Return an error if the execution fails. See [`RuntimeError`] for
    /// possible errors.
    pub fn run(&self) -> Result<Exports, RuntimeError> {
        let mut vm = self.spawn();
        vm.execute_all()?;
        Ok(vm.into_exports())
    }

    /// Execute the loaded program with `await` expressions enabled
    ///
    /// This is the same as [`Self::run`] except that `await` expressions will
    /// be evaluated instead of rejected. PetitScript does not have its own
    /// async runtime, so promises are awaited as regular Rust futures.
    ///
    /// # Errors
    ///
    /// Return an error if the execution fails. See [`RuntimeError`] for
    /// possible errors.
    pub async fn run_async(&self) -> Result<Exports, RuntimeError> {
        let mut vm = self.spawn();
        vm.execute_all_async().await?;
        Ok(vm.into_exports())
    }

    /// Call a function directly
    ///
    /// Invoke a function that was previously returned by this world *or any
    /// other world* running the same program. [See the
    /// example](crate#calling-functions).
    ///
    /// `await` expressions are **not** allowed in this execution. They will
    /// trigger a runtime error.
    ///
    /// # Errors
    ///
    /// Return an error if the function originated from a different program or
    /// if the the execution fails. See [`RuntimeError`] for all possible
    /// errors.
    pub fn call(
        &self,
        function: Function,
        arguments: impl IntoIterator<Item = impl Into<Value>>,
    ) -> Result<Value, RuntimeError> {
        let arguments: Vec<_> = arguments.into_iter().map(Into::into).collect();
        VirtualMachine::call(self, function, arguments)
    }

    /// Call a function directly with `await` expressions enabled
    ///
    /// This is the same as [`Self::call`] except that `await` expressions will
    /// be evaluated instead of rejected. PetitScript does not have its own
    /// async runtime, so promises are awaited as regular Rust futures.
    ///
    /// # Errors
    ///
    /// Return an error if the function originated from a different program or
    /// if the the execution fails. See [`RuntimeError`] for all possible
    /// errors.
    pub async fn call_async(
        &self,
        function: Function,
        arguments: impl IntoIterator<Item = impl Into<Value>>,
    ) -> Result<Value, RuntimeError> {
        let arguments: Vec<_> = arguments.into_iter().map(Into::into).collect();
        VirtualMachine::call_async(self, function, arguments).await
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Program;
    use test_case::test_case;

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
        let world = World::new(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.into_default().unwrap(), expected.into());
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
        let world = World::new(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.into_default().unwrap(), expected.into());
    }

    #[test]
    fn export_named() {
        let source = "
export const x = 3, y = 4;
export const z = x * y;";
        let program = Program::parse(source).unwrap();
        let world = World::new(program);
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
        let world = World::new(program);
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
