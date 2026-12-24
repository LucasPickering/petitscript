//! Execution environment: globals, modules, and app data

use crate::{
    Exports, NativeModuleName, World,
    ast::Identifier,
    module::ModuleBuilder,
    stdlib,
    util::{MaybeSend, assert_send_sync, dyn_send_bound},
    value::{
        FromPetitArgs, Function, IntoPetitResult, Value, ValueType,
        function::BoundFunction,
    },
};
use std::{
    any::{Any, TypeId},
    collections::HashMap,
    fmt::Debug,
    sync::Arc,
};

/// A definiton of runtime values, functions, and data available to programs
///
/// - Global constants and functions (e.g. `Boolean` and `Object.entries`)
/// - Prototypes (e.g. `"hello".trim()`)
/// - [Native modules](crate#native-modules)
/// - [App data](crate#app-data)
///
/// Once built, an environment cannot be modified, but it can be cloned cheaply.
/// You can extend an existing environment by building a new one based on it
/// (see [`Environment::fork`]).
#[derive(Clone, Debug)]
pub struct Environment {
    /// The inner env is immutable because of the wrapping pointer
    inner: Arc<EnvironmentInner>,
}

assert_send_sync!(Environment);

impl Environment {
    /// Create an empty [`EnvironmentBuilder`]
    ///
    /// Use this to construct your own environment from scratch.
    ///
    /// <div class="warning">
    ///
    /// By default, [`EnvironmentBuilder`] does not include the PetitScript
    /// standard library in the built environment. Use [`Environment::stdlib`]
    /// to get the default environment with the standard library. If you want
    /// to customize on top of stdlib, use `Environment::stdlib().fork()`.
    ///
    /// </div>
    pub fn builder() -> EnvironmentBuilder {
        EnvironmentBuilder::new(EnvironmentInner::default())
    }

    /// Create a new [`EnvironmentBuilder`] based on this environment
    ///
    /// Environments form a linked list when forked, allowing the child to be
    /// mutated while the parent remains immutable and shared. You can fork as
    /// many times as you want, but keep in mind that each new level of forking
    /// will impose a small runtime performance penalty for global lookups.
    ///
    /// # Examples
    ///
    /// Add a custom global constant on top of the standard library:
    ///
    /// ```
    /// # use petitscript::{Environment, Program, World};
    /// let env = Environment::stdlib().fork().global("RANDOM", 4).build();
    /// let program = Program::parse("export default RANDOM;").unwrap();
    /// let exports = World::with_env(env, program).run().unwrap();
    /// assert_eq!(exports.into_default(), Some(4.into()));
    /// ```
    ///
    /// You can fork multiple times to create multiple levels of customization:
    ///
    /// ```
    /// # use petitscript::{Environment, Program, World};
    /// # use std::sync::Arc;
    /// let parent = Environment::stdlib().fork().global("FOO", 1).build();
    ///
    /// // Wrap the program in Arc so it can be shared across worlds
    /// let program = Program::parse("export default FOO + BAR;").unwrap();
    ///
    /// // The children share the parent, but can diverge:
    /// let child1 = parent.fork().global("BAR", 2).build();
    /// let exports1 = World::with_env(child1, program.clone()).run().unwrap();
    /// assert_eq!(exports1.into_default(), Some(3.into()));
    ///
    /// let child2 = parent.fork().global("BAR", 20).build();
    /// let exports2 = World::with_env(child2, program).run().unwrap();
    /// assert_eq!(exports2.into_default(), Some(21.into()));
    /// ```
    pub fn fork(&self) -> EnvironmentBuilder {
        EnvironmentBuilder::new(EnvironmentInner {
            parent: Some(self.clone()),
            ..Default::default()
        })
    }

    /// Get an environment with the [PetitScript standard library](https://petitscript.lucaspickering.me/stdlib.html)
    ///
    /// The standard library environment is cached such that only the first call
    /// to this *per thread* will create a new environment. Subsequent calls
    /// will share that environment.
    ///
    /// With the `send` crate feature enabled, the same environment will be
    /// shared across all threads.
    pub fn stdlib() -> Self {
        stdlib::stdlib()
    }

    /// Get app data of type `T` from the environment
    pub(crate) fn app_data<T: Any>(&self) -> Option<&T> {
        self.get_recursive(|env| {
            let data = env.app_data.get(&TypeId::of::<T>())?;
            // Downcast can never fail because the key and value are derived
            // from the same original type T
            Some(
                (&**data as &dyn Any)
                    .downcast_ref()
                    .expect("Incorrect type for app data"),
            )
        })
    }

    /// Get a global value/function by name
    pub(crate) fn global(&self, identifier: &Identifier) -> Option<&Value> {
        self.get_recursive(|env| env.globals.get(identifier))
    }

    /// Get a function definition from a specific type's prototype
    pub(crate) fn prototype(
        &self,
        value_type: ValueType,
        name: &str,
    ) -> Option<&BoundFunction> {
        self.get_recursive(|env| {
            env.prototypes
                .get(&value_type)
                .and_then(|prototype| prototype.0.get(name))
        })
    }

    /// Get a reference to a registered native module by its name
    pub(crate) fn module(&self, name: &NativeModuleName) -> Option<&Exports> {
        self.get_recursive(|env| env.modules.get(name))
    }

    /// Get a value from this environment via an accessor. If not present, check
    /// the parent recursively
    ///
    /// *All* accessor methods should use this to ensure access walks up the
    /// inheritance chain to the root.
    fn get_recursive<T>(
        &self,
        f: impl Fn(&EnvironmentInner) -> Option<&T>,
    ) -> Option<&T> {
        let mut env = self;
        // Walk up the linked list until we find a match or hit the root.
        // This could also be expressed with recursive calls, but my intuition
        // is that a loop is (much) faster.
        loop {
            if let Some(out) = f(&env.inner) {
                return Some(out);
            } else if let Some(parent) = &env.inner.parent {
                env = parent; // Recursion!!
            } else {
                return None; // End of the line
            }
        }
    }
}

/// Inner data for an environment
///
/// The parent wraps this in an `Arc`.
#[derive(Debug, Default)]
struct EnvironmentInner {
    /// Parent environment in the linked list
    parent: Option<Environment>,

    /// Arbitrary user-defined data attached to this world
    app_data: HashMap<TypeId, Box<dyn_send_bound!(Any)>>,
    /// Values bound by name
    globals: HashMap<Identifier, Value>,
    /// Native modules registered by the user
    ///
    /// This is the only way to provide named module imports. All other imports
    /// must be by relative path.
    modules: HashMap<NativeModuleName, Exports>,
    /// A set of bindings scoped to a particular type, such as `Array.map`
    ///
    /// Prototypes are restricted to only storing functions, as there is no use
    /// for constants in the prototype. Prototypes cannot be extended or
    /// modified by users, so this exists only in the environment.
    prototypes: HashMap<ValueType, Prototype>,
}

/// Builder struct for [`Environment`]
///
/// This is the only way to mutate an `Environment`. Once it's built, it
/// becomes immutable. An empty builder is constructed via
/// [`Environment::builder`]. A builder can be made based on an existing
/// environment via [`Environment::fork`].
#[must_use]
#[derive(Debug)]
pub struct EnvironmentBuilder {
    /// A mutable environment under construction
    inner: EnvironmentInner,
}

impl EnvironmentBuilder {
    fn new(inner: EnvironmentInner) -> Self {
        Self { inner }
    }

    /// Finalize the constructed [`Environment`]
    pub fn build(self) -> Environment {
        Environment {
            inner: Arc::new(self.inner),
        }
    }

    /// Attach arbitrary data of a statically known type to this environment
    ///
    /// This data will be accessible to all programs executed in this
    /// environment.
    ///
    /// App data is keyed by its type, meaning **only one instance of any given
    /// type can be stored.** If there's already app data registered for type
    /// `T`, the existing value will be **overwritten**.
    ///
    /// See the [example in the crate root](crate#app-data).
    pub fn app_data<T: Any + Debug + MaybeSend>(mut self, data: T) -> Self {
        self.inner
            .app_data
            .insert(TypeId::of::<T>(), Box::new(data));
        self
    }

    /// Declare a global constant
    pub fn global(
        mut self,
        identifier: impl Into<Identifier>,
        value: impl Into<Value>,
    ) -> Self {
        self.inner.globals.insert(identifier.into(), value.into());
        self
    }

    /// Declare a global native function
    pub fn global_fn<F, Args, Out>(
        mut self,
        identifier: impl Into<Identifier>,
        function: F,
    ) -> Self
    where
        F: 'static + Fn(&World, Args) -> Out + Send + Sync,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        let identifier = identifier.into();
        let function = Function::native(identifier.as_str(), function);
        self.inner.globals.insert(identifier, Value::from(function));
        self
    }

    /// Register a [native module](crate#native-modules)
    ///
    /// <div class="warning">
    ///
    /// This accepts any value that implements `Into<NativeModuleName>` as the
    /// module name, which includes `&'static str` (a string literal). That
    /// conversion **panics** if the name is invalid. Because the string is
    /// defined statically, the panic is very easy to catch and fix. If you
    /// want to build the name dynamically or handle the parse error yourself,
    /// use [`str::parse`].
    ///
    /// </div>
    ///
    /// Native modules allow you to expose Rust functions to PetitScript code.
    /// You can do this by customizing the `Environment` that your `World`
    /// is constructed with.
    ///
    /// # Example
    ///
    /// PetitScript's standard library has no random library, so here's an
    /// example of a random number generator:
    ///
    /// ```
    /// use petitscript::{Environment, ModuleBuilder, Program, World};
    /// let module = ModuleBuilder::new()
    ///     // Native functions always take two parameters: the executing World and
    ///     // the args passed from the PS call. The PS args will be packed into a
    ///     // tuple.
    ///     .function("random", |_, ()| {
    ///         // chosen by fair dice roll
    ///         // guaranteed to be random
    ///         4
    ///     });
    /// // Fork from the stdlib environment so we still get the standard library
    /// // If you JUST want your native module available, use Environment::builder()
    /// let env = Environment::stdlib()
    ///     .fork()
    ///     .module("random", module)
    ///     .build();
    ///
    /// let program = Program::parse(
    ///     "import { random } from 'random'; export default random();",
    /// )
    /// .unwrap();
    /// let exports = World::with_env(env, program).run().unwrap();
    /// assert_eq!(exports.into_default(), Some(4.into()));
    /// ```
    ///
    /// See [`ModuleBuilder::function`] for examples of arguments, return types,
    /// and errors.
    ///
    /// And now you can do this:
    ///
    /// ```notrust
    /// import { random } from "random";
    /// const r = random();
    /// ```
    pub fn module(
        mut self,
        name: impl Into<NativeModuleName>,
        module: ModuleBuilder,
    ) -> Self {
        self.inner
            .modules
            .insert(name.into(), module.into_exports());
        self
    }

    /// Set the entire prototype for a single type
    ///
    /// # Panics
    ///
    /// Panic if the type's prototype is already set.
    pub(crate) fn prototype(
        mut self,
        value_type: ValueType,
        prototype: Prototype,
    ) -> Self {
        let inserted = self.inner.prototypes.insert(value_type, prototype);
        assert!(
            inserted.is_none(),
            "Prototype already defined for type {value_type}"
        );
        self
    }
}

/// A set of functions accessible to all values of a single type.
///
/// Each of these functions must be bound to a value before being called. As
/// such, the included native functions must point to a bound function, not a
/// static one.
#[derive(Clone, Debug, Default)]
pub(crate) struct Prototype(HashMap<String, BoundFunction>);

impl Prototype {
    /// Add a function to this prototype
    pub fn declare(
        &mut self,
        name: impl Into<String>,
        function: BoundFunction,
    ) {
        self.0.insert(name.into(), function);
    }
}
