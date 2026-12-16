//! Structures for declaring and accessing variables. This is an internal
//! module, not exposed to users.

use crate::{
    World,
    ast::Identifier,
    value::{
        FromPetitArgs, Function, IntoPetitResult, Value, ValueType,
        function::BoundFunction,
    },
};
use indexmap::IndexMap;

/// Global immutable environment
///
/// This is defined one when an engine is initialized and shared among all
/// worlds and fibers. The global environment includes only the PetitScript
/// standard library. All user-provided native functions must be defined in
/// separate modules.
///
/// After construction, this should always be wrapped in an `Arc` so it can be
/// shared cheaply.
#[derive(Debug, Default)]
pub struct GlobalEnvironment {
    /// Values bound by name
    bindings: IndexMap<Identifier, Value>,
    /// A set of bindings scoped to a particular type, such as `Array.map`.
    /// Prototypes are restricted to only storing functions, as there is no use
    /// for constants in the prototype. Prototypes cannot be extended or
    /// modified by users, so this exists only in the global environment.
    prototypes: IndexMap<ValueType, Prototype>,
}

impl GlobalEnvironment {
    /// Declare a single name in this scope and bind it to a value
    pub fn declare(
        &mut self,
        identifier: impl Into<Identifier>,
        value: impl Into<Value>,
    ) {
        self.bindings.insert(identifier.into(), value.into());
    }

    /// Declare a native function in this scope
    pub fn declare_fn<F, Args, Out>(
        &mut self,
        identifier: impl Into<Identifier>,
        function: F,
    ) where
        F: 'static + Fn(&World, Args) -> Out + Send + Sync,
        Args: FromPetitArgs,
        Out: IntoPetitResult,
    {
        let identifier = identifier.into();
        let function = Function::native(identifier.as_str(), function);
        self.bindings.insert(identifier, Value::from(function));
    }

    /// Set the entire prototype for a single type
    ///
    /// If the type already has a prototype defined, panic as that's a bug.
    pub fn declare_prototype(
        &mut self,
        value_type: ValueType,
        prototype: Prototype,
    ) {
        let inserted = self.prototypes.insert(value_type, prototype);
        assert!(
            inserted.is_none(),
            "Prototype already defined for type {value_type}"
        );
    }

    /// Get a global value by name
    pub fn get(&self, identifier: &Identifier) -> Option<&Value> {
        self.bindings.get(identifier)
    }

    /// Get a function definition from a specific type's prototype
    pub fn get_prototype(
        &self,
        value_type: ValueType,
        name: &str,
    ) -> Option<&BoundFunction> {
        self.prototypes
            .get(&value_type)
            .and_then(|prototype| prototype.0.get(name))
    }
}

/// A set of functions accessible to all values of a single type. Each of these
/// functions must be bound to a value before being called. As such, the
/// included native functions must point to a bound function, not a static one.
#[derive(Clone, Debug, Default)]
pub struct Prototype(IndexMap<String, BoundFunction>);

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
