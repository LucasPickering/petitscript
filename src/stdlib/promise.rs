//! Standard library functions related to promises.

use crate::{
    Value, World,
    module::ModuleBuilder,
    value::{Object, Promise},
};

/// `Promise` module
pub fn module() -> Object {
    ModuleBuilder::new()
        .function("resolve", resolve)
        .into_object()
}

/// `Promise.resolve`: Create a promise that immediately resolves to the given
/// value
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Promise/resolve>
fn resolve(_: &World, value: Value) -> Promise {
    Promise::resolved(value)
}
