//! Standard library functions related to objects.

use crate::{
    Value, World,
    module::ModuleBuilder,
    value::{Array, Object, PetitString},
};

/// `Object` module
pub fn module() -> Object {
    ModuleBuilder::new()
        .function("entries", entries)
        .function("hasOwn", has_own)
        .function("keys", keys)
        .function("values", values)
        .into_object()
}

/// `Object.entries`: get the entries of an object as an array of `[[key,
/// value]]`
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object/entries>
fn entries(_: &World, object: Object) -> Array {
    object
        .into_iter()
        .map(|(k, v)| Array::from([k.into(), v]))
        .collect()
}

/// `Object.hasOwn`: check if an object contains a key
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object/hasOwn>
fn has_own(_: &World, (object, key): (Object, PetitString)) -> bool {
    object.get(&key).is_some()
}

/// `Object.keys`: get the keys of an object as an array
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object/keys>
fn keys(_: &World, object: Object) -> Array {
    object.into_keys().map(Value::from).collect()
}

/// `Object.values`: get the values of an object as an array
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object/values>
fn values(_: &World, object: Object) -> Array {
    object.into_values().collect()
}
