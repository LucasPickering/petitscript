//! The PetitScript standard library

mod array;
mod object;
mod promise;
mod string;

use crate::{
    Environment, World,
    error::RuntimeErrorKind,
    value::{Number, Object, Value, ValueType, function::Varargs},
};
use std::sync::{Arc, LazyLock};

/// An environment with the PS standard library
///
/// This is initialized on the first access and can be shared infinitely after
/// that.
pub static STDLIB: LazyLock<Arc<Environment>> = LazyLock::new(stdlib);

/// Build the standard library
fn stdlib() -> Arc<Environment> {
    Environment::builder()
        .global_fn("Boolean", boolean)
        .global_fn("Number", number)
        .global_fn("String", string::constructor)
        .global("Object", object::module())
        .global("Promise", promise::module())
        .global("console", console())
        .global("JSON", json())
        .prototype(ValueType::String, string::prototype())
        .prototype(ValueType::Array, array::prototype())
        .build()
}

/// Coerce a value to a boolean
fn boolean(_: &World, value: Value) -> bool {
    value.to_bool()
}

/// Coerce a value to a number
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Number#number_coercion>
fn number(_: &World, value: Value) -> Number {
    value.to_number().unwrap_or(Number::NAN)
}

/// `console` module
fn console() -> Object {
    Object::default()
        .insert_fn("debug", console_debug)
        .insert_fn("log", console_log)
}

/// Log values to stdout
fn console_log(_: &World, Varargs(values): Varargs) {
    for (i, value) in values.iter().enumerate() {
        if i > 0 {
            print!(" ");
        }
        // PetitString::Display includes quotes, but we don't want them here
        if let Value::String(s) = value {
            print!("{}", s.as_str());
        } else {
            print!("{value}");
        }
    }
    println!();
}

/// Log values to stdout with their debug format
fn console_debug(_: &World, Varargs(values): Varargs) {
    for (i, value) in values.iter().enumerate() {
        if i > 0 {
            print!(" ");
        }
        print!("{value:?}");
    }
    println!();
}

/// `JSON` module
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/JSON>
pub fn json() -> Object {
    Object::default()
        .insert_fn("parse", json_parse)
        .insert_fn("stringify", json_stringify)
}

/// Stringify a value to JSON
fn json_stringify(_: &World, value: Value) -> String {
    value.to_json()
}

/// Parse a JSON string
fn json_parse(_: &World, input: String) -> Result<Value, RuntimeErrorKind> {
    Value::from_json(&input)
}
