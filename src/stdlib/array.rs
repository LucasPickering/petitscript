//! Standard library functions related to arrays. This includes the `Array`
//! module and its prototype

use crate::{
    Value,
    environment::Prototype,
    value::{Array, function::BoundFunction},
};

/// Define all prototype functions for the `Array` type.
pub fn prototype() -> Prototype {
    let mut prototype = Prototype::default();
    prototype.declare("includes", BoundFunction::new(includes));
    prototype
}

/// `Array.includes`
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Array/includes>
fn includes(this: Array, element: Value) -> bool {
    this.contains(&element)
}
