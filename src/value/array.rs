//! Arrays and objects

use crate::{
    util::indent::{DisplayIndent, Indent, Indenter, Repeat, impl_display},
    value::{self, Value},
};
use std::{fmt, ops::Deref, sync::Arc};

/// A reference-counted immutable ordered collection of values.
///
/// Because arrays are immutable, any operation "modifying" it actually
/// consumes the array and returns a new one. However, the container uses
/// optimistic mutation. If no other references to the consumed array exist,
/// the array will be mutated in place and returned. This makes modifying
/// functions very fast for most use cases.
#[derive(Clone, Debug, Default, PartialEq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Array(Arc<Vec<Value>>);

impl Array {
    /// Create a new empty array
    pub fn new() -> Self {
        Self::default()
    }

    /// Append a single value to the end of the array
    ///
    /// ```
    /// # use petitscript::value::Array;
    /// assert_eq!(Array::new().push(1), [1].into());
    /// ```
    #[must_use]
    pub fn push(self, value: impl Into<Value>) -> Self {
        self.with_mut(|vec| vec.push(value.into()))
    }

    /// Insert all elements from another array into this one
    ///
    /// ```
    /// # use petitscript::value::Array;
    /// assert_eq!(Array::new().push(1).concat([2, 3].into()), [1, 2, 3].into());
    /// ```
    #[must_use]
    pub fn concat(self, other: Self) -> Self {
        // If we're the sole owner of the other object, we can move the items
        // out. Otherwise we have to clone them over
        match Arc::try_unwrap(other.0) {
            // If this object is empty, and we now own the other one, just point
            // to its buffer and avoid all copies. This optimizes for a common
            // pattern {...obj1, field: "value"}, to avoid repeated allocations
            Ok(other) if self.0.is_empty() => self.with_mut(|vec| *vec = other),
            // We own the other one, so we can move each inner item into our
            // buffer without cloning
            Ok(other) => self.with_mut(|vec| vec.extend(other)),
            // Other object is shared (uncommon case) - we need to clone all its
            // contents
            Err(other) => {
                self.with_mut(|vec| vec.extend(other.iter().cloned()))
            }
        }
    }

    /// Get an owned vector from this array
    ///
    /// If this is the only reference to the underlying vector, it will be moved
    /// out without cloning or allocation. If there are other references, a
    /// new vector is allocated.
    pub fn into_vec(self) -> Vec<Value> {
        Arc::unwrap_or_clone(self.0)
    }

    /// Perform an optimistic mutation (see [`value::with_mut`])
    fn with_mut(self, f: impl FnOnce(&mut Vec<Value>)) -> Self {
        Self(value::with_mut(self.0, f))
    }
}

impl Deref for Array {
    type Target = [Value];

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl<const N: usize, T: Into<Value>> From<[T; N]> for Array {
    fn from(value: [T; N]) -> Self {
        value.into_iter().map(T::into).collect()
    }
}

impl<T: Into<Value>> From<Vec<T>> for Array {
    fn from(value: Vec<T>) -> Self {
        value.into_iter().map(T::into).collect()
    }
}

impl DisplayIndent for &Array {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        let elements = self.0.as_slice();
        if ind.formatter.alternate() {
            ('[', Indent::new(elements, ","), ']').fmt(ind)
        } else {
            ('[', Repeat::new(elements, ", "), ']').fmt(ind)
        }
    }
}

// Impl Display based on DisplayIndent
impl_display!(Array);

impl<V: Into<Value>> FromIterator<V> for Array {
    fn from_iter<T: IntoIterator<Item = V>>(iter: T) -> Self {
        Self(Arc::new(iter.into_iter().map(V::into).collect()))
    }
}

impl IntoIterator for Array {
    type Item = Value;
    type IntoIter = <Vec<Value> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        Arc::unwrap_or_clone(self.0).into_iter()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use pretty_assertions::assert_eq;
    use test_case::test_case;

    /// Test object stringification
    #[test_case([] as [Value; 0], "[]", false; "empty")]
    #[test_case([1, 2, 3], "[1, 2, 3]", false; "compact")]
    #[test_case(
        [1, 2, 3],
        "[
  1,
  2,
  3,
]",
        true;
        "pretty"
    )]
    #[test_case(
        [Value::from(1), [2, 3].into()],
        "[
  1,
  [
    2,
    3,
  ],
]",
        true;
        "nested pretty"
    )]
    fn display(array: impl Into<Array>, expected: &str, pretty: bool) {
        let array = array.into();
        let actual = if pretty {
            format!("{array:#}")
        } else {
            format!("{array}")
        };
        assert_eq!(actual, expected);
    }
}
