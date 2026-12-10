use crate::util;
use std::{
    borrow::Cow,
    fmt::{self, Display},
    ops::{Add, Deref},
    sync::Arc,
};

/// A reference-counted immutable string
///
/// Because strings are immutable, any operation "modifying" it actually
/// consumes the string and returns a new one. However, the container uses
/// optimistic mutation. If no other references to the consumed string exist,
/// the string will be mutated in place and returned. This makes modifying
/// functions very fast for most use cases.
#[derive(Clone, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct PetitString(Arc<String>);

impl PetitString {
    /// Extract a string slice containing the entire string
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// Concatenate another string onto the end of this one
    #[must_use]
    pub fn concat(self, source: PetitString) -> Self {
        self.with_mut(|s| s.push_str(&source))
    }

    /// Perform an optimistic mutation (see [`util::with_mut`])
    fn with_mut(self, f: impl FnOnce(&mut String)) -> Self {
        Self(util::with_mut(self.0, f))
    }
}

impl AsRef<str> for PetitString {
    fn as_ref(&self) -> &str {
        &self.0
    }
}

impl Deref for PetitString {
    type Target = str;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl Display for PetitString {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // TODO escape quotes
        write!(f, "\"{}\"", self.0)
    }
}

impl From<char> for PetitString {
    fn from(value: char) -> Self {
        Self(value.to_string().into())
    }
}

impl From<&str> for PetitString {
    fn from(value: &str) -> Self {
        Self(Arc::new(value.into()))
    }
}

impl From<Cow<'_, str>> for PetitString {
    fn from(value: Cow<'_, str>) -> Self {
        Self(Arc::new(value.into_owned()))
    }
}

impl From<String> for PetitString {
    fn from(value: String) -> Self {
        Self(value.into())
    }
}

impl From<PetitString> for String {
    fn from(string: PetitString) -> Self {
        // It'd be nice to be able to reuse the allocated string if we own the
        // last copy of the wrapping Arc, but I can't find a way to do that
        // since str is unsized, so we have to clone all the data
        // TODO take another stab at this
        string.as_str().to_owned()
    }
}

impl Add<PetitString> for PetitString {
    type Output = Self;

    /// Perform string concatenation
    fn add(self, rhs: PetitString) -> Self::Output {
        (String::from(&*self.0) + &rhs).into()
    }
}
