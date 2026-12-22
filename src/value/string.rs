use crate::{util::escape, value};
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
    /// Character used to escape other escapees in string literals
    pub(crate) const ESCAPE: char = '\\';
    /// Special characters that can't appear literally in a string
    ///
    /// Each character is mapped to it's replacement. The replacement will
    /// *also* be preceded with a `\`.
    ///
    /// According to MDN, these are the only ones that need it.
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Guide/Numbers_and_strings#string_literals>
    pub(crate) const SPECIAL: &[(char, char)] =
        &[('"', '"'), ('\n', 'n'), ('\\', '\\')];

    /// Extract a string slice containing the entire string
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// Concatenate another string onto the end of this one
    #[must_use]
    pub fn concat(self, source: PetitString) -> Self {
        self.with_mut(|s| s.push_str(&source))
    }

    /// Perform an optimistic mutation (see [`value::with_mut`])
    fn with_mut(self, f: impl FnOnce(&mut String)) -> Self {
        Self(value::with_mut(self.0, f))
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
        write!(f, "\"{}\"", escape(&self.0, Self::ESCAPE, Self::SPECIAL))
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
        Arc::unwrap_or_clone(string.0)
    }
}

impl Add<PetitString> for PetitString {
    type Output = Self;

    /// Perform string concatenation
    fn add(self, rhs: PetitString) -> Self::Output {
        (String::from(&*self.0) + &rhs).into()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use pretty_assertions::assert_eq;
    use test_case::test_case;

    /// Test string stringification
    #[test_case(r"<\>", r#""<\\>""#; "escape backslash")]
    #[test_case("<\n>", r#""<\n>""#; "escape newline")]
    #[test_case(r#"<"">"#, r#""<\"\">""#; "escape quote")]
    fn display(s: &str, expected: &str) {
        let s = PetitString::from(s);
        let actual = format!("{s}");
        assert_eq!(actual, expected);
    }
}
