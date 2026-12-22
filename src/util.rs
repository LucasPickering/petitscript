//! General utilities

pub mod indent;

/// Auto-incremented identifier
///
/// Implementor is a newtype wrapper on an unsigned integer type. Many processes
/// require unique IDs (e.g. for AST nodes).
///
/// The internal integer type should be as small as possible while still fitting
/// the highest reasonable ID. In most cases, `u16` is sufficient.
///
/// Implement this with [`impl_id`].
pub trait Id: Copy {
    /// Get the initial
    ///
    /// This *could* just use `Default`, but then it would allow external
    /// consumers of the crate to create IDs. This trait is private, so it
    /// restricts ID creation just to crate code. ID types can choose to
    /// implement `Default`, but it should not be implemented for ID types that
    /// are exposed externally.
    const INITIAL: Self;

    /// Increment *this* ID, returning the **previous** value
    #[must_use]
    fn increment(&mut self) -> Self;
}

/// Implement [`Id`] for a newtype wrapping an unsigned integer
macro_rules! impl_id {
    ($type:ty) => {
        impl $crate::util::Id for $type {
            const INITIAL: Self = Self(0);

            fn increment(&mut self) -> Self {
                let old = *self;
                self.0 += 1;
                old
            }
        }
    };
}
pub(crate) use impl_id;

/// Escape special characters in the given string
///
/// Each special character is a `(from, to)` pair. Each occurrence of a `from`
/// will be replaced with `{escape}{to}`.
pub fn escape(s: &str, escape: char, special: &[(char, char)]) -> String {
    let mut buf = String::with_capacity(s.len());
    // This could be faster by pushing unescaped parts in chunks
    for c in s.chars() {
        if let Some(replacement) = special
            .iter()
            .find_map(|(from, to)| (*from == c).then_some(to))
        {
            buf.push(escape);
            buf.push(*replacement);
        } else {
            buf.push(c);
        }
    }
    buf
}

#[cfg(test)]
mod tests {
    #[test]
    fn escape() {
        assert_eq!(super::escape("\n", '\\', &[('\n', 'n')]), "\\n");
    }
}
