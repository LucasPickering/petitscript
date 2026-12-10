use std::{
    fmt::{self, Display},
    sync::Arc,
};

/// Extension trait for [`Option`]
pub trait OptionExt<T> {
    /// Map an option with a fallible mapper
    fn try_map<O, E>(
        self,
        f: impl FnOnce(T) -> Result<O, E>,
    ) -> Result<Option<O>, E>;

    /// Return the option if it contains a value, otherwise call a fallible
    /// function `f` and return the result
    fn or_else_try<E>(
        self,
        f: impl FnOnce() -> Result<Option<T>, E>,
    ) -> Result<Option<T>, E>;
}

impl<T> OptionExt<T> for Option<T> {
    fn try_map<O, E>(
        self,
        f: impl FnOnce(T) -> Result<O, E>,
    ) -> Result<Option<O>, E> {
        self.map(f).transpose()
    }

    fn or_else_try<E>(
        self,
        f: impl FnOnce() -> Result<Option<T>, E>,
    ) -> Result<Option<T>, E> {
        match self {
            Some(v) => Ok(Some(v)),
            None => f(),
        }
    }
}

/// Extension trait for [`Result`]
#[cfg(test)]
pub trait ResultExt<T, E> {
    /// Return the value if `Ok`, or panic if `Err`
    ///
    /// Uses the error's `Display` impl instead of `Debug` for printing.
    fn unwrap_display(self) -> T
    where
        E: fmt::Display;
}

#[cfg(test)]
impl<T, E> ResultExt<T, E> for Result<T, E> {
    fn unwrap_display(self) -> T
    where
        E: fmt::Display,
    {
        match self {
            Ok(value) => value,
            Err(error) => panic!("{error:#}"),
        }
    }
}

/// Auto-incremented identifier
///
/// Implementor is a newtype wrapper on an unsigned integer type. Many processes
/// require unique IDs (e.g. for AST nodes). Implements of this trait can be
/// auto-generated with [`IdGenerator`].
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

/// [`Display`] a slice as `[a,b,c]`
pub struct DisplaySlice<'a, T>(pub &'a [T]);

impl<T: Display> Display for DisplaySlice<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "[")?;
        for (i, element) in self.0.iter().enumerate() {
            if i > 0 {
                write!(f, ",")?;
            }
            write!(f, "{element}")?;
        }
        write!(f, "]")?;
        Ok(())
    }
}

/// Perform an optimistic mutation on a value in an `Arc`
///
/// If this is the only reference to the Arc, it will be mutated in place and
/// returned. Otherwise, the inner value will be cloned, mutated, and wrapped
/// in a new `Arc`.
pub fn with_mut<T: Clone>(mut arc: Arc<T>, f: impl FnOnce(&mut T)) -> Arc<T> {
    if let Some(value) = Arc::get_mut(&mut arc) {
        // If we're the only owner of the arc, we can mutate in place
        f(value);
        arc
    } else {
        // The arc is aliased; we have to clone the contents before mutating
        let mut value = (*arc).clone();
        f(&mut value);
        Arc::new(value)
    }
}
