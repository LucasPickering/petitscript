//! Stringify complex values with indentation

use std::{borrow::Cow, fmt};

/// Wrapper around [`fmt::Formatter`] that enables incremented indenting
///
/// This doesn't apply any indenting itself. It just allows [`DisplayIndent`]
/// implementations to track and check the indentation level so they can insert
/// indentation as needed. [`Indent`] does the actual indentation.
pub struct Indenter<'a, 'f> {
    pub formatter: &'a mut fmt::Formatter<'f>,
    /// How many levels deep we currently are in an indentation tree
    indent_level: usize,
    /// Indentation string, e.g. `"  "`
    indentation: &'a str,
}

impl<'a, 'f> Indenter<'a, 'f> {
    pub fn new(
        formatter: &'a mut fmt::Formatter<'f>,
        indentation: &'a str,
    ) -> Self {
        Self {
            formatter,
            indent_level: 0,
            indentation,
        }
    }

    /// Write the current indentation
    fn indent(&mut self) -> fmt::Result {
        for _ in 0..self.indent_level {
            write!(self.formatter, "{}", self.indentation)?;
        }
        Ok(())
    }
}

/// A variant of `Display` that accepts an [`Indenter`]
///
/// The indenter allows the implementation to increase indentation (when
/// entering a new block), decrease it (when exiting a block), and insert
/// indentation (on a new line).
///
/// `fmt` takes an owned `self` so that it can be implemented for iterators. For
/// most types, implement this on `&T`.
pub trait DisplayIndent {
    /// Format this value into the output, possibly with indentation
    ///
    /// Normally I like full words for variable names, but I cannot spell
    /// `indenter` correctly so I abbreviated it :)
    fn fmt(self, ind: &mut Indenter) -> fmt::Result;
}

/// Add an extra `\` before each escapable character
#[derive(Debug)]
pub struct Escape<'a> {
    s: &'a str,
    chars: &'a [char],
}

impl<'a> Escape<'a> {
    pub fn new(s: &'a str, chars: &'a [char]) -> Self {
        Self { s, chars }
    }
}

impl DisplayIndent for Escape<'_> {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        for c in self.s.chars() {
            if self.chars.contains(&c) {
                '\\'.fmt(ind)?;
            }
            c.fmt(ind)?;
        }
        Ok(())
    }
}

/// Print a sequence of values separated by a delimiter
///
/// Print a newline and indentation before each item. A newline will be printed
/// before the first item and after the last. The delimiter will be printed
/// after each item *including the last*. This includes the final delimiter
/// because the trailing comma is nice on object literals.
///
/// `I` is typically `&[T]`.
pub struct Indent<'a, I> {
    items: I,
    delimiter: &'a str,
}

impl<'a, I> Indent<'a, I> {
    pub fn new(items: I, delimiter: &'a str) -> Self {
        Self { items, delimiter }
    }
}

impl<I> DisplayIndent for Indent<'_, I>
where
    I: IntoIterator,
    I::Item: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        let mut empty = true;
        ind.indent_level += 1;
        for item in self.items {
            empty = false;
            Newline.fmt(ind)?;
            item.fmt(ind)?;
            write!(ind.formatter, "{}", self.delimiter)?;
        }
        ind.indent_level -= 1;
        // Add a final newline after the last element. This should be back at
        // the original indentation. Prevent newlines in empty blocks.
        if !empty {
            Newline.fmt(ind)?;
        }
        Ok(())
    }
}

/// Print a newline and subsequent indentation
pub struct Newline;

impl DisplayIndent for Newline {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        // Every new line should start with indentation
        writeln!(ind.formatter)?;
        ind.indent()
    }
}

/// Print a sequence of values separated by a delimiter
///
/// `I` is typically `&[T]`.
///
/// By default, the delimiter is *not* emitted after the last element. Call
/// [`Repeat::with_trailing`] to emit it.
///
/// If each item should be on its own line with indentation, use [`Indent`]
/// instead.
pub struct Repeat<'a, I> {
    items: I,
    delimiter: &'a str,
    /// Emit the delimiter after the final item?
    include_trailing: bool,
}

impl<'a, I> Repeat<'a, I> {
    pub fn new(items: I, delimiter: &'a str) -> Self {
        Self {
            items,
            delimiter,
            include_trailing: false,
        }
    }

    /// Enable/disable the trailing delimiter
    pub fn with_trailing(mut self, trailing: bool) -> Self {
        self.include_trailing = trailing;
        self
    }
}

impl<I> DisplayIndent for Repeat<'_, I>
where
    I: IntoIterator,
    I::Item: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        let mut iter = self.items.into_iter().peekable();
        // for loop doesn't work with peekable()
        while let Some(item) = iter.next() {
            item.fmt(ind)?;
            if self.include_trailing || iter.peek().is_some() {
                self.delimiter.fmt(ind)?;
            }
        }
        Ok(())
    }
}

impl<T> DisplayIndent for &Box<T>
where
    for<'a> &'a T: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (**self).fmt(ind)
    }
}

impl<T> DisplayIndent for &Option<T>
where
    for<'a> &'a T: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.as_ref().fmt(ind)
    }
}

impl<T: DisplayIndent> DisplayIndent for Option<T> {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            Some(value) => value.fmt(ind),
            None => Ok(()),
        }
    }
}

// I was struggling to write the macro to do this so here we go!
impl<T0, T1> DisplayIndent for (T0, T1)
where
    T0: DisplayIndent,
    T1: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.0.fmt(ind)?;
        self.1.fmt(ind)?;
        Ok(())
    }
}

impl<T0, T1, T2> DisplayIndent for (T0, T1, T2)
where
    T0: DisplayIndent,
    T1: DisplayIndent,
    T2: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.0.fmt(ind)?;
        self.1.fmt(ind)?;
        self.2.fmt(ind)?;
        Ok(())
    }
}

impl<T0, T1, T2, T3> DisplayIndent for (T0, T1, T2, T3)
where
    T0: DisplayIndent,
    T1: DisplayIndent,
    T2: DisplayIndent,
    T3: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.0.fmt(ind)?;
        self.1.fmt(ind)?;
        self.2.fmt(ind)?;
        self.3.fmt(ind)?;
        Ok(())
    }
}

impl<T0, T1, T2, T3, T4> DisplayIndent for (T0, T1, T2, T3, T4)
where
    T0: DisplayIndent,
    T1: DisplayIndent,
    T2: DisplayIndent,
    T3: DisplayIndent,
    T4: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.0.fmt(ind)?;
        self.1.fmt(ind)?;
        self.2.fmt(ind)?;
        self.3.fmt(ind)?;
        self.4.fmt(ind)?;
        Ok(())
    }
}

impl<T0, T1, T2, T3, T4, T5> DisplayIndent for (T0, T1, T2, T3, T4, T5)
where
    T0: DisplayIndent,
    T1: DisplayIndent,
    T2: DisplayIndent,
    T3: DisplayIndent,
    T4: DisplayIndent,
    T5: DisplayIndent,
{
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.0.fmt(ind)?;
        self.1.fmt(ind)?;
        self.2.fmt(ind)?;
        self.3.fmt(ind)?;
        self.4.fmt(ind)?;
        self.5.fmt(ind)?;
        Ok(())
    }
}

/// Implement [`DisplayIndent`] as a passthrough to [`Display`]
macro_rules! impl_display_indent {
    ($type:ty) => {
        impl $crate::util::indent::DisplayIndent for $type {
            fn fmt(
                self,
                ind: &mut $crate::util::indent::Indenter,
            ) -> fmt::Result {
                write!(ind.formatter, "{self}")
            }
        }
    };
}
pub(crate) use impl_display_indent;

impl_display_indent!(bool);
impl_display_indent!(char);
impl_display_indent!(f64);
impl_display_indent!(&str);
impl_display_indent!(&String);
impl_display_indent!(Cow<'_, str>);

/// Implement [`Display`](std::fmt::Display) on a type that implements
/// [`DisplayIndent`]
///
/// It would be great to do this with a blanket impl, but that's not possible
/// because `Display` is a foreign trait
macro_rules! impl_display {
    ($type:ty) => {
        impl std::fmt::Display for $type {
            fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
                let mut indenter = Indenter::new(f, "  ");
                DisplayIndent::fmt(self, &mut indenter)
            }
        }
    };
}
pub(crate) use impl_display;
