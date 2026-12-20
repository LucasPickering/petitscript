//! Utilities for interacting with source code

use crate::{
    Program,
    ast::NodeId,
    error::{ParseErrors, SourceError},
};
use normalize_path::NormalizePath;
use std::{
    collections::HashMap,
    fmt::{self, Debug, Display},
    fs,
    ops::Range,
    path::{Path, PathBuf},
    sync::Arc,
};

/// File extensions that can be imported as a local module
pub const SOURCE_EXTENSIONS: &[&str] = &["js", "ts"];

/// Source code provider
///
/// This provides PetitScript source code. Source creation loads and stores the
/// full source code, so any fallible processes (e.g. loading from a file)
/// happen during *construction*. Storing the full code could use a lot of
/// memory, but PS programs should generally be small. Storing it makes error
/// reporting later much easier.
///
/// # Cloning
///
/// Cloning is cheap because source code is stored via `Arc<str>`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Source {
    /// Additional variant-specific fields
    kind: SourceKind,
    /// Full source text
    text: Arc<str>,
    /// Byte offset for the first character of each line
    ///
    /// This maps it easy to map between line/column positions and byte
    /// offsets.
    ///
    /// First element (index 0) is the start of the first line (always 0),
    /// second (index 1) is the index *after* the first `\n`, and so on. If
    /// the final character is a `\n`, then **the last index will be
    /// out-of-bounds.**
    ///
    /// # Invariants
    ///
    /// - Values are sorted ascending
    line_starts: Arc<[u32]>,
}

impl Source {
    /// Load source code from a file
    ///
    /// # Errors
    ///
    /// Error if the file can't be read from.
    pub fn file(path: impl AsRef<Path>) -> Result<Self, SourceError> {
        let path = path.as_ref();
        let text = fs::read_to_string(path).map_err(|error| SourceError {
            path: path.to_owned(),
            error,
        })?;
        let name = path.normalize().display().to_string();
        let line_starts = Self::build_line_starts(&text);
        Ok(Self {
            kind: SourceKind::File {
                name,
                path: path.to_owned(),
            },
            text: text.into(),
            line_starts,
        })
    }

    /// Read source code from a string
    ///
    /// By default, raw source cannot import local modules because there is
    /// no path to load modules relative to. To provide an import root path
    /// (e.g. the current working directory), use [`Self::raw_at`].
    pub fn raw(text: impl Into<Arc<str>>) -> Self {
        let text = text.into();
        let line_starts = Self::build_line_starts(&text);
        Self {
            kind: SourceKind::String { import_root: None },
            text,
            line_starts,
        }
    }

    /// Read source code from a string and an import root
    ///
    /// This raw source allows local module imports.
    pub fn raw_at(text: impl Into<Arc<str>>, import_root: PathBuf) -> Self {
        let text = text.into();
        let line_starts = Self::build_line_starts(&text);
        Self {
            kind: SourceKind::String {
                import_root: Some(import_root),
            },
            text,
            line_starts,
        }
    }

    /// Find the start of each line in the text
    fn build_line_starts(text: &str) -> Arc<[u32]> {
        text.char_indices()
            .filter_map(|(i, c)| {
                if i == 0 {
                    Some(0)
                } else if c == '\n' {
                    Some(i as u32 + 1)
                } else {
                    None
                }
            })
            .collect()
    }

    /// Descriptive name for this source
    ///
    /// The name is used in user-facing output (such as errors), so it's
    /// readable rather than specific.
    pub fn name(&self) -> &str {
        match &self.kind {
            SourceKind::String { .. } => "<source>",
            SourceKind::File { name, .. } => name,
        }
    }

    /// Get the path to to the source
    ///
    /// Return `None` if the source isn't a file.
    pub fn path(&self) -> Option<&Path> {
        match &self.kind {
            SourceKind::String { .. } => None,
            SourceKind::File { path, .. } => Some(path),
        }
    }

    /// Get the path to which local imports are relative
    ///
    /// For file sources, this is the source's parent directory. For raw
    /// sources, it's the current working directory.
    pub fn import_root(&self) -> Option<PathBuf> {
        match &self.kind {
            SourceKind::String { import_root } => import_root.clone(),
            SourceKind::File { path, .. } => path.parent().map(Path::to_owned),
        }
    }

    /// Get the source code
    ///
    /// Source code is preloaded during source creation, so this is cheap and
    /// infallible.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// Get an owned `Arc` to the source code
    ///
    /// Source code is preloaded during source creation, so this is cheap and
    /// infallible.
    pub fn text_arc(&self) -> Arc<str> {
        Arc::clone(&self.text)
    }

    /// Parse and compile this source code into a [`Program`]
    ///
    /// The returned program can be executed with
    /// [`Engine::instantiate`](crate::Engine::instantiate). This is an alias
    /// for [`Program::parse`].
    ///
    /// # Errors
    ///
    /// Return an error if the program is syntactically invalid.
    pub fn parse(self) -> Result<Program, ParseErrors> {
        Program::parse(self)
    }

    /// Convert a line/column position in the source text to a byte offset
    ///
    /// `line` and `column` are 1-indexed. Return `None` if the position isn't
    /// in the text.
    pub fn to_offset(&self, line: u32, column: u32) -> Option<u32> {
        // Position is 1-indexed, so a 0 doesn't exist anywhere
        if line == 0 || column == 0 {
            return None;
        }
        let line_start = self.line_starts.get(line as usize - 1)?;
        Some(line_start + column - 1)
    }

    /// Convert a byte offset in the source text to `(line, column)`
    ///
    /// `line` and `column` are 1-indexed. Return `None` if `offset` is greater
    /// than the text length.
    pub fn to_position(&self, offset: u32) -> Option<(u32, u32)> {
        if offset as usize >= self.text.len() {
            return None;
        }

        // The found index will be 0-BASED!!
        let position = match self.line_starts.binary_search(&offset) {
            // The offset is a line start
            Ok(line) => (line as u32 + 1, 1),
            // The index is for the line *after* the target one, so we don't
            // need a +1
            Err(line) => (line as u32, offset - self.line_starts[line - 1] + 1),
        };
        Some(position)
    }
}

impl From<&str> for Source {
    /// Convert a [`&str`] to a raw string source
    fn from(text: &str) -> Self {
        Self::raw(text)
    }
}

impl From<String> for Source {
    /// Convert a [`String`] to a raw string source
    fn from(text: String) -> Self {
        Self::raw(text)
    }
}

/// Descriptor of how a [`Source`] was loaded
#[derive(Clone, Debug, Eq, PartialEq)]
enum SourceKind {
    /// Source code from a string
    String {
        /// Path to which imports are relative
        ///
        /// If `None` (the default), local imports are disallowed in this
        /// source.
        import_root: Option<PathBuf>,
    },
    /// Source code loaded from a file
    File {
        /// Descriptive name derived from the path
        name: String,
        /// Path to the file that this was loaded from
        path: PathBuf,
    },
}

/// Cheap ID for a specific [`Source`] in a [`SourceTable`]
///
/// Sources get aliased by ID because each [`Span`] needs to point to its
/// source, and each AST node needs a span.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub struct SourceId(u16);

impl Display for SourceId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "s{}", self.0)
    }
}

/// A table of [`Source`]s for a single program
///
/// The parser builds, uses, and returns this as a centralized store of all
/// source code that produced a program. Each source (each file typically) is
/// assigned an ID that can be used in [`Span`] throughout the AST.
#[derive(Clone, Debug)]
pub struct SourceTable(HashMap<SourceId, Source>);

impl SourceTable {
    /// Create a new source table with the given root source
    pub fn new(root: Source) -> Self {
        let mut sources = Self::empty();
        sources.insert(root);
        sources
    }

    /// Create an empty source table
    ///
    /// Use this for constructed programs that don't have any source code.
    pub fn empty() -> Self {
        Self(HashMap::new())
    }

    /// Get the ID of the first source in the table
    ///
    /// # Panics
    ///
    /// Panic if the table is empty.
    pub fn root_id(&self) -> SourceId {
        assert!(
            !self.0.is_empty(),
            "Cannot get root ID of empty source table"
        );
        SourceId(0)
    }

    /// Get a source by its unique ID
    ///
    /// # Panics
    ///
    /// Panic if the ID isn't in the table. Any ID returned by
    /// [`SourceTable::insert`] will be valid for that table.
    pub fn get(&self, id: SourceId) -> &Source {
        self.0
            .get(&id)
            .unwrap_or_else(|| panic!("source ID {id} not in table"))
    }

    /// Does the source table contain a file source with the *exact* given path?
    ///
    /// The path will not be normalized/canonicalized/etc.
    pub(crate) fn contains_path(&self, path: &Path) -> bool {
        self.0.values().any(|source| source.path() == Some(path))
    }

    /// Add a new source to the table, returning its new unique ID
    ///
    /// Return an error if the table already has the max number of sources
    /// (256).
    pub(crate) fn insert(&mut self, source: Source) -> SourceId {
        let id = SourceId(self.0.len() as u16);
        self.0.insert(id, source);
        id
    }

    /// Get an iterator over source IDs and sources
    #[cfg(feature = "unstable-debug")]
    pub(crate) fn iter(&self) -> impl Iterator<Item = (&SourceId, &Source)> {
        self.0.iter()
    }

    // TODO delete this
    /// Map a span from byte offsets to lines and columns
    ///
    /// Spans are stored as byte offsets. Mapping to line/column requires
    /// walking over the source's text to count line breaks.
    ///
    /// # Panics
    ///
    /// Panic if the start/end offset is out of bounds of the source's text.
    pub fn qualify(&self, span: Span) -> PositionSpan {
        let source = self.get(span.source_id);
        let (start_line, start_column) = source
            .to_position(span.start_offset)
            .expect("Span start out of bounds");
        let (end_line, end_column) = source
            .to_position(span.end_offset)
            .expect("Span end out of bounds");
        PositionSpan {
            start_line,
            start_column,
            end_line,
            end_column,
        }
    }

    /// Get a span of text from the corresponding source
    ///
    /// # Panics
    ///
    /// Panic if the span's source isn't in the table, or if the start/end
    /// offset is out of bounds of that source's text.
    pub fn span_text(&self, span: Span) -> &str {
        let source = self.get(span.source_id);
        &source.text()[span.as_range()]
    }
}

/// A range of source code, defined as byte offsets
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub struct Span {
    /// ID of the [`Source`] (typically a file) containing the code
    ///
    /// This is just an ID because we create thousands of spans, so we need
    /// this to be cheap. Use [`SourceTable`] to look up the actual source.
    pub source_id: SourceId,
    /// Byte offset for the beginning of this span (inclusive)
    ///
    /// # Invariants
    /// - `<= end_span`
    /// - Points to a character boundary in the source's text
    pub start_offset: u32,
    /// Byte offset for the end of this span (inclusive)
    ///
    /// # Invariants
    /// - `>= start_span`
    /// - Points to a character boundary in the source's text
    pub end_offset: u32,
}

impl Span {
    /// Construct a new span
    pub fn new(
        source_id: SourceId,
        start_offset: u32,
        end_offset: u32,
    ) -> Self {
        Self {
            source_id,
            start_offset,
            end_offset,
        }
    }

    /// Get this span as a `start..end` range for str slicing
    pub fn as_range(self) -> Range<usize> {
        (self.start_offset as usize)..(self.end_offset as usize)
    }
}

/// A range of source code specifies as **1-indexed** line/column
///
/// This format is suitable for error printing.
#[derive(Debug)]
pub struct PositionSpan {
    /// 1-indexed line where the span starts (inclusive)
    pub start_line: u32,
    /// 1-indexed column where the span starts (inclusive)
    pub start_column: u32,
    /// 1-indexed line where the span ends (exclusive)
    pub end_line: u32,
    /// 1-indexed column where the span ends (exclusive)
    pub end_column: u32,
}

/// A table of all spans for each node in the AST
///
/// The parser is responsible for generating this and ensuring every AST node
/// has an entry.
#[derive(Debug, Default)]
pub(crate) struct SpanTable(HashMap<NodeId, Span>);

impl SpanTable {
    /// Get a span from the table, or `None` if the node ID isn't in the table
    pub fn get(&self, id: NodeId) -> Option<Span> {
        self.0.get(&id).copied()
    }

    /// Insert a span into the table
    ///
    /// Panic if the AST node already has an entry. That indicates an ID has
    /// been repeated by the parser which is a bug.
    pub fn insert(&mut self, id: NodeId, span: Span) {
        let inserted = self.0.insert(id, span);
        assert!(
            inserted.is_none(),
            "AST node {id:?} already has an entry in the span table"
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use proptest::property_test;

    /// Property test for `LineMap`
    ///
    /// - Never panics
    /// - `to_offset()` and `to_position()` are inverses. For any given offset,
    ///   converting to position and back gives the original offset.
    /// - `line` and `column` returned by `to_position()` are always `>0`
    /// - If the generated `offset` is out of bounds for the text,
    ///   `to_position()` returns `None`
    #[property_test]
    fn line_map_prop(
        // Offset can be greater than the string length to make sure we cover
        // the out-of-bounds case
        #[strategy = r"[\w\s\p{Cyrillic}]{0,50}"] text: String,
        #[strategy = 0..700u32] offset: u32,
    ) {
        let source = Source::raw(text);
        if offset as usize >= source.text().len() {
            assert_eq!(source.to_position(offset), None);
        } else {
            let (line, column) = source.to_position(offset).unwrap();
            assert!(line > 0, "line should be 1-indexed");
            assert!(column > 0, "column should be 1-indexed");
            assert_eq!(source.to_offset(line, column), Some(offset));
        }
    }
}
