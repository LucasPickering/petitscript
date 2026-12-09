//! Utilities for interacting with source code

use crate::{
    Program,
    ast::NodeId,
    error::{ParseErrors, SourceError},
};
use normalize_path::NormalizePath;
use std::{
    collections::HashMap,
    env,
    fmt::{self, Debug, Display},
    fs,
    ops::Range,
    path::{Path, PathBuf},
    sync::Arc,
};

/// File extensions that can be imported as a local module
pub const SUPPORTED_EXTENSIONS: &[&str] = &["js", "ts"];

/// Source code provider
///
/// This provides PetitScript source code. All variants store the loaded code,
/// so any fallible processes (e.g. loading from a file) happen during
/// *construction*. Storing the full code could use a lot of memory, but PS
/// programs should generally be small. Storing it makes error reporting later
/// much easier.
///
/// # Cloning
///
/// Cloning is cheap because source code is stored via `Arc<str>`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Source {
    /// Source code from a string
    String {
        text: Arc<str>,
        /// Root directory for imports
        ///
        /// Defaults to the current working directory for [`Self::raw`].
        root: PathBuf,
    },
    /// Source code loaded from a file
    File {
        /// Descriptive name derived from the path
        name: String,
        /// Path to the file that this was loaded from
        path: PathBuf,
        /// Full text of the file
        text: Arc<str>,
    },
}

impl Source {
    /// Load source code from a file
    pub fn file(path: impl AsRef<Path>) -> Result<Self, SourceError> {
        let path = path.as_ref();
        let text = fs::read_to_string(path).map_err(|error| SourceError {
            path: path.to_owned(),
            error,
        })?;
        let name = path.normalize().display().to_string();
        Ok(Self::File {
            name,
            path: path.to_owned(),
            text: text.into(),
        })
    }

    /// Read source code from a string
    pub fn raw(text: impl Into<Arc<str>>) -> Self {
        Self::String {
            text: text.into(),
            root: env::current_dir().unwrap(), // TODO handle this error?
        }
    }

    /// Descriptive name for this source
    ///
    /// The name is used in user-facing output (such as errors), so it's
    /// readable rather than specific.
    pub fn name(&self) -> &str {
        match self {
            Self::String { .. } => "<source>",
            Self::File { name, .. } => name,
        }
    }

    /// Get the path to to the source
    ///
    /// Return `None` if the source isn't a file.
    pub fn path(&self) -> Option<&Path> {
        match self {
            Self::String { .. } => None,
            Self::File { path, .. } => Some(path),
        }
    }

    /// Get the source code
    ///
    /// Source code is preloaded during source creation, so this is cheap and
    /// infallible.
    pub fn text(&self) -> &str {
        match self {
            Self::String { text, .. } => text,
            Self::File { text, .. } => text,
        }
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
}

/// Convert a `&str` to [`Source::String`]
impl From<&str> for Source {
    fn from(text: &str) -> Self {
        Self::raw(text)
    }
}

/// Convert a [`String`] to [`Source::String`]
impl From<String> for Source {
    fn from(text: String) -> Self {
        Self::raw(text)
    }
}

/// Cheap ID for a specific [`Source`] in a [`SourceTable`]
///
/// Sources get aliased by ID because each [`Span`] needs to point to its
/// source, and each AST node needs a span.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub struct SourceId(u16);

impl SourceId {
    #[cfg(feature = "unstable-debug")]
    pub(crate) fn new(id: u16) -> Self {
        Self(id)
    }
}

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
#[derive(Clone, Debug, Default)]
pub struct SourceTable(HashMap<SourceId, Source>);

impl SourceTable {
    /// TODO
    pub fn new(source: Source) -> Self {
        let mut sources = Self::default();
        sources.insert(source);
        sources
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
        self.0.get(&id).expect("TODO")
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

    /// Map a span from byte offsets to lines and columns
    ///
    /// Spans are stored as byte offsets. Mapping to line/column requires
    /// walking over the source's text to count line breaks.
    ///
    /// # Panics
    ///
    /// Panic if the span's source isn't in the table, or if the start/end
    /// offset is out of bounds of that source's text.
    #[cfg(feature = "unstable-debug")]
    pub fn qualify(&self, span: Span) -> QualifiedSpan {
        let text = self.get(span.source_id).text();
        // Lines/columns are 1-indexed, because reasons
        let mut line = 1;
        let mut column = 1;
        let mut start_line = 0;
        let mut start_column = 0;
        let mut end_line = 0;
        let mut end_column = 0;
        for (index, c) in text.char_indices() {
            let index = index as u32;
            if index == span.start_offset {
                start_line = line;
                start_column = column;
            }
            if index == span.end_offset {
                end_line = line;
                end_column = column;
            }
            if index > span.end_offset {
                break;
            }

            // Reset at the end of the line
            if c == '\n' {
                line += 1;
                column = 1;
            } else {
                column += 1;
            }
        }

        QualifiedSpan {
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
///
/// TODO more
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

/// A range of source code, mapped to lines/columns
///
/// This format is suitable for error printing.
#[cfg(feature = "unstable-debug")]
#[derive(Debug)]
pub struct QualifiedSpan {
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
