//! Sometimes bad things happen

use crate::{
    NativeModuleName, Value,
    ast::Identifier,
    source::{SOURCE_EXTENSIONS, SourceTable, Span},
    value::ValueType,
};
use std::{
    error::Error as StdError,
    fmt::{self, Display},
    io,
    path::PathBuf,
    string::FromUtf8Error,
};
use winnow::error::ContextError;

#[cfg(feature = "unstable-asm")]
#[doc(hidden)]
pub use crate::asm::{AssemblyError, AssemblyErrorKind};

/// Any error that can occur within PetitScript
///
/// This is a catch-all container for all error types. It's never returned
/// directly by any functions in the library, except for the all-in-one
/// [`run`](crate::run). This is primarily a convenience for downstream code
/// that wants to group different PetitScript-related errors together.
///
/// Each variant corresponds to another error type in this module, and this
/// implements [`From`] for each variant. The two most common variants are:
/// - [`Error::Parse`]: Error while parsing/compiling a program
/// - [`Error::Runtime`]: Error while executing a program
#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum Error {
    /// Error parsing assembly code
    #[cfg(feature = "unstable-asm")]
    #[doc(hidden)]
    #[error(transparent)]
    Assembly(#[from] AssemblyError),

    /// Error(s) while parsing source code
    ///
    /// See [`ParseErrors`].
    #[error(transparent)]
    Parse(#[from] ParseErrors),

    /// Error while executing a PetitScript program
    ///
    /// See [`RuntimeError`].
    #[error(transparent)]
    Runtime(#[from] RuntimeError),

    /// Error loading a source
    ///
    /// See [`SourceError`].
    #[error(transparent)]
    Source(#[from] SourceError),

    /// User requested app data of a type that has not been set
    ///
    /// See [`UnknownAppData`].
    #[error(transparent)]
    UnknownAppData(#[from] UnknownAppData),

    /// Error in value conversion
    #[error(transparent)]
    Value(#[from] ValueError),
}

#[cfg(test)]
static_assertions::assert_impl_all!(Error: Send, Sync);

impl Error {
    /// Downcast this error to a [`Report`] trait object
    ///
    /// Some error variants (such as [`ParseErrors`] and [`RuntimeError`])
    /// implement [`Report`], which enables pretty reporting for source-located
    /// errors. For those variants, this returns `Some` with a `&dyn Report`.
    /// For variants that don't implement [`Report`], return `None`.
    #[cfg(feature = "report")]
    pub fn as_report(&self) -> Option<&dyn Report> {
        match self {
            #[cfg(feature = "unstable-asm")]
            Self::Assembly(error) => Some(error),
            Self::Parse(error) => Some(error),
            Self::Runtime(error) => Some(error),
            Self::Source(_) | Self::UnknownAppData(_) | Self::Value(_) => None,
        }
    }
}

/// Container for one or more [`ParseError`]s during parsing
///
/// Parsing does not fail fast. It collects as many errors as it can, but will
/// fail if there is at least one.
///
/// This can hold errors from multiple modules. Each error has a `span` field
/// indicating the file and location of the offending code.
///
///
/// # Display
///
/// The default [`Display`] implementation for this type just prints the
/// number of parse errors. This ensures the message is concise and fits on one
/// line. To get the full error chain, print in alternate mode:
///
/// ```notest
/// println!("{errors:#}");
/// ```
///
/// If you want to customize the display further, you can use
/// [`ParseErrors::report`]. Combine this with the [`annotate_snippets`]
/// crate to customize the report renderer.
#[derive(Debug, thiserror::Error)]
pub struct ParseErrors {
    /// One or more parse errors
    pub errors: Vec<ParseError>,
    /// Map of all sources
    ///
    /// This will include the invalid module(s), as well as all valid ones.
    pub(crate) sources: SourceTable,
}

impl Report for ParseErrors {
    /// Generate an [`annotate_snippets`] report of these errors
    ///
    /// This report can be used to render the errors prettily. See
    /// [`annotate_snippets::Renderer`].
    ///
    /// ```no_run
    /// use petitscript::{Program, error::Report};
    /// let errors = Program::parse("f(").unwrap_err();
    /// let renderer = annotate_snippets::Renderer::styled();
    /// eprintln!("{}", renderer.render(&errors.report()));
    /// ```
    fn report(&self) -> Vec<annotate_snippets::Group<'_>> {
        use annotate_snippets::{AnnotationKind, Element, Level, Snippet};

        self.errors
            .iter()
            .map(|error| {
                let element: Element = if let Some(span) = error.span {
                    let source = self.sources.get(span.source_id);
                    Snippet::source(source.text())
                        .path(source.name())
                        .annotation(AnnotationKind::Primary.span(
                            (span.start_offset as usize)
                                ..(span.end_offset as usize),
                        ))
                        .into()
                } else {
                    // Error is unmapped (from a constructed AST)
                    Level::NOTE.message("constructed node").into()
                };
                Level::ERROR
                    .primary_title(error.to_string())
                    .element(element)
            })
            .collect()
    }
}

impl Display for ParseErrors {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} parse error(s)", self.errors.len())?;

        // In alternate mode, print the children as well. This behavior is
        // maybe(?) non-standard, but making the error chain easy to access is
        // really important.
        if cfg!(feature = "report") && f.alternate() {
            writeln!(f)?;
            let renderer = annotate_snippets::Renderer::plain();
            writeln!(f, "{}", renderer.render(&self.report()))?;
        }

        Ok(())
    }
}

/// Error occurred while parsing source code or transforming it to PetitScript
///
/// PetitScript uses a two-part parser:
/// - First, source code is parsed to an ECMAScript (JavaScript) abstract syntax
///   tree via [`oxc_parser`]
/// - Then, the ES AST is transformed to a PetitScript AST
///
/// The first step will fail if the source code is not valid syntax. The second
/// will fail if the code is not valid PetitScript. As PS is a small subset of
/// JS, there are many syntactic constructs in JS that are not valid PS.
///
/// This is typically contained within [`ParseErrors`], which aggregates all the
/// errors for a single parsing run.
#[derive(Debug)]
#[non_exhaustive]
pub struct ParseError {
    /// What bad thing happen
    pub error: ParseErrorKind,
    /// Location of the offending code
    ///
    /// `None` for compile errors originating in a constructed (as opposed to
    /// parsed) AST node.
    pub span: Option<Span>,
}

// ===============
// Manual impls are needed here to flatten the error stack
// ===============
impl Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.error.fmt(f)
    }
}

impl StdError for ParseError {
    fn source(&self) -> Option<&(dyn StdError + 'static)> {
        self.error.source()
    }
}

/// The categories of errors that can occuring during parsing
///
/// This is contained by [`ParseError`], which carries the error info as well as
/// source context. This also includes compilation errors (converting AST to
/// instructions).
#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum ParseErrorKind {
    /// Imported an absolute path: `import ... from '/data/lib.js'`
    #[error(
        "illegal import from absolute path '{}'; imports must be relative paths",
        path.display(),
    )]
    AbsoluteImport { path: PathBuf },

    /// Two declarations with the same identifier in the same scope
    ///
    /// Shadowing is only allowed across scopes, i.e. an inner scope shadows an
    /// outer scope.
    #[error("`{identifier}` is already declared in this scope")]
    DuplicateBinding { identifier: Identifier },

    /// Two default exports in the same module
    #[error("module already has a default export")]
    DuplicateExportDefault,

    /// `await` in a non-async function
    #[error(
        "`await` is only allowed in async functions and the root of modules"
    )]
    IllegalAwait,

    /// Attempted to export from within a subscope
    #[error("`export` can only be used at the top level of a module")]
    IllegalExport,

    /// Attempted to import from a module that has no import root
    #[error(
        "local module imports not allowed in raw sources by default; \
        use Source::raw_at to provide an import root directory"
    )]
    IllegalImport,

    /// Attempted to import a module with an unrecognized file extension
    #[error(
        "unsupported extension for imported module at path {path}. \
        Supported extensions are: {SOURCE_EXTENSIONS:?}",
        path = path.display()
    )]
    IllegalImportExtension { path: PathBuf },

    /// Attempted to return while not in a function
    #[error("`return` can only be used in a function")]
    IllegalReturn,

    /// Quasi chunk of a template has an invalid escape (e.g. `\c`)
    #[error("template has invalid escape sequence")]
    InvalidTemplateEscape,

    /// [oxc_parser] failed to parse the source
    ///
    /// This means the syntax isn't valid JavaScript, and therefore can't be
    /// valid PetitScript.
    ///
    /// This is built from [oxc_diagnostics::OxcDiagnostic]. `oxc` is used as
    /// the parser internally. Each error is remapped to this variant to
    /// prevent leaking the `oxc` type as part of PetitScript's external API.
    #[error("{message}")]
    Parse {
        // Omitting error code because I don't think it's useful
        message: String,
        help: Option<String>,
        note: Option<String>,
    },

    /// I/O error while loading source code from a file
    ///
    /// See [`SourceError`].
    #[error(transparent)]
    Source(#[from] SourceError),

    /// AST node type wasn't handled
    ///
    /// This occurs when a node is downcast (using oxc's AST inheritance
    /// framework) but the downcast fails. It indicates a possible branch wasn't
    /// handled. **This is an internal error**.
    #[error("[INTERNAL ERROR] unhandled AST node type: {node}")]
    Unhandled {
        /// Debug representation of the unhandled node
        node: String,
    },

    /// Source code contains a syntax construct that isn't supported in our
    /// semantics
    ///
    /// See [`Unsupported`].
    #[error("{0}")]
    Unsupported(Unsupported),
}

/// Error while loading source code from a file
#[derive(Debug, thiserror::Error)]
#[error("reading source code from {}", self.path.display())]
#[non_exhaustive]
pub struct SourceError {
    /// Path to the file being loa: {errorded
    pub path: PathBuf,
    /// Error that occurred
    pub error: io::Error,
}

/// Description of an unsupported feature
///
/// The vast majority of JS/TS features are not supported in PetitScript. This
/// enumeratures those various unsupported things so we can provide the best
/// feedback to the user possible.
///
/// This is *only* for syntax that is supported in most JS runtimes but not
/// ours. For syntax that's possible to construct but semantically invalid in
/// ECMAScript, do *not* use this type.
#[derive(Debug)]
#[non_exhaustive]
pub enum Unsupported {
    /// `function()` (without identifier)
    AnonymousFunction,
    /// `[,,,]`
    ArrayElision,
    /// `import 'source'`
    BareImport,
    /// >64-bit int literal
    BigIntLiteral,
    /// `~`, `&`, `|`, etc.
    Bitwise,
    /// `class` and friends
    Class,
    /// `debugger`
    Debugger,
    /// `try`, `catch`, and `throw`
    Exception,
    /// `**`
    ///
    /// Could support this one, I'm just being lazy.
    Exponent,
    /// `export { x } from 'source'`
    ExportFrom,
    /// `export { c }`
    ExportNamedDeclaration,
    /// `const x = function() {}`
    ///
    /// This is different from [`Unsupported::AnonymousFunction`] because
    /// function expressions may have an identifier, but are still illegal
    /// in an expression position.
    FunctionExpression,
    /// `function*`
    Generator,
    /// `import()`
    ImportExpression,
    /// `import { x as "anything" } from "..."`
    ImportStringIdentifier,
    /// `import.meta`
    ImportMeta,
    /// `in`
    In,
    /// `instanceof`
    ///
    /// This could be useful, but I'm omitting for now.
    Instanceof,
    /// `<Component></Component>`
    Jsx,
    /// `'label`
    Label,
    /// `for`, `for ... of`, `for ... in`, `while`, `do ... while`, `break`, and
    /// `continue`
    Loop,
    /// `==` and `!=`
    LooseEquality,
    /// `let`, `var`, `delete`, and reassignment
    Mutation,
    /// `import * as local from 'source'`
    NamespaceImport,
    /// Non-UTF-8 string literal
    NonUtf,
    /// `{ f() {}, get g() {}, set g() {}  }`
    ObjectMethod,
    /// `a.#f`
    Private,
    /// Regular expression literal
    RegExp,
    /// `a++, b++` in `let a = 1, b = 2; let result = (a++, b++);`
    Sequence,
    /// `switch`
    Switch,
    /// ```norust
    /// tag`template`
    /// ```
    TaggedTemplate,
    /// `this`
    This,
    /// `using`
    Using,
    /// Identifier with a non-ASCII letter
    ///
    /// ES supports unicode letters in identifiers. PS doesn't.
    UnicodeIdentifier,
    /// Wonky V8-specific shit
    V8Intrinstic,
    /// `void`
    Void,
    /// `with`
    With,
}

impl Display for Unsupported {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (name, help, link) = match self {
            Self::AnonymousFunction => (
                "anonymous `function`",
                Some(
                    "functions declared with `function` must have a name. \
                    Use `=>` for anonymous functions",
                ),
                None,
            ),
            Self::ArrayElision => {
                ("empty slots", Some("sparse arrays are not supported"), None)
            }
            Self::BareImport => (
                "`import \"...\"`",
                Some("values must be imported by name"),
                None,
            ),
            Self::Bitwise => ("bitwise operations", None, None),
            Self::BigIntLiteral => (
                "big int literal",
                Some("integer literal out of range"),
                None,
            ),
            Self::Class => ("`class`", None, None),
            Self::Debugger => ("`debugger`", None, None),
            Self::Exception => (
                "exceptions",
                Some(
                    "exceptions cannot be thrown or caught in PetitScript code",
                ),
                None,
            ),
            Self::ExportFrom => (
                "`export ... from ...`",
                Some(
                    "import the value and re-export it in separate statements",
                ),
                None,
            ),
            Self::Exponent => ("`**`", None, None),
            Self::ExportNamedDeclaration => (
                "`export {...}`",
                Some("export declarations directly: `export const c = ...`"),
                None,
            ),
            Self::FunctionExpression => (
                "`function()`",
                Some(
                    "`function` keyword not allowed in an expression position; \
                    Use `=>` for function expressions",
                ),
                None,
            ),
            Self::Generator => ("generator", None, None),
            Self::ImportExpression => (
                "`import()`",
                Some("use the ES6-style `import` keyword instead"),
                None,
            ),
            Self::ImportStringIdentifier => (
                "`import { x as \"...\"}`",
                Some("import renames must be identifiers"),
                None,
            ),
            Self::ImportMeta => ("`import.meta`", None, None),
            Self::In => ("`in`", Some("use Object.hasOwn()"), None),
            Self::Instanceof => {
                ("`instanceof`", Some("use `typeof ... === ...`"), None)
            }
            Self::Jsx => ("JSX", Some("this isn't React..."), None),
            Self::Label => ("label", None, None),
            Self::Loop => (
                "loop",
                Some("use recursion instead"),
                Some("/language_tour.html#recursion"),
            ),
            Self::LooseEquality => {
                ("`==`/`!=`", Some("use `===` or `!==` instead"), None)
            }
            Self::Mutation => (
                "`let`/`var`",
                Some("mutable bindings are not supported, use `const` instead"),
                Some("/language_tour.html#immutability"),
            ),
            Self::NamespaceImport => (
                "`import *`",
                Some(
                    "list specific imports with `import { ... } from 'source'`",
                ),
                None,
            ),
            Self::NonUtf => (
                "non-UTF-8 string literal",
                Some("string literals must be valid UTF-8"),
                None,
            ),
            Self::ObjectMethod => (
                "object method",
                Some(
                    "use a static field with an arrow function: \
                    `{ f: (...) => {...} }`",
                ),
                None,
            ),
            Self::Private => ("private field", None, None),
            Self::RegExp => ("regular expression", None, None),
            Self::Sequence => ("sequence", None, None),
            Self::Switch => ("`switch`", None, None),
            Self::TaggedTemplate => {
                ("tagged template", Some("use untagged templates"), None)
            }
            Self::This => ("`this`", None, None),
            Self::Using => ("`using`", None, None),
            Self::UnicodeIdentifier => (
                "unicode identifier",
                Some(
                    "identifiers can only contain ASCII letters (a-z and A-Z), \
                    digits 0-9, `$`, and `_`",
                ),
                None,
            ),
            Self::V8Intrinstic => ("V8 intrinsic", None, None),
            Self::Void => ("`void`", None, None),
            Self::With => ("`with`", None, None),
        };
        let help =
            help.unwrap_or("this feature is not supported in PetitScript");
        let link = link.map(book_link).unwrap_or_default();
        write!(f, "unsupported: {name}; {help} {link}")
    }
}

/// A runtime error paired with its stack trace
///
/// Use [`RuntimeError::report`] to get a pretty version of the error and
/// trace.
///
/// # Display
///
/// The default [`Display`] implementation for this type just prints the error
/// message. This ensures the message is concise and fits on one line. To
/// include the stack trace, print in alternate mode:
///
/// ```notest
/// println!("{errors:#}");
/// ```
///
/// If you want to customize the display further, you can use
/// [`RuntimeError::report`]. Combine this with the [`annotate_snippets`]
/// crate to customize the report renderer.
#[derive(Debug)]
pub struct RuntimeError {
    /// What go wrong
    pub error: RuntimeErrorKind,
    /// Map of all sources in the program
    pub(crate) sources: SourceTable,
    /// Trace of function calls leading to the error
    pub trace: StackTrace,
}

#[cfg(feature = "report")]
impl Report for RuntimeError {
    /// Generate an [`annotate_snippets`] report of this error
    ///
    /// This report can be used to render the error and stack trace prettily.
    /// See [`annotate_snippets::Renderer`].
    ///
    /// ```no_run
    /// use petitscript::{Program, World, error::Report};
    /// let program = Program::parse("f()").unwrap();
    /// let world = World::new(program);
    /// let error = world.run().unwrap_err();
    /// let renderer = annotate_snippets::Renderer::styled();
    /// eprintln!("{}", renderer.render(&error.report()));
    /// ```
    fn report(&self) -> Vec<annotate_snippets::Group<'_>> {
        use annotate_snippets::{AnnotationKind, Element, Level, Snippet};

        fn frame_to_element<'ast>(
            sources: &'ast SourceTable,
            frame: &'ast StackTraceFrame,
        ) -> Element<'ast> {
            if let Some(span) = frame.location {
                let source = sources.get(span.source_id);
                // TODO move frame name next to file name
                let annotation = AnnotationKind::Primary
                    .span(span.as_range())
                    .label(format!("in {}", frame.name));
                Snippet::source(source.text())
                    .path(source.name())
                    .annotation(annotation)
                    .into()
            } else {
                Level::NOTE
                    .message(format!("in native function `{}`", frame.name))
                    .into()
            }
        }

        let group = Level::ERROR
            .primary_title(self.error.to_string())
            .element(Level::NOTE.message("most recent call last"))
            .elements(
                self.trace
                    .iter()
                    .map(|frame| frame_to_element(&self.sources, frame)),
            );
        vec![group]
    }
}

// ===============
// Manual impls are needed here to flatten the error stack
// ===============
impl Display for RuntimeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // In alternate mode, print the stack trace as well. For now this is
        // with annotate-snippets, but I'd like to make a custom renderer
        if cfg!(feature = "report") && f.alternate() {
            writeln!(f)?;
            let renderer = annotate_snippets::Renderer::plain();
            writeln!(f, "{}", renderer.render(&self.report()))?;
        } else {
            write!(f, "{}", self.error)?;
        }

        Ok(())
    }
}

impl StdError for RuntimeError {
    fn source(&self) -> Option<&(dyn StdError + 'static)> {
        self.error.source()
    }
}

/// The categories of errors that can occuring while running a program
///
/// This is contained by [`RuntimeError`], which carries the error along with
/// its stack trace.
#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum RuntimeErrorKind {
    /// `await` in a sync VM
    #[error(
        "async not supported; remove the `await` code or execute via \
        World::run_async or World::call_async"
    )]
    IllegalAwait,

    /// Invoked function that originated from a different program
    #[error("cannot invoke `{name}`; it did not originate from this program")]
    IncorrectFunctionProgram {
        /// Function name
        name: String,
    },

    /// Internal error in the PetitScript virtual machine
    #[error(transparent)]
    Internal(#[from] InternalError),

    /// Error in `JSON.parse`
    #[error("{error}")]
    JsonParse { error: ContextError },

    /// Error converting an argument to a native function
    ///
    /// This provides extra context to the error returned by
    /// [`FromPetit`](crate::value::FromPetit). This doesn't need to store the
    /// function name because the VM will wrap this with another
    /// `NativeFunction`.
    ///
    /// This is attached **automatically** by the runtime.
    #[error("argument {index}: {error}")]
    #[non_exhaustive] // Disallow manual construction
    NativeArgument {
        /// Index of the argument in the call
        index: usize,
        /// Boxed for size
        error: Box<ValueError>,
    },

    /// Error occurred in a native function
    ///
    /// This is a wrapper around `Self`; it just provides extra context to the
    /// error returned by the native function.
    ///
    /// This is attached **automatically** by the runtime.
    #[error("in `{name}`: {error}")]
    #[non_exhaustive] // Disallow manual construction
    NativeFunction {
        /// Name of the called function
        name: String,
        error: Box<Self>,
    },

    /// Custom error type, for errors originating in user-provided native
    /// functions
    #[error(transparent)]
    Other(Box<dyn StdError + Send + Sync>),

    /// Subsequent `await` on a promise that failed
    ///
    /// The first awaiter of a promise that errors gets the original error.
    /// But promises (like all values) are shareable across VMs, so other
    /// consumers can `await` the promise again. Errors are *not* shareable,
    /// so subsequent `await`s will return this error instead.
    #[error("promise rejection: promise failed on a previous await")]
    PromiseRejection,

    /// Attempted to get a property of `null` or `undefined`
    #[error("cannot read properties of `{value}` (property \"{property}\")")]
    Property {
        /// Value being targeted (`null` or `undefined`)
        value: Box<Value>,
        /// Property being accessed (typically a string)
        property: Box<Value>,
    },

    /// Attempted to execute an instruction in the virtual machine after
    /// terminated
    ///
    /// Once a VM is terminated, further execution results in this error.
    #[error("virtual machine has terminated")]
    Terminated,

    /// Reference to an identifier that isn't bound
    #[error("`{identifier}` is not defined")]
    UnboundReference { identifier: Identifier },

    /// Attempt to import a name that a module doesn't export
    #[error(
        "module does not provide an export with the name `{}`",
        identifier.as_ref().map(Identifier::as_str).unwrap_or("default")
    )]
    UnknownImport {
        /// Imported identifier, or `None` for `default`
        identifier: Option<Identifier>,
    },

    /// Attempt to import from a module that doesn't exist
    #[error(
        "unknown module `{name}`. Native modules must be registered \
                with the engine. If you meant to import from a local file, \
                try `./{name}`"
    )]
    UnknownModule { name: NativeModuleName },

    /// Error converting to/from PS values
    #[error(transparent)]
    Value(#[from] ValueError),
}

impl RuntimeErrorKind {
    /// Wrap a custom error type
    pub fn other(
        error: impl Into<Box<dyn 'static + StdError + Send + Sync>>,
    ) -> Self {
        Self::Other(error.into())
    }

    /// Attach [`Self::NativeFunction`] context
    pub(crate) fn with_native_fn(self, name: String) -> Self {
        Self::NativeFunction {
            name,
            error: Box::new(self),
        }
    }
}

/// Internal error in the PetitScript virtual machine
///
/// This is typically caused by a bug in either the VM or the compiler that
/// generates the VM's instructions. It can also be caused by invalid
/// hand-written assembly code (only possible via the `unstable-asm` feature).
#[derive(Debug, thiserror::Error)]
#[error("internal error: {message}")]
#[non_exhaustive]
pub struct InternalError {
    pub message: String,
}

impl InternalError {
    pub fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
        }
    }
}

/// A list of source locations representing the function call stack
///
/// This captures the call stack at a particular moment in time, typically when
/// an error occurs. The most recent call is _last_ on this stack.
#[derive(Debug, Default)]
pub struct StackTrace(
    /// Invariant: this list is never empty
    Vec<StackTraceFrame>,
);

impl StackTrace {
    pub(crate) fn new(frames: Vec<StackTraceFrame>) -> Self {
        Self(frames)
    }

    /// Get the last (most recent) frame on the stack
    pub fn last(&self) -> &StackTraceFrame {
        self.0.last().expect("stack trace cannot be empty")
    }

    /// Get an iterator over the frames of this stack
    ///
    /// The most recent call will be _last_.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &StackTraceFrame> {
        self.0.iter()
    }
}

impl IntoIterator for StackTrace {
    type Item = StackTraceFrame;
    type IntoIter = <Vec<StackTraceFrame> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        self.0.into_iter()
    }
}

impl FromIterator<StackTraceFrame> for StackTrace {
    fn from_iter<T: IntoIterator<Item = StackTraceFrame>>(iter: T) -> Self {
        Self(iter.into_iter().collect())
    }
}

/// One frame in a stack trace
#[derive(Debug)]
#[non_exhaustive]
pub struct StackTraceFrame {
    /// Index of this frame within the stack
    ///
    /// The root frame is index `0`. The most recent call has the highest
    /// index.
    pub index: usize,
    /// Location of execution within the frmae
    ///
    /// For the top frame, this will be the current program location. For lower
    /// frames, it will be the instruction where the subsequent frame was
    /// pushed (either the import or function call).
    ///
    /// `None` for native functions.
    pub location: Option<Span>,
    /// Name of the invoked function/module
    pub name: String,
}

/// An error that can occur while converting to/from [`Value`]
#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum ValueError {
    /// Attempted to deserialize into a [`Function`](crate::value::Function)
    /// from a data format other than [`Value`]
    ///
    /// `Function` can only be serialized into/deserialized from `Function`; it
    /// cannot be represented in other serde data formats or transformed
    /// into another data type.
    #[cfg(feature = "serde")]
    #[error(
        "invalid function serialization/deserialization. PetitScript functions \
        can only be serialized into and deserialized from petitscript::Value. \
        Other data formats are not supported."
    )]
    FunctionSerde,

    /// Attempted to convert non-UTF-8 bytes to a string
    #[error(transparent)]
    InvalidUtf8(#[from] FromUtf8Error),

    /// Error converting [`Number`](crate::value::Number) to a specific number
    /// type
    ///
    /// Could a fractional mismatch (for float -> int) or out-of-range.
    #[error("cannot convert number {number} to {expected}")]
    Number {
        expected: &'static str,
        number: String,
    },

    /// Wrapper for an external error type
    #[error(transparent)]
    Other(Box<dyn StdError + Send + Sync>),

    /// An operation required a specific type (or types), but received a value
    /// of an unsupported type. This commonly occurs during type downcasting,
    /// e.g. [`Value`] to [`Number`](crate::value::Number).
    #[error("type error: expected {expected}, received {actual}")]
    Type {
        expected: ValueType,
        actual: ValueType,
    },
}

impl ValueError {
    /// Wrap a custom error type
    pub fn other(
        error: impl Into<Box<dyn 'static + StdError + Send + Sync>>,
    ) -> Self {
        Self::Other(error.into())
    }
}

/// Error while parsing a string to [`Identifier`]
#[derive(Debug, thiserror::Error)]
#[error(
    "invalid identifier `{identifier}`; must be non-empty; contain only `a-z`, \
    `A-Z`, `0-9`, `_`, or `$`; and not start with a digit"
)]
#[non_exhaustive]
pub struct IdentifierError {
    pub identifier: String,
}

/// Error while parsing a string to [`NativeModuleName`]
#[derive(Debug, thiserror::Error)]
#[error(
    "invalid module name `{name}`; module names must be non-empty and contain \
    only `a-z`, `A-Z`, `0-9`, `-`, or `_`"
)]
#[non_exhaustive]
pub struct ModuleNameError {
    pub name: String,
}

/// User requested app data of a type that has not been set
///
/// See [`World::app_data`](crate::World::app_data).
#[derive(Debug, thiserror::Error)]
#[error("no app data of type `{type_name}` is registered")]
#[non_exhaustive]
pub struct UnknownAppData {
    pub type_name: &'static str,
}

/// Generate a pretty report of a source-located error
///
/// Right now, this uses the [`annotate_snippets`] crate. In the future, it may
/// be replaced with a custom reporting format.
#[cfg(feature = "report")]
pub trait Report: StdError {
    /// Generate an [`annotate_snippets`] report of this error
    ///
    /// This report can be used to render the errors prettily. See
    /// [`annotate_snippets::Renderer`].
    fn report(&self) -> Vec<annotate_snippets::Group<'_>>;
}

#[cfg(all(feature = "report", test))]
static_assertions::assert_obj_safe!(Report);

/// Link to a page on the PS book
fn book_link(path: &str) -> String {
    format!("https://petitscript.lucaspickering.me/{path}")
}
