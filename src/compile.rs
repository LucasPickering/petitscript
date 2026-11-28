//! The compile pipeline turns source code into an executable program.

mod function;
mod parse;
mod stack; // TODO rename this

pub use parse::SUPPORTED_EXTENSIONS;

use crate::{
    Source, Value,
    ast::{AstVisitor, BinaryOperator, Identifier, Module, Walk},
    compile::function::{CaptureFunctions, LabelFunctions},
    error::ParseErrors,
    source::{SourceId, SourceTable, SpanTable},
};
use std::{
    collections::HashMap,
    fmt::{self, Display},
};

/// A compiled program
///
/// This is produced by [`Source::parse`] and contains all the static
/// information needed to run a program. It is not itself executable though;
/// that requires a [`World`](crate::World).
///
/// # Introspection
///
/// You can inspect the [abstract syntax tree](crate::ast) of a parsed program
/// with [`Program::root`].
///
/// ```
/// use petitscript::{
///     Program,
///     ast::{IntoExpression, Module, NodeId},
/// };
/// let program = Program::parse("export default 3;").unwrap();
/// // NodeId::with_all_equal is useful for equality assertions on ASTs. Each
/// // AST node gets a unique ID, and the generation order can vary based on
/// // how the AST is constructed. with_all_equal() causes assertions to
/// // ignore node IDs, making the comparison just structural.
/// NodeId::with_all_equal(|| {
///     assert_eq!(
///         program.root(),
///         &Module::new([3.into_expr().export_default()])
///     );
/// });
/// ```
#[derive(Debug)]
pub struct Program {
    /// Compiled instructions
    chunk: Chunk,
    /// Additional local modules, each keyed by its source
    ///
    /// These modules are all imported by `import ... from './local'`. All
    /// imported modules are flattened into this list.
    imported_modules: HashMap<SourceId, Module>,
    /// Entrypoint module
    root_module: Module,
    /// Source(s) that were parsed to make this program
    pub(crate) sources: SourceTable, // TODO private
    /// A debug table of source spans for each node
    ///
    /// This will help us produce good error messages at runtime
    spans: SpanTable,
}

impl Program {
    /// Parse and compile some source code into a [`Program`]
    ///
    /// The returned program can be executed with
    /// [`Engine::instantiate`](crate::Engine::instantiate).
    ///
    /// # Errors
    ///
    /// Return an error if the program is syntactically invalid.
    pub fn parse(source: impl Into<Source>) -> Result<Self, ParseErrors> {
        let program = parse::parse(source.into())?;
        Self::compile_inner(program)
    }

    /// Compile a constructed abstract syntax tree into a program
    ///
    /// This is helpful for environments where an AST is built programatically
    /// rather than by parsing source code.
    ///
    /// ## Errors
    ///
    /// Return an error if the program is semantically invalid, such as
    /// exporting the same name twice. This covers any error case that is
    /// possible to construct an AST for, but would not be valid syntax in
    /// source code.
    pub fn compile(module: Module) -> Result<Self, ParseErrors> {
        let program = ParsedProgram {
            root_module: module,
            imported_modules: HashMap::new(),
            sources: SourceTable::default(),
            spans: SpanTable::default(),
        };
        Self::compile_inner(program)
    }

    /// Compile a parsed program into an executable one
    fn compile_inner(mut program: ParsedProgram) -> Result<Self, ParseErrors> {
        // Annotate the AST
        program.walk_all(&mut LabelFunctions);
        program.walk_all(&mut CaptureFunctions::new());
        // Compile to instructions
        stack::compile(program)
    }

    /// TODO
    pub(crate) fn instructions(&self) -> &[Instruction] {
        &self.chunk.instructions
    }

    /// Get a local module by its source ID
    ///
    /// TODO remove this
    pub(crate) fn module(&self, source: SourceId) -> Option<&Module> {
        self.imported_modules.get(&source)
    }

    /// Get the root module of the program
    ///
    /// This is the root of the abstract syntax tree that composes the program.
    pub fn root(&self) -> &Module {
        &self.root_module
    }

    /// Get the sources parsed to make this program
    pub(crate) fn sources(&self) -> &SourceTable {
        &self.sources
    }

    /// Get the source span table
    pub(crate) fn spans(&self) -> &SpanTable {
        &self.spans
    }
}

/// Result of parsing a program
///
/// This is an intermediate AST that has been constructed/parsed and is ready
/// for compilation. All modules are loaded during parsing. After that point,
/// each module is independent for the rest of the compilation pipeline.
#[derive(Debug)]
struct ParsedProgram {
    /// Additional local modules, each keyed by its source
    ///
    /// These modules are all imported by `import ... from './local'`. All
    /// imported modules are flattened into this list.
    imported_modules: HashMap<SourceId, Module>,
    /// Entrypoint module
    root_module: Module,
    /// Source(s) that were parsed to make this program
    sources: SourceTable,
    /// A debug table of source spans for each node
    ///
    /// This will help us produce good error messages at runtime
    spans: SpanTable,
}

impl ParsedProgram {
    /// Apply an AST visitor to each module in the collection
    fn walk_all(&mut self, visitor: &mut dyn AstVisitor) {
        self.root_module.walk(visitor);
        for module in self.imported_modules.values_mut() {
            module.walk(visitor);
        }
    }
}

/// TODO
#[derive(Debug)]
struct Chunk {
    instructions: Vec<Instruction>,
}

/// TODO
#[derive(Debug)]
pub enum Instruction {
    /// Pop the top two values and apply an operation to them
    ///
    /// Top value is the **right-hand** side, second value is left-hand side.
    /// Result is pushed back onto the stack.
    BinaryOperation(BinaryOperator),
    /// Move the active value to the default export
    ///
    /// Error if there is already a default export. Because `export default`
    /// applies to an expression rather than a bound name, this consumes a
    /// temporary from the stack.
    ExportDefault,
    /// Copy a local to a named export
    ///
    /// Error if the name is already exported.
    ExportNamed {
        /// Name to export: `None` for default, `Some` for named exports
        name: Identifier,
        /// Stack slot containing the value to export
        slot: usize,
    },
    /// Jump a fixed number of instructions backward or forward
    ///
    /// Negative for backward, positive for forward. The program counter will
    /// *not* be automatically incremented after a jump, unless the offset is 0.
    Jump(i16),
    /// Jump a if the active value is falsy
    ///
    /// This will **pop the active value**. See [`Instruction::Jump`].
    JumpIfNot(i16),
    /// Pop the active value
    ///
    /// The popped value is thrown away.
    Pop,
    /// Push a value onto the stack
    Push(Value),
    /// Pop `len` values off the stack, put them in an array, and push it back
    PushArray {
        /// Number of elements in the array literal
        len: usize,
        /// Indexes of elements that should be spread
        ///
        /// The corresponding values must be arrays, or there will be a runtime
        /// error.
        spreads: Box<[usize]>,
    },
    /// Pop `len` values off the stack, put them in an object, and push it back
    ///
    /// TODO explain values
    PushObject {
        /// Number of property elements in the input array
        len_properties: usize,
        /// Number of *values* pushed onto the stack for this object
        ///
        /// Key:value properties push two values (key+value), while spreads
        /// push just one value. This will be in the range `[len_properties,
        /// 2*len_properties]`.
        len_values: usize,
        /// Indexes of properties that should be spread
        ///
        /// The corresponding values must be objects, or there will be a
        /// runtime error.
        spreads: Box<[usize]>,
    },
    /// Copy the value of a local onto the stack
    PushReference {
        /// Stack slot containing the local value
        slot: usize,
    },
}

impl Display for Instruction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Instruction::BinaryOperation(op) => write!(f, "BINARY op={op}"),
            Instruction::ExportDefault => write!(f, "EXPORT_DEFAULT"),
            Instruction::ExportNamed { name, slot } => {
                write!(f, "EXPORT name={name} slot={slot}")
            }
            Instruction::Jump(offset) => write!(f, "JUMP offset={offset}"),
            Instruction::JumpIfNot(offset) => {
                write!(f, "JUMP_IF_NOT offset={offset}")
            }
            Instruction::Pop => write!(f, "POP"),
            Instruction::Push(value) => write!(f, "PUSH value={value}"),
            Instruction::PushArray { len, spreads } => {
                write!(f, "PUSH_ARRAY len={len} spreads={spreads:?}")
            }
            Instruction::PushObject {
                len_properties,
                len_values,
                spreads,
            } => write!(
                f,
                "PUSH_OBJECT len_properties={len_properties} \
                len_values={len_values} spreads={spreads:?}"
            ),
            Instruction::PushReference { slot } => {
                write!(f, "PUSH_REF slot={slot}")
            }
        }
    }
}
