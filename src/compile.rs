//! The compile pipeline turns source code into an executable program.

mod function;
mod instruction;
mod parse;

pub use function::{CompiledFunction, FunctionId};
pub use instruction::{
    Instruction, InstructionKind, JumpCondition, Reference, Slot,
};
pub use parse::SUPPORTED_EXTENSIONS;

use crate::{
    Source,
    ast::{AstVisitor, Module, Walk},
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
/// TODO update this doc comment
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
    /// Additional local modules, each keyed by its source
    ///
    /// These modules are all imported by `import ... from './local'`. All
    /// imported modules are flattened into this list.
    imports: HashMap<SourceId, CompiledModule>,
    /// Entrypoint module
    root: CompiledModule,
    /// Program metadata provided by parsing
    ///
    /// This is everything other than what's generated during codegen.
    ast: ParsedProgram,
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
            root: module,
            imports: HashMap::new(),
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
        instruction::compile(program)
    }

    /// Get a compiled local module by its source ID
    ///
    /// TODO remove this
    pub(crate) fn module(&self, source: SourceId) -> Option<&CompiledModule> {
        self.imports.get(&source)
    }

    /// Get a local module by its source ID
    ///
    /// TODO remove this
    pub(crate) fn module_source(&self, source: SourceId) -> Option<&Module> {
        self.ast.imports.get(&source)
    }

    /// Get the root compiled module of the program
    pub fn root(&self) -> &CompiledModule {
        &self.root
    }

    /// Get the root source module of the program
    ///
    /// This is the root of the abstract syntax tree that composes the program.
    ///
    /// TODO rename or remove
    pub fn root_source(&self) -> &Module {
        &self.ast.root
    }

    /// Get the sources parsed to make this program
    pub(crate) fn sources(&self) -> &SourceTable {
        &self.ast.sources
    }

    /// Get the source span table
    pub(crate) fn spans(&self) -> &SpanTable {
        &self.ast.spans
    }
}

/// Instructions from a single module
#[derive(Debug)]
pub struct CompiledModule {
    /// Compiled functions keyed by their ID
    functions: HashMap<FunctionId, CompiledFunction>,
    /// Compiled instructions for the main script body
    ///
    /// This includes everything outside a function.
    main_chunk: Chunk,
}

impl CompiledModule {
    /// TODO
    pub(crate) fn main_chunk(&self) -> &Chunk {
        &self.main_chunk
    }

    /// Get a compiled function by ID
    ///
    /// ## Panics
    ///
    /// Panic if the function isn't in the map. This indicates a compilation
    /// error, or the function ID is from a different program.
    /// TODO add some mechanism to make the program match.
    pub(crate) fn function(&self, id: FunctionId) -> &CompiledFunction {
        self.functions.get(&id).expect("TODO unknown function")
    }
}

impl Display for CompiledModule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "## main:\n{}", self.main_chunk)?;
        for function in self.functions.values() {
            write!(f, "{function}")?;
        }
        Ok(())
    }
}

/// TODO
#[derive(Debug, Default)]
pub struct Chunk {
    pub instructions: Vec<Instruction>,
}

impl Chunk {
    /// Get the number of instructions in the chunk
    pub fn len(&self) -> usize {
        self.instructions.len()
    }
}

impl Display for Chunk {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for instruction in &self.instructions {
            writeln!(f, "{instruction}")?;
        }
        Ok(())
    }
}

/// Outcome of parsing a program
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
    imports: HashMap<SourceId, Module>,
    /// Entrypoint module
    root: Module,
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
        self.root.walk(visitor);
        for module in self.imports.values_mut() {
            module.walk(visitor);
        }
    }
}
