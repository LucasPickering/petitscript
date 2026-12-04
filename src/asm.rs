//! Compiled PetitScript assembly code
//!
//! PetitScript compiles source code to a simple assembly language. The assembly
//! is executed by a stack machine interpreter. There are two ways to get a
//! compiled assembly [`Program`]:
//!
//! - [Parse and compile from source](Program::parse)
//! - [Parse directly from assembly](TODO)

mod compile;
mod function;
mod parse;

pub use compile::{
    Instruction, InstructionKind, JumpCondition, Reference, Slot,
};
pub use function::{CompiledFunction, FunctionId};
pub use parse::SUPPORTED_EXTENSIONS;

use crate::{
    Source,
    asm::function::{CaptureFunctions, LabelFunctions},
    ast::{AstVisitor, Module, Walk},
    error::ParseErrors,
    source::{SourceId, SourceTable, SpanTable},
};
use indexmap::IndexMap;
use std::fmt::{self, Display};

/// A compiled program
///
/// This is produced by [`Program::parse`] or [`Source::parse`] and contains all
/// the static information needed to run a program. It is not itself executable
/// though; that requires a [`World`](crate::World).
///
/// A compiled program contains both the parsed [abstract syntax
/// tree](crate::ast) and executable [assembly instructions](Instruction).
///
/// # Introspection
///
/// You can inspect the abstract syntax tree of a parsed program with
/// [`Program::root_ast`] and [`Program::module_ast`].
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
///         program.root_ast(),
///         &Module::new([3.into_expr().export_default()])
///     );
/// });
/// ```
#[derive(Debug)]
pub struct Program {
    /// Main chunk for each compiled module
    ///
    /// `IndexMap` preserves insert order, which is useful for debugging.
    modules: IndexMap<ModuleId, Chunk>,
    /// Compiled functions keyed by their ID
    ///
    /// Each ID is unique across the whole program, so all functions across all
    /// modules can be stored in a single map.
    ///
    /// `IndexMap` preserves insert order, which is useful for debugging.
    functions: IndexMap<FunctionId, CompiledFunction>,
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
    /// This is helpful for environments where an AST is constructed rather
    /// than by parsing source code.
    ///
    /// ## Errors
    ///
    /// Return an error if the program is semantically invalid, such as
    /// exporting the same name twice. This covers any error case that is
    /// possible to construct an AST for, but would not be valid syntax in
    /// source code.
    pub fn compile(module: Module) -> Result<Self, ParseErrors> {
        let sources = SourceTable::default();
        let root_module_id = ModuleId::Constructed;
        let program = ParsedProgram {
            modules: IndexMap::from_iter([(root_module_id, module)]),
            root_module_id,
            sources,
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
        compile::compile(program)
    }

    /// Get a compiled function by ID
    ///
    /// # Panics
    ///
    /// Panic if the function isn't in the map. This indicates a compilation
    /// bug, or the function ID is from a different program.
    /// TODO add some mechanism to make the program match.
    pub(crate) fn function(&self, id: FunctionId) -> &CompiledFunction {
        self.functions
            .get(&id)
            .unwrap_or_else(|| panic!("Missing function {id}"))
    }

    /// Get a compiled local module by its source ID
    ///
    /// # Panics
    ///
    /// Panic if the module isn't in the map.
    pub(crate) fn module(&self, id: ModuleId) -> &Chunk {
        self.modules
            .get(&id)
            .unwrap_or_else(|| panic!("Missing module {id:?}"))
    }

    /// Get a local module AST by its source ID
    ///
    /// # Panics
    ///
    /// Panic if the module isn't in the map.
    pub(crate) fn module_ast(&self, id: ModuleId) -> &Module {
        self.ast.module(id)
    }

    /// Get the ID of the root module
    pub(crate) fn root_module_id(&self) -> ModuleId {
        self.ast.root_module_id
    }

    /// Get the root source module of the program
    ///
    /// # Panics
    ///
    /// Panic if the root module isn't in the map.
    pub fn root_ast(&self) -> &Module {
        self.ast.root()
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

impl Display for Program {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // This output is both human readable AND machine parseable. It contains
        // some information that's helpful for humans but tossed by the parser
        //
        // Get an iterator of (id, name, chunk)
        let iter = self
            .modules
            .iter()
            .map(|(id, chunk)| {
                // Include a helpful name for each module
                let name = match id {
                    ModuleId::Source(source_id) => {
                        self.sources().get(*source_id).name()
                    }
                    ModuleId::Constructed => "root",
                };
                (ChunkId::from(*id), name, chunk)
            })
            .chain(self.functions.values().map(|function| {
                (function.id.into(), function.name(), &function.chunk)
            }));

        for (id, name, chunk) in iter {
            // ; is the comment symbol
            writeln!(f, "{id} ; {name}\n{chunk}")?;
        }
        Ok(())
    }
}

/// Unique ID for a module in a program
///
/// This is very similar to [`SourceId`], but can also be used to track
/// constructed modules. Sources specifically refer to source code, and not all
/// modules derive from source code.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
pub(crate) enum ModuleId {
    /// ID for a module parsed from source code.
    ///
    /// Source IDs are already unique in a program, so we can defer to that.
    /// This makes it easy to get a module ID from a source ID.
    Source(SourceId),
    /// ID for a module constructed programatically
    ///
    /// Constructed modules cannot be imported, therefore there is at most one
    /// constructed module per program (the root module).
    Constructed,
}

impl Display for ModuleId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ModuleId::Source(source_id) => write!(f, "m{source_id}"),
            ModuleId::Constructed => write!(f, "mcnstr"),
        }
    }
}

impl From<SourceId> for ModuleId {
    fn from(source_id: SourceId) -> Self {
        Self::Source(source_id)
    }
}

/// Unique identifier for a chunk in a program
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub(crate) enum ChunkId {
    /// Main chunk of a module
    Module(ModuleId),
    /// Function chunk
    Function(FunctionId),
}

impl Display for ChunkId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ChunkId::Module(module_id) => write!(f, "#{module_id}"),
            ChunkId::Function(function_id) => write!(f, "#{function_id}"),
        }
    }
}

impl From<ModuleId> for ChunkId {
    fn from(module_id: ModuleId) -> Self {
        ChunkId::Module(module_id)
    }
}

impl From<FunctionId> for ChunkId {
    fn from(function_id: FunctionId) -> Self {
        ChunkId::Function(function_id)
    }
}

/// Collection of related instructions
///
/// A program consists of a series of chunks. A chunk is either a module's
/// main chunk (everything outside functions) or a function body.
#[derive(Debug, Default)]
pub(crate) struct Chunk {
    /// Chunk instructions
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
    /// Parsed local module
    ///
    /// This includes the root module. Use [`self.root_module_id`] (or
    /// [`Self::root`]) to get it. Generally each module will map to a
    /// source, but constructed modules do not have any sources.
    ///
    /// `IndexMap` preserves insert order, which is useful for debugging.
    modules: IndexMap<ModuleId, Module>,
    /// ID of the root module
    ///
    /// For constructed modules this will be [`Module::Constructed`]. For
    /// parsed root modules, it will be `self.sources.root_id()`.
    root_module_id: ModuleId,
    /// Source(s) that were parsed to make this program
    sources: SourceTable,
    /// A debug table of source spans for each node
    ///
    /// This will help us produce good error messages at runtime
    spans: SpanTable,
}

impl ParsedProgram {
    /// Get a local module by its source ID
    ///
    /// # Panics
    ///
    /// Panic if the module isn't in the map. Indicates a compilation bug.
    fn module(&self, id: ModuleId) -> &Module {
        self.modules
            .get(&id)
            .unwrap_or_else(|| panic!("Missing module {id:?}"))
    }

    /// Get the root module of the program
    ///
    /// # Panics
    ///
    /// Panic if the root module isn't in the map. Indicates a compilation bug.
    fn root(&self) -> &Module {
        self.module(self.root_module_id)
    }

    /// Apply an AST visitor to each module in the collection
    fn walk_all(&mut self, visitor: &mut dyn AstVisitor) {
        for module in self.modules.values_mut() {
            module.walk(visitor);
        }
    }
}
