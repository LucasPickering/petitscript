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
use std::collections::HashMap;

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
    /// Compiled functions keyed by their ID
    functions: HashMap<FunctionId, CompiledFunction>,
    /// Additional local modules, each keyed by its source (AST)
    ///
    /// These modules are all imported by `import ... from './local'`. All
    /// imported modules are flattened into this list.
    imported_modules: HashMap<SourceId, Module>,
    /// Compiled instructions for the main script body
    ///
    /// This includes everything outside a function.
    main_chunk: Chunk,
    /// Entrypoint module (AST)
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
    pub(crate) fn chunk(&self) -> &Chunk {
        &self.main_chunk
    }

    /// Get a compiled function by ID
    ///
    /// ## Panics
    ///
    /// Panic if the function isn't in the map. This indicates a compilation
    /// error, or the function ID is from a different world. TODO add some
    /// mechanism to make the world match.
    pub(crate) fn function(&self, id: FunctionId) -> &CompiledFunction {
        self.functions.get(&id).expect("TODO unknown function")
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

/// TODO
#[derive(Clone, Debug)] // TODO remove Clone once not needed by VM
pub enum Instruction {
    /// Pop the top two values and apply an operation to them
    ///
    /// Top value is the **right-hand** side, second value is left-hand side.
    /// Result is pushed back onto the stack.
    BinaryOperation(BinaryOperator),
    /// Push a new call frame and invoke a function
    ///
    /// When this instruction is reached, the top two stack slots should contain
    /// the function in the second slot and the argument array in the active
    /// slot.
    ///
    /// Upon completion of the call, the active value will be the return value
    /// of the function.
    Call,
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
        identifier: Identifier,
        /// Stack slot containing the value to export
        slot: Slot,
    },
    /// Jump a fixed number of instructions backward or forward
    Jump {
        /// Jump if the condition is `None` or truthy
        ///
        /// The condition is evaluated on the active value. The value is *not*
        /// popped off the stack.
        condition: Option<JumpCondition>,
        /// Number of instructions to jump
        ///
        /// Negative for backward, positive for forward. The program counter
        /// will *not* be automatically incremented after a jump,
        /// unless the offset is 0.
        offset: i16,
    },
    /// Pop the active value
    ///
    /// The popped value is thrown away.
    Pop,
    /// Get a property from a value
    ///
    /// Active slot holds the property value, the slot under that holds the
    /// target value (e.g. the object).
    Property {
        /// If `true` and the target is nullish, return the target
        ///
        /// If `false` and the target is nullish, return an error.
        optional: bool,
    },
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
    /// Copy the value of a global into the active slot
    ///
    /// TODO
    PushReferenceGlobal {
        /// Identifier of the referenced value
        ///
        /// References are late-bound, meaning the lookup doesn't occur until
        /// runtime. This mirrors JS behavior and enables globals to be defined
        /// (via the engine) *after* a program is parsed.
        ///
        /// TODO update thing
        identifier: Identifier,
    },
    /// Copy the value of a local into the active slot
    ///
    /// TODO
    PushReferenceLocal {
        /// TODO
        slot: Slot,
    },
    /// Return from the current function
    ///
    /// The return value must be in the active slot when this is called.
    Return,
}

/// Boolean condition to trigger a jump
///
/// Conditions are evaluated on the value in the active slot, but it will *not*
/// be popped.
#[derive(Copy, Clone, Debug)]
pub enum JumpCondition {
    /// Value is falsy
    Falsy,
    /// Value is `null` or `undefined`
    Nullish,
}

/// TODO
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
pub struct FunctionId(u16);

/// TODO
#[derive(Debug)]
pub struct CompiledFunction {
    pub id: FunctionId,
    /// Number of parameters accepted
    ///
    /// This does **not** include the rest parameter if present.
    pub arity: usize,
    /// Is the final parameters a `...` arg?
    pub rest: bool,
    /// Body code
    pub chunk: Chunk,
}

/// Newtype for a slot index on the stack
///
/// Slot indexes are always relative to the start of the current call frame.
#[derive(Copy, Clone, Debug)]
pub struct Slot(pub usize);
