//! Compiled PetitScript assembly code
//!
//! PetitScript compiles source code to a simple assembly language. The assembly
//! is executed by a stack machine interpreter. There are three ways to get a
//! compiled assembly [`Program`]:
//!
//! - [Parse and compile from source](Program::parse)
//! - [Compile from a constructed AST](Program::compile_ast)
//! - [Parse directly from assembly](Program::parse_asm)

mod compile;
#[cfg(feature = "unstable-asm")]
mod format;

#[cfg(feature = "unstable-asm")]
pub use format::{AssemblyError, AssemblyErrorKind};

use crate::{
    NativeModuleName, Source, Value,
    ast::{
        Ast, BinaryOperator, Identifier, Literal, Module, NodeId, UnaryOperator,
    },
    error::ParseErrors,
    source::{SourceId, SourceTable, SpanTable},
    util::impl_id,
    value::Function,
};
use indexmap::IndexMap;
use std::{ops::AddAssign, sync::Arc};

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
#[derive(Clone, Debug)]
pub struct Program {
    /// Unique ID for the program
    id: ProgramId,
    /// Compiled functions keyed by their ID
    ///
    /// Each ID is unique across the whole program, so all functions across all
    /// modules can be stored in a single map.
    ///
    /// `IndexMap` preserves insert order, which is useful for debugging.
    functions: Arc<IndexMap<FunctionId, CompiledFunction>>,
    /// Main chunk for each compiled module
    ///
    /// `IndexMap` preserves insert order, which is useful for debugging.
    ///
    /// # Invariants
    ///
    /// - `len > 0`
    /// - First module is the root
    modules: Arc<IndexMap<ModuleId, Chunk>>,

    /// AST from which this program was compiled
    ///
    /// This also provides the source and span tables.
    ast: Arc<Ast>,
}

impl Program {
    /// Compile a constructed abstract syntax tree into a program
    ///
    /// This is helpful for environments where an AST is constructed rather
    /// than by parsing source code.
    ///
    /// ## Errors
    ///
    /// Return an error if the program is semantically invalid. This covers any
    /// error case that is possible to construct an AST for, but would not
    /// be valid syntax in source code. Examples include a module providing
    /// multiple default exports or a `return` statement outside a function.
    pub fn compile_ast(module: Module) -> Result<Self, ParseErrors> {
        let ast = Ast::build(module);
        compile::compile(ast)
    }

    /// Parse and compile some source code into an executable program
    ///
    /// The returned program can be executed with
    /// [`World::new`](crate::World::new) and [`World::run`](crate::World::run).
    ///
    /// # Errors
    ///
    /// Return an error if the program is syntactically invalid.
    pub fn parse(source: impl Into<Source>) -> Result<Self, ParseErrors> {
        let ast = Ast::parse(source.into())?;
        compile::compile(ast)
    }

    /// Get this program's unique ID
    pub(crate) fn id(&self) -> ProgramId {
        self.id
    }

    /// Get a compiled function by ID
    ///
    /// # Panics
    ///
    /// Panic if the function isn't in the map. This indicates a compilation
    /// bug, or the function ID is from a different program.
    pub(crate) fn function(&self, id: FunctionId) -> &CompiledFunction {
        self.functions
            .get(&id)
            .unwrap_or_else(|| panic!("Missing function {id:?}"))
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
        self.ast
            .modules
            .get(&id)
            .unwrap_or_else(|| panic!("Missing module {id:?}"))
    }

    /// Get the root source module of the program
    ///
    /// # Panics
    ///
    /// Panic if the root module isn't in the map.
    pub fn root_ast(&self) -> &Module {
        self.module_ast(self.root_module_id())
    }

    /// Get the ID of the entrypoint module
    pub(crate) fn root_module_id(&self) -> ModuleId {
        self.ast.root_module_id
    }

    /// Get the sources parsed to make this program
    pub fn sources(&self) -> &SourceTable {
        &self.ast.sources
    }

    /// Get the source span table
    pub(crate) fn spans(&self) -> &SpanTable {
        &self.ast.spans
    }

    /// Get an instruction by its pointer
    pub(crate) fn instruction(
        &self,
        pointer: InstructionPointer,
    ) -> Option<&Instruction> {
        let chunk = match pointer.chunk {
            ChunkId::Module(id) => self.module(id),
            ChunkId::Function(id) => &self.function(id).chunk,
        };
        // Returns None once we've run past the end of the chunk
        chunk.instructions.get(pointer.index)
    }
}

#[cfg(feature = "unstable-asm")]
#[doc(hidden)]
impl Program {
    /// Parse *assembly* code into an executable program
    ///
    /// Assembly code is not compiled, only parsed. The assembly code maps 1:1
    /// to the instructions executed at runtime.
    ///
    /// Assembly code is not intended to be handwritten. It can be generated
    /// by printing a previously compiled program. This is useful primarily for
    /// debugging the PetitScript runtime. PetitScript assembly files use the
    /// extension `.psm`.
    pub fn parse_asm(source: impl Into<Source>) -> Result<Self, AssemblyError> {
        format::parse(source.into())
    }

    /// Get the source text that generated a specific AST node
    pub(crate) fn node_text(&self, id: NodeId) -> Option<&str> {
        let span = self.spans().get(id)?;
        Some(self.sources().span_text(span))
    }
}

#[cfg(feature = "unstable-debug")]
#[doc(hidden)]
impl Program {
    /// Get a pointer to the instruction at the given source/line
    ///
    /// Return `None` if the source ID isn't valid, if the line is out of
    /// bounds, or if there isn't an instruction on that line. If multiple
    /// instructions map to the given line, return the *first* one.
    ///
    /// # Panics
    ///
    /// Panic if the source ID is not in this program's source table.
    pub fn find_instruction(
        &self,
        source_id: SourceId,
        line: u32,
    ) -> Option<InstructionPointer> {
        let source = self.sources().get(source_id);
        let offset = source.to_offset(line, 1)?;

        // This could theoretically be faster by pre-filtering chunks by source,
        // but we don't plumb that information through. This is only used in
        // the debugger though, so I'm not gonna optimize it.
        let mut chunks = self
            .modules
            .iter()
            .map(|(id, chunk)| (ChunkId::from(*id), chunk))
            .chain(
                self.functions
                    .values()
                    .map(|function| (function.id.into(), &function.chunk)),
            );
        // Find the first instruction matching the line
        chunks.find_map(|(chunk_id, chunk)| {
            let index = chunk.instructions.iter().position(|instruction| {
                self.spans()
                    .get(instruction.source_node)
                    .is_some_and(|span| {
                        span.source_id == source_id
                            && span.start_offset <= offset
                            && offset <= span.end_offset
                    })
            })?;
            Some(InstructionPointer {
                chunk: chunk_id,
                index,
            })
        })
    }

    /// Get the ID of a source by its path
    ///
    /// The input path does not need to be absolute. It will be canonicalized.
    pub fn source_id(&self, path: &std::path::Path) -> Option<SourceId> {
        use std::fs;

        // Source paths aren't necessarily absolute, so we need to canonicalize
        let path = fs::canonicalize(path).ok()?;
        self.sources().iter().find_map(|(id, source)| {
            let p = fs::canonicalize(source.path()?).ok()?;
            (p == path).then_some(*id)
        })
    }
}

/// Unique ID for a program
///
/// Each program gets a unique ID. This connects a program to the function
/// values it generates.
///
/// Each ID is randomly generated, so there is an extremely small chance of
/// collision. It also means two identical programs compiled from the same
/// source code will *not* have the same ID, which is intentional.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
pub(crate) struct ProgramId(u32);

impl ProgramId {
    /// Generate a new random program ID
    pub(crate) fn new() -> Self {
        Self(fastrand::u32(..))
    }
}

/// Unique ID for a module in a program
///
/// This is very similar to [`SourceId`], but can also be used to track
/// constructed modules. Sources specifically refer to source code, and not all
/// modules derive from source code.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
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

impl From<SourceId> for ModuleId {
    fn from(source_id: SourceId) -> Self {
        Self::Source(source_id)
    }
}

/// Unique identifier for a chunk in a program
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
pub(crate) enum ChunkId {
    /// Main chunk of a module
    Module(ModuleId),
    /// Function chunk
    Function(FunctionId),
}

impl From<ModuleId> for ChunkId {
    fn from(module_id: ModuleId) -> Self {
        Self::Module(module_id)
    }
}

impl From<FunctionId> for ChunkId {
    fn from(function_id: FunctionId) -> Self {
        Self::Function(function_id)
    }
}

/// Unique ID for a function
///
/// This ID is unique among all functions, across all modules, in a program.
#[derive(Copy, Clone, Debug, Default, Eq, Hash, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub struct FunctionId(u16);

impl_id!(FunctionId);

/// A function compiled to its instructions
///
/// A [`FunctionDefinition`](crate::ast::FunctionDefinition) is the parsed AST
/// of a function. This is the compiled version with executable instructions.
#[derive(Debug, PartialEq)]
pub struct CompiledFunction {
    pub id: FunctionId,
    /// Descriptive name for this function
    ///
    /// This is inferred from its declaration.
    pub name: Option<Box<str>>,
    /// Number of parameters accepted
    ///
    /// This does **not** include the rest parameter if present.
    pub arity: usize,
    /// Is the final parameters a `...` arg?
    pub rest: bool,
    /// Locals captured in this function body
    ///
    /// Each referenced local must be visible where the function is defined.
    /// The compiler tells the VM which slots need to be captured. The VM will
    /// find those values, clone them, and store them in the created function
    /// object.
    pub captures: Vec<CaptureSlot>,
    /// Body code
    pub chunk: Chunk,
}

impl CompiledFunction {
    /// Get the display name for the function
    pub fn name(&self) -> &str {
        self.name.as_deref().unwrap_or(Function::ANONYMOUS)
    }
}

/// Collection of related instructions
///
/// A program consists of a series of chunks. A chunk is either a module's
/// main chunk (everything outside functions) or a function body.
#[derive(Debug, Default, PartialEq)]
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

/// Executable instruction for the stack VM
///
/// A compiled module is composed of instructions.
#[derive(Debug, PartialEq)]
pub(crate) struct Instruction {
    /// Instruction content
    pub kind: InstructionKind,
    /// ID of the AST node that generated this instruction
    ///
    /// This is used to map executed code back to source locations.
    pub source_node: NodeId,
}

/// Variants of [`Instruction`]
///
/// Each instruction defines its expected temporary stack layout before and
/// after execution. In these diagrams, the left value is the active value.
#[derive(Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub(crate) enum InstructionKind {
    /// Pop the active value and, if it's a promise, resolve it
    ///
    /// If the value is anything other than a promise, push it back untouched.
    ///
    /// # Temps
    ///
    /// Before: `[promise]`
    /// After: `[resolved]`
    Await,

    /// Pop the top two values and apply an operation to them
    ///
    /// Result is pushed back onto the stack.
    ///
    /// # Temps
    ///
    /// Before: `[rhs, lhs]`
    ///
    /// After: `[outcome]`
    BinaryOperation(BinaryOperator),

    /// Push a new call frame and invoke a function
    ///
    /// Expects the function in the active place, and the arguments in an array
    /// in the place below that.
    ///
    /// Upon return to the call site, the active place will hold the return
    /// value of the function.
    ///
    /// # Temps
    ///
    /// Before: `[function (function), arguments]`
    ///
    /// After: `[argument_0, ..., argument_n]`
    Call,

    /// Move the active value to the local stack
    ///
    /// # Temps
    ///
    /// Before: `[value]`
    ///
    /// After: `[]`
    Declare(
        /// Identifier bound to the local
        ///
        /// This is *not* used for value resolution, it's just for debugging.
        /// Locals are resolved by slot because it's *fast*.
        Identifier,
    ),

    /// Move the active value to the default export
    ///
    /// Because `export default` applies to an expression rather than a bound
    /// name, this consumes a temporary from the stack.
    ///
    /// # Temps
    ///
    /// Before: `[value]`
    ///
    /// After: `[]`
    ExportDefault,

    /// Copy a local to a named export
    ///
    /// # Temps
    ///
    /// N/A
    ExportNamed {
        /// Name to export: `None` for default, `Some` for named exports
        identifier: Identifier,
        /// Stack slot containing the value to export
        slot: Slot,
    },

    /// Remove the top `n` values from the local stack
    ///
    /// The popped values are discarded.
    ///
    /// Use this to free variables when exiting a *scope*. It's not necessary
    /// when exiting a function because the entire frame will be discarded.
    ///
    /// # Temps
    ///
    /// N/A
    ///
    /// # Errors
    ///
    /// Error if there are less than `n` locals in the current **stack frame**.
    Free(usize),

    /// Push imported values from a module to the temp stack
    ///
    /// If the module is local, it **must be loaded** first with
    /// [`Self::LoadLocal`].
    ///
    /// The values are **early-bound**, meaning the compiler statically maps
    /// each imported name to a stack slot. This instruction tells the VM what
    /// order to push the corresponding values onto the stack. The values will
    /// be pushed in right-to-left order, so that the default import (if any)
    /// is in the active place, the first named import is below that, etc. This
    /// makes it easy to bind the declarations left-to-right.
    ///
    /// # Temps
    ///
    /// Before: `[]`
    ///
    /// After: `[default, named_0, ..., named_n]`
    Import {
        /// Import the default export?
        ///
        /// If `true`, the default export value will be pushed onto the stack
        /// *after* all named imports.
        default: bool,
        /// ID of the module to import
        module: ImportModule,
        /// Names to import, in the order of import
        ///
        /// Each corresponding value should be copied from the module's exports
        /// and pushed onto the stack. Push *right-to-left*, so the first name
        /// goes lowest on the stack. The compiler will bind each local name
        /// left-to-right.
        names: Box<[Identifier]>,
    },

    /// Jump a fixed number of instructions backward or forward
    ///
    /// # Temps
    ///
    /// Before: `[condition]` (`[]` if `condition=None`)
    ///
    /// After: Same as input (`[]` if `pop=true`)
    Jump {
        /// Jump if the condition passes
        ///
        /// The condition is evaluated on the active value. The value may be
        /// popped, depending on `pop`.
        condition: JumpCondition,
        /// Number of instructions to jump
        ///
        /// Negative for backward, positive for forward. The program counter
        /// will *not* be automatically incremented after a jump,
        /// unless the offset is 0.
        offset: i16,
        /// Pop the condition value
        ///
        /// If `true`, the condition will not be left on the stack. If `false`,
        /// it will be read without being popped. If `condition=None` but
        /// `pop=true`, **a value will still be popped!**
        pop: bool,
    },

    /// Execute a local module and store its exports
    ///
    /// If the module has already been loaded, do nothing. This should be
    /// run before any local import to ensure the module is loaded. It has to
    /// be a separate instruction because loading pushes a new chunk.
    ///
    /// Before: `[]`
    ///
    /// After: `[]`
    LoadLocal {
        /// ID of the module to import
        module: ModuleId,
    },

    /// Pop a fixed number of values from the stack and collect them into an
    /// array
    ///
    /// Always pops exactly `len` elements from the stack. Panics if not enough
    /// values are available.
    ///
    /// This is the inverse of [`Self::UnpackArray`].
    ///
    /// # Temps
    ///
    /// Before: `[element_n, ..., element_0]`
    ///
    /// After: `[[element_0, ..., element_n] (array)]`
    ///
    /// Any element that correponds to an index in `spreads` must be an array.
    PackArray {
        /// Number of elements to collect and pack
        len: usize,
        /// Index of the elements that are `...spread` into the array
        ///
        /// Each spread element must be an array value. Its elements will be
        /// concatenated onto the end of the target array.
        ///
        /// # Invariants
        ///
        /// - Each index is `< len`
        /// - No duplicates
        spreads: Box<[usize]>,
    },

    /// Pop a fixed number of values from the stack and collect them into an
    /// an object
    ///
    /// Always pops exactly `len` values from the stack. Panics if not enough
    /// values are available.
    ///
    /// # Temps
    ///
    /// Before: `[name_0, value_0, ..., name_n, value_n]`
    ///
    /// After: `[{name_0: value_0, ..., name_n: value_n} (object)]`
    PackObject {
        /// Number of *values* to collect and pack
        ///
        /// Each named property pops two values (name+value). Each spread
        /// property (`{...obj}`) only pops one.
        len: usize,
        /// Index of the values that are `...spread` into the object
        ///
        /// These are the indexes of the *values*, not the properties. If a
        /// literal has 3 named properties followed by a `...spread`, the index
        /// of that spread will be 6, not 3.
        ///
        /// Unlike [`Self::PackArray`], this does *not* error if a spread value
        /// is not an object. Anything other than an object is treated as `{}`.
        ///
        /// # Invariants
        ///
        /// - Each index is `< len`
        /// - No duplicates
        spreads: Box<[usize]>,
    },

    /// Concatenate the top `len` values on the temp stack into a string
    ///
    /// Each value will be stringified.
    ///
    /// # Temps
    ///
    /// Before: `[value_0, ..., value_n]`
    ///
    /// After: `[value_0.toString() + ... + value_n.toString()]`
    PackString { len: usize },

    /// Pop the active value from the temp stack
    ///
    /// The popped value is discarded.
    ///
    /// # Temps
    ///
    /// Before: `[value]`
    ///
    /// After: `[]`
    PopTemp,

    /// Get a property from a value
    ///
    /// Active slot holds the property value, the slot under that holds the
    /// target value (e.g. the object).
    ///
    /// # Temps
    ///
    /// Before: `[property (string), target]`
    ///
    /// After: `[target.property]`
    Property {
        /// If `true` and the target is nullish, return the target
        ///
        /// If `false` and the target is nullish, return an error.
        optional: bool,
    },

    /// Push a function pointer onto the stack
    ///
    /// This will look up the function from the function table and build a
    /// function value from its definition.
    ///
    /// # Temps
    ///
    /// Before: `[]`
    ///
    /// After: `[function (function)]`
    PushFunction(FunctionId),

    /// Push a scalar literal value onto the stack
    ///
    /// This only allows scalars for simplicity. Arrays/objects have different
    /// instructions.
    ///
    /// # Temps
    ///
    /// Before: `[]`
    ///
    /// After: `[value]`
    PushLiteral(Literal),

    /// Copy the value pointed to by a reference into the active place
    ///
    /// # Temps
    ///
    /// Before: `[]`
    ///
    /// After: `[referenced_value]`
    PushReference(Reference),

    /// Return from the current function
    ///
    /// The return value must be in the active temp slot when this is called.
    ///
    /// # Temps
    ///
    /// Before: `[return_value]`
    ///
    /// After: `[return_value]`
    Return,

    /// Pop the active temp and apply an operation to it
    ///
    /// Result is pushed back onto the temp stack.
    ///
    /// # Temps
    ///
    /// Before: `[operand]`
    ///
    /// After: `[outcome]`
    UnaryOperation(UnaryOperator),

    /// Pop the array in the active place and push it back as separate elements
    ///
    /// Always pushes exactly `len` elements to the stack (`len+1` if
    /// `rest=true`). The first element of the array will end up at the **top**
    /// of the stack.
    ///
    /// This is the inverse of [`Self::PackArray`].
    ///
    /// # Temps
    ///
    /// Before: `[[element_0, ..., element_n]]`
    ///
    /// After: `[element_0, ..., element_n]`
    UnpackArray {
        /// Number of elements to pull from the array
        ///
        /// The rest of the elements past `len` will be tossed (unless
        /// `rest=true`).
        len: usize,
        /// If `true`, collect all extra elements and push them as an
        /// additional array at the *bottom*
        rest: bool,
    },

    /// Pop a list of property names and an object from the temp stack and push
    /// the corresponding property values back to the stack
    ///
    ///
    /// Always pushes exactly `len` elements to the stack (`len+1` if
    /// `rest=true`). The pushed properties will be in *reverse* order of the
    /// read property names. This makes it easy to bind the values to names
    /// left-to-right.
    ///
    /// # Temps
    ///
    /// Before: `["name_n", ..., "name_0", {name_0: value_0, ..., name_n:
    /// value_n}]`
    ///
    /// After: `[value_0, ..., value_n]`
    UnpackObject {
        /// Number of properties to pop from the stack
        len: usize,
        /// If `true`, collect all extra properties and push them as an
        /// additional object at the *bottom*
        rest: bool,
    },
}

/// Pointer to an instruction in a specific chunk
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub struct InstructionPointer {
    /// Which chunk is executing?
    pub(crate) chunk: ChunkId,
    /// Index of the next instruction to execute in the chunk
    ///
    /// When this reaches the length of the chunk, the chunk is complete and
    /// the VM should return to the previous chunk.
    pub(crate) index: usize,
}

impl InstructionPointer {
    /// Create a pointer to the start of a chunk
    pub(crate) fn new(chunk: ChunkId) -> Self {
        Self { chunk, index: 0 }
    }
}

impl AddAssign<i16> for InstructionPointer {
    /// Jump a certain number of instructions forward/back
    fn add_assign(&mut self, rhs: i16) {
        self.index = self
            .index
            .checked_add_signed(rhs.into())
            .expect("Out-of-bounds jump");
    }
}

/// A value bound to a static identifier
///
/// The identifier is **never** used for value resolution. It's just for
/// debugging.
#[derive(Clone, Debug, PartialEq)]
#[non_exhaustive]
pub struct NamedValue {
    /// Identifier bound to the value
    ///
    /// Only included in debug mode, because it's useless otherwise.
    #[cfg(feature = "unstable-debug")]
    pub identifier: Identifier,
    pub value: Value,
}

/// Target module for an import statement
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub(crate) enum ImportModule {
    /// Import from another PetitScript module
    Local(ModuleId),
    /// Import from a native module provided by the environment at runtime
    Native(NativeModuleName),
}

/// Boolean condition to trigger a jump
///
/// Conditions are evaluated on the value in the active place, but it will *not*
/// be popped.
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum JumpCondition {
    /// Jump unconditionally
    None,
    /// Value is *not* `undefined`
    Defined,
    /// Value is *not* `null` or `undefined`
    Definedish,
    /// Value is falsy
    Falsy,
    /// Value is `null` or `undefined`
    Nullish,
    /// Value is truthy
    Truthy,
}

/// Reference to a bound value
#[derive(Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum Reference {
    /// Reference a captured value in the current closure
    ///
    /// Every called function stores its captures in the function object.
    Capture(usize),
    /// Reference a global value by identifier
    ///
    /// Globals are defined by the environment which is not available during
    /// parse, so they have to be late-bound.
    Global(Identifier),
    /// Reference a local value on the local stack
    ///
    /// Locals are defined lexically, so they can be mapped to their
    /// corresponding stack slots statically. The slot is relative to the
    /// current stack frame.
    Local(Slot),
}

/// Newtype for a slot index on the stack
///
/// Slot indexes are always relative to the start of the current call frame.
/// Slot 0 is the first (lowest) slot in the call frame, slot 1 is above that,
/// etc.
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub struct Slot(pub usize);

/// Pointer to a local in an ancestor stack frame
///
/// This is used to point to captures values when building a function object.
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub struct CaptureSlot {
    /// Number of frames *back*
    ///
    /// `1` for parent, `2` for grandparent, etc.
    pub frame_offset: usize,
    /// Slot within the ancestor frame
    pub slot: Slot,
}
