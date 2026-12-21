//! VM assembly instructions and codegen

use crate::{
    Program,
    asm::{
        Ast, CaptureSlot, Chunk, ChunkId, CompiledFunction, FunctionId,
        ImportModule, Instruction, InstructionKind, JumpCondition, ModuleId,
        ProgramId, Reference, Slot,
    },
    ast::{
        ArrayLiteral, ArrayPatternElement, ArrayPatternElementKind,
        BinaryOperation, Binding, BindingKind, Block, Declaration,
        ExportDeclaration, ExportDeclarationKind, Expression, ExpressionKind,
        FunctionBody, FunctionCall, FunctionDefinition, FunctionParameters,
        Identifier, IdentifierNode, If, ImportDeclaration, ImportModuleKind,
        Literal, LogicalOperation, LogicalOperator, Module, Node, NodeId,
        ObjectLiteral, ObjectProperty, ObjectPropertyKind, PropertyAccess,
        PropertyName, PropertyNameKind, Statement, StatementKind,
        TemplateChunk, TemplateChunkKind, TemplateLiteral, TernaryConditional,
        UnaryOperation, Variable,
    },
    error::{ParseError, ParseErrorKind, ParseErrors},
    util::Id,
};
use indexmap::IndexMap;
use std::collections::VecDeque;

/// Compile a parsed program into a VM assembly program
///
/// Most static errors are caught by parsing, but some are caught during
/// compilation. Any invalid code that can be generated procedurally by
/// directly build an AST can be caught here. For example, duplicate exports.
pub fn compile(ast: Ast) -> Result<Program, ParseErrors> {
    let mut compiler = Compiler::new(&ast);
    compiler.compile_all();
    if compiler.errors.is_empty() {
        // Split chunks into module vs function
        let (modules, functions) = compiler.compiled.into_values().fold(
            (IndexMap::new(), IndexMap::new()),
            |(mut modules, mut functions), unit| {
                match unit {
                    CompilationUnit::Module { id, state, .. } => {
                        modules.insert(id, state.chunk);
                    }
                    CompilationUnit::Function {
                        id,
                        captures,
                        name,
                        arity,
                        rest,
                        state,
                        ..
                    } => {
                        // Finalize the function
                        let function = CompiledFunction {
                            id,
                            name,
                            arity,
                            rest,
                            captures,
                            chunk: state.chunk,
                        };
                        functions.insert(id, function);
                    }
                }
                (modules, functions)
            },
        );

        Ok(Program {
            id: compiler.program_id,
            modules,
            functions,
            // AST fields
            ast_modules: ast.modules,
            root_module_id: ast.root_module_id,
            sources: ast.sources,
            spans: ast.spans,
        })
    } else {
        Err(ParseErrors {
            errors: compiler.errors,
            sources: ast.sources,
        })
    }
}

/// State for code generation
///
/// The compiler holds two types of state:
/// - The built program being compiled (instructions and functions)
/// - Transient state needed during compilation (e.g. locals)
///
/// A new compiler is built for each module to make sure state stays isolated.
struct Compiler<'ast> {
    /// AST being compiled
    ast: &'ast Ast,
    /// Compilation state for the chunk currently being compiled
    ///
    /// `None` only between chunks.
    active_unit: Option<CompilationUnit>,
    /// Chunks that we've *finished* compiling
    ///
    /// This will be split into functions+modules after everything is compiled.
    compiled: IndexMap<ChunkId, CompilationUnit>,
    /// Error(s) that have occurred during compilation
    ///
    /// If this is non-empty at the end of compilation, the compilation will
    /// fail.
    errors: Vec<ParseError>,
    /// ID of the next function to define
    ///
    /// Function IDs are global across the program, so this is shared.
    next_function_id: FunctionId,
    /// Random ID for the program being compiled
    program_id: ProgramId,
    /// Chunks to be compiled after the current one is done
    ///
    /// Chunks are added to the queue in the order they are referenced. For
    /// modules, that's when they're imported. For functions, it's where
    /// they're defined.
    ///
    /// We can compile chunks linearly rather than recursively because they are
    /// independent. Module's don't need any static information about their
    /// imports, and callers don't need static info about their callees.
    queue: VecDeque<QueuedChunk<'ast>>,
}

impl<'ast> Compiler<'ast> {
    fn new(ast: &'ast Ast) -> Self {
        let module_id = ast.root_module_id;
        let initial_chunk = QueuedChunk::Module {
            id: module_id,
            module: ast.root(),
        };
        Compiler {
            ast,
            active_unit: None,
            compiled: IndexMap::new(),
            errors: vec![],
            next_function_id: FunctionId::INITIAL,
            program_id: ProgramId::new(),
            queue: VecDeque::from_iter([initial_chunk]),
        }
    }

    /// Compile until there's nothing left to compile
    fn compile_all(&mut self) {
        while let Some(chunk) = self.queue.pop_front() {
            // Initialize the new unit and compile it
            match chunk {
                QueuedChunk::Module { id, module } => {
                    self.active_unit = Some(CompilationUnit::Module {
                        id,
                        state: CompilationUnitState::default(),
                    });
                    self.compile(module);
                    self.compiled
                        .insert(id.into(), self.active_unit.take().unwrap());
                }
                QueuedChunk::Function {
                    id,
                    parent,
                    definition,
                } => {
                    self.active_unit = Some(CompilationUnit::Function {
                        id,
                        captures: vec![],
                        async_: definition.async_,
                        name: definition
                            .name
                            .as_ref()
                            .map(|identifier| identifier.as_str().into()),
                        // Do NOT include ...rest in the arity
                        arity: definition.parameters.parameters.len(),
                        rest: definition.parameters.rest.is_some(),
                        parent,
                        state: CompilationUnitState::default(),
                    });
                    self.compile(definition);
                    self.compiled
                        .insert(id.into(), self.active_unit.take().unwrap());
                }
            }
        }
    }

    /// Compile a node, adding its instructions to the list
    ///
    /// Because [`Compile`] requires [`Node`], anything passed to this has an
    /// AST node ID. The compiler tracks which nodes are being compiled in a
    /// stack. It uses this to attach the current node ID to each generated
    /// instruction or error.
    ///
    /// If an error occurs during compilation, it will be registered in the
    /// compiler. Node types implement [`Compile::compile`], which fails
    /// fast if a child has an error. This registers the error instead of
    /// propagating it so parent and sibling nodes can keep compiling.
    fn compile(&mut self, node: &'ast impl Compile) {
        self.unit_state_mut().node_stack.push(node.id());
        let result = node.compile(self);
        if let Err(error) = result {
            self.register_error(error);
        }
        self.unit_state_mut().node_stack.pop();
    }

    /// Backpatch the offset of a jump instruction to jump to the end of the
    /// instruction list
    ///
    /// Sometimes jumps have to be inserted before the code they intend to
    /// jump over. They're initially inserted with an offset of 0, then
    /// backpatched once the subsequent code has been generated. This should be
    /// called immediately after generating the code to skip, so the jump offset
    /// will point to the next generated instruction.
    fn backpatch_jump(&mut self, patch: JumpPatch) {
        let index = patch.index;
        let chunk = &mut self.unit_state_mut().chunk;
        let len = chunk.len();
        match &mut chunk.instructions[index].kind {
            InstructionKind::Jump { offset, .. } => {
                *offset = (len - index) as i16;
            }
            instruction => panic!(
                "Cannot backpatch instruction {instruction:?} at {index} (not a jump)"
            ),
        }
    }

    /// Generate code to collect a list of expressions into an array
    ///
    /// Used for both array literals and function args.
    fn compile_array(
        &mut self,
        elements: impl IntoIterator<Item = (&'ast Expression, bool)>,
    ) {
        // Push all elements, then pack them into an array. We'll push
        // left-to-right because the expressions semantically need to be
        // evaluated in that direction.
        // For [1, ...[2, 3]], generate something like:
        //
        // PUSH_LITERAL literal=1
        // ; inner array
        // PUSH_LITERAL literal=2
        // PUSH_LITERAL literal=3
        // PACK_ARRAY len=2 spreads=[]
        // ; [2,3] <- active
        // ; 1
        // PACK_ARRAY len=2 spreads=[1]
        // ; [1,2,3] <- active

        // Evaluate each element
        let mut len = 0;
        let mut spreads = Vec::new();
        for (i, (expression, spread)) in elements.into_iter().enumerate() {
            self.compile(expression);
            len += 1;
            if spread {
                spreads.push(i);
            }
        }
        self.push(InstructionKind::PackArray {
            len,
            spreads: spreads.into(),
        });
    }

    /// Compile an optional `init` expression
    ///
    /// Use this for structed bindings and function parameters that use an `=
    /// init` expression to replace `undefined`.
    fn compile_init(&mut self, init: Option<&'ast Expression>) {
        if let Some(init) = init {
            let patch = self.push_jump(JumpCondition::Defined, false);
            self.push(InstructionKind::PopTemp);
            self.compile(init);
            self.backpatch_jump(patch);
        }
    }
    /// Get the ID of the node currently being compiled
    ///
    /// # Panics
    ///
    /// Panic if no node is being compiled currently.
    fn current_node(&self) -> NodeId {
        *self
            .unit_state()
            .node_stack
            .last()
            .expect("No node being compiled")
    }

    /// Declare an identifier for a local on the stack
    ///
    /// Return an error if the identifier is already declared in the current
    /// scope.
    fn declare(
        &mut self,
        identifier: &IdentifierNode,
    ) -> Result<(), ParseErrorKind> {
        let state = self.unit_state_mut();
        // If the identifier already exists *at the same scope*, that's illegal
        if state.locals.iter().any(|l| {
            l.identifier == identifier.identifier
                && l.scope == state.current_scope
        }) {
            Err(ParseErrorKind::DuplicateBinding {
                identifier: identifier.identifier.clone(),
            })
        } else {
            state.locals.push(Local {
                identifier: identifier.identifier.clone(),
                scope: state.current_scope,
            });
            // Move the temp to the local stack
            self.push(InstructionKind::Declare(identifier.identifier.clone()));
            Ok(())
        }
    }

    /// Declare a new nested lexical scope
    fn enter_scope(&mut self) {
        self.unit_state_mut().current_scope += 1;
    }

    /// Exit the current lexical scope, freeing its locals
    ///
    /// ## Panics
    ///
    /// Panics if already in the global scope.
    fn exit_scope(&mut self) {
        let state = self.unit_state_mut();
        state.current_scope = state
            .current_scope
            .checked_sub(1)
            .expect("Cannot exit global scope");

        // Free the locals from this scope.
        // Each scope is contiguous, so find where the current starts.
        let index = state
            .locals
            .iter()
            .position(|local| local.scope > state.current_scope)
            .unwrap_or(state.locals.len());
        let n = state.locals.drain(index..).count();
        self.push(InstructionKind::Free(n));
    }

    /// Push an instruction into the current chunk
    ///
    /// This instruction will be attributed to the [current
    /// node](Self::current_node).
    fn push(&mut self, instruction: InstructionKind) {
        let source_node = self.current_node();
        self.unit_state_mut().chunk.instructions.push(Instruction {
            kind: instruction,
            source_node,
        });
    }

    /// Push a jump instruction into the current chunk
    ///
    /// Most jumps go forward in a program, which means the number of
    /// instructions to jump may not be known yet. The jump is inserted with
    /// an offset of 0. That offset needs to be updated later once the
    /// subsequent code has been generated. Finalize the jump by calling
    /// [`Compiler::backpatch_jump`] with the returned patch.
    fn push_jump(&mut self, condition: JumpCondition, pop: bool) -> JumpPatch {
        let index = self.unit_state_mut().chunk.len();
        self.push(InstructionKind::Jump {
            condition,
            offset: 0,
            pop,
        });
        JumpPatch { index }
    }

    /// Push a `PUSH` instruction to push a literal
    fn push_literal(&mut self, literal: Literal) {
        self.push(InstructionKind::PushLiteral(literal));
    }

    /// Queue a local module for compilation
    fn queue_module(&mut self, id: ModuleId) {
        let module = self.ast.module(id);
        // Queue the module to be compiled later. If it's is already compiled OR
        // queued, don't queue it.
        let is_queued = self.compiled.contains_key(&ChunkId::from(id))
            || self.queue.iter().any(|chunk| {
                matches!(chunk, QueuedChunk::Module { id: o, .. } if o == &id)
            });
        if !is_queued {
            self.queue.push_back(QueuedChunk::Module { id, module });
        }
    }

    /// Queue a function for compilation, returning its new ID
    fn queue_function(
        &mut self,
        definition: &'ast FunctionDefinition,
    ) -> FunctionId {
        let id = self.next_function_id.increment();

        let unit = self.unit();
        self.queue.push_back(QueuedChunk::Function {
            id,
            parent: Parent {
                id: unit.chunk_id(),
                local_cutoff: unit.state().locals.len(),
            },
            definition,
        });
        id
    }

    /// Compute a reference to the given identifier
    ///
    /// - If it's in our frame, it's a local.
    /// - If it's in a parent frame, it's an upvalue.
    /// - Otherwise, it's (hopefully) a global.
    ///
    /// Globals are defined at runtime, so we can't tell the different between
    /// globals and unbound references here.
    fn reference(&mut self, identifier: &Identifier) -> Reference {
        let unit = self.unit();
        if let Some(slot) = self.unit().local(identifier, None) {
            Reference::Local(slot)
        } else if let Some(capture_slot) = unit
            .parent()
            .and_then(|parent| self.resolve_capture(parent, identifier))
        {
            let CompilationUnit::Function { captures, .. } = self.unit_mut()
            else {
                // Modules don't have parents
                panic!("Unit with a parent must be a function")
            };
            // Bind this capture to the function definition. At runtime, the
            // captured value will be in the corresponding slot in the captures.
            captures.push(capture_slot);
            Reference::Capture(captures.len() - 1)
        } else {
            // This is the root chunk and we still didn't find it
            Reference::Global(identifier.clone())
        }
    }

    /// Find the source of a captured value for a closure
    ///
    /// Recursively walk down the call stack to find the nearest ancestor that
    /// has bound the given identifier. Return `None` if `unit` is the module
    /// root and the identifier is not bound.
    fn resolve_capture(
        &self,
        parent: &Parent,
        identifier: &Identifier,
    ) -> Option<CaptureSlot> {
        let unit = self
            .compiled
            .get(&parent.id)
            // We compile top-to-bottom, so the parent must be done
            .unwrap_or_else(|| panic!("Uncompiled parent {:?}", parent.id));

        // First, check our local scope
        unit.local(identifier, Some(parent.local_cutoff))
            .map(|slot| CaptureSlot {
                frame_offset: 1, // Start at 1 since this is already a parent
                slot,
            })
            .or_else(|| {
                // Not in the local - check the parent.
                // If there's no parent, then it's not defined.
                let parent = unit.parent()?;
                self.resolve_capture(parent, identifier)
                    .map(|capture_slot| CaptureSlot {
                        frame_offset: capture_slot.frame_offset + 1,
                        slot: capture_slot.slot,
                    })
            })
    }

    /// Generate and register a compile error at the current node
    fn register_error(&mut self, error: ParseErrorKind) {
        // Span could be unknown if the AST was generated dynamically
        let span = self.ast.spans.get(self.current_node());
        self.errors.push(ParseError { error, span });
    }

    fn unit(&self) -> &CompilationUnit {
        self.active_unit
            .as_ref()
            .expect("No active compilation unit")
    }

    fn unit_mut(&mut self) -> &mut CompilationUnit {
        self.active_unit
            .as_mut()
            .expect("No active compilation unit")
    }

    fn unit_state(&self) -> &CompilationUnitState {
        self.unit().state()
    }

    fn unit_state_mut(&mut self) -> &mut CompilationUnitState {
        match self.unit_mut() {
            CompilationUnit::Module { state, .. }
            | CompilationUnit::Function { state, .. } => state,
        }
    }
}

/// A chunk to compile later
enum QueuedChunk<'ast> {
    Module {
        id: ModuleId,
        module: &'ast Module,
    },
    Function {
        id: FunctionId,
        /// Pointer to the unit containing the function's definition
        parent: Parent,
        definition: &'ast FunctionDefinition,
    },
}

/// One module/function to be compiled
///
/// This is like a chunk, but also encompasses the metadata attached to each
/// chunk that's needed during compilation.
#[derive(Debug)]
enum CompilationUnit {
    Function {
        id: FunctionId,
        /// Pointers to the values that need to be cloned into the function
        /// object at runtime
        captures: Vec<CaptureSlot>,
        /// Does this function allow `await` in its body?
        async_: bool,
        name: Option<Box<str>>,
        arity: usize,
        rest: bool,
        /// Pointer to the unit containing the function's definition
        parent: Parent,
        state: CompilationUnitState,
    },
    Module {
        id: ModuleId,
        state: CompilationUnitState,
    },
}

impl CompilationUnit {
    fn allows_async(&self) -> bool {
        match self {
            CompilationUnit::Function { async_, .. } => *async_,
            // Module root always allows async
            CompilationUnit::Module { .. } => true,
        }
    }

    fn chunk_id(&self) -> ChunkId {
        match self {
            CompilationUnit::Function { id, .. } => (*id).into(),
            CompilationUnit::Module { id, .. } => (*id).into(),
        }
    }

    /// Get the local slot bound to the given identifier
    ///
    /// Return `None` if the identifier is unbound. If `cutoff` is given, then
    /// only locals *before* that index will be considered. Use this for
    /// closure capture searches.
    fn local(
        &self,
        identifier: &Identifier,
        cutoff: Option<usize>,
    ) -> Option<Slot> {
        let state = self.state();
        let locals = cutoff
            .map(|cutoff| &state.locals[..cutoff])
            .unwrap_or(&state.locals);
        locals
            .iter()
            .rposition(|local| &local.identifier == identifier)
            .map(Slot)
    }

    /// Get a pointer to this unit's parent unit
    ///
    /// `None` for modules, `Some` for functions.
    fn parent(&self) -> Option<&Parent> {
        match self {
            CompilationUnit::Function { parent, .. } => Some(parent),
            CompilationUnit::Module { .. } => None,
        }
    }

    fn state(&self) -> &CompilationUnitState {
        match self {
            CompilationUnit::Function { state, .. }
            | CompilationUnit::Module { state, .. } => state,
        }
    }
}

/// Fields of [`CompilationUnit`] common to all variants
#[derive(Debug, Default)]
struct CompilationUnitState {
    /// Partially compiled chunk
    ///
    /// Instructions are pushed into this as the chunk is compiled.
    chunk: Chunk,
    /// Scope depth of the AST node currently being compiled
    ///
    /// `0` for the chunk's root scope and increasing by `1` for each
    /// block/function body (each pair of `{}`).
    ///
    /// Lexically, functions' scopes are children of the parent chunk's scope.
    /// However at runtime, that's achieved via captures rather than scoping.
    /// Therefore, each chunk's scope is independent.
    current_scope: u16,
    /// List of bindings declared in the chunk
    ///
    /// Each local corresponds to a slot on the value stack.
    ///
    /// # Invariants
    ///
    /// - For each element, `depth` is greater than or equal to `depth` of the
    ///   previous element. This means for any depth `n`, its locals will be
    ///   contiguous in this list.
    locals: Vec<Local>,
    /// Stack of AST nodes actively being compiled
    ///
    /// When beginning to compile an AST node, it's pushed onto the stack. This
    /// connects each generated instruction back to its source AST node. The
    /// node is popped when it's done compiling.
    node_stack: Vec<NodeId>,
}

/// Pointer to a parent chunk
///
/// Used to calculate captures in a function body. This describes what names
/// are available from the parent at the point of the child function's
/// definition.
#[derive(Debug)]
struct Parent {
    /// ID of the parent in the pool of compiled units
    id: ChunkId,
    /// Number of locals available from the parent to the child
    ///
    /// This is the index of the first local *not* available to the child.
    ///
    /// ```js
    /// const x = 3;
    /// const y = 4;
    /// const f = () => x + y;
    /// const z = 3;
    /// ```
    ///
    /// In this case, the cutoff will be `2`, meaning only `x` and `y` are
    /// available to `f`.
    local_cutoff: usize,
}

/// One locally declared variable
///
/// Each frame keeps a stack of locals, which reserves a corresponding slot on
/// the runtime value stack for each bound local. This is a layer of indirection
/// between bindings (named things in the source code) and runtime values.
#[derive(Debug)]
struct Local {
    /// Name bound to the local
    identifier: Identifier,
    /// Level of scope where this local is defined
    ///
    /// 0 for the root scope of the chunk, and +1 for each `{`.
    scope: u16,
}

/// Helper to track the insertion index of a jump
///
/// This is used to calculate the offset for that jump when backpatching it.
#[must_use]
struct JumpPatch {
    /// Index (in the current chunk) of the jump instruction to patch
    index: usize,
}

/// Generate instructions for an AST node
///
/// Implementors of `Compile` must be AST [`Node`]s so compile errors and
/// generated instructions can be traced back to their source spans. However,
/// not all `Node` implementors must implement `Compile`. Sometimes it's easiest
/// for a single implementation to handle multiple levels of the AST together.
/// But in general implementations should be as granular as possible to provide
/// the best AST-asm mapping.
trait Compile: Node + Sized {
    /// Compile this node into instructions, returning any errors
    ///
    /// This should **not** be called directly from a parent node. Use
    /// [`Compiler::compile`] instead, which will handle span tracking and
    /// errors correctly.
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind>;
}

impl<T: Compile> Compile for Box<T> {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        (**self).compile(compiler)
    }
}

impl Compile for Module {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        for statement in &self.statements {
            compiler.compile(statement);
        }
        Ok(())
    }
}

impl Compile for Statement {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            StatementKind::Block(block) => {
                compiler.enter_scope();
                compiler.compile(block);
                compiler.exit_scope();
            }
            StatementKind::Declaration(declaration) => {
                compiler.compile(declaration);
            }
            StatementKind::Empty => {}
            StatementKind::Export(export_declaration) => {
                compiler.compile(export_declaration);
            }
            StatementKind::Expression(expression) => {
                compiler.compile(expression);
                // We don't need the resolved value, so toss it
                compiler.push(InstructionKind::PopTemp);
            }
            StatementKind::If(if_statement) => {
                compiler.compile(if_statement);
            }
            StatementKind::Import(import_declaration) => {
                compiler.compile(import_declaration);
            }
            StatementKind::Return(expression) => {
                // If not in a function, return is illegal
                if !matches!(compiler.unit(), CompilationUnit::Function { .. })
                {
                    return Err(ParseErrorKind::IllegalReturn);
                }

                // Return value goes in the active place
                if let Some(expression) = expression {
                    compiler.compile(expression);
                } else {
                    compiler.push_literal(Literal::Undefined);
                }
                compiler.push(InstructionKind::Return);
            }
        }
        Ok(())
    }
}

impl Compile for Block {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // New scope is NOT declared here, because this could be a function
        // body in which case it shares its scope with the parameters.
        for statement in &self.statements {
            compiler.compile(statement);
        }
        Ok(())
    }
}

impl Compile for Declaration {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        for variable in &self.variables {
            compiler.compile(variable);
        }
        Ok(())
    }
}

impl Compile for Variable {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // First put the value on the temp stack
        compiler.compile(&self.init);
        // Then bind it. The binding will move it to the local stack
        compiler.compile(&self.binding);
        Ok(())
    }
}

impl Compile for Binding {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            BindingKind::Identifier(identifier) => {
                compiler.declare(identifier)?;
                Ok(())
            }
            BindingKind::Array { elements, rest } => {
                // The value should be an array; unpack it onto the stack
                compiler.push(InstructionKind::UnpackArray {
                    len: elements.len(),
                    rest: rest.is_some(),
                });

                // Now we can bind. UnpackArray handles truncation/padding
                // based on the length, and collects extra elements for ...rest
                for element in elements {
                    compiler.compile(element);
                }
                if let Some(rest) = rest {
                    compiler.compile(rest);
                }

                Ok(())
            }
            BindingKind::Object { properties, rest } => {
                // We're starting with the target object already on the temp.
                // Start by pushing the property NAMES we want to unpack.
                // Property names have to be transmitted via the stack because
                // they can be dynamic (but the number of properties is static).
                for property in properties {
                    compiler.compile(&property.key);
                }

                // Use the prop names on the stack to extract from the object.
                compiler.push(InstructionKind::UnpackObject {
                    len: properties.len(),
                    rest: rest.is_some(),
                });
                // The values will be pushed back in *reverse* order from the
                // property keys. It's not intuitive, but it's easier because
                // they now match the declaration order (l->r lexically,
                // bottom->top on the stack).

                for property in properties {
                    // Before binding the value, check if undefined needs to be
                    // replaced by the init value
                    compiler.compile_init(property.init.as_ref());
                    compiler.compile(&property.binding);
                }
                if let Some(rest) = rest {
                    compiler.compile(rest);
                }

                Ok(())
            }
        }
    }
}

impl Compile for ArrayPatternElement {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            ArrayPatternElementKind::Identifier { binding, init } => {
                // Before binding the value, check if undefined needs to be
                // replaced by the init value
                compiler.compile_init(init.as_ref());
                compiler.compile(binding);
            }
            ArrayPatternElementKind::Skip => {
                // Toss the value
                compiler.push(InstructionKind::PopTemp);
            }
        }
        Ok(())
    }
}

impl Compile for ExportDeclaration {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        if compiler.unit_state().current_scope > 0 {
            return Err(ParseErrorKind::IllegalExport);
        }

        // Exports are only allowed at the root scope, but the parser will
        // reject any other exports so we don't have to check here
        match &self.kind {
            ExportDeclarationKind::Declaration(declaration) => {
                // Collect the set of names to export by checking what's added
                // to the locals list
                let start_len = compiler.unit_state().locals.len();
                compiler.compile(declaration);
                for slot in start_len..compiler.unit_state().locals.len() {
                    let identifier =
                        &compiler.unit_state().locals[slot].identifier;
                    compiler.push(InstructionKind::ExportNamed {
                        identifier: identifier.clone(),
                        slot: Slot(slot),
                    });
                }
            }
            ExportDeclarationKind::DefaultExpression(expression) => {
                compiler.compile(expression);

                // Check if there's already a default export in this chunk.
                // This is a little clumsy, but the perf impact should be low
                // because `export default` is not common!
                if compiler.unit_state().chunk.instructions.iter().any(
                    |instr| {
                        matches!(instr.kind, InstructionKind::ExportDefault)
                    },
                ) {
                    return Err(ParseErrorKind::DuplicateExportDefault);
                }

                compiler.push(InstructionKind::ExportDefault);
            }
        }
        Ok(())
    }
}

impl Compile for Expression {
    /// An expression's instructions will **always** leave a single additional
    /// value on the top of the stack, which is the expression's resolved value
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            ExpressionKind::Await(expression) => {
                // Check if the await is statically illegal. The await could
                // also be rejected at runtime if executed via a sync method.
                if !compiler.unit().allows_async() {
                    return Err(ParseErrorKind::IllegalAwait);
                }
                compiler.compile(expression);
                compiler.push(InstructionKind::Await);
            }
            ExpressionKind::Parenthesized(expression) => {
                compiler.compile(expression);
            }
            ExpressionKind::Literal(literal) => {
                compiler.push_literal(literal.clone());
            }
            ExpressionKind::Array(array_literal) => {
                compiler.compile(array_literal);
            }
            ExpressionKind::Object(object_literal) => {
                compiler.compile(object_literal);
            }
            ExpressionKind::Template(template_literal) => {
                compiler.compile(template_literal);
            }
            ExpressionKind::Identifier(identifier) => {
                let reference = compiler.reference(identifier);
                compiler.push(InstructionKind::PushReference(reference));
            }
            ExpressionKind::Call(call) => compiler.compile(call),
            ExpressionKind::Property(access) => compiler.compile(access),
            ExpressionKind::Function(function_definition) => {
                // Compiler the function later, and just insert a pointer to it
                // now
                let id = compiler.queue_function(function_definition);
                compiler.push(InstructionKind::PushFunction(id));
            }
            ExpressionKind::Unary(unary) => compiler.compile(unary),
            ExpressionKind::Binary(binary) => compiler.compile(binary),
            ExpressionKind::Logical(logical) => compiler.compile(logical),
            ExpressionKind::Ternary(ternary) => compiler.compile(ternary),
        }
        Ok(())
    }
}

impl Compile for ArrayLiteral {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        compiler.compile_array(
            self.elements
                .iter()
                .map(|element| (&element.expression, element.spread)),
        );
        Ok(())
    }
}

impl Compile for ObjectLiteral {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Generated code will start with an empty object, then incrementally
        // build it one property at a time.
        // For {a: 1, ...{b: 2}}, generate something like:
        //
        // PUSH_LITERAL literal="a"
        // PUSH_LITERAL literal=1
        // ; inner object
        // PUSH_LITERAL literal="b"
        // PUSH_LITERAL literal=2
        // PACK_OBJECT len=2 spreads=[]
        // ; {b: 2} <- active
        // ; 1
        // ; "a"
        // PACK_OBJECT len=3 spreads=[2]
        // ; {a: 1, b: 2} <- active

        // Evaluate each property
        let mut len = 0;
        let mut spreads = Vec::new();
        for property in &self.properties {
            compiler.compile(property);
            // Count the number of pushed VALUES (not properties)
            match &property.kind {
                ObjectPropertyKind::Property { .. } => len += 2,
                ObjectPropertyKind::Spread(_) => {
                    spreads.push(len);
                    len += 1;
                }
            }
        }
        compiler.push(InstructionKind::PackObject {
            len,
            spreads: spreads.into(),
        });

        Ok(())
    }
}

impl Compile for ObjectProperty {
    /// Push an object literal property onto the temp stack
    ///
    /// If this is a named property, push the property name then value. If it's
    /// a spread, push just the one value.
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            ObjectPropertyKind::Property {
                property,
                expression,
            } => {
                compiler.compile(property);
                compiler.compile(expression);
            }
            ObjectPropertyKind::Spread(expression) => {
                compiler.compile(expression);
            }
        }
        Ok(())
    }
}

impl Compile for PropertyName {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Static properties are pushed as a string literal. We *could* compile
        // the name directly into the program and save stack space, but it adds
        // a lot of code for minimal value.
        match &self.kind {
            PropertyNameKind::Identifier(identifier) => {
                compiler.push_literal(identifier.identifier.to_string().into());
            }
            PropertyNameKind::Expression(expression) => {
                compiler.compile(expression);
            }
        }
        Ok(())
    }
}

impl Compile for TemplateLiteral {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Templates work like arrays/objects: push an empty string, then
        // repeatedly add to it. Praise up for optimistic mutation.
        compiler.push_literal("".into());
        for chunk in &self.chunks {
            compiler.compile(chunk);
        }
        compiler.push(InstructionKind::PackString {
            len: self.chunks.len(),
        });
        Ok(())
    }
}

impl Compile for TemplateChunk {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        match &self.kind {
            TemplateChunkKind::Literal(s) => {
                compiler.push_literal(s.clone().into());
            }
            TemplateChunkKind::Expression(expression) => {
                compiler.compile(expression);
            }
        }
        Ok(())
    }
}

impl Compile for FunctionDefinition {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        compiler.compile(&self.parameters);
        compiler.compile(&self.body);
        Ok(())
    }
}

impl Compile for FunctionParameters {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Args are passed as temps: bind them as locals
        for parameter in &self.parameters {
            compiler.compile_init(parameter.init.as_deref());
            compiler.compile(&parameter.binding);
        }
        if let Some(rest) = &self.rest {
            compiler.compile(&rest.binding);
        }
        Ok(())
    }
}

impl Compile for FunctionBody {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Parameters should be on the stack already
        match self {
            FunctionBody::Expression(expression) => {
                compiler.compile(expression);
                compiler.push(InstructionKind::Return);
            }
            FunctionBody::Block(block) => compiler.compile(block),
        }
        Ok(())
    }
}

impl Compile for FunctionCall {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // If optional and fn is nullish, we'll skip the arg eval/call
        let jump_patch = if self.optional {
            Some(compiler.push_jump(JumpCondition::Nullish, false))
        } else {
            None
        };

        // Push arguments onto the stack
        //
        // The argument list may have fewer/more args than the function has
        // parameters. We need to evaluate all args regardless of arity. Extra
        // values will be chucked.
        //
        // Arguments are pushed as a single array value, so we can reuse the
        // array literal compilation.
        compiler.compile_array(
            self.arguments
                .iter()
                .map(|argument| (&*argument.expression, argument.spread)),
        );

        // Load the function pointer after the args
        compiler.compile(&self.function);

        compiler.push(InstructionKind::Call);

        // Backpatch the jump offset
        if let Some(index) = jump_patch {
            compiler.backpatch_jump(index);
        }

        Ok(())
    }
}

impl Compile for PropertyAccess {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Property goes on top of the stack, target goes below
        compiler.compile(&self.target);
        match &self.property.kind {
            PropertyNameKind::Identifier(identifier) => {
                compiler.push_literal(identifier.to_literal());
            }
            PropertyNameKind::Expression(expression) => {
                compiler.compile(expression);
            }
        }
        compiler.push(InstructionKind::Property {
            optional: self.optional,
        });
        Ok(())
    }
}

impl Compile for UnaryOperation {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Push the operand on the stack
        compiler.compile(&self.expression);
        compiler.push(InstructionKind::UnaryOperation(self.operator));
        Ok(())
    }
}

impl Compile for BinaryOperation {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Push the two operands on the stack
        compiler.compile(&self.lhs);
        compiler.compile(&self.rhs);
        compiler.push(InstructionKind::BinaryOperation(self.operator));
        Ok(())
    }
}

impl Compile for LogicalOperation {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // Logical operators short-circuit, so they're basically ternary
        // conditionals
        //
        // PUSH <lhs>
        // JUMP IF_* --+
        // POP ; lhs   |
        // PUSH <rhs>  |
        // ...rest...<-+
        //
        compiler.compile(&self.lhs);
        // If the condition passes, leave LHS in the active place. If it fails,
        // replace it with RHS. So the conditions is OPPOSITE what the operator
        // intuitively does.
        let condition = match self.operator {
            LogicalOperator::LogicalAnd => JumpCondition::Falsy,
            LogicalOperator::LogicalOr => JumpCondition::Truthy,
            LogicalOperator::NullishCoalesce => JumpCondition::Definedish,
        };
        let patch = compiler.push_jump(condition, false);
        compiler.push(InstructionKind::PopTemp); // Dump the LHS
        compiler.compile(&self.rhs);
        compiler.backpatch_jump(patch);

        Ok(())
    }
}

impl Compile for TernaryConditional {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // PUSH <condition>
        // JUMP IF_FALSY -------+
        // ...true expr...      |
        // JUMP ------------+   |
        // ...false expr... | <-+
        // ...rest... <-----+
        compiler.compile(&self.condition);

        // We'll need to backpatch this offset
        let condition_patch = compiler.push_jump(JumpCondition::Falsy, true);

        compiler.compile(&self.true_expression);

        // Add a jump from the end of the `true` to skip the `false`
        let false_patch = compiler.push_jump(JumpCondition::None, false);

        // Initial jump must point to *after* the second jump
        compiler.backpatch_jump(condition_patch);

        compiler.compile(&self.false_expression);
        compiler.backpatch_jump(false_patch);

        Ok(())
    }
}

impl Compile for If {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        // https://craftinginterpreters.com/jumping-back-and-forth.html
        //
        // PUSH <condition>
        // JUMP IF_FALSY ------+
        // ...then body...     |
        // JUMP -----------+   |
        // ...else body... | <-+
        // ...rest... <----+
        compiler.compile(&self.condition);

        // We'll need to backpatch this offset
        let if_patch = compiler.push_jump(JumpCondition::Falsy, true);

        compiler.compile(&self.body);

        if let Some(else_body) = &self.else_body {
            // Add a jump from the end of the `then` to skip the `else`
            let else_patch = compiler.push_jump(JumpCondition::None, false);

            // Initial jump must point to *after* the second jump
            compiler.backpatch_jump(if_patch);

            compiler.compile(else_body);
            compiler.backpatch_jump(else_patch);
        } else {
            compiler.backpatch_jump(if_patch);
        }

        Ok(())
    }
}

impl Compile for ImportDeclaration {
    fn compile<'ast>(
        &'ast self,
        compiler: &mut Compiler<'ast>,
    ) -> Result<(), ParseErrorKind> {
        let module = match &self.module.kind {
            ImportModuleKind::Local { source, .. } => {
                // Queue the module for compilation and tell the VM to load it.
                // Both will dedupe if the module has already been imported.
                let module_id = (*source).into();
                compiler.queue_module(module_id);
                compiler.push(InstructionKind::LoadLocal { module: module_id });
                ImportModule::Local(module_id)
            }
            ImportModuleKind::Native(name) => {
                ImportModule::Native(name.clone())
            }
        };
        compiler.push(InstructionKind::Import {
            module,
            default: self.default.is_some(),
            names: self
                .named
                .iter()
                .map(|named| named.imported.identifier.clone())
                .collect(),
        });

        // Import instruction above pushed the imported values to the temps,
        // now we can bind them to locals
        if let Some(default) = &self.default {
            // Default always first
            compiler.declare(default)?;
        }
        for name in &self.named {
            compiler.declare(&name.local)?;
        }

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{FunctionParameter, IntoExpression, IntoStatement};
    use test_case::test_case;

    /// Test compilation error cases
    ///
    /// *Some* of these cases can be caught by the parser, but they're checked
    /// in the compiler to cover constructed ASTs.
    #[test_case(
        [FunctionDefinition::block([], [3.into_expr().await_()])],
        "`await` is only allowed in async functions and the root of modules";
        "async_"
    )]
    #[test_case(
        [Declaration::new("x", 3), Declaration::new("x", 3)],
        "`x` is already declared in this scope";
        "binding duplicate"
    )]
    #[test_case(
        // Params and function body share the same scope
        [FunctionDefinition::block(
            [FunctionParameter::identifier("x")],
            [Declaration::new("x", 3)],
        )],
        "`x` is already declared in this scope";
        "binding duplicate param"
    )]
    #[test_case(
        [3.into_expr().export_default(), 3.into_expr().export_default()],
        "module already has a default export";
        "export default duplicate"
    )]
    // There's no case for duplicate named exports because that hits the
    // duplicate binding case
    #[test_case(
        [Block::new([Declaration::new("x", 3).export()])],
        "`export` can only be used at the top level of a module";
        "export outside root"
    )]
    #[test_case(
        [3.into_expr().return_()], "`return` can only be used in a function";
        "return outside function"
    )]
    fn compile_errors(
        statements: impl IntoIterator<Item = impl IntoStatement>,
        expected_error: &str,
    ) {
        let errors = Program::compile_ast(Module::new(statements)).unwrap_err();
        assert_eq!(errors.errors.len(), 1, "Expected exactly 1 error");
        assert_eq!(errors.errors[0].to_string(), expected_error);
    }
}
