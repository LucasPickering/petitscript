//! VM assembly instructions and codegen

use crate::{
    Program, Value,
    asm::{
        Ast, Chunk, CompiledFunction, FunctionId, Instruction, InstructionKind,
        JumpCondition, ModuleId, Reference, Slot,
    },
    ast::{
        ArrayLiteral, BinaryOperation, Binding, BindingKind, Block,
        Declaration, ExportDeclaration, ExportDeclarationKind, Expression,
        ExpressionKind, FunctionBody, FunctionCall, FunctionDefinition,
        FunctionParameters, Identifier, IdentifierNode, If, ImportDeclaration,
        ImportModuleKind, Literal, Module, Node, NodeId, ObjectLiteral,
        ObjectPropertyKind, PropertyAccess, PropertyNameKind, Statement,
        StatementKind, Variable,
    },
    error::{ParseError, ParseErrorKind, ParseErrors},
    util::Id,
    value::{Function, Number},
};
use indexmap::IndexMap;

/// Compile a parsed program into a VM assembly program
///
/// Most static errors are caught by parsing, but some are caught during
/// compilation. Any invalid code that can be generated procedurally by
/// directly build an AST can be caught here. For example, duplicate exports.
pub fn compile(ast: Ast) -> Result<Program, ParseErrors> {
    // TODO explain
    let mut shared = SharedState::default();
    compile_module(&ast, ast.root_module_id, &mut shared);
    if shared.errors.is_empty() {
        Ok(Program {
            modules: shared.modules,
            functions: shared.functions,
            ast,
        })
    } else {
        Err(ParseErrors {
            errors: shared.errors,
            sources: ast.sources,
        })
    }
}

/// Compile a single module into instructions
fn compile_module(
    ast: &Ast,
    module_id: ModuleId, // ID of the module to compile
    shared: &mut SharedState,
) {
    let module = ast.module(module_id);
    let mut compiler = Compiler::new(ast, shared);
    compiler.compile(module);
    let chunk = compiler.main_chunk;
    shared.modules.insert(module_id, chunk);
}

/// State for code generation
///
/// The compiler holds two types of state:
/// - The built program being compiled (instructions and functions)
/// - Transient state needed during compilation (e.g. locals)
///
/// A new compiler is built for each module to make sure state stays isolated.
struct Compiler<'ast> {
    /// Scope depth of the AST node currently being compiled
    ///
    /// `0` for the global scope and increasing by `1` for each block/function
    /// body (each pair of `{}`).
    current_scope: u16,
    /// Partially compiled function(s)
    ///
    /// Empty when compiling in the module root. A new function is pushed when
    /// entering a function definition. When exiting that definition, it's
    /// popped and transferred to `self.compiled_functions`.
    function_stack: Vec<CompiledFunction>,
    /// List of bindings accessible in the current scope
    ///
    /// TODO explain how this correponds to slots on the stack
    ///
    /// Invariant: for each element, `depth` is greater than or equal to
    /// `depth` of the previous element. This means for any depth `n`, its
    /// locals will be contiguous in this list.
    locals: Vec<Local>,
    /// Instructions for the module root
    ///
    /// This encompasses all instructions outside of any function. Function
    /// instructions go in `self.functions`.
    main_chunk: Chunk,
    /// Track the node being compiled
    ///
    /// Each new node in the AST is compiled is pushed onto the stack. This
    /// connects each generated instruction back to its source AST node. The
    /// node is popped when it's done compiling.
    node_stack: Vec<NodeId>,
    /// AST being compiled
    ast: &'ast Ast,
    /// Output state shared among all modules
    shared: &'ast mut SharedState,
}

impl<'ast> Compiler<'ast> {
    fn new(ast: &'ast Ast, shared: &'ast mut SharedState) -> Self {
        Compiler {
            current_scope: 0,
            function_stack: vec![],
            locals: vec![],
            main_chunk: Chunk::default(),
            node_stack: vec![],
            ast,
            shared,
        }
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
        let chunk = self.chunk_mut();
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

    /// Get a mutable reference to the chunk being compiled
    fn chunk_mut(&mut self) -> &mut Chunk {
        // If a function is being compiled, write into its chunk
        self.function_stack
            .last_mut()
            .map(|function| &mut function.chunk)
            .unwrap_or(&mut self.main_chunk)
    }

    /// Compile a node, adding its instructions to the list
    ///
    /// TODO explain node tracking
    ///
    /// If an error occurs during compilation, it will be registered in the
    /// compiler. Node types implement [`Compile::compile`], which fails
    /// fast if a child has an error. This registers the error instead of
    /// propagating it so parent and sibling nodes can keep compiling.
    fn compile(&mut self, node: &impl Compile) {
        self.node_stack.push(node.id());
        let result = node.compile(self);
        if let Err(error) = result {
            self.register_error(error);
        }
        self.node_stack.pop();
    }

    /// Get the ID of the node currently being compiled
    ///
    /// # Panics
    ///
    /// Panic if no node is being compiled currently.
    fn current_node(&self) -> NodeId {
        *self.node_stack.last().expect("No node being compiled")
    }

    /// Declare an identifier for a local on the stack
    ///
    /// Return an error if the identifier is already declared in the current
    /// scope.
    fn declare(
        &mut self,
        identifier: &IdentifierNode,
    ) -> Result<(), ParseErrorKind> {
        // If the identifier already exists *at the same scope*, that's illegal
        if self.locals.iter().any(|l| {
            l.identifier == identifier.identifier
                && l.scope == self.current_scope
        }) {
            Err(ParseErrorKind::DuplicateBinding {
                identifier: identifier.identifier.clone(),
            })
        } else {
            self.locals.push(Local {
                identifier: identifier.identifier.clone(),
                scope: self.current_scope,
            });
            Ok(())
        }
    }

    /// Declare a new nested lexical scope
    fn enter_scope(&mut self) {
        self.current_scope += 1;
    }

    /// Exit the current lexical scope, freeing its locals
    ///
    /// ## Panics
    ///
    /// Panics if already in the global scope.
    fn exit_scope(&mut self) {
        self.current_scope = self
            .current_scope
            .checked_sub(1)
            .expect("Cannot exit global scope");

        // Free the locals from this scope. Each scope is contiguous, so find
        // where the current starts
        let index = self
            .locals
            .iter()
            .position(|local| local.scope > self.current_scope)
            .unwrap_or(self.locals.len());
        let len = self.locals.drain(index..).count();
        for _ in 0..len {
            self.push(InstructionKind::Pop);
        }
    }

    /// Get the slot index of a local variable by identifier
    ///
    /// This gets the *innermost* (highest) stack slot matching the identifier,
    /// so that inner scopes shadow outer scopes. Return `None` if the
    /// identifier is not bound. In that case, it is either invalid or
    /// refers to a late-bound global.
    fn local_slot(&self, identifier: &Identifier) -> Option<Slot> {
        // The index of the local in the locals list is equal to its index in
        // the value stack
        // TODO slots must be relative to the stack frame
        self.locals
            .iter()
            .rposition(|local| &local.identifier == identifier)
            .map(Slot)
    }

    /// Push an instruction into the current chunk
    ///
    /// This instruction will be attributed to the [current
    /// node](Self::current_node).
    fn push(&mut self, instruction: InstructionKind) {
        let source_node = self.current_node();
        self.chunk_mut().instructions.push(Instruction {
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
    fn push_jump(&mut self, condition: JumpCondition) -> JumpPatch {
        let chunk = self.chunk_mut();
        let index = chunk.len();
        self.push(InstructionKind::Jump {
            condition,
            offset: 0,
        });
        JumpPatch { index }
    }

    /// Push a `PUSH` instruction to push a value
    fn push_value(&mut self, value: Value) {
        self.push(InstructionKind::Push(value));
    }

    /// Generate and register a compile error at the current node
    fn register_error(&mut self, error: ParseErrorKind) {
        // Span could be unknown if the AST was generated dynamically
        let span = self.ast.spans.get(self.current_node());
        self.shared.errors.push(ParseError { error, span });
    }
}

/// State shared across all [`Compiler`] instances of a program
///
/// This is everything shared across all modules. It holds the eventual outputs
/// of a program's compilation.
#[derive(Debug, Default)]
struct SharedState {
    /// Error(s) that have occurred during compilation
    ///
    /// If this is non-empty at the end of compilation, the compilation will
    /// fail.
    errors: Vec<ParseError>,
    /// Functions that have been completely compiled
    functions: IndexMap<FunctionId, CompiledFunction>,
    /// Modules that have been completely compiled
    ///
    /// Each module is just its main chunk. Functions are stored in the global
    /// function table.
    modules: IndexMap<ModuleId, Chunk>,
    /// ID of the next function to define
    ///
    /// Function IDs are global across the program, so this is shared.
    next_function_id: FunctionId,
}

/// TODO
#[derive(Debug)]
struct Local {
    /// TODO
    identifier: Identifier,
    /// TODO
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
/// Not all `Node` implementors must implement `Compile`. Sometimes it's easiest
/// for a single implementation to handle multiple levels of the AST together.
trait Compile: Node + Sized {
    /// Compile this node into instructions, returning any errors
    ///
    /// This should **not** be called directly from a parent node. Use
    /// [`Compiler::compile`] instead, which will handle span tracking and
    /// errors correctly.
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind>;
}

impl<T: Compile> Compile for Box<T> {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        (**self).compile(compiler)
    }
}

impl Compile for Module {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        for statement in &self.statements {
            compiler.compile(statement);
        }
        Ok(())
    }
}

impl Compile for Statement {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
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
                compiler.push(InstructionKind::Pop);
            }
            StatementKind::If(if_statement) => {
                compiler.compile(if_statement);
            }
            StatementKind::Import(import_declaration) => {
                compiler.compile(import_declaration);
            }
            StatementKind::Return(expression) => {
                // If not in a function, return is illegal
                if compiler.function_stack.is_empty() {
                    return Err(ParseErrorKind::IllegalReturn);
                }

                // Return value goes in the active slot
                if let Some(expression) = expression {
                    compiler.compile(expression);
                } else {
                    compiler.push_value(Value::Undefined);
                }
                compiler.push(InstructionKind::Return);
            }
        }
        Ok(())
    }
}

impl Compile for Block {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // New scope is NOT declared here, because this could be a function
        // body in which case it shares its scope with the parameters.
        for statement in &self.statements {
            compiler.compile(statement);
        }
        Ok(())
    }
}

impl Compile for Declaration {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        for variable in &self.variables {
            compiler.compile(variable);
        }
        Ok(())
    }
}

impl Compile for Variable {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // First put the value on the stack
        compiler.compile(&self.init);
        // Then bind it
        compiler.compile(&self.binding);
        Ok(())
    }
}

impl Compile for Binding {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        match &self.kind {
            BindingKind::Identifier(identifier) => compiler.declare(identifier),
            BindingKind::Object { .. } => todo!("object binding"),
            BindingKind::Array { .. } => todo!("array binding"),
        }
    }
}

impl Compile for ExportDeclaration {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        if compiler.current_scope > 0 {
            return Err(ParseErrorKind::IllegalExport);
        }

        // Exports are only allowed at the root scope, but the parser will
        // reject any other exports so we don't have to check here
        match &self.kind {
            ExportDeclarationKind::Declaration(declaration) => {
                // Collect the set of names to export by checking what's added
                // to the locals list
                let start_len = compiler.locals.len();
                compiler.compile(declaration);
                for slot in start_len..compiler.locals.len() {
                    let identifier = &compiler.locals[slot].identifier;
                    compiler.push(InstructionKind::ExportNamed {
                        identifier: identifier.clone(),
                        // TODO slots must be relative to stack frame
                        slot: Slot(slot),
                    });
                }
            }
            ExportDeclarationKind::DefaultExpression(expression) => {
                compiler.compile(expression);

                // Check if there's already a default export in this chunk.
                // This is a little clumsy, but the perf impact should be low
                // because `export default` is not common!
                if compiler.chunk_mut().instructions.iter().any(|instr| {
                    matches!(instr.kind, InstructionKind::ExportDefault)
                }) {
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
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        match &self.kind {
            ExpressionKind::Parenthesized(expression) => {
                compiler.compile(expression);
            }
            ExpressionKind::Literal(literal) => {
                let value = match literal {
                    Literal::Null => Value::Null,
                    Literal::Undefined => Value::Undefined,
                    Literal::Boolean(b) => Value::Boolean(*b),
                    Literal::String(s) => Value::String(s.as_str().into()),
                    Literal::Float(f) => Value::Number(Number::Float(*f)),
                    Literal::Int(i) => Value::Number(Number::Int(*i)),
                    // These two do NOT get the push instruction at the bottom
                    Literal::Array(array_literal) => {
                        compiler.compile(array_literal);
                        return Ok(());
                    }
                    Literal::Object(object_literal) => {
                        compiler.compile(object_literal);
                        return Ok(());
                    }
                };
                compiler.push_value(value);
            }
            ExpressionKind::Template(_) => todo!(),
            ExpressionKind::Identifier(identifier) => {
                if let Some(slot) = compiler.local_slot(identifier) {
                    compiler.push(InstructionKind::PushReference(
                        Reference::Local(slot),
                    ));
                } else {
                    // Identifier isn't known, so hopefully it's a global. If
                    // not we'll get a runtime error.
                    compiler.push(InstructionKind::PushReference(
                        Reference::Global(identifier.identifier.clone()),
                    ));
                }
            }
            ExpressionKind::Call(call) => compiler.compile(call),
            ExpressionKind::Property(access) => compiler.compile(access),
            ExpressionKind::Function(function) => compiler.compile(function),
            ExpressionKind::Unary(_) => todo!(),
            ExpressionKind::Binary(binary) => compiler.compile(binary),
            ExpressionKind::Ternary(_) => todo!(),
        }
        Ok(())
    }
}

impl Compile for ArrayLiteral {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Evaluate each element
        let mut spreads = vec![];
        for (i, element) in self.elements.iter().enumerate() {
            compiler.compile(&element.expression);
            if element.spread {
                spreads.push(i);
            }
        }
        compiler.push(InstructionKind::CollectArray {
            len: self.elements.len(),
            spreads: spreads.into(),
        });
        Ok(())
    }
}

impl Compile for ObjectLiteral {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // TODO explain
        let mut len_values = 0;
        let mut spreads = vec![];
        for (i, property) in self.properties.iter().enumerate() {
            match &property.kind {
                ObjectPropertyKind::Property {
                    property,
                    expression,
                } => {
                    // Each of these should push one value
                    match &property.kind {
                        PropertyNameKind::Identifier(identifier) => {
                            compiler.push_value(identifier.to_value());
                        }
                        PropertyNameKind::Expression(expression) => {
                            compiler.compile(expression);
                        }
                    }

                    compiler.compile(expression);
                    len_values += 2;
                }
                ObjectPropertyKind::Spread(expression) => {
                    compiler.compile(expression);
                    spreads.push(i);
                    len_values += 1;
                }
            }
        }
        compiler.push(InstructionKind::CollectObject {
            len_properties: self.properties.len(),
            len_values,
            spreads: spreads.into(),
        });
        Ok(())
    }
}

impl Compile for FunctionDefinition {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // All this function's instructions go in a new chunk
        let id = compiler.shared.next_function_id.increment();
        let function = CompiledFunction {
            id,
            name: self
                .name
                .as_ref()
                .map(|identifier| identifier.as_str().into()),
            arity: self.parameters.parameters.len(), // Do NOT include ...rest
            rest: self.parameters.rest.is_some(),
            chunk: Chunk::default(),
        };

        // Compile into the new function, then complete it
        compiler.function_stack.push(function);
        compiler.enter_scope(); // Each function is its own scope
        compiler.compile(&self.parameters);
        compiler.compile(&self.body);
        compiler.exit_scope();
        let function = compiler.function_stack.pop().expect("TODO");
        let id = function.id;
        compiler.shared.functions.insert(id, function);

        // Emit the function value
        let function_value = Function::user_vm(
            id,
            self.name
                .as_ref()
                .map(|identifier| identifier.as_str().into()),
        );
        compiler.push_value(Value::Function(function_value));
        Ok(())
    }
}

impl Compile for FunctionParameters {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Args are passed as locals on the new frame: bind them
        for parameter in &self.parameters {
            compiler.compile(&parameter.binding);
            // TODO how handle init expression?
        }
        if let Some(rest) = &self.rest {
            compiler.compile(&rest.binding);
        }
        Ok(())
    }
}

impl Compile for FunctionBody {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Parameters should be on the stack already
        match self {
            FunctionBody::Expression(expression) => {
                compiler.compile(expression);
            }
            FunctionBody::Block(block) => compiler.compile(block),
        }
        Ok(())
    }
}

impl Compile for FunctionCall {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Load the function pointer into the active slot
        compiler.compile(&self.function);

        // If optional and fn is nullish, we'll skip the arg eval/call
        let jump_patch = if self.optional {
            Some(compiler.push_jump(JumpCondition::Nullish))
        } else {
            None
        };

        // Push arguments onto the stack, after the loaded function
        //
        // The argument list may have fewer/more args than the function has
        // parameters. We need to evaluate all args regardless of arity. Extra
        // values will be chucked.
        //
        // Arguments are pushed as a single array value, so we can reuse the
        // array literal instruction
        let mut spreads = vec![];
        for (i, argument) in self.arguments.iter().enumerate() {
            compiler.compile(&argument.expression);
            if argument.spread {
                spreads.push(i);
            }
        }
        compiler.push(InstructionKind::CollectArray {
            len: self.arguments.len(),
            spreads: spreads.into(),
        });
        compiler.push(InstructionKind::Call);

        // Backpatch the jump offset
        if let Some(index) = jump_patch {
            compiler.backpatch_jump(index);
        }

        Ok(())
    }
}

impl Compile for PropertyAccess {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Property goes on top of the stack, target goes below
        compiler.compile(&self.target);
        match &self.property.kind {
            PropertyNameKind::Identifier(identifier) => {
                compiler.push_value(identifier.to_value());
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

impl Compile for BinaryOperation {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Push the two operands on the stack
        // TODO some binary operators must short-circuit
        compiler.compile(&self.lhs);
        compiler.compile(&self.rhs);
        compiler.push(InstructionKind::BinaryOperation(self.operator));
        Ok(())
    }
}

impl Compile for If {
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // https://craftinginterpreters.com/jumping-back-and-forth.html
        //
        // PUSH <condition>
        // JUMP_IF_NOT --------+
        // ...then body...     |
        // JUMP -----------+   |
        // ...else body... | <-+
        // ...rest... <----+
        compiler.compile(&self.condition);

        // We'll need to backpatch this offset
        let if_patch = compiler.push_jump(JumpCondition::Falsy);
        compiler.push(InstructionKind::Pop); // Toss the condition value

        compiler.compile(&self.body);

        if let Some(else_body) = &self.else_body {
            // Add a jump from the end of the `then` to skip the `else`
            let else_patch = compiler.push_jump(JumpCondition::None);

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
    fn compile(&self, compiler: &mut Compiler) -> Result<(), ParseErrorKind> {
        // Compile the module first
        match &self.module.kind {
            ImportModuleKind::Native(_) => {
                // Native modules are defined in the engine, so the names have
                // to be late-bound.
                todo!()
            }
            ImportModuleKind::Local { source, .. } => {
                let source = *source;
                // Compile the local module
                // If the module fails to compile, it'll register errors and
                // the whole thing will fail eventually.
                compile_module(compiler.ast, source.into(), compiler.shared);
                // Tell the VM to load that module and import from it
                compiler.push(InstructionKind::ImportLocal {
                    module: source.into(),
                    default: self.default.is_some(),
                    names: self
                        .named
                        .iter()
                        .map(|named| named.imported.identifier.clone())
                        .collect(),
                });
            }
        }

        // Import instruction above pushed the imported values, now we can bind
        // them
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
        "Module already has a default export";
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
