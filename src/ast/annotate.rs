//! Annotate an AST with additional data after parsing
//!
//! This finalizes an AST to make it ready for compilation. This step is
//! infallible and runs at the end of parsing.

use crate::ast::{
    Block, FunctionDefinition, Identifier, Module,
    walk::{AstVisitor, IdentifierPosition, Walk},
};
use indexmap::IndexSet;

/// Walk all nodes of each model and apply annotations
///
/// This *must* be done to each AST before compilation.
pub fn annotate<'a>(modules: impl IntoIterator<Item = &'a mut Module>) {
    for module in modules {
        module.walk(&mut CaptureFunctions::new());
    }
}

/// Compiler pipeline state to determine which identifiers each function uses in
/// it body that must be captured from the parent scope
///
/// This doesn't capture *values*, just identifiers. The runtime will use this
/// list to determine which values to capture.
///
/// This works by walking through every function body and visiting every
/// variable reference. For each reference, check if it's available in the
/// function's local scope. If not, assume it's in the outer scope and capture
/// it. This doesn't actually verify if it *is* available in the outer scope;
/// that will be enforced at runtime, as all reference errors are runtime
/// errors.
#[derive(Debug)]
struct CaptureFunctions {
    /// TODO
    /// Invariant: Never empty
    scope_stack: Vec<IndexSet<Identifier>>,
    /// TODO
    /// Invariant: empty iff we are not inside a function definition
    function_stack: Vec<Frame>,
}

impl CaptureFunctions {
    pub fn new() -> Self {
        Self {
            scope_stack: vec![IndexSet::new()], // Always start with root scope
            function_stack: vec![],
        }
    }

    /// Add a declaration to the outermost scope
    ///
    /// Use this to track which identifiers are internal and therefore *don't*
    /// need to be captured.
    fn declare(&mut self, identifier: Identifier) {
        let scope = self.scope_stack.last_mut().expect("Scope stack is empty");
        scope.insert(identifier);
    }

    /// Handle a reference to an identifier from within a function body
    ///
    /// This determines if the identifier is present in the scope or needs to
    /// be captured.
    fn refer(&mut self, identifier: &Identifier) {
        // Find the innermost (last) scope that provides this name
        let Some(providing_scope_index) = self
            .scope_stack
            .iter()
            .rev()
            .position(|scope| scope.contains(identifier))
            // Found index is from the *end* - we need to flip it around
            .map(|index| self.scope_stack.len() - 1 - index)
        else {
            // The name doesn't exist anywhere; let's assume it's in the global
            // scope and therefore doesn't need to be captured. Otherwise, this
            // reference will trigger an error at runtime
            return;
        };

        // When capturing a name, we can't just capture it in the innermost
        // function. Every function between its declaration and usage has to
        // capture it.
        self.function_stack
            .iter_mut()
            .rev()
            // If the providing scope is lower on the stack than the function's
            // outermost scope, we have to capture
            .filter(|frame| providing_scope_index < frame.scope_index)
            .for_each(|frame| {
                frame.captures.insert(identifier.clone());
            });
    }
}

impl AstVisitor for CaptureFunctions {
    fn enter_block(&mut self, _: &mut Block) {
        // A block defines a new lexical scope
        self.scope_stack.push(IndexSet::new());
    }

    fn exit_block(&mut self, _: &mut Block) {
        // Exit the current lexical scope. this can only come after a push in
        // the enter_ fn above
        self.scope_stack.pop().expect("Scope stack is empty");
    }

    /// Create a new function frame on the stack
    fn enter_function_definition(&mut self, _: &mut FunctionDefinition) {
        // A function definition defines a new function (obviously) as well as
        // a new scope. Create the scope first, then create a function frame
        // that points to that scope. The function body may be wrapped in a
        // Block, but we need a new scope here anyway to contain the parameters
        // as well.
        self.scope_stack.push(IndexSet::new());
        self.function_stack.push(Frame {
            captures: IndexSet::new(),
            scope_index: self.scope_stack.len() - 1,
        });
    }

    /// Close out the function frame and finalize the list of captures
    fn exit_function_definition(
        &mut self,
        definition: &mut FunctionDefinition,
    ) {
        // We're done with this function - pop it off the stack and set its
        // captures. This must be called after enter, therefore the stack can't
        // be empty.
        let frame = self.function_stack.pop().expect("Function stack is empty");
        definition.captures = frame.captures.into_iter().collect();
    }

    /// Track a declaration or usage of an identifier
    fn visit_identifier(
        &mut self,
        identifier: &mut Identifier,
        position: IdentifierPosition,
    ) {
        match position {
            IdentifierPosition::Declaration => self.declare(identifier.clone()),
            IdentifierPosition::Reference => self.refer(identifier),
            // We don't care about this. They're just like NOTHING.
            IdentifierPosition::Property => {}
        }
    }
}

/// TODO rename
#[derive(Debug)]
struct Frame {
    /// TODO
    captures: IndexSet<Identifier>,
    /// A pointer into the scope stack for the top-level scope within this
    /// function. The scope includes all functions further up (higher index in)
    /// the stack as well
    scope_index: usize,
}
