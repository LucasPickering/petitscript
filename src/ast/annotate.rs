//! Annotate an AST with additional data after parsing
//!
//! This finalizes an AST to make it ready for compilation. This step is
//! infallible and runs at the end of parsing.

use crate::ast::{
    Binding, BindingKind, Block, Expression, ExpressionKind,
    FunctionDefinition, FunctionParameter, Identifier, Module, ObjectProperty,
    ObjectPropertyKind, PropertyName, PropertyNameKind, Variable,
    walk::{AstVisitor, IdentifierPosition, Walk},
};
use indexmap::IndexSet;

/// Walk all nodes of each model and apply annotations
///
/// This *must* be done to each AST before compilation.
pub fn annotate<'a>(modules: impl IntoIterator<Item = &'a mut Module>) {
    for module in modules {
        module.walk(&mut LabelFunctions);
        module.walk(&mut CaptureFunctions::new());
    }
}

/// A convenience compiler step to apply a name to functions
///
/// The function name is purely for printing/debugging, so this has no impact on
/// semantics. This covers these syntaxes:
///  - Function assignment: `const f = () => {};`
///  - Function as a default parameter value: `(f = () => {}) => {}`
///  - Function in an object: `{f: () => {}}`
///
/// Any context in which we can trivially determine a static name for the
/// function, we should do so.
struct LabelFunctions;

impl LabelFunctions {
    /// If the expression is a function, set is name to the given identifier
    fn set_name(identifier: &Identifier, expression: &mut Expression) {
        // It's possible the function already has a name, if defined via the
        // `function f() {...}` syntax
        if let ExpressionKind::Function(definition) = &mut expression.kind
            && definition.name.is_none()
        {
            definition.name = Some(identifier.clone());
        }
    }
}

impl AstVisitor for LabelFunctions {
    fn enter_function_parameter(&mut self, parameter: &mut FunctionParameter) {
        // Look for `(f = () => {}) => {}`
        // It's rare, but might as well support it
        if let FunctionParameter {
            binding:
                Binding {
                    id: _,
                    kind: BindingKind::Identifier(identifier),
                },
            init: Some(init),
            ..
        } = parameter
        {
            Self::set_name(identifier, init);
        }
    }

    fn enter_object_property(&mut self, property: &mut ObjectProperty) {
        // Look for `{f: () => {}}`
        if let ObjectPropertyKind::Property {
            property:
                PropertyName {
                    id: _,
                    kind: PropertyNameKind::Identifier(identifier),
                },
            expression,
        } = &mut property.kind
        {
            Self::set_name(identifier, expression);
        }
    }

    fn enter_variable(&mut self, variable: &mut Variable) {
        // Look for `const f = () => {}`
        if let Variable {
            id: _,
            binding:
                Binding {
                    id: _,
                    kind: BindingKind::Identifier(identifier),
                },
            init,
        } = variable
        {
            Self::set_name(identifier, init);
        }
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{
        Declaration, FunctionCall, FunctionParameter, ImportDeclaration,
        IntoExpression, IntoStatement, Module, NodeId, ObjectLiteral, parse,
    };
    use pretty_assertions::assert_eq;

    /// Parse a source into a single module
    fn parse_module(source: &str) -> Module {
        let mut ast = parse::parse(source.into()).unwrap();
        ast.modules
            .swap_remove(&ast.root_module_id())
            .expect("Missing root module")
    }

    /// Test that functions declared with an obvious associated name get
    /// labelled with that name.
    #[test]
    fn function_label() {
        // Parsing applies annotation so we don't need to call it manually
        let module = parse_module(
            "
            const f = () => {};
            const o = {g: () => {}};
            function param(h = () => {}) {}
            ",
        );

        let expected_statement_1 =
            Declaration::new("f", FunctionDefinition::empty([]).with_name("f"));
        let expected_statement_2 = Declaration::new(
            "o",
            ObjectLiteral::new([(
                "g",
                FunctionDefinition::empty([]).with_name("g"),
            )]),
        );
        let expected_statement_3 = Declaration::new(
            "param",
            FunctionDefinition::empty([FunctionParameter::identifier("h")
                .with_init(
                    FunctionDefinition::empty([])
                        // This name was labelled!
                        .with_name("h"),
                )])
            .with_name("param"),
        );
        let expected = Module::new([
            expected_statement_1,
            expected_statement_2,
            expected_statement_3,
        ]);
        NodeId::with_all_equal(|| assert_eq!(module, expected));
    }

    /// Test closure capturing
    #[test]
    fn function_capture() {
        // Parsing applies annotation so we don't need to call it manually
        let module = parse_module(
            "
            import { add } from 'math';

            const log = (e) => {
                console.log(e);
            };

            const x = 2;
            const f = () => {
                const y = 3;
                return (z) => {
                    log(add(x, y, z))
                };
            };
            ",
        );

        let expected = Module::new([
            ImportDeclaration::native(None::<Identifier>, ["add"], "math")
                .into_stmt(),
            Declaration::new(
                "log",
                FunctionDefinition::block(
                    [FunctionParameter::identifier("e")],
                    [FunctionCall::new(
                        Expression::reference("console").property("log"),
                        [Expression::reference("e")],
                    )],
                )
                .with_name("log"),
            )
            .into_stmt(),
            Declaration::new("x", 2).into_stmt(),
            Declaration::new(
                "f",
                FunctionDefinition::block(
                    [],
                    [
                        Declaration::new("y", 3).into_stmt(),
                        FunctionDefinition::block(
                            [FunctionParameter::identifier("z")],
                            [FunctionCall::named(
                                "log",
                                [FunctionCall::named(
                                    "add",
                                    [
                                        Expression::reference("x"),
                                        Expression::reference("y"),
                                        Expression::reference("z"),
                                    ],
                                )],
                            )],
                        )
                        // `console` isn't captured because it isn't declared
                        // in any parent scope
                        .with_captures(["log", "add", "x", "y"])
                        .into_expr()
                        .return_(),
                    ],
                )
                .with_name("f")
                .with_captures(["log", "add", "x"]),
            )
            .into_stmt(),
        ]);
        NodeId::with_all_equal(|| assert_eq!(module, expected));
    }
}
