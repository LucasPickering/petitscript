//! Generate source code from AST nodes

use crate::{
    ast::{
        Argument, ArrayElement, ArrayLiteral, ArrayPatternElement,
        ArrayPatternElementKind, BinaryOperation, BinaryOperator, Binding,
        BindingKind, Block, Declaration, ExportDeclaration,
        ExportDeclarationKind, Expression, ExpressionKind, FunctionBody,
        FunctionCall, FunctionDefinition, FunctionParameter,
        FunctionParameterRest, FunctionParameters, Identifier, IdentifierNode,
        If, ImportDeclaration, ImportModule, ImportModuleKind, ImportNamed,
        Literal, LogicalOperation, LogicalOperator, Module, NativeModuleName,
        ObjectLiteral, ObjectPatternElement, ObjectProperty,
        ObjectPropertyKind, PropertyAccess, PropertyName, PropertyNameKind,
        Statement, StatementKind, TemplateChunk, TemplateChunkKind,
        TemplateLiteral, TernaryConditional, UnaryOperation, UnaryOperator,
        Variable,
    },
    util::indent::{
        DisplayIndent, Escape, Indent, Indenter, Repeat, impl_display,
    },
};
use std::fmt;

impl DisplayIndent for &Module {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        Repeat::new(&self.statements, "\n")
            .with_trailing(true)
            .fmt(ind)
    }
}

impl DisplayIndent for &Statement {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            StatementKind::Empty => ";".fmt(ind),
            StatementKind::Block(block) => block.fmt(ind),
            StatementKind::Expression(expression) => {
                // If the statement is just an object literal, we need to wrap
                // it in parens so it doesn't look like a block
                if let ExpressionKind::Object(_) = &expression.kind {
                    ("(", expression, ");").fmt(ind)
                } else {
                    (expression, ";").fmt(ind)
                }
            }
            StatementKind::Declaration(declaration) => declaration.fmt(ind),
            StatementKind::If(if_) => if_.fmt(ind),
            StatementKind::Return(expression) => {
                if let Some(expression) = expression {
                    ("return ", expression, ";").fmt(ind)
                } else {
                    "return;".fmt(ind)
                }
            }
            StatementKind::Import(import) => import.fmt(ind),
            StatementKind::Export(export) => export.fmt(ind),
        }
    }
}

impl DisplayIndent for &Block {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("{", Indent::new(&self.statements, ""), "}").fmt(ind)
    }
}

impl DisplayIndent for &Declaration {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("const ", Repeat::new(&self.variables, ", "), ";").fmt(ind)
    }
}

impl DisplayIndent for &Variable {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (&self.binding, " = ", &self.init).fmt(ind)
    }
}

impl DisplayIndent for &FunctionDefinition {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        // Print as arrow syntax because it's easier
        (&self.parameters, " => ", &self.body).fmt(ind)
    }
}

impl DisplayIndent for &FunctionParameters {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (
            "(",
            Repeat::new(&self.parameters, ", ")
                .with_trailing(self.rest.is_some()),
            &self.rest,
            ")",
        )
            .fmt(ind)
    }
}

impl DisplayIndent for &FunctionParameter {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (
            &self.binding,
            self.init.as_ref().map(|init| (" = ", &**init)),
        )
            .fmt(ind)
    }
}

impl DisplayIndent for &FunctionParameterRest {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("...", &self.binding).fmt(ind)
    }
}

impl DisplayIndent for &FunctionBody {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            FunctionBody::Expression(expression) => {
                if let ExpressionKind::Object(_) = &expression.kind {
                    // If the body is just an object literal, we need to wrap it
                    // in parens so it doesn't look like a block
                    ("(", expression, ")").fmt(ind)
                } else {
                    expression.fmt(ind)
                }
            }
            FunctionBody::Block(block) => block.fmt(ind),
        }
    }
}

impl DisplayIndent for &If {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("if (", &self.condition, ") ", &self.body, &self.else_body).fmt(ind)
    }
}

impl DisplayIndent for &ImportDeclaration {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        // Only include the comma if both parts are present
        let parts = Pair::new(
            self.default.as_ref(),
            if self.named.is_empty() {
                None
            } else {
                Some(("{ ", Repeat::new(&self.named, ", "), " } "))
            },
            ", ",
        );
        ("import ", parts, " from ", &self.module, ";").fmt(ind)
    }
}

impl DisplayIndent for &ImportNamed {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        // If the local ident doesn't match the imported, include a rename
        if self.local.as_str() == self.imported.as_str() {
            self.imported.fmt(ind)
        } else {
            (&self.imported, " as ", &self.local).fmt(ind)
        }
    }
}

impl DisplayIndent for &ImportModule {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            ImportModuleKind::Native(name) => {
                ("'", name.as_str(), "'").fmt(ind)
            }
            ImportModuleKind::Local { name, .. } => ("'", name, "'").fmt(ind),
        }
    }
}

impl DisplayIndent for &ExportDeclaration {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            ExportDeclarationKind::Declaration(declaration) => {
                ("export ", declaration).fmt(ind)
            }
            ExportDeclarationKind::DefaultExpression(expression) => {
                ("export default ", expression, ";").fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &Expression {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            ExpressionKind::Parenthesized(expression) => {
                ("(", expression, ")").fmt(ind)
            }
            ExpressionKind::Literal(literal) => literal.fmt(ind),
            ExpressionKind::Array(array_literal) => array_literal.fmt(ind),
            ExpressionKind::Object(object_literal) => object_literal.fmt(ind),
            ExpressionKind::Template(template) => template.fmt(ind),
            ExpressionKind::Identifier(identifier) => identifier.fmt(ind),
            ExpressionKind::Call(call) => call.fmt(ind),
            ExpressionKind::Property(property) => property.fmt(ind),
            ExpressionKind::Function(function) => function.fmt(ind),
            ExpressionKind::Unary(operation) => operation.fmt(ind),
            ExpressionKind::Binary(operation) => operation.fmt(ind),
            ExpressionKind::Logical(operation) => operation.fmt(ind),
            ExpressionKind::Ternary(operation) => operation.fmt(ind),
        }
    }
}

impl DisplayIndent for &IdentifierNode {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.as_str().fmt(ind)
    }
}

impl DisplayIndent for &Identifier {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        self.as_str().fmt(ind)
    }
}

impl DisplayIndent for &Literal {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            Literal::Undefined => "undefined".fmt(ind),
            Literal::Null => "null".fmt(ind),
            Literal::Boolean(b) => b.fmt(ind),
            Literal::Number(f) => {
                let s = if f.fract() == 0.0 {
                    // Omit the decimal for integers
                    format!("{f:.0}")
                } else {
                    format!("{f}")
                };
                s.fmt(ind)
            }
            Literal::String(s) => {
                // Escape characters that can't appear literally. According to
                // MDN, these are the only ones that need it.
                // https://developer.mozilla.org/en-US/docs/Web/JavaScript/Guide/Numbers_and_strings#string_literals
                ('"', Escape::new(s, &['"', '\n', '\\']), '"').fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &TemplateLiteral {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("`", Repeat::new(&self.chunks, ""), "`").fmt(ind)
    }
}

impl DisplayIndent for &TemplateChunk {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            TemplateChunkKind::Literal(literal) => {
                Escape::new(literal, &['`']).fmt(ind)
            }
            // Escaping isn't needed here, the parser is smart enough to tell
            // when a backtick is part of the expression vs closing the literal
            TemplateChunkKind::Expression(expression) => {
                ("${", expression, "}").fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &ArrayLiteral {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("[", Repeat::new(&self.elements, ", "), "]").fmt(ind)
    }
}

impl DisplayIndent for &ArrayElement {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        if self.spread {
            ("...", &self.expression).fmt(ind)
        } else {
            self.expression.fmt(ind)
        }
    }
}

impl DisplayIndent for &ObjectLiteral {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        ("{", Indent::new(&self.properties, ","), "}").fmt(ind)
    }
}

impl DisplayIndent for &ObjectProperty {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            ObjectPropertyKind::Property {
                property,
                expression,
            } => (property, ": ", expression).fmt(ind),
            ObjectPropertyKind::Spread(expression) => {
                ("...", expression).fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &FunctionCall {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (&self.function, "(", Repeat::new(&self.arguments, ", "), ")").fmt(ind)
    }
}

impl DisplayIndent for &Argument {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (self.spread.then_some("..."), &self.expression).fmt(ind)
    }
}

impl DisplayIndent for &PropertyAccess {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.property.kind {
            PropertyNameKind::Identifier(literal) => {
                let infix = if self.optional { "?." } else { "." };
                (&self.target, infix, literal).fmt(ind)
            }
            PropertyNameKind::Expression(expression) => {
                let infix = if self.optional { "?.[" } else { "[" };
                (&self.target, infix, expression, "]").fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &UnaryOperation {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (&self.operator, &self.expression).fmt(ind)
    }
}

impl DisplayIndent for &UnaryOperator {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            UnaryOperator::BooleanNot => "!".fmt(ind),
            UnaryOperator::Plus => "+".fmt(ind),
            UnaryOperator::Minus => "-".fmt(ind),
            UnaryOperator::Typeof => "typeof ".fmt(ind),
        }
    }
}

impl DisplayIndent for &BinaryOperation {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (&self.lhs, " ", &self.operator, " ", &self.rhs).fmt(ind)
    }
}

impl DisplayIndent for &BinaryOperator {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            BinaryOperator::Add => "+".fmt(ind),
            BinaryOperator::Sub => "-".fmt(ind),
            BinaryOperator::Mul => "*".fmt(ind),
            BinaryOperator::Div => "/".fmt(ind),
            BinaryOperator::Mod => "%".fmt(ind),
            BinaryOperator::Equal => "===".fmt(ind),
            BinaryOperator::NotEqual => "!==".fmt(ind),
            BinaryOperator::LessThan => "<".fmt(ind),
            BinaryOperator::GreaterThan => ">".fmt(ind),
            BinaryOperator::LessThanEqual => "<=".fmt(ind),
            BinaryOperator::GreaterThanEqual => ">=".fmt(ind),
        }
    }
}

impl DisplayIndent for &LogicalOperation {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (&self.lhs, " ", &self.operator, " ", &self.rhs).fmt(ind)
    }
}

impl DisplayIndent for &LogicalOperator {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match self {
            LogicalOperator::LogicalAnd => "&&".fmt(ind),
            LogicalOperator::LogicalOr => "||".fmt(ind),
            LogicalOperator::NullishCoalesce => "??".fmt(ind),
        }
    }
}

impl DisplayIndent for &TernaryConditional {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        (
            &self.condition,
            " ? ",
            &self.true_expression,
            " : ",
            &self.false_expression,
        )
            .fmt(ind)
    }
}

impl DisplayIndent for &PropertyName {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            PropertyNameKind::Identifier(identifier) => identifier.fmt(ind),
            PropertyNameKind::Expression(expression) => {
                ("[", expression, "]").fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &Binding {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        /// Helper to format an element OR a `...rest` pattern
        enum OrRest<E, R> {
            Element(E),
            Rest(R),
        }

        impl<E, R> DisplayIndent for OrRest<E, R>
        where
            E: DisplayIndent,
            R: DisplayIndent,
        {
            fn fmt(self, ind: &mut Indenter) -> fmt::Result {
                match self {
                    Self::Element(element) => element.fmt(ind),
                    Self::Rest(binding) => ("...", binding).fmt(ind),
                }
            }
        }

        match &self.kind {
            BindingKind::Identifier(identifier) => identifier.fmt(ind),
            BindingKind::Object { properties, rest } => {
                let properties = properties
                    .iter()
                    .map(OrRest::Element)
                    .chain(rest.as_ref().map(OrRest::Rest));
                ("{ ", Repeat::new(properties, ", "), " }").fmt(ind)
            }
            BindingKind::Array { elements, rest } => {
                let elements = elements
                    .iter()
                    .map(OrRest::Element)
                    .chain(rest.as_ref().map(OrRest::Rest));
                ("[", Repeat::new(elements, ", "), "]").fmt(ind)
            }
        }
    }
}

impl DisplayIndent for &ObjectPatternElement {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        let init = self.init.as_ref().map(|init| (" = ", init));
        match (&self.key.kind, &self.binding.kind) {
            // Use shorthand where available
            (
                PropertyNameKind::Identifier(key),
                BindingKind::Identifier(value),
            ) if key.identifier == value.identifier => (key, init).fmt(ind),
            _ => (&self.key, ": ", &self.binding, init).fmt(ind),
        }
    }
}

impl DisplayIndent for &ArrayPatternElement {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match &self.kind {
            ArrayPatternElementKind::Identifier { binding, init } => {
                let init = init.as_ref().map(|init| (" = ", init));
                (binding, init).fmt(ind)
            }
            // The joiner in the parent will include the , automatically
            ArrayPatternElementKind::Skip => "".fmt(ind),
        }
    }
}

/// Delimited pair of options
///
/// If either is missing, the comma won't be included.
struct Pair<'a, T, U> {
    left: Option<T>,
    right: Option<U>,
    delimiter: &'a str,
}

impl<'a, T, U> Pair<'a, T, U> {
    fn new(left: Option<T>, right: Option<U>, delimiter: &'a str) -> Self {
        Self {
            left,
            right,
            delimiter,
        }
    }
}

impl<T: DisplayIndent, U: DisplayIndent> DisplayIndent for Pair<'_, T, U> {
    fn fmt(self, ind: &mut Indenter) -> fmt::Result {
        match (self.left, self.right) {
            (None, None) => "".fmt(ind),
            (Some(left), None) => left.fmt(ind),
            (None, Some(right)) => right.fmt(ind),
            (Some(left), Some(right)) => (left, self.delimiter, right).fmt(ind),
        }
    }
}

impl fmt::Display for Identifier {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

impl fmt::Display for NativeModuleName {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

impl_display!(Module);
impl_display!(Statement);
impl_display!(Block);
impl_display!(Declaration);
impl_display!(Variable);
impl_display!(FunctionDefinition);
impl_display!(FunctionBody);
impl_display!(FunctionParameter);
impl_display!(If);
impl_display!(ImportDeclaration);
impl_display!(ImportModule);
impl_display!(ExportDeclaration);
impl_display!(Expression);
impl_display!(Literal);
impl_display!(TemplateLiteral);
impl_display!(TemplateChunk);
impl_display!(ArrayLiteral);
impl_display!(ObjectLiteral);
impl_display!(ObjectProperty);
impl_display!(FunctionCall);
impl_display!(Argument);
impl_display!(PropertyAccess);
impl_display!(UnaryOperation);
impl_display!(UnaryOperator);
impl_display!(BinaryOperation);
impl_display!(BinaryOperator);
impl_display!(TernaryConditional);
impl_display!(PropertyName);
impl_display!(Binding);
impl_display!(ObjectPatternElement);
impl_display!(ArrayPatternElement);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        ast::{IntoExpression, IntoStatement},
        test_util::ResultExt,
    };
    use pretty_assertions::assert_eq;
    use std::fmt::Display;
    use test_case::test_case;

    /// Test stringification of AST nodes
    #[test_case(Literal::Undefined, "undefined"; "literal undefined")]
    #[test_case(Literal::Null, "null"; "literal null")]
    #[test_case(false.into_expr(), "false"; "literal false")]
    #[test_case(true.into_expr(), "true"; "literal true")]
    #[test_case((-11).into_expr(), "-11"; "literal int")]
    #[test_case((-3.24).into_expr(), "-3.24"; "literal float")]
    #[test_case((-3.0).into_expr(), "-3"; "literal float whole")]
    #[test_case("asdf".into_expr(), "\"asdf\""; "literal string")]
    #[test_case(
        ObjectLiteral::new([
            ("x", 3.into_expr()),
            ("y", ObjectLiteral::new([("z", 5)]).into_expr()),
        ]),
        "{
  x: 3,
  y: {
    z: 5,
  },
}";
        "literal object"
    )]
    #[test_case(TemplateLiteral::new(["`"]), "`\\``"; "template escape")]
    #[test_case(
        Binding::object(
            [("x", "x", None), ("y", "y1", Some(1))],
            Some("z"),
        ),
        "{ x, y: y1 = 1, ...z }"; "binding object"
    )]
    #[test_case(
        Binding::array(
            [Some(("x", None)), None, Some(("y", Some(1)))],
            Some("z"),
        ),
        "[x, , y = 1, ...z]"; "binding array"
    )]
    #[test_case(
        Block::new([Declaration::new("x", 3)]),
        "{
  const x = 3;
}";
        "block"
    )]
    #[test_case(
        // Requires parens around the object
        ObjectLiteral::empty().into_expr().into_stmt(),
        "({});"; "statement object"
    )]
    #[test_case(
        // Requires parens around the object
        FunctionDefinition::expression([], ObjectLiteral::empty()),
        "() => ({})"; "function expression object"
    )]
    // I'll add more test cases as I go. It's definitely not exhaustive.
    fn display<T: Display>(node: T, expected: &str) {
        assert_eq!(node.to_string(), expected);
    }

    /// Test parse > display > parse round trip
    ///
    /// This tests that parse and display are inverses. When an AST is
    /// stringified, it should parse back to the exact same AST. The test cases
    /// start with source code because it's easier to write than an AST.
    ///
    /// 1. Start with source code because it's easy to write
    /// 2. Parse it to get an AST
    /// 3. Stringify the AST back to source code
    /// 4. Parse again
    /// 5. Compare the two ASTs.
    ///
    /// **Step 3** is the target of this test, the rest is overhead. This is
    /// trusting that the parse works.
    ///
    /// There's a catch-all integration test version of this as well, in
    /// `test_display.rs`. This test holds specific cases I had to debug while
    /// testing that one.
    #[test_case("3.0;"; "float whole")]
    #[test_case("`\\`${code}\\``"; "template escape")]
    #[test_case("function f() {}"; "function keyword")]
    #[test_case("function f(...z) {}"; "function varargs")]
    #[test_case("x?.y"; "property access optional")]
    fn display_round_trip(source_code: &str) {
        let parsed = source_code.parse::<Module>().unwrap_display();
        // This line is what we're testing!! The source codes won't be textually
        // equal, but they should be semantically equal
        let stringified = parsed.to_string();
        let reparsed = stringified.parse::<Module>().unwrap_display();
        // Node IDs should all match because the AST is parsed in the same order
        assert_eq!(parsed, reparsed, "{stringified}");
    }

    /// Test `Escape`
    #[test_case("test", "test"; "unescaped")]
    #[test_case(r"te\st", r"te\\st"; "escape")]
    #[test_case(r#"te\s"t"#, r#"te\\s\"t"#; "escape multiple")]
    fn string_escape(s: &str, expected: &str) {
        // Helper needed to integrate with DisplayIndent
        #[derive(Debug)]
        struct Help<'a>(&'a str);

        impl Display for Help<'_> {
            fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
                let mut indenter = Indenter::new(f, "  ");
                DisplayIndent::fmt(
                    Escape::new(self.0, &['\\', '"']),
                    &mut indenter,
                )
            }
        }

        assert_eq!(Help(s).to_string(), expected);
    }
}
