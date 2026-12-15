//! [Abstract Syntax Tree](https://w.wiki/6jCi) types of PetitScript
//!
//! These define all the possible components of a valid PetitScript program.
//! Because PetitScript is implemented as a tree-walking interpreter, these
//! types also compose into executable PS programs.
//!
//! This AST is as simple as possible. Any unsupported JS/TS elements are
//! eliminated by the parser, and many other components are simplified from the
//! formal ECMAScript AST definitions.
//!
//! # Node IDs
//!
//! Each AST node gets a unique ID, which is used to associate it with metadata
//! stored outside the AST (e.g. source spans). These IDs are stored inline in
//! each node struct, in a field called `id`. They can be accessed generically
//! via the [`Node`] trait. There are a lot of ways to do this and they all have
//! tradeoffs. Some considered alternatives:
//!
//! - Store the metadata inline in the AST. Replace each ID with the actual
//!   metadata. This eliminates the indirection of having a separate metadata
//!   table, but restricts you to a single metadata type.
//! - Generic inline metadata. The same solution as above, but add a generic
//!   param to each node type to define what metadata to store. This adds a lot
//!   of clutter and requires mapping between metadata types for cases like
//!   comparing parsed ASTs to generated ones in tests.
//! - Use a wrapper type that stores the ID, instead of putting it directly in
//!   the AST types. This removes repetition in the AST definition, but leads to
//!   lots of cluttered type signatures in code that handles AST types. It also
//!   creates ambiguity around which types should be used where (e.g.
//!   `Expression` vs `Node<Expression>`?).
//! - Use the memory address of each node as its implicit ID. This subverts the
//!   protection of the borrow checker and completely breaks as soon as you move
//!   an AST node (which is very common during construction and parsing).
//! - Store AST nodes in a bump-allocated arena to ensure addresses are stable.
//!   This adds a lot of complexity and is challenging to then store the AST and
//!   the encapsulating arena together because they are self-referential.
//! - Use structural keys, such as a traversal path pointing to each node in the
//!   tree. This is a recipe for disaster though, because any changes to the
//!   tree's structure during compilation will completely destroy the keys.
//!
//! Overall, storing IDs inline and metadata separately adds flexibility to
//! cover the two main use cases:
//! - ASTs parsed from source code
//! - ASTs generated programatically (constructed ASTs)
//!
//! # Collection Types
//!
//! Collection types all use `Box<[T]>` instead of `Vec<T>` because they're all
//! fixed size and won't need to grow. `Box<[T]>` ensures we don't allocate more
//! memory than needed.
//!
//! # Building ASTs
//!
//! In addition to being constructed via parsing, ASTs can also be constructed
//! manually. This is useful for building assertions in test cases, but can
//! also be used to generate PetitScript code programatically.
//!
//! All AST fields are public so you can construct them fully by hand, but then
//! you have to manually assign node IDs. Instead, you can use the methods
//! defined on the node types to create them more easily. There are also 3
//! traits that make converting between node types easier:
//! - [`IntoNode`]: Convert from a node kind to its parent node (e.g.
//!   [`ExpressionKind`] -> [`Expression`])
//! - [`IntoExpression`]: Convert to [`Expression`] (e.g. [`Identifier`] ->
//!   [`Expression`])
//! - [`IntoStatement`]: Convert to [`Statement`] (e.g. [`Declaration`] ->
//!   [`Statement`])
//!
//! ```
//! use petitscript::{
//!     Engine, Exports, Program,
//!     ast::{
//!         BinaryOperator, Declaration, Expression, FunctionBody,
//!         FunctionCall, FunctionDefinition, FunctionParameter, Identifier,
//!         IntoExpression, IntoStatement, Module,
//!     },
//! };
//!
//! let module = Module::new([
//!     // export const x = 3;
//!     Declaration::new("x", 3).export(),
//!     // const f = (n) => n * 2;
//!     Declaration::new(
//!         "f",
//!         FunctionDefinition::expression(
//!             [FunctionParameter::identifier("n")],
//!             Expression::binary(
//!                 BinaryOperator::Mul,
//!                 Expression::reference("n"),
//!                 2,
//!             ),
//!         ),
//!     )
//!     .into_stmt(),
//!     // export default f(x);
//!     FunctionCall::named("f", [Expression::reference("x")])
//!         .into_expr()
//!         .export_default(),
//! ]);
//!
//! // Use the Display impl to convert to source code
//! assert_eq!(
//!     module.to_string(),
//!     "\
//! export const x = 3;
//! const f = (n) => n * 2;
//! export default f(x);
//! "
//! );
//!
//! // You can also run the code directly:
//! let engine = Engine::new();
//! let program = Program::compile_ast(module).unwrap();
//! let world = engine.instantiate(program);
//! let exports = world.run().unwrap();
//! assert_eq!(exports, Exports::new(Some(6), [("x", 3)]));
//! ```

mod annotate;
mod build;
mod display;
mod parse;
mod walk;

pub use crate::name::Identifier; // Re-export because it fits here
pub use build::{IntoExpression, IntoNode, IntoStatement};

use crate::{
    Source,
    asm::ModuleId,
    error::ParseErrors,
    name::NativeModuleName,
    source::{SourceId, SourceTable, SpanTable},
    util::impl_id,
};
use indexmap::IndexMap;
use std::{
    cell::Cell,
    fmt::{self, Debug, Display},
    hash::Hash,
    ops::{Deref, DerefMut},
};

/// Parsed abstract syntax tree
///
/// This is an intermediate AST that has been parsed (or constructed),
/// annotated, and is ready for compilation.
#[derive(Debug)]
pub(crate) struct Ast {
    /// Parsed local modules
    ///
    /// This includes the root module. Use [`self.root_module_id`] (or
    /// [`Self::root`]) to get it. Generally each module will map to a
    /// source, but constructed modules do not have any sources.
    ///
    /// `IndexMap` preserves insert order.
    ///
    /// # Invariants
    /// - Contains `root_module_id`
    pub(crate) modules: IndexMap<ModuleId, Module>,
    /// ID of the entrypoint module
    pub(crate) root_module_id: ModuleId,
    /// Source(s) that were parsed to make this program
    pub(crate) sources: SourceTable,
    /// A debug table of source spans for each node
    ///
    /// This will help us produce good error messages at runtime
    pub(crate) spans: SpanTable,
    /// Prevent external construction
    ///
    /// It's very important an AST is only constructed via its own methods, to
    /// enforce it's parsed and annotated correctly.
    _private: (),
}

impl Ast {
    /// Build an abstract syntax tree from a constructed module
    ///
    /// This is helpful for environments where an AST is constructed rather
    /// than by parsing source code. The returned program can be compiled with
    /// [`Program::compile`](crate::Program::compile).
    ///
    /// This annotates the given module to prepare it for compilation, but does
    /// not compile to source code. The annotation step is infallible.
    pub fn build(mut module: Module) -> Self {
        annotate::annotate([&mut module]); // Important!
        let root_module_id = ModuleId::Constructed;
        Ast {
            modules: IndexMap::from_iter([(root_module_id, module)]),
            root_module_id,
            sources: SourceTable::default(),
            spans: SpanTable::default(),
            _private: (),
        }
    }

    /// Parse some source code into an abstract syntax tree
    ///
    /// The returned program can be compiled with
    /// [`Program::compile`](crate::Program::compile).
    ///
    /// # Errors
    ///
    /// Return an error if the program is syntactically invalid.
    pub fn parse(source: impl Into<Source>) -> Result<Self, ParseErrors> {
        parse::parse(source.into())
    }

    /// Get a local module by its source ID
    ///
    /// # Panics
    ///
    /// Panic if the module isn't in the map. Indicates a compilation bug.
    pub(crate) fn module(&self, id: ModuleId) -> &Module {
        self.modules
            .get(&id)
            .unwrap_or_else(|| panic!("Missing module {id:?}"))
    }

    /// Get the root module of the program
    ///
    /// # Panics
    ///
    /// Panic if the root module isn't in the map. Indicates a compilation bug.
    pub(crate) fn root(&self) -> &Module {
        self.module(self.root_module_id)
    }
}

/// Root AST node for a single source
///
/// This is the outcome of parsing a file. It may reference other modules via
/// [`ImportModule`].
#[derive(Clone, Debug, PartialEq)]
pub struct Module {
    pub id: NodeId,
    pub statements: Box<[Statement]>,
}

impl Node for Module {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// An imperative statement
///
/// `Statement` is one of the two primary AST types, the other being
/// [`Expression`]. Expressions resolve to values while statements execute
/// without emitting a value.
#[derive(Clone, Debug, PartialEq)]
pub struct Statement {
    pub id: NodeId,
    /// Statement variant
    pub kind: StatementKind,
}

impl Node for Statement {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`Statement`]
#[derive(Clone, Debug, PartialEq)]
pub enum StatementKind {
    /// Do nothing
    Empty,
    /// Collection of statements to be executed sequentially: `{...}`
    Block(Block),
    /// Export a name or value: `export const ...` or `export default ...`
    Export(ExportDeclaration),
    /// An expression in statement position: `expression;`
    ///
    /// This will *not* emit the expression's value. The value is discarded.
    Expression(Expression),
    /// `const` declaration
    Declaration(Declaration),

    /// `if`/`else` conditional
    If(If),
    /// Import values from another module: `import ... from '...'`
    Import(ImportDeclaration),
    /// Exit the current function, optionally with a return value: `return
    /// [expression];`
    Return(Option<Expression>),
    // Loops aren't supported at all because they aren't very useful without
    // mutation. I may add them at some point, but I'm starting minimal.
}

/// A collection of statements to be executed sequentially
///
/// A block is delineated by `{ }` and creates a new lexical scope.
#[derive(Clone, Debug, PartialEq)]
pub struct Block {
    pub id: NodeId,
    pub statements: Box<[Statement]>,
}

impl Node for Block {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// A single `const` declaration with one or more declared variables: `const x =
/// 3;` or `const x = 3, y = 4, z = 5;`
#[derive(Clone, Debug, PartialEq)]
pub struct Declaration {
    pub id: NodeId,
    /// One or more variables to declare (cannot be empty)
    pub variables: Box<[Variable]>,
}

impl Node for Declaration {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// A single declared variable in a declaration
#[derive(Clone, Debug, PartialEq)]
pub struct Variable {
    pub id: NodeId,
    /// Identifier(s) being bound
    pub binding: Binding,
    /// Expression to bind to
    ///
    /// Bare `const` declarations without initializers are not allowed.
    pub init: Box<Expression>,
}

impl Node for Variable {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// The parameters, body, and captures that constitute a user (i.e *not* native)
/// function definition. This covers both `function` functions and
/// arrow functions, since the two are semantically equivalent in PS.
#[derive(Clone, Debug, PartialEq)]
pub struct FunctionDefinition {
    pub id: NodeId,
    /// A label for this function, to be passed onto the function value
    ///
    /// This is **not necessarily** the name the function is bound to; that is
    /// defined in the parent [`Declaration`].
    pub name: Option<Identifier>,
    /// Parameter definitions
    pub parameters: FunctionParameters,
    /// Expression or block of statements
    pub body: FunctionBody,
    /// All the identifiers this function captures from its parent scope
    ///
    /// This only includes identifiers that are actually present in the parent
    /// scope. References in the function parameters/body that don't exist
    /// anywhere in scope can't be captured and therefore won't appear here.
    /// They will either be provided by the global scope or trigger a runtime
    /// error.
    pub captures: Box<[Identifier]>,
}

impl Node for FunctionDefinition {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Input parameters for a function definition
#[derive(Clone, Debug, PartialEq)]
pub struct FunctionParameters {
    pub id: NodeId,
    /// Parameter list
    pub parameters: Box<[FunctionParameter]>,
    /// Trailing `...` argument
    ///
    /// This can only appear once, at the end of the parameter list.
    pub rest: Option<FunctionParameterRest>,
}

impl Node for FunctionParameters {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One parameter in a function definition
#[derive(Clone, Debug, PartialEq)]
pub struct FunctionParameter {
    pub id: NodeId,
    /// Identifier(s) being bound
    pub binding: Binding,
    /// Default expression to bind when a corresponding argument is not passed
    pub init: Option<Box<Expression>>,
}

impl Node for FunctionParameter {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Trailing `...` function parameter
#[derive(Clone, Debug, PartialEq)]
pub struct FunctionParameterRest {
    pub id: NodeId,
    /// Identifier(s) being bound
    pub binding: Binding,
}

impl Node for FunctionParameterRest {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// The body of a function definition, which can be either a block or a bare
/// expression.
#[derive(Clone, Debug, PartialEq)]
pub enum FunctionBody {
    /// A single-expression body of an arrow function: `(x) => x + 1`
    Expression(Box<Expression>),
    /// A standard function body. Accessible through either syntax
    Block(Block),
}

impl Node for FunctionBody {
    fn id(&self) -> NodeId {
        // Transparent impl is ok because the body has no syntax outside its
        // child
        match self {
            FunctionBody::Expression(expression) => expression.id(),
            FunctionBody::Block(block) => block.id(),
        }
    }
}

/// A conditional that executes executes its body only if the condition is
/// truthy.
///
/// ```notrust
/// if (condition) {
///   console.log("if!");
/// } else if (condition2) {
///   console.log("else if!");
/// } else {
///   console.log("else");
/// }
/// ```
#[derive(Clone, Debug, PartialEq)]
pub struct If {
    pub id: NodeId,
    pub condition: Expression,
    pub body: Box<Statement>,
    /// Optional `else` block. For `else if` blocks, this will be a nested `if`
    pub else_body: Option<Box<Statement>>,
}

impl Node for If {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// `import def, { a, b as b2 } from "module-name"`
///
/// No other import formats are supported.
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Statements/import>
#[derive(Clone, Debug, PartialEq)]
pub struct ImportDeclaration {
    pub id: NodeId,
    /// `def`
    pub default: Option<IdentifierNode>,
    /// `{ a, b as b2 }`
    pub named: Box<[ImportNamed]>,
    /// `"module-name"`
    pub module: ImportModule,
}

impl Node for ImportDeclaration {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One identifier in a named import clause. In this import:
///
/// ```notrust
/// import exportDefault, { export1, export2 as ex2 } from "module-name"
/// ```
///
/// the nameds are `export1` and `export2 as ex2`
#[derive(Clone, Debug, PartialEq)]
pub struct ImportNamed {
    pub id: NodeId,
    /// External name being imported
    pub imported: IdentifierNode,
    /// Local name bound to the imported value
    ///
    /// If the import is not renamed, this will match `imported`.
    pub local: IdentifierNode,
}

impl Node for ImportNamed {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Source string for an imported module
///
/// `'source'` in `import default from 'source'`.
#[derive(Clone, Debug, PartialEq)]
pub struct ImportModule {
    pub id: NodeId,
    /// Import module variant
    pub kind: ImportModuleKind,
}

impl Node for ImportModule {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`ImportModule`]
#[derive(Clone, Debug, PartialEq)]
pub enum ImportModuleKind {
    /// A native module provided by the engine with a static name, like
    /// `import helpers from 'helpers'`
    Native(NativeModuleName),
    /// Another PetitScript file, e.g. `import helpers from './helpers'`
    ///
    /// The imported file will be parsed during the parse of the parent, so we
    /// end up with a separate AST to be executed.
    Local {
        /// Path to the imported module, relative to the importing module
        ///
        /// This will be the exact string specified in the source code.
        name: String,
        /// Source from which this module will be loaded
        ///
        /// This source must be present in the program's source table.
        source: SourceId,
    },
}

/// Export a name or value: `export const ...` or `export default ...`
#[derive(Clone, Debug, PartialEq)]
pub struct ExportDeclaration {
    pub id: NodeId,
    /// Declaration variant
    pub kind: ExportDeclarationKind,
}

impl Node for ExportDeclaration {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`ExportDeclaration`]
#[derive(Clone, Debug, PartialEq)]
pub enum ExportDeclarationKind {
    /// `export const x = 3;`
    Declaration(Declaration),
    /// `export default 3;`
    DefaultExpression(Expression),
}

/// An expresion that resolves to a value
///
/// `Expression` is one of the two primary AST types, the other being
/// [`Statement`]. Expressions resolve to values while statements execute
/// without emitting a value.
#[derive(Clone, Debug, PartialEq)]
pub struct Expression {
    pub id: NodeId,
    /// Expression variant
    pub kind: ExpressionKind,
}

impl Node for Expression {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`Expression`]
#[derive(Clone, Debug, PartialEq)]
pub enum ExpressionKind {
    /// Parenthetical grouping
    Parenthesized(Box<Expression>),
    /// Primitive and complex type literals
    Literal(Literal),
    /// Array literal: `[1, "hello"]`
    Array(ArrayLiteral),
    /// Object literal: `{a: 1, b: "hello"}`
    Object(ObjectLiteral),
    /// Literal defined with backticks (`` ` ``)
    Template(TemplateLiteral),
    /// Reference to an identifier
    ///
    /// `x` in `x + 1`.
    Identifier(IdentifierNode),
    /// Function call
    Call(FunctionCall),
    /// The static or dynamic property accessors: `.`, `[]`, `?.`, `?.[]`
    Property(PropertyAccess),
    /// Function definition
    ///
    /// This is accessible via both function syntaxes:
    /// - Arrow functions `(...) => {...}` or `() => value`
    /// - `function`: `function f() {...}`
    ///
    /// The two different syntaxes are combined during parsing, for simplicity.
    /// PS support the `this` keyword, so the two are equivalent at runtime.
    Function(FunctionDefinition),
    /// Operation with one operand
    Unary(UnaryOperation),
    /// Operation with two operands
    Binary(BinaryOperation),
    /// Short-circuiting operation with two operands
    Logical(LogicalOperation),
    /// Operation with three operands
    ///
    /// This is just the `?:` operator
    Ternary(TernaryConditional),
}

/// Scalar value defined literally in source code
///
/// This does *not* include recursive literals.
#[derive(Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum Literal {
    /// `null`: the empty value
    Null,
    /// `undefined`: the *other* empty value
    ///
    /// In ECMAScript, `undefined` is a global identifier. In PetitScript, it's
    /// a keyword bound to a specific literal type.
    Undefined,
    /// `true`/`false`
    Boolean(bool),
    /// Floating-point (decimal) literal: `3.21`
    Float(f64),
    /// Integer literal: `-37`
    Int(i64),
    /// String literal: `"hello"` or `'world'`
    String(Box<str>),
}

/// Literal defined with backticks (`` ` ``) that enables string interpolation
///
/// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Template_literals>
#[derive(Clone, Debug, PartialEq)]
pub struct TemplateLiteral {
    pub id: NodeId,
    /// A set of contiguous chunks that comprise the template. These will be
    /// alternating in variant, e.g. `[Lit, Expr, Lit]` or `[Expr, Lit, Expr]`
    pub chunks: Box<[TemplateChunk]>,
}

impl Node for TemplateLiteral {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One piece in a template string: the `hello ` or `${world}` of `` `hello
/// ${world}` ``
///
/// Either a static string or an expression
#[derive(Clone, Debug, PartialEq)]
pub struct TemplateChunk {
    pub id: NodeId,
    /// Template chunk variant
    pub kind: TemplateChunkKind,
}

impl Node for TemplateChunk {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`TemplateChunk`]
#[derive(Clone, Debug, PartialEq)]
pub enum TemplateChunkKind {
    /// This doesn't need a `Node` because we never refer to the literal chunks
    /// of a template on their own
    Literal(String),
    Expression(Expression),
}

/// [`Array`](crate::value::Array) literal: `[1, "hello"]`
///
/// Array literals do *not* support element elision (`[1, , 3]`). All elements
/// must be defined.
#[derive(Clone, Debug, PartialEq)]
pub struct ArrayLiteral {
    pub id: NodeId,
    pub elements: Box<[ArrayElement]>,
}

impl Node for ArrayLiteral {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One element in an array literal: `x` in `[x]`
#[derive(Clone, Debug, PartialEq)]
pub struct ArrayElement {
    pub id: NodeId,
    /// Expression evaluating to the array element
    pub expression: Expression,
    /// If `true`, this element is a `...` spread expression
    ///
    /// If this expression evaluates into an array, then all the elements of
    /// that array will be included in the array created by this literal. If it
    /// evaluates to any other value type, this will raise an error.
    ///
    /// ```notrust
    /// [1, 2 ...[3, 4, 5]] // [1, 2, 3, 4, 5]
    /// ```
    pub spread: bool,
}

impl Node for ArrayElement {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// [`Object`](crate::value::Object) literal: `{a: 1, b: "hello"}`
///
/// Object literals can contain both constant and expression keys:
/// ```notrust
/// {
///   x: 1,
///   [':::']: "colons!",
///   [f()]: "func_key",
/// }
/// ```
#[derive(Clone, Debug, PartialEq)]
pub struct ObjectLiteral {
    pub id: NodeId,
    pub properties: Box<[ObjectProperty]>,
}

impl Node for ObjectLiteral {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One property in an object literal
///
/// Objects don't support methods, getters, or setters
#[derive(Clone, Debug, PartialEq)]
pub struct ObjectProperty {
    pub id: NodeId,
    /// Object property variant
    pub kind: ObjectPropertyKind,
}

impl Node for ObjectProperty {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`ObjectProperty`]
#[derive(Clone, Debug, PartialEq)]
pub enum ObjectPropertyKind {
    /// Normal key:value mapping
    ///
    /// `{ key: value }`, `{ key }`, or `{ ["key"]: value }`
    Property {
        property: PropertyName,
        expression: Expression,
    },
    /// Spread: `{ ...other }`
    Spread(Expression),
}

/// Invoke a function: `f(x)`
#[derive(Clone, Debug, PartialEq)]
pub struct FunctionCall {
    pub id: NodeId,
    /// Expression evaluating to the function to invoke
    pub function: Box<Expression>,
    /// Values to pass to the function
    pub arguments: Box<[Argument]>,
    /// Skip call on `null`/`undefined`
    ///
    /// This is enabled by the `f?.()` syntax. If `true` and `function`
    /// evaluates to `null` or `undefined`, then the function call will be
    /// skipped and the arguments will *not* be evaluated. If the value is
    /// defined but any type other than a function, the call will still fail.
    pub optional: bool,
}

impl Node for FunctionCall {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One argument in a [`FunctionCall`]
#[derive(Clone, Debug, PartialEq)]
pub struct Argument {
    pub id: NodeId,
    /// Expression evaluating to the call argument
    pub expression: Box<Expression>,
    /// If `true`, this element is a `...` spread expression
    ///
    /// If this expression evaluates into an array, then all the elements of
    /// that array will be passed as arguments. If it evaluates to any other
    /// value type, this will raise an error.
    ///
    /// ```notrust
    /// f(1, 2 ...[3, 4, 5]) // f(1, 2, 3, 4, 5)
    /// ```
    pub spread: bool,
}

impl Node for Argument {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Access a property from an object: `o.x`, `o["x"]`, `o?.x`, `o?.["x"]`
///
/// Properties can be properties in an object, elements in an array (in which
/// case the property must be a number), or elements in a prototype.
///
/// If `target` is `null` or `undefined`, this will raise an error (unless
/// `optional` is `true`). If the property isn't in the value or if `target` is
/// any other value (e.g. a number or function), it will evaluate to
/// `undefined`.
#[derive(Clone, Debug, PartialEq)]
pub struct PropertyAccess {
    pub id: NodeId,
    /// Value to access
    pub target: Box<Expression>,
    /// Property to access
    pub property: PropertyName,
    /// If `true` and `target` is nullish, evaluate to `target` instead of
    /// erroring
    pub optional: bool,
}

impl Node for PropertyAccess {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Operation with one
///
/// All unary operators are *prefix*, meaning the operator appears *before*
/// the operand.
#[derive(Clone, Debug, PartialEq)]
pub struct UnaryOperation {
    pub id: NodeId,
    /// Operation to perform
    pub operator: UnaryOperator,
    /// Operand to transform
    pub expression: Box<Expression>,
}

impl Node for UnaryOperation {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Operator for [`UnaryOperation`]
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum UnaryOperator {
    /// `!`: Boolean negation
    BooleanNot,
    /// `+`: Arithmetic plusification. This is essentially a cast to number
    Plus,
    /// `-`: Arithmetic negation
    Minus,
    /// `typeof`: Get the type of a value, as a string
    Typeof,
}

/// Operation with two operands
///
/// All binary operators are *infix*, meaning the operator appears *between*
/// the operands.
#[derive(Clone, Debug, PartialEq)]
pub struct BinaryOperation {
    pub id: NodeId,
    /// Operation to perform
    pub operator: BinaryOperator,
    /// Left-hand side of the operation
    pub lhs: Box<Expression>,
    /// Right-hand side of the operation
    pub rhs: Box<Expression>,
}

impl Node for BinaryOperation {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Operator for [`BinaryOperation`]
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(
    feature = "unstable-asm",
    derive(serde::Serialize, serde::Deserialize)
)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum BinaryOperator {
    /// `+`
    Add,
    /// `-`
    Sub,
    /// `*`
    Mul,
    /// `/`
    Div,
    /// `%`
    Mod,

    /// **Strict** equality: `===`
    Equal,
    /// **Strict** inequality: `!==`
    NotEqual,
    /// `<`
    LessThan,
    /// `>`
    GreaterThan,
    /// `<=`
    LessThanEqual,
    /// `>=`
    GreaterThanEqual,
}

/// Short-circuiting operation with two operands
///
/// The left-hand side expression is always evaluated. The right-hand side
/// expression may or may not be evaluated, depending on the operator and
/// left-hand value.
#[derive(Clone, Debug, PartialEq)]
pub struct LogicalOperation {
    pub id: NodeId,
    /// Operation to perform
    pub operator: LogicalOperator,
    /// Left-hand side of the operation
    pub lhs: Box<Expression>,
    /// Right-hand side of the operation
    pub rhs: Box<Expression>,
}

impl Node for LogicalOperation {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Operator for [`LogicalOperation`]
///
/// These are the short-circuiting operators.
#[derive(Copy, Clone, Debug, PartialEq)]
#[cfg_attr(test, derive(proptest_derive::Arbitrary))]
pub enum LogicalOperator {
    /// `&&`
    LogicalAnd,
    /// `||`
    LogicalOr,
    /// `??`
    NullishCoalesce,
}

/// Conditional expression: `condition ? then : else`
#[derive(Clone, Debug, PartialEq)]
pub struct TernaryConditional {
    pub id: NodeId,
    /// Condition expression
    pub condition: Box<Expression>,
    /// Expression to evaluate if `condition` is truthy
    pub true_expression: Box<Expression>,
    /// Expression to evaluate if `condition` is falsy
    pub false_expression: Box<Expression>,
}

impl Node for TernaryConditional {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Name of an object property
///
/// This can appear in 3 places:
/// - Object literal: `const o = { a: 1 };`
/// - Object pattern: `const { a } = { a: 1 };`
/// - Property access: `o.a` or `o["a"]`
#[derive(Clone, Debug, PartialEq)]
pub struct PropertyName {
    pub id: NodeId,
    /// Property name variant
    pub kind: PropertyNameKind,
}

impl Node for PropertyName {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`PropertyName`]
#[derive(Clone, Debug, PartialEq)]
pub enum PropertyNameKind {
    /// Normal key: `{ key: value }`
    Identifier(IdentifierNode),
    /// Computed key: `{ ["key"]: value }`
    Expression(Box<Expression>),
}

/// Bind identifier(s) to value(s)
///
/// A binding assigns identifiers to values. Each identifier is mapped to a
/// singular value.
///
/// ```notrust
/// // Bindings cannot be declared in any context. In this case, the const
/// // keyword uses bindings to create declarations.
/// const x = 3;
/// const { a, b } = { a: 1, b: 2 };
/// const [d, e, f] = [1, 2, 3];
/// ```
#[derive(Clone, Debug, PartialEq)]
pub struct Binding {
    pub id: NodeId,
    /// Binding variant
    pub kind: BindingKind,
}

impl Node for Binding {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`Binding`]
#[derive(Clone, Debug, PartialEq)]
pub enum BindingKind {
    /// Bind a single name to a value: `x = 3`
    Identifier(IdentifierNode),
    /// Bind multiple names to a destructed object: `{ a, b, c } = object`
    ///
    /// This is recursive, so object and array patterns can be nested within.
    Object {
        properties: Box<[ObjectPatternElement]>,
        /// `{ ...x } = object`
        ///
        /// This can only appear once, at the end of the pattern.
        rest: Option<Box<Binding>>,
    },
    /// Bind multiple names to a destructured array: `[a, b, c] = array`
    ///
    /// This is recursive, so object and array patterns can be nested within.
    Array {
        elements: Box<[ArrayPatternElement]>,
        /// `[...x] = array`
        ///
        /// This can only appear once, at the end of the pattern.
        rest: Option<Box<Binding>>,
    },
}

/// A specific bound field in a [`BindingKind::Object`]
///
/// - `const { x } = object`
/// - `const { x: x2 } = object`
/// - `const { x: x2 = 3 } = object`
#[derive(Clone, Debug, PartialEq)]
pub struct ObjectPatternElement {
    pub id: NodeId,
    /// Key extracted from the object
    pub key: PropertyName,
    /// Name to bind the value to
    pub binding: Binding,
    /// Optional default expression for properties not in the object
    pub init: Option<Expression>,
}

impl Node for ObjectPatternElement {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// One element in a [`BindingKind::Array`]
#[derive(Clone, Debug, PartialEq)]
pub struct ArrayPatternElement {
    pub id: NodeId,
    /// Array pattern element variant
    pub kind: ArrayPatternElementKind,
}

impl Node for ArrayPatternElement {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// Variants for [`ArrayPatternElement`]
#[derive(Clone, Debug, PartialEq)]
pub enum ArrayPatternElementKind {
    /// A specific bound field
    ///
    /// - `const [x] = array`
    /// - `const [x = 3] = array`
    Identifier {
        /// Name to bind the value to
        binding: Binding,
        /// Optional default expression for elements not in the array
        init: Option<Expression>,
    },
    /// Skip this field while binding
    ///
    /// `const [a,, c] = [1, 2, 3]`
    Skip,
}

/// An [`Identifier`] with a [`NodeId`]
///
/// Use this for identifiers that exist in the source code.
#[derive(Clone, Debug, PartialEq)]
pub struct IdentifierNode {
    pub id: NodeId,
    pub identifier: Identifier,
}

impl Deref for IdentifierNode {
    type Target = Identifier;

    fn deref(&self) -> &Self::Target {
        &self.identifier
    }
}

impl DerefMut for IdentifierNode {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.identifier
    }
}

impl Node for IdentifierNode {
    fn id(&self) -> NodeId {
        self.id
    }
}

/// An identifier that uniquely identifies an AST node **within that AST**
///
/// These IDs are not globally unique, just within a single AST.
///
/// # Equality
///
/// This type uses simple equality checking by default, which is important for
/// its usage as map keys. However, it can be annoying when doing test
/// assertions on constructed ASTs. In those cases, the IDs can vary widely and
/// you probably only care about checking the structure of the AST, not the
/// exact ID values. You can use [`NodeId::with_all_equal`] to temporarily
/// disable equality checks.
// Hash is safe because PartialEq is non-standard only in a very limited and
// intentional context.
#[expect(
    clippy::derived_hash_with_manual_eq,
    reason = "PartialEq impl is consistent with Hash"
)]
#[derive(Copy, Clone, Default, Eq, Hash)]
pub struct NodeId(u32);

impl NodeId {
    thread_local! {
        /// Should all node IDs be considered equal?
        ///
        /// This can be enabled temporarily with [`NodeId::with_all_equal`] to
        /// skip ID checks. This is most useful in test code assertions, where
        /// exact ID values aren't important.
        static ALWAYS_EQUAL: Cell<bool> = const { Cell::new(false) };
    }

    /// Create a new node ID
    ///
    /// Generally node IDs are created automatically by the parser, but this
    /// can be useful for constructing test data.
    pub fn new(id: u32) -> Self {
        Self(id)
    }

    /// Execute a function while overriding `NodeId`'s [`Eq`]/[`PartialEq`]
    /// implementations such that they **always return true**
    ///
    /// Use this for test assertions and other comparisons that want to ignore
    /// node ID equality. The override will be set *only* while in `f`.
    ///
    /// # Examples
    ///
    /// ```
    /// # use petitscript::ast::{Expression, NodeId};
    /// let e1 = Expression {
    ///     id: NodeId::new(0),
    ///     kind: 3.into(),
    /// };
    /// let e2 = Expression {
    ///     id: NodeId::new(1),
    ///     kind: 3.into(),
    /// };
    /// assert_ne!(e1, e2); // e1 != e2
    /// NodeId::with_all_equal(|| assert_eq!(e1, e2)); // e1 == e2
    /// ```
    pub fn with_all_equal<T>(f: impl FnOnce() -> T) -> T {
        Self::ALWAYS_EQUAL.set(true);
        let out = f();
        Self::ALWAYS_EQUAL.set(false);
        out
    }
}

impl_id!(NodeId);

impl Debug for NodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // The wrapper provides no debugging value, just clutter
        Display::fmt(self, f)
    }
}

impl Display for NodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "${}", self.0)
    }
}

impl PartialEq for NodeId {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0 || Self::ALWAYS_EQUAL.get()
    }
}

/// An AST node
///
/// Every AST node has a unique ID. These are used to map each node to some
/// adjacentally-stored metadata. Typically this is source span mappings.
pub trait Node {
    /// Get this node's ID
    fn id(&self) -> NodeId;
}

impl<T: Node> Node for Box<T> {
    fn id(&self) -> NodeId {
        (**self).id()
    }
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
            .swap_remove(&ast.root_module_id)
            .expect("Missing root module")
    }

    /// Test that functions declared with an obvious associated name get
    /// labelled with that name.
    #[test]
    fn function_label() {
        // Parsing applies annotation so we don't need to call it manually
        // Testing 4 cases here:
        // - function in `const`
        // - function in object
        // - `function` keyword
        // - function as parameter default
        // All 4 should be labelled
        let module = parse_module(
            "
            const f = () => {};
            const o = {g: () => {}};
            function h(p = () => {}) {}
            ",
        );

        // The important part of each statement is the .with_name(...)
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
            "h",
            FunctionDefinition::empty([FunctionParameter::identifier("p")
                // Init expression got labelled too!
                .with_init(FunctionDefinition::empty([]).with_name("p"))])
            .with_name("h"),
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
