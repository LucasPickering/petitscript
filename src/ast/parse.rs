//! Parse some source code to the PetitScript AST
//!
//! This uses [oxc_parser] for the actual parsing, then converts from [oxc_ast]
//! to the simplified PetitScript AST. Simplifying the AST here makes the
//! evaluation engine much simpler and provides errors for invalid syntax
//! up front.

mod transform;

use crate::{
    Source,
    ast::{Ast, Module, NodeId},
    error::{ParseError, ParseErrorKind, ParseErrors},
    source::{SourceId, SourceTable, Span, SpanTable},
    util::Id,
};
use indexmap::IndexMap;
use oxc_allocator::Allocator;
use oxc_diagnostics::OxcDiagnostic;
use oxc_parser::{Parser, ParserReturn};
use oxc_span::SourceType;
use std::{borrow::Cow, str::FromStr};

/// Parse source code into an Abstract Syntax Tree
///
/// Collect all imported sources along the way as well, inserting them into the
/// source table. The returned AST *will* be annotated.
pub fn parse(source: Source) -> Result<Ast, ParseErrors> {
    let mut context = ParseContext::new(source);
    // Parse the root
    // TODO detect import cycles here
    let root_module = parse_module(&mut context);
    let root_module_id = context.sources.root_id().into();
    let mut modules = IndexMap::from_iter([(root_module_id, root_module)]);
    // Keep parsing imported modules until there's nothing left to parse
    while let Some(source_id) = context.unparsed_modules.pop() {
        context.current_source_id = source_id;
        let module = parse_module(&mut context);
        modules.insert(source_id.into(), module);
    }

    // If any errors occurred, the returned module is invalid
    let context = context.check_errors()?;
    Ok(Ast {
        modules,
        root_module_id,
        sources: context.sources,
        spans: context.spans,
        _private: (),
    })
}

/// Helper for parsing a single module
///
/// This is called recursively within a parse tree, once per PS module. Each
/// module corresponds to a single source, so this will add a new source to the
/// given source table.
fn parse_module(context: &mut ParseContext) -> Module {
    let source = context.current_source();
    let source_code = source.text_arc();

    // Parse via oxc
    let source_type = source
        .path()
        .and_then(|path| SourceType::from_path(path).ok())
        .unwrap_or(SourceType::mjs());
    let allocator = Allocator::default();
    let ParserReturn {
        program,
        diagnostics,
        // Don't need to check fatal_error because we fail if there are any
        // diagnostics in the list
        ..
    } = Parser::new(&allocator, &source_code, source_type).parse();

    // Check for errors
    if !diagnostics.is_empty() {
        context.errors.extend(
            diagnostics
                .into_iter()
                .map(|diagnostic| context.map_oxc_diagnostic(diagnostic))
                .collect::<Vec<_>>(), // Collect to detach lifetimes
        );
        // We can continue with transformation even if parsing wasn't 100%
        // successful. We'll collect as many errors as possible.
    }

    // Transform to a PS AST
    transform::transform_module(context, program)
}

/// Context object to be passed around to every transformation. Each parsed
/// source gets a new context, but the mutable references are passed between
/// contexts.
struct ParseContext {
    /// The source of the module currently being parsed
    current_source_id: SourceId,
    /// Collected errors
    ///
    /// The parser collects errors as it goes. It parses as much of the program
    /// as possible before returning and can return an incomplete AST. If there
    /// are any errors in this list after the parse is done, then the parsing
    /// failed and the AST should *not* be used.
    errors: Vec<ParseError>,
    /// Next node ID to hand out
    ///
    /// Each AST node gets a unique ID. Every time we generate a new node, we
    /// assign it this ID then increment this count. This is a mutable
    /// reference so we can share it between contexts of different sources,
    /// allowing node IDs to be unique across the entire AST.
    next_node_id: NodeId,
    /// All sources that have been reached so far in the parse
    sources: SourceTable,
    /// A map of each transformed node's source span. This will contain an
    /// entry for every node ID that's been handed out.
    spans: SpanTable,
    /// FILO queue of imported local modules that have yet to be parsed
    ///
    /// Imports push onto this queue and the root parse operation pops off
    /// until the queue is empty. This does *not* include the module currently
    /// being parsed.
    unparsed_modules: Vec<SourceId>,
}

impl ParseContext {
    fn new(root_source: Source) -> Self {
        let sources = SourceTable::new(root_source);
        let spans = SpanTable::default();
        Self {
            current_source_id: sources.root_id(),
            errors: vec![],
            next_node_id: NodeId::INITIAL,
            sources,
            spans,
            unparsed_modules: vec![],
        }
    }

    /// Current source being parsed
    fn current_source(&self) -> &Source {
        self.sources.get(self.current_source_id)
    }

    /// Insert a new source into the table and mark it to be parsed later
    fn insert_source(&mut self, source: Source) -> SourceId {
        let id = self.sources.insert(source);
        self.unparsed_modules.push(id);
        id
    }

    /// Check if any errors occurred during parsing
    ///
    /// If there are errors, pack them into a [`ParseErrors`]. If not, return
    /// `self` unmodified.
    fn check_errors(self) -> Result<Self, ParseErrors> {
        if self.errors.is_empty() {
            Ok(self)
        } else {
            Err(ParseErrors {
                errors: self.errors,
                // Store the entire source table. We pack all parse errors
                // together, so we need access to all sources during error
                // rendering.
                sources: self.sources.clone(),
            })
        }
    }

    /// Map an [`oxc_span::Span`] to a PetitScript [`Span`]
    fn map_span(&self, span: oxc_span::Span) -> Span {
        Span {
            source_id: self.current_source_id,
            start_offset: span.start,
            end_offset: span.end,
        }
    }

    /// Map a parse error from oxc to our parse type
    ///
    /// Oxc's errors are defined in the [oxc_diagnostics] crate.
    fn map_oxc_diagnostic(&self, diagnostic: OxcDiagnostic) -> ParseError {
        // Map the oxc diagnostic to our error type
        let diagnostic = diagnostic.inner_owned();
        // Theoretically oxc can have multiple labels for errors, but I didn't
        // see it so I don't feel like handling it. Maybe I'll look into it
        // later, but for now just grab the span of the first one.
        let span = self.map_span(diagnostic.labels[0].span());
        let error = ParseErrorKind::Parse {
            message: diagnostic.message.into_owned(),
            help: diagnostic.help.map(Cow::into_owned),
            note: diagnostic.note.map(Cow::into_owned),
        };
        ParseError {
            error,
            span: Some(span),
        }
    }
}

impl FromStr for Module {
    type Err = ParseErrors;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let mut context = ParseContext::new(s.into());
        // Parse just the root module. If it imports stuff, we'll ignore them
        let module = parse_module(&mut context);
        context.check_errors()?;
        Ok(module)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        assert_matches,
        ast::{Block, IntoExpression, Literal, NodeId},
        error::Unsupported,
        util::ResultExt,
    };
    use test_case::test_case;

    /// Parse single expressions
    #[test_case("3", Literal::Int(3); "literal integer")]
    #[test_case(&i64::MAX.to_string(), Literal::Int(i64::MAX); "literal integer max")]
    #[test_case("3.1", Literal::Float(3.1); "literal float")]
    #[test_case("3.", Literal::Float(3.0); "literal float whole")]
    // It's an integer but doesn't fit in an i64 (conversion is lossy)
    #[test_case(
        &(i64::MAX as f64 + 1.0).to_string(),
        Literal::Float(9_223_372_036_854_776_000.0);
        "literal float out-of-range"
    )]
    #[test_case("3e3", Literal::Float(3000.0); "literal float science")]
    #[test_case(r"'test\ntest'", "test\ntest"; "literal string newline")]
    #[test_case(
        // \ before a literal newline escapes the newline, allowing for wrapping
        "'test \\\n test'", "test  test"; "literal string escape newline"
    )]
    fn parse_expression(source: &str, expected: impl IntoExpression) {
        // The parser treats bare strings as directives so they get dropped.
        // Put it in a block to treat it as an expression.
        let expected = Module::new([Block::new([expected.into_expr()])]);
        let actual = parse(format!("{{ {source}; }}").into()).unwrap_display();
        NodeId::with_all_equal(|| assert_eq!(actual.root(), &expected));
    }

    /// If multiple AST nodes cannot be transformed, we should get errors for
    /// all of them
    #[test]
    fn multiple_errors() {
        let source = "
            let x = 3;
            var y = 4;
            async function f() {
                // This does *not* produce an error; it stops at the async fn
                let x = 3;
            }
        ";
        let errors = parse(source.into()).unwrap_err();
        let source_id = errors.sources.root_id();
        // There should be 3 errors
        let (span_let, span_var, span_async) = assert_matches!(
            errors.errors.as_slice(),
            [
                ParseError {
                    error: ParseErrorKind::Unsupported(Unsupported::Mutation),
                    span: Some(span_let),
                },
                ParseError {
                    error: ParseErrorKind::Unsupported(Unsupported::Mutation),
                    span: Some(span_var),
                },
                ParseError {
                    error: ParseErrorKind::Unsupported(Unsupported::Async),
                    span: Some(span_async),
                },
            ]
            => (*span_let, *span_var, *span_async)
        );
        // Spans are where we expect them to be
        assert_eq!(span_let, Span::new(source_id, 13, 23));
        assert_eq!(span_var, Span::new(source_id, 36, 46));
        assert_eq!(span_async, Span::new(source_id, 59, 198));
    }
}
