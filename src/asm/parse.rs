//! Parse assembly code
//!
//! The parser is the inverse of the stringification code in
//! [`crate::asm::display`].
//!
//! # Syntax
//!
//! Line-delimited. Each chunk starts with a header, followed by a series of
//! instructions. The header is just the chunk ID:
//! - `#ms0` for source-based module chunks
//! - `#cnstr` for constructed module chunks
//! - `#f0` for function chunks
//!
//! Instructions consist of the instruction name in `ALL_CAPS`, followed by
//! zero or more `argument=value` pairs.
//!
//! `;` is a line comment. Everything from there to the next newline is ignored.
//! The `$n` annotations are AST node numbers.
//!
//! ```notrust
//! #ms0 ; ps/math.js main
//! PUSH value=3 ; $3
//! ```

use crate::{
    Program, Source,
    asm::{
        CaptureSlot, Chunk, CompiledFunction, FunctionId, ImportModule,
        Instruction, InstructionKind, JumpCondition, ModuleId, Reference, Slot,
    },
    ast::{BinaryOperator, Identifier, Literal, NodeId, UnaryOperator},
    error::{IdentifierError, Report},
    source::{SourceId, SourceTable, Span, SpanTable},
    util::{DisplaySlice, Id},
};
use annotate_snippets::{AnnotationKind, Level, Snippet};
use indexmap::IndexMap;
use std::{
    collections::HashMap,
    error::Error as StdError,
    fmt::{self, Display},
    mem,
    num::ParseIntError,
    str::{FromStr, ParseBoolError},
};

/// Parse an executable program from assembly code
pub fn parse(source: Source) -> Result<Program, AssemblyError> {
    let sources = SourceTable::new(source);
    let source_id = sources.root_id();
    let source = sources.get(source_id);
    let state = match parse_lines(source.text(), source_id) {
        Ok(state) => state,
        Err((error, span)) => {
            return Err(AssemblyError {
                error,
                span,
                sources,
            });
        }
    };

    // Assume the first module is the root
    if let Some((&root_module_id, _)) = state.modules.first() {
        Ok(Program {
            functions: state.functions,
            modules: state.modules,
            ast_modules: IndexMap::new(),
            root_module_id,
            sources,
            spans: state.spans,
        })
    } else {
        Err(AssemblyError {
            error: AssemblyErrorKind::EmptyProgram,
            span: Span::new(source_id, 0, 0),
            sources,
        })
    }
}

/// Error parsing PetitScript assembly code
#[derive(Debug)]
pub struct AssemblyError {
    /// What bad thing happen
    pub error: AssemblyErrorKind,
    /// Location of the offending code
    pub span: Span,
    /// Source table
    ///
    /// Really it's just a single source, but [`Program`] uses a table so we
    /// do too.
    pub(crate) sources: SourceTable,
}

impl Report for AssemblyError {
    fn report(&self) -> Vec<annotate_snippets::Group<'_>> {
        let span = self.span;
        let source = self.sources.get(span.source_id);
        let group = Level::ERROR.primary_title(self.error.to_string()).element(
            Snippet::source(source.text())
                .path(source.name())
                .annotation(AnnotationKind::Primary.span(
                    (span.start_offset as usize)..(span.end_offset as usize),
                )),
        );
        vec![group]
    }
}

// ===============
// Manual impls are needed here to flatten the error stack
// ===============
impl Display for AssemblyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.error.fmt(f)
    }
}

impl StdError for AssemblyError {
    fn source(&self) -> Option<&(dyn StdError + 'static)> {
        self.error.source()
    }
}

/// Error parsing PetitScript assembly code
#[derive(Debug, thiserror::Error)]
pub enum AssemblyErrorKind {
    /// Field specified twice in the same field set
    #[error("field `{field}` specified twice")]
    DuplicateField { field: String },
    /// Program has no chunks
    #[error("empty program")]
    EmptyProgram,
    /// Chunk header didn't start with `#m` or `#f`
    #[error("invalid chunk header `{header}`; must start with #m or #f")]
    InvalidChunkHeader { header: String },
    /// Field wasn't in `key=value` form
    #[error("invalid field `{name}`; must be in form key=value")]
    InvalidField { name: String },
    /// Error parsing an field value to its type
    #[error(transparent)]
    InvalidFieldValue(Box<dyn StdError + Send + Sync + 'static>),
    /// Field set missing a required field
    #[error("missing field `{field}`")]
    MissingField { field: String },
    /// Instruction occurred before the first chunk header
    #[error("instruction outside chunk")]
    NoChunk,
    /// Instruction `NAME` didn't match any known ones
    #[error("unknown instruction `{name}`")]
    UnknownInstruction { name: String },
    /// Instruction/chunk header given unexpected field(s)
    #[error("unknown fields {}", DisplaySlice(names))]
    UnknownFields { names: Vec<String> },
}

impl From<IdentifierError> for AssemblyErrorKind {
    fn from(error: IdentifierError) -> Self {
        Self::InvalidFieldValue(error.into())
    }
}

impl From<ParseBoolError> for AssemblyErrorKind {
    fn from(error: ParseBoolError) -> Self {
        Self::InvalidFieldValue(error.into())
    }
}

impl From<ParseIntError> for AssemblyErrorKind {
    fn from(error: ParseIntError) -> Self {
        Self::InvalidFieldValue(error.into())
    }
}

impl From<String> for AssemblyErrorKind {
    fn from(error: String) -> Self {
        Self::InvalidFieldValue(error.into())
    }
}

enum Line {
    Empty,
    ModuleHeader(ModuleId),
    FunctionHeader {
        id: FunctionId,
        name: Option<Box<str>>,
        arity: usize,
        rest: bool,
        captures: Vec<CaptureSlot>,
    },
    Instruction(InstructionKind),
}

#[derive(Default)]
struct ParseState {
    current_chunk: ChunkWrap,
    functions: IndexMap<FunctionId, CompiledFunction>,
    modules: IndexMap<ModuleId, Chunk>,
    next_node_id: NodeId,
    /// Each instruction gets a node ID, each ID maps to a span
    spans: SpanTable,
}

impl ParseState {
    /// Get the chunk currently being parsed
    fn current_chunk(&mut self) -> Option<&mut Chunk> {
        match &mut self.current_chunk {
            ChunkWrap::Init => None,
            ChunkWrap::Function(function) => Some(&mut function.chunk),
            ChunkWrap::Module { chunk, .. } => Some(chunk),
        }
    }

    /// Finalize the current chunk and start a new one
    fn start_chunk(&mut self, chunk: ChunkWrap) {
        self.finish_chunk();
        self.current_chunk = chunk;
    }

    /// Finalize the current chunk
    fn finish_chunk(&mut self) {
        let finished = mem::take(&mut self.current_chunk);
        match finished {
            ChunkWrap::Init => {}
            ChunkWrap::Function(function) => {
                self.functions.insert(function.id, function);
            }
            ChunkWrap::Module { id, chunk } => {
                self.modules.insert(id, chunk);
            }
        }
    }
}

/// Two types of chunks that can appear in asm
#[derive(Default)]
enum ChunkWrap {
    #[default]
    Init,
    Function(CompiledFunction),
    Module {
        id: ModuleId,
        chunk: Chunk,
    },
}

/// Do the actual parsing
fn parse_lines(
    text: &str,
    source_id: SourceId,
) -> Result<ParseState, (AssemblyErrorKind, Span)> {
    let mut state = ParseState::default();
    let mut token_buffer = Vec::with_capacity(16);

    for line in text.lines() {
        // Calculate offset on a per-line basis. This pointer math is safe:
        // - line is always a sub-string of the original text
        // - we're never actually dereferencing the pointer
        // Worst case scenario, we report the wrong span.
        // Cast is safe because the string will never be more than 4GB long.
        let start_offset =
            (line.as_ptr() as usize - text.as_ptr() as usize) as u32;
        let span = Span {
            // Each span is always the full line, because each instruction is
            // a single line. This will include comments which is kinda dumb,
            // but it's easy
            source_id,
            start_offset,
            end_offset: start_offset + (line.len() as u32),
        };

        tokenize(line, &mut token_buffer);
        let line = parse_line(&token_buffer).map_err(|error| (error, span))?;

        match line {
            Line::Empty => {}

            // Header starts a new chunk
            Line::ModuleHeader(id) => {
                state.start_chunk(ChunkWrap::Module {
                    id,
                    chunk: Chunk::default(),
                });
            }
            Line::FunctionHeader {
                id,
                name,
                arity,
                rest,
                captures,
            } => {
                state.start_chunk(ChunkWrap::Function(CompiledFunction {
                    id,
                    name,
                    arity,
                    rest,
                    captures,
                    chunk: Chunk::default(),
                }));
            }

            // Instruction continues the existing chunk
            Line::Instruction(instruction) => {
                let node_id = state.next_node_id.increment();
                let instruction = Instruction {
                    kind: instruction,
                    source_node: node_id,
                };
                let chunk = state
                    .current_chunk()
                    .ok_or_else(|| (AssemblyErrorKind::NoChunk, span))?;
                chunk.instructions.push(instruction);
                // Track the source span for this instruction
                state.spans.insert(node_id, span);
            }
        }
    }
    state.finish_chunk(); // Finish the final chunk

    Ok(state)
}

/// Split a line into tokens, stripping whitespace and comments
///
/// This reuses the same buffer to save allocations.
fn tokenize<'a>(line: &'a str, buffer: &mut Vec<&'a str>) {
    /// State to track whether we're in a string literal
    enum LitState {
        /// Not in a string literal
        None,
        /// In a string literal
        Literal,
        /// In a string literal and the next character is escaped
        Escape,
    }

    buffer.clear();
    let mut current_token_start = 0;
    let mut push_token = |end| {
        let token = &line[current_token_start..end];
        if !token.is_empty() {
            buffer.push(token);
        }
        // Next token starts AFTER the char that broke this token
        current_token_start = end + 1;
    };

    let mut lit_state = LitState::None;

    // Extend the current token until hitting whitespace
    for (i, c) in line.char_indices() {
        // Starting/ending a string literal does NOT start a new token on its
        // own; could be an extension of a key=value token
        lit_state = match (lit_state, c) {
            (LitState::None, '"') => LitState::Literal,
            (LitState::None, _) => LitState::None,

            // Close the literal
            (LitState::Literal, '"') => LitState::None,
            // Escape the next char. We *don't* drop the \, because the
            // string literal parser will need it to see newlines
            (LitState::Literal, '\\') => LitState::Escape,
            // Continue the literal
            (LitState::Literal, _) => LitState::Literal,

            // Tokenize allows any char to be escaped. Parse will reject some
            (LitState::Escape, _) => LitState::Literal,
        };

        // Token can never end while in a literal
        if matches!(lit_state, LitState::None) {
            if c.is_whitespace() {
                push_token(i);
            } else if c == ';' {
                // Once a comment starts, the line is done
                push_token(i);
                return;
            }
        }
    }
    push_token(line.len()); // Push the dangler
}

/// Parse a single line
fn parse_line(tokens: &[&str]) -> Result<Line, AssemblyErrorKind> {
    let line = match tokens {
        [] => Line::Empty,
        [chunk_id, args @ ..] if chunk_id.starts_with('#') => {
            let id = &chunk_id[1..];
            match &id[..1] {
                "m" => {
                    let module_id = parse_module_id(id)?;
                    let [] = parse_fields(args, [])?; // Fields must be empty
                    Line::ModuleHeader(module_id)
                }
                "f" => {
                    let id = parse_function_id(id)?;
                    let [name, arity, rest, captures] = parse_fields(
                        args,
                        ["name", "arity", "rest", "captures"],
                    )?;
                    Line::FunctionHeader {
                        id,
                        name: if name.is_empty() {
                            None
                        } else {
                            Some(name.into())
                        },
                        arity: arity.parse()?,
                        rest: rest.parse()?,
                        captures: parse_list(captures, parse_capture_slot)?
                            .into(),
                    }
                }
                _ => {
                    return Err(AssemblyErrorKind::InvalidChunkHeader {
                        header: id.into(),
                    });
                }
            }
        }
        [name, args @ ..] => {
            let instruction = parse_instruction(name, args)?;
            Line::Instruction(instruction)
        }
    };
    Ok(line)
}

fn parse_instruction(
    name: &str,
    args: &[&str],
) -> Result<InstructionKind, AssemblyErrorKind> {
    let instruction = match name {
        "BINARY" => {
            let [op] = parse_fields(args, ["op"])?;
            InstructionKind::BinaryOperation(parse_binary_operator(op)?)
        }
        "CALL" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::Call
        }
        "EXPORT_DEFAULT" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::ExportDefault
        }
        "EXPORT_NAMED" => {
            let [identifier, slot] =
                parse_fields(args, ["identifier", "slot"])?;
            InstructionKind::ExportNamed {
                identifier: identifier.parse()?,
                slot: parse_slot(slot)?,
            }
        }
        "EXTEND_ARRAY" => {
            let [spread] = parse_fields(args, ["spread"])?;
            InstructionKind::ExtendArray {
                spread: spread.parse()?,
            }
        }
        "EXTEND_OBJECT" => {
            let [spread] = parse_fields(args, ["spread"])?;
            InstructionKind::ExtendObject {
                spread: spread.parse()?,
            }
        }
        "EXTEND_STRING" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::ExtendString
        }
        "IMPORT" => {
            let [default, module, names] =
                parse_fields(args, ["default", "module", "names"])?;
            InstructionKind::Import {
                default: default.parse()?,
                module: parse_import_module(module)?,
                names: parse_list(names, Identifier::from_str)?,
            }
        }
        "JUMP" => {
            let [condition, offset, pop] =
                parse_fields(args, ["condition", "offset", "pop"])?;
            InstructionKind::Jump {
                condition: parse_jump_condition(condition)?,
                offset: offset.parse()?,
                pop: pop.parse()?,
            }
        }
        "LOAD_LOCAL" => {
            let [module] = parse_fields(args, ["module"])?;
            InstructionKind::LoadLocal {
                module: parse_module_id(module)?,
            }
        }
        "POP" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::Pop
        }
        "PROPERTY" => {
            let [optional] = parse_fields(args, ["optional"])?;
            InstructionKind::Property {
                optional: optional.parse()?,
            }
        }
        "PUSH_ARRAY" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::PushArray
        }
        "PUSH_FUNCTION" => {
            let [id] = parse_fields(args, ["id"])?;
            InstructionKind::PushFunction(parse_function_id(id)?)
        }
        "PUSH_LITERAL" => {
            let [literal] = parse_fields(args, ["literal"])?;
            InstructionKind::PushLiteral(parse_literal(literal)?)
        }
        "PUSH_OBJECT" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::PushObject
        }
        "PUSH_REFERENCE" => {
            let [reference] = parse_fields(args, ["reference"])?;
            InstructionKind::PushReference(parse_reference(reference)?)
        }
        "RETURN" => {
            let [] = parse_fields(args, [])?;
            InstructionKind::Return
        }
        "UNARY" => {
            let [op] = parse_fields(args, ["op"])?;
            InstructionKind::UnaryOperation(parse_unary_operator(op)?)
        }
        _ => {
            return Err(AssemblyErrorKind::UnknownInstruction {
                name: name.into(),
            });
        }
    };
    Ok(instruction)
}

/// Parse a set of `key=value` fields
///
/// Expects exactly one of each `keys`. Fields can be in any order
fn parse_fields<'a, const N: usize>(
    tokens: &[&'a str],
    keys: [&str; N],
) -> Result<[&'a str; N], AssemblyErrorKind> {
    // Each token should be a key=value pair
    let mut map = HashMap::new();
    for token in tokens {
        let (key, value) = token.split_once('=').ok_or_else(|| {
            AssemblyErrorKind::InvalidField {
                name: (*token).into(),
            }
        })?;
        if map.insert(key, value).is_some() {
            return Err(AssemblyErrorKind::DuplicateField {
                field: key.into(),
            });
        }
    }
    let values = keys
        .into_iter()
        .map(|key| {
            map.remove(key)
                .ok_or_else(|| AssemblyErrorKind::MissingField {
                    field: key.into(),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;

    // Any dangling fields are bad!
    if map.is_empty() {
        // Map above ensures the length of values is N
        // unstable: array::try_map https://github.com/rust-lang/rust/issues/79711
        Ok(values.try_into().unwrap())
    } else {
        Err(AssemblyErrorKind::UnknownFields {
            names: map.into_keys().map(String::from).collect(),
        })
    }
}

// Use free functions instead of FromStr impls so this parsing doesn't leak
// outside this module

fn parse_unary_operator(s: &str) -> Result<UnaryOperator, String> {
    match s {
        "!" => Ok(UnaryOperator::BooleanNot),
        "+" => Ok(UnaryOperator::Plus),
        "-" => Ok(UnaryOperator::Minus),
        "typeof" => Ok(UnaryOperator::Typeof),
        _ => Err(format!("invalid unary operator `{s}`")),
    }
}

fn parse_binary_operator(s: &str) -> Result<BinaryOperator, String> {
    match s {
        "+" => Ok(BinaryOperator::Add),
        "-" => Ok(BinaryOperator::Sub),
        "*" => Ok(BinaryOperator::Mul),
        "/" => Ok(BinaryOperator::Div),
        "%" => Ok(BinaryOperator::Mod),
        //
        "===" => Ok(BinaryOperator::Equal),
        "!==" => Ok(BinaryOperator::NotEqual),
        //
        "<" => Ok(BinaryOperator::LessThan),
        ">" => Ok(BinaryOperator::GreaterThan),
        "<=" => Ok(BinaryOperator::LessThanEqual),
        ">=" => Ok(BinaryOperator::GreaterThanEqual),
        //
        _ => Err(format!("invalid binary operator `{s}`")),
    }
}

fn parse_function_id(s: &str) -> Result<FunctionId, String> {
    s.strip_prefix('f')
        .and_then(|s| {
            let index = s.parse().ok()?;
            Some(FunctionId(index))
        })
        .ok_or_else(|| format!("invalid function ID `{s}`"))
}

fn parse_jump_condition(s: &str) -> Result<JumpCondition, String> {
    match s {
        "" => Ok(JumpCondition::None),
        "definedish" => Ok(JumpCondition::Definedish),
        "falsy" => Ok(JumpCondition::Falsy),
        "nullish" => Ok(JumpCondition::Nullish),
        "truthy" => Ok(JumpCondition::Truthy),
        _ => Err(format!("invalid jump condition `{s}`")),
    }
}

fn parse_literal(s: &str) -> Result<Literal, String> {
    if s == "null" {
        Ok(Literal::Null)
    } else if s == "undefined" {
        Ok(Literal::Undefined)
    } else if let Ok(b) = s.parse::<bool>() {
        Ok(Literal::Boolean(b))
    } else if let Ok(i) = s.parse::<i64>() {
        Ok(Literal::Int(i))
    } else if let Ok(f) = s.parse::<f64>() {
        Ok(Literal::Float(f))
    } else if let Ok(s) = parse_string_literal(s) {
        Ok(Literal::String(s))
    } else {
        Err(format!("invalid literal `{s}`"))
    }
}

/// Parse a `"string literal"`
fn parse_string_literal(s: &str) -> Result<Box<str>, ()> {
    // The string has to be a standalone token at this point, so we don't have
    // to actually walk down it. Just check that it starts/ends with quotes
    let s = s.strip_circumfix('"', '"').ok_or(())?;

    // Unescape. This is slow but who cares it's a shitty parser
    Ok(s.replace(r"\\", r"\")
        .replace(r#"\""#, r#"""#)
        .replace(r"\n", "\n")
        .into())
}

fn parse_import_module(s: &str) -> Result<ImportModule, String> {
    if s.starts_with('m') {
        parse_module_id(s).map(ImportModule::Local)
    } else if let Some(name) = s.strip_prefix("native_") {
        name.parse()
            .map(ImportModule::Native)
            .map_err(|error| error.to_string())
    } else {
        Err(format!("invalid module specifier `{s}`"))
    }
}

fn parse_module_id(s: &str) -> Result<ModuleId, String> {
    // Two forms:
    // - mcnstr
    // - ms0
    s.strip_prefix('m')
        .and_then(|s| {
            if s == "cnstr" {
                Some(ModuleId::Constructed)
            } else if let Some(s) = s.strip_prefix('s')
                && let Ok(source_id) = s.parse::<u16>()
            {
                Some(ModuleId::Source(SourceId::new(source_id)))
            } else {
                None
            }
        })
        .ok_or_else(|| format!("invalid module ID `{s}`"))
}

fn parse_reference(s: &str) -> Result<Reference, String> {
    let result = if s.starts_with('@') {
        parse_slot(s).map(Reference::Local)
    } else if s.starts_with('!') {
        s.trim_prefix('!')
            .parse::<usize>()
            .map(Reference::Capture)
            .map_err(|e| e.to_string())
    } else {
        // It's an identifier
        s.parse::<Identifier>()
            .map(Reference::Global)
            .map_err(|e| e.to_string())
    };

    result.map_err(|error| format!("invalid reference `{s}`: {error}"))
}

fn parse_slot(s: &str) -> Result<Slot, String> {
    s.strip_prefix('@')
        .and_then(|s| {
            let index = s.parse().ok()?;
            Some(Slot(index))
        })
        .ok_or_else(|| format!("invalid slot `{s}`"))
}

fn parse_capture_slot(s: &str) -> Result<CaptureSlot, String> {
    s.split_once('@')
        .and_then(|(frame_offset, slot)| {
            // Frame offset must be negative, because captures go backward
            let frame_offset = frame_offset.parse::<isize>().ok()?;
            if frame_offset >= 0 {
                return None;
            }
            let frame_offset = -frame_offset as usize;

            let slot = slot.parse::<usize>().ok()?;
            Some(CaptureSlot {
                frame_offset,
                slot: Slot(slot),
            })
        })
        .ok_or_else(|| format!("invalid capture slot `{s}`"))
}

/// Parse a list in the format `[a,b,c]`
///
/// Requires that the elements do not contain commas!
fn parse_list<T, E: ToString>(
    s: &str,
    parser: impl Fn(&str) -> Result<T, E>,
) -> Result<Box<[T]>, String> {
    s.strip_circumfix('[', ']')
        .ok_or_else(|| "missing []".to_owned())
        .and_then(|s| {
            // "".split(",") is [""], which SUCKS
            if s.is_empty() {
                Ok(Box::new([]) as Box<[T]>)
            } else {
                s.split(',')
                    .map(parser)
                    .collect::<Result<Box<[_]>, E>>()
                    .map_err(|error| error.to_string())
            }
        })
        .map_err(|error| format!("invalid list `{s}`: {error}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Program;
    use pretty_assertions::assert_eq;
    use proptest::property_test;
    use test_case::test_case;

    fn instruction(kind: InstructionKind, node_id: u32) -> Instruction {
        Instruction {
            kind,
            source_node: NodeId::new(node_id),
        }
    }

    /// Parse an assembly program
    #[test_case(
        r#"
#mcnstr ; main
; bare comment
PUSH_LITERAL literal="i have a; semicolon" ; comment
POP
        "#,
        vec![
            instruction(
                InstructionKind::PushLiteral(Literal::String(
                    "i have a; semicolon".into(),
                )),
                0,
            ),
            instruction(InstructionKind::Pop, 1),
        ];
        "comments"
    )]
    #[test_case(
        r#"
#mcnstr
PUSH_LITERAL literal="\"\n\\"
POP
        "#,
        vec![
            instruction(
                InstructionKind::PushLiteral(Literal::String("\"\n\\".into())),
                0,
            ),
            instruction(InstructionKind::Pop, 1),
        ];
        "string escape"
    )]
    fn parse_program(source: &str, expected: Vec<Instruction>) {
        let parsed = Program::parse_asm(source).unwrap();
        // ASTs won't match, so don't compare the full program
        // Node IDs are compared to make sure they're assigned correctly
        let expected_modules: IndexMap<_, _> = IndexMap::from_iter([(
            ModuleId::Constructed,
            Chunk {
                instructions: expected,
            },
        )]);
        assert_eq!(parsed.modules, expected_modules);
        assert_eq!(parsed.functions, IndexMap::new());
    }

    /// Parse invalid programs
    #[test_case("", "empty program"; "empty")]
    #[test_case(
        "
#mcnstr
PUSH_WITERAL literal=0
        ",
        "unknown instruction `PUSH_WITERAL`"; "unknown instruction"
    )]
    #[test_case(
        "
#mcnstr
PUSH_LITERAL
        ",
        "missing field `literal`"; "missing argument"
    )]
    #[test_case(
        "
#mcnstr
PUSH_LITERAL literal=0 witeral=0
        ",
        "unknown fields [witeral]"; "unknown argument"
    )]
    fn parse_program_error(source: &str, expected_error: &str) {
        let error = Program::parse_asm(source).unwrap_err();
        assert_eq!(error.to_string(), expected_error);
    }

    /// Test the tokenizer
    #[test_case("#mcnstr ; i am ignored", &["#mcnstr"]; "comments")]
    #[test_case(" \t #mcnstr \t ", &["#mcnstr"]; "whitespace")]
    #[test_case(
        r#"PUSH_LITERAL literal=";\\\"\n"; comment "#,
        &["PUSH_LITERAL", r#"literal=";\\\"\n""#]; "string literal"
    )]
    fn tokenize_success(line: &str, expected: &[&str]) {
        let mut buffer = vec![];
        tokenize(line, &mut buffer);
        assert_eq!(buffer, expected);
    }

    /// Property test for instruction parsing
    ///
    /// Starting with an instruction, display > parse and compare to the
    /// original.
    ///
    /// This test is simple because any given instruction is guaranteed to be
    /// valid. Testing full programs is harder because invalid programs can be
    /// built from valid parts.
    #[property_test]
    fn parse_instruction_prop(instruction: InstructionKind) {
        let string = instruction.to_string();

        // There isn't a procedure specifically for parsing instructions because
        // there's no need for it outside this test (yet)
        let mut tokens = Vec::new();
        tokenize(&string, &mut tokens);
        let parsed = parse_instruction(tokens[0], &tokens[1..]).unwrap();

        assert_eq!(instruction, parsed);
    }

    // TODO write a PROGRAM display/parse round trip proptest. Requires an AST
    // generator. Compiling from an AST to asm is easier than generating valid
    // asm
}
