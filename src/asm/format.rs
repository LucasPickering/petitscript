//! Print and parse assembly code
//!
//! # Syntax
//!
//! Line-delimited S-expressions. Each chunk starts with a header line, followed
//! by zero or more instructions.
//!
//! `;` is a line comment. Everything from there to the next newline is ignored.
//!
//! Here's an example for the program `3 + 2`:
//!
//! ```notrust
//! (Module (id Source . 0)) ; ps/math.js
//! (PushLiteral Int . 3) ; 3
//! (PushLiteral Int . 2) ; 2
//! (BinaryOperation . Add) ; 3 + 2
//! ```

use crate::{
    Program, Source,
    asm::{
        CaptureSlot, Chunk, CompiledFunction, FunctionId, Instruction,
        InstructionKind, ModuleId, ProgramId,
    },
    ast::{Ast, NodeId},
    error::Report,
    source::{SourceId, SourceTable, Span, SpanTable},
    util::Id,
};
use annotate_snippets::{AnnotationKind, Level, Snippet};
use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use serde_lexpr::{Value as SValue, parse::error::Category};
use std::{
    borrow::Cow,
    error::Error as StdError,
    fmt::{self, Display},
    mem,
    sync::Arc,
};

#[doc(hidden)]
impl Display for Program {
    /// Format a program as assembly code
    ///
    /// Assembly code is encoded via S-expressions. This is gated behind the
    /// `unstable-asm` feature because it requires additional dependencies.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // This output is both human readable AND machine parseable. It contains
        // some information that's helpful for humans but tossed by the parser
        //
        // Get an iterator of (header, chunk, comment)
        let chunks = self
            // The first entry of self.modules is always the root
            .modules
            .iter()
            .map(|(id, chunk)| {
                // Include a helpful name for each module
                let name = match id {
                    ModuleId::Source(source_id) => {
                        self.sources().get(*source_id).name()
                    }
                    ModuleId::Constructed => "root",
                };
                (ChunkHeader::Module { id: *id }, chunk, Some(name))
            })
            .chain(self.functions.values().map(|function| {
                let header = ChunkHeader::Function {
                    id: function.id,
                    name: function.name.as_deref().map(Cow::Borrowed),
                    arity: function.arity,
                    rest: function.rest,
                    captures: Cow::Borrowed(&function.captures),
                };
                (header, &function.chunk, None)
            }));

        // Print each chunk. Use S-expressions for each individual line. We
        // can't do the whole thing as one big S-expr because that disallows
        // injected comments.
        for (header, chunk, comment) in chunks {
            let header = serde_lexpr::to_string(&header).unwrap();
            write!(f, "{header}")?;
            if let Some(comment) = comment {
                write!(f, " ; {comment}")?;
            }
            writeln!(f)?;
            for instruction in &chunk.instructions {
                // In alternate mode, include the source code that generated
                // each instruction.
                let node_text = f
                    .alternate()
                    .then(|| self.node_text(instruction.source_node))
                    .flatten();
                let instruction = &instruction.kind;
                if let Some(text) = node_text {
                    // If multiple lines, put source first. Otherwise inline
                    if text.lines().count() > 1 {
                        for line in text.lines() {
                            writeln!(f, "; {line}")?;
                        }
                        writeln!(f, "{instruction}")?;
                    } else {
                        writeln!(f, "{instruction} ; {text}")?;
                    }
                } else {
                    writeln!(f, "{instruction}")?;
                }
            }
            writeln!(f)?;
        }

        Ok(())
    }
}

impl Display for InstructionKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = serde_lexpr::to_string(self).unwrap();
        write!(f, "{s}")
    }
}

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
            id: ProgramId::new(),
            functions: Arc::new(state.functions),
            modules: Arc::new(state.modules),
            ast: Arc::new(Ast {
                modules: IndexMap::new(),
                root_module_id,
                sources,
                spans: state.spans,
            }),
        })
    } else {
        Err(AssemblyError {
            error: AssemblyErrorKind::EmptyProgram,
            span: Span::new(source_id, 0, 0),
            sources,
        })
    }
}

/// Do the actual parsing
fn parse_lines(
    text: &str,
    source_id: SourceId,
) -> Result<ParseState, (AssemblyErrorKind, Span)> {
    let mut state = ParseState::default();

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

        parse_line(line)
            .and_then(|line| state.apply_line(line, span)) // Update state
            .map_err(|error| (error, span))?;
    }
    state.finish_chunk(); // Finish the final chunk

    Ok(state)
}

/// Parse a single S-expression line
fn parse_line(line: &str) -> Result<Line, AssemblyErrorKind> {
    // If the S-expression looks like a module/function header, deserialize
    // it that way. Otherwise treat it as an instruction. Have to do this
    // manually because the whole thing fails to deserialize with an untagged
    // wrapper enum.
    match line.parse::<SValue>() {
        Ok(sexpr) => {
            if let SValue::Cons(cons) = &sexpr
                && (cons.car() == &SValue::Symbol("Module".into())
                    || cons.car() == &SValue::Symbol("Function".into()))
            {
                serde_lexpr::from_value::<ChunkHeader>(&sexpr).map(Line::Header)
            } else {
                // Assume anything else is an instruction
                serde_lexpr::from_value::<InstructionKind>(&sexpr)
                    .map(Line::Instruction)
            }
        }
        // Skip empty lines
        Err(error) if error.classify() == Category::Eof => Ok(Line::Empty),
        Err(error) => Err(error.into()),
    }
    .map_err(|error| AssemblyErrorKind::Parse(error.into()))
}

/// Header line for a chunk
#[derive(Debug, Serialize, Deserialize)]
enum ChunkHeader<'a> {
    Module {
        id: ModuleId,
    },
    Function {
        id: FunctionId,
        name: Option<Cow<'a, str>>,
        arity: usize,
        rest: bool,
        captures: Cow<'a, [CaptureSlot]>,
    },
}

/// Output of parsing a line
#[derive(Debug)]
enum Line {
    /// Blank or comment-only line
    Empty,
    Header(ChunkHeader<'static>),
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
    /// Update state according to the next parsed line
    fn apply_line(
        &mut self,
        line: Line,
        span: Span,
    ) -> Result<(), AssemblyErrorKind> {
        match line {
            Line::Empty => {}
            Line::Header(header) => {
                // Header starts a new chunk
                let chunk = match header {
                    ChunkHeader::Module { id } => ChunkWrap::Module {
                        id,
                        chunk: Chunk::default(),
                    },
                    ChunkHeader::Function {
                        id,
                        name,
                        arity,
                        rest,
                        captures,
                    } => ChunkWrap::Function(CompiledFunction {
                        id,
                        name: name.map(Cow::into),
                        arity,
                        rest,
                        captures: captures.into_owned(),
                        chunk: Chunk::default(),
                    }),
                };
                // Finish the last chunk and start a new one
                self.finish_chunk();
                self.current_chunk = chunk;
            }
            Line::Instruction(instruction) => {
                let node_id = self.next_node_id.increment();
                let instruction = Instruction {
                    kind: instruction,
                    source_node: node_id,
                };
                let chunk = self.current_chunk()?;
                chunk.instructions.push(instruction);
                // Track the source span for this instruction
                self.spans.insert(node_id, span);
            }
        }
        Ok(())
    }

    /// Get the chunk currently being parsed
    fn current_chunk(&mut self) -> Result<&mut Chunk, AssemblyErrorKind> {
        match &mut self.current_chunk {
            ChunkWrap::Init => Err(AssemblyErrorKind::NoChunk),
            ChunkWrap::Function(function) => Ok(&mut function.chunk),
            ChunkWrap::Module { chunk, .. } => Ok(chunk),
        }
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
#[non_exhaustive]
pub enum AssemblyErrorKind {
    /// Program has no chunks
    #[error("empty program")]
    EmptyProgram,
    /// Instruction occurred before the first chunk header
    #[error("instruction outside chunk")]
    NoChunk,
    /// Invalid S-expression line
    #[error(transparent)]
    // Box the error to prevent leaking the serde_lexpr type
    Parse(Box<dyn StdError + Send + Sync>),
}

#[cfg(test)]
mod tests {
    use super::*;
    use pretty_assertions::assert_eq;
    use proptest::property_test;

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
        let parsed = parse_line(&string).unwrap();
        let Line::Instruction(parsed) = parsed else {
            panic!("Expected instruction but parsed {parsed:?}");
        };
        assert_eq!(instruction, parsed, "`{string}`");
    }

    // It'd be nice to have a program display<->parse round trip propterty test.
    // That requires a strategy to generate valid ASTs, which is hard.
}
