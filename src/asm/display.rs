//! Generate assembly code from compiled elements
//!
//! Assembly code is both human- and machine-readable. The comment token `;`
//! enables annotations to improve readability.

use crate::{
    Program,
    asm::{
        CaptureSlot, ChunkId, FunctionId, ImportModule, Instruction,
        InstructionKind, JumpCondition, ModuleId, Reference, Slot,
    },
    util::DisplaySlice,
};
use std::fmt::{self, Display};

impl Display for Program {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // This output is both human readable AND machine parseable. It contains
        // some information that's helpful for humans but tossed by the parser
        //
        // Get an iterator of (header, chunk)
        // TODO enforce the first chunk is the root one
        let iter = self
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
                // ; is the comment symbol
                (format!("{id} ; {name}", id = ChunkId::Module(*id)), chunk)
            })
            .chain(self.functions.values().map(|function| {
                // TODO print out captures
                let header = format!(
                    "{id} name={name} arity={arity} rest={rest} captures={captures}",
                    id = ChunkId::Function(function.id),
                    name = function.name.as_deref().unwrap_or(""),
                    arity = function.arity,
                    rest = function.rest,
                    captures = DisplaySlice(&function.captures),
                );
                (header, &function.chunk)
            }));

        // Print each chunk
        for (header, chunk) in iter {
            writeln!(f, "{header}")?;
            for instruction in &chunk.instructions {
                // In alternate mode, include the source code that generated
                // each instruction.
                let node_text = f
                    .alternate()
                    .then(|| self.node_text(instruction.source_node))
                    .flatten();
                if let Some(text) = node_text {
                    // If it's multiple lines, put it first. Otherwise inline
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

impl Display for ChunkId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ChunkId::Module(module_id) => write!(f, "#{module_id}"),
            ChunkId::Function(function_id) => write!(f, "#{function_id}"),
        }
    }
}

impl Display for ModuleId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ModuleId::Source(source_id) => write!(f, "m{source_id}"),
            ModuleId::Constructed => write!(f, "mcnstr"),
        }
    }
}

impl Display for FunctionId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "f{}", self.0)
    }
}

impl Display for Instruction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.kind)
    }
}

impl Display for InstructionKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (name, args): (&str, &[(&str, String)]) = match self {
            InstructionKind::BinaryOperation(op) => {
                ("BINARY", &[("op", op.to_string())])
            }
            InstructionKind::Call => ("CALL", &[]),
            InstructionKind::ExportDefault => ("EXPORT_DEFAULT", &[]),
            InstructionKind::ExportNamed { identifier, slot } => (
                "EXPORT_NAMED",
                &[
                    ("identifier", identifier.to_string()),
                    ("slot", slot.to_string()),
                ],
            ),
            InstructionKind::ExtendArray { spread } => {
                ("EXTEND_ARRAY", &[("spread", spread.to_string())])
            }
            InstructionKind::ExtendObject { spread } => {
                ("EXTEND_OBJECT", &[("spread", spread.to_string())])
            }
            InstructionKind::ExtendString => ("EXTEND_STRING", &[]),
            InstructionKind::Import {
                default,
                module,
                names,
            } => (
                "IMPORT",
                &[
                    ("default", default.to_string()),
                    ("module", module.to_string()),
                    ("names", DisplaySlice(names).to_string()),
                ],
            ),
            InstructionKind::Jump {
                condition,
                offset,
                pop,
            } => (
                "JUMP",
                &[
                    ("condition", condition.to_string()),
                    ("offset", offset.to_string()),
                    ("pop", pop.to_string()),
                ],
            ),
            InstructionKind::LoadLocal { module } => {
                ("LOAD_LOCAL", &[("module", module.to_string())])
            }
            InstructionKind::Pop => ("POP", &[]),
            InstructionKind::Property { optional } => {
                ("PROPERTY", &[("optional", optional.to_string())])
            }
            InstructionKind::PushArray => ("PUSH_ARRAY", &[]),
            InstructionKind::PushFunction(function_id) => {
                ("PUSH_FUNCTION", &[("id", function_id.to_string())])
            }
            InstructionKind::PushLiteral(value) => {
                ("PUSH_LITERAL", &[("literal", value.to_string())])
            }
            InstructionKind::PushObject => ("PUSH_OBJECT", &[]),
            InstructionKind::PushReference(reference) => {
                ("PUSH_REFERENCE", &[("reference", reference.to_string())])
            }
            InstructionKind::Return => ("RETURN", &[]),
            InstructionKind::UnaryOperation(op) => {
                ("UNARY", &[("op", op.to_string())])
            }
        };
        write!(f, "{name}")?;
        for (key, value) in args {
            write!(f, " {key}={value}")?;
        }
        Ok(())
    }
}

impl Display for ImportModule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ImportModule::Local(module_id) => write!(f, "{module_id}"),
            ImportModule::Native(name) => write!(f, "native_{name}"),
        }
    }
}

impl Display for JumpCondition {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self {
            JumpCondition::None => "",
            JumpCondition::Definedish => "definedish",
            JumpCondition::Falsy => "falsy",
            JumpCondition::Nullish => "nullish",
            JumpCondition::Truthy => "truthy",
        };
        write!(f, "{name}")
    }
}

impl Display for Reference {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Reference::Capture(index) => write!(f, "!{index}"),
            Reference::Global(identifier) => write!(f, "{identifier}"),
            Reference::Local(slot) => write!(f, "{slot}"),
        }
    }
}

impl Display for Slot {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // The @ is critical to distinguish slots from identifiers
        write!(f, "@{}", self.0)
    }
}

impl Display for CaptureSlot {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "-{}{}", self.frame_offset, self.slot)
    }
}
