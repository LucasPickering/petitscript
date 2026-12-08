//! Stack machine interpreter
//!
//! This is loosely modeled on the [bytecode virtual machine from Crafting
//! Interpreters](https://craftinginterpreters.com/a-bytecode-virtual-machine.html).
//! Rather than representing instructions as encoded bytes, this uses the
//! [`Instruction`] enum.

use crate::{
    Exports, Program, Value, World,
    asm::{
        ChunkId, CompiledFunction, Instruction, InstructionKind, JumpCondition,
        ModuleId, Reference, Slot,
    },
    ast::{BinaryOperator, Identifier, Literal, NodeId},
    error::{RuntimeError, RuntimeErrorKind, StackTrace, StackTraceFrame},
    value::{Array, Function, Number, Object, function::FunctionInner},
};
use std::{
    collections::{HashMap, VecDeque},
    iter,
    vec::Drain,
};

/// A stack-based virtual machine for executing a compiled PetitScript module
#[derive(Debug)]
pub struct VirtualMachine {
    /// Mutable VM state
    state: VirtualMachineState,
    /// Immutable program and app data
    world: World,
}

impl VirtualMachine {
    /// Spawn a new virtual machine that can execute the given program
    pub(crate) fn new(world: World) -> Self {
        Self {
            state: VirtualMachineState::new(world.program.root_module_id()),
            world,
        }
    }

    /// Execute the given world's program to completion
    ///
    /// Return the exports from the root module.
    pub(crate) fn run(world: World) -> Result<Exports, RuntimeError> {
        let mut vm = VirtualMachine::new(world);
        vm.execute_all()?;
        let exports = vm
            .state
            .exports
            .remove(&vm.world.program.root_module_id())
            .expect("Missing root module");
        Ok(exports)
    }

    /// Execute to termination
    ///
    /// If the VM has already terminated, do nothing.
    pub fn execute_all(&mut self) -> Result<(), RuntimeError> {
        self.state.execute_all(&self.world)
    }

    /// Execute the next instruction
    ///
    /// If the VM has already terminated, do nothing.
    #[cfg(feature = "unstable-debug")]
    pub fn execute_next(&mut self) -> Result<(), RuntimeError> {
        self.state.execute_next(&self.world)
    }

    /// Build a stack trace to the current program location
    #[cfg(feature = "unstable-debug")]
    pub fn stack_trace(&self) -> StackTrace {
        self.state.stack_trace(&self.world)
    }

    /// Has the VM stopped running?
    ///
    /// This could be caused by hitting the end of the program or hitting an
    /// error. Once this is `true`, subsequent executions will do nothing.
    #[cfg(feature = "unstable-debug")]
    pub fn is_terminated(&self) -> bool {
        self.state.is_terminated()
    }
}

/// The mutable part of [`VirtualMachine`]
///
/// This has to be separated out to detach the lifetime of the `World` from the
/// mutable state. This would be unnecessary with partial method borrows.
#[derive(Debug)]
struct VirtualMachineState {
    /// Function/module call stack
    ///
    /// Modules are treated the same as functions. Their root module code runs
    /// in an isolated stack frame. Unlike the C stack model, this call stack
    /// is stored independently from the value stack. Because this runs in an
    /// interpreter rather than natively, we can separate the two to keep the
    /// types distinct.
    ///
    /// # Invariants
    ///
    /// - Always contains at least one *module* frame while the program is
    ///   running. The bottom frame is always the root module. Once the stack
    ///   is empty, the program terminates.
    call_stack: Vec<StackFrame>,
    /// Exported values for each module
    ///
    /// The final result of a script execution will be the exports for the
    /// root module. This is also used to *import* from submodules.
    ///
    /// # Invariants
    ///
    /// - Always contains the key [`ModuleId::ROOT`]
    /// - Contains every module that is in, or has been in, `self.chunk_stack`
    exports: HashMap<ModuleId, Exports>,
    /// Pointer to the next instruction to execute
    ///
    /// Execution ends when this reaches the end of the instruction list. This
    /// **always** points to the [active chunk](Self::chunk).
    program_counter: InstructionPointer,
    /// Working stack of values
    ///
    /// The top value of this is called the "active" value. This stores both
    /// temporaries (for expression evaluation) as well as locals. This is akin
    /// to The Stack (of Stack & Heap fame) for native programs.
    ///
    /// The stack is delineated into frames, with one frame per function call.
    /// `self.call_stack` defines the boundaries between frames.
    value_stack: Vec<Value>,
}

impl VirtualMachineState {
    fn new(root_module_id: ModuleId) -> Self {
        let chunk_id = ChunkId::Module(root_module_id);
        let mut state = Self {
            call_stack: vec![],
            exports: HashMap::from_iter([(root_module_id, Exports::default())]),
            program_counter: InstructionPointer {
                chunk: chunk_id,
                index: 0,
            },
            value_stack: vec![],
        };
        // Start with an initial frame for the root module
        state.push_stack_frame(chunk_id, None);
        state
    }

    /// Execute the program until termination
    fn execute_all(&mut self, world: &World) -> Result<(), RuntimeError> {
        while !self.is_terminated() {
            self.execute_next(world)?;
        }
        Ok(())
    }

    /// Execute the instruction under the program counter
    ///
    /// This will automatically advance the program counter. If the program has
    /// already terminated, do nothing.
    fn execute_next(&mut self, world: &World) -> Result<(), RuntimeError> {
        let pc = self.program_counter;
        let Some(instruction) = pc.get(&world.program) else {
            // Program is terminated
            return Ok(());
        };

        // This is the only fallible chunk in here, which allows the error
        // handling to be unitary.
        self.execute_one(world, instruction).map_err(|error| {
            let error = RuntimeError {
                error,
                sources: world.program.sources().clone(),
                trace: self.stack_trace(world),
            };
            // Clear the call stack to force termination
            self.call_stack.clear();
            error
        })?;

        // If the PC wasn't modified (i.e. it wasn't a jump), advance it
        // automatically
        if self.program_counter == pc {
            self.program_counter = self.program_counter.next();
        }

        // If we hit the end of the chunk, return
        if self.program_counter.get(&world.program).is_none() {
            // Close out the current chunk
            self.push(Value::Undefined); // Push return value
            self.return_();
        }

        Ok(())
    }

    /// Execute the given instruction
    ///
    /// This does *not* do any of the PC manipulation. It just runs the
    /// instruction.
    fn execute_one(
        &mut self,
        world: &World,
        instruction: &Instruction,
    ) -> Result<(), RuntimeErrorKind> {
        match &instruction.kind {
            InstructionKind::BinaryOperation(operator) => {
                self.binary_operator(*operator);
            }
            InstructionKind::Call => {
                self.call(world, instruction.source_node)?;
            }
            InstructionKind::CollectArray { len, spreads } => {
                // Elements are sliced off in the order they were pushed, so we
                // don't need to reverse
                let mut values = self.pop_n(*len);
                let mut array = Array::default();
                for i in 0..*len {
                    let value = values.next();
                    // These are optimized to avoid allocations where possible
                    if spreads.contains(&i) {
                        let new = value.try_into_array()?;
                        array = array.concat(new);
                    } else {
                        array = array.push(value);
                    }
                }
                drop(values);
                self.push(array.into());
            }
            InstructionKind::CollectObject {
                len_properties,
                len_values,
                spreads,
            } => {
                let mut values = self.pop_n(*len_values);
                let mut object = Object::default();
                for i in 0..*len_properties {
                    if spreads.contains(&i) {
                        let value = values.next();
                        let new_object = value.try_into_object()?;
                        object = object.insert_all(new_object);
                    } else {
                        let property = values.next();
                        let value = values.next();
                        // Make sure *not* to use the Display impl
                        object = object.insert(property.to_string(), value);
                    }
                }
                drop(values);
                self.push(object.into());
            }
            InstructionKind::ExportDefault => self.export_default()?,
            InstructionKind::ExportNamed {
                identifier: name,
                slot,
            } => {
                self.export_named(name.clone(), *slot)?;
            }
            InstructionKind::ImportLocal {
                default,
                module,
                names,
            } => self.import(
                world,
                *module,
                *default,
                names,
                instruction.source_node,
            )?,
            InstructionKind::Jump { condition, offset } => {
                self.jump(*condition, *offset);
            }
            InstructionKind::Pop => {
                self.pop();
            }
            InstructionKind::Property { optional } => {
                self.property(world, *optional)?;
            }
            InstructionKind::PushFunction(function_id) => {
                // Look up the function's name so we can attach it to the value
                let name = world
                    .program
                    .function(*function_id)
                    .name
                    .as_ref()
                    .map(|name| name.clone().into());
                self.push(Function::user_vm(*function_id, name).into());
            }
            InstructionKind::PushLiteral(literal) => {
                let value = match literal {
                    Literal::Null => Value::Null,
                    Literal::Undefined => Value::Undefined,
                    Literal::Boolean(b) => Value::Boolean(*b),
                    Literal::String(s) => Value::String(s.clone().into()),
                    Literal::Float(f) => Value::Number(Number::Float(*f)),
                    Literal::Int(i) => Value::Number(Number::Int(*i)),
                };
                self.push(value);
            }
            InstructionKind::PushReference(reference) => {
                let value = match reference {
                    // This identifier isn't bound to a local, so hopefully it's
                    // a global provided by the engine. If
                    // not, that's an error.
                    Reference::Global(identifier) => {
                        self.global(world, identifier)?
                    }
                    Reference::Local(slot) => self.local(*slot),
                };
                self.push(value.clone());
            }
            InstructionKind::Return => self.return_(),
        }
        Ok(())
    }

    /// Get the [`Exports`] for the current module
    fn active_exports(&mut self) -> &mut Exports {
        // Find the topmost module on the stack
        let module_id = self
            .call_stack
            .iter()
            .filter_map(|frame| match frame.chunk {
                ChunkId::Module(id) => Some(id),
                ChunkId::Function(_) => None,
            })
            .next_back()
            // This is impossible because if the stack is empty, we can't be
            // executing an instruction!!
            .expect("VM terminated");
        // Exports should always be inserted for every module on the stack
        self.exports
            .get_mut(&module_id)
            .unwrap_or_else(|| panic!("Missing module {module_id:?}"))
    }

    /// Apply a binary operator
    fn binary_operator(&mut self, operator: BinaryOperator) {
        // RHS is on top!!
        let rhs = self.pop();
        let lhs = self.pop();
        let output = match operator {
            BinaryOperator::Add => lhs + rhs,
            BinaryOperator::Sub => lhs - rhs,
            BinaryOperator::Mul => lhs * rhs,
            BinaryOperator::Div => lhs / rhs,
            BinaryOperator::Mod => lhs % rhs,
            BinaryOperator::LogicalAnd => todo!(),
            BinaryOperator::LogicalOr => todo!(),
            BinaryOperator::Equal => todo!(),
            BinaryOperator::NotEqual => todo!(),
            BinaryOperator::LessThan => todo!(),
            BinaryOperator::GreaterThan => todo!(),
            BinaryOperator::LessThanEqual => todo!(),
            BinaryOperator::GreaterThanEqual => todo!(),
            BinaryOperator::NullishCoalesce => todo!(),
        };
        self.push(output);
    }

    /// Call a function
    ///
    /// The args should be the active value with the function right under that.
    fn call(
        &mut self,
        world: &World,
        call_location: NodeId,
    ) -> Result<(), RuntimeErrorKind> {
        // TODO it's an internal error if this isn't an array - panic?
        let arguments = Vec::from_iter(self.pop().try_into_array()?);
        let function = self.pop().try_into_function()?;
        match function.inner() {
            FunctionInner::User { .. } => todo!(),
            FunctionInner::UserVm { id, .. } => {
                let function = world.program.function(*id);
                self.call_user(function, arguments, call_location);
            }
            // TODO make sure these are traced
            FunctionInner::Native { function, .. } => {
                let return_value = function.call(world, arguments)?;
                self.push(return_value);
            }
            FunctionInner::Bound {
                function, receiver, ..
            } => {
                let return_value =
                    function.call(world, Value::clone(receiver), arguments)?;
                self.push(return_value);
            }
        }
        Ok(())
    }

    /// Call a user function
    ///
    /// This pushes a new stack frame and unpacks the args into them. It does
    /// not actually execute any function code, it just points the instruction
    /// counter to it.
    fn call_user(
        &mut self,
        function: &CompiledFunction,
        arguments: Vec<Value>,
        call_location: NodeId,
    ) {
        // Init a new stack frame to put the args in
        self.push_stack_frame(
            ChunkId::Function(function.id),
            Some(call_location),
        );

        // Allow front popping. This doesn't rellocate
        let mut arguments: VecDeque<Value> = arguments.into();
        // function.arity does NOT include the ... arg
        let fixed_args = arguments
            .drain(..function.arity) // Take up to n args
            .chain(iter::repeat(Value::Undefined)) // Pad with undefined
            .take(function.arity);
        // Unpack the arguments into the stack slots the function expects
        self.value_stack.extend(fixed_args);
        // If there's a ... arg, pass the rest to it. Otherwise, toss em
        if function.rest {
            self.push(Array::from_iter(arguments).into());
        }
    }

    /// Get the start index of the current frame on the stack
    fn current_frame_start(&self) -> usize {
        self.call_stack
            .last()
            .map(|frame| frame.value_index)
            .unwrap_or(0)
    }

    /// Pop the top value and export it as the default
    fn export_default(&mut self) -> Result<(), RuntimeErrorKind> {
        let value = self.pop();
        self.active_exports().export_default(value)
    }

    /// Export a named value
    fn export_named(
        &mut self,
        identifier: Identifier,
        slot: Slot,
    ) -> Result<(), RuntimeErrorKind> {
        let value = self.local(slot).clone();
        self.active_exports().export(identifier.into(), value)
    }

    /// Has the VM stopped running?
    ///
    /// This could be caused by hitting the end of the program or hitting an
    /// error.
    fn is_terminated(&self) -> bool {
        self.call_stack.is_empty()
    }

    /// Look up a global value by its identifier
    ///
    /// ## Errors
    ///
    /// Return an error if the identifier is not bound by the engine.
    fn global<'world>(
        &self,
        world: &'world World,
        identifier: &Identifier,
    ) -> Result<&'world Value, RuntimeErrorKind> {
        world.engine.globals.get(identifier).ok_or_else(|| {
            RuntimeErrorKind::UnboundReference {
                identifier: identifier.clone(),
            }
        })
    }

    /// Execute a local module and store its exports
    ///
    /// If the local module has already been imported once, this does nothing.
    /// See [`Instruction::ImportLocal`] to explain the params.
    fn import(
        &mut self,
        world: &World,
        module_id: ModuleId,
        default: bool,
        names: &[Identifier],
        call_location: NodeId,
    ) -> Result<(), RuntimeErrorKind> {
        if !self.exports.contains_key(&module_id) {
            // Module is not yet imports imported; execute it. Do this in a new
            // frame so we get a clean set of locals.
            self.push_stack_frame(
                ChunkId::Module(module_id),
                Some(call_location),
            );
            // TODO remove the recursion
            self.execute_all(world).map_err(|error| error.error)?;
        }

        // Module is guaranteed to be present now
        let exports = self.exports.get(&module_id).expect("TODO");
        if default {
            let value = exports.default.as_ref().ok_or_else(|| {
                RuntimeErrorKind::UnknownImport { identifier: None }
            })?;
            self.value_stack.push(value.clone());
        }
        for identifier in names {
            let value =
                exports.named.get(identifier.as_str()).ok_or_else(|| {
                    RuntimeErrorKind::UnknownImport {
                        identifier: Some(identifier.clone()),
                    }
                })?;
            self.value_stack.push(value.clone());
        }

        Ok(())
    }

    /// Jump a fixed number of instructions backward/forward
    fn jump(&mut self, condition: JumpCondition, offset: i16) {
        let value = self.peek();
        let do_it = match condition {
            JumpCondition::None => true,
            JumpCondition::Falsy => !value.to_bool(),
            JumpCondition::Nullish => value.is_nullish(),
        };
        if do_it {
            self.program_counter = self.program_counter.jump(offset);
        }
    }

    /// Get a local from the current stack frame by slot
    fn local(&self, slot: Slot) -> &Value {
        &self.locals()[slot.0]
    }

    /// Get a reference to the locals in the current call frame
    ///
    /// This should be used for **all** reads from the stack. Locals are indexed
    /// based on the current frame (not the bottom of the stack).
    fn locals(&self) -> &[Value] {
        // The current frame always goes to the top of the stack
        &self.value_stack[self.current_frame_start()..]
    }

    /// Get the active value on the stack without moving it
    fn peek(&mut self) -> &Value {
        self.value_stack.last().expect("TODO")
    }

    /// Remove the active value from the top of the stack
    fn pop(&mut self) -> Value {
        self.value_stack.pop().expect("TODO")
    }

    /// Pop multiple items off the stack
    ///
    /// Values are returned in an iterator with the top element of the stack at
    /// the *end* of the iterator.
    ///
    /// ## Panics
    ///
    /// Panics if there's `< n` values in the current frame
    fn pop_n(&mut self, n: usize) -> StackSlice<'_> {
        let stack_len = self.value_stack.len();
        let frame_len = stack_len - self.current_frame_start();
        assert!(
            n <= frame_len,
            "Cannot pop {n} values; only {frame_len} in current frame"
        );
        StackSlice(self.value_stack.drain((stack_len - n)..))
    }

    /// Get a property from a value
    ///
    /// The property is the active value, the target is the value below that.
    /// Both will be popped, and the accessed value is pushed to the active
    /// slot.
    fn property(
        &mut self,
        world: &World,
        optional: bool,
    ) -> Result<(), RuntimeErrorKind> {
        let property = self.pop();
        let target = self.pop();

        // First, check for a property directly on the value
        let value = match (&target, &property) {
            (Value::Undefined | Value::Null, _) if optional => {
                Some(target.clone())
            }
            (Value::Undefined | Value::Null, _) => {
                return Err(RuntimeErrorKind::Property {
                    value: Box::new(target),
                    property: Box::new(property),
                });
            }
            // TODO do we need to check whole number floats too?
            (Value::Array(array), Value::Number(Number::Int(i))) => {
                // If the index is positive and in the array, get the value
                if let Ok(i) = usize::try_from(*i) {
                    array.get(i).cloned()
                } else {
                    None
                }
            }
            (Value::Object(object), Value::String(key)) => {
                object.get(key).cloned()
            }
            _ => None,
        };

        // Then check the prototype
        let value = value
            .or_else(|| {
                // If the key isn't a string, we know it won't be in the
                // prototype so we can bail out
                let name = property.as_str()?;
                let function =
                    world.engine.globals.get_prototype(target.type_(), name)?;
                Some(Function::bound(name, function.clone(), target).into())
            })
            .unwrap_or_default();
        self.push(value);
        Ok(())
    }

    /// Push a value onto the top of the stack
    fn push(&mut self, value: Value) {
        self.value_stack.push(value);
    }

    /// Push a new stack frame to execute the specified chunk
    ///
    /// Could be a module *or* function chunk.
    fn push_stack_frame(
        &mut self,
        chunk_id: ChunkId,
        call_location: Option<NodeId>,
    ) {
        // Return to the instruction AFTER the call/import
        let return_ = self.program_counter.next();
        // Start at the top of the function's chunk
        self.program_counter = InstructionPointer {
            chunk: chunk_id,
            index: 0,
        };
        self.call_stack.push(StackFrame {
            call_location,
            chunk: self.program_counter.chunk,
            value_index: self.value_stack.len(),
            return_,
        });
    }

    /// Return from the current function
    ///
    /// When called, then return value **must** be in the active slot. It will
    /// be moved back to the active slot after popping the call frame.
    fn return_(&mut self) {
        let return_value = self.pop();
        // `return` in the module root is illegal - caught at compile time
        let frame = self.call_stack.pop().expect("Not in function");
        // Pop the call frame, then put the rv back for the parent frame
        self.value_stack.drain(frame.value_index..);
        self.push(return_value);
        // Go back to the old code
        self.program_counter = frame.return_;
    }

    /// Build a stack trace to the current program location
    fn stack_trace(&self, world: &World) -> StackTrace {
        let program = &world.program;
        let spans = program.spans();
        let frames = self
            .call_stack
            .iter()
            .map(|frame| {
                let name = match frame.chunk {
                    ChunkId::Module(_) => "<module>".into(),
                    ChunkId::Function(id) => {
                        let function = program.function(id);
                        function.name().into()
                    }
                };
                let call_location =
                    frame.call_location.and_then(|node_id| spans.get(node_id));
                StackTraceFrame {
                    call_location,
                    name,
                }
            })
            .collect();
        StackTrace::new(frames)
    }
}

/// TODO
#[derive(Debug)]
struct StackFrame {
    /// Source node from which this module/function was invoked
    ///
    /// Use the program's span table to map this to a source location.
    ///
    /// `None` if:
    /// - This is the root frame
    /// - This function was invoked from a native function (TODO - denote this)
    /// - The instruction is unmapped (e.g. compiled from a constructed AST)
    call_location: Option<NodeId>,
    /// TODO
    chunk: ChunkId,
    /// Index of the first value on the value stack included in this frame
    value_index: usize,
    /// Pointer to the instruction to return to in the parent call frame's
    /// chunk
    ///
    /// This will point to the instruction *after* the `CALL` that created this
    /// frame.
    return_: InstructionPointer,
}

/// Pointer to an instruction in a specific chunk
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
struct InstructionPointer {
    /// Which chunk is executing?
    chunk: ChunkId,
    /// Index of the next instruction to execute in the chunk
    ///
    /// When this reaches the length of the chunk, the chunk is complete and
    /// the VM should return to the previous chunk.
    index: usize,
}

impl InstructionPointer {
    /// Look up an instruction in a program
    fn get(self, program: &Program) -> Option<&Instruction> {
        let chunk = match self.chunk {
            ChunkId::Module(id) => program.module(id),
            ChunkId::Function(id) => &program.function(id).chunk,
        };
        // Returns None once we've run past the end of the chunk
        chunk.instructions.get(self.index)
    }

    /// Get a pointer to an instruction offset from this one
    fn jump(self, offset: i16) -> Self {
        Self {
            chunk: self.chunk,
            index: self
                .index
                .checked_add_signed(offset.into())
                .expect("Out-of-bounds jump"),
        }
    }

    /// Get a pointer to the instruction after this one
    fn next(self) -> Self {
        Self {
            chunk: self.chunk,
            index: self.index + 1,
        }
    }
}

/// A slice of values drained off the end of the stack
///
/// Use this for operations that consume a fixed amount of values. Panics if
/// too many or too few values are consumed.
#[derive(Debug)]
struct StackSlice<'a>(Drain<'a, Value>);

impl StackSlice<'_> {
    /// Get the next value off the front of the slice
    ///
    /// This returns values **in the order in which they were pushed**.
    ///
    /// ## Panics
    ///
    /// Panics if the slice is empty
    fn next(&mut self) -> Value {
        self.0.next().expect("TODO")
    }
}

impl Drop for StackSlice<'_> {
    fn drop(&mut self) {
        assert!(
            self.0.len() == 0,
            "Stack slice has uncollected elements: {:?}",
            self.0,
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Engine, Program};
    use std::sync::LazyLock;
    use test_case::test_case;

    static ENGINE: LazyLock<Engine> = LazyLock::new(Engine::default);

    /// Test expression evaluation
    #[test_case("true", true; "literal boolean")]
    #[test_case("3", 3; "literal number")]
    #[test_case("[1, ...[2, 3]]", [1, 2, 3]; "literal array")]
    #[test_case(
        "({ a: 1, b: [2, 3], ...{ c: 'asdf' } })",
        [("a", Value::from(1)), ("b", [2, 3].into()), ("c", "asdf".into())];
        "literal object"
    )]
    #[test_case("1 + 2", 3; "add")]
    #[test_case("1 - 2", -1; "subtract")]
    #[test_case("1 * 2", 2; "multiply")]
    #[test_case("4 / 2", 2; "divide")]
    #[test_case("15 % 4", 3; "modulus")]
    fn expression(expression_source: &str, expected: impl Into<Value>) {
        let program =
            Program::parse(format!("export default {expression_source};"))
                .unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    /// Test statement execution evaluation
    #[test_case("const x = 3; export default x;", 3; "declaration")]
    fn statement(source: &str, expected: impl Into<Value>) {
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    #[test]
    fn export_named() {
        let source = "
export const x = 3, y = 4;
export const z = x * y;";
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = world.run().unwrap();
        assert_eq!(exports, Exports::named([("x", 3), ("y", 4), ("z", 12)]));
    }

    // TODO test scoping
    // TODO test ifs
}
