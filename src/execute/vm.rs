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
    ast::{BinaryOperator, Identifier, Literal, UnaryOperator},
    error::{RuntimeError, RuntimeErrorKind, StackTrace, StackTraceFrame},
    value::{Array, Function, Number, Object, function::FunctionInner},
};
use std::{
    collections::{HashMap, VecDeque},
    iter,
    ops::AddAssign,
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

    /// Get a reference to the [`World`] that spawned this VM
    #[cfg(feature = "unstable-debug")]
    pub fn world(&self) -> &World {
        &self.world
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
    /// - Contains every *module* that is in, or has been in,
    ///   `self.call_stack`. This includes the root module.
    exports: HashMap<ModuleId, Exports>,
}

impl VirtualMachineState {
    fn new(root_module_id: ModuleId) -> Self {
        let chunk_id = ChunkId::Module(root_module_id);
        let mut state = Self {
            call_stack: vec![],
            exports: HashMap::new(),
        };
        // Start with an initial frame for the root module
        state.push_stack_frame(chunk_id);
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
        let old_pc = self.active_frame_mut().instruction_pointer;
        let Some(instruction) = old_pc.get(&world.program) else {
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
        let frame = self.active_frame_mut();
        if frame.instruction_pointer == old_pc {
            frame.instruction_pointer += 1;
        }

        // If we hit the end of the chunk, return
        if frame.instruction_pointer.get(&world.program).is_none() {
            // Close out the current chunk
            self.push(Value::Undefined); // Push return value
            self.call_stack.pop();

            // We left the IP pointing to the IMPORT; increment past that. We
            // may have just popped the last chunk though.
            if let Some(frame) = &mut self.call_stack.last_mut() {
                frame.instruction_pointer += 1;
            }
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
                self.call(world)?;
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
            } => self.import(*module, *default, names)?,
            InstructionKind::Jump { condition, offset } => {
                self.jump(*condition, *offset);
            }
            InstructionKind::LoadLocal { module } => self.load(*module),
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
            InstructionKind::UnaryOperation(operator) => {
                self.unary_operator(*operator);
            }
        }
        Ok(())
    }

    /// Get a mutable reference to the [`Exports`] for the current module
    fn active_exports_mut(&mut self) -> &mut Exports {
        // Find the topmost MODULE on the stack
        let module_id = self
            .call_stack
            .iter()
            .filter_map(|frame| match frame.instruction_pointer.chunk {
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

    /// Get the top stack frame
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn active_frame(&self) -> &StackFrame {
        self.call_stack.last().expect("Call stack empty")
    }

    /// Get a mutable reference to the top stack frame
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn active_frame_mut(&mut self) -> &mut StackFrame {
        self.call_stack.last_mut().expect("Call stack empty")
    }

    /// Apply a binary operator to the top two values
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
            BinaryOperator::Equal => (lhs == rhs).into(),
            BinaryOperator::NotEqual => (lhs != rhs).into(),
            BinaryOperator::LessThan => (lhs < rhs).into(),
            BinaryOperator::LessThanEqual => (lhs <= rhs).into(),
            BinaryOperator::GreaterThan => (lhs > rhs).into(),
            BinaryOperator::GreaterThanEqual => (lhs >= rhs).into(),
        };
        self.push(output);
    }

    /// Call a function
    ///
    /// The args should be the active value with the function right under that.
    fn call(&mut self, world: &World) -> Result<(), RuntimeErrorKind> {
        // TODO it's an internal error if this isn't an array - panic?
        let arguments = Vec::from_iter(self.pop().try_into_array()?);
        let function = self.pop().try_into_function()?;
        match function.inner() {
            FunctionInner::User { .. } => todo!(),
            FunctionInner::UserVm { id, .. } => {
                let function = world.program.function(*id);
                self.call_user(function, arguments);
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
    ) {
        // Init a new stack frame to put the args in
        self.push_stack_frame(ChunkId::Function(function.id));

        // Allow front popping. This doesn't rellocate
        let mut arguments: VecDeque<Value> = arguments.into();
        // function.arity does NOT include the ... arg
        let fixed_args = arguments
            .drain(..function.arity) // Take up to n args
            .chain(iter::repeat(Value::Undefined)) // Pad with undefined
            .take(function.arity);
        // Unpack the arguments into the stack slots the function expects
        self.active_frame_mut().values.extend(fixed_args);
        // If there's a ... arg, pass the rest to it. Otherwise, toss em
        if function.rest {
            self.push(Array::from_iter(arguments).into());
        }
    }

    /// Pop the top value and export it as the default
    fn export_default(&mut self) -> Result<(), RuntimeErrorKind> {
        let value = self.pop();
        self.active_exports_mut().export_default(value)
    }

    /// Export a named value
    fn export_named(
        &mut self,
        identifier: Identifier,
        slot: Slot,
    ) -> Result<(), RuntimeErrorKind> {
        let value = self.local(slot).clone();
        self.active_exports_mut().export(identifier.into(), value)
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

    /// Import values from a local module's exports
    ///
    /// The values will be pushed onto the stack, starting with the default.
    /// The module **must** have been loaded already by a separate instruction.
    /// See [`InstructionKind::ImportLocal`] to explain the params.
    fn import(
        &mut self,
        module_id: ModuleId,
        default: bool,
        names: &[Identifier],
    ) -> Result<(), RuntimeErrorKind> {
        let exports = self
            .exports
            .get(&module_id)
            .unwrap_or_else(|| panic!("Module {module_id} not loaded"));

        // Copy out of exports so we can drop the ref to it
        let mut values = Vec::new();
        if default {
            let value = exports.default.as_ref().ok_or_else(|| {
                RuntimeErrorKind::UnknownImport { identifier: None }
            })?;
            values.push(value.clone());
        }
        for identifier in names {
            let value =
                exports.named.get(identifier.as_str()).ok_or_else(|| {
                    RuntimeErrorKind::UnknownImport {
                        identifier: Some(identifier.clone()),
                    }
                })?;
            values.push(value.clone());
        }

        self.active_frame_mut().values.extend(values);

        Ok(())
    }

    /// Jump a fixed number of instructions backward/forward
    fn jump(&mut self, condition: JumpCondition, offset: i16) {
        let value = self.peek();
        let do_it = match condition {
            JumpCondition::None => true,
            JumpCondition::Definedish => !value.is_nullish(),
            JumpCondition::Falsy => !value.to_bool(),
            JumpCondition::Nullish => value.is_nullish(),
            JumpCondition::Truthy => value.to_bool(),
        };
        if do_it {
            self.active_frame_mut().instruction_pointer += offset;
        }
    }

    /// Execute a local module and store its exports
    ///
    /// If the local module has already been loaded, this does nothing.
    fn load(&mut self, module_id: ModuleId) {
        if !self.exports.contains_key(&module_id) {
            // Just push the chunk and it will execute
            self.push_stack_frame(ChunkId::Module(module_id));
        }
    }

    /// Get a local from the current stack frame by slot
    fn local(&self, slot: Slot) -> &Value {
        &self.active_frame().values[slot.0]
    }

    /// Get the active value on the stack without moving it
    fn peek(&self) -> &Value {
        self.active_frame().values.last().expect("TODO")
    }

    /// Remove the active value from the top of the stack
    fn pop(&mut self) -> Value {
        // Compiler ensures we never pop more than we push
        self.active_frame_mut().values.pop().expect("Frame empty")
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
        let values = &mut self.active_frame_mut().values;
        let len = values.len();
        assert!(
            n <= len,
            "Cannot pop {n} values; only {len} in current frame"
        );
        StackSlice(values.drain((len - n)..))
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
        self.active_frame_mut().values.push(value);
    }

    /// Push a new stack frame to execute the specified chunk
    ///
    /// Could be a module *or* function chunk.
    fn push_stack_frame(&mut self, chunk_id: ChunkId) {
        self.call_stack.push(StackFrame {
            instruction_pointer: InstructionPointer::new(chunk_id),
            values: vec![],
        });
        // For new modules, initialize an export map
        if let ChunkId::Module(module_id) = chunk_id {
            self.exports.insert(module_id, Exports::default());
        }
    }

    /// Return from the current function
    ///
    /// When called, then return value **must** be in the active slot. It will
    /// be moved back to the active slot after popping the call frame.
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn return_(&mut self) {
        let return_value = self.pop();
        // Pop the call frame, then put the rv back in the parent frame
        self.call_stack.pop();
        self.push(return_value);
        // We left the IP pointing to the CALL/IMPORT; increment past that
        self.active_frame_mut().instruction_pointer += 1;
    }

    /// Build a stack trace to the current program location
    fn stack_trace(&self, world: &World) -> StackTrace {
        let program = &world.program;
        let spans = program.spans();
        let frames = self
            .call_stack
            .iter()
            .map(|frame| {
                let ip = frame.instruction_pointer;
                let name = match ip.chunk {
                    ChunkId::Module(_) => "<module>".into(),
                    ChunkId::Function(id) => {
                        let function = program.function(id);
                        function.name().into()
                    }
                };
                let instruction = ip.get(program);
                let location = instruction
                    .and_then(|instruction| spans.get(instruction.source_node));
                StackTraceFrame { location, name }
            })
            .collect();
        StackTrace::new(frames)
    }

    /// Apply a binary operator to the top value
    fn unary_operator(&mut self, operator: UnaryOperator) {
        let operand = self.pop();
        let output = match operator {
            UnaryOperator::BooleanNot => !operand,
            UnaryOperator::Plus => {
                operand.to_number().unwrap_or(Number::NAN).into()
            }
            UnaryOperator::Minus => -operand,
            UnaryOperator::Typeof => operand.type_().to_string().into(),
        };
        self.push(output);
    }
}

/// TODO
///
/// The top frame on the stack is called the "active" frame.
#[derive(Debug)]
struct StackFrame {
    /// Execution location within this chunk
    ///
    /// This serves as the instruction pointer for the VM. **There is no global
    /// PC.**
    ///
    /// For the active (top) chunk, this will be the next instruction to
    /// execute. For inactive chunks, it will be the instruction where the
    /// chunk was exited (the import/call). The pointer will need to be
    /// incremented upon return to the chunk.
    instruction_pointer: InstructionPointer,
    /// Working stack of values
    ///
    /// The top value of the active frame is called the "active" value. This
    /// stores both temporaries (for expression evaluation), locals, and
    /// function arguments.
    ///
    /// This is akin to The Stack (of Stack & Heap fame) for native programs.
    /// However, it's broken apart each stack frame to make it easy to pop them
    /// when exiting a frame.
    ///
    /// Lexically, each frame is subsequently divided into scopes. Scopes don't
    /// exist at runtime though. The compiler enforces visibility, then throws
    /// away the scope context.
    values: Vec<Value>,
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
    /// Create a pointer to the start of a chunk
    fn new(chunk: ChunkId) -> Self {
        Self { chunk, index: 0 }
    }

    /// Look up an instruction in a program
    fn get(self, program: &Program) -> Option<&Instruction> {
        let chunk = match self.chunk {
            ChunkId::Module(id) => program.module(id),
            ChunkId::Function(id) => &program.function(id).chunk,
        };
        // Returns None once we've run past the end of the chunk
        chunk.instructions.get(self.index)
    }
}

impl AddAssign<i16> for InstructionPointer {
    /// Jump a certain number of instructions forward/back
    fn add_assign(&mut self, rhs: i16) {
        self.index = self
            .index
            .checked_add_signed(rhs.into())
            .expect("Out-of-bounds jump");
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
