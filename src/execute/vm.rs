//! Stack machine interpreter

use crate::{
    Exports, Value, World,
    ast::{BinaryOperator, Identifier},
    compile::{
        Chunk, CompiledFunction, CompiledModule, FunctionId, Instruction,
        InstructionKind, JumpCondition, Reference, Slot,
    },
    error::{RuntimeError, RuntimeErrorKind, StackTrace},
    source::SourceId,
    value::{Array, Function, Number, Object, function::FunctionInner},
};
use std::{
    collections::{HashMap, VecDeque},
    iter,
    vec::Drain,
};

/// TODO
pub fn run(world: &World) -> Result<Exports, RuntimeError> {
    let mut imports = HashMap::new();
    let mut vm = VirtualMachine::new(&mut imports);
    vm.execute(world, world.program.root()).map_err(|error| {
        RuntimeError {
            error,
            sources: world.program.sources().clone(),
            trace: StackTrace::default(), // TODO
        }
    })?;
    Ok(vm.exports)
}

/// A stack-based virtual machine for executing a compiled PetitScript module
///
/// This is loosely modeled on the [bytecode virtual machine from Crafting
/// Interpreters](https://craftinginterpreters.com/a-bytecode-virtual-machine.html).
/// Rather than representing instructions as encoded bytes, this uses the
/// [`Instruction`] enum. This works because compiled programs never need to be
/// represented on disk. Programs are always parsed and compiled JIT.
///
/// One VM instance is created for each executed module. This ensures they keep
/// isolated state.
#[derive(Debug)]
struct VirtualMachine<'imp> {
    /// Function call frames
    ///
    /// A new frame is pushed when a function is called, and popped when the
    /// function returns.
    call_stack: Vec<CallFrame>,
    /// Exported values
    ///
    /// This is built procedurally as we execute and is the final result of
    /// execution.
    exports: Exports,
    /// Executed local modules
    ///
    /// When a local module is imported for the first time, its instructions
    /// are executed to generate exports. Each module gets its own VM, and
    /// nested imports are flattened up to the root VM.
    ///
    /// This is a mutable reference so it can be shared across the VM for each
    /// module. That allows import deduplication across the whole program.
    imports: &'imp mut HashMap<SourceId, Exports>,
    /// Index of the next instruction to execute
    ///
    /// Execution ends when this reaches the end of the instruction list. This
    /// **always** points to the [active chunk](Self::chunk).
    program_counter: usize,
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

impl<'imp> VirtualMachine<'imp> {
    fn new(imports: &'imp mut HashMap<SourceId, Exports>) -> Self {
        Self {
            call_stack: vec![],
            exports: Exports::default(),
            imports,
            program_counter: 0,
            value_stack: vec![],
        }
    }

    /// Execute the machine to completion
    ///
    /// This takes `world` and `module` as arguments rather than storing them
    /// in the VM to detach their lifetimes from the mutable VM state.
    fn execute(
        &mut self,
        world: &World,
        module: &CompiledModule,
    ) -> Result<(), RuntimeErrorKind> {
        // This loop runs until we hit the end of the current chunk. Instruction
        // execution can push/pop chunks and modify the program counter, so this
        // is not necessarily linear start-to-finish.
        while let Some(instruction) =
            self.chunk(module).instructions.get(self.program_counter)
        {
            self.execute_one(world, module, instruction)?;
        }
        Ok(())
    }

    /// Execute one instruction
    ///
    /// This will automatically advance the program counter
    fn execute_one(
        &mut self,
        world: &World,
        module: &CompiledModule,
        instruction: &Instruction,
    ) -> Result<(), RuntimeErrorKind> {
        let pc = self.program_counter;
        match &instruction.kind {
            InstructionKind::BinaryOperation(operator) => {
                self.binary_operator(*operator);
            }
            InstructionKind::Call => self.call(world, module)?,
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
                source,
                default,
                names,
            } => self.import(world, *source, *default, names)?,
            InstructionKind::Jump { condition, offset } => {
                self.jump(*condition, *offset);
            }
            InstructionKind::Pop => {
                self.pop();
            }
            InstructionKind::Property { optional } => {
                self.property(world, *optional)?;
            }
            InstructionKind::Push(value) => self.push(value.clone()),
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

        // If the PC wasn't modified (i.e. it wasn't a jump), advance it
        // automatically
        if self.program_counter == pc {
            self.program_counter += 1;
        }

        // When we hit the end of the current function, implicitly return
        if !self.call_stack.is_empty()
            && self.program_counter >= self.chunk(module).len()
        {
            self.push(Value::Undefined); // Push return value
            self.return_();
        }

        Ok(())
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
        module: &CompiledModule,
    ) -> Result<(), RuntimeErrorKind> {
        // TODO it's an internal error if this isn't an array - panic?
        let arguments = Vec::from_iter(self.pop().try_into_array()?);
        let function = self.pop().try_into_function()?;
        match function.inner() {
            FunctionInner::User { .. } => todo!(),
            FunctionInner::UserVm { id, .. } => {
                let function = module.function(*id);
                self.call_user_fn(function, arguments);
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
    fn call_user_fn(
        &mut self,
        function: &CompiledFunction,
        arguments: Vec<Value>,
    ) {
        // Init a new stack frame to put the args in
        self.call_stack.push(CallFrame {
            function: function.id,
            value_index: self.value_stack.len(),
            return_index: self.program_counter + 1,
        });
        self.program_counter = 0; // Start at the top of the function's chunk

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

    /// Get the chunk currently executing
    fn chunk<'world>(&self, module: &'world CompiledModule) -> &'world Chunk {
        self.call_stack
            .last()
            .map(|frame| &module.function(frame.function).chunk)
            .unwrap_or(module.main_chunk())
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
        self.exports.export_default(value)
    }

    /// Export a named value
    fn export_named(
        &mut self,
        identifier: Identifier,
        slot: Slot,
    ) -> Result<(), RuntimeErrorKind> {
        let value = self.local(slot).clone();
        self.exports.export(identifier.into(), value)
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
        source: SourceId,
        default: bool,
        names: &[Identifier],
    ) -> Result<(), RuntimeErrorKind> {
        if !self.imports.contains_key(&source) {
            // Module is not yet imports imported; execute it
            let module = world.program.module(source).expect("TODO");
            // Spawn a sub-VM. Share our imports with the child so the cache
            // can be universal
            let mut vm = VirtualMachine::new(self.imports);
            vm.execute(world, module)?;
            let exports = vm.exports;
            // Flatten add the executed module as an import
            self.imports.insert(source, exports);
        }

        let exports = self.imports.get(&source).expect("TODO");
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
    fn jump(&mut self, condition: Option<JumpCondition>, offset: i16) {
        let do_it = condition.is_none_or(|condition| {
            let value = self.peek();
            match condition {
                JumpCondition::Falsy => !value.to_bool(),
                JumpCondition::Nullish => value.is_nullish(),
            }
        });
        if do_it {
            self.program_counter
                .checked_add_signed(offset.into())
                .expect("Out-of-bounds jump");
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
        let len = self.value_stack.len() - self.current_frame_start();
        assert!(n <= len, "TODO");
        StackSlice(self.value_stack.drain((len - n)..))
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
        self.program_counter = frame.return_index;
    }
}

/// TODO
#[derive(Debug)]
struct CallFrame {
    /// ID of the called function
    ///
    /// Can't store the actual function here because of lifetime woes.
    function: FunctionId,
    /// Index of the first value on the value stack included in this frame
    value_index: usize,
    /// Index of the instruction to return to in the parent call frame's chunk
    ///
    /// This will point to the instruction *after* the `CALL` that created this
    /// frame.
    return_index: usize,
}

/// A slice of values drained off the end of the stack
///
/// Use this for operations that consume a fixed amount of values. Panics if
/// too many or too few values are consumed.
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
            self.0.next().is_none(),
            "Stack slice has uncollected elements",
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
        let exports = run(&world).unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    /// Test statement execution evaluation
    #[test_case("const x = 3; export default x;", 3; "declaration")]
    fn statement(source: &str, expected: impl Into<Value>) {
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = run(&world).unwrap();
        assert_eq!(exports.default.unwrap(), expected.into());
    }

    #[test]
    fn export_named() {
        let source = "
export const x = 3, y = 4;
export const z = x * y;";
        let program = Program::parse(source).unwrap();
        let world = ENGINE.instantiate(program);
        let exports = run(&world).unwrap();
        assert_eq!(exports, Exports::named([("x", 3), ("y", 4), ("z", 12)]));
    }

    // TODO test scoping
    // TODO test ifs
}
