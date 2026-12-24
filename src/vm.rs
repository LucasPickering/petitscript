//! Stack machine interpreter
//!
//! This is loosely modeled on the [bytecode virtual machine from Crafting
//! Interpreters](https://craftinginterpreters.com/a-bytecode-virtual-machine.html).
//! Rather than representing instructions as encoded bytes, this uses the
//! [`Instruction`] enum.

// Disallow panics in the VM. All bugs should be propagated as internal errors.
#![deny(
    clippy::expect_used,
    clippy::indexing_slicing,
    clippy::panic,
    clippy::unreachable,
    clippy::unwrap_used
)]

use crate::{
    Exports, Value, World,
    asm::{
        ChunkId, FunctionId, ImportModule, Instruction, InstructionKind,
        InstructionPointer, JumpCondition, ModuleId, NamedValue, Reference,
        Slot,
    },
    ast::{BinaryOperator, Identifier, Literal, UnaryOperator},
    error::{
        InternalError, RuntimeError, RuntimeErrorKind, StackTrace,
        StackTraceFrame,
    },
    value::{
        Function, Number,
        function::{Captures, FunctionInner},
    },
};
use indexmap::IndexMap;
use std::{collections::HashMap, vec::Drain};

/// A stack-based virtual machine for executing a compiled PetitScript module
///
/// The virtual machine will never panic. Any unexpected state in the VM caused
/// by a logic bug or invalid program will result in an [`InternalError`].
///
/// This machine uses two different stacks:
/// - The call stack tracks which modules and functions have been invoked
/// - The local stack stores local variables and is broken into frames
///
/// Within each stack frame, there's an additional stack of *temporaries*. These
/// are values that are used for instruction input/output but do not correspond
/// to names declared by the user
#[derive(Debug)]
pub struct VirtualMachine<'w> {
    /// Immutable program and app data
    world: &'w World,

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
    /// - *After initialization*, always contains at least one frame while the
    ///   program is running. The bottom frame is the entrypoint chunk. For
    ///   normal execution, this is the root module. For direct function calls,
    ///   it's the entrypoint frame. Once the stack is empty, the program
    ///   terminates.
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
    /// Stack of locals, function arguments, and closure captures.
    ///
    /// This is akin to The Stack (of Stack & Heap fame) for native programs.
    /// It is conceptually divided into frames, with start indexes defined in
    /// each [`StackFrame`]. However, unlike the native stack that stores frame
    /// delineation information inline, this VM stores it separately in the
    /// `call_stack`.
    ///
    /// Each local includes the identifier it's bound to. This is just for
    /// debuggery; it's not used for value resolution.
    local_stack: Vec<NamedValue>,
    /// Stack of temporaries used for instruction operands
    ///
    /// The top place in the stack is called the "active place" and the value
    /// in that place is called the "active value".
    ///
    /// This stores all values that aren't bound to a name. It has to be
    /// separate from the local stack to enable arbitrary-level value
    /// unpacking. For example, in this binding:
    ///
    /// ```js
    /// const [a, [b, c], d] = [1, [2, 3], 4];
    /// ```
    ///
    /// The temporary stack makes it easy to unpack nested arrays while pushing
    /// locals onto the local stack. With a single stack, you'd have to do a
    /// gnarly push-pop dance to manage temps vs locals.
    ///
    /// Unlike the local stack, this one is *not* divided into frames. Each
    /// statement is zero-sum on this stack: it pops all the values it pushes.
    temp_stack: Vec<Value>,
}

impl<'w> VirtualMachine<'w> {
    /// Create a new uninitialized VM
    pub(crate) fn new(world: &'w World) -> Self {
        Self {
            world,
            call_stack: vec![],
            exports: HashMap::new(),
            // I picked some arbitrary defaults
            local_stack: Vec::with_capacity(128),
            temp_stack: Vec::with_capacity(16),
        }
    }

    /// Spawn a new virtual machine to execute the program's root module
    pub(crate) fn module(world: &'w World) -> Self {
        let mut vm = Self::new(world);
        // Prime it with the root module
        let root_module_id = vm.world.program().root_module_id();
        vm.push_stack_frame(root_module_id.into(), None);
        vm
    }

    /// Call the given function in a new VM
    ///
    /// Return the function's return value. This requires that the function was
    /// created in the given world.
    pub(crate) fn call(
        world: &'w World,
        function: Function,
        arguments: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut vm = Self::new(world);

        // Prime the VM for this function call
        vm.push_temp(arguments.into());
        vm.push_temp(function.into());

        vm.call_init().map_err(|error| vm.map_error(error))?;
        vm.execute_all()?;
        // Return value is sitting on the temp stack
        vm.pop_temp().map_err(|error| vm.map_error(error))
    }

    /// Call the given function in a new VM with `await` enabled
    ///
    /// Return the function's return value. This requires that the function was
    /// created in the given world.
    pub(crate) async fn call_async(
        world: &'w World,
        function: Function,
        arguments: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut vm = Self::new(world);

        // Prime the VM for this function call
        vm.push_temp(arguments.into());
        vm.push_temp(function.into());

        vm.call_init().map_err(|error| vm.map_error(error))?;
        vm.execute_all_async().await?;
        // Return value is sitting on the temp stack
        vm.pop_temp().map_err(|error| vm.map_error(error))
    }

    /// Execute to termination
    ///
    /// If the VM has already terminated, do nothing.
    // Public for the debugger
    pub fn execute_all(&mut self) -> Result<(), RuntimeError> {
        while !self.is_terminated() {
            self.execute_next()?;
        }
        Ok(())
    }

    /// Execute to termination with `await` enabled
    ///
    /// If the VM has already terminated, do nothing.
    pub(crate) async fn execute_all_async(
        &mut self,
    ) -> Result<(), RuntimeError> {
        while !self.is_terminated() {
            self.execute_next_async().await?;
        }
        Ok(())
    }

    /// Execute the next instruction
    ///
    /// # Errors
    ///
    /// Return an error if the VM is already terminated or the instruction
    /// fails.
    pub fn execute_next(&mut self) -> Result<(), RuntimeError> {
        // Shitty try block
        (|| {
            let (old_ip, instruction) = self.next_instruction()?;
            self.execute_one(instruction)?;
            self.update_ip(old_ip)
        })()
        .map_err(|error| self.map_error(error))
    }

    /// Execute the next instruction with `await` enabled
    ///
    /// # Errors
    ///
    /// Return an error if the VM is already terminated or the instruction
    /// fails.
    async fn execute_next_async(&mut self) -> Result<(), RuntimeError> {
        // Shitty try block
        (async || {
            let (old_ip, instruction) = self.next_instruction()?;
            self.execute_one_async(instruction).await?;
            self.update_ip(old_ip)
        })()
        .await
        .map_err(|error| self.map_error(error))
    }

    /// Get the root module's exports, consuming this VM
    pub(crate) fn into_exports(mut self) -> Exports {
        self.exports
            .remove(&self.world.program().root_module_id())
            .unwrap_or_default()
    }

    /// Get the next instruction to execute
    ///
    /// Return `Err(Terminated)` if the VM is terminated.
    fn next_instruction(
        &self,
    ) -> RuntimeResult<(InstructionPointer, &'w Instruction)> {
        let ip = self.active_frame()?.instruction_pointer;
        let program = self.world.program();
        let instruction = program
            .instruction(ip)
            .ok_or(RuntimeErrorKind::Terminated)?;
        Ok((ip, instruction))
    }

    /// Update the instruction pointer and call stack after executing an
    /// instruction
    ///
    /// Pass the old IP too so this can check if it's already been advanced.
    fn update_ip(
        &mut self,
        old_ip: InstructionPointer,
    ) -> Result<(), RuntimeErrorKind> {
        // If the PC wasn't modified (i.e. it wasn't a jump), advance it
        // automatically
        let Ok(frame) = self.active_frame_mut() else {
            // If the stack is empty, then we just finished the root frame of
            // a direct call. We can bail out early
            return Ok(());
        };

        if frame.instruction_pointer == old_ip {
            frame.instruction_pointer += 1;
        }

        // If we hit the end of the chunk, return
        let ip = frame.instruction_pointer;
        if self.world.program().instruction(ip).is_none() {
            // Close out the current chunk
            let frame = self.pop_stack_frame()?;
            // If this was a function, the caller expects a return value
            if frame.is_function() {
                self.push_temp(Value::Undefined);
            }

            // We left the IP pointing to the IMPORT; increment past that. We
            // may have just popped the last chunk though.
            if let Some(frame) = &mut self.call_stack.last_mut() {
                frame.instruction_pointer += 1;
            }
        }

        Ok(())
    }

    /// Has the VM stopped running?
    ///
    /// This could be caused by hitting the end of the program or hitting an
    /// error. Once this is `true`, subsequent executions will do nothing.
    pub fn is_terminated(&self) -> bool {
        self.call_stack.is_empty()
    }

    /// Pop the current stack frame
    ///
    /// If the current frame is the root, terminate the VM. If already
    /// terminated, return an error.
    pub fn pop_frame(&mut self) -> Result<(), RuntimeError> {
        self.pop_stack_frame()
            .map_err(|error| self.map_error(error))?;
        Ok(())
    }

    /// Build a stack trace to the current program location
    pub fn stack_trace(&self) -> StackTrace {
        let program = self.world.program();
        let spans = program.spans();
        let frames = self
            .call_stack
            .iter()
            .enumerate()
            .map(|(index, frame)| {
                let ip = frame.instruction_pointer;
                let name = match ip.chunk {
                    ChunkId::Module(_) => "<module>".into(),
                    ChunkId::Function(id) => {
                        let function = program.function(id);
                        function.name().into()
                    }
                };
                let instruction = program.instruction(ip);
                let location = instruction
                    .and_then(|instruction| spans.get(instruction.source_node));
                StackTraceFrame {
                    index,
                    location,
                    name,
                }
            })
            .collect();
        StackTrace::new(frames)
    }

    /// Execute the given instruction
    ///
    /// This does *not* do any of the PC manipulation. It just runs the
    /// instruction.
    fn execute_one(&mut self, instruction: &Instruction) -> RuntimeResult<()> {
        match &instruction.kind {
            InstructionKind::Await => {
                return Err(RuntimeErrorKind::IllegalAwait);
            }
            InstructionKind::BinaryOperation(operator) => {
                self.binary_operator(*operator)?;
            }
            InstructionKind::Call => self.call_init()?,
            InstructionKind::Declare(identifier) => {
                self.declare(identifier.clone())?;
            }
            InstructionKind::ExportDefault => self.export_default()?,
            InstructionKind::ExportNamed {
                identifier: name,
                slot,
            } => {
                self.export_named(name.clone(), *slot)?;
            }
            InstructionKind::PackString { len } => self.pack_string(*len)?,
            InstructionKind::Free(n) => self.free(*n)?,
            InstructionKind::Import {
                default,
                module,
                names,
            } => self.import(module, *default, names)?,
            InstructionKind::Jump {
                condition,
                offset,
                pop,
            } => {
                self.jump(*condition, *offset, *pop)?;
            }
            InstructionKind::LoadLocal { module } => self.load(*module),
            InstructionKind::PackArray { len, spreads } => {
                self.pack_array(*len, spreads)?;
            }
            InstructionKind::PackObject { len, spreads } => {
                self.pack_object(*len, spreads)?;
            }
            InstructionKind::PopTemp => {
                self.pop_temp()?;
            }
            InstructionKind::Property { optional } => {
                self.property(*optional)?;
            }
            InstructionKind::PushFunction(function_id) => {
                let function = self.function(*function_id)?;
                self.push_temp(function.into());
            }
            InstructionKind::PushLiteral(literal) => {
                let value = match literal {
                    Literal::Null => Value::Null,
                    Literal::Undefined => Value::Undefined,
                    Literal::Boolean(b) => Value::Boolean(*b),
                    Literal::String(s) => Value::String((&**s).into()),
                    Literal::Number(f) => Value::Number((*f).into()),
                };
                self.push_temp(value);
            }
            InstructionKind::PushReference(reference) => {
                let value = self.reference(reference)?.clone();
                self.push_temp(value);
            }
            InstructionKind::Return => self.return_()?,
            InstructionKind::UnaryOperation(operator) => {
                self.unary_operator(*operator)?;
            }
            InstructionKind::UnpackArray { len, rest } => {
                self.unpack_array(*len, *rest)?;
            }
            InstructionKind::UnpackObject { len, rest } => {
                self.unpack_object(*len, *rest)?;
            }
        }
        Ok(())
    }

    /// Execute the given instruction with `await` enabled
    async fn execute_one_async(
        &mut self,
        instruction: &'w Instruction,
    ) -> RuntimeResult<()> {
        match &instruction.kind {
            InstructionKind::Await => {
                let value = self.pop_temp()?;
                let output = if let Value::Promise(promise) = value {
                    promise.resolve().await?
                } else {
                    // For anything other than a promise, the value is just
                    // returned
                    value
                };
                self.push_temp(output);
                Ok(())
            }
            _ => self.execute_one(instruction),
        }
    }

    /// Get a mutable reference to the [`Exports`] for the current module
    fn active_exports_mut(&mut self) -> RuntimeResult<&mut Exports> {
        // Find the topmost MODULE on the stack
        let module_id = self
            .call_stack
            .iter()
            .rev() // Top-to-bottom
            .find_map(|frame| match frame.instruction_pointer.chunk {
                ChunkId::Module(id) => Some(id),
                ChunkId::Function(_) => None,
            })
            .ok_or_else(|| {
                // Compiler should only allow exports in the root of a module
                InternalError::new("no module in stack; can't export")
            })?;
        self.exports.get_mut(&module_id).ok_or_else(|| {
            // Exports should always be inserted for every module on the stack
            InternalError::new(format!("missing module {module_id:?}")).into()
        })
    }

    /// Get the top stack frame
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn active_frame(&self) -> RuntimeResult<&StackFrame> {
        self.call_stack.last().ok_or(RuntimeErrorKind::Terminated)
    }

    /// Get a mutable reference to the top stack frame
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn active_frame_mut(&mut self) -> RuntimeResult<&mut StackFrame> {
        self.call_stack
            .last_mut()
            .ok_or(RuntimeErrorKind::Terminated)
    }

    /// Apply a binary operator to the top two values
    fn binary_operator(
        &mut self,
        operator: BinaryOperator,
    ) -> RuntimeResult<()> {
        // RHS is on top!!
        let rhs = self.pop_temp()?;
        let lhs = self.pop_temp()?;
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
        self.push_temp(output);
        Ok(())
    }

    /// Initialize invocation of a function
    ///
    /// This pops the function and arguments off the temp stack. If it's a user
    /// function, this will push a stack frame to jump to that function. This
    /// will not actually execute the body of that function! **If it's a native
    /// function, just call it.** Either way, the return value will be in the
    /// active place after the call.
    fn call_init(&mut self) -> RuntimeResult<()> {
        let function = self.pop_temp()?.try_into_function()?;
        let arguments = self.pop_temp()?.try_into_array()?.into_vec();
        match function.inner() {
            FunctionInner::User {
                id,
                captures,
                program_id,
                ..
            } => {
                // If the function isn't from this program, that sucks!!
                let program = self.world.program();
                if *program_id != program.id() {
                    return Err(RuntimeErrorKind::IncorrectFunctionProgram {
                        name: function.name().to_owned(),
                    });
                }

                // Push a stack frame and unpack the args into it
                let function = program.function(*id);
                self.push_stack_frame(
                    function.id.into(),
                    Some(captures.clone()),
                );
                self.push_temp(arguments.into());
                self.unpack_array(function.arity, function.rest)?;
            }
            // These functions aren't traced in the stack, but we apply an error
            // wrapper to attach the function name for context
            FunctionInner::Native { function, name } => {
                let return_value = function
                    .call(self.world, arguments)
                    .map_err(|error| error.with_native_fn(name.to_string()))?;
                self.push_temp(return_value);
            }
            FunctionInner::Bound {
                function,
                receiver,
                name,
            } => {
                let return_value = function
                    .call(self.world, Value::clone(receiver), arguments)
                    .map_err(|error| error.with_native_fn(name.to_string()))?;
                self.push_temp(return_value);
            }
        }
        Ok(())
    }

    /// Move the active value to the top of the local stack
    fn declare(&mut self, identifier: Identifier) -> RuntimeResult<()> {
        let value = self.pop_temp()?;
        // The identifier is useless outside of debug mode, so don't waste the
        // stack space on it.
        #[cfg(not(feature = "unstable-debug"))] // Prevent unused warning
        let _ = identifier;
        self.local_stack.push(NamedValue {
            #[cfg(feature = "unstable-debug")]
            identifier,
            value,
        });
        Ok(())
    }

    /// Pop the active value and export it as the default
    fn export_default(&mut self) -> RuntimeResult<()> {
        // Compiler disallows duplicate default exports, so no need to check
        let value = self.pop_temp()?;
        self.active_exports_mut()?.set_default(value);
        Ok(())
    }

    /// Export a named local
    fn export_named(
        &mut self,
        identifier: Identifier,
        slot: Slot,
    ) -> RuntimeResult<()> {
        // Compiler disallows duplicate exports, so no need to check
        let value = self.local(self.active_frame()?, slot)?.value.clone();
        self.active_exports_mut()?
            .set_named(identifier.into(), value);
        Ok(())
    }

    /// Remove the top `n` values from the local stack
    ///
    /// Use this to free variables when exiting a *scope*. It's not necessary
    /// when exiting a function because the entire frame will be discarded.
    fn free(&mut self, n: usize) -> RuntimeResult<()> {
        // Freeing is restricted to the current frame
        let len = self.local_stack.len();
        let frame_len = len - self.active_frame()?.local_start;
        if n <= frame_len {
            self.local_stack.truncate(len - n);
            Ok(())
        } else {
            Err(InternalError::new(format!(
                "cannot free {n} locals; only {frame_len} in current frame"
            ))
            .into())
        }
    }

    /// Build a function object for a user function
    fn function(&self, function_id: FunctionId) -> RuntimeResult<Function> {
        let program = self.world.program();
        let function = program.function(function_id);
        let name = function.name.as_ref().map(|name| name.clone().into());

        // Close over each captured name. Each captured name is in an ancestor
        // frame. The compiler tells us how many frames to go back, and the slot
        // within that frame.
        let captures = function
            .captures
            .iter()
            .map(|capture_slot| {
                let frame_index =
                    self.call_stack.len() - capture_slot.frame_offset;
                // OOB is possible if the subtraction underflows!
                let frame =
                    self.call_stack.get(frame_index).ok_or_else(|| {
                        InternalError::new(format!(
                            "frame {frame_index} out of bounds"
                        ))
                    })?;
                // By definition, the capture has the same identifier as the
                // corresponding local.
                self.local(frame, capture_slot.slot).cloned()
            })
            .collect::<RuntimeResult<_>>()?;

        Ok(Function::user(function_id, program.id(), name, captures))
    }

    /// Look up a global value by its identifier
    ///
    /// ## Errors
    ///
    /// Return an error if the identifier is not bound by the engine.
    fn global(&self, identifier: &Identifier) -> RuntimeResult<&'w Value> {
        self.world.environment().global(identifier).ok_or_else(|| {
            RuntimeErrorKind::UnboundReference {
                identifier: identifier.clone(),
            }
        })
    }

    /// Import values from a module's exports
    ///
    /// The values will be pushed onto the temp stack, starting with the
    /// default. The module **must** have been loaded already by a separate
    /// instruction. See [`InstructionKind::Import`] to explain the params.
    fn import(
        &mut self,
        module: &ImportModule,
        default: bool,
        names: &[Identifier],
    ) -> RuntimeResult<()> {
        let exports = match module {
            ImportModule::Local(module_id) => {
                self.exports.get(module_id).ok_or_else(|| {
                    InternalError::new(format!(
                        "Module {module_id:?} not loaded"
                    ))
                })?
            }
            ImportModule::Native(name) => {
                self.world.environment().module(name).ok_or_else(|| {
                    RuntimeErrorKind::UnknownModule { name: name.clone() }
                })?
            }
        };

        // Copy out of exports so we can drop the ref to it.
        // Push right-to-left so we can bind left-to-right.
        let mut values = Vec::new();
        for identifier in names.into_iter().rev() {
            let value =
                exports.get_named(identifier.as_str()).ok_or_else(|| {
                    RuntimeErrorKind::UnknownImport {
                        identifier: Some(identifier.clone()),
                    }
                })?;
            values.push(value.clone());
        }
        if default {
            let value = exports.get_default().ok_or_else(|| {
                RuntimeErrorKind::UnknownImport { identifier: None }
            })?;
            values.push(value.clone());
        }

        self.temp_stack.extend(values);

        Ok(())
    }

    /// Jump a fixed number of instructions backward/forward
    fn jump(
        &mut self,
        condition: JumpCondition,
        offset: i16,
        pop: bool,
    ) -> RuntimeResult<()> {
        let value = if pop {
            &self.pop_temp()?
        } else {
            self.peek_temp()?
        };
        let do_it = match condition {
            JumpCondition::None => true,
            JumpCondition::Defined => value != &Value::Undefined,
            JumpCondition::Definedish => !value.is_nullish(),
            JumpCondition::Falsy => !value.to_bool(),
            JumpCondition::Nullish => value.is_nullish(),
            JumpCondition::Truthy => value.to_bool(),
        };
        if do_it {
            self.active_frame_mut()?.instruction_pointer += offset;
        }
        Ok(())
    }

    /// Execute a local module and store its exports
    ///
    /// If the local module has already been loaded, this does nothing.
    fn load(&mut self, module_id: ModuleId) {
        if !self.exports.contains_key(&module_id) {
            // Just push the chunk and it will execute
            self.push_stack_frame(module_id.into(), None);
        }
    }

    /// Get a local from a specific frame by slot
    ///
    /// # Errors
    ///
    /// Error if the slot is not on the stack.
    fn local(
        &self,
        frame: &StackFrame,
        slot: Slot,
    ) -> RuntimeResult<&NamedValue> {
        // Slots are relative to the current frame
        let local = self
            .local_stack
            .get(frame.local_start + slot.0)
            .ok_or_else(|| {
                let stack_len = self.local_stack.len();
                InternalError::new(format!(
                    "local {slot:?} out of bounds; \
                    frame_len={frame_len}, stack_len={stack_len}",
                    frame_len = stack_len - frame.local_start,
                ))
            })?;
        Ok(local)
    }

    /// Attach context to a runtime error
    fn map_error(&mut self, error: RuntimeErrorKind) -> RuntimeError {
        let error = RuntimeError {
            error,
            sources: self.world.program().sources().clone(),
            trace: self.stack_trace(),
        };
        // All errors are fatal. Clear the stack to prevent further
        // execution.
        self.call_stack.clear();
        error
    }

    /// Pop a fixed number of values off the top of the stack and collect them
    /// into an array, then push that array back
    ///
    /// # Panics
    ///
    /// Panic if there are `< len` values in the stack frame.
    fn pack_array(
        &mut self,
        len: usize,
        spreads: &[usize], // Indexes to ...spread
    ) -> Result<(), RuntimeErrorKind> {
        let mut target = Vec::with_capacity(len);
        for (i, element) in self.pop_temp_n(len)?.enumerate() {
            // Check if the index is supposed to be spread
            if spreads.contains(&i) {
                // Only arrays can be spread
                let element = element.try_into_array()?;
                target.extend(element);
            } else {
                target.push(element);
            }
        }
        self.push_temp(target.into());
        Ok(())
    }

    /// Pop a fixed number of values off the top of the stack and collect them
    /// into an object, then push that object back
    ///
    /// # Panics
    ///
    /// Panic if there are `< len` values in the stack frame.
    fn pack_object(
        &mut self,
        len: usize,
        spreads: &[usize], // Indexes to ...spread
    ) -> Result<(), RuntimeErrorKind> {
        let mut target: IndexMap<String, Value> = IndexMap::new();

        // Named properties consume two fields, spreads consume one
        let mut name: Option<String> = None;
        for (i, value) in self.pop_temp_n(len)?.enumerate() {
            if spreads.contains(&i) {
                // For some reason, spreading a non-object value does nothing
                // instead of erroring. In array literals, a non-array value
                // errors. ¯\_(ツ)_/¯
                let object = value.try_into_object().unwrap_or_default();
                target.extend(object);
            } else if let Some(name) = name.take() {
                // We have a name, this is the value
                target.insert(name, value);
            } else {
                // This is the property name
                name = Some(value.to_string().into());
            }
        }

        self.push_temp(target.into());
        Ok(())
    }

    /// Pop `len` values and concatenate them into a string, and push that
    /// string back
    ///
    /// The lowest values will be at the *beginning* of the string.
    fn pack_string(&mut self, len: usize) -> RuntimeResult<()> {
        let values = self.pop_temp_n(len)?;
        let mut joined = String::new();
        for value in values {
            joined.push_str(&value.to_string());
        }
        self.push_temp(joined.into());
        Ok(())
    }

    /// Get the active temp value without moving it
    ///
    /// # Errors
    ///
    /// Error if the temp stack is empty.
    fn peek_temp(&self) -> RuntimeResult<&Value> {
        self.temp_stack
            .last()
            .ok_or_else(|| InternalError::new("temp stack empty").into())
    }

    /// Pop the active stack frame, returning execution to the previous frame
    ///
    /// Return the popped frame.
    fn pop_stack_frame(&mut self) -> RuntimeResult<StackFrame> {
        // Drop the locals left from the frame
        let frame =
            self.call_stack.pop().ok_or(RuntimeErrorKind::Terminated)?;
        self.local_stack.truncate(frame.local_start);
        Ok(frame)
    }

    /// Remove the active value from the top of the temp stack and return it
    ///
    /// # Errors
    ///
    /// Error if the stack is empty.
    fn pop_temp(&mut self) -> RuntimeResult<Value> {
        // Compiler ensures we never pop more than we push
        self.temp_stack
            .pop()
            .ok_or_else(|| InternalError::new("temp stack empty").into())
    }

    /// Remove `n` elements from the top of the temp stack
    ///
    /// Return the values **bottom-to-top**. The former active value will be
    /// the *last* value in the returned iterator. The returned iterator will
    /// always yield exactly `n` elements.
    ///
    /// # Panics
    ///
    /// Panic if there are fewer than `n` values in the current frame.
    fn pop_temp_n(&mut self, n: usize) -> RuntimeResult<Drain<'_, Value>> {
        let len = self.temp_stack.len();
        if n <= len {
            Ok(self.temp_stack.drain((len - n)..))
        } else {
            Err(InternalError::new(format!(
                "cannot pop {n} items from stack; only {len} present"
            ))
            .into())
        }
    }

    /// Get a property from a value
    ///
    /// The property is the active value, the target is the value below that.
    /// Both will be popped, and the accessed value is pushed to the active
    /// slot.
    fn property(&mut self, optional: bool) -> RuntimeResult<()> {
        let property = self.pop_temp()?;
        let target = self.pop_temp()?;

        // First, check for a property directly on the value
        let value = match (&target, &property) {
            (Value::Undefined | Value::Null, _) => {
                if optional {
                    Some(target.clone())
                } else {
                    return Err(RuntimeErrorKind::Property {
                        value: format!("{target}"),
                        property: format!("{property}"),
                    });
                }
            }

            // Arrays can be indexed by integers OR whole-number floats
            (Value::Array(array), Value::Number(n)) => {
                let f: f64 = (*n).into();
                // Check that the float is whole and in range before converting.
                // Converting will clamp, which would treat a negative as 0.
                let index = if f.fract() == 0.0
                    && (0.0..(array.len() as f64)).contains(&f)
                {
                    Some(f as usize)
                } else {
                    None
                };
                index.and_then(|index| array.get(index)).cloned()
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
                    self.world.environment().prototype(target.type_(), name)?;
                Some(Function::bound(name, function.clone(), target).into())
            })
            .unwrap_or_default();
        self.push_temp(value);
        Ok(())
    }

    /// Push a new stack frame to execute the specified chunk
    ///
    /// Could be a module *or* function chunk. `captures` should be `None` for
    /// modules. For functions, it comes from the [`Function`] object.
    fn push_stack_frame(
        &mut self,
        chunk_id: ChunkId,
        captures: Option<Captures>,
    ) {
        self.call_stack.push(StackFrame {
            captures,
            instruction_pointer: InstructionPointer::new(chunk_id),
            local_start: self.local_stack.len(),
        });
        // For new modules, initialize an export map
        if let ChunkId::Module(module_id) = chunk_id {
            self.exports.insert(module_id, Exports::default());
        }
    }

    /// Push a value onto the top of the temp stack
    fn push_temp(&mut self, value: Value) {
        self.temp_stack.push(value);
    }

    /// Resolve a reference to a value
    fn reference<'a>(
        &'a mut self,
        reference: &Reference,
    ) -> RuntimeResult<&'a Value> {
        match reference {
            Reference::Capture(index) => {
                // Captures are stored in the function object, not the stack
                let frame = self.active_frame()?;
                let captures = frame.captures.as_ref().ok_or_else(|| {
                    InternalError::new("frame does not have captures")
                })?;
                let named = captures.get(*index).ok_or_else(|| {
                    InternalError::new(format!("capture {index} out of bounds"))
                })?;
                Ok(&named.value)
            }
            Reference::Global(identifier) => self.global(identifier),
            Reference::Local(slot) => {
                let local = self.local(self.active_frame()?, *slot)?;
                Ok(&local.value)
            }
        }
    }

    /// Return from the current function
    ///
    /// When called, then return value **must** be in the active place. It will
    /// remain in that place.
    ///
    /// # Panics
    ///
    /// Panic if the call stack is empty.
    fn return_(&mut self) -> RuntimeResult<()> {
        // Return value is in the active place. We don't need to move it because
        // the temp stack isn't framed.
        self.pop_stack_frame()?;

        // We left the IP pointing to the CALL/IMPORT; increment past that. If
        // this was a direct function call (via World::call), then the root
        // function won't have a parent frame so we can skip this.
        if let Ok(frame) = self.active_frame_mut() {
            frame.instruction_pointer += 1;
        }

        Ok(())
    }

    /// Apply a binary operator to the top value
    fn unary_operator(&mut self, operator: UnaryOperator) -> RuntimeResult<()> {
        let operand = self.pop_temp()?;
        let output = match operator {
            UnaryOperator::BooleanNot => !operand,
            UnaryOperator::Plus => {
                operand.to_number().unwrap_or(Number::NAN).into()
            }
            UnaryOperator::Minus => -operand,
            UnaryOperator::Typeof => operand.type_().to_string().into(),
        };
        self.push_temp(output);
        Ok(())
    }

    /// Pop an array from the active place and push its elements back to the
    /// temp stack
    ///
    /// Pushes exactly `len` values (`len+1` if `rest=true`). If there are
    /// `<len` values in the array, the missing values will be replaced with
    /// `undefined`. If `rest=true`, extra values will be collected into an
    /// array and pushed first. Otherwise, they're tossed.
    ///
    /// The values are pushed back in *reverse* order, so `element_0` is on top,
    /// `element_1` below that, etc.
    fn unpack_array(&mut self, len: usize, rest: bool) -> RuntimeResult<()> {
        let mut values = self.pop_temp()?.try_into_array()?.into_vec();

        // If we're short, pad with undefined
        if values.len() < len {
            values.resize(len, Value::Undefined);
        }

        if rest {
            // If there's a ...rest, collect all trailing args into an
            // array. len does NOT include the ...rest
            let rest = Value::Array(values.drain(len..).collect());
            values.push(rest);
        } else {
            values.truncate(len); // Toss the extras
        }

        // Unpack back in reverse order, so the first value is on top
        self.temp_stack.extend(values.into_iter().rev());
        Ok(())
    }

    /// Pop a list of property names and an object from the temp stack and push
    /// the corresponding property values back to the stack
    ///
    /// The pushed properties will be in *reverse* order of the read property
    /// names. See [`InstructionKind::UnpackObject`].
    fn unpack_object(&mut self, len: usize, rest: bool) -> RuntimeResult<()> {
        // The property names are stored on the stack
        let properties: Vec<_> = self.pop_temp_n(len)?.collect();
        // The object is hiding below the prop names. Unpacking a non-object
        // treats it as {}
        let mut map = self
            .pop_temp()?
            .try_into_object()
            .unwrap_or_default()
            .into_map();

        // Push back in *reverse* order - makes binding these values easier
        let mut values: Vec<_> = properties
            .iter()
            .map(|property| {
                // can't use swap_remove because we may need to retain order for
                // the ...rest. Could optimize this away, but these maps should
                // be small because they're bounded lexically.
                map.shift_remove(property.to_string().as_str())
                    .unwrap_or(Value::Undefined)
            })
            .collect();
        if rest {
            values.push(Value::Object(map.into()));
        }
        self.temp_stack.extend(values.into_iter().rev());

        Ok(())
    }
}

#[cfg(feature = "unstable-debug")]
impl VirtualMachine<'_> {
    /// Get a pointer to the *next* instruction to execute
    ///
    /// Return `None` if the VM is terminated.
    pub fn current_instruction_pointer(&self) -> Option<InstructionPointer> {
        let frame = self.active_frame().ok()?;
        Some(frame.instruction_pointer)
    }

    /// Get captured values for a function frame
    ///
    /// Return `None` if the frame doesn't exist or belongs to a module.
    pub fn frame_captures(&self, frame_index: usize) -> Option<&[NamedValue]> {
        let frame = self.call_stack.get(frame_index)?;
        frame.captures.as_deref()
    }

    /// Get all locals in a specific stack frame
    ///
    /// Locals include function arguments.
    pub fn frame_locals(&self, frame_index: usize) -> &[NamedValue] {
        let Some(frame) = self.call_stack.get(frame_index) else {
            return &[];
        };
        // Our end is the start of the next frame
        let end_index = self
            .call_stack
            .get(frame_index + 1)
            .map(|frame| frame.local_start)
            .unwrap_or(self.local_stack.len());

        self.local_stack
            .get(frame.local_start..end_index)
            .unwrap_or(&[])
    }

    /// Get the entire stack of temporaries
    pub fn temps(&self) -> &[Value] {
        &self.temp_stack
    }

    /// Get a reference to the [`World`] that spawned this VM
    pub fn world(&self) -> &World {
        self.world
    }
}

/// One element in the call stack
///
/// Each frame corresponds to a single chunk, which could be a module or a
/// function. Each frame is an isolated segment of execution. All instructions
/// operate only on the current frame. A new frame is pushed by `CALL` and
/// `IMPORT`. A frame is popped when the VM reaches the end of its chunk, or by
/// a `RETURN`. The top frame on the stack is called the "active" frame.
#[derive(Debug)]
struct StackFrame {
    /// Captured values in a closure
    ///
    /// Capture values are stored separately from locals. `None` for modules.
    captures: Option<Captures>,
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
    /// Index of the first value in the *local* stack that's part of this frame
    ///
    /// This divides the local stack into contiguous blocks corresponding to
    /// each stack frame.
    local_start: usize,
}

impl StackFrame {
    /// Is this frame for a function?
    ///
    /// `false` for module frames.
    fn is_function(&self) -> bool {
        match self.instruction_pointer.chunk {
            ChunkId::Module(_) => false,
            ChunkId::Function(_) => true,
        }
    }
}

type RuntimeResult<T> = Result<T, RuntimeErrorKind>;
