//! The debuggee is the running program being debugged

use crate::{
    RequestError, ServerOutput,
    util::{self, Changed, UnpoisonedMutex},
};
use dap::{
    errors::ServerError,
    events::{ContinuedEventBody, Event, ExitedEventBody, StoppedEventBody},
    requests::{
        Command, Request, ScopesArguments, SetBreakpointsArguments,
        VariablesArguments,
    },
    responses::{
        ContinueResponse, ResponseBody, ScopesResponse, SetBreakpointsResponse,
        StackTraceResponse, ThreadsResponse, VariablesResponse,
    },
    types::{
        Scope, ScopePresentationhint, StoppedEventReason, Thread, Variable,
    },
};
use petitscript::{
    Environment, Exports, Program, Source, Value, World,
    debug::{InstructionPointer, SourceId, VirtualMachine},
    value::{Array, Function, Number, Object},
};
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    pin::Pin,
    sync::{Arc, LazyLock},
    thread,
    time::Duration,
};
use tracing::{debug, error, info, info_span, warn};

/// Thread ID used for all PS "threads"
///
/// PS is single-threaded, so we don't need to actually track threads. Each
/// program just has a main thread.
const THREAD_ID: i64 = 0;
static ENV: LazyLock<Arc<Environment>> = LazyLock::new(|| {
    let mut math = Exports::default();
    math.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    Environment::stdlib().fork().module("math", math).build()
});

pub type DebuggeeMutex = Arc<UnpoisonedMutex<Debuggee>>;

/// VM being debugged
///
/// This stores the VM and extra state needed to manage it. This should be
/// stored within a [`DebuggeeMutex`] so it can be shared between the session
/// thread and the VM thread. All state management that relies on the debuggee
/// existing (which is everything after the session is launched) lives in here.
pub struct Debuggee {
    /// Places to stop in the code
    ///
    /// Each breakpoint gets an ID unique in this session. This lets the
    /// developer tool modify and deleted breakpoints.
    breakpoints: HashMap<BreakpointId, Breakpoint>,
    /// Next breakpoint ID to hand out
    next_breakpoint_id: BreakpointId,
    /// State that's wiped out whenever the VM unpauses
    suspension: Suspension,
    /// Execution status
    ///
    /// This is both a control mechanism *and* an indicator. Both threads read
    /// and modify this to control and reflect execution.
    ///
    /// The wrapper tracks when this is changed so we know when to report it
    /// to the dev tool.
    status: Changed<Status>,
    /// Spawned program
    vm: VirtualMachine<'static>,
    /// World from which the VM was spawned
    ///
    /// `Pin` is needed to convince the compiler that the `World` doesn't move
    /// while `vm` holds a reference to it.
    ///
    /// This has to be **after** `vm` so that `vm` gets dropped first. This
    /// keeps the reference alive through the drop.
    _world: Pin<Box<World>>,
}

impl Debuggee {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    pub fn launch(path: PathBuf) -> Result<DebuggeeMutex, petitscript::Error> {
        let _entered = info_span!("", path = %path.display()).entered();
        let program = Source::file(path)
            .map_err(petitscript::Error::from)
            .and_then(|source| {
                Program::parse_asm(source).map_err(petitscript::Error::from)
            })
            .inspect_err(|error| error!(%error, "Error parsing program"))?;
        info!("Parsed program");

        // Pin the world so we can do a self-reference. The unsafe
        let world = World::with_env(ENV.clone(), program);
        let world = Box::pin(world);
        #[expect(
            unsafe_code,
            reason = "Self-reference is safe because the world is pinned and \
            stays alive as long as the VM"
        )]
        let world_ref: &'static World =
            unsafe { &*std::ptr::from_ref::<World>(world.as_ref().get_ref()) };

        let vm = world_ref.spawn();
        let debuggee = Debuggee {
            breakpoints: HashMap::new(),
            next_breakpoint_id: BreakpointId(0),
            suspension: Suspension::default(),
            status: Changed::new(Status::Stopped(StoppedReason::Entry)),
            vm,
            _world: world,
        };
        let mutex = Arc::new(UnpoisonedMutex::new(debuggee));

        // Spawn another thread to run the program
        let d = mutex.clone();
        util::spawn_thread("vm", move || Self::run(d));

        Ok(mutex)
    }

    /// Update state according to a DAP request
    pub fn handle_request(
        &mut self,
        request: Request,
        output: &mut ServerOutput,
    ) -> Result<(), RequestError> {
        // Every command must provide a response.
        //
        // It'd be nice to force this statically (e.g. by returning the command
        // and calling respond() in a single location), but some commands need
        // additional actions after the response. This is the simplest control
        // flow I could find.
        match &request.command {
            // These are handled by the parent
            Command::Initialize(_)
            | Command::Launch(_)
            | Command::ConfigurationDone {}
            | Command::Disconnect(_) => {
                unreachable!("session command handled by debuggee");
            }

            // Debug control commands
            Command::Continue(_) => {
                self.continue_();
                output.respond(request.success(ResponseBody::Continue(
                    ContinueResponse {
                        all_threads_continued: None,
                    },
                )))?;
            }
            Command::Next(_) => {
                self.next();
                output.respond(request.success(ResponseBody::Next))?;
            }
            Command::Pause(_) => {
                self.pause();
                output.respond(request.success(ResponseBody::Pause))?;
            }
            Command::Scopes(scopes) => {
                let body = ResponseBody::Scopes(self.scopes(scopes));
                output.respond(request.success(body))?;
            }
            Command::SetBreakpoints(breakpoints) => {
                let body = ResponseBody::SetBreakpoints(
                    self.set_breakpoints(breakpoints),
                );
                output.respond(request.success(body))?;
            }
            Command::StackTrace(_) => {
                // We don't check the params, just always return all frames
                let body = ResponseBody::StackTrace(self.stack_trace());
                output.respond(request.success(body))?;
            }
            Command::StepIn(_) => {
                // Function calls are just instructions, so Step In is the same
                // as executing the CALL under the cursor
                self.next();
                output.respond(request.success(ResponseBody::StepIn))?;
            }
            Command::StepOut(_) => {
                self.step_out();
                output.respond(request.success(ResponseBody::StepOut))?;
            }
            Command::Terminate(_) => {
                self.quit();
                output.respond(request.success(ResponseBody::Terminate))?;
            }
            Command::Threads {} => {
                let body = ResponseBody::Threads(ThreadsResponse {
                    threads: vec![Thread {
                        id: THREAD_ID,
                        name: "main".into(),
                    }],
                });
                output.respond(request.success(body))?;
            }
            Command::Variables(variables) => {
                let variables = self.variables(variables);
                output.respond(
                    request.success(ResponseBody::Variables(variables)),
                )?;
            }
            command => {
                warn!(?command, "Unknown command");
                return Err(RequestError::UnknownCommand(Box::new(
                    command.clone(),
                )));
            }
        }

        // Check if the execution status changed and notify the developer tool
        // if so. This won't be called if there are any errors above. Could be
        // a problem but I'm being lazy.
        self.report_status(output)?;
        Ok(())
    }

    /// Notify the development tool of the current execution status
    ///
    /// If the current status hasn't changed, do nothing.
    pub fn report_status(
        &mut self,
        output: &mut ServerOutput,
    ) -> Result<(), ServerError> {
        if !self.status.changed() {
            return Ok(());
        }

        let status = self.status.get();
        // Wipe out suspension state whenever we're running, so it will be
        // fresh on the next pause. Resetting on run is better than resetting on
        // pause, because the VM can pause itself (via step or breakpoint), but
        // it can't start itself.
        //
        // It may be possible for this to miss running states and not invalidate
        // when it should. I don't feel like working around that right now.
        if status.is_running() {
            self.suspension = Suspension::default();
        }

        let event = match &status {
            Status::Execute | Status::ExecuteOne => {
                Event::Continued(ContinuedEventBody {
                    thread_id: THREAD_ID,
                    all_threads_continued: None,
                })
            }
            Status::Stopped(reason) => Event::Stopped(StoppedEventBody {
                reason: reason.into(),
                description: None,
                thread_id: Some(THREAD_ID),
                preserve_focus_hint: None,
                text: None,
                all_threads_stopped: Some(true),
                hit_breakpoint_ids: if let StoppedReason::Breakpoint(ids) =
                    reason
                {
                    Some(ids.iter().map(|id| id.0.into()).collect())
                } else {
                    None
                },
            }),
            Status::Terminate => {
                Event::Exited(ExitedEventBody { exit_code: 0 })
            }
        };
        debug!(?event, "Sending event");
        output.send_event(event)?;
        self.status.reset_changed();
        Ok(())
    }

    /// Run the VM
    ///
    /// This should be called in a background thread.
    fn run(mutex: DebuggeeMutex) {
        loop {
            // We hold one guard the whole time, but it will be released
            // whenever we're blocked on the condvar.
            let mut debuggee = mutex.lock();

            // If the VM has ended on its own, mark that in our state
            if debuggee.vm.is_terminated() {
                debuggee.status.set(Status::Terminate);
            }

            let mut sleep = false;
            let result = match debuggee.status.get() {
                Status::Execute => debuggee.vm.execute_next(),
                Status::ExecuteOne => {
                    let result = debuggee.vm.execute_next();
                    debuggee.status.set(Status::Stopped(StoppedReason::Step));
                    result
                }
                Status::Stopped(_) => {
                    // Throttle the thread while paused
                    sleep = true;
                    Ok(())
                }
                Status::Terminate => break,
            };

            // Runtime errors are fatal, so exit
            if let Err(error) = result {
                error!("{error:#}");
                debuggee.status.set(Status::Terminate);
                break;
            }

            // Find breakpoint(s) on the current instruction
            let current = debuggee.vm.current_instruction_pointer();
            if debuggee.status.get().is_running() {
                let breakpoints = debuggee
                    .breakpoints
                    .values()
                    .filter(|bp| current == Some(bp.instruction))
                    .map(|bp| bp.id)
                    .collect::<Vec<_>>();
                if !breakpoints.is_empty() {
                    debuggee.status.set(Status::Stopped(
                        StoppedReason::Breakpoint(breakpoints),
                    ));
                }
            }
            if sleep {
                drop(debuggee); // Release the lock first!!
                thread::sleep(Duration::from_millis(100));
            }
        }
        info!("Terminated VM thread");
    }

    /// Disable the `paused` flag
    ///
    /// If already running, do nothing.
    fn continue_(&mut self) {
        self.status.set(Status::Execute);
    }

    /// Execute the next instruction
    fn next(&mut self) {
        self.status.set(Status::ExecuteOne);
    }

    /// Enable the `paused` flag
    ///
    /// If already paused, do nothing.
    fn pause(&mut self) {
        self.status.set(Status::Stopped(StoppedReason::Pause));
    }

    /// Terminate the VM
    fn quit(&mut self) {
        self.status.set(Status::Terminate);
    }

    /// Step out of the current function call, discarding its stack frame
    ///
    /// This effectively steps "back" to the location where the function was
    /// called. If at the root stack frame, do nothing.
    fn step_out(&mut self) {
        // TODO we return to the CALL but don't replace the fn/args temps
        let _ = self.vm.pop_frame();
        self.status.set(Status::Stopped(StoppedReason::Step));
    }

    /// Set some breakpoints
    fn set_breakpoints(
        &mut self,
        arguments: &SetBreakpointsArguments,
    ) -> SetBreakpointsResponse {
        let source_id = arguments.source.path.as_ref().and_then(|path| {
            self.vm.world().program().source_id(Path::new(path))
        });
        // Map each line to an instruction
        let breakpoints = arguments
            .breakpoints
            .iter()
            .flatten()
            .map(|bp| {
                if let Some(source_id) = source_id
                    && let Some(id) = self.set_breakpoint(source_id, bp.line)
                {
                    dap::types::Breakpoint {
                        id: Some(id.0.into()),
                        verified: true,
                        ..Default::default()
                    }
                } else {
                    // Breakpoint wasn't set
                    dap::types::Breakpoint {
                        id: None,
                        verified: true,
                        ..Default::default()
                    }
                }
            })
            .collect();

        SetBreakpointsResponse { breakpoints }
    }

    /// Set a breakpoint on a source line
    ///
    /// Return `None` if the line doesn't map to an instruction.
    fn set_breakpoint(
        &mut self,
        source_id: SourceId,
        line: i64,
    ) -> Option<BreakpointId> {
        let line: u32 = line.try_into().ok()?;
        let instruction = self
            .vm
            .world()
            .program()
            .find_instruction(source_id, line)?;
        let id = self.next_breakpoint_id.increment();
        self.breakpoints.insert(id, Breakpoint { id, instruction });
        Some(id)
    }

    /// Get scopes for a frame
    fn scopes(&mut self, arguments: &ScopesArguments) -> ScopesResponse {
        let frame_id: FrameId = arguments.frame_id.into();
        let frame_index = frame_id.to_index();
        let captures = self.vm.frame_captures(frame_index);
        let locals = self.vm.frame_locals(frame_index);

        let scopes = vec![
            Scope {
                name: "Captures".into(),
                presentation_hint: Some(ScopePresentationhint::Locals),
                variables_reference: self
                    .suspension
                    .insert_variables(VariablesPointer::Captures { frame_id }),
                named_variables: captures.map(|cap| cap.len() as i64),
                ..Default::default()
            },
            Scope {
                name: "Locals".into(),
                presentation_hint: Some(ScopePresentationhint::Locals),
                variables_reference: self
                    .suspension
                    .insert_variables(VariablesPointer::Locals { frame_id }),
                named_variables: Some(locals.len() as i64),
                ..Default::default()
            },
            Scope {
                name: "Temporaries".into(),
                // temps are basically registers
                presentation_hint: Some(ScopePresentationhint::Registers),
                variables_reference: self
                    .suspension
                    .insert_variables(VariablesPointer::Temps),
                indexed_variables: Some(self.vm.temps().len() as i64),
                ..Default::default()
            },
        ];
        ScopesResponse { scopes }
    }

    /// Generate a stack trace in DAP format
    ///
    /// Frames will be cached for scopes requests.
    fn stack_trace(&mut self) -> StackTraceResponse {
        let sources = self.vm.world().program().sources();
        let stack_trace = self.vm.stack_trace();
        let stack_frames = stack_trace
            .into_iter()
            .map(|frame| {
                let (source, line, column) = frame
                    .location
                    .map(|span| {
                        let source = sources.get(span.source_id);
                        let dap_source = dap::types::Source {
                            name: Some(source.name().into()),
                            path: source
                                .path()
                                .map(|path| path.display().to_string()),
                            ..Default::default()
                        };
                        // Map to lines/columns
                        let (line, column) =
                            source.to_position(span.start_offset).unwrap();
                        (Some(dap_source), line.into(), column.into())
                    })
                    .unwrap_or((None, 0, 0));
                dap::types::StackFrame {
                    id: FrameId::from_index(frame.index).0,
                    name: frame.name,
                    source,
                    line,
                    column,
                    ..Default::default()
                }
            })
            // DAP puts the most recent call *first*. Do this *after* mapping
            // the stack trace so the indexes used on each frame map what the
            // VM returns.
            .rev()
            .collect();
        StackTraceResponse {
            stack_frames,
            total_frames: None,
        }
    }

    /// Load a variable set
    fn variables(
        &mut self,
        arguments: &VariablesArguments,
    ) -> VariablesResponse {
        // Ignoring other args for now: filter/start/count/format
        let variables = self
            .suspension
            .variables
            .get(&arguments.variables_reference)
            .cloned()
            .map(|pointer| match pointer {
                VariablesPointer::Array(array) => to_variables(
                    &mut self.suspension,
                    array
                        .iter()
                        .enumerate()
                        .map(|(i, element)| (i.to_string(), element)),
                ),
                VariablesPointer::Captures { frame_id } => {
                    // Captures accessible on a frame
                    let captures = self
                        .vm
                        .frame_captures(frame_id.to_index())
                        .unwrap_or_default();
                    to_variables(
                        &mut self.suspension,
                        captures.iter().map(|value| {
                            (value.identifier.to_string(), &value.value)
                        }),
                    )
                }
                VariablesPointer::Function(function) => {
                    // Captures accessible on a function value
                    let captures = function.captures().unwrap_or_default();
                    to_variables(
                        &mut self.suspension,
                        captures.iter().map(|value| {
                            (value.identifier.to_string(), &value.value)
                        }),
                    )
                }
                VariablesPointer::Locals { frame_id } => {
                    let locals = self.vm.frame_locals(frame_id.to_index());
                    to_variables(
                        &mut self.suspension,
                        locals.iter().map(|value| {
                            (value.identifier.to_string(), &value.value)
                        }),
                    )
                }
                VariablesPointer::Object(object) => to_variables(
                    &mut self.suspension,
                    object.iter().map(|(name, value)| (name.clone(), value)),
                ),
                VariablesPointer::Temps => to_variables(
                    &mut self.suspension,
                    self.vm
                        .temps()
                        .iter()
                        .rev() // Put the top value first
                        .enumerate()
                        .map(|(i, value)| {
                            let name = if i == 0 {
                                "active".into()
                            } else {
                                format!("-{i}")
                            };
                            (name, value)
                        }),
                ),
            })
            .unwrap_or_default();
        VariablesResponse { variables }
    }
}

/// Map a single value to a debug variable
///
/// If the value is inspectable, insert it into the variables reference map.
fn value_to_variable(
    suspension: &mut Suspension,
    name: String,
    value: &Value,
) -> Variable {
    let value_string = format!("{value}");
    let type_field = Some(value.type_().to_string());

    // Some value types are drillable
    match value {
        Value::Array(array) => {
            let variables_reference = suspension
                .insert_variables(VariablesPointer::Array(array.clone()));
            Variable {
                name,
                value: value_string,
                type_field,
                variables_reference,
                indexed_variables: Some(array.len() as i64),
                ..Default::default()
            }
        }
        Value::Object(object) => {
            let variables_reference = suspension
                .insert_variables(VariablesPointer::Object(object.clone()));
            Variable {
                name,
                value: value_string,
                type_field,
                variables_reference,
                named_variables: Some(object.len() as i64),
                ..Default::default()
            }
        }
        // Only user functions can be inspected
        Value::Function(function)
            if let Some(captures) = function.captures() =>
        {
            let variables_reference = suspension
                .insert_variables(VariablesPointer::Function(function.clone()));
            Variable {
                name,
                value: value_string,
                type_field,
                variables_reference,
                named_variables: Some(captures.len() as i64),
                ..Default::default()
            }
        }
        _ => Variable {
            name,
            value: value_string,
            type_field,
            ..Default::default()
        },
    }
}

/// Map a list of named values to debug variables
fn to_variables<'a>(
    suspension: &mut Suspension,
    values: impl Iterator<Item = (String, &'a Value)>,
) -> Vec<Variable> {
    values
        .map(|(name, value)| value_to_variable(suspension, name, value))
        .collect()
}

/// State that gets invalidated whenever the VM unpauses
#[derive(Default)]
struct Suspension {
    /// All accessed variable sets, across all frames/scopes
    ///
    /// When a variable set is referenced for the first time in a response, it
    /// gets a unique ID and the pointer to the set is stored here. When
    /// possible, a cheap ID is stored and "derefenced" when the variable
    /// set is requested. For inspectable values (objects, etc.) though,
    /// it's easiest to just store the whole value. Reference counting!!
    variables: HashMap<i64, VariablesPointer>,
}

impl Suspension {
    /// Insert a new variables pointer into the cache
    ///
    /// The variables aren't fetched yet; just the pointer is stored. Return its
    /// unique ID.
    fn insert_variables(&mut self, pointer: VariablesPointer) -> i64 {
        // If a pointer is already there, just return it. This is icky yucky
        // O(n) but n is actually really small
        if let Some(id) = self
            .variables
            .iter()
            .find_map(|(id, p)| (*p == pointer).then_some(*id))
        {
            return id;
        }

        // 0 is a special ID, so start at 1
        let id = (self.variables.len() + 1) as i64;
        self.variables.insert(id, pointer);
        id
    }
}

/// A key pointing to a specific set of variables
///
/// This is a descriptor for how to fetch the variables from the VM state.
#[derive(Clone, Debug, PartialEq)]
enum VariablesPointer {
    /// Get the elements of an array
    Array(Array),
    /// Closure captures for a function frame
    ///
    /// The frame *should* point to a function frame, but if it points to a
    /// module frame the captures will just be empty.
    Captures { frame_id: FrameId },
    /// Get the closures of a function on the stack
    Function(Function),
    /// Locals for a stack frame (includes arguments)
    Locals { frame_id: FrameId },
    /// Get the properties of an object
    Object(Object),
    /// Temps for *all* frames
    ///
    /// The VM doesn't delineate temps by VM. Maybe worth doing...
    Temps,
}

/// Newtype for stack frame IDs
///
/// Each stack frame gets a unique ID *within a single suspension*. This uses
/// each frame's index within the stack as a unique ID. This works because the
/// stack can't change during a suspension.
#[derive(Copy, Clone, Debug, PartialEq)]
struct FrameId(i64);

impl FrameId {
    /// Convert a **most-recent-last** index to a frame ID
    fn from_index(index: usize) -> Self {
        Self(index as i64)
    }

    /// Convert this ID to an index into the stack trace
    ///
    /// This is a **most-recent-last index**, so `0` refers to the *oldest*
    /// call.
    fn to_index(self) -> usize {
        self.0 as usize
    }
}

impl From<i64> for FrameId {
    fn from(value: i64) -> Self {
        Self(value)
    }
}

/// VM run/pause status
#[derive(Debug)]
enum Status {
    /// Do all execution fast zoom
    Execute,
    /// Execute a single instruction, then pause
    ExecuteOne,
    /// Do not do an execution
    ///
    /// Includes the reason why execution was paused.
    Stopped(StoppedReason),
    /// Terminate the VM and exit its thread
    Terminate,
}

impl Status {
    fn is_running(&self) -> bool {
        match self {
            Status::Execute | Status::ExecuteOne => true,
            Status::Stopped(_) | Status::Terminate => false,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
enum StoppedReason {
    Breakpoint(Vec<BreakpointId>),
    Entry,
    Pause,
    Step,
}

impl From<&StoppedReason> for StoppedEventReason {
    fn from(value: &StoppedReason) -> Self {
        match value {
            StoppedReason::Breakpoint(_) => StoppedEventReason::Breakpoint,
            StoppedReason::Entry => StoppedEventReason::Entry,
            StoppedReason::Pause => StoppedEventReason::Pause,
            StoppedReason::Step => StoppedEventReason::Step,
        }
    }
}

/// Tell the VM to pause when it reaches a specific instruction
#[derive(Clone, Debug)]
struct Breakpoint {
    id: BreakpointId,
    instruction: InstructionPointer,
}

/// Unique ID for a breakpoint
///
/// Each breakpoint gets an ID unique to the *session*. This lets the
/// development tool make further changes to the breakpoint.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
struct BreakpointId(u16);

impl BreakpointId {
    /// Increment this ID, returning the previous value
    fn increment(&mut self) -> BreakpointId {
        let id = *self;
        self.0 += 1;
        id
    }
}
