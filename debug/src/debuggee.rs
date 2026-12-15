//! The debuggee is the running program being debugged

use crate::{
    RequestError, ServerOutput,
    util::{self, UnpoisonedMutex},
};
use dap::{
    errors::ServerError,
    events::{ContinuedEventBody, Event, ExitedEventBody, StoppedEventBody},
    requests::{Command, Request, ScopesArguments, VariablesArguments},
    responses::{
        ContinueResponse, ResponseBody, ScopesResponse, SetBreakpointsResponse,
        StackTraceResponse, ThreadsResponse, VariablesResponse,
    },
    types::{
        Scope, ScopePresentationhint, StoppedEventReason, Thread, Variable,
    },
};
use petitscript::{
    Engine, Exports, Program, Source, Value, VirtualMachine, error::StackValue,
    value::Number,
};
use std::{
    collections::HashMap,
    fmt::{self, Display},
    panic,
    path::PathBuf,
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
static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    Engine::builder()
        .with_stdlib()
        .with_native_module("math", exports)
        .build()
});

pub type DebuggeeMutex = Arc<UnpoisonedMutex<Debuggee>>;

/// VM being debugged
///
/// This stores the VM and extra state needed to manage it. This should be
/// stored within a [`DebuggeeMutex`] so it can be shared between the session
/// thread and the VM thread. All state management that relies on the debuggee
/// existing (which is everything after the session is launched) lives in here.
pub struct Debuggee {
    /// TODO
    breakpoints: HashMap<BreakpointId, Breakpoint>,
    /// Track the most recently reported pause/continue status
    ///
    /// This makes it easy to detect when this changes so we can send
    /// corresponding events to the development tool.
    last_reported_status: Status,
    /// Next breakpoint ID to hand out
    next_breakpoint_id: BreakpointId,
    /// State that's wiped out whenever the VM unpauses
    suspension: Suspension,
    /// Execution status
    status: Status,
    /// Spawned program
    vm: VirtualMachine,
}

impl Debuggee {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    pub fn launch(path: PathBuf) -> Result<DebuggeeMutex, petitscript::Error> {
        let _span = info_span!("", path = %path.display()).entered();
        let program = Source::file(path)
            .map_err(petitscript::Error::from)
            .and_then(|source| {
                Program::parse_asm(source).map_err(petitscript::Error::from)
            })
            .inspect_err(|error| error!(%error, "Error parsing program"))?;
        info!("Parsed program");
        let world = ENGINE.instantiate(program);
        let vm = world.spawn();
        let debuggee = Debuggee {
            breakpoints: HashMap::new(),
            // Debuggers assume the program starts running
            last_reported_status: Status::Execute,
            next_breakpoint_id: BreakpointId(0),
            suspension: Suspension::default(),
            status: Status::Stopped(StoppedReason::Entry),
            vm,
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
                // Assembly programs are single-source, so we don't need to
                // check the source location
                let breakpoints: Vec<Breakpoint> = breakpoints
                    .breakpoints
                    .iter()
                    .flatten()
                    .map(|bp| {
                        Breakpoint::new(
                            self.next_breakpoint_id.increment(),
                            bp.line.try_into().expect("TODO"),
                        )
                    })
                    .collect();
                // Reply with the created breakpoints
                self.set_breakpoints(breakpoints.clone());
                output.respond(request.success(
                    ResponseBody::SetBreakpoints(SetBreakpointsResponse {
                        breakpoints:
                            breakpoints.into_iter().map(From::from).collect(),
                    }),
                ))?;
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
    /// If the current status is the same as the last reported status, do
    /// nothing.
    pub fn report_status(
        &mut self,
        output: &mut ServerOutput,
    ) -> Result<(), ServerError> {
        if self.last_reported_status == self.status {
            return Ok(());
        }

        // Wipe out suspension state whenever we're running, so it will be
        // fresh on the next pause. Resetting on run is better than resetting on
        // pause, because the VM can pause itself (via step or breakpoint), but
        // it can't start itself.
        //
        // It may be possible for this to miss running states and not invalidate
        // when it should. I don't feel like working around that right now.
        if self.status.is_running() {
            self.suspension = Suspension::default();
        }

        let event = match self.status {
            Status::Execute | Status::ExecuteOne => {
                Event::Continued(ContinuedEventBody {
                    thread_id: THREAD_ID,
                    all_threads_continued: None,
                })
            }
            Status::Panicked => {
                // TODO Exited doesn't seem right - Zed keeps showing
                // continue/pause shit
                // TODO can we report the panic message somehow?
                Event::Exited(ExitedEventBody { exit_code: 1 })
            }
            Status::Stopped(reason) => Event::Stopped(StoppedEventBody {
                reason: reason.into(),
                description: None,
                thread_id: Some(THREAD_ID),
                preserve_focus_hint: None,
                text: None,
                all_threads_stopped: Some(true),
                hit_breakpoint_ids: None,
            }),
            Status::Terminate => {
                Event::Exited(ExitedEventBody { exit_code: 0 })
            }
        };
        debug!(?event, "Sending event");
        output.send_event(event)?;
        self.last_reported_status = self.status;
        Ok(())
    }

    /// Run the VM
    ///
    /// This should be called in a background thread.
    fn run(mutex: DebuggeeMutex) {
        // Catch panics in the VM so we can report them
        let result = panic::catch_unwind(|| {
            loop {
                // We hold one guard the whole time, but it will be released
                // whenever we're blocked on the condvar.
                let mut debuggee = mutex.lock();

                // If the VM has ended on its own, mark that in our state
                if debuggee.vm.is_terminated() {
                    debuggee.status = Status::Terminate;
                }

                let result = match debuggee.status {
                    Status::Execute => debuggee.vm.execute_next(),
                    Status::ExecuteOne => {
                        let result = debuggee.vm.execute_next();
                        debuggee.status = Status::Stopped(StoppedReason::Step);
                        result
                    }
                    // If we're in this status, we've already panicked
                    Status::Panicked => break,
                    Status::Stopped(_) => {
                        // Throttle the thread while paused
                        drop(debuggee); // Release the lock first!!
                        thread::sleep(Duration::from_millis(100));
                        Ok(())
                    }
                    Status::Terminate => break,
                };

                if let Err(error) = result {
                    error!("{error:#}");
                }
            }
        });

        if result.is_err() {
            // TODO is the panic printed anywhere?
            error!("VM panicked");
            let mut debuggee = mutex.lock();
            debuggee.status = Status::Panicked;
        }

        info!("Terminated");
    }

    /// Disable the `paused` flag
    ///
    /// If already running, do nothing.
    fn continue_(&mut self) {
        self.status = Status::Execute;
    }

    /// Execute the next instruction
    fn next(&mut self) {
        self.status = Status::ExecuteOne;
    }

    /// Enable the `paused` flag
    ///
    /// If already paused, do nothing.
    fn pause(&mut self) {
        self.status = Status::Stopped(StoppedReason::Pause);
    }

    /// Terminate the VM
    fn quit(&mut self) {
        self.status = Status::Terminate;
    }

    /// Step out of the current function call, discarding its stack frame
    ///
    /// This effectively steps "back" to the location where the function was
    /// called. If at the root stack frame, do nothing.
    fn step_out(&mut self) {
        // TODO
    }

    /// Set some breakpoints
    fn set_breakpoints(&mut self, breakpoints: Vec<Breakpoint>) {
        for bp in breakpoints {
            // TODO ignore duplicate breakpoints - communicate that to caller
            info!(breakpoint = %bp, "Set breakpoint");
            self.breakpoints.insert(bp.id, bp);
        }
    }

    /// Get scopes for a frame
    fn scopes(&mut self, arguments: &ScopesArguments) -> ScopesResponse {
        let frame_id: FrameId = arguments.frame_id.into();
        let values = self.vm.frame_values(frame_id.to_index());
        let scopes = vec![
            Scope {
                name: "Arguments".into(),
                presentation_hint: Some(ScopePresentationhint::Arguments),
                variables_reference: self
                    .suspension
                    .insert_variables(VariablesPointer::Arguments { frame_id }),
                named_variables: Some(
                    values
                        .iter()
                        .filter(|value| {
                            matches!(value, StackValue::Argument { .. })
                        })
                        .count() as i64,
                ),
                ..Default::default()
            },
            Scope {
                name: "Locals".into(),
                presentation_hint: Some(ScopePresentationhint::Locals),
                variables_reference: self
                    .suspension
                    .insert_variables(VariablesPointer::Locals { frame_id }),
                named_variables: Some(
                    values
                        .iter()
                        .filter(|value| {
                            matches!(value, StackValue::Local { .. })
                        })
                        .count() as i64,
                ),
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
                    id: FrameId::from_index(frame.index).into(),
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
    fn variables(&self, arguments: &VariablesArguments) -> VariablesResponse {
        // TODO check other args
        let variables = self
            .suspension
            .variables
            .get(&arguments.variables_reference)
            .map(|pointer| match pointer {
                VariablesPointer::Arguments { frame_id } => {
                    let values = self.vm.frame_values(frame_id.to_index());
                    values
                        .into_iter()
                        .filter_map(|value| match value {
                            StackValue::Argument { name, value } => {
                                Some((name, value))
                            }
                            StackValue::Local { .. }
                            | StackValue::Temporary { .. } => None,
                        })
                        .map(|(name, value)| value_to_variable(name, value))
                        .collect()
                }
                VariablesPointer::Locals { frame_id } => {
                    let values = self.vm.frame_values(frame_id.to_index());
                    values
                        .into_iter()
                        .filter_map(|value| match value {
                            StackValue::Local { name, value } => {
                                Some((name, value))
                            }
                            StackValue::Argument { .. }
                            | StackValue::Temporary { .. } => None,
                        })
                        .map(|(name, value)| value_to_variable(name, value))
                        .collect()
                }
            })
            .unwrap_or_default();
        VariablesResponse { variables }
    }
}

fn value_to_variable(name: String, value: Value) -> Variable {
    Variable {
        name,
        value: format!("{value}"),
        type_field: Some(value.type_().to_string()),
        // TODO allow digging into arrays/objects
        ..Default::default()
    }
}

/// State that gets invalidated whenever the VM unpauses
#[derive(Default)]
struct Suspension {
    /// All accessed variable sets, across all frames/scopes
    ///
    /// When a variable set is referenced for the first time in a response, it
    /// gets a unique ID and the pointer to the set is stored here. The pointer
    /// is "dereferenced" when the set is requested.
    variables: HashMap<i64, VariablesPointer>,
}

impl Suspension {
    /// Insert a new variables pointer into the cache
    ///
    /// The variables aren't fetched yet; just the pointer is stored. Return its
    /// unique ID.
    fn insert_variables(&mut self, pointer: VariablesPointer) -> i64 {
        // 0 is a special ID, so start at 1
        // TODO dedupe - don't store the same pointer twice
        let id = (self.variables.len() + 1) as i64;
        self.variables.insert(id, pointer);
        id
    }
}

/// A key pointing to a specific set of variables
///
/// This is a descriptor for how to fetch the variables from the VM state.
enum VariablesPointer {
    /// Arguments for a function call
    Arguments { frame_id: FrameId },
    /// Locals for a stack frame
    Locals { frame_id: FrameId },
}

/// Newtype for stack frame IDs
///
/// Each stack frame gets a unique ID *within a single suspension*. This uses
/// each frame's index within the stack as a unique ID. This works because the
/// stack can't change during a suspension.
#[derive(Copy, Clone, Debug)]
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

impl From<FrameId> for i64 {
    fn from(value: FrameId) -> Self {
        value.0
    }
}

/// VM run/pause status
#[derive(Copy, Clone, Debug, PartialEq)]
pub enum Status {
    /// Do all execution fast zoom
    Execute,
    /// Execute a single instruction, then pause
    ExecuteOne,
    /// VM panicked
    ///
    /// We can't execute anymore, but can still inspect state.
    Panicked,
    /// Do not do an execution
    ///
    /// Includes the reason why execution was paused.
    Stopped(StoppedReason),
    /// Terminate the VM and exit its thread
    Terminate,
}
impl Status {
    fn is_running(self) -> bool {
        match self {
            Status::Execute | Status::ExecuteOne => true,
            Status::Panicked | Status::Stopped(_) | Status::Terminate => false,
        }
    }
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub enum StoppedReason {
    Entry,
    Pause,
    Step,
}

impl From<StoppedReason> for StoppedEventReason {
    fn from(value: StoppedReason) -> Self {
        match value {
            StoppedReason::Entry => StoppedEventReason::Entry,
            StoppedReason::Pause => StoppedEventReason::Pause,
            StoppedReason::Step => StoppedEventReason::Step,
        }
    }
}

/// TODO
#[derive(Clone, Debug)]
struct Breakpoint {
    id: BreakpointId,
    line: u32,
}

impl Breakpoint {
    fn new(id: BreakpointId, line: u32) -> Self {
        Self { id, line }
    }
}

impl Display for Breakpoint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "id={} line={}", self.id.0, self.line)
    }
}

impl From<Breakpoint> for dap::types::Breakpoint {
    /// Convert to a DAP breakpoint
    fn from(bp: Breakpoint) -> Self {
        dap::types::Breakpoint {
            id: Some(bp.id.0.into()),
            verified: true,
            message: None,
            source: None, // TODO
            line: Some(bp.line.into()),
            column: None,
            end_line: None,
            end_column: None,
            instruction_reference: None,
            offset: None,
        }
    }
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
