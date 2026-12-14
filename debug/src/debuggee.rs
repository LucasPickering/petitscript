//! The debuggee is the running program being debugged

use crate::{
    RequestError, ServerOutput,
    util::{self, UnpoisonedMutex},
};
use dap::{
    errors::ServerError,
    events::{ContinuedEventBody, Event, ExitedEventBody, StoppedEventBody},
    requests::{Command, Request},
    responses::{
        ContinueResponse, ResponseBody, ScopesResponse, SetBreakpointsResponse,
        StackTraceResponse, ThreadsResponse, VariablesResponse,
    },
    types::{Scope, StoppedEventReason, Thread, Variable},
};
use petitscript::{
    Engine, Exports, Program, Source, VirtualMachine, value::Number,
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
            Command::Scopes(_) => {
                let scopes = ScopesResponse {
                    scopes: vec![Scope {
                        name: "TODO".into(),
                        presentation_hint: None, // TODO include this?
                        variables_reference: 0,  // TODO
                        named_variables: Some(0),
                        indexed_variables: Some(0), // TODO
                        ..Default::default()
                    }],
                };
                output
                    .respond(request.success(ResponseBody::Scopes(scopes)))?;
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
            Command::Variables(_) => {
                let variables = VariablesResponse {
                    variables: vec![Variable {
                        name: "TODO".into(),
                        value: "TODO".into(),
                        presentation_hint: None, // TODO
                        // TODO include these for objects/arrays
                        variables_reference: 0,
                        named_variables: None,
                        indexed_variables: None,
                        ..Default::default()
                    }],
                };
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

    /// Generate a stack trace in DAP format
    fn stack_trace(&self) -> StackTraceResponse {
        let sources = self.vm.world().program().sources();
        let stack_trace = self.vm.stack_trace();
        let stack_frames = stack_trace
            .into_iter()
            .rev() // DAP puts the most recent call *first*
            .enumerate()
            .map(|(i, frame)| {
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
                    // Indexes will inherently be stable IDs because frames
                    // can't be reordered. These need to be unique across
                    // threads, but PS is single-threaded!
                    id: i as i64,
                    name: frame.name,
                    source,
                    line,
                    column,
                    ..Default::default()
                }
            })
            .collect();
        StackTraceResponse {
            stack_frames,
            total_frames: None,
        }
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
