//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

use crate::ENGINE;
use dap::{
    errors::ServerError,
    events::{ContinuedEventBody, Event, StoppedEventBody},
    requests::{Command, Request},
    responses::{
        ContinueResponse, Response, ResponseBody, SetBreakpointsResponse,
        StackTraceResponse, ThreadsResponse,
    },
    types::{Capabilities, StoppedEventReason, Thread},
};
use petitscript::{Program, Source, VirtualMachine, error::RuntimeError};
use std::{
    collections::HashMap,
    fmt::{self, Display},
    io::{BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    ops::{ControlFlow, Deref, DerefMut},
    path::PathBuf,
    sync::{Arc, Condvar, Mutex, MutexGuard},
    thread,
};
use tracing::{debug, error, info, info_span, warn};

/// Thread ID used for all PS "threads"
///
/// PS is single-threaded, so we don't need to actually track threads. Each
/// program just has a main thread.
const THREAD_ID: i64 = 0;

/// Start a Debug Adapter Protocol TCP server
///
/// This supports one client at a time. Each client specifies a PetitScript
/// assembly file to execute.
///
/// <https://microsoft.github.io/debug-adapter-protocol/>
///
/// # Panics
///
/// Panic for server errors because stack traces are helpful.
pub fn debug(host: String, port: u16) {
    // TODO return results instead
    // Spawn a TCP socket to listen for connections
    let addr = format!("{host}:{port}");
    info!(%addr, "Listening for connections");
    let listener = TcpListener::bind(addr).unwrap();

    // Spawn each client on a thread so we can handle multiple at once
    for incoming in listener.incoming() {
        let stream = incoming.unwrap();
        thread::spawn(move || {
            // TODO make sure this span is inherited by child threads?
            let peer_addr = stream.peer_addr().unwrap();
            let _enter = info_span!("", client = %peer_addr).entered();
            info!("Connected");
            DapSession::new(stream).run();
        });
    }
}

/// One client-server DAP session
///
/// Each session is single-use. It runs one program and exits.
struct DapSession {
    /// Next breakpoint ID to hand out
    next_breakpoint_id: BreakpointId,
    server: Server,
    /// VM being debugged
    ///
    /// `None` only during init. Commands other than `launch` will fail if this
    /// is not populated.
    debuggee: Option<Debuggee>,
}

impl DapSession {
    fn new(stream: TcpStream) -> Self {
        // The stream is bi-directional, so we can just clone it for
        // read/write. Docs don't say what could cause a failure
        let read = stream.try_clone().expect("clone should succeed");
        let write = stream;
        let server = Server::new(BufReader::new(read), BufWriter::new(write));
        Self {
            next_breakpoint_id: BreakpointId(0),
            server,
            debuggee: None,
        }
    }

    /// Generate a new breakpoint ID
    fn next_breakpoint_id(&mut self) -> BreakpointId {
        let id = self.next_breakpoint_id;
        self.next_breakpoint_id.0 += 1;
        id
    }

    /// Listen for messages and update program state accordingly
    fn run(mut self) {
        while let Some(request) = self.server.poll_request().unwrap() {
            // Add attach the request ID to inner traces
            let _enter =
                info_span!("request", request_seq = request.seq).entered();
            match self.handle_request(&request) {
                Ok(ControlFlow::Continue(())) => {}
                Ok(ControlFlow::Break(())) => break,
                Err(error) => {
                    error!(%error, ?request, "Error handling request");
                    let response = request.error(&error.to_string());
                    if let Err(error) = self.server.respond(response) {
                        // oopsies...
                        error!(%error, "Error sending error response");
                    }
                }
            }
        }
        info!("Disconnected");
    }

    /// Handle a single request
    ///
    /// This will handle success responses itself, but error responses will
    /// be propagated up to be sent by the parent. This makes error handling
    /// less verbose.
    fn handle_request(
        &mut self,
        request: &Request,
    ) -> Result<ControlFlow<()>, MessageError> {
        let started_paused = self.is_paused();

        debug!(?request, "Handling request");
        // Every command must provide a response.
        //
        // It'd be nice to force this statically (e.g. by returning the command
        // and calling respond() in a single location), but some commands need
        // additional actions after the response. This is the simplest control
        // flow I could find.
        match &request.command {
            // Init commands
            Command::Initialize(_) => {
                let body = ResponseBody::Initialize(Capabilities {
                    supports_configuration_done_request: Some(true),
                    ..Default::default()
                });
                self.respond(request, body)?;
                self.server.send_event(Event::Initialized)?;
            }
            Command::Launch(launch) => {
                // TODO no unwrap
                let path = launch
                    .additional_data
                    .as_ref()
                    .expect("missing launch data")["program"]
                    .as_str()
                    .unwrap();
                // Parse the program and start a VM
                let state = Debuggee::launch(path.into())?;
                self.debuggee = Some(state);
                self.respond(request, ResponseBody::Launch)?;
            }
            Command::ConfigurationDone {} => {
                self.respond(request, ResponseBody::ConfigurationDone)?;
            }
            Command::Disconnect(_) => {
                // TODO check params: restart and terminate_debuggee
                self.respond(request, ResponseBody::Disconnect)?;
                return Ok(ControlFlow::Break(()));
            }

            // Debug control commands
            Command::Continue(_) => {
                self.debuggee()?.continue_();
                self.respond(
                    request,
                    ResponseBody::Continue(ContinueResponse {
                        all_threads_continued: None,
                    }),
                )?;
            }
            Command::Next(_) => {
                self.debuggee()?.next();
                self.respond(request, ResponseBody::Next)?;
            }
            Command::Pause(_) => {
                self.debuggee()?.pause();
                self.respond(request, ResponseBody::Pause)?;
            }
            Command::SetBreakpoints(breakpoints) => {
                // Assembly programs are single-source, so we don't need to
                // check the source location
                let breakpoints: Vec<Breakpoint> = breakpoints
                    .breakpoints
                    .iter()
                    .map(|_| Breakpoint::new(self.next_breakpoint_id(), 0))
                    .collect();
                // Reply with the created breakpoints
                self.debuggee()?.set_breakpoints(breakpoints.clone());
                self.respond(
                    request,
                    ResponseBody::SetBreakpoints(SetBreakpointsResponse {
                        breakpoints: breakpoints
                            .into_iter()
                            .map(From::from)
                            .collect(),
                    }),
                )?;
            }
            Command::StackTrace(_) => {
                // We don't check the params, just always return all frames
                let stack_trace = self.debuggee()?.state().vm.stack_trace();
                let response = ResponseBody::StackTrace(StackTraceResponse {
                    stack_frames: stack_trace
                        .into_iter()
                        .map(|frame| dap::types::StackFrame {
                            id: 0, // TODO
                            name: frame.name,
                            source: None,
                            line: 1,   // TODO
                            column: 1, // TODO
                            end_line: None,
                            end_column: None,
                            can_restart: None,
                            instruction_pointer_reference: None,
                            module_id: None,
                            presentation_hint: None,
                        })
                        .collect(),
                    total_frames: None,
                });
                self.respond(request, response)?;
            }
            Command::StepIn(_) => {
                // Function calls are just instructions, so Step In is the same
                // as executing the CALL under the cursor
                self.debuggee()?.next();
                self.respond(request, ResponseBody::StepIn)?;
            }
            Command::StepOut(_) => {
                self.debuggee()?.step_out();
                self.respond(request, ResponseBody::StepOut)?;
            }
            Command::Threads {} => self.respond(
                request,
                ResponseBody::Threads(ThreadsResponse {
                    threads: vec![Thread {
                        id: THREAD_ID,
                        name: "main".into(),
                    }],
                }),
            )?,
            command => {
                warn!(?command, "Unknown command");
                return Err(MessageError::UnknownCommand(Box::new(
                    command.clone(),
                )));
            }
        }

        // If the pause state changed, send a message
        let paused_now = self.is_paused();
        if started_paused != paused_now {
            if paused_now {
                self.server.send_event(Event::Stopped(StoppedEventBody {
                    reason: StoppedEventReason::Pause,
                    description: None,
                    thread_id: Some(THREAD_ID),
                    preserve_focus_hint: None,
                    text: None,
                    all_threads_stopped: Some(true),
                    hit_breakpoint_ids: None,
                }))?;
            } else {
                self.server.send_event(Event::Continued(
                    ContinuedEventBody {
                        thread_id: THREAD_ID,
                        all_threads_continued: None,
                    },
                ))?;
            }
        }

        Ok(ControlFlow::Continue(()))
    }

    fn is_paused(&self) -> bool {
        self.debuggee
            .as_ref()
            .is_some_and(|debuggee| debuggee.state().paused)
    }

    /// Respond to a specific request with success
    fn respond(
        &mut self,
        request: &Request,
        body: ResponseBody,
    ) -> Result<(), ServerError> {
        let response = Response {
            request_seq: request.seq,
            success: true,
            message: None,
            body: Some(body),
            error: None,
        };
        self.server.respond(response)
    }

    /// Get a mutable reference to state
    ///
    /// The debuggee lives inside a mutex, so the returned state should be held
    /// as short as possible.
    fn debuggee(
        &mut self,
    ) -> Result<impl DerefMut<Target = Debuggee>, MessageError> {
        self.debuggee.as_mut().ok_or(MessageError::Uninitialized)
    }
}

type Server = dap::server::Server<TcpStream, TcpStream>;

/// VM being debugged
///
/// The VM runs in a background thread to prevent blocking the TCP
/// communication. The state is stored in a mutex to be shared between threads.
#[derive(Clone)]
struct Debuggee {
    /// TODO
    condvar: Arc<Condvar>,
    /// TODO
    state: Arc<Mutex<DebuggeeState>>,
}

impl Debuggee {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    fn launch(path: PathBuf) -> Result<Self, petitscript::Error> {
        let _span = info_span!("", path = %path.display()).entered();
        let source = Source::file(path)?;
        let program = Program::parse_asm(source)?;
        info!("Parsed program");
        let world = ENGINE.instantiate(program);
        let vm = world.spawn();
        let inner = DebuggeeState {
            breakpoints: HashMap::new(),
            error: None,
            paused: true,
            vm,
        };
        let debuggee = Debuggee {
            condvar: Arc::new(Condvar::new()),
            state: Arc::new(Mutex::new(inner)),
        };

        // Spawn another thread to run the program
        let d = debuggee.clone();
        // TODO add a tracing span for the thread
        thread::spawn(move || d.run());

        Ok(debuggee)
    }

    /// Run the VM
    ///
    /// This should be called in a background thread.
    fn run(self) {
        // We hold one guard the whole time, but it will be released whenever
        // we're blocked on the condvar.
        let mut state = self.state.lock().unwrap();
        loop {
            // This condvar is notified each time the state is modified. If
            // the VM is still paused, we'll go right back to sleep.
            state = self.condvar.wait(state).unwrap();
            if !state.paused {
                let result = state.vm.execute_next();
                if let Err(error) = result {
                    error!("{error:#}");
                    state.error = Some(error);
                    break;
                }
            }
        }
    }

    /// Disable the `paused` flag
    ///
    /// If already running, do nothing.
    fn continue_(&mut self) {
        self.state().paused = false;
    }

    /// Enable the `paused` flag
    ///
    /// If already paused, do nothing.
    fn pause(&mut self) {
        self.state().paused = true;
    }

    /// Execute the next instruction
    fn next(&mut self) {
        self.state().paused = false;
        // TODO
    }

    /// Step out of the current function call, discarding its stack frame
    ///
    /// This effectively steps "back" to the location where the function was
    /// called. If at the root stack frame, do nothing.
    fn step_out(&mut self) {
        self.state().paused = false;
        // TODO
    }

    /// Set some breakpoints
    fn set_breakpoints(&mut self, breakpoints: Vec<Breakpoint>) {
        let state_breakpoints = &mut self.state().breakpoints;
        for bp in breakpoints {
            // TODO ignore duplicate breakpoints - communicate that to caller
            info!(breakpoint = %bp, "Set breakpoint");
            state_breakpoints.insert(bp.id, bp);
        }
    }

    /// Lock the mutex to get the inner state
    fn state(&self) -> StateGuard<'_> {
        StateGuard {
            guard: self.state.lock().unwrap(),
            condvar: &self.condvar,
        }
    }
}

struct DebuggeeState {
    /// TODO
    breakpoints: HashMap<BreakpointId, Breakpoint>,
    /// Error that killed the VM
    error: Option<RuntimeError>,
    /// TODO
    paused: bool,
    /// Spawned program
    vm: VirtualMachine,
}

/// Wrapper for the mutex guard on the state
///
/// This automatically notifies the VM thread whenever the guard is dropped so
/// it can run the VM (if appropriate). There weren't necessarily changes when
/// the guard was held, but doing it automatically too often is easier than
/// doing it manually only when it's needed.
struct StateGuard<'a> {
    guard: MutexGuard<'a, DebuggeeState>,
    condvar: &'a Condvar,
}

impl Deref for StateGuard<'_> {
    type Target = DebuggeeState;

    fn deref(&self) -> &Self::Target {
        &self.guard
    }
}

impl DerefMut for StateGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.guard
    }
}

impl Drop for StateGuard<'_> {
    fn drop(&mut self) {
        self.condvar.notify_all();
    }
}

/// Error handling a message
#[derive(Debug)]
enum MessageError {
    /// Error parsing/launch a program
    Launch(petitscript::Error),
    /// Error communicating with the client
    Server(ServerError),
    /// Tried to perform an action that requires a program, but the program has
    /// not yet been initialized
    Uninitialized,
    /// Unhandled command type
    UnknownCommand(Box<Command>),
}

impl Display for MessageError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Launch(error) => write!(f, "{error}"),
            Self::Server(error) => write!(f, "{error}"),
            Self::Uninitialized => {
                write!(f, "program has not been initialized")
            }
            Self::UnknownCommand(command) => {
                write!(f, "unknown command {command:?}")
            }
        }
    }
}

impl From<petitscript::Error> for MessageError {
    fn from(error: petitscript::Error) -> Self {
        Self::Launch(error)
    }
}

impl From<ServerError> for MessageError {
    fn from(error: ServerError) -> Self {
        Self::Server(error)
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
/// Each breakpoint gets an ID unique to the *session*. This lets the debugger
/// make further changes to the breakpoint.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
struct BreakpointId(u16);
