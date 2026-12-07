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
    types::{Capabilities, StackFrame, StoppedEventReason, Thread},
};
use petitscript::{Program, Source, VirtualMachine};
use std::{
    collections::HashMap,
    fmt::{self, Display},
    io::{BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    ops::ControlFlow,
    path::PathBuf,
    thread,
};
use tracing::{debug, error, info, info_span, span::EnteredSpan, warn};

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
    /// Program state
    ///
    /// `None` only during init. Commands other than `launch` will fail if this
    /// is not populated.
    state: Option<State>,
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
            state: None,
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
        fn is_paused(session: &DapSession) -> bool {
            session.state.as_ref().is_some_and(|state| state.paused)
        }

        let started_paused = is_paused(self);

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
                let state = State::launch(path.into())?;
                self.state = Some(state);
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
                self.state()?.continue_();
                self.respond(
                    request,
                    ResponseBody::Continue(ContinueResponse {
                        all_threads_continued: None,
                    }),
                )?;
            }
            Command::Next(_) => {
                self.state()?.next();
                self.respond(request, ResponseBody::Next)?;
            }
            Command::Pause(_) => {
                self.state()?.pause();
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
                self.state()?.set_breakpoints(breakpoints.clone());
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
                let response = ResponseBody::StackTrace(StackTraceResponse {
                    stack_frames: vec![StackFrame {
                        id: 0,
                        name: "TODO".into(),
                        source: None,
                        line: 1,
                        column: 1,
                        end_line: None,
                        end_column: None,
                        can_restart: None,
                        instruction_pointer_reference: None,
                        module_id: None,
                        presentation_hint: None,
                    }],
                    total_frames: None,
                });
                self.respond(request, response)?;
            }
            Command::StepIn(_) => {
                // Function calls are just instructions, so Step In is the same
                // as executing the CALL under the cursor
                self.state()?.next();
                self.respond(request, ResponseBody::StepIn)?;
            }
            Command::StepOut(_) => {
                self.state()?.step_out();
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
        let paused_now = is_paused(self);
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
    fn state(&mut self) -> Result<&mut State, MessageError> {
        self.state.as_mut().ok_or(MessageError::Uninitialized)
    }
}

type Server = dap::server::Server<TcpStream, TcpStream>;

/// Debuggee state
struct State {
    /// TODO
    breakpoints: HashMap<BreakpointId, Breakpoint>,
    /// TODO
    paused: bool,
    /// Spawned program
    vm: VirtualMachine,
    /// Guard for tracing span that captures the duration of the program
    ///
    /// The span lives until the enter of the session. It attaches the
    /// program path to each tracing event.
    _span: EnteredSpan,
}

impl State {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    fn launch(path: PathBuf) -> Result<Self, petitscript::Error> {
        let span = info_span!("", path = %path.display()).entered();
        let source = Source::file(path)?;
        let program = Program::parse_asm(source)?;
        info!("Parsed program");
        let world = ENGINE.instantiate(program);
        let vm = world.spawn();
        Ok(Self {
            breakpoints: HashMap::new(),
            paused: true,
            vm,
            _span: span,
        })
    }

    /// Disable the `paused` flag
    ///
    /// If already running, do nothing.
    fn continue_(&mut self) {
        self.paused = false;
    }

    /// Enable the `paused` flag
    ///
    /// If already paused, do nothing.
    fn pause(&mut self) {
        self.paused = true;
    }

    /// Execute the next instruction
    fn next(&mut self) {
        self.paused = false;
        // TODO
    }

    /// Step out of the current function call, discarding its stack frame
    ///
    /// This effectively steps "back" to the location where the function was
    /// called. If at the root stack frame, do nothing.
    fn step_out(&mut self) {
        self.paused = false;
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
