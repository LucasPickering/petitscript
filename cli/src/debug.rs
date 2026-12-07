//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

use crate::ENGINE;
use dap::{
    events::Event,
    requests::Command,
    responses::{ResponseBody, SetBreakpointsResponse, ThreadsResponse},
    types::{Capabilities, Thread},
};
use petitscript::{Program, Source, World};
use std::{
    collections::HashMap,
    fmt::{self, Display},
    io::{BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    path::PathBuf,
    thread,
};
use tracing::{debug, error, info, info_span, span::EnteredSpan, warn};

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
    state: State,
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
            state: State::Connected,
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
            debug!("request: {request:?}");
            // Every command has to produce a response. Some also produce an
            // action that's applied AFTER the response is sent.
            let (response, action) = match &request.command {
                Command::Initialize(_) => (
                    request.success(ResponseBody::Initialize(Capabilities {
                        supports_configuration_done_request: Some(true),
                        ..Default::default()
                    })),
                    Action::Initialized,
                ),
                Command::Launch(launch) => {
                    // TODO no unwrap
                    let path = launch
                        .additional_data
                        .as_ref()
                        .expect("missing launch data")["program"]
                        .as_str()
                        .unwrap();
                    let response = match self.state.launch(path.into()) {
                        Ok(()) => request.success(ResponseBody::Launch),
                        Err(error) => {
                            error!(%error, "Invalid program");
                            request.error(&error.to_string())
                        }
                    };
                    (response, Action::None)
                }

                Command::ConfigurationDone {} => (
                    request.success(ResponseBody::ConfigurationDone),
                    Action::None,
                ),
                Command::Disconnect(_) => {
                    // TODO check params: restart and terminate_debuggee
                    (request.success(ResponseBody::Disconnect), Action::Quit)
                }
                Command::SetBreakpoints(breakpoints) => {
                    // Assembly programs are single-source, so we don't need to
                    // check the source location
                    let breakpoints: Vec<Breakpoint> = breakpoints
                        .breakpoints
                        .iter()
                        .map(|_| Breakpoint::new(self.next_breakpoint_id(), 0))
                        .collect();
                    let result =
                        self.state.set_breakpoints(breakpoints.clone());
                    let response = match result {
                        Ok(()) => {
                            // Reply with the created breakpoints
                            request.success(ResponseBody::SetBreakpoints(
                                SetBreakpointsResponse {
                                    breakpoints: breakpoints
                                        .into_iter()
                                        .map(From::from)
                                        .collect(),
                                },
                            ))
                        }
                        Err(error) => request.error(&error.to_string()),
                    };
                    (response, Action::None)
                }
                Command::Threads {} => (
                    // PS is single-threaded, so we don't need to track threads
                    request.success(ResponseBody::Threads(ThreadsResponse {
                        threads: vec![Thread {
                            id: 0,
                            name: "main".into(),
                        }],
                    })),
                    Action::None,
                ),
                command => {
                    warn!(?command, "Unknown command");
                    (request.error("unknown command"), Action::None)
                }
            };

            // Every command needs a response
            self.server.respond(response).unwrap();

            // Apply additional actions
            match action {
                Action::None => {}
                Action::Initialized => {
                    self.server.send_event(Event::Initialized).unwrap();
                }
                Action::Quit => break,
            }
        }
        info!("Disconnected");
    }
}

type Server = dap::server::Server<TcpStream, TcpStream>;

/// State machine for a single DAP client
enum State {
    /// Client has connected but we haven't received any messages yet
    Connected,
    /// Program has been parsed but is not yet running
    Parsed {
        /// TODO
        breakpoints: HashMap<BreakpointId, Breakpoint>,
        /// Parsed and primed program
        world: World,
        /// Guard for tracing span that captures the duration of the program
        ///
        /// The span lives until the enter of the session. It attaches the
        /// program path to each tracing event.
        _span: EnteredSpan,
    },
}

impl State {
    /// TODO
    fn launch(&mut self, path: PathBuf) -> Result<(), petitscript::Error> {
        let span = info_span!("", path = %path.display()).entered();
        let source = Source::file(path)?;
        let program = Program::parse_asm(source)?;
        info!("Parsed program");
        let world = ENGINE.instantiate(program);
        *self = Self::Parsed {
            breakpoints: HashMap::new(),
            world,
            _span: span,
        };
        Ok(())
    }

    /// Set some breakpoints
    fn set_breakpoints(
        &mut self,
        breakpoints: Vec<Breakpoint>,
    ) -> Result<(), WrongState> {
        let new = breakpoints;
        match self {
            State::Parsed { breakpoints, .. } => {
                for bp in new {
                    // TODO ignore duplicate breakpoints - communicate that to
                    // the caller
                    info!(breakpoint = %bp, "Set breakpoint");
                    breakpoints.insert(bp.id, bp);
                }
                Ok(())
            }
            State::Connected => Err(WrongState),
        }
    }
}

/// Attempted an action that isn't valid in the current state
#[derive(Debug)]
struct WrongState;

impl Display for WrongState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "invalid action in this debugger state")
    }
}

/// Action to apply after responding to a message
enum Action {
    /// Do nothing
    None,
    /// Send an `Initialized` message
    Initialized,
    /// End the session
    Quit,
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
