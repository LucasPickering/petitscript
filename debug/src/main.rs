//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

mod debuggee;
mod util;

use crate::debuggee::{Debuggee, DebuggeeMutex};
use clap::Parser;
use dap::{
    errors::ServerError,
    events::Event,
    requests::{Command, Request},
    responses::{Response, ResponseBody, ResponseMessage},
    types::Capabilities,
};
use std::{
    fmt::{self, Display},
    io::{self, BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    ops::ControlFlow,
    time::Duration,
};
use tracing::{debug, error, info, info_span};

/// PetitScript Debug Adapter Protocol adapter
#[derive(Parser)]
#[clap(about, version)]
struct Args {
    /// TCP host to bind to
    #[clap(long, default_value_t = "127.0.0.1".into())]
    host: String,
    /// TCP port to bind to
    #[clap(long, default_value_t = 6543)]
    port: u16,
}

fn main() {
    util::initialize_tracing();
    let args = Args::parse();
    debug(args.host, args.port);
}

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
fn debug(host: String, port: u16) {
    // Spawn a TCP socket to listen for connections
    let addr = format!("{host}:{port}");
    info!(%addr, "Listening for connections");
    let listener = TcpListener::bind(addr).unwrap();

    // Spawn each client on a thread so we can handle multiple at once
    for incoming in listener.incoming() {
        let stream = incoming.unwrap();
        // TODO make sure this span is inherited by child threads?
        let peer_addr = stream.peer_addr().unwrap();
        util::spawn_thread(format!("session {peer_addr}"), move || {
            let _enter = info_span!("", client = %peer_addr).entered();
            info!("Connected");
            DapSession::run(stream);
        });
    }
}

type ServerInput = dap::server::ServerInput<TcpStream>;
type ServerOutput = dap::server::ServerOutput<TcpStream>;

/// One client-server DAP session
///
/// Each session is single-use. It runs one program and exits.
struct DapSession {
    /// VM being debugged
    ///
    /// `None` only during init. Commands other than initialization commands
    /// will fail if this is not populated. Once this is initialized, all the
    /// program management commands will be routed to it.
    debuggee: Option<DebuggeeMutex>,

    /// TCP input stream
    input: ServerInput,
    /// TCP output stream
    output: ServerOutput,
}

impl DapSession {
    /// Start and run a DAP session
    fn run(stream: TcpStream) {
        // Read timeout allows us to check the VM state between messages
        stream
            .set_read_timeout(Some(Duration::from_millis(100)))
            .unwrap();
        // The stream is bi-directional, so we can just clone it for
        // read/write. Docs don't say what could cause a failure
        let read = stream.try_clone().expect("clone should succeed");
        let write = stream;
        let session = Self {
            debuggee: None,
            input: ServerInput::new(BufReader::new(read)),
            output: ServerOutput::new(BufWriter::new(write)),
        };

        session.run_loop();
    }

    /// Main session loop
    fn run_loop(mut self) {
        loop {
            match self.input.poll_request() {
                Ok(Some(request)) => {
                    // Attach the request ID to inner traces
                    let request_seq = request.seq;
                    let _enter = info_span!("request", request_seq).entered();
                    match self.handle_request(request) {
                        Ok(ControlFlow::Continue(())) => {}
                        Ok(ControlFlow::Break(())) => break,
                        Err(error) => {
                            // TODO include request in error message
                            error!(%error, "Error handling request");
                            let response = Response {
                                request_seq,
                                success: false,
                                message: Some(ResponseMessage::Error(
                                    error.to_string(),
                                )),
                                body: None,
                                error: None,
                            };
                            if let Err(error) = self.output.respond(response) {
                                // oopsies...
                                error!(%error, "Error sending error response");
                            }
                        }
                    }
                }
                Ok(None) => break, // Connection closed
                // Timeouts are intentional. They allow us to periodically
                // check and report on the VM state between messages.
                Err(ServerError::IoError(error))
                    if error.kind() == io::ErrorKind::WouldBlock =>
                {
                    if let Some(debuggee) = &mut self.debuggee {
                        debuggee
                            .lock()
                            .report_status(&mut self.output)
                            .expect("TODO");
                    }
                }
                Err(error) => {
                    // Failed to read; try again
                    error!(%error, "Error reading from client: {error:?}");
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
        request: Request,
    ) -> Result<ControlFlow<()>, RequestError> {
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
                    supports_terminate_request: Some(true),
                    ..Default::default()
                });
                self.output.respond(request.success(body))?;
                self.output.send_event(Event::Initialized)?;
            }
            Command::Launch(launch) => {
                let path = launch
                    .additional_data
                    .as_ref()
                    .and_then(|data| data.get("program")?.as_str())
                    .ok_or(RequestError::MissingPath)?;
                // Parse the program and start a VM
                let debuggee = Debuggee::launch(path.into())?;
                self.debuggee = Some(debuggee);
                self.output.respond(request.success(ResponseBody::Launch))?;
            }
            Command::ConfigurationDone {} => {
                self.output.respond(
                    request.success(ResponseBody::ConfigurationDone),
                )?;
            }
            Command::Disconnect(_) => {
                // TODO check params: restart and terminate_debuggee
                self.output
                    .respond(request.success(ResponseBody::Disconnect))?;
                return Ok(ControlFlow::Break(()));
            }
            // Everything else goes to the debuggee
            _ => {
                let mut debuggee = self
                    .debuggee
                    .as_ref()
                    .ok_or(RequestError::Uninitialized)?
                    .lock();
                debuggee.handle_request(request, &mut self.output)?;
            }
        }

        Ok(ControlFlow::Continue(()))
    }
}

/// Error handling a request
#[derive(Debug)]
enum RequestError {
    /// Error parsing/launch a program
    Launch(petitscript::Error),
    /// Launch message did not include a program path
    MissingPath,
    /// Error communicating with the client
    Server(ServerError),
    /// Tried to perform an action that requires a program, but the program has
    /// not yet been initialized
    Uninitialized,
    /// Unhandled command type
    UnknownCommand(Box<Command>),
}

impl Display for RequestError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Launch(error) => write!(f, "{error}"),
            Self::MissingPath => {
                write!(f, "Launch message must include additional_data.program")
            }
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

impl From<petitscript::Error> for RequestError {
    fn from(error: petitscript::Error) -> Self {
        Self::Launch(error)
    }
}

impl From<ServerError> for RequestError {
    fn from(error: ServerError) -> Self {
        Self::Server(error)
    }
}
