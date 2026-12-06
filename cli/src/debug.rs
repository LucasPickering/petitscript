//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

use crate::ENGINE;
use dap::{
    events::Event, requests::Command, responses::ResponseBody,
    types::Capabilities,
};
use petitscript::{Program, Source, World};
use std::{
    io::{BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    path::PathBuf,
    thread,
};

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
    println!("Listening for connections on {addr}");
    let listener = TcpListener::bind(addr).unwrap();

    // Spawn each client on a thread so we can handle multiple at once
    for incoming in listener.incoming() {
        let stream = incoming.unwrap();
        let client = DapSession::new(stream);
        thread::spawn(move || client.run());
    }
}

/// One client-server DAP session
///
/// Each session is single-use. It runs one program and exits.
struct DapSession {
    server: Server,
    state: State,
}

impl DapSession {
    fn new(stream: TcpStream) -> Self {
        let peer_addr = stream.peer_addr().unwrap();
        println!("{peer_addr} connected");
        // The stream is bi-directional, so we can just clone it for
        // read/write. Docs don't say what could cause a failure
        let read = stream.try_clone().expect("clone should succeed");
        let write = stream;
        let server = Server::new(BufReader::new(read), BufWriter::new(write));
        Self {
            server,
            state: State::Connected,
        }
    }

    /// Listen for messages and update program state accordingly
    fn run(mut self) {
        while let Some(request) = self.server.poll_request().unwrap() {
            println!("request: {request:?}");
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
                        Err(error) => request.error(&error.to_string()),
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
                command => {
                    println!("unknown command {command:?}");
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
        println!("Disconnected");
    }
}

type Server = dap::server::Server<TcpStream, TcpStream>;

/// State machine for a single DAP client
enum State {
    /// Client has connected but we haven't received any messages yet
    Connected,
    /// Program has been parsed and is ready to execute
    Launched { world: World },
}

impl State {
    /// TODO
    fn launch(&mut self, path: PathBuf) -> Result<(), petitscript::Error> {
        let source = Source::file(path)?;
        let program = Program::parse_asm(source)?;
        let world = ENGINE.instantiate(program);
        *self = Self::Launched { world };
        Ok(())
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
