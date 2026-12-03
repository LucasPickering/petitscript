//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

use crate::ENGINE;
use dap::{
    events::Event, requests::Command, responses::ResponseBody, server::Server,
    types::Capabilities,
};
use petitscript::{Program, Source, World};
use std::{
    io::{self, BufReader, BufWriter, Stdin, Stdout},
    path::PathBuf,
};

/// Execute a program under a Debug Adapter Protocol server
///
/// Panic for server errors because stack traces are helpful.
pub fn debug() {
    DapServer::new().run();
}

struct DapServer {
    server: Server<Stdin, Stdout>,
    state: ServerState,
}

impl DapServer {
    fn new() -> Self {
        // Stdout is reserved for communicating with the client. Logging will go
        // to stderr
        let input = BufReader::new(io::stdin());
        let output = BufWriter::new(io::stdout());
        let server = Server::new(input, output);
        Self {
            server,
            state: ServerState::Initial,
        }
    }

    /// Run the main server loop
    ///
    /// TODO return error
    fn run(mut self) {
        eprintln!("Listening for debug input on stdin...");
        loop {
            eprintln!("Waiting for command...");
            let request = self
                .server
                .poll_request()
                .unwrap()
                .expect("Missing comment");
            eprintln!("request: {request:?}");
            let body = match &request.command {
                Command::Initialize(_) => {
                    ResponseBody::Initialize(Capabilities {
                        supports_configuration_done_request: Some(true),
                        ..Default::default()
                    })
                }
                Command::Launch(launch) => {
                    let path = launch
                        .additional_data
                        .as_ref()
                        .expect("missing launch data")["program"]
                        .as_str()
                        .unwrap();
                    self.state.launch(path.into()).unwrap();
                    ResponseBody::Launch
                }
                Command::ConfigurationDone {} => {
                    ResponseBody::ConfigurationDone
                }
                command => {
                    eprintln!("unknown command {command:#?}");
                    continue; // No response
                }
            };
            let is_initialize = matches!(body, ResponseBody::Initialize(_));
            let response = request.success(body);
            eprintln!("response: {response:?}");
            self.server.respond(response).unwrap();

            // Initialize message comes *after* the response
            if is_initialize {
                eprintln!("initialize event");
                self.server.send_event(Event::Initialized).unwrap();
            }
        }
    }
}

/// State machine for a single program execution
enum ServerState {
    /// Process hasn't been launched yet
    Initial,
    /// Process has been provided and parsed
    Parsed(World),
}

impl ServerState {
    fn launch(&mut self, path: PathBuf) -> Result<(), petitscript::Error> {
        let source = Source::file(path)?;
        let program = Program::parse_asm(source)?;
        let world = ENGINE.instantiate(program);
        *self = Self::Parsed(world);
        Ok(())
    }
}
