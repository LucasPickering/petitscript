//! Debug Adapter Protocol server for PetitScript
//!
//! <https://microsoft.github.io/debug-adapter-protocol/>

use clap::Parser;
use dap::{
    errors::ServerError,
    events::{ContinuedEventBody, Event, ExitedEventBody, StoppedEventBody},
    requests::{Command, Request},
    responses::{
        ContinueResponse, Response, ResponseBody, ResponseMessage,
        ScopesResponse, SetBreakpointsResponse, StackTraceResponse,
        ThreadsResponse, VariablesResponse,
    },
    server::Server,
    types::{Capabilities, Scope, StoppedEventReason, Thread, Variable},
};
use petitscript::{
    Engine, Exports, Program, Source, VirtualMachine, value::Number,
};
use std::{
    collections::HashMap,
    env,
    fmt::{self, Display},
    io::{self, BufReader, BufWriter},
    net::{TcpListener, TcpStream},
    ops::ControlFlow,
    panic,
    path::PathBuf,
    sync::{Arc, LazyLock, Mutex, MutexGuard, PoisonError},
    thread,
    time::Duration,
};
use tracing::{
    debug, error, info, info_span, level_filters::LevelFilter, warn,
};
use tracing_subscriber::{
    filter::Targets, fmt::format::FmtSpan, layer::SubscriberExt,
    util::SubscriberInitExt,
};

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
    initialize_tracing();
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
        thread::Builder::new()
            .name(format!("session {peer_addr}"))
            .spawn(move || {
                let _enter = info_span!("", client = %peer_addr).entered();
                info!("Connected");
                DapSession::run(stream);
            })
            .unwrap();
    }
}

/// One client-server DAP session
///
/// Each session is single-use. It runs one program and exits.
struct DapSession {
    /// Next breakpoint ID to hand out
    next_breakpoint_id: BreakpointId,
    server: Server<TcpStream, TcpStream>,
    /// VM being debugged
    ///
    /// `None` only during init. Commands other than `launch` will fail if this
    /// is not populated.
    debuggee: Option<Debuggee>,
    /// Track the most recently reported pause/continue status
    ///
    /// This makes it easy to detect when this changes so we can send
    /// corresponding events to the development tool.
    last_reported_status: Status,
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
        let server = Server::new(BufReader::new(read), BufWriter::new(write));
        let mut session = Self {
            next_breakpoint_id: BreakpointId(0),
            server,
            debuggee: None,
            // Debuggers assume the program starts running
            last_reported_status: Status::Execute,
        };

        loop {
            let request = match session.server.poll_request() {
                Ok(Some(request)) => request,
                Ok(None) => break, // Connection closed
                // Timeouts are intentional. They allow us to periodically check
                // and report on the VM state between messages.
                Err(ServerError::IoError(error))
                    if error.kind() == io::ErrorKind::WouldBlock =>
                {
                    // TODO dedupe this call?
                    session.report_status().expect("TODO");
                    continue;
                }
                Err(error) => {
                    // Failed to read; try again
                    error!(%error, "Error reading from client: {error:?}");
                    continue;
                }
            };

            // Add attach the request ID to inner traces
            let request_seq = request.seq;
            let _enter = info_span!("request", request_seq).entered();
            match session.handle_request(request) {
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
                    if let Err(error) = session.server.respond(response) {
                        // oopsies...
                        error!(%error, "Error sending error response");
                    }
                }
            }
            session.report_status().expect("TODO");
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
                self.server.respond(request.success(body))?;
                self.server.send_event(Event::Initialized)?;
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
                self.server.respond(request.success(ResponseBody::Launch))?;
            }
            Command::ConfigurationDone {} => {
                self.server.respond(
                    request.success(ResponseBody::ConfigurationDone),
                )?;
            }
            Command::Disconnect(_) => {
                // TODO check params: restart and terminate_debuggee
                self.server
                    .respond(request.success(ResponseBody::Disconnect))?;
                return Ok(ControlFlow::Break(()));
            }

            // Debug control commands
            Command::Continue(_) => {
                self.state()?.continue_();
                self.server.respond(request.success(
                    ResponseBody::Continue(ContinueResponse {
                        all_threads_continued: None,
                    }),
                ))?;
            }
            Command::Next(_) => {
                self.state()?.next();
                self.server.respond(request.success(ResponseBody::Next))?;
            }
            Command::Pause(_) => {
                self.state()?.pause();
                self.server.respond(request.success(ResponseBody::Pause))?;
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
                self.server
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
                self.state()?.set_breakpoints(breakpoints.clone());
                self.server.respond(request.success(
                    ResponseBody::SetBreakpoints(SetBreakpointsResponse {
                        breakpoints:
                            breakpoints.into_iter().map(From::from).collect(),
                    }),
                ))?;
            }
            Command::StackTrace(_) => {
                // We don't check the params, just always return all frames
                let body =
                    ResponseBody::StackTrace(self.state()?.stack_trace());
                self.server.respond(request.success(body))?;
            }
            Command::StepIn(_) => {
                // Function calls are just instructions, so Step In is the same
                // as executing the CALL under the cursor
                self.state()?.next();
                self.server.respond(request.success(ResponseBody::StepIn))?;
            }
            Command::StepOut(_) => {
                self.state()?.step_out();
                self.server
                    .respond(request.success(ResponseBody::StepOut))?;
            }
            Command::Terminate(_) => {
                self.state()?.quit();
                self.server
                    .respond(request.success(ResponseBody::Terminate))?;
            }
            Command::Threads {} => {
                let body = ResponseBody::Threads(ThreadsResponse {
                    threads: vec![Thread {
                        id: THREAD_ID,
                        name: "main".into(),
                    }],
                });
                self.server.respond(request.success(body))?;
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
                self.server.respond(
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

        Ok(ControlFlow::Continue(()))
    }

    /// Unlock the debuggee state
    ///
    /// Return `Err` if the debuggee is not initialized.
    fn state(&mut self) -> Result<MutexGuard<'_, DebuggeeState>, RequestError> {
        let debuggee =
            self.debuggee.as_ref().ok_or(RequestError::Uninitialized)?;
        Ok(debuggee.state.lock())
    }

    /// Notify the development tool of the current execution status
    ///
    /// If the current status is the same as the last reported status, do
    /// nothing.
    fn report_status(&mut self) -> Result<(), ServerError> {
        let Some(debuggee) = self.debuggee.as_ref() else {
            return Ok(());
        };
        let status = debuggee.state.lock().status;
        if self.last_reported_status == status {
            return Ok(());
        }

        let event = match status {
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
        self.server.send_event(event)?;
        self.last_reported_status = status;
        Ok(())
    }
}

/// VM being debugged
///
/// The VM runs in a background thread to prevent blocking the TCP
/// communication. The state is stored in a mutex to be shared between threads.
#[derive(Clone)]
struct Debuggee {
    /// TODO
    state: StateLock,
}

impl Debuggee {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    fn launch(path: PathBuf) -> Result<Self, petitscript::Error> {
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
        let state = DebuggeeState {
            breakpoints: HashMap::new(),
            status: Status::Stopped(StoppedReason::Entry),
            vm,
        };
        let debuggee = Debuggee {
            state: StateLock::new(state),
        };

        // Spawn another thread to run the program
        let d = debuggee.clone();
        // TODO add a tracing span for the thread
        thread::Builder::new()
            .name("debuggee".into())
            .spawn(move || d.run())
            .unwrap();

        Ok(debuggee)
    }

    /// Run the VM
    ///
    /// This should be called in a background thread.
    fn run(self) {
        // Catch panics in the VM so we can report them
        let result = panic::catch_unwind(|| {
            loop {
                // We hold one guard the whole time, but it will be released
                // whenever we're blocked on the condvar.
                let mut state = self.state.lock();

                // If the VM has ended on its own, mark that in our state
                if state.vm.is_terminated() {
                    state.status = Status::Terminate;
                }

                let result = match state.status {
                    Status::Execute => state.vm.execute_next(),
                    Status::ExecuteOne => {
                        let result = state.vm.execute_next();
                        state.status = Status::Stopped(StoppedReason::Step);
                        result
                    }
                    // If we're in this status, we've already panicked
                    Status::Panicked => break,
                    Status::Stopped(_) => {
                        // Throttle the thread while paused
                        drop(state); // Release the lock first!!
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
            // Panic probably left the mutex poisoned, we can ignore that
            let mut state = self.state.lock();
            state.status = Status::Panicked;
        }

        info!("Terminated");
    }
}

/// Mutex locking the debuggee state
#[derive(Clone)]
struct StateLock(Arc<Mutex<DebuggeeState>>);

impl StateLock {
    fn new(state: DebuggeeState) -> Self {
        Self(Arc::new(Mutex::new(state)))
    }

    /// Lock the state, blocking until the lock is acquired
    ///
    /// If the lock is poisoned, this clears the poison. This most commonly
    /// happens when the VM crashes while executing an instruction. This could
    /// potentially leave an invalid VM. We won't allow any more execution, just
    /// inspection.
    fn lock(&self) -> MutexGuard<'_, DebuggeeState> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Mutable state for the debuggee
///
/// This lives inside a mutex so both threads (DAP and VM) can modify it.
struct DebuggeeState {
    /// TODO
    breakpoints: HashMap<BreakpointId, Breakpoint>,
    /// Execution status
    status: Status,
    /// Spawned program
    vm: VirtualMachine,
}

impl DebuggeeState {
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

/// VM run/pause status
#[derive(Copy, Clone, Debug, PartialEq)]
enum Status {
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
enum StoppedReason {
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

/// Set up tracing to stdout
fn initialize_tracing() {
    let targets = match env::var("RUST_LOG") {
        Ok(env_var) => env_var.parse::<Targets>().unwrap(),
        Err(_) => Targets::new().with_default(LevelFilter::INFO),
    };
    let subscriber = tracing_subscriber::fmt::layer()
        .with_writer(io::stderr)
        .with_target(true)
        .with_span_events(FmtSpan::NONE)
        .without_time();
    tracing_subscriber::registry()
        .with(targets)
        .with(subscriber)
        .init();
}
