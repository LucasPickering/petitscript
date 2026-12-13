//! The debuggee is the running program being debugged

use crate::{Breakpoint, BreakpointId};
use dap::{responses::StackTraceResponse, types::StoppedEventReason};
use petitscript::{
    Engine, Exports, Program, Source, VirtualMachine, value::Number,
};
use std::{
    collections::HashMap,
    panic,
    path::PathBuf,
    sync::{Arc, LazyLock, Mutex, MutexGuard, PoisonError},
    thread,
    time::Duration,
};
use tracing::{error, info, info_span};

static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    Engine::builder()
        .with_stdlib()
        .with_native_module("math", exports)
        .build()
});

/// VM being debugged
///
/// The VM runs in a background thread to prevent blocking the TCP
/// communication. The state is stored in a mutex to be shared between threads.
#[derive(Clone)]
pub struct Debuggee {
    /// TODO
    state: StateLock,
}

impl Debuggee {
    /// Parse the program, then start it
    ///
    /// This launches the program in a background thread. It will start paused,
    /// so the VM will be created without being advanced.
    pub fn launch(path: PathBuf) -> Result<Self, petitscript::Error> {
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

    /// Acquire the lock for the debuggee's shared state
    ///
    /// State is shared between the DAP server and the VM thread. This
    /// **blocks** until the lock is acquired.
    pub fn lock_state(&self) -> MutexGuard<'_, DebuggeeState> {
        self.state.lock()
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
pub struct DebuggeeState {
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
    pub fn continue_(&mut self) {
        self.status = Status::Execute;
    }

    /// Execute the next instruction
    pub fn next(&mut self) {
        self.status = Status::ExecuteOne;
    }

    /// Enable the `paused` flag
    ///
    /// If already paused, do nothing.
    pub fn pause(&mut self) {
        self.status = Status::Stopped(StoppedReason::Pause);
    }

    /// Terminate the VM
    pub fn quit(&mut self) {
        self.status = Status::Terminate;
    }

    /// Step out of the current function call, discarding its stack frame
    ///
    /// This effectively steps "back" to the location where the function was
    /// called. If at the root stack frame, do nothing.
    pub fn step_out(&mut self) {
        // TODO
    }

    /// Set some breakpoints
    pub fn set_breakpoints(&mut self, breakpoints: Vec<Breakpoint>) {
        for bp in breakpoints {
            // TODO ignore duplicate breakpoints - communicate that to caller
            info!(breakpoint = %bp, "Set breakpoint");
            self.breakpoints.insert(bp.id, bp);
        }
    }

    /// Generate a stack trace in DAP format
    pub fn stack_trace(&self) -> StackTraceResponse {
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

    /// Get the current execution status
    pub fn status(&self) -> Status {
        self.status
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
