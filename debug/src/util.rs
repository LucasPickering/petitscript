use std::{
    env, io,
    sync::{Mutex, MutexGuard, PoisonError},
    thread,
};
use tracing::{info_span, level_filters::LevelFilter};
use tracing_subscriber::{
    filter::Targets, fmt::format::FmtSpan, layer::SubscriberExt,
    util::SubscriberInitExt,
};

/// Set up tracing to stdout
pub fn initialize_tracing() {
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

/// Spawn a named thread
pub fn spawn_thread(
    name: impl Into<String>,
    f: impl 'static + FnOnce() + Send,
) {
    let name = name.into();
    // Create a span outside the thread so it descends from the current thread.
    // Moving it into the thread will carry the hierarchy.
    let span = info_span!("", thread = name).or_current();
    thread::Builder::new()
        .name(name)
        .spawn(move || {
            let _entered = span.entered();
            f();
        })
        .unwrap();
}

/// A wrapper for a value of type `T` that tracks when the value has been
/// changed
pub struct Changed<T> {
    value: T,
    changed: bool,
}

impl<T> Changed<T> {
    /// Create a new `Changed` with the `changed` flag **enabled**
    pub fn new(value: T) -> Self {
        Self {
            value,
            changed: true,
        }
    }

    /// Get the current value
    pub fn get(&self) -> &T {
        &self.value
    }

    /// Set the current value and enable the `changed` flag
    pub fn set(&mut self, value: T) {
        self.value = value;
        self.changed = true;
    }

    /// Has the value changed since the last reset?
    pub fn changed(&self) -> bool {
        self.changed
    }

    /// Set the `changed` flag to `false`
    pub fn reset_changed(&mut self) {
        self.changed = false;
    }
}

/// Mutex that doesn't poison
///
/// If the mutex is poisoned when `lock()` is called, just unpoison it.
pub struct UnpoisonedMutex<T>(Mutex<T>);

impl<T> UnpoisonedMutex<T> {
    pub fn new(value: T) -> Self {
        Self(Mutex::new(value))
    }

    /// Lock the state, blocking until the lock is acquired
    ///
    /// If the lock is poisoned, this clears the poison. This most commonly
    /// happens when the VM crashes while executing an instruction. This could
    /// potentially leave an invalid VM. We won't allow any more execution, just
    /// inspection.
    pub fn lock(&self) -> MutexGuard<'_, T> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }
}
