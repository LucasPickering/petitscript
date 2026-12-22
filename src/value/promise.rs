//! Promises via Rust futures

use tokio::sync::Mutex;

#[cfg(doc)]
use crate::World;
use crate::{
    Value,
    error::RuntimeErrorKind,
    util::{MaybeSend, dyn_send_bound},
    value::IntoPetitResult,
};
use std::{
    fmt::{self, Debug, Display},
    mem,
    pin::Pin,
    sync::Arc,
};

/// A deferred computation
///
/// Promises are implemented via Rust's futures. There is no async runtime
/// built into PetitScript. Instead, they are bubbled up to the embedding
/// environment, which can choose its own runtime to resolve promises.
///
/// Because of this, the standard execution functions such as [`World::run`]
/// do *not* allow `await` expressions. Use [`World::run_async`] and
/// [`World::call_async`] if your program needs `async`/`await`.
#[derive(Clone, Debug)]
pub struct Promise(
    /// Mutex guards all progression of the promise
    ///
    /// The first VM to `await` the promise will `await` the underlying future.
    /// The resolved value is stored so that subsequent `await`s on the promise
    /// will return the original value.
    ///
    /// [`Self::resolve`] is optimized so that the `Mutex` is ignored if there
    /// is only one owner of this promise. That path should be hit in most
    /// cases.
    ///
    /// The mutex is required even in `!Send` mode because it has to be held
    /// across an `await`.
    Arc<Mutex<PromiseInner>>,
);

impl Promise {
    /// Create a new promise from a Rust future
    ///
    /// `Out` is any type that can convert to a `Result<Value,
    /// RuntimeErrorKind>`. See [`IntoPetitResult`].
    pub fn new<Out>(
        future: impl 'static + Future<Output = Out> + MaybeSend,
    ) -> Self
    where
        Out: IntoPetitResult,
    {
        let inner = PromiseInner::Future(Box::pin(async move {
            future.await.into_petit_result()
        }));
        Self(Arc::new(Mutex::new(inner)))
    }

    /// Create a promise that is already resolved
    pub(crate) fn resolved(value: Value) -> Self {
        Self(Arc::new(Mutex::new(PromiseInner::Resolved(value))))
    }

    /// Resolve this promise to a value
    ///
    /// If this is the first call to `resolve()` for this promise, the inner
    /// future will be `await`ed and the output returned. Subsequent calls to
    /// `resolve()` will return the original value.
    ///
    /// The promise uses a `Mutex` internally to store its resolution state. If
    /// multiple consumers call `resolve()` concurrently (e.g. if a promise has
    /// been cloned across multiple VMs), the first caller will acquire the lock
    /// and start resolving the future. Subsequent callers will block until the
    /// lock is released, at which point they can access the resolved value.
    pub(crate) async fn resolve(self) -> Result<Value, RuntimeErrorKind> {
        match Arc::try_unwrap(self.0) {
            // If we're the exclusive owner of this promise, we can ignore all
            // the mutex bullshit and avoid unnecessary clones. We don't need
            // to store the result back either because there's no one else to
            // read it.
            Ok(mutex) => mutex.into_inner().resolve().await,
            Err(promise) => {
                // There's another pointer to the promise somewhere. We'll
                // resolve the future, then put the result back so they can see
                // it.
                let mut inner = promise.lock().await;

                // This could panic if the given future sucks. In that case,
                // we'll leave the Pending behind and subsequent resolvers will
                // just straight up fail. The future can only be eaten once so
                // there's no other way to do it.
                let result = mem::replace(&mut *inner, PromiseInner::Pending)
                    .resolve()
                    .await;
                *inner = match &result {
                    Ok(value) => PromiseInner::Resolved(value.clone()),
                    Err(_) => PromiseInner::Error,
                };
                result
            }
        }
    }
}

impl Display for Promise {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "[Promise]")
    }
}

impl PartialEq for Promise {
    fn eq(&self, other: &Self) -> bool {
        // If the two arcs point to the same mutex, they're the same value
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl<Fut> From<Fut> for Promise
where
    Fut: 'static + Future + MaybeSend,
    Fut::Output: IntoPetitResult,
{
    /// Convert a Rust future to a [`Promise`]
    fn from(future: Fut) -> Self {
        Self::new(future)
    }
}

// Boy golly do i love angle brackets!!
type PromiseFuture =
    Pin<Box<dyn_send_bound!(Future<Output = Result<Value, RuntimeErrorKind>>)>>;

/// State machine for a promise
enum PromiseInner {
    /// A future that has not been awaited yet
    ///
    /// This is the initial state for a promise.
    Future(PromiseFuture),
    /// Someone else has taken the future out and is awaiting it
    ///
    /// The wrapping lock will be held the entire time this value is in place.
    /// It can only be seen by other consumers if the future owner panics while
    /// awaiting (or if I fucked something up). Either way, it triggers an
    /// internal error.
    Pending,
    /// Promise has been resolved and here is the output!
    Resolved(Value),
    /// Promise failed
    ///
    /// Errors aren't cloneable so the original error is only returned by the
    /// initial resolver. Subsequent resolutions give a placeholder error.
    Error,
}

impl PromiseInner {
    async fn resolve(self) -> Result<Value, RuntimeErrorKind> {
        match self {
            PromiseInner::Future(future) => future.await,
            PromiseInner::Resolved(value) => Ok(value),
            // Pending happens if the future panics, Error if it returns Err.
            // Either way though, the future failed.
            PromiseInner::Pending | PromiseInner::Error => {
                Err(RuntimeErrorKind::PromiseRejection)
            }
        }
    }
}

impl Debug for PromiseInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Future(_) => f.debug_tuple("Future").field(&"...").finish(),
            Self::Pending => f.debug_tuple("Pending").finish(),
            Self::Resolved(arg0) => {
                f.debug_tuple("Resolved").field(arg0).finish()
            }
            Self::Error => f.debug_tuple("Error").finish(),
        }
    }
}
