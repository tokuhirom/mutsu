//! The scheduler services the lower layers need from the runtime: the
//! `value` promise path submits a resolution's callbacks to the worker pool
//! and orders a late `await` behind the keeper's next yield, and `gc::stw`
//! marks a blocking point (ADR-10779 D5, #10779).
//!
//! The runtime implements [`SchedulerHost`] (`runtime::worker_pool::host`)
//! and registers it once, from `Interpreter::new`, before any promise or GC
//! blocking point can run. The lower layers call the free functions here,
//! so they name neither `runtime::worker_pool` nor `vm::vm_poll`. These are
//! cold edges: one indirect call per promise resolution or blocking point.

use std::any::Any;
use std::sync::{Arc, OnceLock};

/// A unit of work handed to the scheduler.
pub(crate) type Task = Box<dyn FnOnce() + Send + 'static>;

/// Where a promise was resolved: the pool worker that kept it, and how many
/// times that worker had yielded at the moment (ADR-0105 D2, #10016). An
/// `await` that reaches the resolved promise before that worker yields again
/// defers its return to the worker's next yield ([`KeeperMark::defer`]).
///
/// The worker's deferred list is the runtime's; the value layer only carries
/// it, so it is held as `dyn Any` (the same `Arc`, no copy).
#[derive(Clone)]
pub(crate) struct KeeperMark {
    list: Arc<dyn Any + Send + Sync>,
    epoch: u64,
}

impl KeeperMark {
    /// A mark on the deferred list `list`, taken at yield count `epoch`.
    // Cost: O(1).
    pub(crate) fn new(list: Arc<dyn Any + Send + Sync>, epoch: u64) -> Self {
        Self { list, epoch }
    }

    /// The marked worker's deferred list.
    // Cost: O(1).
    pub(crate) fn list(&self) -> &Arc<dyn Any + Send + Sync> {
        &self.list
    }

    /// The marked worker's yield count when the mark was taken.
    // Cost: O(1).
    pub(crate) fn epoch(&self) -> u64 {
        self.epoch
    }

    /// Run `f` at the marked worker's next yield. Hands `f` back when the
    /// caller must run it now (see `SchedulerHost::defer_to_keeper`).
    // Cost: O(1) plus the host's deferral.
    pub(crate) fn defer(&self, f: Task) -> Result<(), Task> {
        host().defer_to_keeper(self, f)
    }
}

/// What the runtime's scheduler provides to the lower layers.
pub(crate) trait SchedulerHost: Sync {
    /// Run `task` on the worker pool.
    fn submit(&self, task: Task);
    /// The calling thread's [`KeeperMark`], or `None` when it is not a pool
    /// worker running a task.
    fn keeper_mark(&self) -> Option<KeeperMark>;
    /// Run `f` at `mark`'s worker's next yield, or hand it back when that
    /// worker has yielded since the mark, when the caller *is* that worker,
    /// or when nothing can back the deferral.
    fn defer_to_keeper(&self, mark: &KeeperMark, f: Task) -> Result<(), Task>;
    /// Defer `f` to the calling worker's next yield, or hand it back when the
    /// caller is not a pool worker inside a task.
    fn defer_until_yield(&self, f: Task) -> Result<(), Task>;
    /// Run `f` as a blocking point: a pooled worker frees its slot for the
    /// duration (ADR-0123).
    fn while_blocking(&self, f: &mut dyn FnMut());
    /// The safepoint an `await` reaches before it waits.
    fn poll_await(&self);
}

static HOST: OnceLock<&'static dyn SchedulerHost> = OnceLock::new();

/// Register the runtime's scheduler; the first call wins.
// Cost: O(1).
pub(crate) fn install(host: &'static dyn SchedulerHost) {
    let _ = HOST.set(host);
}

// Cost: O(1).
fn host() -> &'static dyn SchedulerHost {
    *HOST.get().expect(
        "scheduler host not registered: Interpreter::new installs it \
         (runtime::worker_pool::host::install)",
    )
}

/// Run `task` on the worker pool.
// Cost: O(1) plus the pool's submission.
pub(crate) fn submit(task: impl FnOnce() + Send + 'static) {
    host().submit(Box::new(task));
}

/// The calling thread's [`KeeperMark`], if it is a pool worker in a task.
// Cost: O(1).
pub(crate) fn keeper_mark() -> Option<KeeperMark> {
    host().keeper_mark()
}

/// Defer `f` to the calling worker's next yield, or hand it back.
// Cost: O(1).
pub(crate) fn defer_until_yield(f: Task) -> Result<(), Task> {
    host().defer_until_yield(f)
}

/// Run `f` as a blocking point and return its result.
// Cost: O(1) plus `f`.
pub(crate) fn while_blocking<R>(f: impl FnOnce() -> R) -> R {
    let mut f = Some(f);
    let mut out = None;
    host().while_blocking(&mut || {
        if let Some(f) = f.take() {
            out = Some(f());
        }
    });
    out.expect("the scheduler host ran the blocking body")
}

/// The safepoint an `await` reaches before it waits.
// Cost: O(1) when no GC stop or profiler is armed.
pub(crate) fn poll_await() {
    host().poll_await();
}
