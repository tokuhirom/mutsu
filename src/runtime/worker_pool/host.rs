//! The worker pool as the lower layers' scheduler (ADR-10779 D5): the
//! `value` promise path and `gc::stw` reach it through
//! [`crate::scheduler_host`], which this registers.

use crate::scheduler_host::{KeeperMark, SchedulerHost, Task};

struct PoolScheduler;

impl SchedulerHost for PoolScheduler {
    // Cost: O(1) plus the pool's submission.
    fn submit(&self, task: Task) {
        super::submit(task);
    }

    // Cost: O(1).
    fn keeper_mark(&self) -> Option<KeeperMark> {
        #[cfg(not(target_arch = "wasm32"))]
        return super::keeper_mark().map(super::KeeperMark::into_host);
        #[cfg(target_arch = "wasm32")]
        return None;
    }

    // Cost: O(1).
    fn defer_to_keeper(&self, mark: &KeeperMark, f: Task) -> Result<(), Task> {
        #[cfg(not(target_arch = "wasm32"))]
        return match super::KeeperMark::from_host(mark) {
            Some(own) => own.defer(f),
            None => Err(f),
        };
        #[cfg(target_arch = "wasm32")]
        {
            let _ = mark;
            Err(f)
        }
    }

    // Cost: O(1).
    fn defer_until_yield(&self, f: Task) -> Result<(), Task> {
        super::defer_until_yield(f)
    }

    // Cost: O(1) plus `f`.
    fn while_blocking(&self, f: &mut dyn FnMut()) {
        let _blocking = super::enter_blocking();
        f();
    }

    // Cost: O(1) when no GC stop or profiler is armed.
    fn poll_await(&self) {
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Await, 0);
    }
}

static POOL_SCHEDULER: PoolScheduler = PoolScheduler;

/// Register the worker pool as the lower layers' scheduler. Called from
/// `Interpreter::new`; the first call wins.
// Cost: O(1).
pub(crate) fn install() {
    crate::scheduler_host::install(&POOL_SCHEDULER);
}
