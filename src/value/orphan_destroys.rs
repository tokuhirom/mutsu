//! `DESTROY`s queued on a thread that can no longer run them (#19546).
//!
//! An instance's `DESTROY` is queued on the thread that drops its last
//! reference (`PENDING_INSTANCE_DESTROYS`, thread-local), and that thread's
//! interpreter runs it at its next drain point. A pool worker can drop the last
//! reference after its task body has finished: the `start` closure keeps its
//! promise and only then releases its own handle on it, so when the awaiting
//! thread has already dropped the result, the worker's release is the death.
//! No interpreter is left on the worker to run that queue, and the task
//! boundary (`drop_thread_local_gc_state`) used to discard it: a `start`
//! batch's `DESTROY`s silently never ran.
//!
//! Those leftovers now move here instead, and the next drain point on any
//! interpreter (`Interpreter::run_pending_instance_destroys`) runs them, as
//! rakudo runs a finalizer on whichever thread collects the object.

use std::sync::Mutex;
use std::sync::atomic::{AtomicBool, Ordering};

use super::PendingInstanceDestroy;

static ORPHANED: Mutex<Vec<PendingInstanceDestroy>> = Mutex::new(Vec::new());

/// Whether `ORPHANED` may be non-empty: lets every drain point skip the lock.
static ANY_ORPHANED: AtomicBool = AtomicBool::new(false);

/// Hand `items`, queued on a thread with no interpreter left to run them, to
/// whichever interpreter drains next.
// Cost: O(n), n = items handed over (amortized push).
pub(crate) fn adopt(mut items: Vec<PendingInstanceDestroy>) {
    if items.is_empty() {
        return;
    }
    let mut orphaned = ORPHANED
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    orphaned.append(&mut items);
    ANY_ORPHANED.store(true, Ordering::Release);
}

/// Take every orphaned `DESTROY` for the calling interpreter to run.
// Cost: O(1) when none are queued (one atomic load); otherwise one lock and a
// `Vec` move.
pub(crate) fn take() -> Vec<PendingInstanceDestroy> {
    if !ANY_ORPHANED.load(Ordering::Acquire) {
        return Vec::new();
    }
    let mut orphaned = ORPHANED
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ANY_ORPHANED.store(false, Ordering::Release);
    std::mem::take(&mut *orphaned)
}
