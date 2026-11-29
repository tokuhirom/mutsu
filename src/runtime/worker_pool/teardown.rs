//! Pool task teardowns in flight, so a requested collection sees what a
//! finished task released (#19546).
//!
//! A pooled task resolves its promise inside its body, but the worker drops
//! its last handles on it (the deferred wake-up's promise clone, the task's
//! rejecter) and adopts its leftover `DESTROY`s (`drop_thread_local_gc_state`)
//! only after the body returns, at the task boundary. The awaiter is woken in
//! between, so it can drop the result and request a collection while the
//! worker still holds the last reference: the `DESTROY`s that drop makes due
//! would then arrive after the collection that should have run them.
//!
//! `$*VM.request-garbage-collection` therefore waits for every teardown that
//! had already begun when it was called. A teardown runs no user code (it
//! delivers deferred wake-ups and drops thread-local state), so the wait is
//! short and cannot depend on the waiter.

use std::collections::BTreeSet;
use std::sync::{Condvar, Mutex, MutexGuard, PoisonError};

struct Teardowns {
    /// The id the next teardown gets.
    next: u64,
    /// Teardowns begun and not yet ended.
    active: BTreeSet<u64>,
}

static TEARDOWNS: Mutex<Teardowns> = Mutex::new(Teardowns {
    next: 0,
    active: BTreeSet::new(),
});
static ENDED: Condvar = Condvar::new();

fn lock() -> MutexGuard<'static, Teardowns> {
    TEARDOWNS.lock().unwrap_or_else(PoisonError::into_inner)
}

/// A task's body returned: its teardown begins. Pass the id to [`end`].
// Cost: O(log a), a = teardowns in flight (at most the worker count).
pub(super) fn begin() -> u64 {
    let mut t = lock();
    let id = t.next;
    t.next += 1;
    t.active.insert(id);
    id
}

/// The teardown `id` finished: the worker holds nothing of the task any more.
// Cost: O(log a), a = teardowns in flight.
pub(super) fn end(id: u64) {
    let mut t = lock();
    t.active.remove(&id);
    drop(t);
    ENDED.notify_all();
}

/// Wait until every teardown begun before this call has ended.
// Cost: O(log a) per wake-up, plus the wait (bounded by the teardowns' own
// work: no user code runs in one).
pub(crate) fn wait_for_begun() {
    let horizon = {
        let t = lock();
        if t.active.is_empty() {
            return;
        }
        t.next
    };
    crate::gc::block_quiescent(|| {
        let mut t = lock();
        while t.active.first().is_some_and(|&oldest| oldest < horizon) {
            t = ENDED.wait(t).unwrap_or_else(PoisonError::into_inner);
        }
    });
}
