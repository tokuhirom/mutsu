//! Joining `Thread`s whose code has finished, without waiting for `.finish`
//! (#18667).
//!
//! A `Thread.start` thread's join handle waits in `THREAD_HANDLES` (or
//! `APP_LIFETIME_THREAD_HANDLES`) for a `.finish` / `.join`, or for the
//! normal-completion join at exit. A program that never calls `.finish` (a
//! fire-and-forget `Thread.start`, or one that ends with `exit`) left every
//! finished thread unjoined for the rest of the process: its stack stayed
//! mapped, and ThreadSanitizer reported each one as a thread leak.
//!
//! So a thread queues its own id as the last step of its body, and the next
//! `Thread.start` joins the queued threads that have finished. Their outcome is
//! kept for a later `.finish`, which still answers and counts the join as it
//! did when it joined the thread itself. As the process ends, the finished
//! threads are joined and the ones still running are detached
//! ([`settle_threads_at_exit`]).

use std::collections::HashMap;
use std::sync::{LazyLock, Mutex, PoisonError};

/// Ids of threads whose body has returned and which nothing has joined yet.
static FINISHED: Mutex<Vec<u64>> = Mutex::new(Vec::new());

/// Threads joined here before anything called `.finish` on them: whether the
/// thread panicked, for that `.finish` to report.
static REAPED: LazyLock<Mutex<HashMap<u64, bool>>> = LazyLock::new(Default::default);

/// Queue `thread_id` for joining. Called by the thread itself, as the last
/// step of its body.
// Cost: O(1) amortized.
pub(super) fn note_thread_body_finished(thread_id: u64) {
    FINISHED
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .push(thread_id);
}

/// What a registry held for a queued id.
enum Lookup {
    /// The thread has exited (or the caller waits for it to) and its handle
    /// is taken out.
    Finished(crate::thread_compat::JoinHandle<()>),
    /// It queued its id but is still exiting (thread-local destructors).
    Exiting,
    /// No registry holds it: a `.finish` already joined it.
    Gone,
}

// Cost: O(1).
fn take_if_finished(
    registry: &Mutex<HashMap<u64, crate::thread_compat::JoinHandle<()>>>,
    thread_id: u64,
    wait_exiting: bool,
) -> Lookup {
    let mut handles = registry.lock().unwrap_or_else(PoisonError::into_inner);
    let exiting = match handles.get(&thread_id) {
        Some(handle) => !(wait_exiting || handle.is_finished()),
        None => return Lookup::Gone,
    };
    if exiting {
        return Lookup::Exiting;
    }
    match handles.remove(&thread_id) {
        Some(handle) => Lookup::Finished(handle),
        None => Lookup::Gone,
    }
}

/// Join every queued thread that has exited. One still exiting (its body has
/// returned, its thread-local destructors have not) stays queued for the next
/// call, unless `wait_exiting` asks to wait for it: the exit path, the last
/// chance to join it. Never waits for a thread still running Raku code: only a
/// thread that queued its id, as the last step of its body, is joined.
///
/// A thread registers its handle while holding the registry's lock across the
/// spawn (`spawn_thread_body`), so a queued id whose handle is missing was
/// joined by `.finish`, never one not registered yet.
// Cost: O(f), f = ids queued since the last call; amortized O(1) per thread.
pub(crate) fn reap_finished_threads(wait_exiting: bool) {
    let queued = std::mem::take(&mut *FINISHED.lock().unwrap_or_else(PoisonError::into_inner));
    if queued.is_empty() {
        return;
    }
    let mut exiting = Vec::new();
    for thread_id in queued {
        let lookup = match take_if_finished(&super::THREAD_HANDLES, thread_id, wait_exiting) {
            Lookup::Gone => {
                take_if_finished(&super::APP_LIFETIME_THREAD_HANDLES, thread_id, wait_exiting)
            }
            found => found,
        };
        match lookup {
            Lookup::Finished(handle) => {
                // Bounded: the thread's body has returned. Counted quiescent,
                // as every join is, for the collector's stop-the-world.
                let panicked = crate::gc::block_quiescent(|| handle.join()).is_err();
                REAPED
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .insert(thread_id, panicked);
            }
            Lookup::Exiting => exiting.push(thread_id),
            Lookup::Gone => {}
        }
    }
    if !exiting.is_empty() {
        FINISHED
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .extend(exiting);
    }
}

/// The outcome of a thread [`reap_finished_threads`] already joined, taken
/// out for its `.finish`: `Some(panicked)`, or `None` when it was not reaped.
// Cost: O(1).
pub(super) fn take_reaped(thread_id: u64) -> Option<bool> {
    REAPED
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .remove(&thread_id)
}

/// Settle every `Thread` handle as the process ends: join the threads whose
/// body has returned, and detach the rest. Those are the threads `exit` does
/// not wait for (rakudo ends the process without them) and the `app_lifetime`
/// ones. A detached thread that finishes during the teardown is released by
/// the OS instead of being left unjoined.
// Cost: O(t), t = registered threads.
pub(crate) fn settle_threads_at_exit() {
    reap_finished_threads(true);
    for registry in [&super::THREAD_HANDLES, &super::APP_LIFETIME_THREAD_HANDLES] {
        // Dropping a join handle detaches its thread.
        registry
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clear();
    }
}
