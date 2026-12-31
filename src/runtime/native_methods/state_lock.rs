use crate::runtime::*;
use std::sync::OnceLock;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

use super::state::cancellation_map;

#[derive(Debug, Default)]
pub(super) struct LockState {
    pub(super) owner: Option<std::thread::ThreadId>,
    pub(super) recursion: u64,
    /// FIFO queue of async Promises waiting to acquire the lock
    /// (Lock::Async.lock() returns a Promise that becomes Kept when the
    /// waiter becomes the lock owner).
    pub(super) async_waiters: std::collections::VecDeque<crate::value::SharedPromise>,
    /// How many times each condition variable of this lock has been signalled
    /// (`cond-id` -> count). A waiter that polls with `wait_timeout` compares
    /// it before and after: std's `Condvar` reports a notification that lands
    /// as the timeout expires as `timed_out()`, so the count is the only
    /// reliable record that the signal happened (#13184).
    pub(super) signals: HashMap<u64, u64>,
}

impl LockState {
    // Cost: O(1).
    pub(super) fn signal_count(&self, cond_id: u64) -> u64 {
        self.signals.get(&cond_id).copied().unwrap_or(0)
    }

    // Cost: O(1).
    pub(super) fn note_signal(&mut self, cond_id: u64) {
        *self.signals.entry(cond_id).or_insert(0) += 1;
    }
}

#[derive(Debug, Default)]
pub(crate) struct LockRuntime {
    pub(super) state: std::sync::Mutex<LockState>,
    pub(super) lock_cv: std::sync::Condvar,
    condvars: std::sync::Mutex<HashMap<u64, Arc<std::sync::Condvar>>>,
}

type LockStateMap = std::sync::RwLock<HashMap<u64, Arc<LockRuntime>>>;

fn lock_state_map() -> &'static LockStateMap {
    static MAP: OnceLock<LockStateMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::RwLock::new(HashMap::new()))
}

pub(in crate::runtime) fn next_lock_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    let id = COUNTER.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = lock_state_map().write() {
        map.entry(id)
            .or_insert_with(|| Arc::new(LockRuntime::default()));
    }
    id
}

pub(crate) fn next_cancellation_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    let id = COUNTER.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = cancellation_map().lock() {
        map.insert(id, Arc::new(AtomicBool::new(false)));
    }
    id
}

pub(crate) fn cancellation_state(id: u64) -> Option<Arc<AtomicBool>> {
    cancellation_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&id).cloned())
}

/// A timer-driven `:every` cue's in-flight state, registered under its
/// Cancellation id: `busy` is true from tick dispatch to iteration completion,
/// `running_thread` names the worker actually executing the callback. Lets
/// `.cancel` wait (bounded) for the in-flight iteration so no callback side
/// effect lands after `.cancel` returns — see `cue_every_timer` and
/// `native_cancellation`.
pub(super) struct CancellationBusy {
    pub(super) busy: Arc<AtomicBool>,
    pub(super) running_thread: Arc<std::sync::Mutex<Option<std::thread::ThreadId>>>,
}

type CancellationBusyMap = std::sync::Mutex<HashMap<u64, Arc<CancellationBusy>>>;

fn cancellation_busy_map() -> &'static CancellationBusyMap {
    static MAP: OnceLock<CancellationBusyMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

pub(super) fn register_cancellation_busy(id: u64, state: Arc<CancellationBusy>) {
    if id > 0
        && let Ok(mut map) = cancellation_busy_map().lock()
    {
        map.insert(id, state);
    }
}

pub(super) fn cancellation_busy(id: u64) -> Option<Arc<CancellationBusy>> {
    cancellation_busy_map()
        .lock()
        .ok()
        .and_then(|map| map.get(&id).cloned())
}

pub(super) fn drop_cancellation_busy(id: u64) {
    if let Ok(mut map) = cancellation_busy_map().lock() {
        map.remove(&id);
    }
}

// --- Channel-backed act-loop close registry ---
//
// A `.tap` on a live channel-backed supply source starts an act loop
// (`native_methods::act_loop`) that owns the channel receiver; `Tap.close` has
// no other handle on it. Each one registers its tap's close flag here under a
// fresh id recorded on the Tap handle (`act_loop_close_ids`), plus the kick
// that schedules its next drain. `close_act_loop` sets the flag and kicks: the
// drain sees the flag and retires the loop, and the flagged sender refuses
// further sends so an interval-timer heap entry holding the sender retires on
// its next tick.

struct ActLoopClose {
    flag: Arc<AtomicBool>,
    kick: Option<super::supply_channel::DrainHook>,
}

type ActLoopCloseMap = std::sync::Mutex<HashMap<u64, ActLoopClose>>;

fn act_loop_close_map() -> &'static ActLoopCloseMap {
    static MAP: OnceLock<ActLoopCloseMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

// Cost: O(1) amortized.
pub(in crate::runtime) fn register_act_loop_close(flag: Arc<AtomicBool>) -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    let id = COUNTER.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = act_loop_close_map().lock() {
        map.insert(id, ActLoopClose { flag, kick: None });
    }
    id
}

/// Attach the act loop's drain kick to its close entry, so `close_act_loop`
/// retires an idle loop at once instead of on its next event.
#[cfg(not(target_arch = "wasm32"))]
// Cost: O(1).
pub(in crate::runtime) fn attach_act_loop_kick(id: u64, kick: super::supply_channel::DrainHook) {
    if let Ok(mut map) = act_loop_close_map().lock()
        && let Some(entry) = map.get_mut(&id)
    {
        entry.kick = Some(kick);
    }
}

/// Set the close flag for the given act loop, kick it, and drop the registry
/// entry. No-op on a missing id (close racing the loop's own exit).
// Cost: O(1) plus the signal-watcher sweep.
pub(in crate::runtime) fn close_act_loop(id: u64) {
    let entry = act_loop_close_map()
        .lock()
        .ok()
        .and_then(|mut map| map.remove(&id));
    if let Some(entry) = entry {
        entry.flag.store(true, Ordering::Release);
        if let Some(kick) = entry.kick {
            kick();
        }
    }
    // Closing the tap is the one supply teardown mutsu observes synchronously,
    // so a `signal()` supply that has just lost its last tap gives the signal
    // back to its previous disposition here — as rakudo does when the last tap
    // on its signal Supply goes. Unconditional: an act loop that already
    // retired itself has dropped its receiver and unregistered its id, which
    // is the same "no tap left" state with no flag to set.
    crate::runtime::signal_watcher::sweep_retired_registrations();
}

/// Registry-hygiene removal called by the act loop on every exit path, so the
/// map cannot grow for act loops that end on their own.
// Cost: O(1).
pub(in crate::runtime) fn unregister_act_loop_close(id: u64) {
    if let Ok(mut map) = act_loop_close_map().lock() {
        map.remove(&id);
    }
}

pub(crate) fn lock_runtime_by_id(id: u64) -> Option<Arc<LockRuntime>> {
    lock_state_map()
        .read()
        .ok()
        .and_then(|map| map.get(&id).cloned())
}

pub(crate) fn current_thread_id() -> std::thread::ThreadId {
    std::thread::current().id()
}

pub(crate) fn acquire_lock(
    runtime: &LockRuntime,
    me: std::thread::ThreadId,
) -> Result<(), RuntimeError> {
    let mut state = runtime
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Lock state is poisoned"))?;
    loop {
        match state.owner {
            None => {
                state.owner = Some(me);
                state.recursion = 1;
                super::thread_lock_count::note_lock_taken();
                return Ok(());
            }
            Some(owner) if owner == me => {
                state.recursion += 1;
                return Ok(());
            }
            Some(_) => {
                // STW-aware: a thread blocked on lock acquisition counts as
                // quiescent for the GC's cooperative stop-the-world. On wasm
                // it pumps the cooperative scheduler instead, so the task
                // holding the lock gets a chance to release it.
                // On the main program's thread the wait also gives up when a
                // worker's `exit` is waiting to be adopted (ADR-11617, #13052):
                // the holder may be that very worker. The lock is not taken,
                // so the caller must not run what it guards; it unwinds.
                drop(state);
                state = crate::gc::wait_until(&runtime.state, &runtime.lock_cv, |s| {
                    crate::exit_handover::interrupts_current_thread()
                        || match s.owner {
                            None => true,
                            Some(owner) => owner == me,
                        }
                })
                .ok_or_else(|| RuntimeError::new(crate::gc::DEADLOCK_MESSAGE))?;
                if crate::exit_handover::interrupts_current_thread()
                    && state.owner.is_some_and(|owner| owner != me)
                {
                    return Err(RuntimeError::exit_handover_pending());
                }
            }
        }
    }
}

pub(crate) fn release_lock(
    runtime: &LockRuntime,
    me: std::thread::ThreadId,
) -> Result<(), RuntimeError> {
    let mut state = runtime
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Lock state is poisoned"))?;
    match state.owner {
        Some(owner) if owner == me => {
            if state.recursion > 1 {
                state.recursion -= 1;
            } else {
                super::thread_lock_count::note_lock_released();
                hand_on(runtime, state);
            }
            Ok(())
        }
        _ => Err(RuntimeError::new(
            "Attempt to unlock mutex by thread not holding it",
        )),
    }
}

/// Async-flavored lock acquisition used by Lock::Async.lock().
/// Returns a Promise that is Kept immediately if the lock is free, or
/// Planned and enqueued if another waiter holds it. The caller holding
/// the lock must call `async_release_lock` to pass ownership to the
/// next waiter (keeping their Promise).
pub(crate) fn async_acquire_lock(
    runtime: &LockRuntime,
    me: std::thread::ThreadId,
) -> Result<crate::value::SharedPromise, RuntimeError> {
    let mut state = runtime
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Lock state is poisoned"))?;
    let promise = crate::value::SharedPromise::new();
    if state.owner.is_none() && state.async_waiters.is_empty() {
        state.owner = Some(me);
        state.recursion = 1;
        // Promise resolves immediately.
        let _ = promise.try_keep(crate::value::Value::TRUE);
    } else {
        state.async_waiters.push_back(promise.clone());
    }
    Ok(promise)
}

/// Async-flavored unlock: if a waiter is queued, hand ownership to it
/// and keep its Promise. Throws X::Lock::Async::NotLocked when the lock
/// is not held.
pub(crate) fn async_release_lock(runtime: &LockRuntime) -> Result<(), RuntimeError> {
    let state = runtime
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Lock state is poisoned"))?;
    if state.owner.is_none() {
        let mut err = RuntimeError::new("Cannot unlock a Lock::Async that is not currently locked");
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            crate::value::Value::str_from("Cannot unlock a Lock::Async that is not currently locked"),
        );
        let ex = crate::value::Value::make_instance(
            crate::sym!("X::Lock::Async::NotLocked"),
            attrs,
        );
        err.exception = Some(Box::new(ex));
        return Err(err);
    }
    hand_on(runtime, state);
    Ok(())
}

/// The holder of the lock is done with it: the promise that waits longest
/// (`Lock::Async.lock`) gets it, or else it is free and a waiting thread may
/// take it.
// Cost: O(1), plus what waits for the promise.
fn hand_on(runtime: &LockRuntime, mut state: std::sync::MutexGuard<'_, LockState>) {
    if let Some(next) = state.async_waiters.pop_front() {
        // Transfer ownership to the next waiter and keep their Promise.
        // We use the current thread's id as the owner because async locks
        // do not track per-thread ownership in a meaningful way in our
        // single-threaded unit test model; cross-thread behavior still
        // works because the queue ordering is preserved.
        state.owner = Some(current_thread_id());
        state.recursion = 1;
        drop(state);
        let _ = next.try_keep(crate::value::Value::TRUE);
    } else {
        state.owner = None;
        state.recursion = 0;
        // Drop the MutexGuard before notifying to reduce contention:
        // waiters wake up and can immediately try to acquire the mutex.
        drop(state);
        runtime.lock_cv.notify_one();
    }
}

pub(super) fn ensure_condition(
    runtime: &LockRuntime,
    cond_id: u64,
) -> Option<Arc<std::sync::Condvar>> {
    runtime.condvars.lock().ok().map(|mut map| {
        map.entry(cond_id)
            .or_insert_with(|| Arc::new(std::sync::Condvar::new()))
            .clone()
    })
}

pub(super) fn next_condition_id() -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    COUNTER.fetch_add(1, Ordering::Relaxed)
}

// --- Counting semaphore registry ---

#[derive(Debug)]
pub(crate) struct SemaphoreRuntime {
    pub(super) state: std::sync::Mutex<i64>,
    pub(super) cv: std::sync::Condvar,
}

type SemaphoreMap = std::sync::RwLock<HashMap<u64, Arc<SemaphoreRuntime>>>;

fn semaphore_map() -> &'static SemaphoreMap {
    static MAP: OnceLock<SemaphoreMap> = OnceLock::new();
    MAP.get_or_init(|| std::sync::RwLock::new(HashMap::new()))
}

pub(in crate::runtime) fn next_semaphore_id(permits: i64) -> u64 {
    static COUNTER: AtomicU64 = AtomicU64::new(1);
    let id = COUNTER.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = semaphore_map().write() {
        map.entry(id).or_insert_with(|| {
            Arc::new(SemaphoreRuntime {
                state: std::sync::Mutex::new(permits),
                cv: std::sync::Condvar::new(),
            })
        });
    }
    id
}

pub(crate) fn semaphore_runtime_by_id(id: u64) -> Option<Arc<SemaphoreRuntime>> {
    semaphore_map()
        .read()
        .ok()
        .and_then(|map| map.get(&id).cloned())
}

pub(crate) fn semaphore_acquire(rt: &SemaphoreRuntime) -> Result<(), RuntimeError> {
    // STW-aware: blocked acquirers count as quiescent for the GC's
    // cooperative stop-the-world (and pump the scheduler on wasm).
    // Interrupted on the main program's thread by a worker's pending `exit`,
    // as `acquire_lock` is (#13052).
    let mut state = crate::gc::wait_until(&rt.state, &rt.cv, |s| {
        *s > 0 || crate::exit_handover::interrupts_current_thread()
    })
    .ok_or_else(|| RuntimeError::new(crate::gc::DEADLOCK_MESSAGE))?;
    if *state == 0 {
        return Err(RuntimeError::exit_handover_pending());
    }
    *state -= 1;
    Ok(())
}

pub(crate) fn semaphore_try_acquire(rt: &SemaphoreRuntime) -> Result<bool, RuntimeError> {
    let mut state = rt
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Semaphore state poisoned"))?;
    if *state > 0 {
        *state -= 1;
        Ok(true)
    } else {
        Ok(false)
    }
}

pub(crate) fn semaphore_release(rt: &SemaphoreRuntime) -> Result<(), RuntimeError> {
    let mut state = rt
        .state
        .lock()
        .map_err(|_| RuntimeError::new("Semaphore state poisoned"))?;
    *state += 1;
    drop(state);
    rt.cv.notify_one();
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A waiter that polls with `wait_timeout` decides whether it was
    /// signalled from this count, per condition (#13184).
    #[test]
    fn signal_count_is_per_condition() {
        let mut state = LockState::default();
        assert_eq!(state.signal_count(1), 0);
        state.note_signal(1);
        state.note_signal(1);
        state.note_signal(2);
        assert_eq!(state.signal_count(1), 2);
        assert_eq!(state.signal_count(2), 1);
        assert_eq!(state.signal_count(3), 0);
    }
}
