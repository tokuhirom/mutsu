//! The VM poll network's state byte (ADR-0106): which poll consumers (the GC,
//! the profiler, ADR-18012's code watch) are armed, resolved once per process
//! and read with one relaxed load. It lives below the VM (ADR-22524 D2) because
//! the profiler's regions and the GC read it too; the polls themselves are the
//! VM's (`vm::vm_poll`).

struct PollTriggers {
    gc: bool,
    profiler: bool,
}

/// Resolve the poll policy and arm the profiler, exactly once per process.
///
/// Nothing on the hot path calls this any more — [`state`] reads its result
/// out of a relaxed byte instead — but the `OnceLock` stays as the thing that
/// makes "exactly once" true, because arming the profiler has side effects
/// (the tick thread, the per-thread buffers) that must happen once and only
/// when armed.
///
/// The combined `armed` flag that used to live here is gone: [`armed`] is now
/// `gc || profiler` read off the same byte, so there is no second copy of that
/// disjunction to keep in step.
fn triggers() -> &'static PollTriggers {
    static TRIGGERS: std::sync::OnceLock<PollTriggers> = std::sync::OnceLock::new();
    TRIGGERS.get_or_init(|| {
        let gc = crate::gc::gc_safepoints_armed();
        let profiler = profile_enabled();
        if profiler {
            // Everything the sampler allocates -- the tick thread, the
            // per-thread buffers -- comes into existence here and nowhere
            // else, so a disarmed run carries none of it (gate 1b).
            crate::profile::arm();
        }
        PollTriggers { gc, profiler }
    })
}

/// [`triggers`] as a single relaxed byte, so the dispatch loop does not resolve
/// a `OnceLock` for a value that is fixed for the life of the process.
///
/// `vm_run_loop` asks [`armed`], then hands the same opcode to the VM's `poll_code`,
/// which asked the same `OnceLock` again one call later; `gc_safepoint_armed`
/// then resolved a second one in `gc::safepoint`. Three derefs per executed
/// opcode, and `OnceLock`'s state load plus branch is not free at that
/// frequency (1.56% of a tight loop's instructions across all five holders).
/// The byte is written once, by [`state`]'s cold resolver, from exactly the
/// `triggers()` it would otherwise have read.
///
/// [`STATE_UNRESOLVED`] (zero, the initial value) is the conservative value:
/// it sends the reader to the resolver, so a poll reached before the policy has
/// ever been read behaves exactly as it did before.
static STATE: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(STATE_UNRESOLVED);
const STATE_UNRESOLVED: u8 = 0;
const STATE_RESOLVED: u8 = 1;
pub(crate) const STATE_GC: u8 = 2;
pub(crate) const STATE_PROFILER: u8 = 4;
/// A BEGIN body is being recorded somewhere in the process (ADR-18012 S1):
/// every dispatch-loop entry reports its code object to
/// the runtime's `begin_replay::watch`. Set and cleared at run time, unlike
/// the bits above.
pub(crate) const STATE_CODE_WATCH: u8 = 8;

#[inline(always)]
pub(crate) fn state() -> u8 {
    let s = STATE.load(std::sync::atomic::Ordering::Relaxed);
    if s != STATE_UNRESOLVED {
        return s;
    }
    resolve_state()
}

#[cold]
fn resolve_state() -> u8 {
    let t = triggers();
    let mut s = STATE_RESOLVED;
    if t.gc {
        s |= STATE_GC;
    }
    if t.profiler {
        s |= STATE_PROFILER;
    }
    // Only the first resolve stores: a racing one must not drop a
    // `STATE_CODE_WATCH` bit set in between.
    match STATE.compare_exchange(
        STATE_UNRESOLVED,
        s,
        std::sync::atomic::Ordering::Relaxed,
        std::sync::atomic::Ordering::Relaxed,
    ) {
        Ok(_) => s,
        Err(current) => current,
    }
}

/// Whether at least one poll consumer is armed.
///
/// This is the single cached gate used by the bytecode dispatch loops. With
/// both consumers disabled, the loop does not enter the VM's `poll` at all.
/// Whether a BEGIN body is being recorded somewhere in the process.
// Cost: O(1).
#[inline(always)]
pub(crate) fn code_watch_on() -> bool {
    state() & STATE_CODE_WATCH != 0
}

/// Turn the code-entry report on or off (ADR-18012 S1). The caller serializes
/// these calls (`begin_replay::watch`).
// Cost: O(1).
pub(crate) fn set_code_watch(on: bool) {
    // Resolve the other bits first: a resolve after this store would
    // overwrite it.
    let _ = state();
    if on {
        STATE.fetch_or(STATE_CODE_WATCH, std::sync::atomic::Ordering::SeqCst);
    } else {
        STATE.fetch_and(!STATE_CODE_WATCH, std::sync::atomic::Ordering::SeqCst);
    }
}

#[inline(always)]
pub(crate) fn armed() -> bool {
    state() & (STATE_GC | STATE_PROFILER) != 0 || test_profiler_enabled()
}

/// Whether the profiler consumer is armed.  JIT code generation uses this
/// process-lifetime decision to select the location-carrying helper ABI, so a
/// disarmed native backedge keeps the original one-argument helper shape.
#[inline]
pub(crate) fn profiler_armed() -> bool {
    state() & STATE_PROFILER != 0 || test_profiler_enabled()
}

/// Whether this run profiles at all, decided by the profiler's own option
/// surface (`--profile`, or `MUTSU_PROFILE=1`): see `profile::options`.
pub(crate) fn profile_enabled() -> bool {
    crate::profile::options::armed()
}

#[cfg(test)]
pub(crate) static TEST_PROFILER_ARMED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

#[cfg(test)]
pub(crate) fn test_profiler_enabled() -> bool {
    TEST_PROFILER_ARMED.load(std::sync::atomic::Ordering::Relaxed)
}

#[cfg(not(test))]
#[inline]
pub(crate) fn test_profiler_enabled() -> bool {
    false
}
