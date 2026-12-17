//! The VM poll network shared by safepoint consumers (ADR-0106 Slices 1-2).
//!
//! GC is the first consumer of the network and the profiler is the second.
//! Everything the profiler does sits **inside** the armed branch, never before
//! it: a disarmed run must not pay so much as an atomic load per opcode, which
//! is what ADR-0106 §8 gate 1 measures.

use crate::gc::SafepointKind;
use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;

/// The site carried by a poll is the bytecode instruction pointer that caused
/// it. A `u32` matches bytecode jump operands and keeps the JIT helper ABI
/// compact. Non-dispatch safepoints use zero until they have an instruction
/// pointer of their own.
pub(crate) type PollSite = u32;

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
/// `vm_run_loop` asks [`armed`], then hands the same opcode to [`poll_code`],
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
const STATE_GC: u8 = 2;
const STATE_PROFILER: u8 = 4;
/// A BEGIN body is being recorded somewhere in the process (ADR-18012 S1):
/// every dispatch-loop entry reports its code object to
/// [`crate::runtime::begin_replay::watch`]. Set and cleared at run time, unlike
/// the bits above.
const STATE_CODE_WATCH: u8 = 8;

#[inline(always)]
fn state() -> u8 {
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
/// both consumers disabled, the loop does not enter [`poll`] at all.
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

/// Where a bytecode dispatch loop polls, read once at loop entry (the policy is
/// fixed for the life of the process, so hoisting it costs nothing in
/// correctness and removes every per-opcode load).
///
/// # Polls sit on back-edges, not on every opcode (#8821)
///
/// With only the GC consumer armed — every default run — a dispatch loop
/// polls at its entry and after every **backward** control transfer (an op
/// that leaves `ip` at or before its own index: `nqp::while`'s sunk
/// `Jump(loop_start)`, a backward `goto`). A compound loop op (`while`, `for`,
/// C-style, `repeat`) iterates inside one `exec_one`, and each of its
/// iterations re-enters `Interpreter::run_range`, which polls at its entry.
/// Calls and returns have safepoints of their own (`SafepointKind::Call` /
/// `Return`).
///
/// That keeps the stop-the-world bound (`gc::stw`): between two polls on one
/// thread, the dispatch loop only moves `ip` forward, so it executes at most
/// one chunk's worth of straight-line ops, plus a bounded nesting of
/// non-repeating `run_range`s (`try`, `given`, a `do` block), each of which is
/// itself straight-line. Anything that repeats does so through a back-edge, a
/// `run_range` iteration or a call, and every one of those polls. A single op
/// that runs long in native code (a big `sort`) was never a safepoint either,
/// before or after. Getting this wrong costs liveness, not soundness: a
/// collector that cannot reach quiescence times out and backs off.
///
/// With the profiler armed, every opcode still polls. The exact line counts
/// (`record_line`) need to see each line transition, and ADR-0106 §D4's
/// region attribution assumes the gap between a tick and the next poll is
/// one opcode, so profile runs keep the old placement exactly.
///
/// It is also the proof that a loop reported its code to ADR-18012 S1's code
/// watch: its fields are private, [`DispatchPolls::enter`] is its only
/// constructor, and both ways to run a code object's ops take one --
/// `Interpreter::exec_one` (the only caller of the per-op dispatch) and
/// `vm_jit::call_native` (the only call into native code). So a new dispatch
/// loop cannot run an op without reporting its code; it does not compile.
#[derive(Clone, Copy)]
pub(crate) struct DispatchPolls {
    armed: bool,
    every_op: bool,
}

impl DispatchPolls {
    /// The polls of a dispatch loop starting to run `code`.
    ///
    /// Every loop that executes a code object's ops takes its polls here, on
    /// entry, so this is also where a loop reports which code it runs while a
    /// BEGIN body is recorded (`STATE_CODE_WATCH`): there is no other way to
    /// build a `DispatchPolls`, so a new loop cannot skip the report.
    // Cost: O(1) (the same state load `armed` makes, plus a bit test).
    #[inline(always)]
    pub(crate) fn enter(code: &CompiledCode) -> Self {
        if state() & STATE_CODE_WATCH != 0 {
            crate::runtime::begin_replay::watch::note_code_entry(code);
        }
        DispatchPolls {
            armed: armed(),
            every_op: profiler_armed(),
        }
    }

    /// Whether the loop polls before the op at `ip`, given whether `ip` was
    /// reached by a backward transfer (or is the loop's entry).
    #[inline(always)]
    pub(crate) fn due(self, backward: bool) -> bool {
        self.armed && (self.every_op || backward)
    }

    /// Whether a back-edge that has no op of its own (an empty loop body)
    /// polls: only when the ops around it do not already poll one by one.
    #[inline(always)]
    pub(crate) fn due_without_ops(self, backward: bool) -> bool {
        self.armed && !self.every_op && backward
    }
}

/// Whether the profiler consumer is armed.  JIT code generation uses this
/// process-lifetime decision to select the location-carrying helper ABI, so a
/// disarmed native backedge keeps the original one-argument helper shape.
#[inline]
pub(crate) fn profiler_armed() -> bool {
    state() & STATE_PROFILER != 0 || test_profiler_enabled()
}

/// Run the consumers for one VM poll.
#[inline(always)]
pub(crate) fn poll(kind: SafepointKind, site: PollSite) {
    count_poll();
    let s = state();
    if s & STATE_GC != 0 {
        // `armed` was checked by the caller for the hot dispatch-loop sites;
        // this entry point is also used directly at call/re-entry boundaries.
        crate::gc::gc_safepoint_armed(kind);
    }
    if s & STATE_PROFILER != 0 || test_profiler_enabled() {
        profiler_poll(kind, site);
    }
}

/// Poll with the bytecode chunk and the running interpreter available, for the
/// exact line counts and for the sampler's stack walk.  Non-dispatch
/// boundaries use [`poll`] because they do not own an instruction pointer.
///
/// The profiler runs *before* the GC consumer: the line was entered at this ip
/// whatever the collector then does, and time spent inside a collect is not
/// time this line was running (`profile::exclude_non_raku` discounts it).
///
/// `arrival` says the poll stands where control just *arrived* by coming back
/// around a loop — a backward transfer, or a compound loop entering its body
/// for the next trip — so the line counts a hit even when it is the line the
/// previous poll stood on (`profile::end_line_visit`, #8737). It is only read
/// inside the armed-profiler branch.
#[inline(always)]
pub(crate) fn poll_code(
    kind: SafepointKind,
    site: PollSite,
    code: &CompiledCode,
    interp: &Interpreter,
    arrival: bool,
) {
    count_poll();
    let s = state();
    if s & STATE_PROFILER != 0 || test_profiler_enabled() {
        if arrival {
            crate::profile::end_line_visit(interp.routine_stack().len());
        }
        record_line(code, site, interp);
    }
    if s & STATE_GC != 0 {
        crate::gc::gc_safepoint_armed(kind);
    }
    if s & STATE_PROFILER != 0 || test_profiler_enabled() {
        profiler_poll(kind, site);
    }
}

/// How many polls ([`poll`] and [`poll_code`], interpreted and native) ran,
/// under `MUTSU_VM_STATS`: the observable for #8821's placement — it scales
/// with back-edges, loop iterations and calls, not with executed opcodes,
/// unless the profiler is armed.
static POLLS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

#[inline(always)]
fn count_poll() {
    if crate::stats_gate::enabled() {
        POLLS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    }
}

/// [`POLLS`] so far, for the `MUTSU_VM_STATS` report.
pub(crate) fn polls_so_far() -> u64 {
    POLLS.load(std::sync::atomic::Ordering::Relaxed)
}

impl Interpreter {
    /// `exec_one` for a dispatch loop with no poll of its own — the call fast
    /// paths' body loops, the lazy-pull and `given` inner loops — placing its
    /// polls the way [`DispatchPolls`] places the main loops' (#8821, #11660).
    /// The caller reads `polls` once, before its loop, so a disarmed run pays
    /// no per-op load here.
    ///
    /// It polls after a backward transfer, so those loops keep the same
    /// stop-the-world bound as the polled ones; before #8821 they did not poll
    /// at all, and a sunk `nqp::while` in a fast-called sub ran its whole loop
    /// without a safepoint. With the profiler armed it also polls before every
    /// op, so `record_line` sees each line a fast-called body runs (#11660):
    /// without it those bodies were missing from the line table with the JIT
    /// off while native code's `profile_line` hooks counted them, breaking
    /// ADR-0106 §8 gate 4.
    // Cost: O(1) on top of `exec_one` (an `ip` compare; a poll only on a
    // backward transfer, or per op while the profiler is armed).
    /// [`Self::exec_one_backedge_polled`] for a loop that runs a whole body,
    /// which resumes a callee's `succeed`/`proceed` a flattened ladder it
    /// opened catches (ADR-22515 D4); `given_base` is the scope-record depth
    /// at the loop's entry.
    // Cost: as `exec_one_backedge_polled`; a failed op pays `ladder_catch`'s
    // O(1) probe.
    #[inline(always)]
    pub(crate) fn exec_one_ladder_polled(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &crate::opcode::CompiledFns,
        polls: DispatchPolls,
        given_base: usize,
    ) -> Result<(), crate::value::RuntimeError> {
        let op_ip = *ip;
        let r = self.exec_one_backedge_polled(code, ip, compiled_fns, polls);
        if let Err(e) = &r
            && let Some(target) = self.ladder_catch(code, given_base, op_ip, e)
        {
            *ip = target;
            return Ok(());
        }
        r
    }

    #[inline(always)]
    pub(crate) fn exec_one_backedge_polled(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &crate::opcode::CompiledFns,
        polls: DispatchPolls,
    ) -> Result<(), crate::value::RuntimeError> {
        let op_ip = *ip;
        if polls.due(false) {
            // Only reached with the profiler armed (`every_op`). A loop
            // arrival was already polled as one, after the backward transfer
            // below; this poll on the same line is not a transition.
            poll_code(SafepointKind::Backedge, op_ip as u32, code, self, false);
        }
        let r = self.exec_one(code, ip, compiled_fns, polls);
        // The success path answers a fresh `Ok(())` instead of moving `r`
        // through: returning the (large) `Result` itself made every caller
        // copy its error payload on every op, before testing the
        // discriminant (~11 instructions per executed op), as `exec_one`
        // found for its own wrapper (#12151).
        if r.is_ok() {
            if *ip <= op_ip && polls.due(true) {
                poll_code(SafepointKind::Backedge, *ip as u32, code, self, true);
            }
            return Ok(());
        }
        r
    }
}

/// Record a line entry without making it a GC safepoint: the exact count, and
/// a sample if this thread's tick is due.
///
/// The JIT emits a call to this at every line transition inside a compiled
/// body, and only while the profiler is armed. It is what keeps native code
/// sampling at line granularity instead of once per native body entry — the
/// time half of the parity #8713 established for the counts, and ADR-0106 §8
/// gate 4. The helper keeps the gate for test and future callers.
#[inline]
pub(crate) fn record_line(code: &CompiledCode, site: PollSite, interp: &Interpreter) {
    if profiler_armed() {
        // Resolved once and handed to both consumers: the exact counter needs
        // it to spot a line transition and the sampler needs it to know where
        // this poll stands.
        let here = code
            .location_at(site as usize)
            .map(|(file, line)| crate::profile::LineLocation { file, line });
        #[cfg(feature = "alloc-stats")]
        crate::alloc_stats::set_current_line(here);
        crate::profile::record_line_at(code, here, interp.routine_stack().len());
        crate::profile::sample_if_due(interp, here);
    }
}

/// Whether this run profiles at all, decided by the profiler's own option
/// surface (`--profile`, or `MUTSU_PROFILE=1`): see `profile::options`.
fn profile_enabled() -> bool {
    crate::profile::options::armed()
}

/// The poll-network half of the profiler consumer that needs no interpreter:
/// the test hook that pins the JIT's site ABI. The sampler proper runs beside
/// it in [`poll_code`], where the interpreter's Raku stack is in hand.
#[inline]
fn profiler_poll(_kind: SafepointKind, _site: PollSite) {
    #[cfg(test)]
    if test_profiler_enabled() {
        TEST_POLLS
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .push((_kind, _site));
    }
}

#[cfg(test)]
static TEST_PROFILER_ARMED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

#[cfg(test)]
static TEST_POLLS: std::sync::Mutex<Vec<(SafepointKind, PollSite)>> =
    std::sync::Mutex::new(Vec::new());

#[cfg(test)]
fn test_profiler_enabled() -> bool {
    TEST_PROFILER_ARMED.load(std::sync::atomic::Ordering::Relaxed)
}

#[cfg(not(test))]
#[inline]
fn test_profiler_enabled() -> bool {
    false
}

#[cfg(all(test, feature = "jit"))]
mod tests {
    use super::*;
    use std::sync::MutexGuard;

    fn test_lock() -> MutexGuard<'static, ()> {
        static LOCK: std::sync::OnceLock<std::sync::Mutex<()>> = std::sync::OnceLock::new();
        LOCK.get_or_init(|| std::sync::Mutex::new(()))
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    #[test]
    fn jit_safepoint_forwards_the_backedge_site_to_the_second_consumer() {
        let _lock = test_lock();
        // Built BEFORE the consumer is armed: `Interpreter::new` polls the
        // network itself (`SafepointKind::Construct`), so arming first would
        // put that poll in the log this test reads.
        let code = crate::opcode::CompiledCode::new();
        let mut interp = crate::runtime::Interpreter::new();
        TEST_POLLS
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .clear();
        TEST_PROFILER_ARMED.store(true, std::sync::atomic::Ordering::Relaxed);

        // The helper has the same ABI used by Cranelift. Calling it here pins
        // the value that a generated native backedge supplies to vm_poll.
        unsafe {
            super::super::vm_jit_helpers::profile_safepoint(&mut interp, &code, 73);
        }

        TEST_PROFILER_ARMED.store(false, std::sync::atomic::Ordering::Relaxed);
        assert_eq!(
            *TEST_POLLS
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner()),
            vec![(SafepointKind::Backedge, 73)]
        );
    }
}
