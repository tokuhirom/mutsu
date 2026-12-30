//! The specializing tier of ADR-22739: hot routine bodies compiled for the
//! types they were observed with, with guards and deoptimization back into the
//! interpreter.
//!
//! Stage S0 holds what the stages after it measure with: the
//! `MUTSU_SPEC_TIER` switch and the `MUTSU_VM_STATS` counters (routine
//! entries, specializations, guards, deoptimizations by reason).
//!
//! Stage S1 adds the type feedback (D2): every routine body counts its entries
//! (`Interpreter::spec_note_entry`, at the JIT entry hook every body start
//! passes), and while its profile records (entries 50 to 1,000), the numeric
//! ops record their operands' kinds and the method calls their receiver's and
//! result's (`mutsu_core::opcode::spec_profile`). Nothing is compiled from it
//! yet.

use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

#[cfg(feature = "jit")]
use super::*;
#[cfg(feature = "jit")]
use crate::opcode::spec_profile::Crossed;

/// Whether the specializing tier may run: the JIT is on (the tier emits
/// Cranelift code through its engine), `MUTSU_SPEC_TIER` is not `off`/`0`,
/// and the profiler is not armed (a compiled body reports no lines, so its
/// runs would be missing from the hit counts).
// Cost: O(1) (one `OnceLock` read and one relaxed load).
#[inline]
pub(crate) fn spec_tier_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    crate::jit_flag::jit_enabled()
        && *ENABLED.get_or_init(|| {
            !crate::opcode::frame_needs::full_frames()
                && spec_tier_from_env(std::env::var("MUTSU_SPEC_TIER").ok())
        })
        && !crate::vm::vm_poll::profiler_armed()
}

/// `MUTSU_SPEC_TIER=why`: the tier is on and reports each body it declines
/// to compile, with the op that stopped it, on stderr.
// Cost: O(1) after the first call.
pub(crate) fn spec_tier_why() -> bool {
    static WHY: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *WHY.get_or_init(|| {
        std::env::var("MUTSU_SPEC_TIER").is_ok_and(|v| v.eq_ignore_ascii_case("why"))
    })
}

/// `MUTSU_SPEC_STRESS=1` (ADR-22739 D7): a compiled body stops right after
/// its first effect, so every run that calls continues on a frame.
// Cost: O(1) after the first call.
pub(crate) fn spec_stress() -> bool {
    static STRESS: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *STRESS.get_or_init(|| std::env::var("MUTSU_SPEC_STRESS").is_ok_and(|v| v == "1"))
}

/// The `MUTSU_SPEC_TIER` value's meaning: on unless it says `off` or `0`.
/// An unrecognized value warns once and keeps the default.
// Cost: O(1).
fn spec_tier_from_env(value: Option<String>) -> bool {
    match value.as_deref() {
        None => true,
        Some(v) if v == "0" || v.eq_ignore_ascii_case("off") => false,
        Some(v) if v == "1" || v.eq_ignore_ascii_case("on") || v.eq_ignore_ascii_case("why") => {
            true
        }
        Some(other) => {
            eprintln!(
                "[mutsu spec-tier] warning: unrecognized MUTSU_SPEC_TIER={other:?}, defaulting to on"
            );
            true
        }
    }
}

/// Why a specialization handed control back to the interpreter (ADR-22739
/// D4, D5). One counter per reason in [`stats_line`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DeoptReason {
    /// A value's class differed from the observed one.
    ClassGuard,
    /// A value's kind (Int, Num, Str, ...) differed from the observed one.
    KindGuard,
    /// Native integer arithmetic overflowed into a big integer.
    Overflow,
    /// The program changed a fact the code relied on (the spec gate epoch).
    Epoch,
    /// An op the compiled code does not handle in this state.
    Unhandled,
}

const DEOPT_REASONS: [DeoptReason; 5] = [
    DeoptReason::ClassGuard,
    DeoptReason::KindGuard,
    DeoptReason::Overflow,
    DeoptReason::Epoch,
    DeoptReason::Unhandled,
];

impl DeoptReason {
    // Cost: O(1).
    fn index(self) -> usize {
        self as usize
    }

    // Cost: O(1).
    fn label(self) -> &'static str {
        match self {
            DeoptReason::ClassGuard => "class",
            DeoptReason::KindGuard => "kind",
            DeoptReason::Overflow => "overflow",
            DeoptReason::Epoch => "epoch",
            DeoptReason::Unhandled => "unhandled",
        }
    }
}

/// Routine bodies entered through a specialization.
static ENTRIES: AtomicU64 = AtomicU64::new(0);
/// Entries whose argument tuple matched no specialization of a routine that
/// has some (ADR-22739 D1: not a deopt, the interpreter runs the call).
static TUPLE_MISSES: AtomicU64 = AtomicU64::new(0);
/// Specializations compiled.
static SPECIALIZATIONS: AtomicU64 = AtomicU64::new(0);
/// Routines the compiler declined (an op it cannot take yet, too many
/// tuples, recompiled too often).
static DECLINED: AtomicU64 = AtomicU64::new(0);
/// Routine bodies whose profile started recording.
static PROFILES_RECORDING: AtomicU64 = AtomicU64::new(0);
/// Routine bodies whose profile settled (hot enough to compile).
static PROFILES_SETTLED: AtomicU64 = AtomicU64::new(0);
/// Guards emitted into compiled specializations.
static GUARDS: AtomicU64 = AtomicU64::new(0);
/// Calls inlined into native bodies (`vm_spec_native_inline`).
static INLINED: AtomicU64 = AtomicU64::new(0);
/// Deoptimizations, by [`DeoptReason`].
static DEOPTS: [AtomicU64; DEOPT_REASONS.len()] = [const { AtomicU64::new(0) }; 5];

/// Record one entry into a specialization.
// Cost: O(1).
#[inline]
pub(crate) fn record_entry() {
    if crate::vm::vm_stats::enabled() {
        ENTRIES.fetch_add(1, Relaxed);
    }
}

/// Record one call whose argument tuple no specialization matched.
// Cost: O(1).
#[inline]
pub(crate) fn record_tuple_miss() {
    if crate::vm::vm_stats::enabled() {
        TUPLE_MISSES.fetch_add(1, Relaxed);
    }
}

/// Record one compiled specialization with `guards` guards in it.
// Cost: O(1).
pub(crate) fn record_specialization(guards: u64) {
    if crate::vm::vm_stats::enabled() {
        SPECIALIZATIONS.fetch_add(1, Relaxed);
        GUARDS.fetch_add(guards, Relaxed);
    }
}

/// Record `calls` calls inlined into one native body.
// Cost: O(1).
#[cfg(feature = "jit")]
pub(crate) fn record_inlined(calls: usize) {
    if crate::vm::vm_stats::enabled() {
        INLINED.fetch_add(calls as u64, Relaxed);
    }
}

/// Record one routine the compiler declined.
// Cost: O(1).
pub(crate) fn record_declined() {
    if crate::vm::vm_stats::enabled() {
        DECLINED.fetch_add(1, Relaxed);
    }
}

/// Record one deoptimization (in S2, a bail) for `reason`.
// Cost: O(1).
pub(crate) fn record_deopt(reason: DeoptReason) {
    if crate::vm::vm_stats::enabled() {
        DEOPTS[reason.index()].fetch_add(1, Relaxed);
    }
}

#[cfg(feature = "jit")]
impl Interpreter {
    /// Count one entry into the routine body `code` for its type feedback
    /// (ADR-22739 D2).
    // Cost: O(1); O(n) once per body, n = its ops, when it starts recording.
    #[inline]
    pub(crate) fn spec_note_entry(code: &CompiledCode) {
        if !spec_tier_enabled() {
            return;
        }
        if let Some(crossed) = code.jit.spec.note_entry(code.ops.len())
            && crate::vm::vm_stats::enabled()
        {
            match crossed {
                Crossed::Recording => PROFILES_RECORDING.fetch_add(1, Relaxed),
                Crossed::Settled => PROFILES_SETTLED.fetch_add(1, Relaxed),
            };
        }
    }

    /// Record the two operands of the binary op at `ip` (the top two stack
    /// values; the left one is operand 0). The caller checked that `code`
    /// records.
    // Cost: O(1).
    #[cold]
    pub(crate) fn spec_record_operands(&self, code: &CompiledCode, ip: usize) {
        let n = self.stack.len();
        if n >= 2 {
            code.jit.spec.record(ip, 0, &self.stack[n - 2]);
            code.jit.spec.record(ip, 1, &self.stack[n - 1]);
        }
    }

    /// Record the receiver of the method call at `ip` as its operand 0: the
    /// stack value below its `arity` arguments. The caller checked that
    /// `code` records.
    // Cost: O(1).
    #[cold]
    pub(crate) fn spec_record_receiver(&self, code: &CompiledCode, ip: usize) {
        let arity = match &code.ops[ip] {
            OpCode::CallMethod { arity, .. } | OpCode::CallMethodMut { arity, .. } => {
                *arity as usize
            }
            _ => return,
        };
        if let Some(receiver) = self
            .stack
            .len()
            .checked_sub(arity + 1)
            .and_then(|i| self.stack.get(i))
        {
            code.jit.spec.record(ip, 0, receiver);
        }
    }

    /// Record the result the call at `ip` left on the stack as its operand 1.
    /// The caller checked that `code` records.
    // Cost: O(1).
    #[cold]
    pub(crate) fn spec_record_result(&self, code: &CompiledCode, ip: usize) {
        if let Some(result) = self.stack.last() {
            code.jit.spec.record(ip, 1, result);
        }
    }
}

/// The `MUTSU_VM_STATS` line of the tier.
// Cost: O(r), r = the deopt reasons.
pub(crate) fn stats_line() -> String {
    let deopts: Vec<String> = DEOPT_REASONS
        .iter()
        .map(|r| format!("{}={}", r.label(), DEOPTS[r.index()].load(Relaxed)))
        .collect();
    format!(
        "[mutsu vm-stats] spec-tier: enabled={} profiles_recording={} profiles_settled={} entries={} tuple_misses={} specializations={} declined={} guards={} inlined={} deopts: {}",
        spec_tier_enabled(),
        PROFILES_RECORDING.load(Relaxed),
        PROFILES_SETTLED.load(Relaxed),
        ENTRIES.load(Relaxed),
        TUPLE_MISSES.load(Relaxed),
        SPECIALIZATIONS.load(Relaxed),
        DECLINED.load(Relaxed),
        GUARDS.load(Relaxed),
        INLINED.load(Relaxed),
        deopts.join(" ")
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn env_switch_reads_off_and_on() {
        assert!(spec_tier_from_env(None));
        assert!(!spec_tier_from_env(Some("off".into())));
        assert!(!spec_tier_from_env(Some("OFF".into())));
        assert!(!spec_tier_from_env(Some("0".into())));
        assert!(spec_tier_from_env(Some("on".into())));
        assert!(spec_tier_from_env(Some("1".into())));
    }

    #[test]
    fn deopt_reasons_index_their_own_counter() {
        for (i, r) in DEOPT_REASONS.iter().enumerate() {
            assert_eq!(r.index(), i);
        }
    }
}
