//! The specializing tier of ADR-22739: hot routine bodies compiled for the
//! types they were observed with, with guards and deoptimization back into the
//! interpreter.
//!
//! Stage S0 (this file's first form) holds only what the stages after it
//! measure with: the `MUTSU_SPEC_TIER` switch and the `MUTSU_VM_STATS`
//! counters (routine entries, specializations, guards, deoptimizations by
//! reason). Nothing enters a specialization yet, so every counter but the
//! switch reads zero.

use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// Whether the specializing tier may run: the JIT is on (the tier emits
/// Cranelift code through its engine) and `MUTSU_SPEC_TIER` is not
/// `off`/`0`. Resolved once per process.
// Cost: O(1) (one `OnceLock` read after the first call).
#[inline]
pub(crate) fn spec_tier_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    crate::jit_flag::jit_enabled()
        && *ENABLED.get_or_init(|| spec_tier_from_env(std::env::var("MUTSU_SPEC_TIER").ok()))
}

/// The `MUTSU_SPEC_TIER` value's meaning: on unless it says `off` or `0`.
/// An unrecognized value warns once and keeps the default.
// Cost: O(1).
fn spec_tier_from_env(value: Option<String>) -> bool {
    match value.as_deref() {
        None => true,
        Some(v) if v == "0" || v.eq_ignore_ascii_case("off") => false,
        Some(v) if v == "1" || v.eq_ignore_ascii_case("on") => true,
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
// The stages that compile and enter specializations add the `record_*`
// functions that bump these; until then each reads zero.

/// Specializations compiled.
static SPECIALIZATIONS: AtomicU64 = AtomicU64::new(0);
/// Routines the compiler declined (an op it cannot take yet, too many
/// tuples, recompiled too often).
static DECLINED: AtomicU64 = AtomicU64::new(0);
/// Guards emitted into compiled specializations.
static GUARDS: AtomicU64 = AtomicU64::new(0);
/// Deoptimizations, by [`DeoptReason`].
static DEOPTS: [AtomicU64; DEOPT_REASONS.len()] = [const { AtomicU64::new(0) }; 5];

/// The `MUTSU_VM_STATS` line of the tier.
// Cost: O(r), r = the deopt reasons.
pub(crate) fn stats_line() -> String {
    let deopts: Vec<String> = DEOPT_REASONS
        .iter()
        .map(|r| format!("{}={}", r.label(), DEOPTS[r.index()].load(Relaxed)))
        .collect();
    format!(
        "[mutsu vm-stats] spec-tier: enabled={} entries={} tuple_misses={} specializations={} declined={} guards={} deopts: {}",
        spec_tier_enabled(),
        ENTRIES.load(Relaxed),
        TUPLE_MISSES.load(Relaxed),
        SPECIALIZATIONS.load(Relaxed),
        DECLINED.load(Relaxed),
        GUARDS.load(Relaxed),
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
