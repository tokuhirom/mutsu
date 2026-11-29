//! The per-op diagnostics gate of the bytecode dispatcher.
//!
//! Every interpreted instruction used to ask two process-wide switches in
//! turn: `MUTSU_TRACE`'s `vm` phase (a `OnceLock` deref plus a scan of the
//! configured phase list) and `MUTSU_VM_STATS` (a second `OnceLock`). Both are
//! fixed for the life of the process, and both are off in every ordinary run,
//! so the dispatcher now reads their disjunction out of one relaxed byte and
//! keeps the per-op work itself out of line.

use std::sync::atomic::{AtomicU8, Ordering};

const UNRESOLVED: u8 = 0;
const OFF: u8 = 1;
const ON: u8 = 2;

static STATE: AtomicU8 = AtomicU8::new(UNRESOLVED);

/// Whether any per-op diagnostic (`MUTSU_TRACE=vm`, `MUTSU_VM_STATS`) is on.
// Cost: O(1), a relaxed byte load once resolved.
#[inline(always)]
pub(crate) fn per_op_diagnostics_on() -> bool {
    match STATE.load(Ordering::Relaxed) {
        OFF => false,
        ON => true,
        _ => resolve(),
    }
}

/// Whether the gate is resolved and off: the dispatcher's fast-path test,
/// which never calls out (an unresolved gate answers `false`, sending the
/// caller to its out-of-line copy, which resolves it).
// Cost: O(1), a relaxed byte load.
#[inline(always)]
pub(crate) fn per_op_diagnostics_known_off() -> bool {
    STATE.load(Ordering::Relaxed) == OFF
}

/// Settle [`STATE`] from the two switches. Both are `OnceLock`s read from the
/// environment once, so every resolver stores the same answer.
#[cold]
#[inline(never)]
fn resolve() -> bool {
    let on = crate::trace::is_enabled("vm") || crate::stats_gate::enabled();
    STATE.store(if on { ON } else { OFF }, Ordering::Relaxed);
    on
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gate_agrees_with_its_switches() {
        let expected = crate::trace::is_enabled("vm") || crate::stats_gate::enabled();
        assert_eq!(per_op_diagnostics_on(), expected);
        // A second read answers from the resolved byte.
        assert_eq!(per_op_diagnostics_on(), expected);
        // Once resolved, the dispatcher's fast test agrees.
        assert_eq!(per_op_diagnostics_known_off(), !expected);
    }
}
