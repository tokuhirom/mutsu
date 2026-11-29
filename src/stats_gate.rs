//! The `MUTSU_VM_STATS` switch, below every layer so a lower-layer counter
//! (`value::regex_caps::stats`) and `vm::vm_stats` read the same gate
//! (#10779).

use std::sync::atomic::{AtomicU8, Ordering};

const UNRESOLVED: u8 = 0;
const OFF: u8 = 1;
const ON: u8 = 2;

static STATE: AtomicU8 = AtomicU8::new(UNRESOLVED);

/// Whether instrumentation is active. Resolved once from the environment, so
/// the hot path is one relaxed byte load when the feature is off.
// Cost: O(1).
#[inline(always)]
pub(crate) fn enabled() -> bool {
    match STATE.load(Ordering::Relaxed) {
        OFF => false,
        ON => true,
        _ => resolve(),
    }
}

/// Settle [`STATE`] from the environment. Every resolver stores the same
/// answer, so a race between two first readers is harmless.
// Cost: O(1), one environment read.
#[cold]
#[inline(never)]
fn resolve() -> bool {
    let on = std::env::var_os("MUTSU_VM_STATS").is_some();
    STATE.store(if on { ON } else { OFF }, Ordering::Relaxed);
    on
}
