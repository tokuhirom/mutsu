//! `MUTSU_VM_STATS` counters for constant-pool interning (ADR-0006 §2.4).
//! They live below the bytecode whose `CompiledCode::add_constant` bumps them,
//! so `opcode` does not reach up into `vm::vm_stats` (#10779);
//! `vm_stats::dump` reads them through [`snapshot`].

use crate::stats_gate::enabled;
use std::sync::atomic::{AtomicU64, Ordering};

// `ADDS` counts every `add_constant` call, `DEDUP_HITS` the ones that reused
// an existing slot instead of pushing a copy. Compile-time counters: they are
// fully accumulated before the program runs (plus whatever EVAL and
// runtime-compiled blocks add later).
static ADDS: AtomicU64 = AtomicU64::new(0);
static DEDUP_HITS: AtomicU64 = AtomicU64::new(0);

/// Record one `add_constant` call; `deduped` = it reused an existing pool slot.
// Cost: O(1).
#[inline]
pub(crate) fn record_const_add(deduped: bool) {
    if enabled() {
        ADDS.fetch_add(1, Ordering::Relaxed);
        if deduped {
            DEDUP_HITS.fetch_add(1, Ordering::Relaxed);
        }
    }
}

/// `(adds, dedup_hits)`, as `vm_stats::dump` prints them.
// Cost: O(1).
pub(crate) fn snapshot() -> (u64, u64) {
    (
        ADDS.load(Ordering::Relaxed),
        DEDUP_HITS.load(Ordering::Relaxed),
    )
}
