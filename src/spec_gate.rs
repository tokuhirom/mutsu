//! The specialization gate epoch (ADR-19537 §D2a).
//!
//! JIT code that answers a call from a snapshot (a method-site arm,
//! `vm_jit_site_arm`) must re-ask, on every call, the process-wide latches
//! the layers it skips would ask: a user `^find_method`, a user infix
//! operator, a wrapped routine, a spoiled local read, a rebound `&return`,
//! an atomic variable, a dirty shared variable. Asked one by one they are a
//! dozen loads, two of them behind a lock.
//!
//! This word folds them into one. Its contract:
//!
//! * every transition of a folded latch from *clear* to *set* calls
//!   [`note_change`] **after** the latch is set (a latch that can clear
//!   again -- a wrap removed, a dirty set drained -- may stay counted: only
//!   the set direction matters);
//! * a snapshot that wants to skip the latches reads [`snapshot_epoch`] **first**,
//!   then checks every latch is clear, and keeps the epoch it read;
//! * on a later call, `epoch() == kept` proves no latch was set since, so
//!   all of them are still clear.
//!
//! The increment is `Release` and the snapshot's read `Acquire`, so a
//! snapshot that reads an epoch also sees every latch set before it. The
//! per-call comparison is `Relaxed`, as the latches' own per-call loads are:
//! a program that races a declaration against a call on another thread
//! without synchronization gets either answer (ADR-12814), as before. The
//! word only ever grows, so a stale snapshot is never wrong, only off its
//! fast path.
//!
//! This is a leaf module: the env, the runtime and the VM all record into
//! it, so it names none of them.

use std::sync::atomic::{AtomicU64, Ordering};

static SPEC_GATE_EPOCH: AtomicU64 = AtomicU64::new(0);

/// Record that a folded latch may have gone from clear to set. Called after
/// the latch is set.
// Cost: O(1), one atomic increment.
#[inline]
pub(crate) fn note_change() {
    SPEC_GATE_EPOCH.fetch_add(1, Ordering::Release);
}

/// The epoch a snapshot keeps: read before it checks the latches.
// Cost: O(1), one atomic load.
#[cfg(feature = "jit")]
#[inline]
pub(crate) fn snapshot_epoch() -> u64 {
    SPEC_GATE_EPOCH.load(Ordering::Acquire)
}

/// The current epoch, for the per-call comparison with a kept one: equal
/// epochs bracket a span in which no folded latch was set.
// Cost: O(1), one atomic load.
#[cfg(feature = "jit")]
#[inline(always)]
pub(crate) fn epoch() -> u64 {
    SPEC_GATE_EPOCH.load(Ordering::Relaxed)
}

#[cfg(all(test, feature = "jit"))]
mod tests {
    #[test]
    fn note_change_moves_the_epoch() {
        let before = super::snapshot_epoch();
        super::note_change();
        assert!(super::epoch() > before);
    }
}
