//! Young and old cycle candidates (ADR-22946 D1, D5, D6).
//!
//! A collect that scans only the candidates buffered since the last collect is
//! a **minor** collect. Every root that survives a minor collect moves to the
//! **old pool** and keeps its `buffered` flag, so its later releases dedup
//! against the pool entry instead of re-offering it to the next minor collect.
//! A **full** collect scans the old pool together with the young candidates;
//! it runs when the pool has doubled since the previous full collect, at
//! program end, under the stress triggers, and always when
//! `MUTSU_GC_GEN=off`.
//!
//! Keeping minor-collect survivors buffered is also what keeps the scheme
//! complete: a root that a minor collect revived is re-examined by the next
//! full collect even if the program never releases it again.

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, OnceLock};

use super::gc_ptr::{ErasedGc, ErasedWeakGc};

/// `MUTSU_GC_GEN=off` (or `0`): every collect is a full collect.
pub fn generations_enabled() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| !matches!(std::env::var("MUTSU_GC_GEN").as_deref(), Ok("off" | "0")))
}

/// Survivors of minor collects, waiting for the next full collect.
static OLD_POOL: Mutex<Vec<ErasedWeakGc>> = Mutex::new(Vec::new());
/// Live old-pool size the last full collect left behind.
static LIVE_AFTER_FULL: AtomicUsize = AtomicUsize::new(0);

/// Smallest pool that triggers a full collect (the young trigger's BASE).
const FULL_FLOOR: usize = 16384;

/// The old pool itself, for `candidate_slot`'s removal of a dying entry.
pub(super) fn old_pool() -> &'static Mutex<Vec<ErasedWeakGc>> {
    &OLD_POOL
}

/// Current old-pool length (live and dead entries), for the log line.
pub fn old_pool_len() -> usize {
    OLD_POOL.lock().map(|p| p.len()).unwrap_or(0)
}

/// Whether this collect must be full: `forced` (program end, manual, stress
/// triggers) or generations off, or the old pool has doubled since the last
/// full collect. When the pool looks due, its dead entries are pruned first,
/// so only live suspects count toward the doubling.
pub fn full_collect_due(forced: bool) -> bool {
    if forced || !generations_enabled() {
        return true;
    }
    let Ok(mut pool) = OLD_POOL.lock() else {
        return true;
    };
    let limit = LIVE_AFTER_FULL
        .load(Ordering::Relaxed)
        .saturating_mul(2)
        .max(FULL_FLOOR);
    if pool.len() < limit {
        return false;
    }
    pool.retain(|w| w.strong_count() > 0);
    super::candidate_slot::reindex(&pool, super::candidate_slot::OLD_SLOT);
    pool.len() >= limit
}

/// Take the whole old pool for a full collect. The entries' nodes are still
/// flagged buffered; `upgrade_candidates` clears the flag like any drained
/// entry's.
pub fn take_old_pool() -> Vec<ErasedWeakGc> {
    OLD_POOL
        .lock()
        .map(|mut p| std::mem::take(&mut *p))
        .unwrap_or_default()
}

/// Record the outcome of a collect. `survivors` are the scanned roots that
/// were not reclaimed. After a minor collect they join the old pool, flagged
/// buffered again; after a full collect they are released (their next
/// survivor-drop offers them as young candidates) and their number sets the
/// next full collect's doubling point.
pub fn note_survivors(full: bool, survivors: &[ErasedGc]) {
    if full {
        LIVE_AFTER_FULL.store(survivors.len(), Ordering::Relaxed);
        return;
    }
    let Ok(mut pool) = OLD_POOL.lock() else {
        return;
    };
    pool.reserve(survivors.len());
    for node in survivors {
        if node.gc_buffered() {
            // A mutator buffered it again after the drain: the young buffer
            // holds it, and the next minor collect sees it there.
            continue;
        }
        node.gc_set_buffered(true);
        let weak = std::sync::Arc::downgrade(node);
        super::gc_ptr::entry_slot(&weak).store(
            super::candidate_slot::slot_at(pool.len(), super::candidate_slot::OLD_SLOT),
            Ordering::Relaxed,
        );
        pool.push(weak);
    }
}
