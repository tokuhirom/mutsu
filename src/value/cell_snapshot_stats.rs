//! `MUTSU_VM_STATS` counters for ADR-18637's snapshot reads: how often a
//! shared array's or hash's read took the locked path, how often that paid for
//! a rebuild, and what the rebuilds cost (#20098 part 2: measuring S3's
//! `len / 16 + 1` threshold on real workloads). They live beside the snapshot
//! code so `Value` does not reach up into `vm::vm_stats` (#10779);
//! `vm_stats::dump` reads them through [`snapshot`].
//!
//! Only the slow path counts: the lock-free read stays one pin and two loads.
//! Its hits are the reads the counted slow ones are not.

use crate::stats_gate::enabled;
use std::sync::atomic::{AtomicU64, Ordering};

/// The counters for one container kind.
struct KindCounters {
    /// Reads that took the locked path while a second mutator existed.
    slow_reads: AtomicU64,
    /// Snapshots built and published.
    rebuilds: AtomicU64,
    /// Entries (elements or key/value pairs) copied by those rebuilds.
    copied: AtomicU64,
    /// Wall time spent copying, in nanoseconds.
    rebuild_ns: AtomicU64,
}

impl KindCounters {
    const fn new() -> Self {
        Self {
            slow_reads: AtomicU64::new(0),
            rebuilds: AtomicU64::new(0),
            copied: AtomicU64::new(0),
            rebuild_ns: AtomicU64::new(0),
        }
    }
}

static ARRAY: KindCounters = KindCounters::new();
static HASH: KindCounters = KindCounters::new();

/// Which container a counter is for.
#[derive(Clone, Copy)]
pub(crate) enum Kind {
    Array,
    Hash,
}

fn counters(kind: Kind) -> &'static KindCounters {
    match kind {
        Kind::Array => &ARRAY,
        Kind::Hash => &HASH,
    }
}

/// Count one read of a `kind` cell that took the locked path.
// Cost: O(1).
#[inline]
pub(crate) fn record_slow_read(kind: Kind) {
    if enabled() {
        counters(kind).slow_reads.fetch_add(1, Ordering::Relaxed);
    }
}

/// The start of a rebuild, for [`record_rebuild`]; `None` when stats are off.
// Cost: O(1).
#[inline]
pub(crate) fn rebuild_started() -> Option<std::time::Instant> {
    enabled().then(std::time::Instant::now)
}

/// Count one published snapshot of `entries` entries, begun at `started`.
// Cost: O(1).
pub(crate) fn record_rebuild(kind: Kind, entries: usize, started: Option<std::time::Instant>) {
    let Some(started) = started else {
        return;
    };
    let c = counters(kind);
    c.rebuilds.fetch_add(1, Ordering::Relaxed);
    c.copied.fetch_add(entries as u64, Ordering::Relaxed);
    let ns = u64::try_from(started.elapsed().as_nanos()).unwrap_or(u64::MAX);
    c.rebuild_ns.fetch_add(ns, Ordering::Relaxed);
}

/// One kind's counters, as `vm_stats::dump` prints them.
pub(crate) struct KindCounts {
    pub(crate) slow_reads: u64,
    pub(crate) rebuilds: u64,
    pub(crate) copied: u64,
    pub(crate) rebuild_ns: u64,
}

fn read(c: &KindCounters) -> KindCounts {
    KindCounts {
        slow_reads: c.slow_reads.load(Ordering::Relaxed),
        rebuilds: c.rebuilds.load(Ordering::Relaxed),
        copied: c.copied.load(Ordering::Relaxed),
        rebuild_ns: c.rebuild_ns.load(Ordering::Relaxed),
    }
}

/// The array and the hash counters.
// Cost: O(1).
pub(crate) fn snapshot() -> (KindCounts, KindCounts) {
    (read(&ARRAY), read(&HASH))
}
