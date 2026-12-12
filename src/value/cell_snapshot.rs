//! A shared array's element read, and a shared hash's key read, that write
//! no shared cache line (ADR-18637, the amendment of ADR-8069 D3; hashes
//! follow by its S4, #19975).
//!
//! An array held by a `ContainerCell` is mutated in place by every writer
//! (`ArrayData::items_mut()`), so a reader cannot look at the live node
//! without exclusion. Instead the cell can publish an immutable **snapshot**:
//! a private copy of the node, validated against a mutation version the node
//! carries (`ArrayData::snapshot_version` / `HashData::snapshot_version`,
//! bumped by `Trace::note_mutable_access` before every in-place write). A
//! reader pins the epoch, loads the snapshot, checks the version, and reads
//! the element or the key's entry out of the copy; anything else takes
//! ADR-0068's locked path.
//!
//! A hash snapshot is a clone of the `HashData`: the table is copied as is
//! (its control bytes and the hasher seed), so building it rehashes nothing,
//! and a key read probes the copy exactly as it would the live node. Only a
//! present key of a plain hash is answered from it
//! (`HashData::plain_key_read`); iteration and every miss stay on the locked
//! path, so the copy's iteration order is never observed.
//!
//! # Why the read cannot race (ADR-18637 §6.1)
//!
//! 1. The cell's `published` word is an `AtomicU64`; only a holder of the
//!    cell's mutex stores to it (`cell_publish`'s protocol). A snapshot word
//!    is the snapshot's address tagged with [`ARRAY_TAG`] or [`HASH_TAG`] in
//!    page 0, which no value word uses.
//! 2. A snapshot is built completely by the rebuilding reader under the
//!    cell's mutex and ADR-0068 stripes, then published with a release swap.
//!    A reader's acquire load synchronizes with it. Nothing writes a snapshot
//!    after that: it is reachable only through the word and the epoch's
//!    retired list, neither of which hands out `&mut`.
//! 3. A snapshot leaves the word only through a swap under the cell's mutex
//!    (or through `&mut ContainerCell`, when no reader can exist), and the
//!    remover hands it to `crossbeam_epoch`'s deferred destruction, which
//!    runs only after every thread pinned at the unlink has unpinned. A
//!    reader pins before it loads, so the snapshot outlives its read.
//! 4. The version counter is an `Arc<AtomicU64>` the snapshot keeps alive;
//!    the reader never dereferences the live node.
//! 5. The element is cloned out of the snapshot's own items, which hold a
//!    reference to it, so the clone's refcount increment lands on a live node.

use std::sync::Arc;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};

use super::cell_publish::PUB_EMPTY;
use super::container_lock::{ContainerStructGuard, multi_mutator_threads_live};
use super::{ArrayData, ArrayKind, ContainerCell, HashData, Value, ValueView};

/// The tag a snapshot word carries in its low bits, naming the node type the
/// snapshot copies. The word's page (top 16 bits) is 0, which no value uses;
/// `cell_publish`'s sentinels are 0 and 1. A snapshot box is 8-aligned, so
/// the low three bits are free. A separate tag per node type, rather than an
/// enum inside one snapshot type, keeps the array read's check exactly what
/// it was before hashes joined (one compare on the word it already loads).
const ARRAY_TAG: u64 = 2;
const HASH_TAG: u64 = 3;
const TAG_MASK: u64 = 7;

/// An immutable copy of a cell's node, valid while `version` still reads
/// `seen`. `N` is [`ArrayNode`] or [`HashData`]; the word's tag says which.
pub(crate) struct CellSnapshot<N> {
    node: N,
    version: Arc<AtomicU64>,
    seen: u64,
}

/// An array snapshot's node: the copied array and the kind it was seen as.
pub(crate) struct ArrayNode(ArrayData, ArrayKind);

/// A node type a snapshot can copy, and the tag its words carry. `Send`, so a
/// retired snapshot can be dropped on whichever thread advances the epoch.
pub(crate) trait SnapshotNode: Send + 'static {
    const TAG: u64;
}

impl SnapshotNode for ArrayNode {
    const TAG: u64 = ARRAY_TAG;
}

impl SnapshotNode for HashData {
    const TAG: u64 = HASH_TAG;
}

/// The `N` snapshot a published word names, if it names one.
// Cost: O(1).
#[inline]
fn snapshot_ptr<N: SnapshotNode>(word: u64) -> Option<*const CellSnapshot<N>> {
    (word >> 48 == 0 && word & TAG_MASK == N::TAG)
        .then(|| std::ptr::with_exposed_provenance::<CellSnapshot<N>>((word & !TAG_MASK) as usize))
}

/// Whether `word` names a snapshot of either node type.
// Cost: O(1).
#[inline]
pub(crate) fn is_snapshot_word(word: u64) -> bool {
    word >> 48 == 0 && matches!(word & TAG_MASK, ARRAY_TAG | HASH_TAG)
}

/// Hand a word that was just unlinked from a cell (under its mutex) to the
/// epoch, so the snapshot it names is freed once no pinned reader can still
/// be reading it. A word that names no snapshot needs nothing.
// Cost: O(1) amortized (the deferred free runs on a later epoch advance).
#[inline]
pub(crate) fn retire_word(word: u64) {
    // Nearly every word names no snapshot: one test, no call.
    if !is_snapshot_word(word) {
        return;
    }
    if word & TAG_MASK == ARRAY_TAG {
        retire(word, free_now::<ArrayNode>);
    } else {
        retire(word, free_now::<HashData>);
    }
}

/// [`retire_word`] for a word that names a snapshot, freed by `free` (the
/// [`free_now`] of its node type). Not generic, so the epoch pin has one
/// call site here whatever the node types: more sites made LLVM stop
/// inlining `crossbeam_epoch::pin` into the hot element read.
// Cost: O(1) amortized.
#[inline(never)]
fn retire(word: u64, free: fn(u64)) {
    // `word` was unlinked from its cell by the caller (a swap under the
    // cell's mutex), so no reader that pins from now on can load it; the
    // epoch runs `free` only after every thread pinned before the unlink has
    // unpinned, so no reader is still inside the snapshot (the guarantee
    // `free_now` needs). It runs once: a word is unlinked at most once. The
    // closure is `Send + 'static` (a `u64` and a `fn` pointer), so the safe
    // `defer` takes it, and the snapshot it frees holds only `Send` data.
    pin_cold().defer(move || free(word));
}

thread_local! {
    /// This thread's participant in the default epoch for the cold pins
    /// ([`pin_cold`]).
    static COLD_HANDLE: crossbeam_epoch::LocalHandle =
        crossbeam_epoch::default_collector().register();
}

/// A pin of the default epoch for the cold paths (a retire, a hash key
/// read), through this thread's own participant rather than
/// `crossbeam_epoch::pin()`.
///
/// The loop kernel's element read ([`ContainerCell::snapshot_element`]) is
/// the one hot `crossbeam_epoch::pin()` site, and LLVM inlines that call only
/// while it is the sole caller in its codegen unit. A second caller there
/// made it a call: bench-threads +2.8% instructions under the JIT, about 16
/// per read. Which functions share a unit depends on how the crate is
/// partitioned, so these paths do not call `crossbeam_epoch::pin()` at all.
///
/// Both participants belong to the default collector, so a deferred free
/// still waits for every thread pinned through either. A thread whose
/// `COLD_HANDLE` is already destroyed (a cell dropped by a later
/// thread-local destructor) pins through a fresh participant: its guard
/// keeps that participant alive after the handle drops.
// Cost: O(1), plus a registration on a thread's first cold pin.
#[inline(never)]
fn pin_cold() -> crossbeam_epoch::Guard {
    COLD_HANDLE
        .try_with(crossbeam_epoch::LocalHandle::pin)
        .unwrap_or_else(|_| crossbeam_epoch::default_collector().register().pin())
}

/// Free the snapshot `word` names right away. For a caller holding
/// `&mut ContainerCell`: no other reference to the cell exists, so no reader
/// can be inside the snapshot.
// Cost: O(n), n = the snapshot's elements or entries; O(1) for a word that
// names none.
#[inline]
pub(crate) fn free_word_now(word: u64) {
    // Every cell drop comes here, and nearly every word names no snapshot:
    // one test, no call.
    if !is_snapshot_word(word) {
        return;
    }
    if word & TAG_MASK == ARRAY_TAG {
        free_now::<ArrayNode>(word);
    } else {
        free_now::<HashData>(word);
    }
}

/// Free the `N` snapshot `word` names; a word of another tag is left alone.
/// The caller guarantees no reader can still be inside it: it holds the only
/// reference to the cell ([`free_word_now`]), or the epoch has released it
/// ([`retire`]).
// Cost: O(n), n = the snapshot's elements or entries.
fn free_now<N: SnapshotNode>(word: u64) {
    if let Some(ptr) = snapshot_ptr::<N>(word) {
        // SAFETY: no reader can be inside the snapshot (the caller's
        // guarantee above); the box came from `Box::into_raw` in `publish` as
        // a `CellSnapshot<N>` (the word's tag is `N::TAG`), and the word has
        // left its cell, which happens once, so this is its single free.
        drop(unsafe { Box::from_raw(ptr.cast_mut()) });
    }
}

/// Whether the snapshot `word` names is still a snapshot of `value`, the
/// slot's content: the same node (by its version counter) seen as the same
/// kind. The caller holds the cell's mutex.
// Cost: O(1).
#[inline]
pub(crate) fn snapshot_matches_slot(word: u64, value: &Value) -> bool {
    // Every guard drop asks this while a second thread lives, and nearly
    // every word names no snapshot: test the word before classifying the
    // value.
    if !is_snapshot_word(word) {
        return false;
    }
    match value.view() {
        ValueView::Array(node, kind) => {
            same_source::<ArrayNode>(word, node.snapshot_version.get(), |n| n.1 == kind)
        }
        ValueView::Hash(node) => {
            same_source::<HashData>(word, node.snapshot_version.get(), |_| true)
        }
        _ => false,
    }
}

/// Whether `word` names an `N` snapshot taken of the node whose version
/// counter is `version`, and `same_kind` accepts its copied node. The caller
/// holds the cell's mutex.
// Cost: O(1).
#[inline]
fn same_source<N: SnapshotNode>(
    word: u64,
    version: Option<&Arc<AtomicU64>>,
    same_kind: impl FnOnce(&N) -> bool,
) -> bool {
    let Some(ptr) = snapshot_ptr::<N>(word) else {
        return false;
    };
    // SAFETY: `word` is still the cell's published word and the caller holds
    // the cell's mutex, which every unlink of the word requires, so the
    // snapshot has not been retired and is alive; its tag says it is an `N`
    // snapshot.
    let snapshot = unsafe { &*ptr };
    same_kind(&snapshot.node) && version.is_some_and(|v| Arc::ptr_eq(v, &snapshot.version))
}

/// Whether the snapshot `word` names was taken at an older version of its
/// source node than the node is at now: an in-place write that did not go
/// through the cell (an element store through a routine parameter) bumped the
/// version, so every read of it fails its check. The caller holds the cell's
/// mutex.
// Cost: O(1).
fn snapshot_is_stale(word: u64) -> bool {
    fn stale<N: SnapshotNode>(word: u64) -> Option<bool> {
        let ptr = snapshot_ptr::<N>(word)?;
        // SAFETY: as in `same_source`: `word` is still the cell's published
        // word and the caller holds the cell's mutex, which every unlink of
        // the word requires, so the snapshot is alive; its tag says it is an
        // `N` snapshot.
        let snapshot = unsafe { &*ptr };
        Some(snapshot.version.load(Ordering::Acquire) != snapshot.seen)
    }
    stale::<ArrayNode>(word)
        .or_else(|| stale::<HashData>(word))
        .unwrap_or(false)
}

/// Slow reads a snapshot rebuild has to be preceded by: the copy then costs at
/// most about sixteen element clones per read (ADR-18637 S3).
// Cost: O(1).
fn rebuild_threshold(len: usize) -> u32 {
    u32::try_from(len / 16 + 1).unwrap_or(u32::MAX)
}

/// The two counters a cell keeps for its snapshot (ADR-18637 S3).
#[derive(Debug, Default)]
pub(crate) struct SnapshotCounters {
    /// Indexed reads that took the locked path since the last publish.
    slow_reads: AtomicU32,
    /// The slow-read count at which a rebuild is next attempted.
    next_attempt: AtomicU32,
}

impl ContainerCell {
    /// `self[i]` read lock-free from the published snapshot, when the cell
    /// has one of an array and its node has not been written since. `None`
    /// sends the caller to the locked path.
    ///
    /// The body is the hash read's twin ([`Self::snapshot_key`]) rather than
    /// a shared helper, and the only inlined `crossbeam_epoch::pin` site: the
    /// loop kernel's element read inlines it (see [`pin_cold`]).
    // Cost: O(1): one pin, two atomic loads and the element clone.
    #[inline]
    pub(crate) fn snapshot_element(&self, i: i64) -> Option<Value> {
        // Unpinned pre-check: a cell with no array snapshot pays one load.
        snapshot_ptr::<ArrayNode>(self.published.load(Ordering::Relaxed))?;
        let _pin = crossbeam_epoch::pin();
        let ptr = snapshot_ptr::<ArrayNode>(self.published.load(Ordering::Acquire))?;
        // SAFETY: this thread pinned the epoch before loading the word, and a
        // snapshot is freed only through `retire_word` after its unlink, which
        // waits for every such pin to end (module docs, point 3); the publish
        // was a release swap this acquire load synchronizes with, so the
        // snapshot is fully built, and nothing writes it afterwards (point 2).
        // The word's tag says it is an array snapshot.
        let snapshot = unsafe { &*ptr };
        if snapshot.version.load(Ordering::Acquire) != snapshot.seen {
            return None;
        }
        let ArrayNode(array, kind) = &snapshot.node;
        array.plain_positional_read(*kind, i)
    }

    /// `self{key}` read lock-free from the published snapshot, when the cell
    /// has one of a hash, its node has not been written since, and the key is
    /// present (`HashData::plain_key_read`). `key` is the text the hash files
    /// the key under. `None` sends the caller to the locked path.
    // Cost: O(1) expected: one pin, two atomic loads, one probe and the
    // entry clone.
    #[inline]
    pub(crate) fn snapshot_key(&self, key: &str) -> Option<Value> {
        // Unpinned pre-check: a cell with no hash snapshot pays one load.
        snapshot_ptr::<HashData>(self.published.load(Ordering::Relaxed))?;
        let _pin = pin_cold();
        let ptr = snapshot_ptr::<HashData>(self.published.load(Ordering::Acquire))?;
        // SAFETY: as in `snapshot_element`: pinned before the load, freed
        // only through the epoch after its unlink, fully built before the
        // release swap this acquire load synchronizes with, never written
        // afterwards. The word's tag says it is a hash snapshot.
        let snapshot = unsafe { &*ptr };
        if snapshot.version.load(Ordering::Acquire) != snapshot.seen {
            return None;
        }
        snapshot.node.plain_key_read(key)
    }

    /// Count an indexed (array) or keyed (hash) read of this cell that took
    /// the locked path, and publish a snapshot once enough of them have paid
    /// for its copy.
    // Cost: O(1), or O(n) on the read that rebuilds, n = the node's length.
    pub(crate) fn note_slow_indexed_read(&self, kind: super::cell_snapshot_stats::Kind) {
        if !multi_mutator_threads_live() {
            return;
        }
        super::cell_snapshot_stats::record_slow_read(kind);
        let counters = &self.extras_or_init().snapshot_counters;
        let reads = counters.slow_reads.fetch_add(1, Ordering::Relaxed) + 1;
        if reads < counters.next_attempt.load(Ordering::Relaxed) {
            return;
        }
        self.try_publish_snapshot(reads);
    }

    /// Build and publish a snapshot of the array or hash this cell holds, if
    /// it is eligible and `reads` slow reads have paid for the copy.
    // Cost: O(n), n = the array's length or the hash's entry count.
    fn try_publish_snapshot(&self, reads: u32) {
        // The stripes exclude every writer of the cell and of its node
        // (ADR-0068). A thread that already holds a stripe gets `None` and
        // must not build: it would copy without exclusion.
        let Some(_structure) = ContainerStructGuard::acquire_for_celled(self) else {
            return;
        };
        let slot = self
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let current = self.published.load(Ordering::Relaxed);
        // A current snapshot needs no rebuild. A stale one does: the slot
        // still holds its node, so nothing unlinks it, and every read fails
        // its version check -- left in place, it kept the cell on the locked
        // path for good after a single in-place write (#20098). `publish`
        // swaps it out and retires it through the epoch.
        if is_snapshot_word(current) && !snapshot_is_stale(current) {
            return;
        }
        debug_assert!(current == PUB_EMPTY || is_snapshot_word(current));
        // Each arm checks eligibility and the threshold before copying.
        // `seen` is read before the copy is taken: the stripes held above
        // exclude every writer of the node anyway, but a bump that raced in
        // between could then only invalidate the snapshot, never validate a
        // stale one.
        match slot.view() {
            ValueView::Array(node, kind) => {
                if !matches!(
                    kind,
                    ArrayKind::List | ArrayKind::Array | ArrayKind::ItemArray
                ) || node.has_native_backing()
                    || !self.threshold_met(reads, node.len())
                {
                    return;
                }
                let version = Arc::clone(
                    node.snapshot_version
                        .get_or_init(|| Arc::new(AtomicU64::new(0))),
                );
                let seen = version.load(Ordering::Acquire);
                let started = super::cell_snapshot_stats::rebuild_started();
                self.publish(ArrayNode(ArrayData::clone(&node), kind), version, seen);
                super::cell_snapshot_stats::record_rebuild(
                    super::cell_snapshot_stats::Kind::Array,
                    node.len(),
                    started,
                );
            }
            // An object hash's or typed-key hash's read is `.WHICH`-keyed,
            // which `plain_key_read` never answers: no snapshot would serve it.
            ValueView::Hash(node) => {
                if node.key_type.is_some()
                    || node.has_typed_keys()
                    || !self.threshold_met(reads, node.len())
                {
                    return;
                }
                let version = Arc::clone(node.snapshot_version.get_or_init());
                let seen = version.load(Ordering::Acquire);
                let started = super::cell_snapshot_stats::rebuild_started();
                self.publish(HashData::clone(&node), version, seen);
                super::cell_snapshot_stats::record_rebuild(
                    super::cell_snapshot_stats::Kind::Hash,
                    node.len(),
                    started,
                );
            }
            _ => return,
        }
        // Dropping `slot` re-syncs the word: the slot still holds this node,
        // so the snapshot stays (`snapshot_matches_slot`).
        drop(slot);
    }

    /// Publish a snapshot of `node` taken at version `seen` of `version`. The
    /// caller holds the cell's mutex and stripes, and the word is empty or
    /// names a stale snapshot, which this retires.
    // Cost: O(1).
    fn publish<N: SnapshotNode>(&self, node: N, version: Arc<AtomicU64>, seen: u64) {
        let ptr = Box::into_raw(Box::new(CellSnapshot {
            node,
            version,
            seen,
        }));
        let addr = ptr.expose_provenance() as u64;
        if addr >> 48 != 0 || addr & TAG_MASK != 0 {
            // Not representable in page 0 on this target: publish nothing.
            // SAFETY: `ptr` came from `Box::into_raw` just above and was
            // never published.
            drop(unsafe { Box::from_raw(ptr) });
            return;
        }
        let unlinked = self.published.swap(addr | N::TAG, Ordering::AcqRel);
        retire_word(unlinked);
        let counters = &self.extras_or_init().snapshot_counters;
        counters.slow_reads.store(0, Ordering::Relaxed);
        counters.next_attempt.store(0, Ordering::Relaxed);
    }

    /// Whether `reads` slow reads pay for copying a node of `len` entries;
    /// when they do not yet, the next attempt waits for the threshold.
    // Cost: O(1).
    fn threshold_met(&self, reads: u32, len: usize) -> bool {
        let threshold = rebuild_threshold(len);
        if reads < threshold {
            self.extras_or_init()
                .snapshot_counters
                .next_attempt
                .store(threshold, Ordering::Relaxed);
            return false;
        }
        true
    }
}

#[cfg(test)]
#[path = "cell_snapshot_hash_tests.rs"]
mod hash_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::gc::Gc;

    fn array_value(n: i64) -> Value {
        Value::Array(
            Gc::new(ArrayData::new((0..n).map(Value::Int).collect())),
            ArrayKind::Array,
        )
    }

    #[test]
    fn snapshot_words_are_not_values_or_sentinels() {
        assert!(!is_snapshot_word(PUB_EMPTY));
        assert!(!is_snapshot_word(Value::Int(7).nanbox_bits()));
        assert!(is_snapshot_word(0x1000 | ARRAY_TAG));
        assert!(is_snapshot_word(0x1000 | HASH_TAG));
    }

    #[test]
    fn threshold_amortizes_the_copy() {
        assert_eq!(rebuild_threshold(0), 1);
        assert_eq!(rebuild_threshold(256), 17);
    }

    #[test]
    fn a_write_to_the_node_invalidates_the_snapshot() {
        crate::value::container_lock::note_mutator_thread_spawned();
        let cell = ContainerCell::new(array_value(4));
        for _ in 0..2 {
            cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Array);
        }
        assert!(is_snapshot_word(cell.published.load(Ordering::Relaxed)));
        assert!(matches!(cell.snapshot_element(2), Some(v) if v == Value::Int(2)));
        {
            let slot = cell.lock().unwrap();
            let ValueView::Array(node, _) = slot.view() else {
                unreachable!()
            };
            // SAFETY: the test thread is the only one touching the node.
            let data = unsafe { crate::gc::gc_contents_mut(&node) };
            data.items_mut()[2] = Value::Int(20);
        }
        assert!(cell.snapshot_element(2).is_none(), "stale snapshot served");
    }

    #[test]
    fn a_stale_snapshot_is_rebuilt_once_reads_pay_for_it() {
        crate::value::container_lock::note_mutator_thread_spawned();
        let cell = ContainerCell::new(array_value(4));
        for _ in 0..2 {
            cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Array);
        }
        let first = cell.published.load(Ordering::Relaxed);
        assert!(is_snapshot_word(first));
        {
            let slot = cell.lock().unwrap();
            let ValueView::Array(node, _) = slot.view() else {
                unreachable!()
            };
            // SAFETY: the test thread is the only one touching the node.
            let data = unsafe { crate::gc::gc_contents_mut(&node) };
            data.items_mut()[2] = Value::Int(20);
        }
        // The slot still holds the node, so nothing unlinked the stale
        // snapshot; the slow reads replace it (#20098).
        assert!(cell.snapshot_element(2).is_none());
        for _ in 0..2 {
            cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Array);
        }
        let second = cell.published.load(Ordering::Relaxed);
        assert!(is_snapshot_word(second));
        assert_ne!(first, second, "the stale snapshot was replaced");
        assert!(matches!(cell.snapshot_element(2), Some(v) if v == Value::Int(20)));
    }

    #[test]
    fn replacing_the_slot_unlinks_the_snapshot() {
        crate::value::container_lock::note_mutator_thread_spawned();
        let cell = ContainerCell::new(array_value(2));
        cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Array);
        assert!(is_snapshot_word(cell.published.load(Ordering::Relaxed)));
        *cell.lock().unwrap() = array_value(3);
        assert!(!is_snapshot_word(cell.published.load(Ordering::Relaxed)));
        assert!(cell.snapshot_element(0).is_none());
    }

    /// Readers on several threads race a writer that mutates the node and
    /// replaces the slot; Miri's race detector checks the protocol
    /// (ADR-18637 §6.2). Kept small so it interprets in seconds.
    #[test]
    fn threaded_readers_race_writes_and_republishes() {
        crate::value::container_lock::note_mutator_thread_spawned();
        let rounds = if cfg!(miri) { 20 } else { 2_000 };
        let cell = Gc::new(ContainerCell::new(array_value(8)));
        std::thread::scope(|scope| {
            for _ in 0..2 {
                let cell = cell.clone();
                scope.spawn(move || {
                    for i in 0..rounds {
                        if let Some(v) = cell.snapshot_element((i % 8) as i64) {
                            assert!(matches!(v.view(), ValueView::Int(_)));
                        } else {
                            cell.note_slow_indexed_read(
                                crate::value::cell_snapshot_stats::Kind::Array,
                            );
                        }
                    }
                });
            }
            let writer = cell.clone();
            scope.spawn(move || {
                for i in 0..rounds {
                    let _structure = ContainerStructGuard::acquire_for_celled(&writer);
                    let mut slot = writer.lock().unwrap();
                    if i % 7 == 0 {
                        *slot = array_value(8);
                    } else if let ValueView::Array(node, _) = slot.view() {
                        // SAFETY: the stripes above exclude every other
                        // writer and the snapshot builders of this cell.
                        let data = unsafe { crate::gc::gc_contents_mut(&node) };
                        data.items_mut()[(i % 8) as usize] = Value::Int(i as i64);
                    }
                }
            });
        });
    }
}
