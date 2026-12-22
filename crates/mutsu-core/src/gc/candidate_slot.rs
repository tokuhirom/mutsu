//! Taking a dying node's entry out of the candidate buffer (ADR-22946 D3).
//!
//! The young shards and the old pool hold a weak handle per buffered node,
//! and a weak handle keeps its node's allocation after the node's last
//! strong handle goes. Before this, a buffered node that died a refcount
//! death kept its memory until a collect drained the entry or a full shard
//! was pruned: the dead entries inflated the size trigger, the allocator
//! could not hand the memory back while it was hot, and ADR-22816's node
//! recycling, which needs a node with no weak handle, never took a node that
//! had once been buffered.
//!
//! Each node header now records where its entry sits (`slot`): its index in
//! its young shard (the shard is the node's address's), or in the old pool
//! with [`OLD_SLOT`] set. When the node's last handle goes, the release path
//! swap-removes the entry under the lock that guards it, writes the moved
//! entry's new index into that node's header, and clears the node's
//! `buffered` flag. Pushes, the capacity prune, requeues and the old pool
//! keep the slots current.
//!
//! The slot is a hint, never trusted blindly: a drain takes the entries
//! without resetting them, and a death the release path does not see (two
//! threads dropping the last handles at once, `Arc::into_inner`) leaves its
//! entry behind as before. So an unlink removes an entry only when the entry
//! at the recorded index names this very node; otherwise it leaves the
//! buffer alone and the entry is dropped by the next drain or prune, exactly
//! as every dead entry was before.

use std::sync::Mutex;
use std::sync::atomic::{AtomicU32, AtomicUsize, Ordering};

use super::gc_ptr::{ErasedWeakGc, candidate_shards, entry_buffered, entry_slot, shard_index};

/// No entry recorded.
pub(super) const NO_SLOT: u32 = u32::MAX;
/// Set on a slot that indexes the old pool rather than a young shard.
pub(super) const OLD_SLOT: u32 = 1 << 31;

/// The slot word for index `idx` in a young shard (`old == 0`) or in the old
/// pool (`old == OLD_SLOT`). An index past what a slot can hold records no
/// slot: that entry is then left for the drain, as an unrecorded one is.
// Cost: O(1).
pub(super) fn slot_at(idx: usize, old: u32) -> u32 {
    match u32::try_from(idx) {
        Ok(i) if i < OLD_SLOT => i | old,
        _ => NO_SLOT,
    }
}

/// Record every entry's index in its node's header, from `buf[0]` on, after
/// a pass that moved them (the capacity prune, the old pool's prune).
// Cost: O(n), n = entries.
pub(super) fn reindex(buf: &[ErasedWeakGc], old: u32) {
    for (i, weak) in buf.iter().enumerate() {
        entry_slot(weak).store(slot_at(i, old), Ordering::Relaxed);
    }
}

/// Take the entry of the node at address `addr`, whose last handle is being
/// released, out of the buffer that holds it, if `slot` still names it.
// Cost: O(1): one lock, one comparison, one swap-remove.
pub(super) fn unlink_dying(addr: usize, slot: &AtomicU32) {
    let at = slot.load(Ordering::Relaxed);
    if at == NO_SLOT {
        return;
    }
    if at & OLD_SLOT != 0 {
        unlink_from(super::generations::old_pool(), addr, slot, OLD_SLOT, None);
    } else {
        unlink_from(
            &candidate_shards()[shard_index(addr)],
            addr,
            slot,
            0,
            Some(super::gc_ptr::approx_buffered()),
        );
    }
}

/// [`unlink_dying`] for one buffer. The slot is read again under the lock:
/// a prune or a removal by another thread may have moved the entry.
fn unlink_from(
    buffer: &Mutex<Vec<ErasedWeakGc>>,
    addr: usize,
    slot: &AtomicU32,
    old: u32,
    count: Option<&AtomicUsize>,
) {
    let Ok(mut buf) = buffer.lock() else {
        return;
    };
    let at = slot.load(Ordering::Relaxed);
    if at == NO_SLOT || at & OLD_SLOT != old {
        return;
    }
    let idx = (at & !OLD_SLOT) as usize;
    if !buf
        .get(idx)
        .is_some_and(|weak| weak.as_ptr() as *const () as usize == addr)
    {
        return;
    }
    let entry = buf.swap_remove(idx);
    if let Some(moved) = buf.get(idx) {
        entry_slot(moved).store(slot_at(idx, old), Ordering::Relaxed);
    }
    slot.store(NO_SLOT, Ordering::Relaxed);
    entry_buffered(&entry).store(false, Ordering::Relaxed);
    if let Some(count) = count {
        let _ = count.try_update(Ordering::Relaxed, Ordering::Relaxed, |v| {
            Some(v.saturating_sub(1))
        });
    }
    // The node's own weak handle: dropped here, under the buffer's lock, the
    // allocation stays until the caller's last strong handle goes.
    drop(entry);
}

#[cfg(test)]
mod tests {
    use super::super::gc_ptr::{ErasedGc, Gc, Trace, drain_candidates, erased_id};

    struct Leaf;
    impl Trace for Leaf {
        fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}
    }

    #[test]
    fn a_buffered_node_leaves_the_buffer_when_it_dies() {
        let _serial = crate::gc::test_support::serial_lock();
        drain_candidates();
        let a = Gc::new(Leaf);
        let b = Gc::new(Leaf);
        let c = Gc::new(Leaf);
        a.buffer_as_candidate();
        b.buffer_as_candidate();
        c.buffer_as_candidate();
        // `a` dies: its entry goes with it, whatever shard it shares.
        drop(a);
        let left = drain_candidates();
        assert_eq!(left.len(), 2, "only the live candidates remain");
        let ids = [erased_id(&b.erased()), erased_id(&c.erased())];
        assert!(left.iter().all(|n| ids.contains(&erased_id(n))));
    }

    #[test]
    fn removals_keep_the_moved_entries_findable() {
        let _serial = crate::gc::test_support::serial_lock();
        drain_candidates();
        let nodes: Vec<Gc<Leaf>> = (0..200).map(|_| Gc::new(Leaf)).collect();
        for n in &nodes {
            n.buffer_as_candidate();
        }
        // Every other node dies; each removal moves another entry into the
        // hole, whose node must still be removable by its recorded slot.
        let mut kept = Vec::new();
        for (i, n) in nodes.into_iter().enumerate() {
            if i % 2 == 0 {
                drop(n);
            } else {
                kept.push(n);
            }
        }
        for n in kept.drain(..50) {
            drop(n);
        }
        assert_eq!(drain_candidates().len(), kept.len());
    }

    #[test]
    fn a_drained_entry_is_not_removed_by_a_stale_slot() {
        let _serial = crate::gc::test_support::serial_lock();
        drain_candidates();
        let a = Gc::new(Leaf);
        a.buffer_as_candidate();
        let taken = drain_candidates();
        assert_eq!(taken.len(), 1);
        drop(taken);
        let b = Gc::new(Leaf);
        b.buffer_as_candidate();
        // `a`'s slot still says index 0 of its shard; dying must not take
        // whatever entry sits there now.
        drop(a);
        assert_eq!(drain_candidates().len(), 1, "b's entry is still buffered");
    }
}
