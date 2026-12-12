//! A cross-thread read of a `ContainerCell` that writes no shared cache line
//! (ADR-8069, slice 1).
//!
//! A `ContainerCell`'s value lives in `slot: Mutex<Value>`, and ADR-0068 has
//! every reader take the cell's stripe and that mutex. Both are atomic
//! read-modify-writes on lines every reading thread shares, so four threads
//! reading one bound `Int` ran *slower* than one (ADR-8069 §1: 0.47x scaling
//! for `$s += $sref`).
//!
//! This module gives the cell a second word, `published`, that a reader can
//! load without writing anything. Slice 1 publishes only a **payload-free**
//! value — a small `Int`, a `Num`, a `Bool`, `Nil`, `Whatever`, a type object:
//! a word that owns no heap reference. Its bits are the whole value, so a
//! reader that copies them out holds a complete, independent `Value` and
//! dereferences nothing, and a stale or concurrently replaced word can at worst
//! be an older value. That is why this slice needs no `unsafe` code and no
//! deferred reclamation: the epoch (ADR-8069 D2, `crossbeam-epoch`) arrives
//! with the slices that publish heap values (container nodes, strings).
//!
//! # The protocol
//!
//! - `published` holds either the bits of `slot`'s current value (when that is
//!   payload-free), a snapshot word (`cell_snapshot`), or [`PUB_EMPTY`] (it is
//!   not, or nobody has published it yet). Page 0 of a NaN-box word is never a
//!   value, so the sentinel cannot be mistaken for one.
//! - **Only a holder of `slot`'s mutex writes `published`** (or a holder of
//!   `&mut ContainerCell`). [`ContainerCell::lock`] returns a [`CellGuard`]
//!   whose drop re-syncs `published` from the slot it is about to release, so
//!   every write made through the mutex is published before the mutex is
//!   released. A reader that loaded the previous word before that store saw a
//!   value the cell held until the writer's store: the read is ordered before
//!   the write, which is a legal outcome of an unsynchronized race
//!   (ADR-12814) and the same one a reader blocked on the mutex would allow.
//! - A writer that mutates the slot **after releasing the mutex** cannot be
//!   followed by a re-sync. Only a store made while no second mutator thread
//!   exists does that ([`CellGuard::single_mutator_slot`], `value::cell_edit`,
//!   #18667); once a second mutator exists a store edits a held reference and
//!   publishes under the mutex. Such a write needs no mark on the cell:
//!   nothing is published before the second mutator appears (below), so
//!   `published` is still [`PUB_EMPTY`] when it does, and the first locked
//!   access after that publishes the slot as the store left it. Marking the
//!   cell instead kept every later reader of it on the locked path for good
//!   (#20098).
//! - Nothing is published until a second VM mutator thread exists
//!   (`multi_mutator_threads_live`, sticky), so a single-threaded program's
//!   guards do one relaxed load more and its readers find [`PUB_EMPTY`] and
//!   take the path they always took. Once the latch is set, a cell's first
//!   locked access (a reader's slow path included) publishes it.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{LockResult, MutexGuard, PoisonError};

use super::cell_bound;
use super::cell_snapshot;
use super::container_lock::multi_mutator_threads_live;
use super::nanbox::payload_free_word;
use super::{ContainerCell, Value};

/// `published` holds no value: the slot's value is not payload-free, or no
/// locked access has published it since the second mutator thread appeared.
pub(crate) const PUB_EMPTY: u64 = 0;

/// Exclusive access to a cell's slot. Derefs to the held `Value`; dropping it
/// publishes what the slot holds then (see the module docs).
pub struct CellGuard<'a> {
    guard: MutexGuard<'a, Value>,
    published: &'a AtomicU64,
    /// The cell's `bound` word (`cell_bound`), re-synced on drop when
    /// [`Self::wrote`] says the slot may have changed.
    bound: &'a AtomicU64,
    /// Whether the slot was reached mutably through this guard.
    wrote: bool,
}

impl std::ops::Deref for CellGuard<'_> {
    type Target = Value;
    #[inline]
    fn deref(&self) -> &Value {
        &self.guard
    }
}

impl std::ops::DerefMut for CellGuard<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut Value {
        self.wrote = true;
        &mut self.guard
    }
}

impl std::fmt::Debug for CellGuard<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("CellGuard").field(&*self.guard).finish()
    }
}

impl Drop for CellGuard<'_> {
    // Cost: O(1).
    //
    // `#[inline]`: a store through a cell drops one guard, and the body is
    // one relaxed load while no second mutator thread lives. Without the
    // hint, whether a caller in another codegen unit inlines it depends on
    // how the crate happens to be partitioned, which moved a store-heavy
    // benchmark by ~1% on an unrelated parser change (#19860).
    #[inline]
    fn drop(&mut self) {
        // Runs before the `MutexGuard` field is dropped, so the slot is still
        // held: no other writer can change it between this read and the store.
        if self.wrote {
            cell_bound::sync_bound(self.bound, &self.guard);
        }
        if multi_mutator_threads_live() {
            sync_published(self.published, &self.guard);
        }
    }
}

impl CellGuard<'_> {
    /// Hand out a raw pointer to the slot that its caller will write through
    /// after this guard (and the mutex) is released, while no second mutator
    /// thread exists. `published` is then [`PUB_EMPTY`] (nothing publishes
    /// before that thread appears) and no other thread runs code that reads
    /// the slot, so the cell needs no mark: the first locked access once the
    /// second mutator exists publishes the slot as the write left it (#20098).
    ///
    /// The caller must not use the pointer once a second mutator thread may
    /// exist, which holds when nothing between here and the write starts one.
    // Cost: O(1).
    pub(crate) fn single_mutator_slot(mut self) -> *mut Value {
        cell_bound::escape_bound(self.bound);
        debug_assert!(!multi_mutator_threads_live());
        debug_assert_eq!(self.published.load(Ordering::Relaxed), PUB_EMPTY);
        std::ptr::from_mut::<Value>(&mut self.guard)
    }
}

/// Bring `published` in line with `value`, the slot's content. The caller
/// holds the slot's mutex.
///
/// A payload-free value is published as itself. A snapshot of the array the
/// slot holds (ADR-18637, `cell_snapshot`) stays while the slot still holds
/// that node; any other change unlinks it and retires it through the epoch.
// Cost: O(1).
#[inline]
fn sync_published(published: &AtomicU64, value: &Value) {
    let current = published.load(Ordering::Relaxed);
    let bits = value.nanbox_bits();
    let next = if payload_free_word(bits).is_some() {
        bits
    } else if cell_snapshot::snapshot_matches_slot(current, value) {
        current
    } else {
        PUB_EMPTY
    };
    // Skipping an unchanged word keeps a reader's slow path (and a cell that
    // holds a container, which is never published) from writing the line.
    if next != current {
        let unlinked = published.swap(next, Ordering::AcqRel);
        cell_snapshot::retire_word(unlinked);
    }
}

impl ContainerCell {
    /// Lock the cell's slot. The returned guard publishes the slot's value
    /// when it is dropped (ADR-8069; see `cell_publish`).
    // Cost: O(1), one mutex acquisition.
    pub fn lock(&self) -> LockResult<CellGuard<'_>> {
        let published = &self.published;
        let bound = &self.bound;
        match self.slot.lock() {
            Ok(guard) => Ok(CellGuard {
                guard,
                published,
                bound,
                wrote: false,
            }),
            Err(poisoned) => Err(PoisonError::new(CellGuard {
                guard: poisoned.into_inner(),
                published,
                bound,
                wrote: false,
            })),
        }
    }

    /// The cell's value if it can be read without waiting: the published
    /// word, else the slot when its mutex is free. `None` while another
    /// holder (possibly this thread's caller) has the slot locked.
    // Cost: O(1), one atomic load and at most one mutex try.
    pub(crate) fn try_load(&self) -> Option<Value> {
        if let Some(v) = self.published_value() {
            return Some(v);
        }
        match self.slot.try_lock() {
            Ok(guard) => Some(guard.clone()),
            Err(std::sync::TryLockError::Poisoned(p)) => Some(p.into_inner().clone()),
            Err(std::sync::TryLockError::WouldBlock) => None,
        }
    }

    /// The slot, through exclusive access to the whole cell. No reader can
    /// exist meanwhile, but every later one must not see the word published
    /// before this write, so it is cleared.
    // Cost: O(1).
    pub fn get_mut(&mut self) -> LockResult<&mut Value> {
        let published = self.published.get_mut();
        cell_snapshot::free_word_now(std::mem::replace(published, PUB_EMPTY));
        cell_bound::forget_bound(self.bound.get_mut());
        self.slot.get_mut()
    }

    /// The cell's value without taking its mutex or its ADR-0068 stripe, when
    /// it is a published payload-free word; `None` sends the caller to the
    /// locked read. One atomic load and no store, so readers on different
    /// cores do not contend (ADR-8069 §2 D1).
    // Cost: O(1), one atomic load.
    #[inline]
    pub(crate) fn published_value(&self) -> Option<Value> {
        payload_free_word(self.published.load(Ordering::Acquire)).map(Value)
    }
}

impl Drop for ContainerCell {
    // Cost: O(n) when a snapshot of n elements is published, else O(1).
    fn drop(&mut self) {
        // `&mut self`: no reader holds the cell, so a published snapshot can
        // be freed at once rather than through the epoch.
        cell_snapshot::free_word_now(*self.published.get_mut());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn published_bits(cell: &ContainerCell) -> u64 {
        cell.published.load(Ordering::Relaxed)
    }

    #[test]
    fn sync_publishes_only_payload_free_words() {
        let word = AtomicU64::new(PUB_EMPTY);
        sync_published(&word, &Value::Int(7));
        assert_eq!(word.load(Ordering::Relaxed), Value::Int(7).nanbox_bits());
        sync_published(&word, &Value::str_from("heap"));
        assert_eq!(word.load(Ordering::Relaxed), PUB_EMPTY);
    }

    #[test]
    fn sentinel_is_not_a_value() {
        assert!(payload_free_word(PUB_EMPTY).is_none());
    }

    #[test]
    fn published_value_round_trips_and_get_mut_clears() {
        let mut cell = ContainerCell::new(Value::Int(3));
        // Nothing is published before a guard syncs it.
        assert!(cell.published_value().is_none());
        sync_published(&cell.published, &Value::Int(3));
        assert!(matches!(cell.published_value(), Some(v) if v == Value::Int(3)));
        *cell.get_mut().unwrap() = Value::Int(4);
        assert_eq!(published_bits(&cell), PUB_EMPTY);
        assert!(cell.published_value().is_none());
    }

    #[test]
    fn a_single_mutator_write_leaves_the_cell_publishable() {
        // A unit test runs with no second mutator thread: the write through the
        // handed-out slot marks nothing, and a later guard (which publishes once
        // that thread exists) finds the plain empty word. The latch is
        // process-wide and sticky, so a sibling test that spawned a mutator
        // thread leaves nothing for this one to check.
        if multi_mutator_threads_live() {
            return;
        }
        let cell = ContainerCell::new(Value::Int(1));
        let slot = cell.lock().unwrap().single_mutator_slot();
        // SAFETY: the cell outlives the write, and nothing else touches it.
        unsafe { *slot = Value::Int(2) };
        assert_eq!(published_bits(&cell), PUB_EMPTY);
        sync_published(&cell.published, &cell.lock().unwrap());
        assert!(matches!(cell.published_value(), Some(v) if v == Value::Int(2)));
    }
}
