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
//! The word also answers "does the cell still hold this value?" for any
//! value: ADR-8069's `bound` amendment kept a second word for that, and
//! #21146 folded the two (`cell_bound` has the comparing reader). So:
//!
//! - `published` holds the bits of `slot`'s current value, whatever its kind,
//!   a snapshot word (`cell_snapshot`), [`PUB_EMPTY`] (unknown: `get_mut`
//!   handed the slot out) or [`PUB_ESCAPED`] (a raw slot pointer was handed
//!   out). Page 0 of a NaN-box word is never a value, so neither sentinel nor
//!   a snapshot word can be mistaken for one. A new cell starts with its
//!   value's bits.
//! - **A reader turns the word into a value only when it is payload-free,
//!   and only once a second VM mutator thread exists**
//!   (`multi_mutator_threads_live`, sticky). Its bits are then the whole
//!   value, so a copy is a complete, independent `Value` that dereferences
//!   nothing. Any other value's bits are only *compared*
//!   ([`ContainerCell::bound_holds`]): the asker holds a reference to the
//!   value it compares against, so no other allocation can take that address
//!   while it asks. Before the latch a reader takes the path it always took.
//! - **Only a holder of `slot`'s mutex writes `published`** (or a holder of
//!   `&mut ContainerCell`). [`ContainerCell::lock`] returns a [`CellGuard`]
//!   whose drop re-syncs `published` from the slot it is about to release.
//!   Before the latch only a guard that was dereferenced mutably re-syncs,
//!   and [`PUB_ESCAPED`] stays; once the latch is set every guard re-syncs,
//!   so the first locked access publishes the slot. A reader that loaded the
//!   previous word before a re-sync saw a value the cell held until the
//!   writer's store: the read is ordered before the write, a legal outcome of
//!   an unsynchronized race (ADR-12814), and the one a reader blocked on the
//!   mutex would allow.
//! - A writer that mutates the slot **after releasing the mutex** cannot be
//!   followed by a re-sync. Only a store made while no second mutator thread
//!   exists does that ([`CellGuard::single_mutator_slot`], `value::cell_edit`,
//!   #18667), and the escape sets [`PUB_ESCAPED`], which no guard overwrites
//!   before the latch: the pointer may be written after a later guard on the
//!   same cell. The pointer is never used once a second mutator may exist, so
//!   after the latch the first guard re-syncs from the slot as the store left
//!   it; a sticky mark there kept the cell's readers on the locked path for
//!   good (#20098).

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{LockResult, MutexGuard, PoisonError};

use super::cell_snapshot;
use super::container_lock::multi_mutator_threads_live;
use super::nanbox::payload_free_word;
use super::{ContainerCell, Value};

/// `published` does not know the slot: `get_mut` handed it out, and no guard
/// has re-synced since.
pub const PUB_EMPTY: u64 = 0;

/// The slot was handed out as a raw pointer that may be written with the
/// mutex released (`CellGuard::single_mutator_slot`). Only a guard after the
/// second-mutator latch replaces it.
pub const PUB_ESCAPED: u64 = 1;

/// Exclusive access to a cell's slot. Derefs to the held `Value`; dropping it
/// publishes what the slot holds then (see the module docs).
pub struct CellGuard<'a> {
    guard: MutexGuard<'a, Value>,
    published: &'a AtomicU64,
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
        if multi_mutator_threads_live() {
            sync_published(self.published, &self.guard);
        } else if self.wrote {
            sync_before_latch(self.published, &self.guard);
        }
    }
}

impl CellGuard<'_> {
    /// Hand out a raw pointer to the slot that its caller will write through
    /// after this guard (and the mutex) is released, while no second mutator
    /// thread exists. The word becomes [`PUB_ESCAPED`], which no guard
    /// replaces until that thread appears; the first locked access after
    /// that publishes the slot as the write left it (#20098).
    ///
    /// The caller must not use the pointer once a second mutator thread may
    /// exist, which holds when nothing between here and the write starts one.
    // Cost: O(1).
    pub fn single_mutator_slot(mut self) -> *mut Value {
        debug_assert!(!multi_mutator_threads_live());
        // Only the first escape writes the line: an element-store loop
        // escapes the same cell on every iteration.
        if self.published.load(Ordering::Relaxed) != PUB_ESCAPED {
            self.published.store(PUB_ESCAPED, Ordering::Release);
        }
        std::ptr::from_mut::<Value>(&mut self.guard)
    }
}

/// Bring `published` in line with `value`, the slot's content, before the
/// second-mutator latch, from a guard that may have written the slot. The
/// caller holds the slot's mutex. No snapshot exists before the latch.
// Cost: O(1).
#[inline]
fn sync_before_latch(published: &AtomicU64, value: &Value) {
    let current = published.load(Ordering::Relaxed);
    let bits = value.nanbox_bits();
    // An unchanged word (an edit through the held node) writes no line.
    if current != bits && current != PUB_ESCAPED {
        debug_assert!(!cell_snapshot::is_snapshot_word(current));
        published.store(bits, Ordering::Release);
    }
}

/// Bring `published` in line with `value`, the slot's content, once the
/// second-mutator latch is set. The caller holds the slot's mutex.
///
/// The word becomes the value's bits. A snapshot of the node the slot holds
/// (ADR-18637, `cell_snapshot`) stays while the slot still holds that node;
/// any other change unlinks it and retires it through the epoch. A sentinel
/// is replaced: after the latch no escaped slot pointer is written any more.
// Cost: O(1).
#[inline]
fn sync_published(published: &AtomicU64, value: &Value) {
    let current = published.load(Ordering::Relaxed);
    let bits = value.nanbox_bits();
    let next = if payload_free_word(bits).is_none()
        && cell_snapshot::snapshot_matches_slot(current, value)
    {
        current
    } else {
        bits
    };
    // Skipping an unchanged word keeps a reader's slow path from writing the
    // line.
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
        match self.slot.lock() {
            Ok(guard) => Ok(CellGuard {
                guard,
                published,
                wrote: false,
            }),
            Err(poisoned) => Err(PoisonError::new(CellGuard {
                guard: poisoned.into_inner(),
                published,
                wrote: false,
            })),
        }
    }

    /// The cell's value if it can be read without waiting: the published
    /// word, else the slot when its mutex is free. `None` while another
    /// holder (possibly this thread's caller) has the slot locked.
    // Cost: O(1), one atomic load and at most one mutex try.
    pub fn try_load(&self) -> Option<Value> {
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
    /// before this write, so it becomes [`PUB_EMPTY`] (an escape stays
    /// [`PUB_ESCAPED`]).
    // Cost: O(1).
    pub fn get_mut(&mut self) -> LockResult<&mut Value> {
        let published = self.published.get_mut();
        if *published != PUB_ESCAPED {
            cell_snapshot::free_word_now(std::mem::replace(published, PUB_EMPTY));
        }
        self.slot.get_mut()
    }

    /// The cell's value without taking its mutex or its ADR-0068 stripe, when
    /// a second mutator thread exists and the word is a payload-free value's
    /// bits; `None` sends the caller to the locked read. Two loads and no
    /// store, so readers on different cores do not contend (ADR-8069 §2 D1).
    // Cost: O(1), two atomic loads.
    #[inline]
    pub fn published_value(&self) -> Option<Value> {
        if !multi_mutator_threads_live() {
            return None;
        }
        payload_free_word(self.published.load(Ordering::Acquire)).map(Value)
    }

    /// The word [`Self::published_value`] loads, for native code that reads
    /// it in a loop under the same rules: only once a second mutator thread
    /// exists, and turned into a value only when it is payload-free.
    // Cost: O(1).
    pub fn published_word(&self) -> &AtomicU64 {
        &self.published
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
    fn sync_publishes_every_value_as_its_bits() {
        let word = AtomicU64::new(PUB_EMPTY);
        sync_published(&word, &Value::Int(7));
        assert_eq!(word.load(Ordering::Relaxed), Value::Int(7).nanbox_bits());
        let heap = Value::str_from("heap");
        sync_published(&word, &heap);
        assert_eq!(word.load(Ordering::Relaxed), heap.nanbox_bits());
        assert!(payload_free_word(heap.nanbox_bits()).is_none());
        word.store(PUB_ESCAPED, Ordering::Relaxed);
        sync_published(&word, &heap);
        assert_eq!(word.load(Ordering::Relaxed), heap.nanbox_bits());
    }

    #[test]
    fn before_the_latch_an_escape_stays() {
        let word = AtomicU64::new(PUB_ESCAPED);
        sync_before_latch(&word, &Value::Int(2));
        assert_eq!(word.load(Ordering::Relaxed), PUB_ESCAPED);
        let word = AtomicU64::new(PUB_EMPTY);
        sync_before_latch(&word, &Value::Int(2));
        assert_eq!(word.load(Ordering::Relaxed), Value::Int(2).nanbox_bits());
    }

    #[test]
    fn sentinels_are_not_values() {
        assert!(payload_free_word(PUB_EMPTY).is_none());
        assert!(payload_free_word(PUB_ESCAPED).is_none());
    }

    #[test]
    fn a_new_cell_holds_its_bits_and_get_mut_clears() {
        let mut cell = ContainerCell::new(Value::Int(3));
        assert_eq!(published_bits(&cell), Value::Int(3).nanbox_bits());
        if multi_mutator_threads_live() {
            assert!(matches!(cell.published_value(), Some(v) if v == Value::Int(3)));
        } else {
            assert!(cell.published_value().is_none());
        }
        *cell.get_mut().unwrap() = Value::Int(4);
        assert_eq!(published_bits(&cell), PUB_EMPTY);
        assert!(cell.published_value().is_none());
    }

    #[test]
    fn a_single_mutator_write_leaves_the_cell_publishable() {
        // A unit test runs with no second mutator thread unless a sibling test
        // spawned one; the latch is process-wide and sticky, so then there is
        // nothing for this one to check.
        if multi_mutator_threads_live() {
            return;
        }
        let cell = ContainerCell::new(Value::Int(1));
        let slot = cell.lock().unwrap().single_mutator_slot();
        // SAFETY: the cell outlives the write, and nothing else touches it.
        unsafe { *slot = Value::Int(2) };
        assert_eq!(published_bits(&cell), PUB_ESCAPED);
        // A written guard before the latch leaves the escape in place.
        *cell.lock().unwrap() = Value::Int(3);
        assert_eq!(published_bits(&cell), PUB_ESCAPED);
        // What the first guard after the latch does.
        sync_published(&cell.published, &cell.lock().unwrap());
        assert_eq!(published_bits(&cell), Value::Int(3).nanbox_bits());
    }
}
