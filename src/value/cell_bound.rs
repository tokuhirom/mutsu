//! "Does this cell still hold the value I loaded?" without the cell's mutex.
//!
//! A holder of a loaded copy of a cell's value -- TRIR's free-variable slots
//! (`trir::outers`) -- re-checks after every call out that the cell was not
//! rebound meanwhile. Under ADR-0068 that check takes the cell's stripe and
//! mutex, and on JSON::Fast's encode it ran ~930 times per document for 5
//! rebinds (#20992).
//!
//! So a cell keeps a second word, `bound`: the bits of the word its slot
//! holds, whatever that word is. Unlike `cell_publish`'s `published`, the
//! bits are **only ever compared, never turned into a `Value`**: a heap word
//! read here could name a payload another thread has just released, but
//! nothing dereferences it. The comparison is still exact, because the asker
//! holds a reference to the value it compares against: while that reference
//! lives, no other allocation can take its address, so equal bits mean the
//! slot holds that very value.
//!
//! # The protocol
//!
//! - `bound` holds the slot's bits, [`BOUND_UNKNOWN`] or [`BOUND_ESCAPED`].
//!   Page 0 of a NaN-box word is never a value, so neither sentinel equals a
//!   value's bits.
//! - **Only a holder of the slot's mutex, or of `&mut ContainerCell`, writes
//!   `bound`.** The slot itself is written only through a [`CellGuard`]'s
//!   `DerefMut` (which marks the guard as having written), through
//!   [`ContainerCell::get_mut`], or through the pointer
//!   [`CellGuard::single_mutator_slot`] hands out. A written guard re-syncs `bound`
//!   from the slot when it drops, before the mutex is released; `get_mut`
//!   sets [`BOUND_UNKNOWN`] (its caller writes after it returns, and the next
//!   written guard re-syncs); an escape sets [`BOUND_ESCAPED`] for good,
//!   since the slot may change after the mutex is released with nothing to
//!   re-sync it.
//! - A reader that finds the bits of its own value has its answer; one that
//!   finds other real bits knows the slot holds something else; one that
//!   finds a sentinel takes the locked read. A reader racing a writer in
//!   another thread may see the word from just before the write, which is
//!   the outcome of a read ordered before it (ADR-12814), as for `published`.
//!
//! [`CellGuard`]: super::cell_publish::CellGuard
//! [`CellGuard::single_mutator_slot`]: super::cell_publish::CellGuard::single_mutator_slot

use std::sync::atomic::{AtomicU64, Ordering};

use super::{ContainerCell, Value};

/// `bound` may be stale: the slot was handed out by `get_mut`. The next
/// written guard re-syncs it.
pub(crate) const BOUND_UNKNOWN: u64 = 0;

/// The slot was handed out as a raw pointer and may change with the mutex
/// released, so `bound` is never trusted again for this cell.
pub(crate) const BOUND_ESCAPED: u64 = 1;

/// Bring `bound` in line with `value`, the slot's content. The caller holds
/// the slot's mutex and may have written the slot.
// Cost: O(1).
#[inline]
pub(super) fn sync_bound(bound: &AtomicU64, value: &Value) {
    let current = bound.load(Ordering::Relaxed);
    let bits = value.nanbox_bits();
    // An unchanged word (an edit through the held node) writes no line.
    if current != bits && current != BOUND_ESCAPED {
        bound.store(bits, Ordering::Release);
    }
}

/// The slot is about to be handed out as a raw pointer. The caller holds the
/// slot's mutex.
// Cost: O(1).
#[inline]
pub(super) fn escape_bound(bound: &AtomicU64) {
    // Only the first escape writes the line: an element-store loop escapes
    // the same cell on every iteration.
    if bound.load(Ordering::Relaxed) != BOUND_ESCAPED {
        bound.store(BOUND_ESCAPED, Ordering::Release);
    }
}

/// The slot is about to be handed out through `&mut ContainerCell`.
// Cost: O(1).
#[inline]
pub(super) fn forget_bound(bound: &mut u64) {
    if *bound != BOUND_ESCAPED {
        *bound = BOUND_UNKNOWN;
    }
}

impl ContainerCell {
    /// Whether the slot holds exactly `current`, answered from `bound`
    /// alone: `Some(true)` or `Some(false)` when it knows, `None` when the
    /// caller must take the locked read.
    // Cost: O(1), one atomic load.
    #[inline]
    pub(crate) fn bound_holds(&self, current: &Value) -> Option<bool> {
        let bits = self.bound.load(Ordering::Acquire);
        if bits == current.nanbox_bits() {
            Some(true)
        } else if bits == BOUND_UNKNOWN || bits == BOUND_ESCAPED {
            None
        } else {
            Some(false)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bound_bits(cell: &ContainerCell) -> u64 {
        cell.bound.load(Ordering::Relaxed)
    }

    #[test]
    fn a_new_cell_knows_its_word() {
        let held = Value::str_from("heap");
        let cell = ContainerCell::new(held.clone());
        assert_eq!(cell.bound_holds(&held), Some(true));
        assert_eq!(cell.bound_holds(&Value::str_from("heap")), Some(false));
    }

    #[test]
    fn a_written_guard_resyncs_and_a_read_guard_does_not_write() {
        let cell = ContainerCell::new(Value::Int(1));
        drop(cell.lock().unwrap());
        assert_eq!(bound_bits(&cell), Value::Int(1).nanbox_bits());
        let next = Value::str_from("next");
        *cell.lock().unwrap() = next.clone();
        assert_eq!(cell.bound_holds(&next), Some(true));
        assert_eq!(cell.bound_holds(&Value::Int(1)), Some(false));
    }

    #[test]
    fn get_mut_forgets_until_the_next_write() {
        let mut cell = ContainerCell::new(Value::Int(1));
        *cell.get_mut().unwrap() = Value::Int(2);
        assert_eq!(cell.bound_holds(&Value::Int(2)), None);
        // A read does not re-sync: only a guard that wrote knows the slot.
        drop(cell.lock().unwrap());
        assert_eq!(cell.bound_holds(&Value::Int(2)), None);
        *cell.lock().unwrap() = Value::Int(3);
        assert_eq!(cell.bound_holds(&Value::Int(3)), Some(true));
    }

    #[test]
    fn an_escaped_cell_is_never_trusted_again() {
        let cell = ContainerCell::new(Value::Int(1));
        // What `CellGuard::single_mutator_slot` does under the mutex (calling
        // it here would trip its single-mutator assertion once another test
        // has set the sticky latch).
        escape_bound(&cell.bound);
        assert_eq!(cell.bound_holds(&Value::Int(1)), None);
        *cell.lock().unwrap() = Value::Int(2);
        assert_eq!(cell.bound_holds(&Value::Int(2)), None);
        assert_eq!(bound_bits(&cell), BOUND_ESCAPED);
    }
}
