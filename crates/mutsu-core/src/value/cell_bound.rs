//! "Does this cell still hold the value I loaded?" without the cell's mutex.
//!
//! A holder of a loaded copy of a cell's value -- TRIR's free-variable slots
//! (`trir::outers`) -- re-checks after every call out that the cell was not
//! rebound meanwhile. Under ADR-0068 that check takes the cell's stripe and
//! mutex, and on JSON::Fast's encode it ran ~930 times per document for 5
//! rebinds (#20992).
//!
//! So the cell's word keeps the bits of whatever its slot holds. Unless they
//! are a payload-free value's, the bits are **only ever compared, never
//! turned into a `Value`**: a heap word
//! read here could name a payload another thread has just released, but
//! nothing dereferences it. The comparison is still exact, because the asker
//! holds a reference to the value it compares against: while that reference
//! lives, no other allocation can take its address, so equal bits mean the
//! slot holds that very value.
//!
//! # The word
//!
//! The bits live in `cell_publish`'s `published` word, which holds the slot's
//! bits whatever kind the value is (#21146 folded the separate `bound` word
//! of ADR-8069's amendment into it); `cell_publish` has the protocol that
//! keeps it in step. A reader that finds the bits of its own value has its
//! answer; one that finds other value bits knows the slot holds something
//! else; one that finds a sentinel ([`PUB_EMPTY`], [`PUB_ESCAPED`]) or a
//! snapshot word takes the locked read. A reader racing a writer in another
//! thread may see the word from just before the write, which is the outcome
//! of a read ordered before it (ADR-12814).

use std::sync::atomic::Ordering;

use super::cell_publish::{PUB_EMPTY, PUB_ESCAPED};
use super::cell_snapshot::is_snapshot_word;
use super::{ContainerCell, Value};

impl ContainerCell {
    /// Whether the slot holds exactly `current`, answered from `bound`
    /// alone: `Some(true)` or `Some(false)` when it knows, `None` when the
    /// caller must take the locked read.
    // Cost: O(1), one atomic load.
    #[inline]
    pub fn bound_holds(&self, current: &Value) -> Option<bool> {
        let bits = self.published.load(Ordering::Acquire);
        if bits == current.nanbox_bits() {
            Some(true)
        } else if bits == PUB_EMPTY || bits == PUB_ESCAPED || is_snapshot_word(bits) {
            None
        } else {
            Some(false)
        }
    }
}

impl ContainerCell {
    /// Whether the cell's `of`-constraint was recorded for the attribute
    /// `$!attr` (`register_container_constraint_named` with that name), so what
    /// the attribute declares is on the cell already.
    // Cost: O(l), l = the name's length; one lock when the cell has a side box.
    pub fn is_described_as_attr(&self, attr: &str) -> bool {
        self.extras().is_some_and(|extras| {
            extras
                .constraint
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .as_ref()
                .and_then(|c| c.assign_to.as_deref())
                .and_then(|name| name.strip_prefix("$!"))
                == Some(attr)
        })
    }

    /// A container of its own that holds `value` under the type, `where` clause
    /// and default of this one.
    // Cost: O(1); two locks when the cell has a side box.
    pub fn with_same_rules(&self, value: Value) -> Self {
        let copy = Self::new(value);
        if let Some(constraint) = self.constraint_arc() {
            copy.set_constraint((*constraint).clone());
        }
        if let Some(default) = self.default_value() {
            copy.set_default(default);
        }
        copy
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_new_cell_knows_its_word() {
        let held = Value::str_from("heap");
        let cell = ContainerCell::new(held.clone());
        assert_eq!(cell.bound_holds(&held), Some(true));
        assert_eq!(cell.bound_holds(&Value::str_from("heap")), Some(false));
    }

    #[test]
    fn a_written_guard_resyncs() {
        let cell = ContainerCell::new(Value::Int(1));
        drop(cell.lock().unwrap());
        assert_eq!(cell.bound_holds(&Value::Int(1)), Some(true));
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
        *cell.lock().unwrap() = Value::Int(3);
        assert_eq!(cell.bound_holds(&Value::Int(3)), Some(true));
    }

    #[test]
    fn an_escaped_cell_is_not_trusted() {
        let cell = ContainerCell::new(Value::Int(1));
        // What `CellGuard::single_mutator_slot` does under the mutex (calling
        // it here would trip its single-mutator assertion once another test
        // has set the sticky latch).
        cell.published.store(PUB_ESCAPED, Ordering::Relaxed);
        assert_eq!(cell.bound_holds(&Value::Int(1)), None);
    }
}
