//! The one iterator of a lazy `Seq` that is held as a [`LazyList`]: the first
//! call that iterates the Seq takes it, and what reads the Seq after that
//! throws `X::Seq::Consumed`, unless the Seq keeps its elements (`.cache`, or
//! an earlier read that goes through the cache: `$s[0]`, `$s.elems`,
//! `$s.gist`). [`super::SeqBody`] has the same states for every other Seq.

use super::{LazyList, RuntimeError, Value, ValueView, seq_consumed_error};
use crate::gc::Gc;
use std::sync::Arc;
use std::sync::atomic::{AtomicU8, Ordering};

const UNREAD: u8 = 0;
const KEPT: u8 = 1;
const TAKEN: u8 = 2;

/// The state the copies of one lazy `Seq` share.
#[derive(Clone, Debug, Default)]
pub struct IteratorUse(Arc<AtomicU8>);

impl LazyList {
    /// Whether this list is a `Seq` with one iterator to give away: not a
    /// `List` view, nor what `.cache` answers.
    fn is_single_pass(&self) -> bool {
        !self.list_context && !self.cached_no_sink
    }

    /// Whether the iterator of this `Seq` is gone.
    // Cost: O(1).
    pub fn iterator_is_taken(&self) -> bool {
        self.is_single_pass() && self.iterator_use.0.load(Ordering::Acquire) == TAKEN
    }

    /// Note a read that goes through the cache of this `Seq`: it can be read
    /// again. Fails when the iterator is gone.
    // Cost: O(1).
    pub fn keep_elements(&self) -> Result<(), RuntimeError> {
        if !self.is_single_pass() {
            return Ok(());
        }
        let state = &self.iterator_use.0;
        match state.compare_exchange(UNREAD, KEPT, Ordering::AcqRel, Ordering::Acquire) {
            Err(TAKEN) => Err(seq_consumed_error()),
            _ => Ok(()),
        }
    }

    /// Take the iterator of this `Seq` for a caller that has no use for the
    /// Seq itself any more. Fails when it is gone already.
    // Cost: O(1).
    pub fn take_iterator(&self) -> Result<(), RuntimeError> {
        if !self.is_single_pass() {
            return Ok(());
        }
        let state = &self.iterator_use.0;
        match state.compare_exchange(UNREAD, TAKEN, Ordering::AcqRel, Ordering::Acquire) {
            Err(TAKEN) => Err(seq_consumed_error()),
            _ => Ok(()),
        }
    }
}

/// The value a call that iterates `value` goes on with. A lazy `Seq` that
/// somebody else holds gives its iterator away: the answer is a Seq of its
/// own, which the layers below may take again. Any other value, and a Seq
/// that keeps its elements, is answered as it is.
// Cost: O(1), or O(c) for a shared lazy Seq, c = its elements read so far.
pub fn own_lazy_seq(value: Value) -> Result<Value, RuntimeError> {
    let owned = {
        let ValueView::LazyList(list) = value.view() else {
            return Ok(value);
        };
        if !list.is_single_pass() {
            return Ok(value);
        }
        if Gc::strong_count_of(&list) == 1 && Arc::strong_count(&list.iterator_use.0) == 1 {
            return Ok(value);
        }
        list.take_iterator()?;
        if list.iterator_use.0.load(Ordering::Acquire) == KEPT {
            return Ok(value);
        }
        let mut own = LazyList::clone(&list);
        own.fixtures = list.fixtures.clone();
        own.iterator_use = IteratorUse::default();
        own
    };
    Ok(Value::lazy_list(Gc::new(owned)))
}

/// [`own_lazy_seq`] for each operand of a call that iterates its operands
/// (`Z`, `X`, `flat`).
// Cost: O(n) + that of each lazy Seq, n = operands.
pub fn own_lazy_operands(operands: &mut [Value]) -> Result<(), RuntimeError> {
    for operand in operands {
        if matches!(operand.view(), ValueView::LazyList(_)) {
            *operand = own_lazy_seq(operand.clone())?;
        }
    }
    Ok(())
}
