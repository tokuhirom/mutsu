//! A chained subscript store whose inner entry is a QuantHash
//! (`%holder<s><e> = True` with `%holder<s>` a `SetHash`, #21240).
//!
//! The direct store `$set<e> = True` is the QuantHash's own element store; a
//! chained one used to treat the entry as a plain container and refuse it
//! with "Type SetHash does not support associative indexing". Rakudo calls
//! the entry's `ASSIGN-KEY` either way.

use super::*;

/// Store `val` under `key` in the QuantHash `entry` holds: a mutable one
/// takes it as a weight (truthiness for a Set, an Int for a Bag, a Real for
/// a Mix; a zero weight removes the key), written into the shared node so
/// every holder of that QuantHash sees it. An immutable one refuses it, as
/// its own `$set<e> = v` does. Answers what was stored. `None` when `entry` holds no QuantHash.
// Cost: O(1) expected.
pub(super) fn store_into_nested_quanthash(
    entry: &Value,
    key: &Value,
    val: &Value,
) -> Option<Result<Value, RuntimeError>> {
    let inner = entry.deref_container();
    let (which, elem) = crate::value::quanthash_keys::quanthash_elem_entry(key);
    match crate::vm::vm_loop_writeback_quant::store_quanthash_weight(
        &inner,
        which,
        Some(&elem),
        val,
    ) {
        Ok(true) => {
            return Interpreter::quanthash_assignment_answer(&inner, val).transpose();
        }
        Ok(false) => {}
        Err(err) => return Some(Err(err)),
    }
    matches!(
        inner.view(),
        ValueView::Set(_, false) | ValueView::Bag(_, false) | ValueView::Mix(_, false)
    )
    .then(|| Err(RuntimeError::assignment_ro_value(inner)))
}
