//! The named raw writers of an `ArrayData` node (ADR-19506 slice 2).
//!
//! A *store* into a real Array element goes through the store primitive in
//! `array_nil_store.rs`, which applies ADR-0049's `Nil` decay. The writers here
//! put values in WITHOUT that decay, for the cases where that is right:
//!
//! - growing with hole markers (autovivification), which stores no value;
//! - replacing the whole contents with values that are already element values
//!   (promoted cells, an rebuilt node of decayed values, a rendering);
//! - clearing;
//! - slot-level access for nqp ops, binding and cell promotion, whose `Nil` is
//!   Rakudo-legal (`@a[0] := Nil`, `nqp::bindpos`).
//!
//! Each is named so it is greppable, and `scripts/check-array-writes.sh`
//! ratchets their use outside `src/value/` (a per-file baseline under
//! `scripts/array-writes.d/`). `ArrayData::items_mut` itself is private to
//! the value layer.

use super::{ArrayData, Value};

impl ArrayData {
    /// Grow to `new_len` elements filled with `fill` (a hole marker), when
    /// shorter, reporting an allocation failure instead of aborting: the size
    /// comes from an index in the program.
    // Cost: O(new_len - e), e = elements; O(1) when not growing.
    pub(crate) fn try_grow_with(
        &mut self,
        new_len: usize,
        fill: Value,
    ) -> Result<(), std::collections::TryReserveError> {
        let len = self.len();
        if new_len > len {
            let items = self.items_mut();
            items.try_reserve(new_len - len)?;
            items.resize(new_len, fill);
        }
        Ok(())
    }

    /// Replace the whole contents with `items`, which are already element
    /// values (no `Nil` decay is applied). The node's metadata stays.
    // Cost: O(e), e = old elements dropped.
    pub(crate) fn replace_items_raw(&mut self, items: Vec<Value>) {
        *self.items_mut() = items;
    }

    /// Remove every element, keeping the node's metadata.
    // Cost: O(e), e = elements dropped.
    pub(crate) fn clear_items(&mut self) {
        self.truncate(0);
    }

    /// The element vector, for a slot-level writer that must not decay `Nil`
    /// (nqp ops, binding, cell promotion). Every use outside `src/value/` is
    /// counted by `scripts/check-array-writes.sh`.
    // Cost: as `items_mut`: O(1), or O(e) to compact a pending front offset.
    pub(crate) fn items_raw_mut(&mut self) -> &mut Vec<Value> {
        self.items_mut()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn grow_fills_and_never_shrinks() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.try_grow_with(3, Value::int(0)).unwrap();
        assert_eq!(node.len(), 3);
        assert_eq!(node[2], Value::int(0));
        node.try_grow_with(1, Value::int(9)).unwrap();
        assert_eq!(node.len(), 3);
    }

    #[test]
    fn clear_and_replace_keep_metadata() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.value_type = Some("Int".to_string());
        node.clear_items();
        assert!(node.is_empty());
        node.replace_items_raw(vec![Value::int(2), Value::int(3)]);
        assert_eq!(node.len(), 2);
        assert_eq!(node.value_type.as_deref(), Some("Int"));
    }
}
