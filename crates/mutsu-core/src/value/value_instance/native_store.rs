//! The native attribute store a loop kernel commits (ADR-9291 K2).

use super::*;

impl InstanceAttrs {
    /// Store the native word `value` (an `Int`, or a `Num` when `num`) in
    /// declared slot `slot` of an instance laid out by layout `layout_id`,
    /// in place under one write lock: the store `nqp::bindattr_i` /
    /// `nqp::bindattr_n` makes ([`Self::bind_attr_through`]) when the slot
    /// already holds a word of that kind, so there is no container to write
    /// through. Hands `value` back and stores nothing when the instance is
    /// not (or no longer) in that shape: another layout, an undeclared
    /// attribute, a slot holding something else, or a read guard on the cell
    /// that this thread holds (the write would wait on itself).
    // Cost: O(1).
    pub fn store_native_slot(
        &self,
        layout_id: u32,
        slot: usize,
        value: Value,
        num: bool,
    ) -> Result<(), Value> {
        let addr = cell_addr(self.cell());
        if HELD_READ_CELLS.with(|c| c.borrow().contains(&addr)) {
            return Err(value);
        }
        let mut guard = write_attrs(self.cell());
        if guard.layout().is_none_or(|l| l.id() != layout_id) || guard.has_undeclared() {
            return Err(value);
        }
        match guard.slot_mut(slot) {
            Some(held)
                if matches!(
                    (held.view(), num),
                    (ValueView::Int(_), false) | (ValueView::Num(_), true)
                ) =>
            {
                *held = value;
                Ok(())
            }
            _ => Err(value),
        }
    }
}
