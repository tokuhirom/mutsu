//! The store of a plain value into an attribute slot that holds the
//! attribute's own container (`InstanceAttrs::store_slot_checked`).
//!
//! An attribute gets a container the first time one is asked for: by a method
//! that answers `($!w, $!h)`, an `is rw` accessor, a `:=`. It keeps it from
//! then on, so an object used that way once sends every later `$!w = v`
//! through the cell.

use super::{
    AttrStoreKind, ContainerCell, Value, ValueView, lookup_cell_constraint_unless_trivial,
};

/// Whether nothing about `cell` itself keeps `value` from being stored as it
/// is: the cell is writable, has no `is default` value, is no weight of a
/// QuantHash, and its own type (the attribute's, or that of the variable the
/// attribute is bound to) is none or a core type `value` has. `allow_typed`:
/// no user `subset` can have redirected a core type's name.
// Cost: O(1).
fn accepts(cell: &crate::gc::Gc<ContainerCell>, value: &Value, allow_typed: bool) -> bool {
    if cell.readonly_kind().is_some()
        || cell.may_have_side_edges()
        || super::is_container_frozen(cell)
    {
        return false;
    }
    match lookup_cell_constraint_unless_trivial(cell) {
        None => true,
        Some(own) => {
            allow_typed
                && own.where_check.is_none()
                && own.hook.is_none()
                && AttrStoreKind::classify(Some(&own.ty)).accepts(value)
        }
    }
}

/// Whether the slot value `held` can take `value` with [`put`]: a plain
/// scalar, which `value` replaces, or a cell that holds one and accepts
/// `value`. (A store replaces an itemized cell: the general store's.)
// Cost: O(1).
pub(super) fn takes(held: &Value, value: &Value, allow_typed: bool) -> bool {
    if held.is_plain_scalar_store_slot() {
        return true;
    }
    if held.container_ref_is_itemized() {
        return false;
    }
    let ValueView::ContainerRef(cell) = held.view() else {
        return false;
    };
    accepts(&cell, value, allow_typed)
        && cell
            .lock()
            .is_ok_and(|content| content.is_plain_scalar_store_slot())
}

/// Store `value` into a slot value that [`takes`] it.
// Cost: O(1).
pub(super) fn put(held: &mut Value, value: Value) {
    if let ValueView::ContainerRef(cell) = held.view() {
        cell.store(value);
        return;
    }
    *held = value;
}
