//! Which values the lean element stores (`vm_var_assign_element_lean` and the
//! compiled bodies' stores) keep as they are. Any other value is the general
//! store's.

use super::*;

/// A value the lane stores as is: an immutable scalar (not a container, a
/// list, a lazy value, a bind token or a boot box).
// Cost: O(1).
pub(super) fn lean_store_value_is_plain(val: &Value) -> bool {
    matches!(
        val.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Enum { .. }
            | ValueView::Version { .. }
    )
}

/// A user object the element lanes store as is: a plain instance (not a
/// mixin, a container or a Proxy, which have tags of their own), other than
/// a raw BOOT scalar box, which an element store turns into its high-level
/// value (#12881). An element store keeps the object itself, itemized as any
/// scalar value.
// Cost: O(1) (a tag probe and up to three symbol compares).
pub(super) fn lean_store_value_is_object(val: &Value) -> bool {
    matches!(val.view(), ValueView::Instance { .. }) && !val.is_boot_scalar_box()
}

/// An ordinary Array, List or Hash, which an element store keeps by reference
/// as one item (`%h<k> = @x.clone`). A lazy one, a view of another container
/// and one with roles composed onto it are the general store's; so is a
/// container stored into itself ([`stores_itself`]).
// Cost: O(1).
pub(super) fn lean_store_value_is_aggregate(val: &Value) -> bool {
    match val.view() {
        ValueView::Array(items, kind) => {
            !kind.is_lazy()
                && !items.is_lazy()
                && !items.composition.is_composed()
                && !items.row_view
                && !items.bound_slice
                && !val.is_iteration_buffer_view()
        }
        ValueView::Hash(hash) => !hash.composition.is_composed(),
        _ => false,
    }
}

/// Whether `val` is the very container (`node`, its `Gc` address) it is being
/// stored into, which the general store keeps un-itemized.
// Cost: O(1).
pub(super) fn stores_itself(val: &Value, node: usize) -> bool {
    match val.view() {
        ValueView::Array(items, _) => crate::gc::Gc::as_ptr(&items) as usize == node,
        ValueView::Hash(hash) => crate::gc::Gc::as_ptr(&hash) as usize == node,
        _ => false,
    }
}
