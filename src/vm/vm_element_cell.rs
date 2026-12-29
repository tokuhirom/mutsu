//! Element containers the fast element stores write through.
//!
//! `for %h.kv -> $k, $v`, `%h.values`, `@a.pairs`, `for @a { $_++ }` and the
//! like hand out the elements' containers, and the elements stay in those
//! cells afterwards. A cell with nothing of its own (no type, no default, no
//! readonly mark, no hook) takes a plain store as the bare element does.

use super::*;

/// The cell of an element a plain store writes through: a writable one with
/// no type of its own, holding a plain value. `None` once a second mutator
/// thread exists, whose stores the general path guards per cell.
// Cost: O(1), one cell lock.
pub(super) fn lean_element_cell(
    element: &Value,
) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    if !element.is_container_ref()
        || element.container_ref_is_itemized()
        || crate::value::container_lock::multi_mutator_threads_live()
    {
        return None;
    }
    let ValueView::ContainerRef(cell) = element.view() else {
        return None;
    };
    let plain = cell.readonly_kind().is_none()
        && crate::value::lookup_cell_constraint_unless_trivial(&cell).is_none()
        && !crate::value::cell_descriptor_hook::is_hooked(&cell)
        && cell.lock().ok()?.is_plain_scalar_store_slot();
    plain.then(|| crate::gc::Gc::clone(&cell))
}

/// Whether a fast hash store may write to the present `entry`: a bare value,
/// which it replaces, or a cell [`lean_element_cell`] accepts, which
/// `Value::hash_replace_through_str` writes through. A deferred bind token
/// and a `Proxy` have stores of their own.
// Cost: O(1), one cell lock for a cell.
#[inline]
pub(super) fn hash_entry_takes_store(entry: &Value) -> bool {
    if entry.is_container_ref() {
        return lean_element_cell(entry).is_some();
    }
    !entry.is_hash_entry_ref_value() && !entry.is_proxy_value()
}

/// The cell `element` is in, when nothing but that element holds it and it is
/// a [`lean_element_cell`]: no variable, `Pair` or kept `Seq` can see a store
/// made there, so the cell and a bare value are the same thing to a program.
// Cost: O(1), one cell lock.
fn unshared_element_cell(element: &Value) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    let ValueView::ContainerRef(cell) = element.view() else {
        return None;
    };
    if crate::gc::Gc::strong_count_of(&cell) != 1 {
        return None;
    }
    lean_element_cell(element)
}

/// Whether the lane serves an array node: an ordinary `Array` with no native
/// backing, key type, composed role, `is default` or shape. The element type
/// matters to a store only, which asks [`super::vm_element_type::ElementType`].
// Cost: O(1).
#[inline(always)]
pub(super) fn array_node_served(items: &crate::value::ArrayData) -> bool {
    !(items.has_native_backing()
        || items.key_type.is_some()
        || items.composition.is_composed()
        || items.default.is_some()
        || items.shape.is_some())
}

/// Whether a loop kernel may read or store the present hash `entry`: a bare
/// value, or a cell only this entry holds. The kernel keeps scalars in
/// registers, and a scalar bound to the element (`my $x := %h<a>`) shares its
/// cell.
// Cost: O(1), one cell lock for a cell.
#[cfg(feature = "jit")]
#[inline]
pub(super) fn kernel_takes_hash_entry(entry: &Value) -> bool {
    if entry.is_container_ref() {
        return unshared_element_cell(entry).is_some();
    }
    !entry.is_hash_entry_ref_value() && !entry.is_proxy_value()
}

/// Take the elements of the array `word` holds out of the cells nothing else
/// holds any more, where the value is a number, a string or a `Bool`: a
/// finished `for @a { $_++ }` or `for @a.kv -> $i, $x` leaves every element in
/// one, and the lanes for bare elements then decline for the array's lifetime.
///
/// Looks no further than the first element unless that one can be taken out,
/// so an array whose cells are still shared costs one test.
// Cost: O(1) when the first element is bare or shared, else O(e), e = elements
// (each was put into its cell by a pass over the array).
#[inline]
pub(super) fn settle_array_cells(word: &Value) {
    if crate::value::container_lock::multi_mutator_threads_live() {
        return;
    }
    let settle = |value: &Value| {
        if let ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) = value.view()
            && items.first().is_some_and(Value::is_container_ref)
        {
            settle_items(&items);
        }
    };
    match word.view() {
        ValueView::ContainerRef(cell) => {
            // A copy of the handle, so that no cell lock is held meanwhile.
            let held = match cell.lock() {
                Ok(value) if value.is_array_view_value() => value.clone(),
                _ => return,
            };
            settle(&held);
        }
        _ => settle(word),
    }
}

/// [`settle_array_cells`] for an array whose first element is in a cell.
// Cost: O(e), e = elements; O(1) when the first one stays in its cell.
#[inline(never)]
fn settle_items(items: &crate::gc::Gc<crate::value::ArrayData>) {
    let bare = |element: &Value| {
        let value = unshared_element_cell(element)?.load();
        matches!(
            value.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Rat(..)
                | ValueView::Str(_)
                | ValueView::Bool(_)
        )
        .then_some(value)
    };
    if !array_node_served(items) || items.first().and_then(bare).is_none() {
        return;
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`). The callers are op boundaries of the only mutator
    // thread, where no borrow into this node's contents is live, and nothing
    // in the closure runs code or looks at the node.
    let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(items) };
    data.rewrite_items_raw(|_, slot| {
        if let Some(value) = bare(slot) {
            *slot = value;
        }
    });
}
