//! How a loop-kernel element helper reaches the array node a local slot
//! holds (`vm_kernel_elem`): in the slot's own word, or inside its `:=`
//! binding cell, and only when the node is one the lane serves.

use super::*;
use crate::value::ArrayData;

/// Whether the lane serves an array node: an ordinary `Array` with no native
/// backing, element type, `is default` or shape.
// Cost: O(1).
#[inline(always)]
pub(super) fn array_node_served(items: &ArrayData) -> bool {
    !(items.has_native_backing()
        || items.has_type_meta()
        || items.default.is_some()
        || items.shape.is_some())
}

/// Run `f` on the array node the slot holds, in its own word or inside its
/// binding cell, when the lane serves it ([`array_node_served`]). The node is
/// borrowed, not cloned: a cell's lock is held for the duration of `f`, and
/// `f` must neither run code nor touch the interpreter.
// Cost: O(1) plus `f` (one uncontended cell lock for a cell).
#[inline(always)]
pub(super) fn with_plain_array_node<R>(
    interp: &Interpreter,
    slot: u32,
    f: impl FnOnce(&ArrayData) -> Option<R>,
) -> Option<R> {
    let word = interp.locals.get(slot as usize)?;
    match word.view() {
        ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => {
            array_node_served(&items).then_some(())?;
            f(&items)
        }
        ValueView::ContainerRef(cell) => {
            if word.container_ref_is_itemized() {
                return None;
            }
            let inner = cell.lock().ok()?;
            match inner.view() {
                ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => {
                    array_node_served(&items).then_some(())?;
                    f(&items)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

/// [`with_plain_array_node`] handing `f` the node's `Gc` handle, for a
/// helper that writes the node in place: the same checks, no refcount bump.
// Cost: O(1) plus `f` (one uncontended cell lock for a cell).
#[inline(always)]
pub(super) fn with_plain_array_gc<R>(
    interp: &Interpreter,
    slot: u32,
    f: impl FnOnce(&crate::gc::Gc<ArrayData>) -> Option<R>,
) -> Option<R> {
    let word = interp.locals.get(slot as usize)?;
    match word.view() {
        ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => {
            array_node_served(&items).then_some(())?;
            f(&items)
        }
        ValueView::ContainerRef(cell) => {
            if word.container_ref_is_itemized() {
                return None;
            }
            let inner = cell.lock().ok()?;
            match inner.view() {
                ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => {
                    array_node_served(&items).then_some(())?;
                    f(&items)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

/// The array node the slot holds, in its own word or inside its binding cell,
/// when the node is one the lane serves ([`array_node_served`]).
// Cost: O(1) (one refcount bump; one uncontended cell lock for a cell).
#[inline(always)]
pub(super) fn plain_array_node(
    interp: &Interpreter,
    slot: u32,
) -> Option<crate::gc::Gc<ArrayData>> {
    let word = interp.locals.get(slot as usize)?;
    let items = match word.view() {
        ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => items.clone(),
        ValueView::ContainerRef(cell) => {
            if word.container_ref_is_itemized() {
                return None;
            }
            match cell.lock().ok()?.view() {
                ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) => items.clone(),
                _ => return None,
            }
        }
        _ => return None,
    };
    array_node_served(&items).then_some(items)
}

