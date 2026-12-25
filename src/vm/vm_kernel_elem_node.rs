//! How a loop-kernel element helper reaches the array node a local slot
//! holds (`vm_kernel_elem`): in the slot's own word, or inside its `:=`
//! binding cell, and only when the node is one the lane serves.

use super::*;
use crate::gc::Gc;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::{container_node_addr, multi_mutator_threads_live};
use crate::value::{ArrayData, ContainerCell};

/// Whether the lane serves an array node: an ordinary `Array` with no native
/// backing, element type, composed role, `is default` or shape.
// Cost: O(1).
#[inline(always)]
pub(super) fn array_node_served(items: &ArrayData) -> bool {
    !(items.has_native_backing()
        || items.has_type_meta()
        || items.composition.is_composed()
        || items.default.is_some()
        || items.shape.is_some())
}

/// Run `f` on the array node the slot holds, in its own word or inside its
/// binding cell, when the lane serves it ([`array_node_served`]), with every
/// other thread excluded from the node (ADR-23783 D3). The node is borrowed,
/// not cloned: a cell's lock is held for the duration of `f`, and `f` must
/// neither run code, touch the interpreter nor look into another container.
// Cost: O(1) plus `f` (one cell lock for a cell; the lane guard once a second
// mutator thread exists).
#[inline(always)]
pub(super) fn with_plain_array_node<R>(
    interp: &Interpreter,
    slot: u32,
    f: impl FnOnce(&ArrayData) -> Option<R>,
) -> Option<R> {
    if multi_mutator_threads_live() {
        // Named, so that the guard outlives the read and the node the guard.
        let lane = array_lane(interp, slot)?;
        return f(&lane.items);
    }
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

/// The array a slot holds, as a kernel entry resolves it: the node, its kind,
/// and the binding cell with the word it held, when there is one.
pub(super) struct ArrayLane {
    /// Released first, so a last reference is never dropped under it.
    _guard: LaneGuard,
    pub(super) items: Gc<ArrayData>,
    pub(super) kind: ArrayKind,
    pub(super) bound: Option<(Gc<ContainerCell>, Value)>,
}

impl ArrayLane {
    /// The array `word` (a slot's or an env binding's) holds, in its own word
    /// or inside its binding cell, when the lane serves its node, with every
    /// other thread excluded from it. `None` too when this thread holds a
    /// guard over another container.
    // Cost: O(1) (reference count moves; one cell lock for a cell; one or two
    // stripes once a second mutator thread exists).
    pub(super) fn of_word(word: &Value) -> Option<ArrayLane> {
        let node_of = |value: &Value| match value.view() {
            ValueView::Array(items, kind @ (ArrayKind::Array | ArrayKind::ItemArray)) => {
                Some((items.clone(), kind))
            }
            _ => None,
        };
        let (guard, (items, kind), bound) = match word.view() {
            ValueView::ContainerRef(cell) => {
                if word.container_ref_is_itemized() {
                    return None;
                }
                let (value, guard) = LaneGuard::load_cell(&cell)?;
                (guard, node_of(&value)?, Some((cell.clone(), value)))
            }
            _ => (
                LaneGuard::node(container_node_addr(word)?)?,
                node_of(word)?,
                None,
            ),
        };
        array_node_served(&items).then_some(ArrayLane {
            _guard: guard,
            items,
            kind,
            bound,
        })
    }
}

/// The array the local slot holds ([`ArrayLane::of_word`]).
// Cost: O(1).
pub(super) fn array_lane(interp: &Interpreter, slot: u32) -> Option<ArrayLane> {
    ArrayLane::of_word(interp.locals.get(slot as usize)?)
}
