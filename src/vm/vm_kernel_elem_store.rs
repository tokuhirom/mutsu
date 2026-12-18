//! Array element stores for loop kernels, through the stored arrays' nodes
//! resolved once per kernel run (#19848).
//!
//! A store used to find its array from the interpreter on every write: the
//! slot's word, its view, the `:=` binding cell's lock, the node's view and
//! the cell guard's drop -- about half of a store's cost, all re-deriving an
//! answer that cannot change during the run. The entry now resolves each
//! stored array's node once ([`StoreNodes::resolve`]), as it resolves the
//! views of the arrays the region only reads (`kernel_elem_view`), and the
//! store helpers write through it.
//!
//! The node stays the one the slot holds for the whole run for the same
//! reasons a read view stays valid: re-seating the slot or its cell, or
//! changing the node's metadata (`array_node_served`), takes code, and a
//! kernel runs none; no second mutator thread exists (`kernel_elem_entry_ok`
//! checked `multi_mutator_threads_live`); a poll only reaches the cycle
//! collector, which neither moves nor mutates a reachable node. The run's
//! handles are owned by the entry's frame, so the node outlives the run
//! whatever happens to the slot.

use super::vm_kernel_elem::{ELEM_VIEWS, KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK, plain_array_node};
use super::*;
use crate::gc::Gc;
use crate::value::ArrayData;

/// A stored array's node as one kernel run writes it: the slot it belongs to
/// and a pointer to the node's handle in the run's [`StoreNodes`].
/// `slot == u32::MAX` marks an unused entry.
#[derive(Clone, Copy)]
#[repr(C)]
pub(super) struct StoreNode {
    pub(super) slot: u32,
    pub(super) node: *const Gc<ArrayData>,
}

impl StoreNode {
    pub(super) const EMPTY: StoreNode = StoreNode {
        slot: u32::MAX,
        node: std::ptr::null(),
    };
}

/// The handles of the arrays one kernel run stores into, owned by the
/// entry's frame for the length of the run.
#[derive(Default)]
pub(super) struct StoreNodes {
    holds: [Option<(u32, Gc<ArrayData>)>; ELEM_VIEWS],
}

impl StoreNodes {
    /// The nodes of the array slots in `slots` (`(slot, is_hash)`, a hash's
    /// entry skipped), or `None` when one is not a node the lane serves.
    // Cost: O(s), s <= ELEM_VIEWS = stored slots (one refcount bump each).
    pub(super) fn resolve(interp: &Interpreter, slots: &[(u32, bool)]) -> Option<StoreNodes> {
        let mut nodes = StoreNodes::default();
        for (hold, &(slot, hash)) in nodes.holds.iter_mut().zip(slots) {
            if !hash {
                *hold = Some((slot, plain_array_node(interp, slot)?));
            }
        }
        Some(nodes)
    }

    /// The table the store helpers search, pointing into `self`, which must
    /// neither move nor drop while the table is in use.
    // Cost: O(ELEM_VIEWS).
    pub(super) fn table(&self) -> [StoreNode; ELEM_VIEWS] {
        let mut table = [StoreNode::EMPTY; ELEM_VIEWS];
        for (entry, hold) in table.iter_mut().zip(self.holds.iter()) {
            if let Some((slot, node)) = hold {
                *entry = StoreNode {
                    slot: *slot,
                    node: std::ptr::from_ref(node),
                };
            }
        }
        table
    }
}

/// Write `value` at `index` of the slot's array when the slot takes a plain
/// store there (in range, or exactly one past the end), as the lean
/// `IndexAssignLocal` store does. Nothing is written on a decline.
///
/// # Safety
/// `nodes` points to the run's [`ELEM_VIEWS`] entries, built by
/// [`StoreNodes::table`] at this kernel entry from a [`StoreNodes`] that
/// outlives the run.
// Cost: O(v) amortized, v <= ELEM_VIEWS = entries scanned.
#[inline(always)]
unsafe fn store_element(nodes: *const StoreNode, slot: u32, index: i64, value: Value) -> u32 {
    let Ok(i) = usize::try_from(index) else {
        return KERNEL_ELEM_DECLINE;
    };
    // SAFETY: `nodes` holds `ELEM_VIEWS` initialized entries (contract).
    let nodes = unsafe { std::slice::from_raw_parts(nodes, ELEM_VIEWS) };
    let Some(entry) = nodes.iter().find(|n| n.slot == slot) else {
        return KERNEL_ELEM_DECLINE;
    };
    // SAFETY: a used entry points to a handle the run's `StoreNodes` owns and
    // keeps in place for the whole run (contract).
    let items: &Gc<ArrayData> = unsafe { &*entry.node };
    if !crate::vm::vm_var_assign_element_fast_shared::element_slot_takes_plain_store(items, i) {
        return KERNEL_ELEM_DECLINE;
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the one the lean `IndexAssignLocal` store makes.
    // No borrow into this node's contents is live across the write: the check
    // above has ended its borrows, a read view never covers an array the
    // region stores into (the entry compares node identities), and no second
    // mutator thread exists (`kernel_elem_entry_ok` checked
    // `multi_mutator_threads_live`, and only code the kernel does not run
    // could start one), so this thread is the only reader and writer of the
    // node.
    let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(items) };
    data.store_element(i, value);
    KERNEL_ELEM_OK
}

/// `@a[$i] = $v` for an `Int` value. The second argument is unused (the
/// helper shares the store signature).
///
/// # Safety
/// As [`store_element`].
// Cost: O(v) amortized, v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_store_int(
    nodes: *const StoreNode,
    _unused: *const u8,
    slot: u32,
    index: i64,
    value: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { store_element(nodes, slot, index, Value::int(value)) }
}

/// `@a[$i] = $v` for a `Num` value.
///
/// # Safety
/// As [`store_element`].
// Cost: O(v) amortized, v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_store_num(
    nodes: *const StoreNode,
    _unused: *const u8,
    slot: u32,
    index: i64,
    value: f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { store_element(nodes, slot, index, Value::num(value)) }
}

/// The element at `index` of the slot's stored array as the run holds it now,
/// when it is in range: a read of an array the region also stores
/// (`ElemSlot::live`), which has no view because a store may grow it.
///
/// # Safety
/// As [`store_element`]: `nodes` is the run's table and outlives the run.
// Cost: O(v), v <= ELEM_VIEWS = entries scanned.
#[inline(always)]
unsafe fn live_element(nodes: *const StoreNode, slot: u32, index: i64) -> Option<Value> {
    let i = usize::try_from(index).ok()?;
    // SAFETY: `nodes` holds `ELEM_VIEWS` initialized entries (contract).
    let nodes = unsafe { std::slice::from_raw_parts(nodes, ELEM_VIEWS) };
    let entry = nodes.iter().find(|n| n.slot == slot)?;
    // SAFETY: a used entry points to a handle the run's `StoreNodes` owns and
    // keeps in place for the whole run (contract). The borrow below ends
    // before this helper returns, so no store overlaps it: the kernel calls
    // its helpers one at a time on this thread, the only mutator
    // (`kernel_elem_entry_ok`).
    let items: &Gc<ArrayData> = unsafe { &*entry.node };
    items.as_slice().get(i).cloned()
}

/// `@a[$i]` for a plain `Int` element of an array the region also stores.
///
/// # Safety
/// As [`live_element`]; `out` points to a writable `i64`.
// Cost: O(v), v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_read_int_live(
    nodes: *const StoreNode,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { live_element(nodes, slot, index) }.and_then(|v| v.as_int()) {
        Some(n) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `@a[$i]` for a plain `Num` element of an array the region also stores.
///
/// # Safety
/// As [`live_element`]; `out` points to a writable `f64`.
// Cost: O(v), v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_read_num_live(
    nodes: *const StoreNode,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { live_element(nodes, slot, index) }.and_then(|v| v.as_num()) {
        Some(f) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = f };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}
