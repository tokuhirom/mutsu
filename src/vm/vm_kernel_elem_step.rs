//! `@a[$i]++` and kin for loop kernels: the lean step's checks
//! (`vm_array_incdec_lean`) on the node the entry resolved.

use super::vm_array_incdec_lean::stepped;
use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_kernel_elem_store::StoreTable;
use super::vm_loop_kernel_undo::UndoLog;
use super::*;
use crate::value::ArrayData;

/// Step the element at `index` of the slot's array by one, up when `up` is
/// not 0, and log what it held. Anything but an `Int` whose step the array
/// takes declines, with nothing written.
///
/// # Safety
/// `table` and `undo` point to the run's store table and log, two fields of
/// the context the entry's frame owns; no other reference to them is live.
// Cost: O(v) amortized, v <= ELEM_VIEWS = entries scanned.
pub(super) unsafe extern "C" fn kernel_elem_step_int(
    table: *mut StoreTable,
    undo: *mut UndoLog,
    slot: u32,
    index: i64,
    up: i64,
) -> u32 {
    let Ok(at) = usize::try_from(index) else {
        return KERNEL_ELEM_DECLINE;
    };
    // SAFETY: per this function's contract.
    let (table, undo) = unsafe { (&mut *table, &mut *undo) };
    if !undo.has_room() {
        return KERNEL_ELEM_DECLINE;
    }
    let held = table.with(slot, |held| {
        let old = held.items.as_slice().get(at).and_then(Value::as_int)?;
        let new = Value::int(stepped(old, up != 0)?);
        if !held.takes(&new) {
            return None;
        }
        // SAFETY: as in `StoreTable`'s element store: no borrow into the
        // node's contents is live, and the table's guard excludes every other
        // thread.
        let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(&held.items) };
        data.store_element(at, new);
        Some(old)
    });
    let Some(old) = held.flatten() else {
        return KERNEL_ELEM_DECLINE;
    };
    undo.stepped(slot, at, old);
    KERNEL_ELEM_OK
}

impl StoreTable {
    /// Put back the `Int` a bailed iteration's step found at `at`. A guard
    /// that declines leaves the array: it is out of the loop's reach then.
    // Cost: O(1).
    pub(super) fn restore(&mut self, key: u32, at: usize, old: i64) {
        self.with(key, |held| {
            if at < held.items.len() {
                // SAFETY: as in `kernel_elem_step_int`.
                let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(&held.items) };
                data.store_element(at, Value::int(old));
            }
        });
    }
}
