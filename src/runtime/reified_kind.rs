//! Which type a bound list storage is (ADR-12700 §3.2).
//!
//! `nqp::bindattr($list, List, '$!reified', $storage)` moves `$storage`'s
//! elements into the list's own node (ADR-12666 §9). Rakudo's slot then holds
//! `$storage` itself, so a later `getattr` answers its type: a raw `VMArray`
//! for an `nqp::list`, an `IterationBuffer` for a buffer. The node records
//! that type, whatever wraps it.

use super::*;
use crate::value::ReifiedKind;

impl Interpreter {
    /// The storage type a `$!reified` bind of `storage` leaves on the node:
    /// `VmArray` for a raw `VMArray`, `IterationBuffer` for an
    /// `IterationBuffer` (its view, or an instance of the class itself), and
    /// `None` for anything else, which leaves the node's type as it was.
    // Cost: O(1).
    pub(crate) fn bound_storage_reified_kind(storage: &Value) -> Option<ReifiedKind> {
        if storage.is_vm_array() {
            return Some(ReifiedKind::VmArray);
        }
        if storage.is_iteration_buffer_view() {
            return Some(ReifiedKind::IterationBuffer);
        }
        match storage.view() {
            ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("IterationBuffer") =>
            {
                Some(ReifiedKind::IterationBuffer)
            }
            _ => None,
        }
    }
}
