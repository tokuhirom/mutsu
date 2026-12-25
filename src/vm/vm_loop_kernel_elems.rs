//! `@a.elems` in a loop kernel (#14633): on an array the region only reads,
//! the kernel answers the call from the element view the entry resolved for
//! it (`vm_loop_kernel_emit_elem::elems_len`), one load per iteration.

use super::vm_loop_kernel_types::{ElemRead, ElemShape, LoopShape};
use super::vm_loop_kernel_typing::Typed;
use super::*;
use crate::opcode::kernel_slot::SlotKind;

/// The array slot of an `@a.elems` call whose `GetLocal` is at `code.ops[ip]`:
/// `GetLocal(s); CallMethodMut { "elems", arity 0, target_slot: Some(s) }`
/// with no modifier, quoting, arguments or named spec. The kernel answers
/// it from the run's element view of `s` (#14633); the entry checks that the
/// built-in row answers the same length (`elems_site_is_builtin`).
// Cost: O(1).
pub(super) fn elems_call(code: &CompiledCode, ip: usize) -> Option<u32> {
    let OpCode::GetLocal(s) = code.ops.get(ip)? else {
        return None;
    };
    let OpCode::CallMethodMut {
        name_idx,
        arity: 0,
        target_slot: Some(t),
        modifier_idx: None,
        quoted: false,
        arg_sources_idx: None,
        named_spec_idx: None,
        ..
    } = code.ops.get(ip + 1)?
    else {
        return None;
    };
    if t != s {
        return None;
    }
    match code.constants.get(*name_idx as usize).map(|v| v.view()) {
        Some(ValueView::Str(n)) if &**n == "elems" => Some(*s),
        _ => None,
    }
}

/// Whether the region's array accesses are its only helper calls that could
/// take a container guard or run code (`LoopKernelInfo::quiet`): machine
/// numbers, arrays, and captured scalars, which are read from their cell's
/// published word and decline under a guard otherwise
/// (`vm_kernel_upvalue`).
// Cost: O(n), n = ops in the region.
pub(super) fn region_is_quiet(
    code: &CompiledCode,
    shape: &LoopShape,
    carried: &[(u32, SlotKind)],
    elem_reads: &[ElemRead],
    elem_stores: &[(u32, bool)],
    typed: &Typed,
) -> bool {
    let number = |k: &SlotKind| matches!(k, SlotKind::Int | SlotKind::Num | SlotKind::Rat);
    typed.calls.is_empty()
        && typed.objs.is_empty()
        && !typed.upvalue_index_reads
        && !typed.str_keys
        && carried.iter().all(|c| number(&c.1))
        && typed.slot_kind.values().all(number)
        && elem_reads
            .iter()
            .all(|r| matches!(r.1, ElemShape::Array | ElemShape::Live))
        && elem_stores.iter().all(|s| !s.1)
        && shape.segments().iter().all(|&(start, end, _)| {
            (start..end).all(|ip| super::vm_loop_kernel_bind::bind_site(code, ip).is_none())
        })
}

impl Interpreter {
    /// Whether the `@a.elems` call whose `GetLocal` is at `ip` is answered by
    /// the built-in row with the array's current length: the borrowed
    /// built-in site call (`vm_builtin_site_call`, which refuses a wrapped,
    /// augmented, `find_method`-intercepted or composed receiver) is run once
    /// here and its answer compared with the array's length. A kernel
    /// runs no user code and never resizes an array it reads, so the answer
    /// holds for the whole run.
    // Cost: O(1) plus the row (`elems` is O(1) on a reified array).
    pub(super) fn elems_site_is_builtin(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let Some(slot) = elems_call(code, ip) else {
            return false;
        };
        let Some(len) =
            super::vm_kernel_elem::with_plain_array_node(self, slot, |items| Some(items.len()))
        else {
            return false;
        };
        let depth = self.stack.len();
        if self.builtin_site_call(code, ip, slot).is_none() {
            return false;
        }
        let answer = self.stack.pop();
        debug_assert_eq!(self.stack.len(), depth);
        matches!(answer.as_ref().map(Value::view), Some(ValueView::Int(n)) if usize::try_from(n) == Ok(len))
    }
}
