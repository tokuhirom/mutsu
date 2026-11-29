//! Append-only `Str` slots for loop kernels (ADR-19681, on ADR-19288 D5).
//!
//! `for ^n { $s ~= 'x' }` kept the loop on the interpreter: a kernel carried
//! only `Int`/`Num` slots, so every iteration paid the loop driver, a JIT body
//! re-entry and the fused `~=` opcode's gates (~1,090 instructions against
//! rakupp's few dozen, #19681). A kernel now carries a `Str` slot the region
//! only appends literals to:
//!
//! - **The string stays in its local slot.** The kernel's machine word for it
//!   is the buffer's byte length (`SlotKind::StrLen`), and [`kernel_str_append`]
//!   pushes the literal into the slot's buffer, in place when the slot holds it
//!   alone, as `OpCode::ConcatAssignLocal` does.
//! - **The gates the opcode asks per append are asked once, at entry**
//!   ([`Interpreter::kernel_str_slot_ok`]): they are latches, chunk metadata
//!   and the env binding of the name, and each changes only when code runs; a
//!   kernel runs none.
//! - **A bail undoes the iteration's appends by truncation.** The length word
//!   is snapshotted at each iteration start like any carried word; the entry
//!   truncates the buffer back to it ([`Value::truncate_str_to`]). Only a
//!   literal whose join cannot compose is admitted
//!   ([`str_append_const`]), so the bytes before the join
//!   are untouched and the prefix is exactly the earlier string.

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::*;
use crate::value::StrAppendPlan;
use std::borrow::Cow;

impl Interpreter {
    /// Whether the loop kernel about to run may append in place to the `Str`
    /// in local `slot`: the gates `OpCode::ConcatAssignLocal`'s in-place path
    /// asks per append, for a slot without an env mirror (whose store would
    /// also write the mirror) and that is not an attribute's.
    // Cost: O(1), as `concat_in_place_gates`.
    pub(super) fn kernel_str_slot_ok(&self, code: &CompiledCode, slot: u32) -> bool {
        code.local_attr_key(slot as usize).is_none()
            && matches!(self.concat_in_place_gates(code, slot as usize), Some(None))
    }

    /// Undo the appends a bailed kernel iteration made to the `Str` in local
    /// `slot`, cutting it back to `len` bytes.
    // Cost: O(1) for the slot's own buffer.
    pub(super) fn kernel_str_rollback(&mut self, slot: u32, len: u64) {
        if let Some(v) = self.locals.get_mut(slot as usize) {
            let undone = v.truncate_str_to(len as usize);
            debug_assert!(undone, "kernel Str slot rollback past its buffer");
        }
    }
}

/// `$s ~= "lit"`: push `code`'s constant `index` onto the `Str` in local
/// `slot`, which the kernel knows to be `len` bytes long. Declines with no
/// mutation when the slot no longer holds a `Str` of that length or the
/// constant is not a `Str`.
///
/// # Safety
/// `interp` and `code` are the live interpreter and chunk the kernel entry
/// received, `kernel_str_slot_ok` answered true for this slot at this entry,
/// and no other borrow of the interpreter is live during the call.
// Cost: amortized O(m), m = the constant's bytes.
pub(super) unsafe extern "C" fn kernel_str_append(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    slot: u32,
    index: i64,
    len: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, code) = unsafe { (&mut *interp, &*code) };
    let Some(ValueView::Str(suffix)) = code.constants.get(index as usize).map(Value::view) else {
        return KERNEL_ELEM_DECLINE;
    };
    let Some(v) = vm.locals.get_mut(slot as usize) else {
        return KERNEL_ELEM_DECLINE;
    };
    if !matches!(v.view(), ValueView::Str(s) if s.len() as i64 == len) {
        return KERNEL_ELEM_DECLINE;
    }
    // Admitted literals append unchanged (`str_append_const`), which is the
    // plan `StrAppendPlan::for_suffix` gives them; built directly, the
    // per-append classification is skipped.
    let plan = StrAppendPlan::Direct(Cow::Borrowed(&suffix));
    if !v.try_append_str_nfc_in_place(&plan) {
        let lhs = std::mem::replace(v, Value::NIL);
        *v = lhs.str_appended_nfc(&plan);
    }
    KERNEL_ELEM_OK
}

/// The byte length of constant `idx` when it is a `Str` that a kernel may
/// append to an append-only `Str` slot: one whose append is a plain push
/// ([`StrAppendPlan::Direct`] with the text unchanged), so the join cannot
/// compose and truncating to the earlier length undoes it exactly.
///
/// [`StrAppendPlan::Direct`]: crate::value::StrAppendPlan::Direct
// Cost: O(m), m = the constant's length; once per kernel compile.
pub(super) fn str_append_const(code: &CompiledCode, idx: u32) -> Option<usize> {
    let ValueView::Str(s) = code.constants.get(idx as usize)?.view() else {
        return None;
    };
    let text: &str = &s;
    match crate::value::StrAppendPlan::for_suffix(text) {
        crate::value::StrAppendPlan::Direct(std::borrow::Cow::Borrowed(_)) => Some(text.len()),
        _ => None,
    }
}

/// The typing of `ConcatAssignLocal(slot, _)` with `rhs` on the stack:
/// admitted (`Some`) when `slot` is an append-only `Str` slot of the region
/// (`SlotKind::StrLen`; a loop variable never is one) and `rhs` is a literal
/// [`str_append_const`] admits.
// Cost: O(log s + m), s = slots the region touches, m = the literal's length.
pub(super) fn append_typed(
    code: &CompiledCode,
    slot_kind: &std::collections::BTreeMap<u32, crate::opcode::kernel_slot::SlotKind>,
    slot: u32,
    rhs: super::vm_loop_kernel_types::K,
) -> Option<()> {
    let super::vm_loop_kernel_types::K::StrConst(c) = rhs else {
        return None;
    };
    (slot_kind.get(&slot) == Some(&crate::opcode::kernel_slot::SlotKind::StrLen)
        && str_append_const(code, c).is_some())
    .then_some(())
}
