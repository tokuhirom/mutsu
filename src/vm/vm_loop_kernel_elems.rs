//! `@a.elems` in a loop kernel (#14633): on an array the region only reads,
//! the kernel answers the call from the element view the entry resolved for
//! it (`vm_loop_kernel_emit_elem::elems_len`), one load per iteration.

use super::*;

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

impl Interpreter {
    /// Whether the `@a.elems` call whose `GetLocal` is at `ip` is answered by
    /// the built-in row with the array's current length: the borrowed
    /// built-in site call (`vm_builtin_site_call`, which refuses a wrapped,
    /// augmented, `find_method`-intercepted or composed receiver) is run once
    /// here and its answer compared with the element view's length. A kernel
    /// runs no user code and never resizes an array it reads, so the answer
    /// holds for the whole run.
    // Cost: O(1) plus the row (`elems` is O(1) on a reified array).
    pub(super) fn elems_site_is_builtin(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let Some(slot) = elems_call(code, ip) else {
            return false;
        };
        let Some(view) = super::vm_kernel_elem::kernel_elem_view(self, slot) else {
            return false;
        };
        let depth = self.stack.len();
        if self.builtin_site_call(code, ip, slot).is_none() {
            return false;
        }
        let answer = self.stack.pop();
        debug_assert_eq!(self.stack.len(), depth);
        matches!(answer.as_ref().map(Value::view), Some(ValueView::Int(n)) if usize::try_from(n) == Ok(view.len))
    }
}
