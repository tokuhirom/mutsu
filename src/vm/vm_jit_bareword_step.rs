//! The JIT shim for a bare word (`GetBareWord`): `Dog` in `Dog.new(...)`.
//!
//! A JIT body ran the op through the generic `step` shim: an `exec_one` call,
//! its dispatch prologue and the opcode-group match before the site memo's
//! lookup. This shim takes the memo hit directly
//! (`Interpreter::push_bare_word_memo_hit`, the interpreter arm's own first
//! step), with the same source-line bookkeeping before it and the same
//! writeback drain after it. A miss, the only path that resolves the name and
//! so the only one that can call a routine or fail, runs through `step`
//! unchanged. Same safety contract as every shim in `vm_jit_helpers`.

use super::vm_jit::JIT_STATUS_OK;
use super::*;

/// `extern "C"` shim: the `GetBareWord` op at `op_idx`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(1) on a memo hit, as `Interpreter::push_bare_word_memo_hit`;
// otherwise as `step`.
pub(super) unsafe extern "C" fn bareword_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        let ip = op_idx as usize;
        if let Some(&OpCode::GetBareWord(name_idx, _)) = chunk.ops.get(ip) {
            // As the interpreter arm: a callsite line left pending by an
            // earlier call must not outlive this op.
            vm.sync_source_line(chunk, ip);
            vm.test_pending_callsite_line = None;
            if vm.push_bare_word_memo_hit(chunk, name_idx) {
                vm.apply_pending_rw_writeback(chunk);
                vm.current_code = chunk as *const CompiledCode as usize;
                return JIT_STATUS_OK;
            }
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) }
}
