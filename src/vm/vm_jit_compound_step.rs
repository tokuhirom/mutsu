//! The JIT shims for the ops that run a whole range of their own: a loop, a
//! `given`, a `do` block or the right side of a `~~` (#23855), and `BlockLocalScope` (`vm_jit_block_local_step`).
//!
//! Such an op is not straight-line: its interpreter arm runs the body itself
//! and leaves `ip` at the statement's end. Unlisted in the JIT's support scan,
//! one loop kept the whole routine around it interpreted, however hot the
//! routine was (`Text::CSV`'s `parse`: 1,300 ops around one C-style loop). The
//! shim runs the op through its own arm and reports [`JIT_STATUS_SKIP`]; the
//! generated code continues at the statement's end, which the support scan
//! registers as a branch target. The body's ops stay unreachable in this
//! code: the arm runs the body as before, natively once that range is hot.
//!
//! The scan also requires every op inside the statement to be one the JIT
//! accepts, so what can leave the body (an error, `last`, `return`) is what
//! can leave any other shim, and is parked the same way.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_OK, JIT_STATUS_SKIP};
use super::*;

/// Where execution continues after the statement `op` runs; `None` for an op
/// that is no such statement.
// Cost: O(1).
pub(super) fn compound_end(op: &OpCode) -> Option<usize> {
    match op {
        OpCode::WhileLoop { body_end, .. }
        | OpCode::CStyleLoop { body_end, .. }
        | OpCode::RepeatLoop { body_end, .. }
        | OpCode::Given { body_end, .. } => Some(*body_end as usize),
        OpCode::ForLoop(spec) => Some(spec.body_end as usize),
        OpCode::DoBlockExpr { body_end, .. } => Some(*body_end as usize),
        // The arm runs the right side itself, with `$_` set to the left one.
        OpCode::SmartMatchExpr { rhs_end, .. } => Some(*rhs_end as usize),
        _ => None,
    }
}

/// Whether `op` runs a statement body that a matching `when` ends.
// Cost: O(1).
pub(super) fn is_loop_or_given(op: &OpCode) -> bool {
    !matches!(
        op,
        OpCode::SmartMatchExpr { .. } | OpCode::DoBlockExpr { .. }
    ) && compound_end(op).is_some()
}

/// The shim of `op` and where the generated code continues after it.
// Cost: O(1).
pub(super) fn compound_shim(op: &OpCode) -> Option<(usize, usize)> {
    match op {
        OpCode::BlockLocalScope { body_end, .. } => Some((
            *body_end as usize,
            super::vm_jit_block_local_step::block_local_scope_step as *const () as usize,
        )),
        _ => compound_end(op).map(|end| (end, compound_step as *const () as usize)),
    }
}

/// `extern "C"` shim: the loop or `given` at `op_idx`. [`JIT_STATUS_SKIP`]
/// when it ran to its end; an error, halt or parked-error status otherwise.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: as the op's interpreter arm.
unsafe extern "C" fn compound_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, chunk, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    super::vm_jit_helpers::panic_boundary(|| {
        let mut ip = op_idx as usize;
        let end = compound_end(&chunk.ops[ip]);
        let polls = crate::vm::vm_poll::DispatchPolls::enter(chunk);
        let r = vm.exec_one_single(chunk, &mut ip, fns, polls);
        vm.current_code = std::ptr::from_ref(chunk) as usize;
        match r {
            Ok(()) if vm.control.is_halted() => JIT_STATUS_HALT,
            Ok(()) if Some(ip) == end => JIT_STATUS_SKIP,
            // The arm always ends at the statement's end; anything else would
            // make the generated code continue at the wrong op.
            Ok(()) => super::vm_jit_helpers::park_err(
                vm,
                RuntimeError::new("internal: a compound statement did not end at its end"),
            ),
            Err(e) => super::vm_jit_helpers::park_err(vm, e),
        }
    })
}

/// `extern "C"` shim of a `LexImportInfix`: [`JIT_STATUS_SKIP`] when it ran the
/// `InfixFunc` after it (the generated code continues at `op_idx + 2`),
/// [`JIT_STATUS_OK`] when that op runs as itself.
///
/// # Safety
/// As [`compound_step`].
// Cost: as the op's interpreter arm.
pub(super) unsafe extern "C" fn lex_import_infix_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, chunk, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    super::vm_jit_helpers::panic_boundary(|| {
        let mut ip = op_idx as usize;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(chunk);
        let r = vm.exec_one_single(chunk, &mut ip, fns, polls);
        vm.current_code = std::ptr::from_ref(chunk) as usize;
        match r {
            Ok(()) if vm.control.is_halted() => JIT_STATUS_HALT,
            Ok(()) if ip == op_idx as usize + 2 => JIT_STATUS_SKIP,
            Ok(()) => JIT_STATUS_OK,
            Err(e) => super::vm_jit_helpers::park_err(vm, e),
        }
    })
}
