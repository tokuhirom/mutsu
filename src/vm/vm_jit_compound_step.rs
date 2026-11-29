//! The JIT shim for a compound op that owns a body region (`given`/`with`,
//! a `do` block): the op runs whole through one interpreter dispatch, and the
//! native code then continues at the op's static resume index.
//!
//! Without it one such op anywhere in a chunk rejected the whole chunk, so a
//! routine whose body is a single `with obj { ... }` (JSON::Fast's `jsonify`)
//! never ran natively at all. The body region itself is not part of the
//! native code around the op: the op runs it, through `run_range`, which makes
//! a hot body a JIT range of its own.
//!
//! Admitted are only ops whose `exec_one` arm, on `Ok`, always leaves `ip` at
//! one fixed index named by the op ([`compound_resume`]); every other exit is
//! an `Err` (a control signal, an exception, a suspended lazy pull), which the
//! native code returns exactly as it returns any other shim's error. The shim
//! checks that contract and panics on a violation rather than resume at the
//! wrong op. Same safety contract as every shim in `vm_jit_helpers`.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_OK};
use super::*;

/// The op index a supported compound op continues at after an `Ok` run, or
/// `None` when the JIT cannot run `op` as a compound step.
///
/// - `Given`: `exec_given_op` sets `ip = body_end` on every `Ok` path (normal
///   end, `succeed`).
/// - `DoBlockExpr`: `exec_do_block_expr_op` sets `ip = body_end` unless a lazy
///   gather pull suspended inside the body, which returns `Err`.
// Cost: O(1).
pub(super) fn compound_resume(op: &OpCode) -> Option<usize> {
    match op {
        OpCode::Given { body_end, .. } | OpCode::DoBlockExpr { body_end, .. } => {
            Some(*body_end as usize)
        }
        _ => None,
    }
}

/// `extern "C"` shim: the compound op at `op_idx`, body included.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(1) plus the op's body.
pub(super) unsafe extern "C" fn compound_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    super::vm_jit_helpers::panic_boundary(|| {
        let start = op_idx as usize;
        let mut ip = start;
        let r = interp.exec_one(
            code,
            &mut ip,
            fns,
            crate::vm::vm_poll::DispatchPolls::enter(code),
        );
        interp.current_code = code as *const CompiledCode as usize;
        match r {
            Ok(()) => {
                // The emitted code jumps to this index unconditionally; a
                // different one would silently run the wrong ops.
                assert_eq!(
                    Some(ip),
                    code.ops.get(start).and_then(compound_resume),
                    "compound JIT step resumed off its static index"
                );
                if interp.is_halted() {
                    JIT_STATUS_HALT
                } else {
                    JIT_STATUS_OK
                }
            }
            Err(e) => super::vm_jit_helpers::park_err(interp, e),
        }
    })
}
