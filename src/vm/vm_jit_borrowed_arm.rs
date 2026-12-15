//! A borrowed method call (ADR-19599 D1, `vm_borrowed_call`) whose call site
//! has a JIT site arm (ADR-19537, `vm_jit_site_arm`) takes the arm's direct
//! path on the borrowed operands (#8880).
//!
//! The two mechanisms grew separately. The borrowed call saves the operand
//! clones and drops, but finds its answer through the site table: a hash
//! probe on `(chunk, ip, class)`, a clone of the entry's action, the
//! process-wide gates, the plan's currency and the kernel lane's per-call
//! checks. The arm's direct path answers the same entry from a snapshot taken
//! at JIT compile time and folds the process-wide gates into the spec gate
//! epoch, but runs on the operand stack, so the receiver is cloned onto it
//! and dropped again. A `$t = $o.m()` in a JIT-compiled loop took the
//! borrowed call and paid the site-table half on every iteration.
//!
//! # Why this answers what either path would
//!
//! It runs only where both would have run the same kernel on the same
//! values:
//!
//! * the operands pass the borrowed call's own conditions (every slot reads
//!   as a plain clone, no slot repeats), so lending them is what
//!   `borrowed_call` does and the kernel sees the values the `GetLocal`s
//!   would have pushed;
//! * the entry passes the arm's direct guard ([`Interpreter::direct_arm_entry`]):
//!   the receiver's class, the static admission, the spec gate epoch, this
//!   interpreter's flags and both registry generations;
//! * the kernel runs through [`Interpreter::direct_arm_value`], the direct
//!   path's own per-call checks and folded kernel.
//!
//! Its exit is the borrowed call's after a kernel answer: the value (a plain
//! `Int`/`Num`/`Str`, which HLL-izing leaves alone) is pushed and the kernel
//! exit bookkeeping runs once the operands are back. Anything that does not
//! apply leaves every slot untouched and falls back to the borrowed call,
//! then to the `GetLocal` itself.

use super::vm_jit::{JIT_STATUS_ERR, JIT_STATUS_OK, JIT_STATUS_SKIP};
use super::vm_jit_site_arm::JitSiteArm;
use super::*;
use crate::opcode::MAX_BORROWED_OPERANDS;

impl Interpreter {
    /// The borrowed call starting at the `GetLocal` at `code.ops[ip]`,
    /// answered by `arm`'s direct path. `Some(next)`: the value is on the
    /// stack and execution continues at `next`, past the `CallMethodMut`.
    /// `None`: nothing changed.
    // Cost: O(c + a) plus the kernel, c = arm classes, a = operands.
    fn try_borrowed_direct_arm(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arm: &JitSiteArm,
    ) -> Option<usize> {
        let shape = code.borrow_call_site(ip)?;
        if shape.method != arm.method || shape.arity() != arm.arity {
            return None;
        }
        let slots = shape.slots();
        let class = self.locals.get(slots[0] as usize)?.plain_instance_class()?;
        let site = self.direct_arm_entry(arm, class)?;
        for (k, &slot) in slots.iter().enumerate() {
            if slots[..k].contains(&slot) || !self.get_local_reads_plain_clone(code, slot as usize)
            {
                return None;
            }
        }
        let mut operands: [Value; MAX_BORROWED_OPERANDS] = std::array::from_fn(|_| Value::NIL);
        for (operand, &slot) in operands.iter_mut().zip(slots) {
            std::mem::swap(operand, &mut self.locals[slot as usize]);
        }
        let answer = self.direct_arm_value(site, &operands[..slots.len()]);
        for (operand, &slot) in operands.iter_mut().zip(slots) {
            debug_assert!(
                self.locals[slot as usize].is_nil(),
                "a direct arm wrote operand slot {slot} while it was lent out"
            );
            std::mem::swap(&mut self.locals[slot as usize], operand);
        }
        // Every element is `Nil` again, as in `borrowed_call`.
        std::mem::forget(operands);
        let value = answer?;
        let call_ip = shape.call_ip as usize;
        // As a site-cache hit does: no armed site outlives this call.
        self.caches.method_site_ic_site = None;
        self.sync_source_line(code, call_ip);
        self.stack.push(value);
        self.method_site_ic_kernel_exit(code);
        Some(call_ip + 1)
    }
}

/// `OpCode::GetLocal` at `op_idx`, the receiver read of a borrowable call
/// shape whose `CallMethodMut` has the site arm `arm`: [`JIT_STATUS_SKIP`]
/// when the call ran here (the arm's direct path, else the borrowed call),
/// otherwise the `GetLocal` itself, as
/// `vm_jit_helpers::get_local_or_borrowed_call`.
///
/// # Safety
/// The generated code passes the live interpreter, the chunk it compiled and
/// the address of an arm `jit_site_arms` leaked for this chunk.
pub(super) unsafe extern "C" fn get_local_or_borrowed_arm(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    arm: *const JitSiteArm,
) -> u32 {
    // SAFETY: see the function's safety contract; an arm is never freed or
    // written after it was built.
    let (interp, code, arm) = unsafe { (&mut *interp, &*code, &*arm) };
    super::vm_jit_helpers::panic_boundary(|| {
        let ip = op_idx as usize;
        let Some(&OpCode::GetLocal(idx)) = code.ops.get(ip) else {
            return JIT_STATUS_ERR;
        };
        if interp
            .locals
            .frame_slot(idx as usize)
            .is_some_and(Value::is_instance_value)
            && (interp.try_borrowed_direct_arm(code, ip, arm).is_some()
                || interp.borrowed_call(code, ip).is_some())
        {
            return JIT_STATUS_SKIP;
        }
        match interp.exec_get_local_op(code, idx) {
            Ok(()) => JIT_STATUS_OK,
            Err(e) => super::vm_jit_helpers::park_err(interp, e),
        }
    })
}
