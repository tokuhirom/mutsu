//! `OpCode::ProtectRegion`: `RECV.protect: { BODY }` with the block's code in
//! place (ADR-15530), and its JIT shim.

#[cfg(feature = "jit")]
use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_SKIP};
use super::*;

impl Interpreter {
    /// Run the region at `*ip` and leave `*ip` where execution goes on: `end`
    /// after the body ran under the lock, `body_end` (the ordinary call) when
    /// the receiver is no plain lock.
    ///
    /// Every way out of the body (`return`, `next`, an exception, ...) is an
    /// `Err` of `run_range`, so none of them passes the release by.
    // Cost: O(1) plus the wait for the lock and the body.
    pub(super) fn exec_protect_region_op(
        &mut self,
        code: &CompiledCode,
        (body_end, end, keep_receiver): (u32, u32, bool),
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let Some(receiver) = self.stack.pop() else {
            return Err(RuntimeError::new(
                "internal: ProtectRegion without a receiver",
            ));
        };
        let lock = crate::runtime::native_methods::plain_lock(&receiver)
            .filter(|_| !self.native_lever_a_user_override_sym(&receiver, crate::sym!("protect")));
        let Some((lock, wait)) = lock else {
            if keep_receiver {
                self.stack.push(receiver);
            }
            *ip = body_end as usize;
            return Ok(());
        };
        let body = *ip + 1;
        self.with_lock_held(&lock, wait, |interp| {
            interp.run_range(code, body, body_end as usize, compiled_fns)
        })?;
        *ip = end as usize;
        Ok(())
    }
}

/// `extern "C"` shim: the `ProtectRegion` op at `op_idx`. [`JIT_STATUS_SKIP`]
/// when the body ran (continue at `end`), 0 when the ordinary call follows
/// (continue at `body_end`); an error, halt or parked-error status otherwise.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: as `Interpreter::exec_protect_region_op`.
#[cfg(feature = "jit")]
pub(super) unsafe extern "C" fn protect_region_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, chunk, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    let mut ip = op_idx as usize;
    let Some(&OpCode::ProtectRegion {
        body_end,
        end,
        keep_receiver,
    }) = chunk.ops.get(ip)
    else {
        return super::vm_jit_helpers::park_err(
            vm,
            RuntimeError::new("internal: ProtectRegion shim called on another opcode"),
        );
    };
    super::vm_jit_helpers::panic_boundary(|| {
        vm.sync_source_line(chunk, ip);
        let region = (body_end, end, keep_receiver);
        let r = vm.exec_protect_region_op(chunk, region, &mut ip, fns);
        vm.current_code = chunk as *const CompiledCode as usize;
        match r {
            Ok(()) if vm.control.is_halted() => JIT_STATUS_HALT,
            Ok(()) if ip == end as usize => JIT_STATUS_SKIP,
            Ok(()) => 0,
            Err(e) => super::vm_jit_helpers::park_err(vm, e),
        }
    })
}
