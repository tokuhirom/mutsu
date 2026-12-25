//! Loop kernels: integer Unicode property lookups (ADR-18034 D3).
//!
//! `nqp::getuniprop_int($cp, $prop)` and `getuniprop_bool` on two `Int`s are a
//! call of the function the general path uses. A property it does not support
//! bails, and the general path raises.

use super::vm_loop_kernel_emit::Em;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, InstBuilder, Signature, Value as ClValue, types};

/// Which of the two ops `id` is: `getuniprop_bool` when `true`.
// Cost: O(1); O(log n) once, n = nqp ops.
pub(super) fn uniprop_op(id: u16) -> Option<bool> {
    static IDS: std::sync::OnceLock<[Option<u16>; 2]> = std::sync::OnceLock::new();
    let [int, bool_result] = *IDS.get_or_init(|| {
        ["getuniprop_int", "getuniprop_bool"].map(crate::runtime::nqp_op_ids::nqp_op_id)
    });
    if int == Some(id) {
        Some(false)
    } else {
        (bool_result == Some(id)).then_some(true)
    }
}

/// The value, or -1 when the general path would raise.
// Cost: as `uniprop_int_direct`.
extern "C" fn kernel_uniprop(bool_result: i64, cp: i64, prop: i64) -> i64 {
    crate::runtime::nqp_ops_unicode::uniprop_int_direct(bool_result != 0, cp, prop).unwrap_or(-1)
}

impl Em<'_, '_> {
    /// The lookup of property `prop` of `cp`.
    // Cost: O(1) instructions.
    pub(super) fn uniprop(&mut self, bool_result: bool, cp: ClValue, prop: ClValue) -> ClValue {
        let mut sig = Signature::new(self.call_conv);
        sig.params.extend([AbiParam::new(types::I64); 3]);
        sig.returns.push(AbiParam::new(types::I64));
        let sig = self.b.import_signature(sig);
        let f = kernel_uniprop as *const () as usize;
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let which = self.b.ins().iconst(types::I64, i64::from(bool_result));
        let call = self.b.ins().call_indirect(sig, f, &[which, cp, prop]);
        let r = self.b.inst_results(call)[0];
        let ok = self.b.ins().icmp_imm_s(IntCC::NotEqual, r, -1);
        self.guard(ok);
        r
    }
}
