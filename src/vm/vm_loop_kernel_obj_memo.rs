//! Loop kernels: an attribute read of a carried object is made once.
//!
//! `$p.distance-to($q)` in a loop that never changes `$p` read `$p`'s
//! attributes through [`super::vm_loop_kernel_obj::loop_obj_read`] on every
//! iteration, which was nearly the whole run of `benchmarks/method-call.raku`.
//! When nothing in the region can store into an attribute, the kernel keeps
//! each value it read in a register.
//!
//! What another thread stores must still be seen, and the registry
//! generations the read checks must still be checked, so every poll forgets
//! the values: the next read asks the helper again. A run that never polls
//! again ends.

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_k::K;
use super::vm_loop_kernel_types::LoopShape;
use super::vm_loop_kernel_typing::Typed;
use super::vm_loop_kernel_val::{op_calls, op_stores_element};
use crate::opcode::kernel_slot::InlineOp;
use crate::opcode::{CompiledCode, OpCode};
use cranelift_codegen::ir::{InstBuilder, Value as ClValue, types};
use cranelift_frontend::{FunctionBuilder, Variable};
use std::collections::BTreeMap;

/// The register of one attribute read, and whether it holds the value.
#[derive(Debug, Clone, Copy)]
pub(super) struct ReadMemo {
    known: Variable,
    value: Variable,
}

/// The memos of a region, by carried slot and layout slot.
pub(super) type ReadMemos = BTreeMap<(u32, u32), ReadMemo>;

/// The attribute reads of `typed`'s inlined calls that may be kept, each
/// with its variables, unknown at the start. Empty when the region can store
/// into an attribute: an attribute write or an element store (an attribute
/// may be bound to an element's container), a `:=`, an nqp op, or a call that
/// is not one of the resolved programs, all of which only compute.
// Cost: O(i * p), i = region ops, p = resolved programs (compile time).
pub(super) fn read_memos(
    b: &mut FunctionBuilder<'_>,
    code: &CompiledCode,
    shape: &LoopShape,
    typed: &Typed,
) -> ReadMemos {
    let mut out = ReadMemos::new();
    let objs = &typed.objs;
    if objs.inlines.is_empty()
        || !objs.writes.is_empty()
        || !objs.nqp_virts.is_empty()
        || !typed.hash.writes.is_empty()
    {
        return out;
    }
    let resolved = |ip: usize| {
        objs.inlines.iter().any(|o| o.call_ip as usize == ip)
            || objs.virts.iter().any(|v| v.call_ip as usize == ip)
            || objs.calls.iter().any(|c| c.call_ip as usize == ip)
    };
    for (start, end, _) in shape.segments() {
        for i in start..end {
            let op = &code.ops[i];
            if op_calls(op) && !resolved(i)
                || op_stores_element(op)
                || matches!(op, OpCode::NqpAttrC(_) | OpCode::NqpOp { .. })
                || super::vm_loop_kernel_bind::bind_site(code, i).is_some()
            {
                return out;
            }
        }
    }
    for op in objs.inlines.iter().flat_map(|o| o.ops.iter()) {
        let InlineOp::Read {
            slot, attr, num, ..
        } = *op
        else {
            continue;
        };
        if objs.virt_of(slot).is_some() || out.contains_key(&(slot, attr)) {
            continue;
        }
        let known = b.declare_var(types::I64);
        let zero = b.ins().iconst(types::I64, 0);
        b.def_var(known, zero);
        let value = b.declare_var(if num { types::F64 } else { types::I64 });
        let start = if num {
            b.ins().f64const(0.0)
        } else {
            b.ins().iconst(types::I64, 0)
        };
        b.def_var(value, start);
        out.insert((slot, attr), ReadMemo { known, value });
    }
    out
}

impl Em<'_, '_> {
    /// The kept value of layout slot `attr` of the object in local `slot`,
    /// which `read` finds when it is not known yet.
    // Cost: O(1) instructions besides `read`'s.
    pub(super) fn memoized_read(
        &mut self,
        (slot, attr): (u32, u32),
        read: impl FnOnce(&mut Self) -> (ClValue, K),
    ) -> (ClValue, K) {
        let Some(memo) = self.read_memos.get(&(slot, attr)).copied() else {
            return read(self);
        };
        let (ask, after) = (self.b.create_block(), self.b.create_block());
        let known = self.b.use_var(memo.known);
        self.b.ins().brif(known, after, &[], ask, &[]);
        self.b.switch_to_block(ask);
        let (value, k) = read(self);
        self.b.def_var(memo.value, value);
        let one = self.b.ins().iconst(types::I64, 1);
        self.b.def_var(memo.known, one);
        self.b.ins().jump(after, &[]);
        self.b.switch_to_block(after);
        (self.b.use_var(memo.value), k)
    }

    /// Other code may have run: no kept value is known any more.
    // Cost: O(r) instructions, r = kept reads.
    pub(super) fn forget_reads(&mut self) {
        let known: Vec<Variable> = self.read_memos.values().map(|m| m.known).collect();
        for var in known {
            let zero = self.b.ins().iconst(types::I64, 0);
            self.b.def_var(var, zero);
        }
    }
}
