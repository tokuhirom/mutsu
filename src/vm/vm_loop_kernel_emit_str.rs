//! Loop kernels: lowering of the appends to an append-only `Str` slot
//! (`SlotKind::StrLen`, ADR-19681; non-literal operands #19751).
//!
//! Every append is a call of a `vm_kernel_str` helper that checks the slot
//! still holds a `Str` of the length the kernel's word says, appends, and
//! declines with nothing appended otherwise; a decline bails the iteration,
//! whose appends the entry then truncates off before the generic rerun.

use super::vm_kernel_str::{kernel_str_append_int, kernel_str_append_slot};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, MemFlagsData, Value as ClValue, types};

/// `"k$i"` (`n` = 2) or `"<$i>"` (`n` = 3): the `Int` between `Str`
/// constants, kept as the `Int`'s value with the constants in its kind
/// (`K::IntKey`, `K::IntWrap`), as the typing pass admitted.
pub(super) fn interpolation(stack: &mut Vec<(ClValue, K)>, n: u32) -> Option<(ClValue, K)> {
    let suffix = if n == 3 {
        let (_, K::StrConst(b)) = stack.pop()? else {
            return None;
        };
        Some(b)
    } else {
        None
    };
    let (v, _) = stack.pop()?;
    let (_, K::StrConst(a)) = stack.pop()? else {
        return None;
    };
    Some(match suffix {
        Some(b) => (v, K::IntWrap(a, b)),
        None => (v, K::IntKey(a)),
    })
}

impl Em<'_, '_> {
    /// Whether local `slot` is an append-only `Str` slot of this kernel.
    pub(super) fn is_str_slot(&self, slot: u32) -> bool {
        matches!(self.vars.get(&slot), Some((_, SlotKind::StrLen)))
    }

    /// A read of the append-only `Str` slot `slot`: only the source of
    /// another slot's append consumes it (`K::StrSlot`), as its slot index.
    pub(super) fn str_slot_read(&mut self, slot: u32) -> (ClValue, K) {
        let v = self.b.ins().iconst(types::I64, i64::from(slot));
        (v, K::StrSlot(slot))
    }

    /// `ConcatAssignLocal(slot, _)` with the operand `v` of kind `k` popped:
    /// a literal, an `Int`, an interpolation of literals around an `Int`
    /// (appended piece by piece), or another `Str` slot's text, as
    /// `vm_kernel_str::append_typed` admitted.
    pub(super) fn str_concat_assign(&mut self, slot: u32, v: ClValue, k: K) -> Option<()> {
        let int_f = kernel_str_append_int as *const () as usize;
        match k {
            K::StrConst(c) => self.str_append(slot, c),
            K::Int => self.str_push_call(slot, int_f, v),
            K::IntKey(c) => {
                self.str_append(slot, c)?;
                self.str_push_call(slot, int_f, v)
            }
            K::IntWrap(a, b) => {
                self.str_append(slot, a)?;
                self.str_push_call(slot, int_f, v)?;
                self.str_append(slot, b)
            }
            K::StrSlot(_) => {
                let f = kernel_str_append_slot as *const () as usize;
                self.str_push_call(slot, f, v)
            }
            _ => None,
        }
    }

    /// `$s ~= "lit"` on the append-only `Str` slot `slot` (`SlotKind::StrLen`,
    /// whose variable is the buffer's byte length): the helper pushes constant
    /// `c` (packed into the immediate when short) after checking the buffer is still that long, and the length moves
    /// by the literal's bytes. A decline bails before anything is appended.
    pub(super) fn str_append(&mut self, slot: u32, c: u32) -> Option<()> {
        let (added, f, imm) = super::vm_kernel_str::str_append_call(self.code, c)?;
        let (var, _) = *self.vars.get(&slot)?;
        let len = self.b.use_var(var);
        let imm = self.b.ins().iconst(types::I64, imm);
        // The helpers take the loop context in place of the code pointer:
        // they read the code from it and keep the run's held buffer in it
        // (ADR-19681 D6).
        let mf = MemFlagsData::trusted();
        let interp = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.interp_offset);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call = self.b.ins().call_indirect(
            self.elem.store_int,
            f,
            &[interp, self.ctxp, slot_v, imm, len],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        let len = self.b.ins().iadd_imm_s(len, added as i64);
        self.b.def_var(var, len);
        Some(())
    }

    /// `$s ~= $i` (`operand` the `Int`) or `$s ~= $sep` (`operand` the
    /// source slot) on the append-only `Str` slot `slot`: helper `f` appends
    /// and answers the buffer's new byte length, which becomes the slot's
    /// word; `-1` (a decline) bails before anything is appended (#19751).
    pub(super) fn str_push_call(&mut self, slot: u32, f: usize, operand: ClValue) -> Option<()> {
        let (var, _) = *self.vars.get(&slot)?;
        let len = self.b.use_var(var);
        let mf = MemFlagsData::trusted();
        let interp = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.interp_offset);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call = self.b.ins().call_indirect(
            self.elem.str_push,
            f,
            &[interp, self.ctxp, slot_v, operand, len],
        );
        let new_len = self.b.inst_results(call)[0];
        let ok = self
            .b
            .ins()
            .icmp_imm_s(IntCC::SignedGreaterThanOrEqual, new_len, 0);
        self.guard(ok);
        self.b.def_var(var, new_len);
        Some(())
    }
}
