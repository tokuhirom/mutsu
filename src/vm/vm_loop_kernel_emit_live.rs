//! Loop kernels: reads of an array the region also stores (`ElemSlot::live`,
//! `@a[$i] = @a[$i] + 1`). Such an array has no element view, since a store
//! may grow it; each read asks the stored node the run resolved
//! (`vm_kernel_elem_store::StoreTable`), as it is at that moment. Once a
//! second mutator thread has existed, every array read goes this way
//! (ADR-23783 D3).

use super::vm_kernel_elem_store::{
    kernel_elem_len_live, kernel_elem_read_int_live, kernel_elem_read_num_live,
};
use super::vm_loop_kernel_emit::Em;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::{
    InstBuilder, SigRef, StackSlotData, StackSlotKind, Value as ClValue, types,
};

impl Em<'_, '_> {
    /// `@a[index]` for the live array in `slot`, whose elements are `kind`:
    /// a call of the live read helper; an index out of range or an element
    /// of another kind bails.
    pub(super) fn elem_read_live(&mut self, slot: u32, index: ClValue, kind: SlotKind) -> ClValue {
        let (f, ty) = match kind {
            SlotKind::Num => (kernel_elem_read_num_live as *const () as usize, types::F64),
            _ => (kernel_elem_read_int_live as *const () as usize, types::I64),
        };
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        self.table_call(self.elem.read, f, slot, &[index, out_addr]);
        self.b.ins().stack_load(self.ptr, ty, out, 0)
    }

    /// `@a.elems` for the live array in `slot`: its length at that moment.
    pub(super) fn elems_len_live(&mut self, slot: u32) -> ClValue {
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let unused = self.b.ins().iconst(types::I64, 0);
        let f = kernel_elem_len_live as *const () as usize;
        self.table_call(self.elem.read, f, slot, &[unused, out_addr]);
        self.b.ins().stack_load(self.ptr, types::I64, out, 0)
    }

    /// `@a[index]++` / `--` (pre or post: the value is sunk) on the stored
    /// array in `slot`.
    pub(super) fn elem_incdec(&mut self, op: &crate::opcode::OpCode, slot: u32, index: ClValue) {
        use crate::opcode::OpCode;
        let increment = matches!(
            op,
            OpCode::PreIncrementIndex(..) | OpCode::PostIncrementIndex(..)
        );
        let up = self.b.ins().iconst(types::I64, i64::from(increment));
        let f = super::vm_kernel_elem_step::kernel_elem_step_int as *const () as usize;
        self.table_call(self.elem.store_int, f, slot, &[index, up]);
    }

    /// Call the helper `f(table, undo log, key, args..)` on the run's store
    /// table (`LoopCtx::elem_stores`); a decline bails.
    pub(super) fn table_call(&mut self, sig: SigRef, f: usize, key: u32, args: &[ClValue]) {
        let table = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.store_table_offset as i64);
        let undo = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.undo_offset as i64);
        let key = self.b.ins().iconst(types::I32, i64::from(key));
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let mut all = vec![table, undo, key];
        all.extend_from_slice(args);
        let call = self.b.ins().call_indirect(sig, f, &all);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }
}
