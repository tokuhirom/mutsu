//! Loop kernels: reads of an array the region also stores (`ElemSlot::live`,
//! `@a[$i] = @a[$i] + 1`). Such an array has no element view, since a store
//! may grow it; each read asks the stored node the run resolved
//! (`vm_kernel_elem_store::StoreNodes`), as it is at that moment.

use super::vm_kernel_elem_store::{kernel_elem_read_int_live, kernel_elem_read_num_live};
use super::vm_loop_kernel_emit::Em;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};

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
        let nodes = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.store_nodes_offset as i64);
        let unused = self.b.ins().iconst(self.ptr, 0);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read,
            f,
            &[nodes, unused, slot_v, index, out_addr],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        self.b.ins().stack_load(self.ptr, ty, out, 0)
    }
}
