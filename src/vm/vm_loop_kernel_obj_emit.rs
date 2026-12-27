//! Loop kernels: the code of an inlined call on objects (ADR-22416 D4),
//! split out of `vm_loop_kernel_obj`: each attribute read is a lane of a
//! scalar-replaced object or a call of the read helper, and the arithmetic is
//! the method kernel's own.

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_k::K;
use super::vm_loop_kernel_nqp_attr::loop_obj_checked;
use super::vm_loop_kernel_obj::{OBJ_READ_OK, loop_obj_read};
use crate::opcode::kernel_slot::{InlineOp, ObjInline};
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};

impl Em<'_, '_> {
    /// Emit `inline`'s program: its value and kind.
    // Cost: O(k) instructions, k = program ops.
    pub(super) fn obj_inline(&mut self, inline: &ObjInline) -> Option<(ClValue, K)> {
        let mut stack: Vec<(ClValue, K)> = Vec::new();
        // The `Str` lanes of a `Str` program (ADR-22513 D3).
        let k = self.objs.inlines.iter().position(|o| o.ip == inline.ip)?;
        let lanes = self.strv.inline_lanes.get(&inline.ip).cloned();
        let mut lanes = lanes.unwrap_or_default().into_iter();
        for (idx, op) in inline.ops.iter().enumerate() {
            match *op {
                InlineOp::ReadStr { .. } | InlineOp::Str(_) | InlineOp::Concat => {
                    self.strv_inline_op(k, idx, *op, &mut stack, &mut lanes)?;
                }
                InlineOp::Int(v) => {
                    let c = self.b.ins().iconst(types::I64, v);
                    stack.push((c, K::Int));
                }
                InlineOp::Num(f) => {
                    let c = self.b.ins().f64const(f);
                    stack.push((c, K::Num));
                }
                InlineOp::Checked(v) => {
                    self.obj_guard_check();
                    let c = self.b.ins().iconst(types::I64, v);
                    stack.push((c, K::Int));
                }
                InlineOp::Read {
                    slot,
                    layout,
                    attr,
                    num,
                } => stack.push(self.obj_read(slot, layout, attr, num)),
                InlineOp::Add | InlineOp::Sub | InlineOp::Mul => {
                    let (y, ky) = stack.pop()?;
                    let (x, kx) = stack.pop()?;
                    stack.push(self.arith(*op, (x, kx), (y, ky)));
                }
                InlineOp::Pow(k) => {
                    let (x, _) = stack.pop()?;
                    let r = self.int_pow_const(x, k);
                    stack.push((r, K::Int));
                }
                InlineOp::Sqrt => {
                    let (x, k) = stack.pop()?;
                    let x = self.as_f64(x, k);
                    let r = self.b.ins().sqrt(x);
                    stack.push((r, K::Num));
                }
                InlineOp::Negate => {
                    let (x, k) = stack.pop()?;
                    let r = if k == K::Int {
                        let zero = self.b.ins().iconst(types::I64, 0);
                        let (r, of) = self.b.ins().ssub_overflow(zero, x);
                        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
                        self.guard(ok);
                        r
                    } else {
                        self.b.ins().fneg(x)
                    };
                    stack.push((r, k));
                }
            }
        }
        let top = stack.pop()?;
        let top = self.strv_inline_end(top, &mut lanes)?;
        stack.is_empty().then_some(top)
    }

    /// `x op y` as the method kernel's `num_arith` computes it.
    // Cost: O(1).
    pub(super) fn arith(
        &mut self,
        op: InlineOp,
        (x, kx): (ClValue, K),
        (y, ky): (ClValue, K),
    ) -> (ClValue, K) {
        if kx == K::Int && ky == K::Int {
            let (r, of) = match op {
                InlineOp::Add => self.b.ins().sadd_overflow(x, y),
                InlineOp::Sub => self.b.ins().ssub_overflow(x, y),
                _ => self.b.ins().smul_overflow(x, y),
            };
            let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
            self.guard(ok);
            (r, K::Int)
        } else {
            let x = self.as_f64(x, kx);
            let y = self.as_f64(y, ky);
            let r = match op {
                InlineOp::Add => self.b.ins().fadd(x, y),
                InlineOp::Sub => self.b.ins().fsub(x, y),
                _ => self.b.ins().fmul(x, y),
            };
            (r, K::Num)
        }
    }

    /// A call of [`loop_obj_checked`]: bail unless the registry generations
    /// and the spec gate epoch are still the entry's.
    // Cost: O(1) instructions.
    fn obj_guard_check(&mut self) {
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, _) = self.elem_ptrs();
        let zero32 = self.b.ins().iconst(types::I32, 0);
        let zero = self.b.ins().iconst(types::I64, 0);
        let f = self
            .b
            .ins()
            .iconst(self.ptr, loop_obj_checked as *const () as usize as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            f,
            &[interp, self.ctxp, zero32, zero, zero, out_addr],
        );
        let status = self.b.inst_results(call)[0];
        let ok = self
            .b
            .ins()
            .icmp_imm_s(IntCC::Equal, status, i64::from(OBJ_READ_OK));
        self.guard(ok);
    }

    /// An attribute read: a scalar-replaced object's lane, a value this run
    /// already read, or a call of the read helper.
    // Cost: O(1) instructions.
    fn obj_read(&mut self, slot: u32, layout: u32, attr: u32, num: bool) -> (ClValue, K) {
        if let Some(lane) = self.virt_lane(slot, attr) {
            return lane;
        }
        self.memoized_read((slot, attr), |em| em.obj_read_call(slot, layout, attr, num))
    }

    /// One attribute read through [`loop_obj_read`]; a decline bails.
    // Cost: O(1) instructions.
    fn obj_read_call(&mut self, slot: u32, layout: u32, attr: u32, num: bool) -> (ClValue, K) {
        let a = (u64::from(layout) << 32 | u64::from(attr)) as i64;
        let b = i64::from(num);
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(slot));
        let a = self.b.ins().iconst(types::I64, a);
        let b = self.b.ins().iconst(types::I64, b);
        let f = self
            .b
            .ins()
            .iconst(self.ptr, loop_obj_read as *const () as usize as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            f,
            &[interp, self.ctxp, slot_v, a, b, out_addr],
        );
        let status = self.b.inst_results(call)[0];
        let ok = self
            .b
            .ins()
            .icmp_imm_s(IntCC::Equal, status, i64::from(OBJ_READ_OK));
        self.guard(ok);
        let (ty, k) = if num {
            (types::F64, K::Num)
        } else {
            (types::I64, K::Int)
        };
        (self.b.ins().stack_load(self.ptr, ty, out, 0), k)
    }
}
