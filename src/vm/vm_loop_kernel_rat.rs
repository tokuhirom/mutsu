//! Loop kernels: small `Rat` values (ADR-22521).
//!
//! A plain `Rat` whose parts fit an `i64` is an `i128` in the kernel: the
//! numerator in the low half, the denominator (positive, in lowest terms) in
//! the high half. An `Int` operand is `n/1`. `+`, `-` and `*` call
//! [`kernel_rat_op`], which computes the result with the very function the
//! interpreter's `Rat` fast path uses (`builtins::arith::kernel_rat_parts`);
//! a result whose parts do not fit bails, and the interpreter reruns the
//! iteration on its `BigRat`/`Num` path. Comparisons cross-multiply in
//! `i128`, which every pair of `i64` products fits.

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use crate::builtins::arith::RatOp;
use crate::opcode::OpCode;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};

/// Whether kernels may hold `Rat` values (`MUTSU_KERNEL_RAT=off` says no).
pub(super) fn rat_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_KERNEL_RAT").as_deref() != Ok("off"))
}

/// `a op b` for the kernel: writes the reduced parts to `out[0..2]` and
/// answers 1, or answers 0 when they do not fit an `i64` `Rat`.
///
/// # Safety
/// `out` points at two writable `i64`s (the kernel's stack slot).
pub(super) unsafe extern "C" fn kernel_rat_op(
    op: u32,
    an: i64,
    ad: i64,
    bn: i64,
    bd: i64,
    out: *mut i64,
) -> u32 {
    let op = match op {
        0 => RatOp::Add,
        1 => RatOp::Sub,
        _ => RatOp::Mul,
    };
    match crate::builtins::arith::kernel_rat_parts(op, an, ad, bn, bd) {
        Some((n, d)) => {
            // SAFETY: the caller passes two writable words.
            unsafe {
                *out = n;
                *out.add(1) = d;
            }
            1
        }
        None => 0,
    }
}

impl Em<'_, '_> {
    /// The `(numerator, denominator)` of a `Rat` or `Int` value.
    pub(super) fn rat_parts(&mut self, v: ClValue, k: K) -> (ClValue, ClValue) {
        if k == K::Rat {
            let (n, d) = self.b.ins().isplit(v);
            (n, d)
        } else {
            (v, self.b.ins().iconst(types::I64, 1))
        }
    }

    /// `x op y` (`+`, `-` or `*`) on two `Rat`/`Int` values, at least one a
    /// `Rat`: the helper's reduced parts, or a bail.
    pub(super) fn rat_arith(
        &mut self,
        op: &OpCode,
        x: ClValue,
        kx: K,
        y: ClValue,
        ky: K,
    ) -> ClValue {
        let (an, ad) = self.rat_parts(x, kx);
        let (bn, bd) = self.rat_parts(y, ky);
        let code = match op {
            OpCode::Add => 0,
            OpCode::Sub => 1,
            _ => 2,
        };
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 16, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let op_v = self.b.ins().iconst(types::I32, code);
        let f = self
            .b
            .ins()
            .iconst(self.ptr, kernel_rat_op as *const () as usize as i64);
        let call = self
            .b
            .ins()
            .call_indirect(self.rat_sig, f, &[op_v, an, ad, bn, bd, out_addr]);
        let status = self.b.inst_results(call)[0];
        let ok = self.b.ins().icmp_imm_s(IntCC::NotEqual, status, 0);
        self.guard(ok);
        let n = self.b.ins().stack_load(self.ptr, types::I64, out, 0);
        let d = self.b.ins().stack_load(self.ptr, types::I64, out, 8);
        self.b.ins().iconcat(n, d)
    }

    /// `x cmp y` on two `Rat`/`Int` values: `an·bd cmp bn·ad` in `i128`, the
    /// denominators being positive.
    pub(super) fn rat_compare(
        &mut self,
        cc: IntCC,
        x: ClValue,
        kx: K,
        y: ClValue,
        ky: K,
    ) -> ClValue {
        let (an, ad) = self.rat_parts(x, kx);
        let (bn, bd) = self.rat_parts(y, ky);
        let wide = |em: &mut Self, v: ClValue| em.b.ins().sextend(types::I128, v);
        let (an, ad, bn, bd) = (
            wide(self, an),
            wide(self, ad),
            wide(self, bn),
            wide(self, bd),
        );
        let l = self.b.ins().imul(an, bd);
        let r = self.b.ins().imul(bn, ad);
        self.b.ins().icmp(cc, l, r)
    }

    /// A `Rat` constant.
    pub(super) fn rat_const(&mut self, n: i64, d: i64) -> ClValue {
        let n = self.b.ins().iconst(types::I64, n);
        let d = self.b.ins().iconst(types::I64, d);
        self.b.ins().iconcat(n, d)
    }

    /// `.numerator` / `.denominator` of a `Rat`.
    pub(super) fn rat_part(&mut self, v: ClValue, denominator: bool) -> ClValue {
        let (n, d) = self.b.ins().isplit(v);
        if denominator { d } else { n }
    }
}
