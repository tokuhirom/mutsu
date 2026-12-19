//! The numeric lane of a method kernel (`vm_method_kernel`, ADR-19537 D3):
//! a kernel that only computes on numbers runs on a stack of plain machine
//! numbers instead of `KV`s.
//!
//! `method distance-to(Point $other) { (($!x - $other.x) ** 2 + ...).sqrt }`
//! is the shape. On the general lane every slot is a `KV`, which may hold a
//! `Str` value, so each push, overwrite and the final stack drop goes through
//! its drop glue, and `.sqrt` round-trips through a `Value`. Here a slot is a
//! [`Num`], which is `Copy`.
//!
//! # Why the numeric lane answers what the general lane would
//!
//! A kernel takes this lane only when it has no `Str` constant and no `~`,
//! and its last op is `+ - *`, `** k` or `.sqrt`, or it is a single numeric
//! constant ([`numeric_ops`]). In such
//! a kernel every value a read pushes is consumed by one of those ops: the
//! final value is the last op's result, and every other value was popped by
//! an op, all of which are numeric. On the general lane each of those ops
//! bails on a `Str` operand. So a read that yields a `Str` bails here at the
//! read, where the general lane would bail a few ops later. Nothing between
//! the two has an effect: the reads are the same calls with the same memo
//! writes (which are caches), so the outcome -- a bail, counted once -- is
//! the same. Every other op is the same routine the general lane calls
//! (`vm_method_kernel_value`'s `num_*`), so the value is the same.

use super::vm_method_kernel::{KERNEL_STACK, KOp, MethodKernel};
use super::vm_method_kernel_run::AccessorRead;
use super::vm_method_kernel_value::{self as kv, Num};
use super::*;

/// Whether `ops` may run on the numeric lane: no `Str` constant, no `~`, and
/// a numeric op last (see the module docs for why that makes every read an
/// operand of a numeric op). A kernel that is one numeric constant
/// (`method m { 1 }`) qualifies too: it has no read, and its value is the
/// constant on either lane (#14633).
// Cost: O(n), n = ops; once per kernel.
pub(super) fn numeric_ops(ops: &[KOp]) -> bool {
    if matches!(ops, [KOp::Int(_) | KOp::Num(_)]) {
        return true;
    }
    ops.iter().all(|op| {
        matches!(
            op,
            KOp::Int(_)
                | KOp::Num(_)
                | KOp::Param(_)
                | KOp::Attr(_)
                | KOp::ParamAccessor(..)
                | KOp::SelfMethod(..)
                | KOp::Add
                | KOp::Sub
                | KOp::Mul
                | KOp::PowConst(_)
                | KOp::Sqrt
        )
    }) && matches!(
        ops.last(),
        Some(KOp::Add | KOp::Sub | KOp::Mul | KOp::PowConst(_) | KOp::Sqrt)
    )
}

impl Interpreter {
    /// Run a numeric `kernel` (`MethodKernel::numeric`) on a stack sized to
    /// its `stack_need`.
    // Cost: O(n), n = kernel ops including those of the leaf kernels it
    // runs, each O(1).
    pub(super) fn run_numeric_kernel(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        depth: u8,
        folded: bool,
    ) -> Option<Num> {
        match kernel.stack_need {
            0..=4 => self.run_numeric_kernel_on::<4>(kernel, body, receiver, args, depth, folded),
            5..=8 => self.run_numeric_kernel_on::<8>(kernel, body, receiver, args, depth, folded),
            _ => self
                .run_numeric_kernel_on::<KERNEL_STACK>(kernel, body, receiver, args, depth, folded),
        }
    }

    /// The evaluation on an `N`-slot stack; `N` is at least the kernel's
    /// `stack_need`, computed from these very ops.
    // Cost: as `run_numeric_kernel`.
    fn run_numeric_kernel_on<const N: usize>(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        depth: u8,
        folded: bool,
    ) -> Option<Num> {
        let mut stack = [Num::I(0); N];
        let mut sp = 0usize;
        for op in kernel.ops.iter() {
            match *op {
                KOp::Int(v) => {
                    stack[sp] = Num::I(v);
                    sp += 1;
                }
                KOp::Num(f) => {
                    stack[sp] = Num::F(f);
                    sp += 1;
                }
                KOp::Param(i) => {
                    stack[sp] = Num::of(args.get(i as usize)?)?;
                    sp += 1;
                }
                KOp::Attr(idx) => {
                    stack[sp] = self
                        .kernel_attr_read(body, idx as usize, receiver)?
                        .as_num()?;
                    sp += 1;
                }
                KOp::ParamAccessor(i, name, memo) => {
                    stack[sp] = match self.kernel_accessor_read(
                        &kernel.accessor_slots,
                        memo,
                        args.get(i as usize)?,
                        name,
                    ) {
                        AccessorRead::Value(v) => v.as_num()?,
                        AccessorRead::NotHeld | AccessorRead::Bail => return None,
                    };
                    sp += 1;
                }
                KOp::SelfMethod(name, memo) => {
                    stack[sp] = match self.kernel_accessor_read(
                        &kernel.accessor_slots,
                        memo,
                        receiver,
                        name,
                    ) {
                        AccessorRead::Value(v) => v.as_num()?,
                        AccessorRead::NotHeld => self
                            .kernel_self_call(name, receiver, depth, folded)?
                            .as_num()?,
                        AccessorRead::Bail => return None,
                    };
                    sp += 1;
                }
                KOp::Add | KOp::Sub | KOp::Mul => {
                    sp -= 1;
                    let sym = match *op {
                        KOp::Add => b'+',
                        KOp::Sub => b'-',
                        _ => b'*',
                    };
                    stack[sp - 1] = kv::num_arith(sym, stack[sp - 1], stack[sp])?;
                }
                KOp::PowConst(k) => {
                    stack[sp - 1] = kv::num_pow_const(stack[sp - 1], k)?;
                }
                KOp::Sqrt => {
                    stack[sp - 1] = kv::num_sqrt(stack[sp - 1]);
                }
                // `numeric_ops` admits none of these.
                KOp::Str(_)
                | KOp::SelfValue
                | KOp::AttrElems(_)
                | KOp::ConcatN(_)
                | KOp::Negate
                | KOp::NumCmp(_)
                | KOp::StrEq(_)
                | KOp::Not
                | KOp::Defined
                | KOp::Dup
                | KOp::Pop
                | KOp::JumpIfFalse(_)
                | KOp::JumpIfTrue(_)
                | KOp::Jump(_)
                | KOp::New(..)
                | KOp::AttrAccessor(..)
                | KOp::AttrStore(_)
                | KOp::MaxMin(_)
                | KOp::Nil
                | KOp::Ret
                | KOp::Bail => return None,
            }
        }
        Some(stack[0])
    }
}
