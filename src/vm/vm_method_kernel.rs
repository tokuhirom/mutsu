//! Method kernels (ADR-19315 §2 item 2, ADR-19537 D3): a planned slot-frame
//! method whose body is a *leaf* -- closed arithmetic or string concatenation
//! over its parameters, its receiver's scalar attributes, generated accessors
//! and other leaf methods of its receiver -- runs as a straight-line
//! evaluation, without a frame.
//!
//! `method distance-to(Point $other) { (($!x - $other.x) ** 2 + ...).sqrt }`
//! and `method describe() { $.name ~ " has " ~ $.legs ~ " legs" }` are the
//! shapes: attribute reads, accessor reads on a parameter or `self`, `+ - *`,
//! `**` by a small constant, `.sqrt`, `~`, string and number constants, and a
//! zero-argument call of another leaf method on `self`. Through the slot frame
//! each call costs thousands of instructions of frame, binding and dispatch
//! around a few dozen of work.
//!
//! # Why a kernel run is the call
//!
//! The kernel is decided once per method-call plan ([`MethodKernel::compile`])
//! from the slot frame's own copy of the body, by a closed op list: an op not
//! listed declines the method, so a new opcode can only make kernels rarer.
//! Every listed op is pure. It reads a parameter, a scalar attribute of the
//! receiver through the body's attribute-site cache, or a generated accessor
//! through the accessor lane (`vm_accessor_lane`); it computes; or it runs the
//! kernel of a leaf method of the receiver, found through the method-call plan
//! table. So a kernel that cannot finish -- a value that is not a plain
//! `Int`/`Num`/`Str`, an overflow, a cold attribute site, an accessor the lane
//! does not hold, a callee with no planned kernel -- *bails*, and the caller
//! runs the call on the slot frame exactly as before, from the same unchanged
//! state (ADR-19288 D4: rerun from the start). A leaf has no frame anyone
//! could observe: it cannot throw (it bails instead) and it calls no user
//! code, so nothing can ask for `callframe`, `CALLER::` or a backtrace.
//!
//! What the frame would have observed is pinned the same way the slot frame
//! pins it. The plan's registry generations pin the resolution, and the body
//! is a slot-frame body (no name reads, no closures, no declarations). On
//! every entry the kernel requires:
//! - no user infix operator declared anywhere;
//! - no wrapped routine;
//! - the kernels' global switch on (`kernels_enabled`: JIT on, no profiler).
//!
//! A kernel that concatenates also requires, at every `~`, what the `~`
//! operator's plain-operand path requires (no user `^find_method`, no user
//! `infix:<~>` in scope), and a self-call requires its method never to have
//! been wrapped. Each of those is what makes a built-in operator's or a
//! callee's answer the one the frame would get.
//!
//! The arithmetic is the operators' own on these operands: `Int` `+ - *` with
//! overflow (which the generic path would widen to a BigInt) bailing, `Num`
//! IEEE, a mixed pair as `Num`, `Int ** k` for a constant `0 <= k <= 30` (the
//! generic fast path's range), `.sqrt` through the shared
//! `arith::sqrt_numeric`, and `~` through `str_prim::concat`
//! (`vm_method_kernel_value`).

use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::{AtomicBool, AtomicU32};

/// Consecutive bails after which a kernel stops being tried.
pub(super) const MAX_BAIL_STREAK: u32 = 8;
/// The largest constant exponent a kernel raises an `Int` to.
const MAX_INT_POW: i64 = 30;
/// The longest body a kernel takes.
const MAX_KERNEL_OPS: usize = 64;
/// The deepest value stack a kernel may need.
pub(super) const KERNEL_STACK: usize = 16;

/// One kernel op over the value stack.
#[derive(Debug, Clone, Copy)]
pub(super) enum KOp {
    Int(i64),
    Num(f64),
    /// The kernel's string constant at this index.
    Str(u16),
    /// The positional argument at this index (the invocant not counted).
    Param(u16),
    /// The receiver's scalar attribute behind local slot `idx` of the body.
    Attr(u32),
    /// The generated accessor `name` of the positional argument at this
    /// index (`$other.x`); the last field indexes the kernel's
    /// accessor-slot memo.
    ParamAccessor(u16, Symbol, u16),
    /// The zero-argument method `name` of the receiver (`$.x`, `self.x`,
    /// `self.describe()`): its generated accessor when the accessor lane
    /// holds one, otherwise the kernel of the leaf method its plan holds. The
    /// last field indexes the kernel's accessor-slot memo.
    SelfMethod(Symbol, u16),
    Add,
    Sub,
    Mul,
    /// `** k`, `k` a constant pushed just before (folded in here).
    PowConst(i64),
    Sqrt,
    /// `~` of the top `n` values in order (`n >= 2`): a left-associated
    /// chain `a ~ b ~ c` fused into one join (`fuse_concats`).
    ConcatN(u8),
}

/// A compiled method kernel and its bail bookkeeping.
#[derive(Debug)]
pub(crate) struct MethodKernel {
    pub(super) ops: Box<[KOp]>,
    /// The string constants `KOp::Str` pushes.
    pub(super) strs: Box<[Value]>,
    /// Whether the kernel concatenates (and so checks the `~` gates).
    pub(super) concats: bool,
    /// The kernel computes only on numbers and runs on the numeric lane
    /// (`vm_method_kernel_num::numeric_ops`).
    pub(super) numeric: bool,
    /// The deepest the evaluation stack gets (at most [`KERNEL_STACK`]):
    /// the runner sizes its stack to it, so a shallow kernel neither
    /// initializes nor drops the unused slots.
    pub(super) stack_need: u8,
    /// Per accessor op, the accessor lane's `(layout id << 32) | entry` it
    /// last read through, or 0. The lane is cleared with the registry method
    /// generation, which a registry write moves; a write also retires the
    /// plan that owns this kernel, so a memo never outlives its lane entry.
    pub(super) accessor_slots: Box<[std::sync::atomic::AtomicU64]>,
    pub(super) bail_streak: AtomicU32,
    pub(super) disabled: AtomicBool,
}

impl MethodKernel {
    /// The kernel for a slot-frame method whose body is `body` (the slot
    /// frame's copy, `slot_frame_body_code`) and whose frame plan is that of
    /// `def` compiled as `cc`, or `None` when an op is outside the list.
    // Cost: O(n), n = ops, once per plan.
    pub(crate) fn compile(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        body: &CompiledCode,
        owner: Symbol,
    ) -> Option<Self> {
        if body.ops.is_empty() || body.ops.len() > MAX_KERNEL_OPS {
            return None;
        }
        let plan = def.frame_plan(owner, cc);
        let inv_offset = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
        let mut ops: Vec<KOp> = Vec::with_capacity(body.ops.len());
        let mut strs: Vec<Value> = Vec::new();
        let mut depth: usize = 0;
        let mut max_depth: usize = 0;
        let mut accessors: u16 = 0;
        let n = body.ops.len();
        let mut i = 0usize;
        while i < n {
            let op = &body.ops[i];
            let k = match op {
                OpCode::LoadConst(idx) => {
                    let c = body.constants.get(*idx as usize)?;
                    match c.view() {
                        ValueView::Int(v) => KOp::Int(v),
                        ValueView::Num(f) => KOp::Num(f),
                        _ if c.is_str_value() => {
                            strs.push(c.clone());
                            KOp::Str(u16::try_from(strs.len() - 1).ok()?)
                        }
                        _ => return None,
                    }
                }
                OpCode::GetLocal(idx) => {
                    let next = zero_arg_call_after(body, i, *idx);
                    match (plan.locals.get(*idx as usize)?, next) {
                        (LocalInit::Param(p), Some((name, false))) => {
                            let arg = u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?;
                            i += 1;
                            accessors += 1;
                            KOp::ParamAccessor(arg, name, accessors - 1)
                        }
                        (LocalInit::Param(p), None) => {
                            KOp::Param(u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?)
                        }
                        (LocalInit::Invocant, Some((name, _))) => {
                            i += 1;
                            accessors += 1;
                            KOp::SelfMethod(name, accessors - 1)
                        }
                        _ if super::vm_method_slot_frame::slot_attr_read(cc, *idx as usize) => {
                            KOp::Attr(*idx)
                        }
                        _ => return None,
                    }
                }
                OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                } if body.const_sym(*name_idx) == crate::sym!("sqrt") => KOp::Sqrt,
                OpCode::Add => KOp::Add,
                OpCode::Sub => KOp::Sub,
                OpCode::Mul => KOp::Mul,
                OpCode::Concat => KOp::ConcatN(2),
                OpCode::Pow => match ops.pop()? {
                    KOp::Int(k) if (0..=MAX_INT_POW).contains(&k) => {
                        depth -= 1;
                        KOp::PowConst(k)
                    }
                    _ => return None,
                },
                // Unwrapping or item-wrapping a value is the value to every
                // op a kernel runs.
                OpCode::DerefContainer | OpCode::Itemize => {
                    i += 1;
                    continue;
                }
                // Only as the body's last op: its value is the result.
                OpCode::Return if i + 1 == n => {
                    i += 1;
                    continue;
                }
                _ => return None,
            };
            depth = match k {
                KOp::Int(_)
                | KOp::Num(_)
                | KOp::Str(_)
                | KOp::Param(_)
                | KOp::Attr(_)
                | KOp::ParamAccessor(..)
                | KOp::SelfMethod(..) => depth + 1,
                KOp::Add | KOp::Sub | KOp::Mul | KOp::ConcatN(_) => depth.checked_sub(1)?,
                KOp::PowConst(_) | KOp::Sqrt => {
                    if depth == 0 {
                        return None;
                    }
                    depth
                }
            };
            if depth == 0 {
                return None;
            }
            max_depth = max_depth.max(depth);
            ops.push(k);
            i += 1;
        }
        // A kernel computes one value from what it reads, calls a leaf, or
        // is a constant; a body that only forwards a parameter, an attribute
        // or an accessor is not worth one.
        let worth = ops.iter().any(|k| {
            matches!(
                k,
                KOp::Add | KOp::Sub | KOp::Mul | KOp::PowConst(_) | KOp::Sqrt | KOp::ConcatN(_)
            )
        }) || matches!(ops.as_slice(), [KOp::Int(_) | KOp::Num(_) | KOp::Str(_)]);
        let concats = ops.iter().any(|k| matches!(k, KOp::ConcatN(_)));
        if depth != 1 || !worth || max_depth > KERNEL_STACK {
            return None;
        }
        // A fused chain keeps all its pieces on the stack at once, so it can
        // need a deeper stack than the per-op form; past the limit the
        // per-op form is kept.
        if concats {
            let fused = fuse_concats(&ops);
            if stack_need(&fused).is_some_and(|need| need <= KERNEL_STACK) {
                ops = fused;
            }
        }
        let need = stack_need(&ops)?;
        if need > KERNEL_STACK {
            return None;
        }
        let numeric = super::vm_method_kernel_num::numeric_ops(&ops);
        Some(MethodKernel {
            stack_need: need as u8,
            ops: ops.into_boxed_slice(),
            strs: strs.into_boxed_slice(),
            concats,
            numeric,
            accessor_slots: (0..accessors)
                .map(|_| std::sync::atomic::AtomicU64::new(0))
                .collect(),
            bail_streak: AtomicU32::new(0),
            disabled: AtomicBool::new(false),
        })
    }
}

/// The longest chain one `ConcatN` joins.
const MAX_CONCAT_FUSE: u8 = 8;

/// `ops` with each left-associated `~` chain fused into one `ConcatN`:
/// `a b ~ c ~` (`ConcatN(2)` twice) becomes `a b c ConcatN(3)`.
///
/// Every kernel op is pure and a kernel that bails discards everything it
/// computed, so joining the pieces after the last one is evaluated rather
/// than after each one gives the same answer: a piece is a plain `Str`,
/// `Int` or `Num` by the time it is on the stack (anything else bails the
/// whole kernel before any join), so no `.Str` call can be moved past
/// another piece's evaluation. NFC is renormalized once over the join, which
/// equals renormalizing at each seam (canonical equivalence is preserved by
/// concatenation).
// Cost: O(n), n = ops, once per plan.
fn fuse_concats(ops: &[KOp]) -> Vec<KOp> {
    let mut out: Vec<KOp> = Vec::with_capacity(ops.len());
    // For each value on the expression stack, the index in `out` of the op
    // that produced it.
    let mut producers: Vec<usize> = Vec::new();
    for &op in ops {
        match op {
            KOp::Int(_)
            | KOp::Num(_)
            | KOp::Str(_)
            | KOp::Param(_)
            | KOp::Attr(_)
            | KOp::ParamAccessor(..)
            | KOp::SelfMethod(..) => {
                producers.push(out.len());
                out.push(op);
            }
            KOp::PowConst(_) | KOp::Sqrt => {
                if let Some(top) = producers.last_mut() {
                    *top = out.len();
                }
                out.push(op);
            }
            KOp::Add | KOp::Sub | KOp::Mul | KOp::ConcatN(_) => {
                let _right = producers.pop();
                let left = producers.pop();
                let n = match (op, left.map(|l| (l, out[l]))) {
                    // The left operand is itself a chain: its pieces stay on
                    // the stack and this `~` joins one more. Every op after
                    // `l` produced the right operand, so no producer index
                    // below `l` moves.
                    (KOp::ConcatN(2), Some((l, KOp::ConcatN(m)))) if m < MAX_CONCAT_FUSE => {
                        out.remove(l);
                        Some(m + 1)
                    }
                    _ => None,
                };
                producers.push(out.len());
                out.push(n.map_or(op, KOp::ConcatN));
            }
        }
    }
    out
}

/// The deepest value stack `ops` reach, or `None` if they underflow.
// Cost: O(n), n = ops.
fn stack_need(ops: &[KOp]) -> Option<usize> {
    let (mut depth, mut max) = (0usize, 0usize);
    for op in ops {
        depth = match *op {
            KOp::Add | KOp::Sub | KOp::Mul => depth.checked_sub(1)?,
            KOp::ConcatN(n) => depth.checked_sub(usize::from(n) - 1)?,
            KOp::PowConst(_) | KOp::Sqrt => depth,
            _ => depth + 1,
        };
        max = max.max(depth);
    }
    Some(max)
}

/// The method name of a zero-argument, unmodified call on the value local
/// `slot` pushes at `body.ops[i]`, with whether it is a `CallMethodMut` (a
/// call on the variable, which only `self` may take here). `.sqrt` is the
/// numeric op, not a call.
// Cost: O(1).
fn zero_arg_call_after(body: &CompiledCode, i: usize, slot: u32) -> Option<(Symbol, bool)> {
    match body.ops.get(i + 1)? {
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } if body.const_sym(*name_idx) != crate::sym!("sqrt") => {
            Some((body.const_sym(*name_idx), false))
        }
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(target),
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if *target == slot && !crate::sym_in!(body.const_sym(*name_idx), "sqrt" | "VAR") => {
            Some((body.const_sym(*name_idx), true))
        }
        _ => None,
    }
}
