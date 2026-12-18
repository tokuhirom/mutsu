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
//! zero-argument call of another leaf method on `self`. A body may also end in
//! `C.new(k => e, ...)`, which the kernel builds as the construction site's
//! direct lane does (`vm_method_kernel_ctor`, ADR-19537 S5). Through the slot frame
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
//! A construction phase step's kernel (`vm_phase_step_kernel`, ADR-22710)
//! adds attribute stores, `max`/`min` and the attribute accessor reads to the
//! list. Its stores are buffered and committed together only after the body
//! has finished, so a bail still leaves every state as it found it.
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

use super::vm_method_kernel_value::NumCmp;
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::{AtomicBool, AtomicU32};

/// The most attributes one phase-step kernel stores.
pub(super) const MAX_KERNEL_STORES: usize = 8;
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
    /// The generated accessor `name` of the receiver's scalar attribute behind
    /// local slot `idx` (`$!right.rank`); the last field indexes the
    /// kernel's accessor-slot memo. A pure read, as `ParamAccessor` is.
    AttrAccessor(u32, Symbol, u16),
    /// Pop the top value as the new value of the receiver's scalar attribute
    /// behind local slot `idx` (`$!rank = e`). Only a construction phase
    /// step's kernel has one (ADR-22710 D2): the store is buffered, and the
    /// whole buffer is committed only once the body has finished
    /// (`vm_phase_step_kernel`), so a bail still leaves the object as it was.
    AttrStore(u32),
    /// `max(a, b)` (`true`) or `min(a, b)` of two numbers of one type, when
    /// the name reaches the core routine (`kernel_core_minmax_ok`). Only a
    /// phase step's kernel has one (ADR-22710 D2).
    MaxMin(bool),
    /// The receiver itself (`self` not followed by a call): a plain object,
    /// which only a kernel whose result it is can use.
    SelfValue,
    Add,
    Sub,
    Mul,
    /// `** k`, `k` a constant pushed just before (folded in here).
    PowConst(i64),
    Sqrt,
    /// `~` of the top `n` values in order (`n >= 2`): a left-associated
    /// chain `a ~ b ~ c` fused into one join (`fuse_concats`).
    ConcatN(u8),
    /// Prefix `-`.
    Negate,
    /// A numeric comparison (`== != < <= > >=`).
    NumCmp(super::vm_method_kernel_value::NumCmp),
    /// `eq` (`false`) or `ne` (`true`).
    StrEq(bool),
    /// Prefix `!` / `not`: the negated truth.
    Not,
    /// `.defined`.
    Defined,
    /// Push a copy of the top value (the kept left operand of `&&`).
    Dup,
    /// Drop the top value.
    Pop,
    /// Pop the top value; continue at kernel op `t` when it is false.
    JumpIfFalse(u16),
    /// Continue at kernel op `t` when the top value is true, keeping it
    /// (the `||` result).
    JumpIfTrue(u16),
    /// Continue at kernel op `t`.
    Jump(u16),
    /// Build the object of the kernel's construction at this index from the
    /// top `n` values, its named arguments (`vm_method_kernel_ctor`).
    New(u16, u8),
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
    /// The constructions `KOp::New` indexes.
    pub(super) ctors: Box<[super::vm_method_kernel_ctor::KernelCtor]>,
    /// The kernel stores attributes (`KOp::AttrStore`): a phase step's.
    pub(super) stores: bool,
    /// The class whose method this is: the package a bare routine name in
    /// its body is resolved from (`KOp::MaxMin`).
    pub(super) owner: Symbol,
    /// `functions_version() + 1` of the routine tables under which a
    /// `KOp::MaxMin` of this kernel was proved to reach the core routine,
    /// or 0.
    pub(super) minmax_proved: std::sync::atomic::AtomicU64,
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
        Self::compile_with(def, cc, body, owner, false)
    }

    /// The kernel of the construction phase step `def` (`BUILD`/`TWEAK`) of
    /// the class `owner`, run over the step's own compiled code `cc` (whose
    /// attribute-site caches its frame warms): [`Self::compile`] plus
    /// attribute stores (ADR-22710 D1/D2). `None` when an op is outside the
    /// list or the kernel stores nothing.
    // Cost: O(n), n = ops, once per construction plan.
    pub(crate) fn compile_phase_step(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        owner: Symbol,
    ) -> Option<Self> {
        Self::compile_with(def, cc, cc, owner, true).filter(|k| k.stores)
    }

    // Cost: O(n), n = ops.
    fn compile_with(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        body: &CompiledCode,
        owner: Symbol,
        phase_step: bool,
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
        let mut ctors: Vec<super::vm_method_kernel_ctor::KernelCtor> = Vec::new();
        // The attribute slots stored so far: each at most once
        // (`MAX_KERNEL_STORES` in all).
        let mut stored: Vec<u32> = Vec::new();
        // The class reads (`GetBareWord`) a construction will consume, as
        // (stack depth at the read, name constant): nothing may take the
        // stack below such a depth but its `.new`.
        let mut bare: Vec<(usize, u32)> = Vec::new();
        let n = body.ops.len();
        // Per body op, the kernel op it starts at (`None`: folded into the op
        // before it, so no jump may land there); `n` maps to the end.
        let mut kernel_at: Vec<Option<u16>> = vec![None; n + 1];
        // The kernel jumps to patch, as (kernel op, body target).
        let mut jumps: Vec<(usize, usize)> = Vec::new();
        // The stack depth each pending forward jump carries to its target.
        let mut at_target: Vec<(usize, usize)> = Vec::new();
        // Whether the op being visited can be reached by falling through.
        let mut live = true;
        let mut i = 0usize;
        while i < n {
            kernel_at[i] = Some(u16::try_from(ops.len()).ok()?);
            if !join_depths(&mut at_target, i, &mut depth, &mut live) {
                return None;
            }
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
                        (LocalInit::Invocant, None) => KOp::SelfValue,
                        (_, Some((name, _)))
                            if super::vm_method_slot_frame::slot_attr_read(cc, *idx as usize) =>
                        {
                            i += 1;
                            accessors += 1;
                            KOp::AttrAccessor(*idx, name, accessors - 1)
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
                OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                } if body.const_sym(*name_idx) == crate::sym!("defined") => KOp::Defined,
                OpCode::Negate => KOp::Negate,
                OpCode::NumEq => KOp::NumCmp(NumCmp::Eq),
                OpCode::NumNe => KOp::NumCmp(NumCmp::Ne),
                OpCode::NumLt => KOp::NumCmp(NumCmp::Lt),
                OpCode::NumLe => KOp::NumCmp(NumCmp::Le),
                OpCode::NumGt => KOp::NumCmp(NumCmp::Gt),
                OpCode::NumGe => KOp::NumCmp(NumCmp::Ge),
                OpCode::StrEq => KOp::StrEq(false),
                OpCode::StrNe => KOp::StrEq(true),
                OpCode::Not => KOp::Not,
                OpCode::Dup => KOp::Dup,
                OpCode::Pop => KOp::Pop,
                OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) | OpCode::Jump(t) => {
                    let t = super::vm_method_slot_frame::forward_target(*t, i, n)?;
                    jumps.push((ops.len(), t));
                    match op {
                        OpCode::JumpIfFalse(_) => KOp::JumpIfFalse(0),
                        OpCode::JumpIfTrue(_) => KOp::JumpIfTrue(0),
                        _ => KOp::Jump(0),
                    }
                }
                // The receiver of a construction: resolved by the `New` that
                // consumes it, which the check after this match pins.
                OpCode::GetBareWord(name_idx) => {
                    bare.push((depth, *name_idx));
                    i += 1;
                    continue;
                }
                OpCode::CallMethodMut { .. } => {
                    let keys = super::vm_method_kernel_ctor::ctor_call(body, i)?;
                    let arity = keys.len();
                    let (at, name_idx) = bare.pop()?;
                    if at + arity != depth {
                        return None;
                    }
                    ctors.push(super::vm_method_kernel_ctor::KernelCtor {
                        name_idx,
                        call_ip: u32::try_from(i).ok()?,
                        keys,
                    });
                    KOp::New(
                        u16::try_from(ctors.len() - 1).ok()?,
                        u8::try_from(arity).ok()?,
                    )
                }
                // `$!a = e`: the readonly check of a private scalar attribute
                // of the object under construction, which nothing has made
                // readonly yet, then its store.
                OpCode::CheckReadOnly(_) if phase_step => match body.ops.get(i + 1) {
                    Some(OpCode::SetLocal(idx))
                        if matches!(cc.local_attr_key(*idx as usize), Some((_, true, '$')))
                            && !stored.contains(idx)
                            && stored.len() < MAX_KERNEL_STORES =>
                    {
                        stored.push(*idx);
                        i += 1;
                        KOp::AttrStore(*idx)
                    }
                    _ => return None,
                },
                // A Pair argument kept positional: a kernel value is never a
                // Pair.
                OpCode::ContainerizePair if phase_step => {
                    i += 1;
                    continue;
                }
                OpCode::CallFunc {
                    name_idx,
                    arity: 2,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    ..
                } if phase_step
                    && body.lexical_routine_at(*name_idx).is_none()
                    && crate::sym_in!(body.const_sym(*name_idx), "max" | "min") =>
                {
                    KOp::MaxMin(body.const_sym(*name_idx) == crate::sym!("max"))
                }
                OpCode::Add => KOp::Add,
                OpCode::Sub => KOp::Sub,
                OpCode::Mul => KOp::Mul,
                OpCode::Concat => KOp::ConcatN(2),
                OpCode::Pow => match ops.pop()? {
                    KOp::Int(k) if (0..=MAX_INT_POW).contains(&k) => {
                        // Folded into the constant's place: nothing lands here.
                        kernel_at[i] = None;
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
            let (takes, gives) = stack_effect(k);
            let below = depth.checked_sub(takes)?;
            if bare.last().is_some_and(|&(at, _)| below < at) {
                return None;
            }
            depth = below + gives;
            max_depth = max_depth.max(depth);
            match k {
                KOp::JumpIfFalse(_) | KOp::JumpIfTrue(_) | KOp::Jump(_) => {
                    let (_, t) = *jumps.last()?;
                    match at_target.iter().find(|(at, _)| *at == t) {
                        Some(&(_, d)) if d != depth => return None,
                        Some(_) => {}
                        None => at_target.push((t, depth)),
                    }
                    if matches!(k, KOp::Jump(_)) {
                        live = false;
                    }
                }
                _ => {}
            }
            ops.push(k);
            i += 1;
        }
        kernel_at[n] = Some(u16::try_from(ops.len()).ok()?);
        if !join_depths(&mut at_target, n, &mut depth, &mut live) || !at_target.is_empty() {
            return None;
        }
        for &(at, t) in &jumps {
            let to = kernel_at[t]?;
            ops[at] = match ops[at] {
                KOp::JumpIfFalse(_) => KOp::JumpIfFalse(to),
                KOp::JumpIfTrue(_) => KOp::JumpIfTrue(to),
                _ => KOp::Jump(to),
            };
        }
        // Every shape the op list admits is worth a kernel, a body that only
        // forwards an attribute (`method Str { $!text }`) included: a kernel
        // run costs a fraction of the slot frame's setup either way.
        let worth = !ops.is_empty();
        let concats = ops.iter().any(|k| matches!(k, KOp::ConcatN(_)));
        if depth != 1 || !worth || max_depth > KERNEL_STACK || !bare.is_empty() {
            return None;
        }
        // A construction is only the result: nothing after it can bail and
        // drop the object it built (`vm_method_kernel_ctor`).
        if !ctors.is_empty()
            && (!jumps.is_empty() || ctors.len() > 1 || !matches!(ops.last(), Some(KOp::New(..))))
        {
            return None;
        }
        // A fused chain keeps all its pieces on the stack at once, so it can
        // need a deeper stack than the per-op form; past the limit the
        // per-op form is kept. Fusing moves ops, so a kernel with jumps keeps
        // its per-op form, and its depth is the one tracked above along
        // every path (a straight-line count would add up both arms of a
        // ternary).
        if !jumps.is_empty() {
            return Self::build(ops, strs, concats, max_depth, accessors, ctors, (!stored.is_empty(), owner));
        }
        if concats {
            let fused = fuse_concats(&ops);
            if stack_need(&fused).is_some_and(|need| need <= KERNEL_STACK) {
                ops = fused;
            }
        }
        let need = stack_need(&ops)?;
        Self::build(ops, strs, concats, need, accessors, ctors, (!stored.is_empty(), owner))
    }

    /// The kernel over the finished `ops`, whose evaluation needs `need`
    /// stack slots.
    // Cost: O(n + a), n = ops, a = accessor ops.
    fn build(
        ops: Vec<KOp>,
        strs: Vec<Value>,
        concats: bool,
        need: usize,
        accessors: u16,
        ctors: Vec<super::vm_method_kernel_ctor::KernelCtor>,
        (stores, owner): (bool, Symbol),
    ) -> Option<Self> {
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
            ctors: ctors.into_boxed_slice(),
            stores,
            owner,
            minmax_proved: std::sync::atomic::AtomicU64::new(0),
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
            | KOp::SelfMethod(..)
            | KOp::AttrAccessor(..)
            | KOp::SelfValue => {
                producers.push(out.len());
                out.push(op);
            }
            KOp::PowConst(_) | KOp::Sqrt | KOp::Negate | KOp::Not | KOp::Defined => {
                if let Some(top) = producers.last_mut() {
                    *top = out.len();
                }
                out.push(op);
            }
            // Only a kernel without jumps is fused, and `Dup`/`Pop` come only
            // with the jumps of `&&`/`||`; a comparison ends no chain.
            KOp::NumCmp(_) | KOp::StrEq(_) | KOp::MaxMin(_) => {
                producers.pop();
                if let Some(top) = producers.last_mut() {
                    *top = out.len();
                }
                out.push(op);
            }
            KOp::Dup
            | KOp::Pop
            | KOp::JumpIfFalse(_)
            | KOp::JumpIfTrue(_)
            | KOp::Jump(_)
            | KOp::AttrStore(_) => {
                return ops.to_vec();
            }
            // A construction ends every chain among its arguments.
            KOp::New(_, n) => {
                let keep = producers.len().saturating_sub(usize::from(n));
                producers.truncate(keep);
                producers.push(out.len());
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
        let (takes, gives) = stack_effect(*op);
        depth = depth.checked_sub(takes)? + gives;
        max = max.max(depth);
    }
    Some(max)
}

/// How many values `op` takes off the stack and how many it leaves (on the
/// fall-through path; `JumpIfTrue` keeps its value on both).
// Cost: O(1).
fn stack_effect(op: KOp) -> (usize, usize) {
    match op {
        KOp::Int(_)
        | KOp::Num(_)
        | KOp::Str(_)
        | KOp::Param(_)
        | KOp::Attr(_)
        | KOp::ParamAccessor(..)
        | KOp::SelfMethod(..)
        | KOp::AttrAccessor(..)
        | KOp::SelfValue => (0, 1),
        KOp::Add | KOp::Sub | KOp::Mul | KOp::NumCmp(_) | KOp::StrEq(_) | KOp::MaxMin(_) => {
            (2, 1)
        }
        KOp::ConcatN(n) => (usize::from(n), 1),
        KOp::New(_, n) => (usize::from(n), 1),
        KOp::PowConst(_) | KOp::Sqrt | KOp::Negate | KOp::Not | KOp::Defined => (1, 1),
        KOp::Dup => (1, 2),
        KOp::Pop | KOp::JumpIfFalse(_) | KOp::AttrStore(_) => (1, 0),
        KOp::JumpIfTrue(_) => (1, 1),
        KOp::Jump(_) => (0, 0),
    }
}

/// At body op `at`, join the stack depths the forward jumps landing there
/// carry with the fall-through one (`live`): all must agree. Joined entries
/// leave `at_target`. `false`: they disagree, or nothing reaches `at`.
// Cost: O(j), j = pending jumps.
fn join_depths(
    at_target: &mut Vec<(usize, usize)>,
    at: usize,
    depth: &mut usize,
    live: &mut bool,
) -> bool {
    let mut k = 0;
    while k < at_target.len() {
        if at_target[k].0 != at {
            k += 1;
            continue;
        }
        let (_, d) = at_target.swap_remove(k);
        if !*live {
            *depth = d;
            *live = true;
        } else if *depth != d {
            return false;
        }
    }
    *live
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
        } if !crate::sym_in!(body.const_sym(*name_idx), "sqrt" | "defined") => {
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
        } if *target == slot
            && !crate::sym_in!(body.const_sym(*name_idx), "sqrt" | "VAR" | "defined") =>
        {
            Some((body.const_sym(*name_idx), true))
        }
        _ => None,
    }
}
