//! The specializing tier's compiled routine body (ADR-22739 D1-D3, stage S2):
//! a planned slot-frame method body translated, once its type feedback has
//! settled, into a list of [`SOp`]s that runs without a frame.
//!
//! # What stage S2 compiles
//!
//! S2 admits bodies with no deoptimization point after an effect: every op
//! that can fail its expectation (a value of an unexpected kind, an overflow,
//! a cold attribute site) comes before the body's first effect, so a failure
//! *bails*: nothing has changed, and the caller runs the call on the frame the
//! plan decided, from the start. The body's attribute stores are buffered and
//! committed together once it has run, as a phase-step kernel commits its own
//! (ADR-22710 D2-D3), so a store is not an effect until the commit. A body
//! whose bails could come after an effect is declined.
//!
//! The body is the slot frame's own copy (`vm_method_slot_frame`) when the
//! plan has one, else the method's own code, which the lean frame runs. Only
//! a closed list of ops is admitted, none of which reads or writes a name,
//! declares anything or creates a closure; attribute reads and stores go
//! through the body's attribute-site cache, as the slot frame's reads and the
//! store lane's writes (`vm_attr_store_lane`) do. The method has no return
//! spec and its class registers no attribute defaults; both keep the frame.
//!
//! An entry is specialized for an *entry tuple* (D1): the observed kinds of
//! the arguments of the call that compiled it. A call whose arguments differ
//! runs the frame (a tuple miss, not a deopt).

use super::vm_method_kernel_value::NumCmp;
use super::vm_spec_body_loop::{MAX_SPEC_LOOPS, SpecLoop, for_loop_shape, loop_param_local_ok};
pub(crate) use super::vm_spec_body_shape::SpecReturn;
pub(super) use super::vm_spec_body_shape::kind_fixes_type_check;
use super::vm_spec_body_shape::{
    action_op, call_op, folds_into_make, guard_op, is_builtin_answer, is_guard, local_index,
    match_value_at, nominal_return_spec, ops_are_leaf, plain_scalar_name, stack_effect,
};
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64};

/// The longest body S2 compiles.
const MAX_SPEC_OPS: usize = 256;
/// The deepest value stack a compiled body may need.
pub(super) const MAX_SPEC_STACK: usize = 16;
/// The most `my` scalars a body may declare.
pub(super) const MAX_SPEC_LOCALS: usize = 8;
/// The most attribute stores one body buffers.
pub(super) const MAX_SPEC_STORES: usize = 8;
/// Consecutive bails after which a specialization stops being tried
/// (ADR-22739 D4: a routine that keeps failing a guard runs the interpreter).
pub(super) const MAX_SPEC_BAIL_STREAK: u32 = 8;

/// One op of a compiled body, over a value stack.
#[derive(Debug, Clone, Copy)]
pub(super) enum SOp {
    /// Push the body's constant at this index.
    Const(u32),
    /// Push `Nil`.
    Nil,
    /// Push the positional argument at this index (the invocant not counted).
    Param(u16),
    /// Push the receiver.
    SelfValue,
    /// Push the receiver's scalar attribute behind local slot `idx`: the
    /// buffered store when the body stored it, else the attribute cell's
    /// value through the body's attribute-site cache.
    Attr(u32),
    /// The generated accessor `name` of the top value, through the accessor
    /// lane; the last field indexes the body's accessor memo. A pure read.
    Accessor(Symbol, u16),
    /// Bail unless the top value can never be an array's share source (the
    /// body's `MarkArrayShareSource`, a no-op for such a value).
    NoArrayShare,
    /// Pop the top value as the new value of the receiver's private scalar
    /// attribute behind local slot `idx` (buffered).
    AttrStore(u32),
    /// Push the body's `my` scalar `k` (`Any` until it is stored).
    LocalGet(u8),
    /// Pop a value into the body's `my` scalar `k`.
    LocalSet(u8),
    /// Replace the top value by what its container holds.
    Decont,
    /// `+`, `-` or `*` on two plain numbers (`b'+'`, `b'-'`, `b'*'`).
    Arith(u8),
    /// A numeric comparison of two plain numbers.
    NumCmp(NumCmp),
    /// `eq` (`false`) or `ne` (`true`) of two plain strings.
    StrEq(bool),
    /// Prefix `!` / `not`.
    Not,
    /// Push a copy of the top value.
    Dup,
    /// Drop the top value.
    Pop,
    /// Pop the top value; continue at op `t` when it is false.
    JumpIfFalse(u16),
    /// Continue at op `t` when the top value is true, keeping it.
    JumpIfTrue(u16),
    /// Continue at op `t`.
    Jump(u16),
    /// Return the top value.
    Ret,
    /// The method call of body op `at` (a `CallMethod`/`CallMethodMut`
    /// with `arity` positional arguments under the receiver) through its
    /// site's call plan: an effect (ADR-22739 S3).
    Call { at: u16, arity: u8, method: Symbol },
    /// `ContainerizePair` before a positional argument: a no-op for any
    /// value but a `Pair`, which stops the run.
    PosArg,
    /// A statement's value is sunk (`SinkPop*`): a plain value or an object
    /// whose class declares no `sink` and that is not a `Failure`.
    Sink,
    /// `ReadonlyParamCellTyped` of the type named by this constant: a no-op
    /// while the type does not itemize its parameters, else a failure.
    RoCell(u32),
    /// `MarkRwArgRefContextCallee` of a method callee: a no-op while no
    /// method of the program binds a positional to the caller's container.
    NoRwBind,
    /// The bare word of this constant, as the site's type-object memo
    /// answers it here; a failure on a miss.
    BareWord(u32),
    /// `.defined` of the top value, for a value whose answer is fixed by its
    /// kind (a code object, a plain value, `Nil`, a core type object).
    Defined,
    /// `CallOnValue` at body op `at`: call the value under `arity` bare
    /// arguments with them (an effect).
    CallValue { at: u16, arity: u8 },
    /// `Class.new(k => v, ...)` at body op `at`, every one of its `arity`
    /// arguments named, through the construction lanes (an effect).
    New { at: u16, arity: u8 },
    /// `$<key>` (the constant `<key>`) on the body's `$/` parameter: the
    /// match's named capture, as `GetCaptureVar` reads it.
    Capture(u32),
    /// `.made` of the top value, a `Match` whose class adds no `made`.
    Made,
    /// `make` of the top value at body op `at`: the `$/` parameter's
    /// `.made` (an effect).
    /// `make`; `chain` is the lexical-import chain its call site checks
    /// first (`LexImportCall`), or `u32::MAX`.
    Make { at: u16, chain: u32 },
    /// `$/.values[k]` of the Match on top of the stack.
    MatchValue(u16),
    /// `@a[$i]`: an `Int` element read of a plain `List`/`Array`.
    Index,
    /// `&!f(args)`: the private code attribute of `self`, called with the
    /// `arity` arguments on top of the stack (the `CallOnCodeVar` at `at`).
    CallAttrCode { at: u16, arity: u8 },
    /// `for ^$n -> $i {`: loop `l` takes the range's end; an empty range
    /// jumps to `end` (`vm_spec_body_loop`).
    ForStart { l: u8, end: u16 },
    /// The end of loop `l`'s body: the next iteration from op `body`, or on.
    ForNext { l: u8, body: u16 },
}

/// A compiled body and its bookkeeping.
#[derive(Debug)]
pub(crate) struct SpecBody {
    pub(super) ops: Box<[SOp]>,
    /// The kinds of the positional arguments the body was compiled for
    /// (`spec_profile::observed_kind`).
    pub(super) entry_tuple: Box<[u32]>,
    /// Per accessor op, the accessor lane's `(layout id << 32) | entry` it
    /// last read through, or 0 (`kernel_accessor_read`'s memo).
    pub(super) accessor_slots: Box<[AtomicU64]>,
    /// The body stores attributes.
    pub(super) stores: bool,
    /// The number of `my` scalars the body declares.
    pub(super) locals: u8,
    /// Per `my` scalar, its local slot in the method's code: where a frame
    /// that continues the body (D4) finds it.
    pub(super) local_slots: Box<[u32]>,
    /// Per op, the body op it starts at, then the body's length: where a
    /// frame continues the body when the op cannot run (D4).
    pub(super) src_ip: Box<[u16]>,
    /// The body calls methods: it runs only where a slot frame can continue
    /// it (`spec_resume_frame_ok`).
    pub(super) has_calls: bool,
    /// What the method's return spec asks of the result.
    pub(super) ret: SpecReturn,
    /// The result kinds (`observed_kind`) the return spec's check passed
    /// for, where the kind alone decides it (`kind_fixes_type_check`), 0
    /// for an empty entry: later results of such a kind skip the check.
    pub(super) ret_kinds: [AtomicU32; 2],
    /// The body's one exit returns `self` (a setter's `...; self`): the
    /// result is the receiver itself and needs no result sharing.
    pub(super) returns_self: bool,
    /// No op makes a call or runs user code (`ops_are_leaf`).
    pub(super) leaf: bool,
    /// The frame's argument gate (`lean_args_ok`) passed for arguments of the
    /// entry kinds, and every entry kind fixes that answer (see
    /// `SpecBody::kinds_fix_arg_gate`): later calls with the tuple skip it.
    pub(super) args_proved: AtomicBool,
    pub(super) bail_streak: AtomicU32,
    pub(super) disabled: AtomicBool,
    /// The routine-table and lexical-import generations, and the import
    /// chain, under which a `Make` op found `make` to be the built-in
    /// (`spec_make_is_builtin`).
    pub(super) make_gate: [AtomicU64; 3],
    /// The body's `for` loops (`vm_spec_body_loop`).
    pub(super) loops: Box<[SpecLoop]>,
}

/// The specialization slot of one method-call plan: compiled at most once,
/// when the method's feedback has settled.
#[derive(Debug, Default)]
pub(crate) struct SpecCell {
    body: std::sync::OnceLock<Option<SpecBody>>,
}

impl SpecCell {
    /// A leaf body has been compiled and is not disabled: a call site may
    /// run it off its operands (`try_method_site_ic_kernel`).
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(crate) fn leaf_ready(&self) -> bool {
        self.get()
            .flatten()
            .is_some_and(|b| b.leaf && !b.disabled.load(std::sync::atomic::Ordering::Relaxed))
    }

    /// The body may still be a ready leaf: compilation was not tried yet
    /// (the method's feedback has not settled), or it gave a ready leaf. A
    /// JIT site arm built before the feedback settles keeps such a plan.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(crate) fn may_become_leaf(&self) -> bool {
        super::vm_spec_tier::spec_tier_enabled() && (self.get().is_none() || self.leaf_ready())
    }

    /// The compiled body, once compilation was tried: `Some(None)` when it
    /// was declined.
    // Cost: O(1).
    #[inline]
    pub(super) fn get(&self) -> Option<Option<&SpecBody>> {
        self.body.get().map(Option::as_ref)
    }

    /// Compile with `f` unless already tried.
    // Cost: O(1) after the first call; the first runs `f`.
    pub(super) fn get_or_compile(&self, f: impl FnOnce() -> Option<SpecBody>) -> Option<&SpecBody> {
        self.body.get_or_init(f).as_ref()
    }
}

impl SpecBody {
    /// Whether the body is a leaf (`ops_are_leaf`).
    // Cost: O(1).
    pub(super) fn is_leaf(&self) -> bool {
        self.leaf
    }

    /// Every entry kind decides the argument gate's answer by itself: a
    /// value of the kind is checked against a parameter's type by its kind
    /// (or, for an instance or type object, its class) alone, with no
    /// contents, wrapper or container to look into. The plan holding the
    /// body is dropped on any type registry write, so the classes stay put.
    // Cost: O(a), a = arguments.
    pub(super) fn kinds_fix_arg_gate(&self) -> bool {
        self.entry_tuple.iter().all(|&k| kind_fixes_type_check(k))
    }

    /// The compiled body of the slot-frame method `def` (declared by `owner`,
    /// compiled as `cc`) whose slot body is `body`, specialized for the
    /// arguments `args`; `None` when an op is outside what S2 compiles.
    // Cost: O(n), n = body ops, once per plan.
    pub(super) fn compile(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        body: &CompiledCode,
        owner: Symbol,
        args: &[Value],
    ) -> Option<Self> {
        let n = body.ops.len();
        let ret = match def.return_type.as_deref() {
            None => SpecReturn::Plain,
            Some("Nil") => SpecReturn::Nil,
            Some(spec) if nominal_return_spec(spec) => SpecReturn::Checked,
            Some(_) => return None,
        };
        if n == 0 || n > MAX_SPEC_OPS {
            return None;
        }
        let plan = def.frame_plan(owner, cc);
        let inv_offset = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
        // An action's `method m($/)`: its one positional is `$/`.
        let match_param = def
            .param_defs
            .iter()
            .filter(|pd| !pd.is_invocant && !pd.named && !pd.slurpy && !pd.double_slurpy)
            .map(|pd| pd.name.as_str())
            .eq(["/"]);
        let mut ops: Vec<SOp> = Vec::with_capacity(n);
        let mut accessors: u16 = 0;
        let mut stored: Vec<u32> = Vec::new();
        // The local slots of the body's `my` scalars, in declaration order:
        // index `k` of `LocalGet(k)`/`LocalSet(k)`.
        let mut declared: Vec<u32> = Vec::new();
        // Per body op, the compiled op it starts at (`None`: folded into the
        // op before it); `n` maps to the end.
        let mut start_of: Vec<Option<u16>> = vec![None; n + 1];
        let mut jumps: Vec<(usize, usize)> = Vec::new();
        // Stack depth along the straight line, and at each pending target.
        let mut depth: usize = 0;
        let mut max_depth: usize = 0;
        let mut at_target: Vec<(usize, usize)> = Vec::new();
        let mut live = true;
        let mut src_ip: Vec<u16> = Vec::with_capacity(n + 1);
        let mut loops: Vec<SpecLoop> = Vec::new();
        // The loop whose body is being compiled, and its end.
        let mut open_loop: Option<(usize, usize)> = None;
        let mut i = 0usize;
        while i < n {
            start_of[i] = Some(u16::try_from(ops.len()).ok()?);
            let at = u16::try_from(i).ok()?;
            if !super::vm_method_kernel_stack::join_depths(&mut at_target, i, &mut depth, &mut live)
            {
                return None;
            }
            let op = &body.ops[i];
            // `$/.values[k]`: three body ops as one.
            let fused = match_value_at(body, i, match_param);
            let s = match op {
                _ if let Some(k) = fused => SOp::MatchValue(k),
                // `for ^$n -> $i {`: one loop at a time, entered only here.
                OpCode::UptoRange
                    if open_loop.is_none()
                        && loops.len() < MAX_SPEC_LOOPS
                        && declared.len() < MAX_SPEC_LOCALS
                        && let Some((param, end)) = for_loop_shape(body, i)
                        && loop_param_local_ok(&plan.locals, param)
                        && !declared.contains(&param)
                        && !at_target.iter().any(|(t, _)| *t > i && *t <= end) =>
                {
                    declared.push(param);
                    let l = loops.len();
                    loops.push(SpecLoop {
                        loop_ip: u32::try_from(i + 1).ok()?,
                        body_end: u32::try_from(end).ok()?,
                        param: u8::try_from(declared.len() - 1).ok()?,
                        depth: u8::try_from(depth.checked_sub(1)?).ok()?,
                        first: u16::try_from(ops.len() + 1).ok()?,
                        next: 0,
                    });
                    open_loop = Some((l, end));
                    jumps.push((ops.len(), end + 1));
                    SOp::ForStart {
                        l: u8::try_from(l).ok()?,
                        end: 0,
                    }
                }
                OpCode::RestoreForParam if open_loop.is_some_and(|(_, end)| end == i) => {
                    let (l, _) = open_loop.take()?;
                    let lp = loops.get_mut(l)?;
                    if depth != usize::from(lp.depth) {
                        return None;
                    }
                    lp.next = u16::try_from(ops.len()).ok()?;
                    SOp::ForNext {
                        l: u8::try_from(l).ok()?,
                        body: lp.first,
                    }
                }
                OpCode::LoadConst(idx) => {
                    body.constants.get(*idx as usize)?;
                    SOp::Const(*idx)
                }
                OpCode::LoadNil => SOp::Nil,
                OpCode::GetLocal(idx) if declared.contains(idx) => {
                    SOp::LocalGet(local_index(&declared, *idx)?)
                }
                OpCode::GetLocal(idx) => match plan.locals.get(*idx as usize)? {
                    LocalInit::Param(p) => {
                        SOp::Param(u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?)
                    }
                    LocalInit::Invocant => SOp::SelfValue,
                    _ if super::vm_method_slot_frame::slot_attr_read(cc, *idx as usize) => {
                        SOp::Attr(*idx)
                    }
                    _ => return None,
                },
                // A generated accessor of the value just read
                // (`$!right.rank`, `$other.x`, `self.x`).
                OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                } if !is_builtin_answer(body.const_sym(*name_idx)) => {
                    accessors += 1;
                    SOp::Accessor(body.const_sym(*name_idx), accessors - 1)
                }
                // The same on a variable (`$!right.rank` in the method's own
                // code): a generated accessor writes nothing back.
                OpCode::CallMethodMut {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                    named_spec_idx: None,
                    ..
                } if !is_builtin_answer(body.const_sym(*name_idx)) => {
                    accessors += 1;
                    SOp::Accessor(body.const_sym(*name_idx), accessors - 1)
                }
                // `my $x`: a plain scalar of this body, no type, no dynamic
                // name. Nothing outside the body can name it (a body admits
                // no closure, EVAL or symbolic lookup), so it lives in the
                // run's own locals.
                OpCode::SetVarDynamic {
                    dynamic: false,
                    local_slot: Some(slot),
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    ..
                } if matches!(
                    plan.locals.get(*slot as usize),
                    Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
                ) && body
                    .locals
                    .get(*slot as usize)
                    .is_some_and(|name| plain_scalar_name(name))
                    && !declared.contains(slot)
                    && declared.len() < MAX_SPEC_LOCALS =>
                {
                    declared.push(*slot);
                    i += 1;
                    continue;
                }
                OpCode::SetLocalDecl {
                    slot,
                    typechecked: false,
                    ..
                } if declared.contains(slot) => SOp::LocalSet(local_index(&declared, *slot)?),
                // A method call with positional arguments, or a private
                // method call (`self!m(...)`), through its site's plan.
                OpCode::CallMethodMut {
                    name_idx,
                    arity,
                    target_slot,
                    modifier_idx,
                    quoted: false,
                    named_spec_idx: None,
                    ..
                } if (*arity > 0 || modifier_idx.is_some())
                    && target_slot.is_none_or(|t| body.local_attr_key(t as usize).is_none()) =>
                {
                    call_op(body, i, *name_idx, *modifier_idx, *arity)?
                }
                OpCode::CallMethod {
                    name_idx,
                    arity,
                    modifier_idx,
                    quoted: false,
                    ..
                } if *arity > 0 || modifier_idx.is_some() => {
                    call_op(body, i, *name_idx, *modifier_idx, *arity)?
                }
                OpCode::ContainerizePair => SOp::PosArg,
                OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..) => SOp::Sink,
                OpCode::MarkArrayShareSource(_) => SOp::NoArrayShare,
                // `$!a = e`: the readonly check of a private scalar attribute,
                // which a method's own attributes never fail (`$!a` is
                // writable in its class), then its store.
                // `$x = e` on the body's own `my`.
                OpCode::CheckReadOnly(_)
                    if matches!(body.ops.get(i + 1),
                        Some(OpCode::SetLocal(idx)) if declared.contains(idx)) =>
                {
                    let Some(OpCode::SetLocal(idx)) = body.ops.get(i + 1) else {
                        return None;
                    };
                    i += 1;
                    SOp::LocalSet(local_index(&declared, *idx)?)
                }
                OpCode::CheckReadOnly(_) => match body.ops.get(i + 1) {
                    Some(OpCode::SetLocal(idx))
                        if matches!(cc.local_attr_key(*idx as usize), Some((_, true, '$')))
                            && cc.local_sym(*idx as usize).is_some()
                            && body.locals.get(*idx as usize).is_some_and(|name| {
                                !crate::runtime::atomic_names::atomic_name_possible(name)
                            })
                            && !stored.contains(idx)
                            && stored.len() < MAX_SPEC_STORES =>
                    {
                        stored.push(*idx);
                        i += 1;
                        SOp::AttrStore(*idx)
                    }
                    _ => return None,
                },
                OpCode::DerefContainer => SOp::Decont,
                OpCode::Add => SOp::Arith(b'+'),
                OpCode::Sub => SOp::Arith(b'-'),
                OpCode::Mul => SOp::Arith(b'*'),
                OpCode::NumEq => SOp::NumCmp(NumCmp::Eq),
                OpCode::NumNe => SOp::NumCmp(NumCmp::Ne),
                OpCode::NumLt => SOp::NumCmp(NumCmp::Lt),
                OpCode::NumLe => SOp::NumCmp(NumCmp::Le),
                OpCode::NumGt => SOp::NumCmp(NumCmp::Gt),
                OpCode::NumGe => SOp::NumCmp(NumCmp::Ge),
                OpCode::StrEq => SOp::StrEq(false),
                OpCode::StrNe => SOp::StrEq(true),
                OpCode::Not => SOp::Not,
                OpCode::Dup => SOp::Dup,
                OpCode::Pop => SOp::Pop,
                OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) | OpCode::Jump(t) => {
                    let t = super::vm_method_slot_frame::forward_target(*t, i, n)?;
                    // A jump out of a loop's body (`last`) is not compiled.
                    if open_loop.is_some_and(|(_, end)| t > end) {
                        return None;
                    }
                    jumps.push((ops.len(), t));
                    match op {
                        OpCode::JumpIfFalse(_) => SOp::JumpIfFalse(0),
                        OpCode::JumpIfTrue(_) => SOp::JumpIfTrue(0),
                        _ => SOp::Jump(0),
                    }
                }
                // As the body's last op its value is the result anyway.
                OpCode::Return if i + 1 == n => {
                    i += 1;
                    continue;
                }
                OpCode::Return if depth == 1 => SOp::Ret,
                _ if let Some(s) = guard_op(body, op, i) => s,
                _ if let Some(s) = action_op(body, op, (i, match_param)) => s,
                // `make`'s argument marker: `make` binds its argument raw,
                // and the value is all a compiled `Make` takes.
                _ if folds_into_make(body, op, (i, match_param)) => {
                    i += 1;
                    continue;
                }
                _ => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] declined at op {i}: {op:?}");
                    }
                    return None;
                }
            };
            let (takes, gives) = stack_effect(s);
            depth = depth.checked_sub(takes)? + gives;
            max_depth = max_depth.max(depth);
            match s {
                SOp::JumpIfFalse(_) | SOp::JumpIfTrue(_) | SOp::Jump(_) | SOp::ForStart { .. } => {
                    let (_, t) = *jumps.last()?;
                    match at_target.iter().find(|(at, _)| *at == t) {
                        Some(&(_, d)) if d != depth => return None,
                        Some(_) => {}
                        None => at_target.push((t, depth)),
                    }
                    if matches!(s, SOp::Jump(_)) {
                        live = false;
                    }
                }
                SOp::Ret => live = false,
                _ => {}
            }
            ops.push(s);
            src_ip.push(at);
            i += match s {
                _ if fused.is_some() => 3,
                // The `ForLoop` op is part of `ForStart`.
                SOp::ForStart { .. } => 2,
                _ => 1,
            };
        }
        if open_loop.is_some() {
            return None;
        }
        src_ip.push(u16::try_from(n).ok()?);
        start_of[n] = Some(u16::try_from(ops.len()).ok()?);
        if !super::vm_method_kernel_stack::join_depths(&mut at_target, n, &mut depth, &mut live)
            || !at_target.is_empty()
            || (live && depth != 1)
            || max_depth > MAX_SPEC_STACK
        {
            if super::vm_spec_tier::spec_tier_why() {
                eprintln!("[mutsu spec-tier] declined at the end: depth {depth}, max {max_depth}");
            }
            return None;
        }
        for &(at, t) in &jumps {
            let to = start_of[t]?;
            ops[at] = match ops[at] {
                SOp::ForStart { l, .. } => SOp::ForStart { l, end: to },
                SOp::JumpIfFalse(_) => SOp::JumpIfFalse(to),
                SOp::JumpIfTrue(_) => SOp::JumpIfTrue(to),
                _ => SOp::Jump(to),
            };
        }
        let has_calls = ops.iter().any(|s| {
            matches!(
                s,
                SOp::Call { .. }
                    | SOp::CallValue { .. }
                    | SOp::CallAttrCode { .. }
                    | SOp::New { .. }
            )
        });
        let rets = ops.iter().filter(|s| matches!(s, SOp::Ret)).count();
        let returns_self = jumps.is_empty()
            && match ops.as_slice() {
                [.., SOp::SelfValue, SOp::Ret] => rets == 1,
                [.., SOp::SelfValue] => rets == 0,
                _ => false,
            };
        let leaf = ops_are_leaf(&ops);
        Some(SpecBody {
            returns_self,
            leaf,
            ops: ops.into_boxed_slice(),
            entry_tuple: args
                .iter()
                .map(crate::opcode::spec_profile::observed_kind)
                .collect(),
            accessor_slots: (0..accessors).map(|_| AtomicU64::new(0)).collect(),
            stores: !stored.is_empty(),
            locals: u8::try_from(declared.len()).ok()?,
            local_slots: declared.clone().into_boxed_slice(),
            src_ip: src_ip.into_boxed_slice(),
            has_calls,
            ret,
            ret_kinds: [AtomicU32::new(0), AtomicU32::new(0)],
            args_proved: AtomicBool::new(false),
            bail_streak: AtomicU32::new(0),
            disabled: AtomicBool::new(false),
            make_gate: std::array::from_fn(|_| AtomicU64::new(u64::MAX)),
            loops: loops.into_boxed_slice(),
        })
    }

    /// The ops that may bail: S2's guards (ADR-22739 D3).
    // Cost: O(n), n = ops.
    pub(super) fn guard_count(&self) -> u64 {
        self.ops.iter().filter(|s| is_guard(**s)).count() as u64 + u64::from(self.stores)
    }
}
