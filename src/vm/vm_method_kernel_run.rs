//! Running a method kernel (`vm_method_kernel`): the per-entry gates, the
//! straight-line evaluation, and the reads and self-calls it makes.

use super::vm_method_kernel::{KERNEL_STACK, KOp, MAX_BAIL_STREAK, MAX_KERNEL_STORES, MethodKernel};
use super::vm_method_kernel_value::{self as kv, KV};
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// The attribute stores a phase-step kernel has buffered (ADR-22710 D2), in
/// body order: `(local slot, value)`.
pub(super) struct StoreBuf {
    pub(super) len: usize,
    pub(super) items: [(u32, KV); MAX_KERNEL_STORES],
}

impl StoreBuf {
    pub(super) fn new() -> Self {
        Self {
            len: 0,
            items: std::array::from_fn(|_| (u32::MAX, KV::I(0))),
        }
    }

    /// The value buffered for local slot `idx`, if the body stored it.
    // Cost: O(s), s = stores so far (at most `MAX_KERNEL_STORES`).
    fn get(&self, idx: u32) -> Option<&KV> {
        self.items[..self.len]
            .iter()
            .find(|(slot, _)| *slot == idx)
            .map(|(_, v)| v)
    }
}

/// How deep a kernel may run the kernels of its receiver's leaf methods
/// (`full-info` → `describe` is one level).
const MAX_SELF_CALL_DEPTH: u8 = 2;

impl Interpreter {
    /// Run `kernel` for a planned call on `receiver` with `args`, whose slot
    /// body is `body`. `Some(value)`: the call's result. `None`: the kernel
    /// bailed or may not run, nothing was changed, and the caller runs the
    /// call on the slot frame.
    // Cost: O(n), n = kernel ops including those of the leaf kernels it
    // runs, each O(1) (an accessor read is one lane probe, a self-call one
    // plan-table probe) except `~`, O(length).
    pub(super) fn try_method_kernel(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
    ) -> Option<Value> {
        if kernel.disabled.load(Relaxed)
            || !kernels_on()
            || super::vm_jit::USER_INFIX_DECLS.load(Relaxed) != 0
            || self.dispatch.any_routine_rewrapped()
        {
            return None;
        }
        self.run_method_kernel_counted(kernel, body, receiver, args, false)
    }

    /// [`Self::try_method_kernel`] for a caller that has already proved the
    /// process-wide gates clear through the specialization gate epoch
    /// (`crate::spec_gate`; the direct arms of `vm_jit_site_arm`) and checked
    /// `kernels_on`: no user infix operator (so no `infix:<~>` override, in a
    /// lexical scope or not), no user `^find_method`, no wrapped routine.
    /// Only the kernel's own disable latch is left to ask.
    // Cost: as `try_method_kernel`.
    #[cfg(feature = "jit")]
    pub(super) fn try_method_kernel_folded(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
    ) -> Option<Value> {
        if kernel.disabled.load(Relaxed) {
            return None;
        }
        self.run_method_kernel_counted(kernel, body, receiver, args, true)
    }

    /// Run `kernel` and keep its bail streak. `folded`: the process gates
    /// (`kernel_concat_ok` among them) are already proved clear.
    // Cost: see `try_method_kernel`.
    fn run_method_kernel_counted(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        folded: bool,
    ) -> Option<Value> {
        match self.run_method_kernel(kernel, body, receiver, args, 0, folded) {
            Some(value) => {
                kernel.bail_streak.store(0, Relaxed);
                Some(value.into_value())
            }
            None => {
                if kernel.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_BAIL_STREAK {
                    kernel.disabled.store(true, Relaxed);
                }
                None
            }
        }
    }

    /// Run `kernel` on a stack sized to its [`MethodKernel::stack_need`].
    // Cost: see `try_method_kernel`.
    fn run_method_kernel(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        depth: u8,
        folded: bool,
    ) -> Option<KV> {
        if kernel.numeric {
            return self
                .run_numeric_kernel(kernel, body, receiver, args, depth, folded)
                .map(super::vm_method_kernel_value::Num::kv);
        }
        if kernel.concats && !folded && !self.kernel_concat_ok() {
            return None;
        }
        match kernel.stack_need {
            0..=4 => {
                self.run_method_kernel_on::<4>(kernel, body, receiver, args, (depth, folded), None)
            }
            5..=8 => {
                self.run_method_kernel_on::<8>(kernel, body, receiver, args, (depth, folded), None)
            }
            _ => self.run_method_kernel_on::<KERNEL_STACK>(
                kernel,
                body,
                receiver,
                args,
                (depth, folded),
                None,
            ),
        }
    }

    /// The evaluation itself, on an `N`-slot stack; `N` is at least the
    /// kernel's `stack_need`, which `MethodKernel::compile` computed from
    /// these very ops.
    // Cost: see `try_method_kernel`.
    pub(super) fn run_method_kernel_on<const N: usize>(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        (depth, folded): (u8, bool),
        mut stores: Option<&mut StoreBuf>,
    ) -> Option<KV> {
        let mut stack: [KV; N] = std::array::from_fn(|_| KV::I(0));
        let mut sp = 0usize;
        let ops = &kernel.ops;
        let mut pc = 0usize;
        // Every jump goes forward (`MethodKernel::compile`), so this ends.
        while let Some(op) = ops.get(pc) {
            pc += 1;
            match *op {
                KOp::Int(v) => {
                    stack[sp] = KV::I(v);
                    sp += 1;
                }
                KOp::Num(f) => {
                    stack[sp] = KV::F(f);
                    sp += 1;
                }
                KOp::Str(idx) => {
                    stack[sp] = KV::S(kernel.strs.get(idx as usize)?.clone());
                    sp += 1;
                }
                KOp::Param(i) => {
                    stack[sp] = KV::of(args.get(i as usize)?)?;
                    sp += 1;
                }
                KOp::Attr(idx) => {
                    stack[sp] = match stores.as_deref().and_then(|b| b.get(idx)) {
                        Some(stored) => stored.clone(),
                        None => self.kernel_attr_read(body, idx as usize, receiver)?,
                    };
                    sp += 1;
                }
                KOp::AttrAccessor(idx, name, memo) => {
                    let target = match stores.as_deref().and_then(|b| b.get(idx)) {
                        Some(stored) => stored.clone(),
                        None => self.kernel_attr_read(body, idx as usize, receiver)?,
                    };
                    let KV::O(target) = target else {
                        return None;
                    };
                    stack[sp] = match self.kernel_accessor_read(kernel, memo, &target, name) {
                        AccessorRead::Value(v) => v,
                        AccessorRead::NotHeld | AccessorRead::Bail => return None,
                    };
                    sp += 1;
                }
                KOp::AttrStore(idx) => {
                    let buf = stores.as_deref_mut()?;
                    sp -= 1;
                    let value = std::mem::replace(&mut stack[sp], KV::I(0));
                    *buf.items.get_mut(buf.len)? = (idx, value);
                    buf.len += 1;
                }
                KOp::SelfValue => {
                    stack[sp] = KV::of(receiver)?;
                    sp += 1;
                }
                KOp::ParamAccessor(i, name, memo) => {
                    stack[sp] = match self.kernel_accessor_read(
                        kernel,
                        memo,
                        args.get(i as usize)?,
                        name,
                    ) {
                        AccessorRead::Value(v) => v,
                        AccessorRead::NotHeld | AccessorRead::Bail => return None,
                    };
                    sp += 1;
                }
                KOp::SelfMethod(name, memo) => {
                    stack[sp] = match self.kernel_accessor_read(kernel, memo, receiver, name) {
                        AccessorRead::Value(v) => v,
                        AccessorRead::NotHeld => {
                            self.kernel_self_call(name, receiver, depth, folded)?
                        }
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
                    stack[sp - 1] = kv::arith(sym, &stack[sp - 1], &stack[sp])?;
                }
                KOp::ConcatN(n) => {
                    let base = sp - usize::from(n);
                    stack[base] = kv::concat_n(&mut stack[base..sp])?;
                    sp = base + 1;
                }
                KOp::New(c, n) => {
                    let base = sp - usize::from(n);
                    let ctor = kernel.ctors.get(usize::from(c))?;
                    let object = self.kernel_construct(body, ctor, &mut stack[base..sp])?;
                    stack[base] = KV::O(object);
                    sp = base + 1;
                }
                KOp::Negate => {
                    stack[sp - 1] = kv::negate(&stack[sp - 1])?;
                }
                KOp::MaxMin(is_max) => {
                    if !self.kernel_core_minmax_ok(kernel, is_max) {
                        return None;
                    }
                    sp -= 1;
                    let take_right = match (&stack[sp - 1], &stack[sp]) {
                        (KV::I(a), KV::I(b)) => {
                            if is_max {
                                b > a
                            } else {
                                b < a
                            }
                        }
                        (KV::F(a), KV::F(b)) if !a.is_nan() && !b.is_nan() => {
                            if is_max {
                                b > a
                            } else {
                                b < a
                            }
                        }
                        _ => return None,
                    };
                    let right = std::mem::replace(&mut stack[sp], KV::I(0));
                    if take_right {
                        stack[sp - 1] = right;
                    }
                }
                KOp::NumCmp(cmp) => {
                    sp -= 1;
                    stack[sp - 1] = kv::num_cmp(cmp, &stack[sp - 1], &stack[sp])?;
                }
                KOp::StrEq(negate) => {
                    sp -= 1;
                    stack[sp - 1] = kv::str_eq(&stack[sp - 1], &stack[sp], negate)?;
                }
                KOp::Not => {
                    stack[sp - 1] = KV::B(!self.kernel_truthy(&stack[sp - 1])?);
                }
                KOp::Defined => {
                    stack[sp - 1] = match &stack[sp - 1] {
                        KV::O(object) => {
                            KV::B(self.kernel_object_answer(object, crate::sym!("defined"))?)
                        }
                        KV::U(_) => KV::B(false),
                        _ => KV::B(true),
                    };
                }
                KOp::Dup => {
                    stack[sp] = stack[sp - 1].clone();
                    sp += 1;
                }
                KOp::Pop => {
                    sp -= 1;
                    stack[sp] = KV::I(0);
                }
                KOp::JumpIfFalse(t) => {
                    sp -= 1;
                    let cond = std::mem::replace(&mut stack[sp], KV::I(0));
                    if !self.kernel_truthy(&cond)? {
                        pc = usize::from(t);
                    }
                }
                KOp::JumpIfTrue(t) => {
                    if self.kernel_truthy(&stack[sp - 1])? {
                        pc = usize::from(t);
                    }
                }
                KOp::Jump(t) => {
                    pc = usize::from(t);
                }
                KOp::PowConst(k) => {
                    stack[sp - 1] = kv::pow_const(&stack[sp - 1], k)?;
                }
                KOp::Sqrt => {
                    stack[sp - 1] = kv::sqrt(&stack[sp - 1])?;
                }
            }
        }
        Some(std::mem::replace(&mut stack[0], KV::I(0)))
    }

    /// A kernel value's truth as `eval_truthy` answers it: a built-in
    /// value's own ([`KV::truthy`]), and a plain object's through
    /// [`Self::kernel_object_answer`]. A class's `defined` does not decide its
    /// truth (rakudo's instances boolify through `Bool` alone).
    // Cost: O(1); an object adds one memoized probe.
    fn kernel_truthy(&mut self, v: &KV) -> Option<bool> {
        match v {
            KV::O(object) => self.kernel_object_answer(object, crate::symbol::wk::bool_method()),
            _ => v.truthy(),
        }
    }

    /// `object.Bool` or `object.defined` (`method`) for a plain object whose
    /// class cannot resolve `method` to a method of its own: no level of its
    /// MRO declares it and no composed built-in role answers it
    /// (`class_may_declare_method`, the probe `instance_truthy` skips its
    /// resolution on). Then both are `Mu`'s: the object's raw truth, as
    /// `instance_truthy` answers it there, and `True`. `None` (a bail) for a
    /// class that may declare it, and for a `Failure`, whose answers are its
    /// own.
    // Cost: O(1) on the probe memo's hit.
    fn kernel_object_answer(&mut self, object: &Value, method: Symbol) -> Option<bool> {
        let Some(class) = object.plain_instance_class() else {
            return self.kernel_type_object_answer(object, method);
        };
        if crate::value::failure_class::is_failure_class(class) {
            return None;
        }
        // A mixin type composed on another thread is registered first, as
        // `instance_truthy` does before its probe.
        self.adopt_published_mixin(class.as_str());
        if self.class_may_declare_method(class, method) {
            return None;
        }
        Some(method == crate::sym!("defined") || object.truthy())
    }

    /// [`Self::kernel_object_answer`] for a user type object: undefined and
    /// false unless its class can resolve `method` to a method of its own (a
    /// role's type object boolifies through `Mu` whatever the role declares,
    /// as `eval_truthy` answers it).
    // Cost: O(1) on the probe memo's hit.
    fn kernel_type_object_answer(&mut self, object: &Value, method: Symbol) -> Option<bool> {
        let ValueView::Package(name) = object.view() else {
            return None;
        };
        if name.with_str(|s| s.contains("+{")) {
            return None;
        }
        let is_role = self.types.registry().roles.contains_key(name.as_str());
        if is_role && method != crate::sym!("defined") {
            return Some(false);
        }
        self.adopt_published_mixin(name.as_str());
        if self.class_may_declare_method(name, method) {
            return None;
        }
        Some(false)
    }

    /// What the `~` operator's plain-operand path requires besides plain
    /// operands (`Interpreter::infix_concat`): no user `^find_method` and no
    /// user `infix:<~>` in scope.
    // Cost: O(1) while no operator is declared or imported.
    fn kernel_concat_ok(&self) -> bool {
        !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.user_infix_override("infix:<~>")
    }

    /// `receiver.name()` as the kernel of the leaf method the method-call
    /// plan table holds for `(receiver's class, name, no arguments)`: the
    /// plan the dispatch tail decided for exactly that call, under the
    /// current registry. `None` (a bail) when there is no such plan, the
    /// plan has no kernel or takes a frame per-call checks a kernel skips, the
    /// method was ever wrapped, or the leaf chain is too deep.
    // Cost: O(1) for the plan-table probe, plus the callee kernel's ops.
    pub(super) fn kernel_self_call(
        &mut self,
        name: Symbol,
        receiver: &Value,
        depth: u8,
        folded: bool,
    ) -> Option<KV> {
        if depth >= MAX_SELF_CALL_DEPTH {
            return None;
        }
        let ValueView::Instance { class_name, .. } = receiver.view() else {
            return None;
        };
        if self.types.registry().method_sym_ever_wrapped(name) {
            return None;
        }
        let plan = self.method_call_plan_lookup(&(class_name, name, Vec::new()))??;
        let (Some(kernel), Some(body)) = (&plan.kernel, plan.kernel_body.as_deref()) else {
            return None;
        };
        // A guarded plan replays only past its guard.
        if plan.where_guard.is_some() {
            return None;
        }
        // The per-call checks `run_method_call_plan` makes before its kernel
        // that a self-call does not already satisfy: the receiver (and so its
        // alias metadata) and the slot-frame entry state are the caller's.
        if !plan.lean
            || plan.private
            || plan.container_params
            || plan.named_slurpy
            || kernel.disabled.load(Relaxed)
        {
            return None;
        }
        self.run_method_kernel(kernel, body, receiver, &[], depth + 1, folded)
    }

    /// The receiver's scalar attribute behind local slot `idx` of `body`,
    /// from the body's attribute-site cache (filled by the slot frame's own
    /// reads); `None` when the site is cold, holds another layout or the
    /// attribute is not a plain `Int`/`Num`/`Str`.
    // Cost: O(1).
    pub(super) fn kernel_attr_read(
        &self,
        body: &CompiledCode,
        idx: usize,
        receiver: &Value,
    ) -> Option<KV> {
        let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
        let ValueView::Instance { attributes, .. } = receiver.view() else {
            return None;
        };
        // A leaf read (`peek`): nothing here can write through the object.
        attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            // Read in place: `KV::of` looks through the one container a
            // scalar attribute holds, as `deref_container` would.
            KV::of(map.slot_vivify(slot)?)
        })
    }

    /// `target.name` when that is the generated accessor's plain read the
    /// accessor lane holds for `target`'s layout. The lane entry is memoized
    /// in the kernel's accessor-slot `memo`.
    // Cost: O(1); a memo miss costs one lane probe.
    pub(super) fn kernel_accessor_read(
        &mut self,
        kernel: &MethodKernel,
        memo: u16,
        target: &Value,
        name: Symbol,
    ) -> AccessorRead {
        let Some(crate::value::InstancePeek { attributes, .. }) = target.as_instance() else {
            return AccessorRead::Bail;
        };
        let Some(cell) = kernel.accessor_slots.get(memo as usize) else {
            return AccessorRead::Bail;
        };
        // The memo hit is a leaf read (`peek`): nothing in it can write
        // through the object. A miss hands back the layout id.
        let word = cell.load(Relaxed);
        let hit = attributes.peek(|map| {
            let layout_id = map.layout().map(|l| l.id())?;
            if word != 0 && (word >> 32) as u32 == layout_id {
                if map.has_undeclared() {
                    return Some(Err(AccessorRead::Bail));
                }
                let slot = super::vm_accessor_lane::accessor_lane_slot_index(word as u32);
                return Some(Err(AccessorRead::of(
                    map.slot_vivify(slot).and_then(KV::of),
                )));
            }
            Some(Ok(layout_id))
        });
        let layout_id = match hit {
            None => return AccessorRead::Bail,
            Some(Err(read)) => return read,
            Some(Ok(layout_id)) => layout_id,
        };
        if self.caches.accessor_lane.is_empty() {
            return AccessorRead::NotHeld;
        }
        self.refresh_method_caches_for_generation();
        let Some(entry) = self.caches.accessor_lane.get(&(layout_id, name)).copied() else {
            return AccessorRead::NotHeld;
        };
        cell.store((u64::from(layout_id) << 32) | u64::from(entry), Relaxed);
        AccessorRead::of(
            self.accessor_lane_read(target, layout_id, entry)
                .as_ref()
                .and_then(KV::of),
        )
    }
}

/// The outcome of a kernel's accessor read.
pub(super) enum AccessorRead {
    /// The generated accessor's value.
    Value(KV),
    /// The accessor lane holds no generated accessor of that name for the
    /// target's layout: a self-call may still be a leaf method.
    NotHeld,
    /// The read cannot be answered by a kernel.
    Bail,
}

impl AccessorRead {
    // Cost: O(1).
    fn of(v: Option<KV>) -> Self {
        v.map_or(AccessorRead::Bail, AccessorRead::Value)
    }
}

/// Whether kernels may run at all (`vm_kernel::kernels_enabled`).
// Cost: O(1).
#[inline]
pub(super) fn kernels_on() -> bool {
    #[cfg(feature = "jit")]
    {
        super::vm_kernel::kernels_enabled()
    }
    #[cfg(not(feature = "jit"))]
    {
        false
    }
}
