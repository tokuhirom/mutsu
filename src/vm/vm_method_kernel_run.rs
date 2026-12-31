//! Running a method kernel (`vm_method_kernel`): the per-entry gates, the
//! straight-line evaluation, and the reads and self-calls it makes.

use super::vm_method_kernel::{KERNEL_STACK, KOp, MAX_BAIL_STREAK, MethodKernel};
use super::vm_method_kernel_object::StoreBuf;
use super::vm_method_kernel_value::{self as kv, KV};
use super::*;
use std::sync::atomic::Ordering::Relaxed;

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
            || super::vm_jit::user_infix_declared()
            || self.dispatch.compiled_bodies_miss_a_wrap()
        {
            return None;
        }
        self.run_method_kernel_counted(kernel, body, receiver, args, false)
    }

    /// [`Self::try_method_kernel`] for a caller that has already proved the
    /// process-wide gates clear through the specialization gate epoch
    /// (`crate::spec_gate`; the direct arms of `vm_jit_site_arm`) and checked
    /// `kernels_on`: no user infix operator (so no `infix:<~>` override, in a
    /// lexical scope or not), no wrapped routine.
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
                    stack[sp] = match self.kernel_accessor_read(
                        &kernel.accessor_slots,
                        memo,
                        &target,
                        name,
                    ) {
                        AccessorRead::Value(v) => v,
                        AccessorRead::NotHeld | AccessorRead::Bail => return None,
                    };
                    sp += 1;
                }
                KOp::AttrElems(idx) => {
                    stack[sp] = self.kernel_attr_elems(body, idx as usize, receiver)?;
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
                    // The object itself, also when a `$` holds it as one item.
                    stack[sp] = if receiver.instance_is_itemized() {
                        KV::of(&receiver.clone().with_instance_itemized(false))?
                    } else {
                        KV::of(receiver)?
                    };
                    sp += 1;
                }
                KOp::ParamAccessor(i, name, memo) => {
                    stack[sp] = match self.kernel_accessor_read(
                        &kernel.accessor_slots,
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
                    stack[sp] = match self.kernel_accessor_read(
                        &kernel.accessor_slots,
                        memo,
                        receiver,
                        name,
                    ) {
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
                KOp::Nil => {
                    stack[sp] = KV::U(Value::NIL);
                    sp += 1;
                }
                KOp::Ret => return Some(std::mem::replace(&mut stack[sp - 1], KV::I(0))),
                KOp::Bail => return None,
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

    /// What the `~` operator's plain-operand path requires besides plain
    /// operands (`Interpreter::infix_concat`): no user `infix:<~>` in scope.
    // Cost: O(1) while no operator is declared or imported.
    fn kernel_concat_ok(&self) -> bool {
        !self.plain_infix_override("infix:<~>")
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
        if self.types.method_wrapped_on(class_name, name) {
            return None;
        }
        let plan = self.method_call_plan_lookup(&(class_name, name, Vec::new()))??;
        let (Some(kernel), Some(body)) = (&plan.kernel, plan.kernel_body.as_deref()) else {
            return None;
        };
        // A guarded plan replays only past its guard, and this call supplies
        // no omitted argument.
        if plan.where_guard.is_some() || plan.per_call_args {
            return None;
        }
        // The per-call checks `run_method_call_plan` makes before its kernel
        // that a self-call does not already satisfy: the receiver
        // and the slot-frame entry state are the caller's.
        if !plan.lean
            || plan.private
            || plan.container_params
            || plan.named_slurpy
            || kernel.disabled.load(Relaxed)
        {
            return None;
        }
        let answer = self.run_method_kernel(kernel, body, receiver, &[], depth + 1, folded);
        // A callee whose own frame has not run on this layout has cold
        // attribute sites. A kernel only reads, so it can start over.
        if answer.is_none() && super::vm_attr_site::warm_kernel_sites(&plan, kernel, body, receiver)
        {
            return self.run_method_kernel(kernel, body, receiver, &[], depth + 1, folded);
        }
        answer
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
    /// in the accessor-slot `memo` of `memos` (a kernel's or a compiled
    /// body's, `vm_spec_body`).
    // Cost: O(1); a memo miss costs one lane probe.
    pub(super) fn kernel_accessor_read(
        &mut self,
        memos: &[std::sync::atomic::AtomicU64],
        memo: u16,
        target: &Value,
        name: Symbol,
    ) -> AccessorRead {
        let Some(crate::value::InstancePeek { attributes, .. }) = target.as_instance() else {
            return AccessorRead::Bail;
        };
        let Some(cell) = memos.get(memo as usize) else {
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

pub(super) use super::vm_method_kernel_stack::kernels_on;
