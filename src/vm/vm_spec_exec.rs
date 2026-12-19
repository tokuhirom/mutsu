//! The executor of a compiled body of the specializing tier (`vm_spec_body`,
//! ADR-22739).
//!
//! Every op checks what it needs before it takes its operands off the stack,
//! so an op that cannot run leaves the run exactly where the body's own op
//! would start. Before the body's first effect (a method call, and the
//! commit of the attribute stores buffered until then) that is a *bail*:
//! nothing changed, and the call reruns on its frame. After it, the run
//! *stops* (D4): its value stack and `my` values go to a slot frame that
//! continues the body at that op (`SpecResume`).

use super::vm_method_kernel_run::AccessorRead;
use super::vm_method_kernel_value::{self as kv, KV};
use super::vm_spec_body::{MAX_SPEC_LOCALS, MAX_SPEC_STACK, SOp, SpecBody};
use super::vm_spec_body_loop::LoopRun;
use super::vm_spec_run::{SpecResume, SpecStores};
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;

/// The operand stack of one run: a fixed array, as a body's depth is
/// bounded at compile time (`MAX_SPEC_STACK`), so a run allocates nothing.
/// Slots past `len` hold `Nil`, which owns nothing: only the live prefix is
/// dropped (`Drop`), not the whole array.
pub(super) struct SpecStack {
    len: usize,
    items: std::mem::ManuallyDrop<[Value; MAX_SPEC_STACK]>,
}

impl Drop for SpecStack {
    // Cost: O(len).
    fn drop(&mut self) {
        let len = self.len;
        for v in self.items.iter_mut().take(len) {
            *v = Value::NIL;
        }
    }
}

impl SpecStack {
    // Cost: O(1).
    fn new() -> Self {
        Self {
            len: 0,
            items: std::mem::ManuallyDrop::new(std::array::from_fn(|_| Value::NIL)),
        }
    }

    // Cost: O(1).
    pub(super) fn push(&mut self, v: Value) -> Option<()> {
        *self.items.get_mut(self.len)? = v;
        self.len += 1;
        Some(())
    }

    // Cost: O(1).
    pub(super) fn pop(&mut self) -> Option<Value> {
        self.len = self.len.checked_sub(1)?;
        Some(std::mem::replace(&mut self.items[self.len], Value::NIL))
    }

    /// The value `n` below the top (0: the top).
    // Cost: O(1).
    pub(super) fn peek(&self, n: usize) -> Option<&Value> {
        self.items.get(self.len.checked_sub(n + 1)?)
    }

    /// The top `n` values, bottom first.
    // Cost: O(1).
    pub(super) fn top(&self, n: usize) -> Option<&[Value]> {
        self.items.get(self.len.checked_sub(n)?..self.len)
    }

    /// Replace the top value.
    // Cost: O(1).
    pub(super) fn set_top(&mut self, v: Value) -> Option<()> {
        *self.items.get_mut(self.len.checked_sub(1)?)? = v;
        Some(())
    }

    /// Pop the top `n` values, bottom first.
    // Cost: O(n).
    pub(super) fn pop_n(&mut self, n: usize) -> Option<Vec<Value>> {
        let from = self.len.checked_sub(n)?;
        let out = self.items[from..self.len]
            .iter_mut()
            .map(|v| std::mem::replace(v, Value::NIL))
            .collect();
        self.len = from;
        Some(out)
    }

    /// The live values, bottom first, for a frame that continues the body.
    // Cost: O(len).
    /// Drop the values above depth `n`.
    // Cost: O(k), k = values dropped.
    pub(super) fn truncate(&mut self, n: usize) {
        while self.len > n {
            self.len -= 1;
            self.items[self.len] = Value::NIL;
        }
    }

    fn take_all(&mut self) -> Vec<Value> {
        self.pop_n(self.len).unwrap_or_default()
    }
}

/// What one run is over.
pub(super) struct SpecRun<'a> {
    pub(super) spec: &'a SpecBody,
    pub(super) plan: &'a super::vm_method_call_plan::MethodCallPlan,
    /// The method's own code (its return check) and the code the body was
    /// compiled from (its constants, attribute sites and call sites).
    pub(super) cc: &'a CompiledCode,
    pub(super) body: &'a CompiledCode,
    pub(super) receiver: &'a Value,
    pub(super) args: &'a [Value],
}

/// How a run ended.
pub(super) enum RunEnd {
    /// The method's result (return spec applied).
    Value(Value),
    /// Nothing changed; the call reruns on its frame.
    Bail,
    /// An effect happened; a slot frame continues the body from here.
    Stop(SpecResume),
    /// A call the body made died.
    Err(RuntimeError),
}

/// What one op did.
pub(super) enum Step {
    Next,
    Jump(u16),
    Ret(Value),
    Err(RuntimeError),
    /// The op ran a call whose callee left writebacks for the caller's
    /// frame: a frame continues after the call (`SpecResume::drain`).
    Drain,
}

impl Interpreter {
    /// Run `run.spec`. `stores` buffers the attribute stores before the
    /// first effect.
    // Cost: O(n), n = ops (every jump goes forward), plus each call.
    pub(super) fn run_spec_body(&mut self, run: &SpecRun<'_>, stores: &mut SpecStores) -> RunEnd {
        let spec = run.spec;
        let mut stack = SpecStack::new();
        // The body's `my` scalars: `Any` until stored, as a fresh `my $x`.
        let mut locals: [Value; MAX_SPEC_LOCALS] = std::array::from_fn(|i| {
            if i < usize::from(spec.locals) {
                Value::package(crate::symbol::wk::any())
            } else {
                Value::NIL
            }
        });
        let mut effected = false;
        let mut lr = LoopRun::new();
        let mut pc = 0usize;
        loop {
            let Some(op) = spec.ops.get(pc) else {
                // Off the end: the last value is the result.
                let Some(v) = stack.peek(0).cloned() else {
                    return RunEnd::Bail;
                };
                match self.spec_return_value(spec, run.plan, run.cc, v) {
                    Some(v) => return RunEnd::Value(v),
                    None => break,
                }
            };
            // D7's stress mode: stop at the first op past an effect.
            if effected && super::vm_spec_tier::spec_stress() {
                break;
            }
            let step = match *op {
                SOp::ForStart { l, end } => self
                    .spec_for_start(spec, &mut lr, (l, end, pc), &mut stack, &mut locals)
                    .and_then(|to| Some(Step::Jump(u16::try_from(to).ok()?))),
                SOp::ForNext { l, body } => lr
                    .next(spec, (l, body, pc), &mut locals)
                    .and_then(|to| Some(Step::Jump(u16::try_from(to).ok()?))),
                _ => self.spec_step(run, *op, (&mut stack, &mut locals), stores, &mut effected),
            };
            match step {
                Some(Step::Next) => pc += 1,
                Some(Step::Jump(t)) => pc = usize::from(t),
                Some(Step::Ret(v)) => {
                    match self.spec_return_value(spec, run.plan, run.cc, v.clone()) {
                        Some(v) => return RunEnd::Value(v),
                        None => {
                            // Back on the stack for the frame's own `return`.
                            let _ = stack.push(v);
                            break;
                        }
                    }
                }
                Some(Step::Err(e)) => match lr.control(spec, &e) {
                    // A `next`/`last` a call raised, for the running loop.
                    Some((to, depth)) => {
                        stack.truncate(depth);
                        pc = to;
                    }
                    None => return RunEnd::Err(e),
                },
                Some(Step::Drain) => {
                    let ip = spec.src_ip.get(pc).map_or(0, |at| usize::from(*at) + 1);
                    return RunEnd::Stop(self.spec_resume(
                        run,
                        ip,
                        &mut stack,
                        (&locals, &lr),
                        true,
                    ));
                }
                None => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] stopped at op {pc}: {op:?}");
                    }
                    break;
                }
            }
        }
        if !effected {
            return RunEnd::Bail;
        }
        let ip = spec
            .src_ip
            .get(pc)
            .map_or(run.body.ops.len(), |at| usize::from(*at));
        RunEnd::Stop(self.spec_resume(run, ip, &mut stack, (&locals, &lr), false))
    }

    /// The state a slot frame continues the body from at body op `ip`.
    // Cost: O(s + k), s = stack depth, k = `my` scalars.
    /// Inside a running loop's body, the frame continues from the loop's
    /// `ForLoop` op with the loop's resume state (`spec_loop_resume`).
    fn spec_resume(
        &self,
        run: &SpecRun<'_>,
        ip: usize,
        stack: &mut SpecStack,
        (locals, lr): (&[Value; MAX_SPEC_LOCALS], &LoopRun),
        drain: bool,
    ) -> SpecResume {
        let mut items = stack.take_all();
        let active: &[u8] = match &lr.active {
            Some(l) => std::slice::from_ref(l),
            None => &[],
        };
        let (ip, for_resume) =
            match Self::spec_loop_resume(run.body, &run.spec.loops, &lr.counters, active, ip) {
                Some((mut state, loop_ip, depth)) if depth <= items.len() => {
                    if let crate::value::ForLoopResumeState::IntRange { body_stack, .. } =
                        &mut state
                    {
                        *body_stack = items.split_off(depth);
                    }
                    (loop_ip, Some(state))
                }
                _ => (ip, None),
            };
        SpecResume {
            ip,
            for_resume,
            stack: items,
            locals: run
                .spec
                .local_slots
                .iter()
                .zip(locals.iter())
                .map(|(slot, v)| (*slot, v.clone()))
                .collect(),
            drain,
        }
    }

    /// One op. `None`: it cannot run here, and left the stack as it found it.
    // Cost: O(1) beyond a call.
    fn spec_step(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let body = run.body;
        match op {
            SOp::Const(idx) => stack.push(body.constants.get(idx as usize)?.clone())?,
            SOp::Nil => stack.push(Value::NIL)?,
            SOp::Param(i) => {
                let arg = run.args.get(usize::from(i))?;
                // A Match (an action's `$/`) binds as itself.
                if let Some(v) = self.spec_aggregate_param(run.plan.def.as_ref(), i, arg) {
                    stack.push(v)?;
                } else if arg.is_inert_scalar_store_payload()
                    || arg.plain_instance_class().is_some()
                    || arg.is_match_instance()
                {
                    stack.push(arg.clone())?;
                } else {
                    // Bound as the frame binds it (a list in its
                    // read-only Scalar).
                    let v = self.spec_param_bound(run.plan.def.as_ref(), i, arg)?;
                    stack.push(v)?;
                }
            }
            SOp::SelfValue => stack.push(run.receiver.clone())?,
            SOp::Attr(idx) => {
                let v = match stores.get(idx) {
                    Some(v) => v.clone(),
                    None => self.spec_attr_read(run, idx as usize)?,
                };
                stack.push(v)?;
            }
            SOp::Accessor(name, memo) => {
                let target = stack.peek(0)?;
                let read = self.kernel_accessor_read(&run.spec.accessor_slots, memo, target, name);
                match read {
                    AccessorRead::Value(v) => stack.set_top(v.into_value())?,
                    AccessorRead::NotHeld => return None,
                    // Not a kernel value (a `List`, an `Array`): the lane's
                    // own read, which answers any value it holds.
                    AccessorRead::Bail => {
                        let v = self.spec_accessor_any(&run.spec.accessor_slots, memo, target)?;
                        stack.set_top(v)?;
                    }
                }
            }
            SOp::NoArrayShare => {
                if !stack.peek(0)?.is_never_array_share_source() {
                    return None;
                }
            }
            SOp::AttrStore(idx) => {
                let v = stack.peek(0)?;
                // A plain object is kept as it is by an untyped attribute;
                // a typed one refuses it at the store (`accepts`).
                if !(v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) {
                    return None;
                }
                if *effected {
                    // Past the first effect a store is made at once.
                    if !self.spec_store_now(body, run.receiver, idx, v.clone()) {
                        return None;
                    }
                    stack.pop()?;
                } else if let Some(at) = stores.items[..stores.len]
                    .iter()
                    .position(|(s, _)| *s == idx)
                {
                    // A store a loop repeats replaces its buffered value.
                    stores.items[at].1 = stack.pop()?;
                } else {
                    let item = stores.items.get_mut(stores.len)?;
                    *item = (idx, stack.pop()?);
                    stores.len += 1;
                }
            }
            SOp::LocalGet(k) => stack.push(locals.get(usize::from(k))?.clone())?,
            SOp::LocalSet(k) => {
                // An item-ish value (an aggregate held in a scalar) reads
                // back itemized from a real `my`: refuse it.
                // An assignment stores the container's value.
                let v = stack.peek(0)?.deref_container();
                if !(v.is_inert_scalar_store_payload() || v.plain_instance_class().is_some()) {
                    return None;
                }
                stack.pop()?;
                *locals.get_mut(usize::from(k))? = v;
            }
            SOp::Decont => {
                let v = stack.peek(0)?.deref_container();
                stack.set_top(v)?;
            }
            SOp::Arith(sym) => {
                let r = kv::arith(sym, &KV::of(stack.peek(1)?)?, &KV::of(stack.peek(0)?)?)?;
                stack.pop()?;
                stack.set_top(r.into_value())?;
            }
            SOp::NumCmp(cmp) => {
                let r = kv::num_cmp(cmp, &KV::of(stack.peek(1)?)?, &KV::of(stack.peek(0)?)?)?;
                stack.pop()?;
                stack.set_top(r.into_value())?;
            }
            SOp::StrEq(negate) => {
                let r = kv::str_eq(&KV::of(stack.peek(1)?)?, &KV::of(stack.peek(0)?)?, negate)?;
                stack.pop()?;
                stack.set_top(r.into_value())?;
            }
            SOp::Not => {
                let t = self.kernel_truthy(&KV::of(stack.peek(0)?)?)?;
                stack.set_top(Value::truth(!t))?;
            }
            SOp::Dup => {
                let top = stack.peek(0)?.clone();
                stack.push(top)?;
            }
            SOp::Pop => {
                stack.pop()?;
            }
            SOp::PosArg => {
                if stack.peek(0)?.is_any_pair_value() {
                    return None;
                }
            }
            SOp::Sink => {
                let v = stack.peek(0)?;
                let plain = v.is_payload_free_word()
                    || v.is_inert_scalar_store_payload()
                    || v.plain_instance_class().is_some_and(|cn| {
                        cn != crate::sym!("Failure")
                            && !self.has_user_method_sym(cn.as_str(), crate::sym!("sink"))
                    });
                if !plain {
                    return None;
                }
                stack.pop()?;
            }
            SOp::JumpIfFalse(t) => {
                let truth = self.spec_truthy(stack.peek(0)?)?;
                stack.pop()?;
                if !truth {
                    return Some(Step::Jump(t));
                }
            }
            SOp::JumpIfTrue(t) => {
                if self.spec_truthy(stack.peek(0)?)? {
                    return Some(Step::Jump(t));
                }
            }
            SOp::Jump(t) => return Some(Step::Jump(t)),
            SOp::Ret => return Some(Step::Ret(stack.pop()?)),
            SOp::Call { at, arity, method } => {
                return self.spec_call(run, (at, arity, method), stack, stores, effected);
            }
            SOp::Capture(idx) => {
                let v = self.spec_capture(run, idx)?;
                stack.push(v)?;
            }
            SOp::Index => {
                let [target, index] = stack.top(2)? else {
                    return None;
                };
                let v = self.spec_index(target, index)?;
                stack.pop()?;
                stack.set_top(v)?;
            }
            // Run by `run_spec_body` itself (they step its loop state).
            SOp::ForStart { .. } | SOp::ForNext { .. } => return None,
            SOp::CallAttrCode { at, arity } => {
                return self.spec_call_attr_code(run, (at, arity), stack, stores, effected);
            }
            SOp::MatchValue(k) => {
                let v = self.spec_match_value(stack.peek(0)?, k)?;
                stack.set_top(v)?;
            }
            SOp::Made => {
                let v = self.spec_made(stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::Make { at, chain } => {
                return self.spec_make(run, (at, chain), stack, stores, effected);
            }
            SOp::New { at, arity } => {
                return self.spec_new(run, (at, arity), stack, stores, effected);
            }
            SOp::CallValue { at, arity } => {
                return self.spec_call_value(run, (at, arity), stack, stores, effected);
            }
            SOp::RoCell(_) | SOp::NoRwBind | SOp::BareWord(_) | SOp::Defined => {
                self.spec_guard(run.body, op, stack)?;
            }
        }
        Some(Step::Next)
    }

    /// The method call at body op `at` through its site's call plan, as the
    /// site's plan replay makes it (`run_method_site_ic_plan`). `None` before
    /// the callee ran: the site has no plan for these values.
    // Cost: O(a) beyond the callee, a = arguments.
    fn spec_call(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity, method): (u16, u8, Symbol),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let n = usize::from(arity);
        let class_name = match stack.peek(n)?.as_instance() {
            Some(peek) => peek.class_name,
            None => match stack.peek(n)?.view() {
                ValueView::Package(name) => name,
                _ => return None,
            },
        };
        let key = (run.body as *const CompiledCode as usize, u32::from(at));
        let args = stack.top(n)?;
        let site_plan = match self.method_site_ic_entry(key, class_name, method) {
            Some((super::vm_method_site_ic::MethodSiteIcAction::Plan { arg_keys, plan }, wg))
                if self.types.method_site_ic_plan_current(method, wg)
                    && arg_keys.len() == n
                    && self.spec_call_args_keyed(args, &arg_keys) =>
            {
                Some(plan)
            }
            _ => None,
        };
        // The site holds one argument tuple; another one (a recursive call
        // seeing a type object where it saw an instance) asks the plain
        // lane's table, as the call's own full path would.
        let plan = match site_plan {
            Some(plan) => Self::pick_method_call_plan(&plan, args)?,
            // (A type object keys apart from its instances: not here.)
            None if stack.peek(n)?.as_instance().is_some() => {
                self.spec_call_plan_by_keys(class_name, method, args)?
            }
            None => return None,
        };
        // A callee that reads its arguments' sources binds to the caller's
        // variables by name: only a frame has them.
        if n > 0 && !plan.arg_sources_unread {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let args = stack.pop_n(n)?;
        let target = stack.pop()?;
        self.sync_source_line(run.body, usize::from(at));
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        let replay =
            self.in_method_call(|vm| vm.replay_method_call_plan(None, target, method, &plan, args));
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        match replay {
            super::vm_method_call_plan_run::PlanReplay::Done(Ok(v)) => {
                stack.push(Self::hllize_value(v))?;
                if !self.coherence.pending_rw_writeback_sources.is_empty()
                    || !self.coherence.pending_local_updates.is_empty()
                {
                    return Some(Step::Drain);
                }
                Some(Step::Next)
            }
            super::vm_method_call_plan_run::PlanReplay::Done(Err(e)) => Some(Step::Err(e)),
            super::vm_method_call_plan_run::PlanReplay::Declined(target, args) => {
                stack.push(target)?;
                for a in args {
                    stack.push(a)?;
                }
                None
            }
        }
    }

    /// The receiver's scalar attribute behind local slot `idx` of `body`, as
    /// the slot frame reads it (`slot_frame_attr_read`): through the body's
    /// attribute-site cache, looking through the attribute's container.
    /// A cold site is filled from the receiver's layout first (the lean
    /// frame, which seeds attributes by key, leaves the method's own code
    /// cold). `None` when the receiver holds another layout.
    // Cost: O(1).
    fn spec_attr_read(&self, run: &SpecRun<'_>, idx: usize) -> Option<Value> {
        let body = run.body;
        let ValueView::Instance { attributes, .. } = run.receiver.view() else {
            return None;
        };
        let (layout_id, slot) = match body.attr_sites.cached(body.attr_site_words(), idx) {
            Some(site) => site,
            None => {
                let (bare, is_private, _) = body.local_attr_key(idx)?;
                let plan = run.plan.def.frame_plan(run.plan.owner, run.cc);
                let keys = match plan.locals.get(idx)? {
                    LocalInit::AttrPrivate { qualified, bare } => [*qualified, *bare],
                    LocalInit::AttrPublic { bare } => [*bare, *bare],
                    _ => return None,
                };
                {
                    let map = attributes.as_map();
                    let key = keys.into_iter().find(|k| map.get(*k).is_some())?;
                    super::vm_attr_site::fill_attr_site(body, idx, &map, key, bare, is_private);
                }
                body.attr_sites.cached(body.attr_site_words(), idx)?
            }
        };
        attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            Some(map.slot_vivify(slot)?.deref_container())
        })
    }
}
