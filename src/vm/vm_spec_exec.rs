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
use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, SpecBody};
use super::vm_spec_loop_run::LoopRun;
use super::vm_spec_ops::IndexFrom;
use super::vm_spec_pending_read::PendingRead;
use super::vm_spec_run::{SpecResume, SpecStores};
pub(super) use super::vm_spec_stack::SpecStack;
use super::*;

/// What one run is over.
pub(super) struct SpecRun<'a> {
    pub(super) spec: &'a SpecBody,
    pub(super) target: super::vm_spec_target::SpecTarget<'a>,
    /// The method's own code (its return check) and the code the body was
    /// compiled from (its constants, attribute sites and call sites).
    pub(super) cc: &'a CompiledCode,
    pub(super) body: &'a CompiledCode,
    /// The routine's own nested routines, which its calls resolve in.
    pub(super) fns: Option<&'a CompiledFns>,
    /// The invocant; `Nil` for a target without one, whose body has no op
    /// that reads it.
    pub(super) receiver: &'a Value,
    pub(super) args: &'a [Value],
    /// The captured variables of the closure being run, by upvalue index; for
    /// a sub, the bindings of `SpecBody::frees`; empty for any other target.
    pub(super) upvalues: &'a [Option<Value>],
    /// The routine frame the body's first real call pushes; `None` when the
    /// caller already pushed what the body needs.
    pub(super) frame: Option<&'a super::vm_spec_leaf_call::LazyFrame<'a>>,
    /// A run where no call is prepared, and how many more may nest in it
    /// (`run_light_method_spec`); `None` for a full one.
    pub(super) light: Option<u8>,
    /// A block run for a body that holds back attribute stores of its own
    /// (`vm_spec_pending_read`): the block may not read any object.
    pub(super) held_back: bool,
}

/// How a run ended.
pub(super) enum RunEnd {
    /// The method's result (return spec applied).
    Value(Value),
    /// Nothing changed; the call reruns on its frame.
    Bail,
    /// An effect happened; a slot frame continues the body from here.
    Stop(Box<SpecResume>),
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
    /// The run stops at op `pc` of the `try` region that the op ran; `drain`
    /// as `Step::Drain`.
    StopIn {
        pc: usize,
        drain: bool,
    },
}

impl Interpreter {
    /// Run `run.spec`. `stores` buffers the attribute stores before the
    /// first effect.
    // Cost: O(n), n = ops (every jump goes forward), plus each call.
    pub(super) fn run_spec_body(&mut self, run: &SpecRun<'_>, stores: &mut SpecStores) -> RunEnd {
        let spec = run.spec;
        let mut stack = SpecStack::new();
        let mut locals = super::vm_spec_stack::SpecLocals::new(spec);
        for &(k, param) in &spec.seeds {
            let Some(v) = self.spec_seed_param(run, usize::from(param)) else {
                return RunEnd::Bail;
            };
            locals[usize::from(k)] = v;
        }
        if spec.running {
            for (local, v) in locals.iter_mut().zip(run.args) {
                *local = v.clone();
            }
        }
        let mut effected = false;
        let mut lr = LoopRun::new();
        let mut pc = 0usize;
        // ADR-22989 N2: the lowered body runs until a step it does not
        // handle itself, which the match below handles as before.
        #[cfg(feature = "jit")]
        let native = spec.native_entry(self, run.body);
        #[cfg(not(feature = "jit"))]
        let native: Option<usize> = None;
        // (The stress mode looks at every op, and a `given` clause's ops run
        // in its own scope.)
        let quiet =
            native.is_none() && spec.givens.is_empty() && !super::vm_spec_tier::spec_stress();
        loop {
            if quiet {
                pc = self.spec_quiet_run(run, pc, &mut stack, &locals);
            }
            #[cfg(feature = "jit")]
            let native_step = match native {
                Some(entry) => match super::vm_spec_native::run_native(
                    entry,
                    self,
                    run,
                    pc,
                    (&mut stack, &mut locals),
                    (stores, &mut effected, &mut lr),
                ) {
                    super::vm_spec_native::NativeExit::OffEnd => {
                        pc = spec.ops.len();
                        None
                    }
                    super::vm_spec_native::NativeExit::Step(at, step) => {
                        pc = at;
                        Some(step)
                    }
                },
                None => None,
            };
            #[cfg(not(feature = "jit"))]
            let native_step: Option<Option<Step>> = None;
            let step = match native_step {
                Some(step) => step,
                None => {
                    let Some(op) = spec.ops.get(pc) else {
                        if spec.running {
                            // The frame goes on after the loop.
                            effected = true;
                            break;
                        }
                        // Off the end: the last value is the result.
                        let Some(v) = stack.peek(0).cloned() else {
                            return RunEnd::Bail;
                        };
                        match self.spec_return_value(spec, run.target, run.cc, v) {
                            Some(v) => return RunEnd::Value(v),
                            None => break,
                        }
                    };
                    // D7's stress mode: stop at the first op past an effect.
                    // (Not between a `given` clause's value and its end, where
                    // no frame could go on.)
                    if effected
                        && super::vm_spec_tier::spec_stress()
                        && !matches!(op, SOp::Nip | SOp::Jump(_))
                    {
                        break;
                    }
                    self.spec_one_op(
                        run,
                        *op,
                        pc,
                        (&mut stack, &mut locals),
                        stores,
                        &mut effected,
                        &mut lr,
                    )
                }
            };
            match step {
                Some(Step::Next) => pc += 1,
                Some(Step::Jump(t)) => pc = usize::from(t),
                Some(Step::Ret(v)) => {
                    match self.spec_return_value(spec, run.target, run.cc, v.clone()) {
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
                    None => {
                        if spec.running {
                            // The frame lives on: a handler may read them.
                            for (slot, v) in spec.local_slots.iter().zip(locals.iter()) {
                                if let Some(local) = self.locals.get_mut(*slot as usize) {
                                    *local = v.clone();
                                }
                            }
                        }
                        return RunEnd::Err(e);
                    }
                },
                Some(step @ (Step::Drain | Step::StopIn { .. })) => {
                    let (at, drain) = match step {
                        Step::StopIn { pc, drain } => (pc, drain),
                        _ => (pc, true),
                    };
                    // (The body ops a call that ran covers.)
                    let width = match spec.ops.get(at) {
                        Some(SOp::CallImport { .. }) => 2,
                        _ => 1,
                    };
                    let ip = spec
                        .src_ip
                        .get(at)
                        .map_or(0, |at| usize::from(*at) + if drain { width } else { 0 });
                    return RunEnd::Stop(self.spec_resume(
                        run,
                        ip,
                        &mut stack,
                        (&locals, &lr),
                        drain,
                    ));
                }
                None => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!(
                            "[mutsu spec-tier] stopped at op {pc} of {}{:?}: {:?} for {:?}",
                            run.target.owner,
                            run.target.def.params,
                            spec.ops.get(pc),
                            spec.src_ip
                                .get(pc)
                                .and_then(|at| run.body.ops.get(usize::from(*at)))
                        );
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

    /// Op `op` (at `pc`) of `run`: the loop ops' own steps, every other op's
    /// arm. Shared by `run_spec_body` and the native body's shim
    /// (`vm_spec_native::spec_native_step`).
    // Cost: the op's arm.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn spec_one_op(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        pc: usize,
        (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
        stores: &mut SpecStores,
        effected: &mut bool,
        lr: &mut LoopRun,
    ) -> Option<Step> {
        let spec = run.spec;
        // One call site of `spec_step` below, so that it stays inlined.
        let op = match op {
            SOp::AttrIndex { attr, from } => {
                let index = match from {
                    IndexFrom::Local(k) => locals.get(usize::from(k)),
                    IndexFrom::Const(c) => run.body.constants.get(usize::from(c)),
                };
                if stores.get(attr).is_none()
                    && let Some(v) = index
                        .and_then(Value::as_int)
                        .and_then(|i| self.spec_attr_index(run, attr as usize, i))
                {
                    stack.push(v)?;
                    return Some(Step::Jump(u16::try_from(pc + 3).ok()?));
                }
                SOp::Attr(attr)
            }
            op => op,
        };
        match op {
            SOp::ForStart { l, .. } | SOp::WhileStart(l)
                if self.spec_loop_is_kernels(run, l, stack) =>
            {
                // The frame's loop op enters the kernel: a stop, not a bail,
                // so that the ops before the loop do not run again.
                if *effected || self.commit_spec_stores(run.body, run.receiver, stores) {
                    *effected = true;
                }
                None
            }
            SOp::WhileStart(l) => {
                if self.async_state.gather_for_loop_resume.is_some() {
                    return None;
                }
                lr.enter(l, (0, 0));
                Some(Step::Next)
            }
            SOp::WhileTest(l) => {
                let go = self.kernel_truthy(&KV::of(stack.peek(0)?)?)?;
                stack.pop()?;
                if go {
                    return Some(Step::Next);
                }
                let next = spec.loops.get(usize::from(l))?.next;
                lr.leave(spec);
                Some(Step::Jump(next + 1))
            }
            SOp::ForStart { l, end, .. } => {
                let to = self.spec_for_start(spec, lr, (l, end, pc), stack, locals)?;
                // From here on a stop continues the frame where it is: the
                // iterations run by then are not to be run again.
                if to == pc + 1
                    && !*effected
                    && self.commit_spec_stores(run.body, run.receiver, stores)
                {
                    *effected = true;
                }
                Some(Step::Jump(u16::try_from(to).ok()?))
            }
            SOp::ForLast(l) => {
                let next = spec.loops.get(usize::from(l))?.next;
                lr.leave(spec);
                Some(Step::Jump(next + 1))
            }
            SOp::ForNext { l, body } => {
                #[cfg(feature = "jit")]
                spec.count_native_iteration();
                crate::vm::vm_poll::poll(crate::gc::SafepointKind::Backedge, 0);
                if self.async_state.gather_suspend_pending || self.spec_while_is_kernels(run, l, lr)
                {
                    // The frame's loop goes on from its condition: natively, or
                    // to suspend at this boundary the `gather` that runs it.
                    if *effected || self.commit_spec_stores(run.body, run.receiver, stores) {
                        *effected = true;
                    }
                    return None;
                }
                lr.next(spec, (l, body, pc), locals)
                    .and_then(|to| Some(Step::Jump(u16::try_from(to).ok()?)))
            }
            SOp::Try(t) => self.spec_try(run, (t, pc), (stack, locals), stores, effected, lr),
            _ if spec.givens.is_empty() => {
                self.spec_step(run, op, (stack, locals), stores, effected)
            }
            _ => spec.in_clause(spec.clause_at(pc), stack, |stack| {
                self.spec_step(run, op, (stack, locals), stores, effected)
            }),
        }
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
    ) -> Box<SpecResume> {
        let stop_ip = ip;
        let mut items = stack.take_all();
        let (ip, given_from) = run
            .spec
            .given_resume(ip, drain, locals.as_slice(), &mut items);
        let ip = super::vm_spec_body_nested::topic_resume(
            &run.spec.topics,
            ip,
            locals.as_slice(),
            &mut items,
        );
        let in_try = super::vm_spec_try::try_resume(run.body, &run.spec.tries, ip, &mut items);
        let (ip, for_resume) = match in_try {
            Some((ip, state)) => (ip, Some(state)),
            None => {
                let looped = Self::spec_loop_resume(
                    run.body,
                    &run.spec.loops,
                    (locals.as_slice(), lr),
                    ip,
                    &mut items,
                );
                match looped {
                    Some((state, loop_ip)) => (loop_ip, state),
                    None => (ip, None),
                }
            }
        };
        Box::new(SpecResume {
            ip,
            for_resume,
            given_from,
            packed_args: None,
            stack: items,
            locals: run
                .spec
                .local_slots
                .iter()
                .zip(locals.iter())
                .enumerate()
                // The frame binds a scalar parameter itself, to the same
                // value; an `@` copy the body may have stored into is ours.
                .filter(|(k, (_, v))| {
                    // (A region's topic is the frame's to bind.)
                    !run.spec.topics.iter().any(|t| usize::from(t.local) == *k)
                        && (v.as_array().is_some()
                            || !run.spec.seeds.iter().any(|(s, _)| usize::from(*s) == *k))
                })
                .map(|(_, slot)| slot)
                .map(|(slot, v)| (*slot, v.clone()))
                .collect(),
            seed_stores: run
                .spec
                .local_slots
                .iter()
                .zip(locals.iter())
                .enumerate()
                // `Nil` is only ever the bound value (`SOp::SeedSet`).
                .filter(|(k, (_, v))| run.spec.stored_seeds & (1 << k) != 0 && !v.is_nil())
                .map(|(_, (slot, v))| (*slot, v.clone()))
                .collect(),
            drain,
            typed_decls: run
                .spec
                .typed_decls
                .iter()
                .copied()
                .filter(|d| usize::from(*d) < stop_ip)
                .collect(),
        })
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
            SOp::Bool(b) => stack.push(Value::truth(b))?,
            SOp::Param(i) if run.target.closure => {
                stack.push(run.args.get(usize::from(i))?.clone())?;
            }
            SOp::Param(i) => {
                // A named argument written before this positional one
                // (`m(:f, $x)`) shifts it: the frame finds it.
                let i_args = run.args.get(..=usize::from(i))?;
                if i_args.iter().any(Value::is_string_pair_value) {
                    return None;
                }
                let arg = i_args.last()?;
                // A Match (an action's `$/`) binds as itself.
                if let Some(v) = self.spec_aggregate_param(run.target.def, i, arg) {
                    stack.push(v)?;
                } else if arg.is_inert_scalar_store_payload()
                    || arg.plain_instance_class().is_some()
                    || arg.is_match_instance()
                {
                    stack.push(arg.clone())?;
                } else {
                    // Bound as the frame binds it (a list in its
                    // read-only Scalar).
                    let v = self.spec_param_bound(run.target.def, i, arg)?;
                    stack.push(v)?;
                }
            }
            SOp::ParamCell(i) => {
                self.spec_step(run, SOp::Param(i), (&mut *stack, locals), stores, effected)?;
                let v = stack.peek(0)?.clone();
                stack.set_top(Self::readonly_param_cell(v))?;
            }
            SOp::Named(idx) => stack.push(self.spec_named_param(run, usize::from(idx))?)?,
            SOp::SelfValue => stack.push(run.receiver.clone())?,
            SOp::Upvalue(i) => stack.push(self.spec_upvalue(run, i)?)?,
            SOp::Free(i) => stack.push(self.spec_free_read(run, i)?)?,
            SOp::Attr(idx) => {
                let v = match stores.get(idx) {
                    Some(v) => v.clone(),
                    None => self.spec_attr_read(run, idx as usize)?,
                };
                stack.push(v)?;
            }
            SOp::Accessor(name, memo, at) => {
                // A method call reads its invocant through an item container
                // (`@!stack.tail` answers the element's Scalar): the
                // accessor and the call both see what it holds.
                if stack.peek(0)?.is_container_ref() && !stack.peek(0)?.is_proxy_value() {
                    let held = stack.peek(0)?.deref_container();
                    stack.set_top(held)?;
                }
                let target = stack.peek(0)?;
                // `.elems` of a built-in Hash, or of an Array with no lazy
                // tail.
                if name == crate::sym!("elems")
                    && let Some(n) = self.builtin_aggregate_len(target, name)
                {
                    stack.set_top(Value::int(n))?;
                    return Some(Step::Next);
                }
                // The same of a Seq only this stack holds (`$s.words.elems`),
                // and its ends.
                if target.is_seq_value()
                    && crate::sym_in!(name, "head" | "first" | "tail" | "elems")
                    && let Some(v) = self.ready_seq_answer(name, target)
                {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                // `.Str` of a string is the string; a list holding a Proxy
                // renders through its FETCH, which the frame runs.
                if name == crate::sym!("Str") {
                    let v = target.clone();
                    if v.is_str_value() {
                        return (!self.native_lever_a_user_override_sym(&v, name))
                            .then_some(Step::Next);
                    }
                    if Self::renders_through_full_call(&v) {
                        return None;
                    }
                }
                // The same of a string or number (`$ch.ord`).
                if let Some(v) = self.spec_scalar_row(run.body, usize::from(at), target, name) {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                // A pure built-in method of a list (`@!stack.tail`): the
                // row the frame's own call remembered, with no effect.
                if let Some(v) = self.list_row_front_value(run.body, usize::from(at), target) {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                if matches!(target.view(), ValueView::Hash(_) | ValueView::Array(..))
                    && self
                        .spec_aggregate_row(run.body, usize::from(at), 0, stack)
                        .is_some()
                {
                    return Some(Step::Next);
                }
                let target = stack.peek(0)?;
                if name == crate::sym!("clone")
                    && target.is_array_view_value()
                    && let Some(v) = self.spec_list_clone(run.body, usize::from(at), target)
                {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                if name == crate::sym!("WHICH")
                    && target.package_symbol().is_some()
                    && let Some(v) = self.spec_builtin_type_which(target)
                {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                // `@list.all`, which the match after it tests.
                if let Some(v) = self.spec_list_junction(name, target) {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                // A method of a built-in Hash or Array (`.keys`): its call,
                // where the body may make one.
                if run.spec.calls()
                    && !run.spec.is_leaf()
                    && target.as_instance().is_none()
                    && matches!(target.view(), ValueView::Hash(_) | ValueView::Array(..))
                {
                    return self.spec_call(run, (at, 0, name), stack, stores, effected);
                }
                match self.spec_pending_accessor(run, stores, target, name) {
                    PendingRead::Object => {}
                    PendingRead::Value { value, .. } => {
                        stack.set_top(value)?;
                        return Some(Step::Next);
                    }
                    PendingRead::Unknown => return None,
                }
                let read = self.kernel_accessor_read(&run.spec.accessor_slots, memo, target, name);
                match read {
                    AccessorRead::Value(v) => stack.set_top(v.into_value())?,
                    // A user method of no arguments (`.clone`): its call,
                    // where the body may make one (a leaf body runs where no
                    // call is prepared).
                    // A class-scoped attribute's accessor (`my $.x`).
                    AccessorRead::NotHeld
                        if let Some(v) = self.spec_class_scoped_read(stack.peek(0)?, name) =>
                    {
                        stack.set_top(v)?;
                    }
                    // A generated accessor the lane has not met.
                    AccessorRead::NotHeld
                        if let Some(Ok(v)) =
                            self.try_plain_accessor_value(stack.peek(0)?, name) =>
                    {
                        self.note_accessor_lane(stack.peek(0)?, name);
                        stack.set_top(v)?;
                    }
                    // `.clone` copies the attributes and runs no code.
                    AccessorRead::NotHeld
                        if stores.len == 0
                            && !run.held_back
                            && let Some(Ok(v)) =
                                self.spec_clone_object(name, stack.peek(0)?, &[]) =>
                    {
                        stack.set_top(v)?;
                    }
                    AccessorRead::NotHeld if run.spec.calls() && !run.spec.is_leaf() => {
                        return self.spec_call(run, (at, 0, name), stack, stores, effected);
                    }
                    // A leaf body runs where no call is prepared: it stops
                    // here once, and later runs make the call.
                    AccessorRead::NotHeld => {
                        run.spec
                            .accessor_calls
                            .store(true, std::sync::atomic::Ordering::Relaxed);
                        return None;
                    }
                    // Not a kernel value (a `List`, an `Array`): the lane's
                    // own read, which answers any value it holds.
                    AccessorRead::Bail => {
                        let v = self.spec_accessor_any(&run.spec.accessor_slots, memo, target)?;
                        stack.set_top(v)?;
                    }
                }
            }
            SOp::AggAccessor(name, memo, at) => {
                let target = stack.peek(0)?;
                // A string or a number has no container to give (`$s.lc`).
                if let Some(v) = self.spec_scalar_row(run.body, usize::from(at), target, name) {
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                if target.as_instance().is_none() {
                    // (`my $.x` of a type object: never a container.)
                    let v = self.spec_class_scoped_read(target, name)?;
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
                match self.spec_pending_accessor(run, stores, target, name) {
                    PendingRead::Object => {}
                    // As below: only an `is rw` accessor hands out more.
                    PendingRead::Value { value, rw: false } => {
                        stack.set_top(value)?;
                        return Some(Step::Next);
                    }
                    _ => return None,
                }
                let v =
                    match self.kernel_accessor_read(&run.spec.accessor_slots, memo, target, name) {
                        AccessorRead::Value(v) => v.into_value(),
                        AccessorRead::NotHeld => {
                            return self.spec_ref_call(run, (at, name), stack, stores, effected);
                        }
                        AccessorRead::Bail => {
                            self.spec_accessor_any(&run.spec.accessor_slots, memo, target)?
                        }
                    };
                if !self.spec_ref_read_ok(run, (at, memo), target, &v) {
                    return None;
                }
                stack.set_top(v)?;
            }
            SOp::SubscriptAdverb { lexchain, sourced } => {
                let n = 5 + usize::from(lexchain);
                // A lexically imported `postcircumfix:<{ }>` would run user
                // code inside the builtin: the frame calls it.
                if self.dispatch.skip_postcircumfix_overload
                    || self.user_subscript_routine_may_answer(false)
                    || (lexchain && {
                        let op = Symbol::intern(
                            crate::lexical_builtin_op::postcircumfix_of_subscript(false),
                        );
                        self.dispatch
                            .lexical_operator_scopes
                            .iter()
                            .any(|scope| scope.name == op)
                    })
                    || !matches!(stack.peek(n - 1)?.view(), ValueView::Hash(_))
                {
                    return None;
                }
                let args = stack.top(n)?;
                let r = match crate::runtime::subscript_adverb_plain::plain_hash_adverb(args) {
                    Some(answer) => Ok(answer),
                    None if sourced => return None,
                    None => self.builtin_subscript_adverb(args),
                };
                let v = match r {
                    Ok(v) => v,
                    Err(e) => return Some(Step::Err(e)),
                };
                stack.truncate(stack.len - n);
                stack.push(v)?;
            }
            SOp::NoArrayShare => {
                if !stack.peek(0)?.is_never_array_share_source() {
                    return None;
                }
            }
            SOp::AttrStore(idx) => {
                self.spec_attr_store(run, idx, stack.peek(0)?, stores, *effected)?;
                stack.pop()?;
            }
            SOp::AttrStep { slot, up, post } => {
                let v = self.spec_attr_step(run, (slot, up, post), stores, *effected)?;
                stack.push(v)?;
            }
            SOp::AttrMeta(slot, seed) => {
                let v = match stores.get(slot) {
                    Some(v) => v.clone(),
                    None => self.spec_attr_read(run, slot as usize)?,
                };
                if v.is_proxy_value() {
                    return None;
                }
                let undefined = super::vm_arith_ops::is_meta_assign_undefined(&v);
                stack.push(match undefined {
                    true => seed.value(),
                    false => v,
                })?;
            }
            SOp::ConcatLocal { k, seed } => {
                let right = self.spec_concat_operand(stack.peek(0)?)?;
                let local = locals.get_mut(usize::from(k))?;
                super::vm_spec_attr_step::append(local, &right, seed)?;
                stack.pop()?;
            }
            SOp::MinMax(min) => {
                let r = super::vm_spec_exec_arith::min_max(min, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::Join(n) => {
                let n = usize::from(n);
                let text = self.spec_join(stack.top(n)?)?;
                stack.truncate(stack.len - n);
                stack.push(text)?;
            }
            SOp::LocalGet(k) => stack.push(locals.get(usize::from(k))?.clone())?,
            SOp::LocalSet(k) => {
                // An assignment stores the container's value.
                let v = stack.peek(0)?.deref_container();
                let v = match v.view() {
                    // Item context keeps the Array or List it is, itemized.
                    ValueView::Array(a, kind)
                        if !kind.is_lazy() && !a.is_lazy() && !a.composition.is_composed() =>
                    {
                        Self::itemize_scalar_store_value(v)
                    }
                    // Itemized already: what the `my` would hold.
                    ValueView::Array(_, kind) if kind.is_itemized() => v,
                    ValueView::Sub(_) => v,
                    _ if v.is_inert_scalar_store_payload() => v,
                    _ if v.is_unforced_plain_match() => v,
                    // One of an Iterable class is one item in a `$`.
                    _ if v.plain_instance_class().is_some() => v.with_instance_itemized(true),
                    // Any other aggregate is the frame's to itemize.
                    _ => return None,
                };
                stack.pop()?;
                *locals.get_mut(usize::from(k))? = v;
            }
            SOp::ImportWord { chain, name } => {
                stack.push(self.smartmatch_rhs_word_type(body, name, Some(chain))?)?;
            }
            SOp::SeedSet { k, param } => {
                let v = self.spec_seed_store(run, usize::from(param), stack.peek(0)?)?;
                stack.pop()?;
                *locals.get_mut(usize::from(k))? = v;
            }
            SOp::SlipRefill(k) => {
                self.spec_slip_refill(locals.get(usize::from(k))?, stack.peek(0)?)?;
                stack.pop()?;
            }
            SOp::HashVar(name_idx) => stack.push(self.spec_hash_var(body, name_idx)?)?,
            SOp::Concat => {
                let right = self.spec_concat_operand(stack.peek(0)?)?;
                // A plain left operand moves off the stack: a string nothing
                // else holds grows in place.
                let text = match stack.peek(1)? {
                    v if super::vm_coerce_concat_ops::plain_concat_operand(v) => None,
                    v => Some(self.spec_concat_operand(v)?),
                };
                stack.pop()?;
                let left = stack.pop()?;
                let left = text.unwrap_or(left);
                stack.push(crate::builtins::str_prim::concat(left, &right))?;
            }
            SOp::OwnPush { k, keep } => {
                self.spec_own_push(locals.get(usize::from(k))?, keep, stack)?;
            }
            SOp::OwnElemStore(k) => {
                self.spec_own_elem_store(locals.get(usize::from(k))?, stack)?;
            }
            SOp::MetaSeed(seed) => {
                let v = stack.peek(0)?;
                if v.is_container_ref() || v.is_proxy_value() {
                    return None;
                }
                if super::vm_arith_ops::is_meta_assign_undefined(v) {
                    stack.set_top(seed.value())?;
                }
            }
            SOp::ListRepeat { stored } => {
                let v = super::vm_spec_reduce::plain_repeat(stack.peek(1)?, stack.peek(0)?)?;
                let v = if stored {
                    Value::array(v)
                } else {
                    Value::seq(v)
                };
                stack.pop()?;
                stack.set_top(v)?;
            }
            SOp::HyperScalar(name) => {
                let v = self.spec_hyper_scalar(run, name, stack.peek(0)?, stores)?;
                stack.set_top(v)?;
            }
            SOp::WhichJoin(separator) => {
                let v = self.spec_which_join(run.body, separator, stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::SlipList => {
                let list = stack.peek(0)?.deref_container().into_descalarized();
                if !super::vm_spec_loop_source::is_plain_array(&list) {
                    return None;
                }
                stack.set_top(list.deitemize_for_sigil_bind())?;
            }
            SOp::Reduce { op, import, slip } => {
                let v = self.spec_reduce(body, (op, import, slip), stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::TempSet(k) => {
                let v = stack.peek(0)?;
                if v.is_container_ref() || v.is_varref() || v.is_proxy_value() {
                    return None;
                }
                *locals.get_mut(usize::from(k))? = stack.pop()?;
            }
            // As the frame's `DerefResult`: a returned parameter's Scalar stays.
            SOp::DecontResult if stack.peek(0)?.is_parameter_scalar() => {}
            SOp::Decont | SOp::DecontResult => {
                let v = stack.peek(0)?.deref_container();
                stack.set_top(v)?;
            }
            SOp::Arith(sym) => {
                let (a, b) = (stack.peek(1)?, stack.peek(0)?);
                let r = match (KV::of(a), KV::of(b)) {
                    (Some(x), Some(y)) => kv::arith(sym, &x, &y)?.into_value(),
                    _ => super::vm_spec_exec_arith::rat_arith(sym, a, b)?,
                };
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::Divide(op) => {
                let r = super::vm_spec_exec_arith::divide(op, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::Negate => {
                let r = super::vm_spec_exec_arith::negate(stack.peek(0)?)?;
                stack.set_top(r)?;
            }
            SOp::ElemOf => {
                let holds = self.spec_elem_of(stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(Value::truth(holds))?;
            }
            SOp::OwnDelete(k) => {
                self.spec_own_delete(locals.get(usize::from(k))?, stack)?;
            }
            SOp::AttrDelete(slot) => {
                self.spec_attr_delete(run, slot, stack, (stores, effected))?;
            }
            SOp::StrOf => {
                let v = self.spec_str_of(stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::NumOf => {
                let v = self.spec_num_of(stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::NumCmp(cmp) => {
                let (a, b) = (stack.peek(1)?, stack.peek(0)?);
                let r = match super::vm_spec_exec_arith::rat_cmp(cmp, a, b) {
                    Some(holds) => Value::truth(holds),
                    None if super::vm_spec_order::has_enum(a, b) => {
                        // An operator of the enum's type takes its keys.
                        if !self.dispatch.user_declared_infix_ops.is_empty() {
                            return None;
                        }
                        Value::truth(super::vm_spec_order::enum_num_cmp(cmp, a, b)?)
                    }
                    None if a.is_junction_value() || b.is_junction_value() => {
                        self.spec_junction_cmp(cmp, a, b)?
                    }
                    None => kv::num_cmp(cmp, &KV::of(a)?, &KV::of(b)?)?.into_value(),
                };
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::Order(op) => {
                let r = super::vm_spec_order::order(op, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::StrCmp(cmp) => {
                let holds = super::vm_spec_str_cmp::str_cmp(cmp, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(Value::truth(holds))?;
            }
            SOp::StrCmpRead { cmp, left, right } => {
                let read = (cmp, left, right);
                let holds = super::vm_spec_str_cmp::str_cmp_read(run, locals, read)?;
                stack.push(Value::truth(holds))?;
            }
            SOp::Not => {
                let t = self.kernel_truthy(&KV::of(stack.peek(0)?)?)?;
                stack.set_top(Value::truth(!t))?;
            }
            // A type with a user `^find_method` answers `.Bool` itself.
            SOp::Truthy => {
                let v = stack.peek(0)?;
                if self.types.find_method_for(v) {
                    return None;
                }
                // A built-in Hash or Array is true when it holds anything.
                let t = match self.builtin_aggregate_len(v, crate::sym!("Bool")) {
                    Some(n) => n > 0,
                    None => self.spec_truthy(v)?,
                };
                stack.set_top(Value::truth(t))?;
            }
            SOp::Dup => {
                let top = stack.peek(0)?.clone();
                stack.push(top)?;
            }
            SOp::Pop => {
                stack.pop()?;
            }
            SOp::AccessorElemStore { at, positional } => {
                return self.spec_accessor_elem_store(
                    run,
                    (at, positional),
                    stack,
                    stores,
                    effected,
                );
            }
            SOp::PosArg => {
                // As the frame's `ContainerizePair`: a Pair is passed as a
                // positional value.
                let top = stack.peek(0)?;
                if top.is_any_pair_value()
                    && let ValueView::Pair(k, v) = top.view()
                {
                    let p = Value::value_pair(Value::str(k.clone()), v.clone());
                    stack.set_top(p)?;
                }
            }
            SOp::Sink => {
                // `method m($x) { $x }` answers the parameter's container: what
                // it holds decides (the container itself has nothing to sink).
                let held;
                let mut v = stack.peek(0)?;
                if v.is_container_ref() {
                    held = v.deref_container();
                    v = &held;
                }
                let plain = v.is_payload_free_word()
                    || v.is_inert_scalar_store_payload()
                    || self.sinks_to_nothing(v, true);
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
            SOp::JumpIfDefined(t) => {
                if self.plain_defined(stack.peek(0)?)? {
                    return Some(Step::Jump(t));
                }
            }
            SOp::Destructure { n, to } => {
                let to = to.get(..usize::from(n))?;
                Self::spec_destructure(stack.peek(0)?, to, locals)?;
                stack.pop()?;
            }
            SOp::ItemOf => {
                let v = self.spec_item_of(stack.peek(0)?)?;
                stack.set_top(v)?;
            }
            SOp::LocalStep(k, up) => {
                let local = locals.get_mut(usize::from(k))?;
                let i = local.as_int()?;
                *local = Value::int(if up {
                    i.checked_add(1)?
                } else {
                    i.checked_sub(1)?
                });
            }
            SOp::RealArray(_) | SOp::CommaList(_) | SOp::VarCell { .. } => {
                self.spec_small_list(run, op, stack)?;
            }
            SOp::AttrCell(slot) => self.spec_attr_cell(run, slot, stack, stores)?,
            SOp::FreePush(at) => self.spec_free_push(run, at, stack, (stores, effected))?,
            SOp::FreeHashStore(i) => {
                self.spec_free_hash_store(run, i, stack, (stores, effected))?;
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
            SOp::VarTarget => {
                stack.peek(0)?.plain_instance_class()?;
            }
            SOp::IndexArgKey(at) => {
                let OpCode::IndexArgRef(m) = body.ops.get(usize::from(at))? else {
                    return None;
                };
                // The invocant lies under the arguments, the target and the index.
                if self.spec_method_binds_arg(body, &m.mark, (m.mark.positional, 1), stack)? {
                    return None;
                }
                let [target, index] = stack.top(2)? else {
                    return None;
                };
                let v = self.spec_index_arg_key(target, index)?;
                stack.pop()?;
                stack.set_top(v)?;
            }
            SOp::Itemize => {
                let v = Self::itemize_value(stack.peek(0)?.clone());
                stack.set_top(v)?;
            }
            SOp::IndexRecv(_) | SOp::IndexCells
                if crate::runtime::raw_invocant::any_raw_invocant_method_possible() =>
            {
                return None;
            }
            SOp::Index | SOp::IndexKey | SOp::IndexRecv(_) | SOp::IndexCells => {
                let [target, index] = stack.top(2)? else {
                    return None;
                };
                let positional = matches!(op, SOp::Index | SOp::IndexRecv(true) | SOp::IndexCells);
                let v = match self.spec_index(target, index, positional) {
                    Some(v) => v,
                    None if matches!(op, SOp::IndexCells) => {
                        self.spec_slice_cells(target, index)?
                    }
                    None if positional => return None,
                    None => self.spec_index_cell_key(target, index, true)?,
                };
                stack.pop()?;
                stack.set_top(v)?;
            }
            SOp::Slice { recv } => self.spec_slice(recv, stack)?,
            SOp::ExistsKey(negated) => {
                let [target, index] = stack.top(2)? else {
                    return None;
                };
                let exists = self.spec_exists_key(target, index)?;
                stack.pop()?;
                stack.set_top(Value::truth(exists != negated))?;
            }
            // Run by `run_spec_body` itself (they step its loop state).
            SOp::ForStart { .. }
            | SOp::WhileStart(_)
            | SOp::WhileTest(_)
            | SOp::ForNext { .. }
            | SOp::ForLast(_)
            | SOp::Try(_)
            | SOp::AttrIndex { .. } => return None,
            SOp::Fatalize { at, any } => {
                if let Some(e) = self.spec_fatalize(body, (at, any), stack.peek(0)?) {
                    return Some(Step::Err(e));
                }
            }
            SOp::CallAttrCode { at, arity } => {
                return self.spec_call_attr_code(run, (at, arity), stack, stores, effected);
            }
            SOp::CodeParam(arg) => {
                let callee = Self::spec_code_param(run, arg)?;
                stack.push(self.keep_composition_scope(callee))?;
            }
            SOp::SlipCallee(at) => {
                self.spec_attr_code_callee(run, at)?;
            }
            SOp::ClearSource => self.clear_element_source(),
            SOp::IntRange { upto, excl } => self.spec_int_range(stack, upto, excl)?,
            SOp::AttrCodeArg { mark, call } => self.spec_attr_code_arg(run, mark, call)?,
            SOp::SlipArg => Self::spec_slip_arg(stack)?,
            SOp::Nop => {}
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
            SOp::CallSub { at, arity, marked } => {
                return self.spec_call_sub(run, (at, arity, marked), stack, stores, effected);
            }
            SOp::CallImport { at, arity } => {
                return self.spec_call_import(run, (at, arity), stack, stores, effected);
            }
            SOp::CallPure { at, arity } => {
                let v = self.spec_call_pure(run, at, stack.top(usize::from(arity))?)?;
                stack.truncate(stack.len - usize::from(arity));
                stack.push(v)?;
            }
            SOp::ValueArg(at) => self.spec_value_arg(run, at)?,
            SOp::ListElem | SOp::SpanSlip { .. } | SOp::BeginValue(_) | SOp::CallSpread(_) => {
                return self.spec_list_elem(run, op, stack, stores, effected);
            }
            SOp::CallValue { at, arity } => {
                return self.spec_call_value(run, (at, arity), stack, stores, effected);
            }
            SOp::TypeCheck { .. }
            | SOp::TypeMatch { .. }
            | SOp::MatchNums { .. }
            | SOp::MatchTruth { .. }
            | SOp::MatchKeep { .. }
            | SOp::MatchCapture(..)
            | SOp::MatchNamed(..)
            | SOp::LitMatch(..)
            | SOp::KeywordTerm(_)
            | SOp::AttrElems(_)
            | SOp::NumMethod(_)
            | SOp::LocalMeta(..) => self.spec_typed_step(run, op, stack, locals)?,
            SOp::Unscalar => {
                if let ValueView::Scalar(inner) = stack.peek(0)?.view() {
                    let inner = inner.clone();
                    stack.set_top(inner)?;
                }
            }
            SOp::ArrayDecl { k, at } => {
                let local = locals.get_mut(usize::from(k))?;
                let Some(v) = self.spec_array_decl(run, k, stack.peek(0)?) else {
                    let to = (stack, local);
                    return self.spec_array_decl_general(run, (k, at), to, stores, effected);
                };
                stack.pop()?;
                *local = v;
            }
            SOp::ArrayRefill { k, at, keep } => {
                let local = locals.get_mut(usize::from(k))?;
                let to = (stack, local);
                return self.spec_array_refill(run, (k, at, keep), to, stores, effected);
            }
            SOp::MapDecl { m } | SOp::MapValue { m } => {
                self.spec_map_decl(run, m, stack, (locals, stores))?
            }
            SOp::KeyUpvalue { .. } | SOp::IndexUpvalue { .. } => {
                self.spec_upvalue_index(run, op, stack, locals)?;
            }
            SOp::Nip => {
                let v = stack.pop()?;
                stack.set_top(v)?;
            }
            SOp::ReplaceBelow(n) => stack.replace_below(usize::from(n))?,
            SOp::DecontBelow(n) => stack.decont_below(usize::from(n))?,
            SOp::NamedPair => Self::spec_named_pair(stack)?,
            SOp::MakeHash(n) => self.spec_make_hash(stack, n)?,
            SOp::FromEnd { k, upto, at } => self.spec_from_end(run.body, stack, (k, upto, at))?,
            SOp::NoOpImport { chain, name } => {
                if !self.spec_no_op_import(run.body, (chain, name)) {
                    return None;
                }
            }
            SOp::PairOf { chain, name } => self.spec_pair_of(run.body, stack, (chain, name))?,
            SOp::HashDecl(k) => {
                let v = self.spec_hash_decl(run, k, stack.peek(0)?)?;
                stack.pop()?;
                *locals.get_mut(usize::from(k))? = v;
            }
            // The frame runs the op.
            SOp::ValuesChain { at, arity } => {
                if let Err(e) = self.spec_values_chain(body, stack, (at, arity))? {
                    return Some(Step::Err(e));
                }
            }
            SOp::ListPair { chain, name } => self.spec_list_pair(body, stack, (chain, name))?,
            SOp::HashDeclList { k, n } => {
                let v = self.spec_hash_decl_list(run, stack, (k, n))?;
                *locals.get_mut(usize::from(k))? = v;
            }
            SOp::IndexArgCode(offset) => self.spec_index_arg_code(stack, offset)?,
            SOp::CodeArgPlain(offset) => {
                Self::spec_takes_plain_args(stack.peek(usize::from(offset) + 1)?)?;
                stack.push(Value::FALSE)?;
            }
            SOp::HashStore(k) => self.spec_hash_store(stack, locals.get(usize::from(k))?)?,
            SOp::CArrayNew { at, len } => self.spec_carray_new(body, stack, (at, len))?,
            SOp::TermType(name) => stack.push(self.type_term_value(body, name)?)?,
            SOp::CArrayNewOf => self.spec_carray_new_of(stack)?,
            SOp::CArrayStore(k) => {
                let array = locals.get(usize::from(k))?;
                self.spec_carray_store(run, array, stack, (stores, effected))?;
            }
            SOp::PlainList => {
                let list = self.spec_plain_list(stack.peek(0)?)?;
                stack.set_top(list)?;
            }
            SOp::HashRowStore(k) => {
                let hash = locals.get(usize::from(k))?;
                self.spec_hash_row_store(run, stack, hash, (stores, effected))?;
            }
            SOp::ChainStore {
                root,
                row_positional,
                elem_positional,
            } => {
                let own = match root {
                    super::vm_spec_nested_store::ChainRoot::Own(k) => locals.get(usize::from(k)),
                    super::vm_spec_nested_store::ChainRoot::Attr(_) => None,
                };
                let how = (root, row_positional, elem_positional);
                self.spec_chain_store(run, how, own, stack, (stores, effected))?;
            }
            SOp::AttrElemStore(idx) => {
                self.spec_attr_elem_store(run, idx, stack, (stores, effected))?;
            }
            SOp::AttrHashStore(idx) => {
                self.spec_attr_hash_store(run, idx, stack, (stores, effected))?;
            }
            SOp::TopicCell(k) => stack.push(super::vm_spec_loop_source::array_item(
                locals.get(usize::from(k))?,
                false,
            )?)?,
            SOp::OwnElemStep { k, how } => {
                self.spec_own_elem_step(locals.get(usize::from(k))?, how, stack)?;
            }
            SOp::AttrElemStep { slot, how } => {
                self.spec_attr_elem_step(run, (slot, how), stack, (stores, effected))?;
            }
            SOp::Deopt => return None,
            SOp::AttrPush(_) | SOp::AttrPushValue(_) | SOp::AttrClear(_) => {
                self.spec_attr_array_op(run, op, stack, stores, effected)?;
            }
            SOp::AttrTake(idx, first) => {
                self.spec_attr_take(run, (idx, first), stack, stores, effected)?;
            }
            SOp::AttrArrayAssign(k) => {
                return self.spec_attr_array_assign(run, k, stack, stores, effected);
            }
            SOp::AttrHashAssign(k) => {
                self.spec_attr_hash_assign(run, k, stack, stores, effected)?
            }
            SOp::RoCell(_)
            | SOp::NoRwBind(_)
            | SOp::NoAttrRw
            | SOp::NoSlip
            | SOp::BareWord(_)
            | SOp::Defined => {
                self.spec_guard(run.body, op, stack)?;
            }
        }
        Some(Step::Next)
    }
}

impl Interpreter {
    /// What `GetUpvalue` reads for upvalue `i` of the closure or method being
    /// run. `None` for a variable the frame reads by name and for a value
    /// whose read runs code.
    // Cost: O(1), one cell read; as `spec_captured_read` for a method.
    #[inline]
    pub(super) fn spec_upvalue(&self, run: &SpecRun<'_>, i: u16) -> Option<Value> {
        if run.target.is_method() {
            return self.spec_captured_read(run, i);
        }
        let held = run.upvalues.get(usize::from(i))?.as_ref()?;
        let v = if held.is_container_ref() {
            held.deref_clone()
        } else {
            held.clone()
        };
        (!v.is_lazy_thunk_value() && !v.is_proxy_value()).then(|| v.into_deref())
    }
}
