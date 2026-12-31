//! Entering and running a compiled body of the specializing tier
//! (`vm_spec_body`, ADR-22739 stage S2).
//!
//! A planned method call tries its plan's compiled body after the plan's
//! method kernel and before its frame ([`Interpreter::try_planned_method_spec`],
//! called from `try_planned_method_kernel`). The body is compiled the first
//! time the call is replayed after the method's type feedback has settled
//! (`spec_profile::SETTLE_AT` entries), for that call's argument kinds.
//!
//! A run either finishes, and its value is the call's result, or *bails* and
//! changes nothing, and the call runs on its frame from the start (S2's rule:
//! no bail after an effect, `vm_spec_body`). Like a kernel, a body runs no
//! user code: accessors through the accessor lane, built-in operators on plain
//! values, and the truth of objects whose classes declare no `Bool`. So it
//! cannot throw, and no frame is missed by a backtrace, `callframe` or
//! `CALLER::`.

use super::vm_spec_body::{MAX_SPEC_BAIL_STREAK, MAX_SPEC_STORES, SpecBody};
use super::vm_spec_exec::{RunEnd, SpecRun};
use super::vm_spec_leaf_call::LazyFrame;
use super::vm_spec_target::SpecTarget;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// Where a compiled body stopped after an effect (ADR-22739 D4): the slot
/// frame that continues it seeds these `my` values into their local slots,
/// pushes the value stack, and runs the body from op `ip`.
#[derive(Debug)]
// Boxed wherever it travels: every call moves the `Option` through the plan
// replay and the frames, and only a stopped body fills it.
pub(crate) struct SpecResume {
    pub(super) ip: usize,
    pub(super) stack: Vec<Value>,
    pub(super) locals: Vec<(u32, Value)>,
    /// The values of the scalar parameters the body stores into: the frame
    /// stores each as the body's own assignment would.
    pub(super) seed_stores: Vec<(u32, Value)>,
    /// The body stopped right after a call whose callee left writebacks
    /// for the caller's frame: the frame applies them first.
    pub(super) drain: bool,
    /// The body stopped inside a loop: the frame continues from the loop's
    /// `ForLoop` op (`ip`), which resumes the iteration from this state.
    pub(super) for_resume: Option<crate::value::ForLoopResumeState>,
    /// The `SetVarTypeScoped` ops of the typed `my`s the body declared
    /// before it stopped: the frame registers their constraints first.
    pub(super) typed_decls: Vec<u16>,
    /// The body stopped inside a `do given`: its `DoGivenExpr` op, and the
    /// first op of the clause the frame starts with (`vm_spec_body_given`).
    pub(super) given_from: Option<(usize, usize)>,
    /// The arguments the body ran with, when its `*@x` was packed for it:
    /// the frame binds the same Array (`pack_method_slurpy`).
    pub(super) packed_args: Option<Vec<Value>>,
}

/// The attribute stores a body has buffered, in body order.
/// Entries past `len` hold `Nil` (see `SpecStack`); a commit takes the live
/// ones, so only an uncommitted buffer drops any.
pub(super) struct SpecStores {
    pub(super) len: usize,
    pub(super) items: std::mem::ManuallyDrop<[(u32, Value); MAX_SPEC_STORES]>,
}

impl Drop for SpecStores {
    // Cost: O(len).
    fn drop(&mut self) {
        let len = self.len;
        for item in self.items.iter_mut().take(len) {
            item.1 = Value::NIL;
        }
    }
}

impl SpecStores {
    // Cost: O(1).
    pub(super) fn new() -> Self {
        Self {
            len: 0,
            items: std::mem::ManuallyDrop::new(std::array::from_fn(|_| (u32::MAX, Value::NIL))),
        }
    }

    /// Entry `i`, leaving `Nil` in its place.
    // Cost: O(1).
    fn take(&mut self, i: usize) -> (u32, Value) {
        let item = &mut self.items[i];
        (item.0, std::mem::replace(&mut item.1, Value::NIL))
    }

    /// The value buffered for local slot `idx`, if the body stored it.
    // Cost: O(s), s = stores so far.
    pub(super) fn get(&self, idx: u32) -> Option<&Value> {
        self.items[..self.len]
            .iter()
            .rev()
            .find(|(slot, _)| *slot == idx)
            .map(|(_, v)| v)
    }
}

impl Interpreter {
    /// Run the compiled body of `plan` for the call on `target` with `args`,
    /// compiling it first when the method's feedback has settled. `Some`:
    /// the call's result. `None`: there is no body, it may not run for this
    /// call, or it bailed; nothing was changed. `lean_args` is the plan's
    /// `lean_args_ok` answer for these arguments, filled in when asked here.
    // Cost: O(n), n = body ops, each O(1) (an accessor read is one lane
    // probe); the first run after the feedback settles adds the O(n) compile.
    pub(crate) fn try_planned_method_spec(
        &mut self,
        (plan, method_sym): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
        lean_args: &mut Option<bool>,
        resume: &mut Option<Box<SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        self.run_planned_method_spec((plan, method_sym), target, args, lean_args, (resume, None))
    }

    /// [`Self::try_planned_method_spec`], or with `light` set
    /// [`Self::run_light_method_spec`]. For a plan with `lean_but_slurpy`,
    /// `args` are packed (`pack_method_slurpy`).
    // Cost: as theirs.
    pub(super) fn run_planned_method_spec(
        &mut self,
        (plan, method_sym): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
        lean_args: &mut Option<bool>,
        (resume, light): (&mut Option<Box<SpecResume>>, Option<u8>),
    ) -> Option<Result<Value, RuntimeError>> {
        if !super::vm_spec_tier::spec_tier_enabled()
            || !(plan.lean || plan.lean_but_slurpy)
            || plan.container_params
            || plan.named_slurpy
            || plan.where_guard.is_some()
            || plan.per_call_args
            || plan.attr_defaults != (false, false)
        {
            return None;
        }
        let def = &*plan.def;
        let cc = def.compiled_code.as_deref()?;
        // The slot frame's copy when the plan has one (its attribute sites
        // are the ones the slot frame warms), else the method's own code.
        let body_code = plan.spec_body_code()?;
        // A method the slot frame runs is entered (and counted) as its slot
        // body, a copy with its own feedback state.
        #[cfg(feature = "jit")]
        let settled = cc.jit.spec.settled() || body_code.jit.spec.settled();
        #[cfg(not(feature = "jit"))]
        let settled = false;
        if plan.spec.get().is_none() && !settled {
            return None;
        }
        let spec = plan.spec.body_for(args, || {
            let target = SpecTarget::method(plan);
            let compiled = super::vm_spec_body::SpecBody::compile(target, cc, body_code, args);
            match &compiled {
                Some(body) => super::vm_spec_tier::record_specialization(body.guard_count()),
                None => {
                    super::vm_spec_tier::record_declined();
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] declined {}.{method_sym}", plan.owner);
                    }
                }
            }
            compiled
        })?;
        if spec.disabled.load(Relaxed) {
            return None;
        }
        // The process gates every kernel asks (`try_method_kernel`), the slot
        // frame's entry state, and, for a body that stores, the store lane's
        // program-wide latches (`commit_phase_stores`).
        if super::vm_jit::user_infix_declared()
            || self.dispatch.compiled_bodies_miss_a_wrap()
            || !self.slot_frame_entry_ok(&plan.slot_atomic_names)
            || (spec.stores
                && (!self.mark_ctx.store_flags_clear()
                    || !self.coherence.pending_alias_bind_names.is_empty()))
        {
            return None;
        }
        if !self.spec_captures_answer(spec, &SpecTarget::method(plan), body_code) {
            return None;
        }
        if !spec.args_proved.load(Relaxed) {
            if !*lean_args.get_or_insert_with(|| self.lean_args_ok(def, plan.arg_types(), args)) {
                return None;
            }
            if spec.kinds_fix_arg_gate() && self.param_types_fix_arg_gate(def) {
                spec.args_proved.store(true, Relaxed);
            }
        }
        // (A light run is never continued by a frame.)
        if light.is_none() && spec.calls() && !spec_resume_frame_ok(plan, body_code, cc) {
            return None;
        }
        let mut stores = SpecStores::new();
        // `self` is the object itself, also when a `$` holds it as one item.
        let bare = target
            .instance_is_itemized()
            .then(|| target.clone().with_instance_itemized(false));
        let target = bare.as_ref().unwrap_or(target);
        // A body that calls is a frame its callees' backtraces and
        // `callframe` see, as the slot frame pushes one: at its first call
        // that is really made when nothing else in it looks at the frame.
        let frame = LazyFrame::new(plan, method_sym);
        let run = SpecRun {
            held_back: false,
            upvalues: &[],
            frame: spec.calls().then_some(&frame),
            light,
            spec,
            target: SpecTarget::method(plan),
            cc,
            body: body_code,
            fns: def.compiled_fns.as_deref(),
            receiver: target,
            args,
        };
        if !spec.lazy_frame {
            self.spec_ensure_frame(&run)?;
        }
        // As the lean frame: the body's names resolve from the package of the
        // class that declares the method, not from the caller's.
        let package = spec
            .asks_names
            .then(|| match plan.facts {
                Some(facts) => facts.body_package,
                None => self.method_body_package(plan.owner.as_str(), plan.owner, def),
            })
            .flatten();
        let saved_package = package.map(|package| {
            let saved = self.current_package_sym();
            self.set_current_package_sym(package);
            saved
        });
        let end = self.run_spec_body(&run, &mut stores);
        if let Some(saved) = saved_package {
            self.set_current_package_sym(saved);
        }
        let end = match end {
            // A body whose calls all ran frameless (pure leaf closures)
            // still holds its stores; past a real call none are left.
            RunEnd::Value(v) if !self.commit_spec_stores(body_code, target, &mut stores) => {
                drop(v);
                RunEnd::Bail
            }
            end => end,
        };
        if frame.is_pushed() {
            self.pop_routine();
        }
        let value = match end {
            RunEnd::Value(v) => v,
            RunEnd::Err(e) => {
                spec.bail_streak.store(0, Relaxed);
                return Some(Err(e));
            }
            // The call is made in full next, and counts there.
            RunEnd::Bail | RunEnd::Stop(_) if light.is_some() && spec.calls() => {
                spec.light_misses.fetch_add(1, Relaxed);
                return None;
            }
            RunEnd::Bail | RunEnd::Stop(_) => {
                // A stop hands the frame the work done so far, so the run was
                // progress, not waste: only a bail (a rerun from the start)
                // counts toward giving up. The stress mode stops every run on
                // purpose.
                if matches!(end, RunEnd::Bail)
                    && !super::vm_spec_tier::spec_stress()
                    && spec.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_SPEC_BAIL_STREAK
                {
                    spec.disabled.store(true, Relaxed);
                }
                super::vm_spec_tier::record_deopt(super::vm_spec_tier::DeoptReason::Unhandled);
                if let RunEnd::Stop(r) = end {
                    *resume = Some(r);
                }
                return None;
            }
        };
        spec.bail_streak.store(0, Relaxed);
        if light.is_some() && spec.light_misses.load(Relaxed) != 0 {
            spec.light_misses.store(0, Relaxed);
        }
        super::vm_spec_tier::record_entry();
        self.dispatch.discard_pending_call_arg_sources();
        self.coherence.pending_rw_writeback_sources.clear();
        if spec.returns_self {
            return Some(Ok(value));
        }
        Some(Ok(super::vm_method_body_run::method_frame_result_sharing(
            target, value,
        )))
    }

    /// Push the routine-stack entry of a spec body that calls, as the slot
    /// frame pushes its own (`call_compiled_method_slot_in_unit`).
    // Cost: O(1).
    pub(super) fn push_spec_routine(
        &mut self,
        (plan, method_sym): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        target: &Value,
    ) {
        let def = &*plan.def;
        let callable_id = crate::value::next_instance_id();
        let role = match plan.facts {
            Some(facts) => facts.role_context,
            None => super::vm_method_call_plan::MethodFrameFacts::role_context_of(
                false, plan.owner, def,
            ),
        };
        self.push_method_routine_with_location(
            plan.owner,
            def.lexical_package,
            method_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            def.source_file_sym(),
            def.is_submethod,
            def.is_hidden_from_backtrace,
            callable_id,
            crate::runtime::routine_stack::FrameFixtures {
                invocant: Some(target.clone()),
                class: Some(Value::package(plan.owner)),
                role,
            },
            true,
        );
    }

    /// No parameter's type default is resolved per call
    /// (`vm_type_default_param`), and no positional one's type looks at more than the argument's kind
    /// or class: none is a subset (a `where` on the value), a coercion or a
    /// parameterized type. With `SpecBody::kinds_fix_arg_gate`, one passing
    /// argument gate holds for every later call with the same entry kinds.
    // Cost: O(p), p = parameters.
    pub(super) fn param_types_fix_arg_gate(&self, def: &crate::runtime::MethodDef) -> bool {
        let subsets = &self.types.registry().subsets;
        def.param_defs.iter().enumerate().all(|(idx, pd)| {
            super::vm_type_default_param::type_default_site(def, idx).is_none()
                && pd.where_constraint.is_none()
                && pd.type_constraint.as_deref().is_none_or(|t| {
                    let root = t.split(':').next().unwrap_or(t);
                    // `UInt` looks at the value.
                    !t.contains(['(', '[', '{']) && root != "UInt" && !subsets.contains_key(root)
                })
        })
    }

    /// The body's value `v` as the method returns it under its return spec
    /// (`SpecReturn`). A checked spec runs the frame's check for a result
    /// kind it has not passed yet, and remembers a kind that decides it;
    /// `None` (a bail, so the frame reports the failure) when the check
    /// fails or the kind does not decide it.
    // Cost: O(1) for a remembered kind; the frame's return check otherwise
    // (each time for a spec that names a value).
    pub(super) fn spec_return_value(
        &mut self,
        spec: &SpecBody,
        target: SpecTarget<'_>,
        cc: &CompiledCode,
        v: Value,
    ) -> Option<Value> {
        use super::vm_spec_body::{SpecReturn, kind_fixes_type_check};
        // A sub's frame decides whether a returned container reaches the
        // caller or its value does (ADR-20111).
        // A block's always reaches it (`closure_keeps_container`).
        // So does the Scalar of a parameter that a routine the body called
        // returned (`sub f(&g, $x) { g($x) }`): a frame hands it on.
        if !target.receiver && matches!(v.view(), ValueView::Scalar(_) | ValueView::ContainerRef(_))
        {
            let kept = if target.closure {
                !cc.is_routine
            } else {
                spec.calls() && v.is_parameter_scalar()
            };
            return (kept && matches!(spec.ret, SpecReturn::Plain)).then_some(v);
        }
        match spec.ret {
            SpecReturn::Plain => return Some(v),
            SpecReturn::Nil => return Some(Value::NIL),
            SpecReturn::Checked => {}
        }
        let kind = crate::opcode::spec_profile::observed_kind(&v);
        if spec.ret_kinds.iter().any(|k| k.load(Relaxed) == kind) {
            return Some(v);
        }
        let declared = target.def.return_type.as_deref()?;
        // `--> True`, `--> Red` (an enum value): the result is that value
        // whatever the body's is, so the body's kind says nothing.
        if self.is_definite_return_spec(declared) {
            return self
                .finalize_planned_return(cc, target.def, target.owner, Ok(v))
                .ok();
        }
        let root = declared.split(':').next()?;
        if !(kind_fixes_type_check(kind) || aggregate_kind_fixes_return(kind, root))
            || super::vm_spec_body_typed::value_decides_type(root)
            || self.types.registry().subsets.contains_key(root)
        {
            return None;
        }
        let checked = self
            .finalize_planned_return(cc, target.def, target.owner, Ok(v))
            .ok()?;
        if let Some(free) = spec.ret_kinds.iter().find(|k| k.load(Relaxed) == 0) {
            free.store(kind, Relaxed);
        }
        Some(checked)
    }

    /// Store every buffered value into `receiver`'s attributes as one step,
    /// or none, as a phase-step kernel commits its stores
    /// (`commit_phase_stores`, ADR-22710 D3). `false`: nothing was stored.
    // Cost: O(s), s = stores.
    pub(super) fn commit_spec_stores(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        stores: &mut SpecStores,
    ) -> bool {
        let done = self.commit_spec_stores_taking(body, receiver, stores);
        // Every buffered value was taken: later reads go to the receiver.
        stores.len = 0;
        done
    }

    /// One attribute store made at once, past a body's first effect, as
    /// `commit_spec_stores` makes a single one. `false`: nothing stored.
    // Cost: O(1).
    pub(super) fn spec_store_now(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        idx: u32,
        value: Value,
    ) -> bool {
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return false;
        };
        let Some((layout_id, slot)) = body.attr_sites.cached(body.attr_site_words(), idx as usize)
        else {
            return false;
        };
        let allow_typed = self.types.subsets_keep_core_names();
        match attributes.store_slot_checked(layout_id, slot, value, allow_typed) {
            Ok(key) => {
                self.types.record_build_attr_write(&attributes, key);
                true
            }
            Err(value) => self
                .spec_store_typed_object(body, receiver, idx, (layout_id, slot), value)
                .is_ok(),
        }
    }

    // Cost: O(s), s = stores.
    fn commit_spec_stores_taking(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        stores: &mut SpecStores,
    ) -> bool {
        if stores.len == 0 {
            return true;
        }
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return false;
        };
        let words = body.attr_site_words();
        let allow_typed = self.types.subsets_keep_core_names();
        if stores.len == 1 {
            // One store, the common setter: the single-slot store (no
            // all-or-nothing step needed).
            let (idx, value) = stores.take(0);
            let Some((layout_id, slot)) = body.attr_sites.cached(words, idx as usize) else {
                return false;
            };
            return match attributes.store_slot_checked(layout_id, slot, value, allow_typed) {
                Ok(key) => {
                    self.types.record_build_attr_write(&attributes, key);
                    true
                }
                Err(value) => self
                    .spec_store_typed_object(body, receiver, idx, (layout_id, slot), value)
                    .is_ok(),
            };
        }
        let mut layout = None;
        let mut items = Vec::with_capacity(stores.len);
        for i in 0..stores.len {
            let (idx, value) = stores.take(i);
            let Some((layout_id, slot)) = body.attr_sites.cached(words, idx as usize) else {
                return false;
            };
            // The compiler refused atomic names and stores each slot once.
            if *layout.get_or_insert(layout_id) != layout_id {
                return false;
            }
            items.push((slot, value));
        }
        let Some(layout_id) = layout else {
            return false;
        };
        // Attributes that any scalar or a core type goes into, the common ones,
        // need no more than the slot's own check.
        let stored = match attributes.store_slots_checked(layout_id, items, allow_typed, 0) {
            Ok(keys) => Ok(keys),
            Err(items) => {
                let mut admitted = 0u64;
                for (i, (slot, value)) in items.iter().enumerate() {
                    // (`take` left the local slot in place.)
                    let idx = stores.items[i].0;
                    if self.attr_store_admits(body, receiver, idx, (layout_id, *slot), value) {
                        admitted |= 1 << i;
                    }
                }
                if admitted == 0 {
                    return false;
                }
                attributes.store_slots_checked(layout_id, items, allow_typed, admitted)
            }
        };
        let Ok(keys) = stored else {
            return false;
        };
        for key in keys {
            self.types.record_build_attr_write(&attributes, key);
        }
        true
    }
}

/// Whether the frame `run_planned_method_frame` gives this call runs the
/// very code `body` the spec body was compiled from: the slot frame its slot
/// body, the lean frame the method's own code `cc`. Only that frame can
/// continue a body part-way (`SpecResume`); a slot frame on a replayed body
/// runs another copy.
// Cost: O(1).
fn spec_resume_frame_ok(
    plan: &super::vm_method_call_plan::MethodCallPlan,
    body: &CompiledCode,
    cc: &CompiledCode,
) -> bool {
    let slot = plan.slot_frame
        && plan.slot_body.is_some()
        && plan
            .slot_return_guard
            .is_none_or(super::vm_method_slot_frame::slot_return_guard_ok);
    if slot {
        plan.slot_replay.is_none()
            && plan
                .slot_body
                .as_deref()
                .is_some_and(|b| std::ptr::eq(b, body))
    } else {
        std::ptr::eq(body, cc)
    }
}

/// Seed a frame that continues a stopped spec body (`SpecResume`): its `my`
/// values into their slots and its value stack, then the writebacks its
/// last call left (as the call site applies them). The op to start at: 0
/// without a resume.
// Cost: O(s + k), s = stack values, k = `my` scalars; O(i) more for one whose
// name a caller marked readonly, i = the op it stopped at.
pub(super) fn apply_spec_resume(
    vm: &mut Interpreter,
    code: &CompiledCode,
    resume: Option<Box<SpecResume>>,
) -> usize {
    let Some(resume) = resume else {
        return 0;
    };
    for at in resume.typed_decls {
        let at = usize::from(at);
        if let Some(OpCode::SetVarTypeScoped { name_idx, tc_idx }) = code.ops.get(at) {
            let mut ip = at;
            // The body checked the declaration's value against the same
            // constraint, so registering it cannot fail on that value.
            let _ = vm.exec_set_var_type(code, &mut ip, *name_idx, *tc_idx, true, false);
        }
    }
    for (slot, value) in resume.locals {
        if slot == super::vm_spec_try::ERROR_SLOT {
            // (A frame starts with `$!` as `Nil`.)
            if !value.is_nil() {
                vm.env_mut().assign_error_var(value);
            }
            continue;
        }
        if slot == super::vm_spec_match_truth::MATCH_SLOT {
            vm.file_kept_match(value);
            continue;
        }
        let idx = slot as usize;
        // A `my %h` or `my @x` that a later block reads by name has an env
        // mirror, which its declaration writes (`exec_set_local_decl_hash_fast`).
        let bits = code.env_free_decl_static(idx);
        let mirrored = match value.view() {
            ValueView::Hash(_) => bits & crate::opcode::ENV_FREE_DECL_HASH_SYNCED != 0,
            ValueView::Array(..) => bits & crate::opcode::ENV_FREE_DECL_ARRAY_SYNCED != 0,
            _ => false,
        };
        if mirrored && let Some(name) = code.locals.get(idx) {
            vm.set_env_plain_lexical(name, code.locals_sym.get(idx).copied(), value.clone());
        }
        // The declaration the body ran for it is of a new variable: a
        // readonly mark on the name is of a caller's (`for @l -> $y`). A
        // declaration still ahead of the frame takes the mark away itself.
        if !vm.lexicals.no_readonly_vars()
            && let Some(&sym) = code.locals_sym.get(idx)
            && vm.lexicals.is_readonly_sym(sym)
            && code.ops[..resume.ip].iter().any(|op| {
                matches!(op, OpCode::SetVarDynamic { local_slot: Some(declared), .. }
                    if *declared == slot)
            })
        {
            vm.lexicals.unmark_readonly_sym(sym);
        }
        if let Some(local) = vm.locals.get_mut(idx) {
            *local = value;
            // A `my @x` / `my %h` that a closure captures lives in the cell
            // its declaration makes (`needs_cell_captured_containers`).
            if bits & crate::opcode::ENV_FREE_DECL_CELLED != 0 {
                vm.box_decl_local_container_cell(code, idx, true);
            }
        }
    }
    for (slot, value) in resume.seed_stores {
        // The slot may hold the cell a closure shares and have an env mirror,
        // which the assignment's own op writes. The body checked the value
        // against the parameter's type, so the store cannot fail on it.
        vm.stack.push(value);
        let _ = vm.exec_set_local_op(code, slot);
    }
    vm.stack.extend(resume.stack);
    // (The two states are never both set: neither construct nests the other.)
    if let Some(state) = resume.for_resume {
        vm.async_state.gather_for_loop_resume = Some(state);
    }
    vm.topic_state.given_starts_at = resume.given_from;
    if resume.drain {
        vm.apply_pending_rw_writeback(code);
        vm.drain_pending_local_updates_after_call(code);
    }
    resume.ip
}

/// Whether every value of the built-in aggregate kind `kind` passes or
/// fails a return check against the type named `root` alike: a Hash or Map
/// of any element type is a `Map`, a List or Array of any kind is a `List`. With
/// such a root the check's answer for one value of the kind is its answer
/// for all of them (a smiley only asks definedness, which every such value
/// has), so `spec_return_value` may remember the kind once it passed.
// Cost: O(1).
fn aggregate_kind_fixes_return(kind: u32, root: &str) -> bool {
    use crate::opcode::spec_profile as sp;
    match kind {
        sp::KIND_HASH => matches!(root, "Map" | "Associative" | "Cool" | "Any" | "Mu"),
        sp::KIND_ARRAY => matches!(
            root,
            "List" | "Positional" | "Iterable" | "Cool" | "Any" | "Mu"
        ),
        _ => false,
    }
}
