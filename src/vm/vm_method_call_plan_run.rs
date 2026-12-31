//! Replaying a method-call plan (`vm_method_call_plan`) for a lane hit.

use super::*;
use crate::vm::vm_method_call_plan::{MethodCallPlan, MethodFastHints};

impl Interpreter {
    /// Replay `plan` for a lane hit: the dispatch tail's per-call effects
    /// around the fast binder, with the resolution and the gate taken from
    /// the plan. Pushes the call's result.
    // Cost: O(1) beyond the method body and its binding.
    pub(super) fn run_method_call_plan(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: Value,
        method_sym: Symbol,
        plan: &MethodCallPlan,
        args: Vec<Value>,
    ) -> Result<(), RuntimeError> {
        match self.replay_method_call_plan(
            Some((code, target_name)),
            target,
            method_sym,
            plan,
            args,
        ) {
            PlanReplay::Done(result) => {
                self.stack.push(result?);
                Ok(())
            }
            PlanReplay::Declined(target, args) => {
                self.run_plain_method_lane(code, target_name, target, method_sym, args)
            }
        }
    }

    /// The body of [`Self::run_method_call_plan`] without a call site:
    /// `site` is the calling chunk and the receiver's variable name when the
    /// call has one (a raw-invocant arrival is armed only then). A per-call
    /// check the replay cannot serve hands the call back untouched
    /// ([`PlanReplay::Declined`]), for the caller's own full path. Shared by
    /// the plain lane and a Method-object call (ADR-12875 D5).
    // Cost: O(1) beyond the method body and its binding.
    pub(crate) fn replay_method_call_plan(
        &mut self,
        site: Option<(&CompiledCode, &str)>,
        target: Value,
        method_sym: Symbol,
        plan: &MethodCallPlan,
        args: Vec<Value>,
    ) -> PlanReplay {
        // ADR-0100 (#22977): a planned kernel or specialized body that calls
        // back into a plan recurses natively with no frame entry of its own
        // in between, so the headroom is checked here as at every call entry.
        if self.stack_check_due() {
            crate::grow_and_reenter!(
                self.replay_method_call_plan(site, target, method_sym, plan, args)
            );
            if let Err(e) = crate::vm::vm_stack_guard::check_now() {
                return PlanReplay::Done(Err(e));
            }
        }
        // An instance, or a planned class's type object (no attribute cell).
        // The instance answers through the header peek (ADR-22594).
        let (class_sym, attrs_cell, target_id) = match target.as_instance() {
            Some(crate::value::InstancePeek {
                class_name,
                attributes,
                id,
            }) => (class_name, Some(attributes.clone()), Some(id)),
            None => match target.view() {
                ValueView::Package(name) => (name, None, None),
                // `P but R` calls as its composed class (`vm_method_site_ic_mixin`).
                ValueView::Mixin(inner, mixins) if inner.is_package_value() => {
                    match self.mixin_type_object_class_of(inner, mixins) {
                        Some(class) => (class, None, None),
                        None => return PlanReplay::Declined(target, args),
                    }
                }
                // A plan is only looked up for a class receiver; anything
                // else declines to the general path rather than panicking.
                _ => return PlanReplay::Declined(target, args),
            },
        };
        let mut args = args;
        if !self.method_call_plan_admits(plan, &mut args) {
            return PlanReplay::Declined(target, args);
        }
        // The callee's own `use fatal` state for everything the replay runs
        // (#22988): its kernel or specialized body runs with no frame entry
        // of its own to reset it, and a site in a `try` body reaches here.
        let callee_fatal = plan
            .def
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.method_fatal_pragma);
        let saved_lexical_fatal_mode =
            std::mem::replace(&mut self.module.lexical_fatal_mode, callee_fatal);
        let replay = self.replay_admitted_method_call_plan(
            site,
            (target, class_sym, attrs_cell, target_id),
            method_sym,
            plan,
            args,
        );
        self.module.lexical_fatal_mode = saved_lexical_fatal_mode;
        replay
    }

    /// [`Self::replay_method_call_plan`] once the plan admitted the call.
    // Cost: O(1) beyond the method body and its binding.
    fn replay_admitted_method_call_plan(
        &mut self,
        site: Option<(&CompiledCode, &str)>,
        (target, class_sym, attrs_cell, target_id): (
            Value,
            Symbol,
            Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
            Option<u64>,
        ),
        method_sym: Symbol,
        plan: &MethodCallPlan,
        args: Vec<Value>,
    ) -> PlanReplay {
        let mut lean_args = None;
        let mut resume = None;
        if let Some(result) = self.try_planned_method_kernel(
            (plan, method_sym),
            &target,
            &args,
            &mut lean_args,
            &mut resume,
        ) {
            return PlanReplay::Done(result);
        }
        PlanReplay::Done(self.run_replayed_method_frame(
            site,
            (target, class_sym, attrs_cell, target_id),
            method_sym,
            plan,
            args,
            (lean_args, resume),
        ))
    }

    /// The frame of an admitted plan's call that neither a kernel nor a
    /// compiled body finished: its deferral frame and the frame `plan`
    /// decided, continuing at `resume` when a compiled body stopped there.
    /// `lean_args` as for [`Self::run_planned_method_frame`].
    // Cost: O(1) beyond the method body and its binding.
    pub(super) fn run_replayed_method_frame(
        &mut self,
        site: Option<(&CompiledCode, &str)>,
        (target, class_sym, attrs_cell, target_id): (
            Value,
            Symbol,
            Option<crate::gc::Gc<crate::value::InstanceAttrs>>,
            Option<u64>,
        ),
        method_sym: Symbol,
        plan: &MethodCallPlan,
        mut args: Vec<Value>,
        (mut lean_args, resume): (Option<bool>, Option<Box<super::vm_spec_run::SpecResume>>),
    ) -> Result<Value, RuntimeError> {
        let def = &*plan.def;
        self.dispatch.method_dispatch_pure = false;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
        let armed = site.is_some_and(|(code, target_name)| {
            self.arm_raw_invocant_arrival(code, target_name, &target, method_sym, &args)
        });
        let owner = plan.owner;
        if self.seat_special_arguments(method_sym, &mut args) {
            lean_args = None;
        }
        let pushed_dispatch = loan_env!(
            self,
            push_method_dispatch_frame_sym_ref(
                class_sym,
                method_sym,
                &args,
                &target,
                Some((owner, def))
            )
        );
        let pushed_dispatch = match pushed_dispatch {
            Ok(pushed) => pushed,
            Err(e) => {
                self.dispatch.disarm_raw_invocant_arrival(armed);
                return Err(e);
            }
        };
        // While the caller's frame is still current (`vm_method_named_slurpy`).
        if plan.named_slurpy {
            self.promote_method_named_slurpy_args(def, &mut args);
            lean_args = None;
        }
        let method_result = self.run_planned_method_frame(
            (class_sym, method_sym),
            plan,
            attrs_cell.as_ref(),
            args,
            target,
            (lean_args, resume),
        );
        if pushed_dispatch {
            self.dispatch.pop_method_dispatch();
        }
        self.dispatch.pop_method_samewith_context();
        self.dispatch.disarm_raw_invocant_arrival(armed);
        let result = self.finish_compiled_method_mut_call(
            class_sym,
            target_id,
            attrs_cell.as_ref(),
            def,
            method_result,
        );
        if let Err(e) = &result
            && crate::vm::vm_call_helpers::is_method_not_found_error(e)
        {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "notfound");
        }
        result
    }

    /// The per-call half of a plan's gate (shared by every replay): `false`
    /// when this call must take its caller's full path. Promotes container
    /// arguments while the caller's frame is still current, as the dispatch
    /// tail does.
    // Cost: O(a), a = arguments.
    pub(crate) fn method_call_plan_admits(
        &mut self,
        plan: &MethodCallPlan,
        args: &mut [Value],
    ) -> bool {
        // A private method's per-call permission check: a caller the private
        // dispatch arm would refuse takes the whole path, as it did unplanned.
        if plan.private && !self.can_fast_dispatch_private_method_vm(plan.owner.as_str()) {
            return false;
        }
        // A subset (`UInt :$n`) reads the value given, which the plan's key
        // does not fix, and the fast binder trusts the gate for it.
        if plan.per_call_args && !named_subsets_admit(&plan.def, args) {
            return false;
        }
        // The per-call half of the gate for a container parameter: an
        // argument this replay cannot bind on the fast binder (a source the
        // promotion cannot serve) takes the dispatch tail, as the first call
        // with that shape did.
        let def = &*plan.def;
        if plan.container_params {
            let Some(cc) = def.compiled_code.as_ref() else {
                return false;
            };
            if !self.method_container_args_light(def, cc, args) {
                return false;
            }
            self.promote_method_container_args(def, args);
        }
        if plan.array_slurpy.is_some_and(|lead| {
            !crate::vm::vm_method_array_slurpy::array_slurpy_args_light(lead, args)
        }) {
            return false;
        }
        // An explicit `*%h`'s leftover arguments, checked per call like the
        // container parameters above; promoted once the deferral frame has
        // recorded the arguments as they arrived.
        !plan.named_slurpy || self.method_named_slurpy_args_light(def, args)
    }

    /// A method kernel answers a closed-arithmetic slot body without a
    /// frame; `None` (a bail) leaves everything as it was for the frame.
    // Cost: O(1) beyond the kernel.
    pub(crate) fn try_planned_method_kernel(
        &mut self,
        (plan, method_sym): (&MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
        lean_args: &mut Option<bool>,
        resume: &mut Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        let Some((kernel, body)) = plan.live_kernel() else {
            // The specializing tier's compiled body (ADR-22739) for a plan
            // with no kernel left: its result, or where it stopped for the frame.
            if plan.lean_but_slurpy {
                return self.try_slurpy_method_spec((plan, method_sym), target, args, resume);
            }
            return self.try_planned_method_spec(
                (plan, method_sym),
                target,
                args,
                lean_args,
                resume,
            );
        };
        self.run_planned_kernel(plan, (kernel, body), target, args, lean_args)
            .map(Ok)
    }

    /// [`Self::try_planned_method_kernel`] for `plan`'s live kernel
    /// (`MethodCallPlan::live_kernel`), and nothing but it.
    // Cost: O(1) beyond the kernel.
    pub(super) fn run_planned_kernel(
        &mut self,
        plan: &MethodCallPlan,
        (kernel, body): (&super::vm_method_kernel::MethodKernel, &CompiledCode),
        target: &Value,
        args: &[Value],
        lean_args: &mut Option<bool>,
    ) -> Option<Value> {
        if !(plan.lean && self.slot_frame_entry_ok(&plan.slot_atomic_names)) {
            return None;
        }
        // The frame below asks the same of the same arguments when the
        // kernel bails: it reads this answer instead (`lean_args`).
        let args_ok = self.lean_args_ok(&plan.def, plan.arg_types(), args);
        *lean_args = Some(args_ok);
        if !args_ok {
            return None;
        }
        let value = self.try_method_kernel(kernel, body, target, &plan.filled_args(args))?;
        self.dispatch.discard_pending_call_arg_sources();
        self.coherence.pending_rw_writeback_sources.clear();
        Some(value)
    }

    /// Enter the frame `plan` decided (slot, lean or fast binder) for one
    /// call whose deferral frame is already in place, and run the body.
    /// `lean_args` is `lean_args_ok` for these very arguments when the
    /// kernel attempt already asked it. The names are `(receiver class,
    /// method)`.
    // Cost: O(1) beyond the method body and its binding.
    pub(crate) fn run_planned_method_frame(
        &mut self,
        (class_sym, method_sym): (Symbol, Symbol),
        plan: &MethodCallPlan,
        attrs_cell: Option<&crate::gc::Gc<crate::value::InstanceAttrs>>,
        mut args: Vec<Value>,
        target: Value,
        (lean_args, mut resume): (Option<bool>, Option<Box<super::vm_spec_run::SpecResume>>),
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        let owner = plan.owner;
        let def = &*plan.def;
        let Some(cc) = def.compiled_code.as_ref() else {
            return Err(RuntimeError::new("a planned method has no compiled code"));
        };
        // `call_compiled_method_in_unit`'s entry, which clears the rw
        // writeback list this call's site drains.
        self.coherence.pending_rw_writeback_sources.clear();
        let empty_fns = CompiledFns::default();
        let fns_ref = def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        // A `*@x` binds on the lean frame as the Array its arguments are
        // packed into: the one a compiled body that stopped ran with.
        let packed = if !plan.lean_but_slurpy {
            None
        } else if let Some(resume) = &mut resume {
            resume.packed_args.take()
        } else {
            self.pack_method_slurpy(plan, &args)
                .filter(|packed| self.lean_args_ok(def, plan.arg_types(), packed))
        };
        let lean = packed.is_some()
            || ((plan.lean || plan.lean_but_defaults)
                && (lean_args.unwrap_or_else(|| self.lean_args_ok(def, plan.arg_types(), &args))
                    // An argument a coercing parameter converts first.
                    || (resume.is_none()
                        && self.convert_planned_args(def, &mut args)
                        && self.lean_args_ok(def, plan.arg_types(), &args))));
        if lean {
            let mut args = packed.unwrap_or(args);
            args.extend(plan.fills.iter().cloned());
            // The fast binder's attribute-default registration, for the
            // frames below (`vm_method_attr_defaults`).
            if let Some(cell) = attrs_cell {
                self.register_method_attr_var_defaults(owner, class_sym, plan.attr_defaults, cell);
            }
            // A body with type words runs as a slot frame once its replay is
            // recorded and its guard holds (`vm_method_slot_replay`).
            let slot_body = match &plan.slot_replay {
                None => plan.slot_body.as_deref(),
                // A construction kernel answers from the memos the lean
                // frame fills in the method's own code, which a slot frame
                // running the replayed copy would leave cold.
                Some(replay) if plan.slot_frame && plan.kernel.is_none() => self
                    .slot_replay_body(replay, cc)
                    .filter(|_| self.slot_replay_guard_ok(replay)),
                Some(_) => None,
            };
            let call = super::vm_method_lean_frame::LeanMethodCall {
                receiver_class: class_sym,
                owner_sym: owner,
                method_sym,
                method_def: def,
                cc,
                compiled_fns: fns_ref,
                body_package: plan.facts.map(|facts| facts.body_package),
                // A lean plan's owner is never a role (`lean_frame_eligible`).
                role_context: match plan.facts {
                    Some(facts) => facts.role_context,
                    None => super::vm_method_call_plan::MethodFrameFacts::role_context_of(
                        false, owner, def,
                    ),
                },
                can_skip_merge: plan.can_skip_merge,
                installs_role_bindings: plan.installs_role_bindings,
                runs_wheres: plan.lean_but_defaults,
                slot_body,
                slot_overlay: plan.slot_overlay,
                slot_marks_params: plan.slot_marks_params,
                attr_slots: None,
            };
            if plan.slot_frame
                && call.slot_body.is_some()
                && self.slot_frame_entry_ok(&plan.slot_atomic_names)
                && plan
                    .slot_return_guard
                    .is_none_or(super::vm_method_slot_frame::slot_return_guard_ok)
            {
                self.call_compiled_method_slot(&call, args, target, resume)
            } else {
                // As the general binder: a redispatch reads the method's name
                // and invocant here when no frame has a candidate left.
                let redispatches = cc.uses_dispatcher;
                if redispatches {
                    self.push_method_samewith_context(
                        class_sym.as_str(),
                        method_sym.as_str(),
                        &args,
                        Some(target.clone()),
                    );
                }
                let result = self.call_compiled_method_lean(&call, args, target, resume);
                if redispatches {
                    self.dispatch.pop_method_samewith_context();
                }
                result
            }
        } else if resume.is_some() {
            Err(RuntimeError::new(
                "a specialized method stopped where no slot frame can continue it",
            ))
        } else {
            self.call_compiled_method_fast(
                class_sym.as_str(),
                owner,
                method_sym,
                def,
                cc,
                args,
                target,
                fns_ref,
                MethodFastHints {
                    can_skip_merge: plan.can_skip_merge,
                    facts: plan.facts,
                    // A guarded plan's guard ran the winner's `where` clauses.
                    skip_constraint_recheck: plan.where_guard.is_some(),
                },
            )
        }
    }
}

/// Whether the named parameters of `def` typed `UInt` take the values `args`
/// gives them.
// Cost: O(p + n * a), p = parameters, n = such parameters, a = arguments.
fn named_subsets_admit(def: &crate::runtime::MethodDef, args: &[Value]) -> bool {
    use crate::opcode::{FastParamCheck, FastParamType};
    def.param_defs.iter().enumerate().all(|(idx, pd)| {
        let Some(plan) = def.named_fast(idx).filter(|plan| {
            matches!(
                plan.check,
                FastParamCheck::Fast {
                    kind: FastParamType::UInt,
                    ..
                }
            )
        }) else {
            return true;
        };
        super::vm_named_param_keys::named_arg_value(pd, args)
            .is_none_or(|value| plan.accepts(&plan.supplied_value(pd, value)))
    })
}

/// What [`Interpreter::replay_method_call_plan`] did with a call.
pub(crate) enum PlanReplay {
    /// The plan ran the call; its result.
    Done(Result<Value, RuntimeError>),
    /// A per-call check declined: the receiver and arguments, unchanged, for
    /// the caller's full path.
    Declined(Value, Vec<Value>),
}
