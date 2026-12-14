//! Replaying a method-call plan (`vm_method_call_plan`) for a lane hit.

use super::*;
use crate::vm::vm_method_call_attrs::CallAttrs;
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
        // An instance, or a planned class's type object (no attribute cell).
        let (class_sym, attrs_cell, target_id) = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => (class_name, Some(attributes.clone()), Some(id)),
            ValueView::Package(name) => (name, None, None),
            _ => unreachable!("a method-call plan is only looked up for a class receiver"),
        };
        // The one per-instance input of the gate (see the module docs), and
        // a private method's per-call permission check: a caller the private
        // dispatch arm would refuse takes the whole path, as it did unplanned.
        if attrs_cell
            .as_ref()
            .is_some_and(|cell| CallAttrs::Cell(cell).has_alias_meta())
            || (plan.private && !self.can_fast_dispatch_private_method_vm(plan.owner.as_str()))
        {
            return PlanReplay::Declined(target, args);
        }
        // The per-call half of the gate for a container parameter: an
        // argument this replay cannot bind on the fast binder (a source the
        // promotion cannot serve) takes the dispatch tail, as the first call
        // with that shape did.
        let def = &*plan.def;
        let cc = def
            .compiled_code
            .as_ref()
            .expect("a planned method is compiled");
        let mut args = args;
        if plan.container_params {
            if !self.method_container_args_light(def, cc, &args) {
                return PlanReplay::Declined(target, args);
            }
            // While the caller's frame is still current, as the tail does.
            self.promote_method_container_args(def, &mut args);
        }
        // An explicit `*%h`'s leftover arguments, checked per call like the
        // container parameters above; promoted below, once the deferral
        // frame has recorded the arguments as they arrived.
        if plan.named_slurpy && !self.method_named_slurpy_args_light(def, &args) {
            return PlanReplay::Declined(target, args);
        }
        // A method kernel answers a closed-arithmetic slot body without a
        // frame; a bail leaves everything as it was for the frame below.
        if let (Some(kernel), Some(body)) = (&plan.kernel, plan.slot_body.as_deref())
            && plan.lean
            && self.slot_frame_entry_ok(&plan.slot_atomic_names)
            && self.lean_args_ok(def, &args)
            && let Some(value) = self.try_method_kernel(kernel, body, &target, &args)
        {
            self.discard_pending_call_arg_sources();
            self.pending_skip_constraint_recheck = false;
            self.coherence.pending_rw_writeback_sources.clear();
            return PlanReplay::Done(Ok(value));
        }
        self.dispatch.method_dispatch_pure = false;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
        let armed = site.is_some_and(|(code, target_name)| {
            self.arm_raw_invocant_arrival(code, target_name, &target, method_sym, &args)
        });
        let owner = plan.owner;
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
                self.disarm_raw_invocant_arrival(armed);
                return PlanReplay::Done(Err(e));
            }
        };
        // While the caller's frame is still current (`vm_method_named_slurpy`).
        if plan.named_slurpy {
            self.promote_method_named_slurpy_args(def, &mut args);
        }
        // `arm_multi_method_winner_trust` for a non-multi winner, and
        // `call_compiled_method_in_unit`'s entry, which clears the rw
        // writeback list this call's site drains.
        self.pending_skip_constraint_recheck = false;
        self.coherence.pending_rw_writeback_sources.clear();
        let empty_fns = CompiledFns::default();
        let fns_ref = def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        let method_result = if plan.lean && self.lean_args_ok(def, &args) {
            // The fast binder's attribute-default registration, for the
            // frames below (`vm_method_attr_defaults`).
            if let Some(cell) = &attrs_cell {
                self.register_method_attr_var_defaults(
                    owner.as_str(),
                    class_sym.as_str(),
                    plan.attr_defaults,
                    cell,
                );
            }
            let call = super::vm_method_lean_frame::LeanMethodCall {
                receiver_class: class_sym,
                owner_sym: owner,
                method_sym,
                method_def: def,
                cc,
                compiled_fns: fns_ref,
                body_package: plan.facts.map(|facts| facts.body_package),
                can_skip_merge: plan.can_skip_merge,
                slot_body: plan.slot_body.as_deref(),
                attr_slots: None,
            };
            if plan.slot_frame && self.slot_frame_entry_ok(&plan.slot_atomic_names) {
                self.call_compiled_method_slot(&call, args, target)
            } else {
                self.call_compiled_method_lean(&call, args, target)
            }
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
                },
            )
        };
        if pushed_dispatch {
            self.pop_method_dispatch();
        }
        self.pop_method_samewith_context();
        self.disarm_raw_invocant_arrival(armed);
        let result = self.finish_compiled_method_mut_call(
            class_sym,
            target_id,
            attrs_cell.as_ref(),
            def,
            method_result,
        );
        if let Err(e) = &result
            && Self::is_method_not_found_error(e)
        {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "notfound");
        }
        PlanReplay::Done(result)
    }
}

/// What [`Interpreter::replay_method_call_plan`] did with a call.
pub(crate) enum PlanReplay {
    /// The plan ran the call; its result.
    Done(Result<Value, RuntimeError>),
    /// A per-call check declined: the receiver and arguments, unchanged, for
    /// the caller's full path.
    Declined(Value, Vec<Value>),
}
