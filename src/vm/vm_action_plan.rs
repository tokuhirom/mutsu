//! Grammar action methods through the method-call plan table (ADR-22739).
//!
//! An action that binds its own `$/` is called with the reduced node as its
//! one positional argument (`call_action_method_resolved`). That call is an
//! ordinary method call on the actions object, so it may replay the plan
//! the plain-method lane would record for `(class, method, argument keys)`
//! (`method_call_plan_for`): the replay's lean frame, its kernel, and the
//! specializing tier's compiled body, instead of the general compiled-method
//! dispatch the action walk used. A call the plan cannot take (no plan for
//! the shape, a per-call check declining) runs that dispatch as before.

use super::*;

impl Interpreter {
    /// `actions.<method>(match_obj)` through its plan, for the action walk's
    /// direct call of the resolved `(owner, def)`. `None`, with nothing run,
    /// when no plan holds for the call.
    // Cost: O(1) hash probes on a plan hit plus the replay; the plan is
    // built once per key and registry generation.
    pub(crate) fn try_action_method_plan(
        &mut self,
        actions: &Value,
        (method, owner): (Symbol, Symbol),
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        match_obj: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !super::vm_spec_tier::spec_tier_enabled() || !self.method_site_ic_gates_clear() {
            return None;
        }
        let (class, type_object) = match actions.view() {
            ValueView::Instance { class_name, .. } => (class_name, false),
            ValueView::Package(name) => (name, true),
            _ => return None,
        };
        let args = std::slice::from_ref(match_obj);
        let mut keys = Vec::with_capacity(2);
        if !self.plain_lane_arg_keys_into(args, &mut keys) {
            return None;
        }
        if type_object {
            keys.push(super::vm_method_call_plan::type_object_marker());
        }
        let key = (class, method, keys);
        let plan = match self.method_call_plan_lookup(&key) {
            Some(plan) => plan?,
            None => {
                let plan = self.method_call_plan_for(method, owner, def, actions, args);
                if super::vm_spec_tier::spec_tier_why() {
                    eprintln!(
                        "[mutsu spec-tier] action plan {class}.{method}: {}",
                        plan.is_some()
                    );
                }
                self.store_method_call_plan(key, plan.clone());
                plan?
            }
        };
        let plan = Self::pick_method_call_plan(&plan, args)?;
        let replay = self.in_method_call(|vm| {
            vm.replay_method_call_plan(
                None,
                actions.clone(),
                method,
                &plan,
                vec![match_obj.clone()],
            )
        });
        match replay {
            super::vm_method_call_plan_run::PlanReplay::Done(result) => Some(result),
            super::vm_method_call_plan_run::PlanReplay::Declined(..) => None,
        }
    }
}
