//! A call site of a specialized body (ADR-22739) whose frame never planned
//! it: the method resolved and planned here, and remembered in the site's
//! inline cache.
//!
//! A frame's `CallMethod` plans its call at the dispatch tail
//! (`note_call_method_site_plan`), but only on the paths that reach that
//! tail. A call the frame answered elsewhere leaves the site's cache empty,
//! and the specialized body, which replays plans only, stopped there on
//! every run until it was disabled (`@!stack.tail.get-bounds` in
//! Math::NIntegrate's Composite transformer). The resolution here is the
//! dispatch tail's own (`resolve_method_with_owner_invocant`), under the
//! gates the tail's planning checks; the outcome, a plan or `Unplanned`, is
//! filed under the site so it is decided once per site and registry
//! generation.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;

/// Ends the argument keys of a plan filed by a compiled body for a call whose
/// arguments it holds as values: the frame's own site passes a `:$var` in its
/// container, which its entry's keys record, so that entry never matches.
// Cost: O(1).
pub(super) fn spec_args_marker() -> Symbol {
    crate::sym!("\u{0}spec-args")
}

impl Interpreter {
    /// The plan for the call of `method` on the instance `target` with
    /// `args` at the site `key`, resolved and filed under the site when the
    /// site has no entry for the receiver's class yet. `None`: no entry may
    /// be made, or the call is unplannable.
    // Cost: once per site, class and generation, the method resolution and
    // the plan decision, O(p * a), p = parameters, a = arguments; O(1)
    // afterwards (the site's entry answers first).
    pub(super) fn spec_call_plan_resolved(
        &mut self,
        key: (usize, u32),
        method: Symbol,
        target: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>> {
        let class = target.as_instance()?.class_name;
        // A site whose entry holds other argument keys keeps it: the plan is
        // filed under this call's own keys instead. So does one the frame
        // found unplannable, which a plan off the lean frame is to a frame's
        // site and not to a compiled body (`lean_but_slurpy`).
        let site_taken = match self.method_site_ic_entry(key, class, method) {
            None => false,
            Some((MethodSiteIcAction::Plan { .. } | MethodSiteIcAction::Unplanned, _)) => true,
            Some(_) => return None,
        };
        if method.as_str().starts_with('!')
            // (A `try` of the body itself does not reach the replayed callee.)
            || !self.method_site_ic_gates_clear_for_replay()
            || self.types.method_wrapped_on(class, method)
            || super::vm_call_method_plain_lane::spec_instance_method_excluded(method.as_str())
            || !self.plain_method_lane_class_eligible(class)
        {
            return None;
        }
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(args, &mut arg_keys) {
            return None;
        }
        let lane_key = |keys: &[Symbol]| {
            let mut keys = keys.to_vec();
            keys.push(spec_args_marker());
            (class, method, keys)
        };
        if site_taken && let Some(decided) = self.method_call_plan_lookup(&lane_key(&arg_keys)) {
            return decided;
        }
        let resolved =
            self.resolve_method_with_owner_invocant(class.as_str(), method.as_str(), args, target);
        let plan = match resolved {
            Ok(Some((owner, def))) if def.compiled_code.is_some() => {
                let def = std::sync::Arc::new(def);
                self.method_call_plan_for(method, owner, &def, target, args)
                    .filter(|plan| plan.lean || plan.lean_but_slurpy)
            }
            _ => None,
        };
        // (The frame asks other things of a plan off the lean frame, so that one
        // stays under the keys of a compiled body.)
        if site_taken || plan.as_ref().is_some_and(|plan| !plan.lean) {
            self.store_method_call_plan(lane_key(&arg_keys), plan.clone());
            return plan;
        }
        let action = match &plan {
            Some(plan) => MethodSiteIcAction::Plan {
                arg_keys: arg_keys.into(),
                plan: plan.clone(),
            },
            None => MethodSiteIcAction::Unplanned,
        };
        self.install_method_site_ic_at(key, (class, method, args.len()), action);
        plan
    }
}
