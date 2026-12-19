//! A deferred call into a candidate enters the frame its plan decided
//! (ADR-12875 D4).
//!
//! `callsame`, `nextsame`, `callwith` and `nextwith` advance a method's
//! deferral frame to its next `Candidate` and used to run it through
//! `call_compiled_method`, which re-asks the whole fast-path gate
//! (`method_fast_gate`) and builds the frame from scratch on every call. The
//! gate's answer depends only on the receiver class, the candidate and the
//! argument type keys, exactly as for a plain call (`vm_method_call_plan`), so
//! the deferred call decides a [`MethodCallPlan`] once per such key and
//! registry write generation and replays it: the plan's per-call checks, then
//! the slot, lean or fast-binder frame it chose.
//!
//! The key holds the candidate itself (the shared declaration the deferral
//! expansion hands every frame, ADR-12875 D2), not the receiver's own
//! resolution of the name. A child's `callsame` into its parent's method is
//! the common case, and there the receiver's plain plan resolves to the
//! child's declaration, so it is no use for the parent's. The plan still
//! reads the receiver class (attribute defaults, role bindings), which the
//! key holds too.
//!
//! The deferral frame is already in place (the advance leaves it live, so a
//! deferral inside the candidate continues the same chain): unlike a plain
//! replay, this one pushes no dispatch frame and no samewith context.

use super::*;
use crate::vm::vm_method_call_plan::MethodCallPlan;

/// The receiver class, the method name as dispatched, the candidate's shared
/// declaration (by address: the plan holds the `Arc`, so the address is not
/// reused while the entry lives), and the argument type keys.
pub(crate) type DeferredPlanKey = (Symbol, Symbol, usize, Vec<Symbol>);

/// A deferred call's result and its `:=`-adjusted attribute snapshot, as
/// `call_compiled_method` returns them.
type DeferredOutcome = Result<(Value, Option<AttrMap>), RuntimeError>;

impl Interpreter {
    /// Run the deferred call of `def` (owned by `owner`) on `invocant` with
    /// `args` through its plan. `Err(args)` hands the call back untouched for
    /// `call_compiled_method`.
    // Cost: O(a) for the argument type keys, a = arguments; O(p * a) once per
    // key and registry generation to decide the plan; plus the call.
    pub(crate) fn try_deferred_call_plan(
        &mut self,
        receiver_class: &str,
        owner: Symbol,
        method_sym: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        invocant: &Value,
        args: Vec<Value>,
    ) -> Result<DeferredOutcome, Vec<Value>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = invocant.view()
        else {
            return Err(args);
        };
        if class_name.as_str() != receiver_class
            || args.iter().any(|a| {
                matches!(a.view(), ValueView::VarRef { .. }) || a.needs_hllize_for_binding()
            })
        {
            return Err(args);
        }
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(&args, &mut arg_keys) {
            return Err(args);
        }
        let key: DeferredPlanKey = (
            class_name,
            method_sym,
            std::sync::Arc::as_ptr(def) as usize,
            arg_keys,
        );
        let generation = self.types.registry_write_generation();
        if self.caches.deferred_call_plans_generation != generation {
            self.caches.deferred_call_plans_generation = generation;
            self.caches.deferred_call_plans.clear();
        }
        let plan = match self.caches.deferred_call_plans.get(&key) {
            Some(plan) => plan.clone(),
            None => {
                let plan = self.decide_deferred_call_plan(owner, method_sym, def, invocant, &args);
                self.caches.deferred_call_plans.insert(key, plan.clone());
                plan
            }
        };
        let Some(plan) = plan else {
            return Err(args);
        };
        let mut args = args;
        if !self.method_call_plan_admits(&plan, Some(&attributes), &mut args) {
            return Err(args);
        }
        let mut lean_args = None;
        let mut resume = None;
        if let Some(result) =
            self.try_planned_method_kernel(
            (&plan, method_sym),
            invocant,
            &args,
            &mut lean_args,
            &mut resume,
        )
        {
            return Ok(result.map(|value| (value, None)));
        }
        // While the caller's frame is still current (`vm_method_named_slurpy`).
        if plan.named_slurpy {
            self.promote_method_named_slurpy_args(&plan.def, &mut args);
            lean_args = None;
        }
        let result = self.run_planned_method_frame(
            (class_name, method_sym),
            &plan,
            Some(&attributes),
            args,
            invocant.clone(),
            lean_args,
            resume,
        );
        // `call_compiled_method`'s report of a binder error: inside the
        // method, as rakudo gives it.
        Ok(result.map_err(|mut err| {
            if !err.has_backtrace()
                && err.control.is_none()
                && !err.is_leave
                && let Some(cc) = plan.def.compiled_code.as_ref()
            {
                self.attach_method_frame_backtrace(&mut err, owner, method_sym, &plan.def, cc);
            }
            err
        }))
    }

    /// The plan for a deferred call of `def`, or `None` when its shape is
    /// outside what a replay may skip: everything `method_call_plan_for`
    /// refuses, and a CStruct receiver (`call_compiled_method` re-reads its
    /// native fields into the frame on every call).
    // Cost: O(p * a), p = parameters, a = arguments.
    fn decide_deferred_call_plan(
        &mut self,
        owner: Symbol,
        method_sym: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        invocant: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<MethodCallPlan>> {
        let ValueView::Instance { class_name, .. } = invocant.view() else {
            return None;
        };
        if def.compiled_code.is_none() || self.cstruct_class_name(class_name.as_str()).is_some() {
            return None;
        }
        self.method_call_plan_for(method_sym, owner, def, invocant, args)
    }
}
