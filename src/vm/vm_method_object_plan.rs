//! A Method-object call replays the receiver's method-call plan
//! (ADR-12875 D5).
//!
//! `$obj.$meth(...)` and `$meth($obj, ...)` on a Method object a user class
//! declares, on an instance or on the class's type object (#23852), used to
//! re-resolve the owner-bound name on every call
//! (`dispatch_qualified_call`) and run the method through
//! `run_resolved_method_compiled_or_treewalk`: ~30k instructions against
//! ~1.7k for the same method called as `$obj.m`. When the receiver's own
//! resolution of the method name *is* the object's declaration, the call is
//! the plain call `$obj.m(...)`, so it replays that call's plan
//! (`vm_method_call_plan`, keyed on the receiver class, the method name and
//! the argument type keys, cleared on every registry write).
//!
//! The plan is the one the plain lane's dispatch tail would install for that
//! key: the tail installs one only after resolving the name to a compiled
//! user method, with no accessor and no class-scoped accessor winning and no
//! wrap or user `^find_method` anywhere (the lane refuses those), and a
//! Method-object call installs one only under the same conditions. A plan
//! decided here may later be replayed by the plain lane for a call the lane
//! has proven inert, which is exactly the plan its own tail would have
//! recorded.

use super::*;

impl Interpreter {
    /// Run a Method-object call on `invocant` through the receiver's plan when
    /// the plan's method is the object's own declaration (`obj_cell`, the
    /// declaration cell the object carries, ADR-21055). A multi dispatcher's
    /// object carries no cell (`obj_cell` is `None`): its caller has checked
    /// that the object's owner is the receiver's own class, so the owner-bound
    /// call `Owner::name` resolves exactly as the plain call does. `None`
    /// leaves the call to the owner-bound path, untouched.
    // Cost: O(a) for the argument type keys, a = arguments; O(p * a) once per
    // key and registry generation to decide the plan; plus the call.
    pub(crate) fn try_method_object_call_plan(
        &mut self,
        owner: Symbol,
        method_sym: Symbol,
        obj_cell: Option<&crate::value::RoutineCell>,
        invocant: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A type object of a user class resolves the name as an instance of
        // the class does, and keys apart from one exactly as at the plain
        // lane (`plain_method_lane_key`). A role's type object is not
        // plannable: calling a method on it puns the role.
        let (class_name, type_object) = match invocant.view() {
            ValueView::Instance { class_name, .. } => (class_name, false),
            ValueView::Package(name)
                if self.types.user_declared_classes.contains(name.as_str())
                    && !self.types.is_role(name.as_str()) =>
            {
                (name, true)
            }
            _ => return None,
        };
        if method_sym.as_str().starts_with('!')
            || self.types.find_method_on(class_name)
            || self.types.method_wrapped_on(class_name, method_sym)
            || args.iter().any(|a| {
                matches!(a.view(), ValueView::VarRef { .. }) || a.needs_hllize_for_binding()
            })
        {
            return None;
        }
        self.refresh_method_caches_for_generation();
        // A plan's key does not tell a native argument from a boxed one, which
        // a native candidate depends on.
        if self
            .dispatch
            .call_arg_sources
            .as_ref()
            .is_some_and(|sources| !sources.natives().is_empty())
            && self
                .method_candidate_shape_split(class_name.as_str(), method_sym.as_str())
                .multi_native
        {
            return None;
        }
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(args, &mut arg_keys) {
            return None;
        }
        if type_object {
            arg_keys.push(super::vm_method_call_plan::type_object_marker());
        }
        let key = (class_name, method_sym, arg_keys);
        // A multi that also dispatches on `where` clauses has one plan per
        // outcome (`vm_method_call_plan_where`): one is replayed only when its
        // guard holds for these arguments, else the winner is decided anew.
        let held = match self.method_call_plan_lookup(&key) {
            Some(plan) => Self::pick_method_call_plan(&plan?, args),
            None => None,
        };
        let plan = match held {
            Some(plan) => plan,
            None => self.decide_method_object_plan(key, invocant, args)?,
        };
        if let Some(obj_cell) = obj_cell
            && (plan.owner != owner || !plan.def.routine_cell.same(obj_cell))
        {
            return None;
        }
        match self.replay_method_call_plan(None, invocant.clone(), method_sym, &plan, args.to_vec())
        {
            super::vm_method_call_plan_run::PlanReplay::Done(result) => Some(result),
            super::vm_method_call_plan_run::PlanReplay::Declined(..) => None,
        }
    }

    /// Run an argument-less call of `method_sym` that the interpreter makes
    /// on its own behalf (a user `Bool` asked by a truth test, one element of a
    /// hyper method call) through the
    /// receiver's method-call plan, as the plain call `$obj.Bool` replays it.
    /// The plan is decided exactly as for a Method-object call
    /// ([`Self::decide_method_object_plan`]): only for a name the receiver
    /// resolves to a compiled user method that no accessor shadows, with no
    /// wrap or user `^find_method` anywhere. `None` leaves the call to the
    /// caller's full path, untouched.
    // Cost: O(1) to look the plan up; O(p) once per key and registry
    // generation to decide it, p = parameters; plus the call.
    pub(crate) fn try_internal_method_plan_call(
        &mut self,
        method_sym: Symbol,
        invocant: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = invocant.view() else {
            return None;
        };
        if self.types.find_method_on(class_name)
            || self.types.method_wrapped_on(class_name, method_sym)
        {
            return None;
        }
        // The body of a `proto method` runs around the method.
        if self.proto_method_declared_for(invocant, method_sym.as_str())
            && let Some(result) = self.try_proto_method_body(invocant, method_sym.as_str(), &[])
        {
            return Some(result);
        }
        self.refresh_method_caches_for_generation();
        let key = (class_name, method_sym, Vec::new());
        let plan = match self.method_call_plan_lookup(&key) {
            Some(plan) => plan?,
            None => self.decide_method_object_plan(key, invocant, &[])?,
        };
        match self.replay_method_call_plan(None, invocant.clone(), method_sym, &plan, Vec::new()) {
            super::vm_method_call_plan_run::PlanReplay::Done(result) => Some(result),
            super::vm_method_call_plan_run::PlanReplay::Declined(..) => None,
        }
    }

    /// [`Self::try_internal_method_plan_call`] for the entries every internal
    /// call goes through (`~$obj`, `$obj + 1`, a list joining its elements),
    /// whatever the name and the receiver. `None` for a name no class of the
    /// receiver declares, a rule of a grammar, and while a redispatch is
    /// looking past the user's method.
    // Cost: O(1) when the class declares no such method, else as
    // `try_internal_method_plan_call`.
    pub(crate) fn try_internal_conversion_call(
        &mut self,
        method_sym: Symbol,
        invocant: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let class = invocant.plain_instance_class()?;
        if self.dispatch.native_base_bypass.is_some()
            || !self.class_may_declare_method(class, method_sym)
            || self.rule_shadows_core_method(invocant, method_sym)
        {
            return None;
        }
        self.try_internal_method_plan_call(method_sym, invocant)
    }

    /// Decide and record the plan for `key` the way the plain lane's dispatch
    /// tail does (`compiled_mut_resolved_dispatch`), without running the
    /// call: only for a name the receiver resolves to a compiled user method
    /// that no accessor or class-scoped accessor shadows. `None` records
    /// nothing, so the plain lane's own tail still decides the key later.
    // Cost: O(p * a) once per key and registry generation, p = parameters,
    // a = arguments.
    fn decide_method_object_plan(
        &mut self,
        key: crate::runtime::PlainMethodLaneKey,
        invocant: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>> {
        let (class_sym, method_sym) = (key.0, key.1);
        let cn = class_sym.as_str();
        if !matches!(
            self.resolve_user_method_or_accessor_sym(cn, method_sym),
            Some(crate::runtime::UserMethodOrAccessor::Method)
        ) || self
            .types
            .registry()
            .class_level_attr_names
            .contains(method_sym.as_str())
            // A CStruct's fields are read out of native memory on every entry
            // (`seed_cstruct_fields_for_method`), which a replay skips.
            || self.cstruct_class_name(cn).is_some()
        {
            return None;
        }
        let (owner, def) = self
            .resolve_method_cached(
                cn,
                method_sym.as_str(),
                class_sym,
                method_sym,
                args,
                invocant,
            )
            .ok()??;
        // An ambiguous multi raises in the full path, which resolves again and
        // sets the flag anew; a lazily compiled method is compiled there first.
        if std::mem::take(&mut self.dispatch.dispatch_ambiguous) || def.compiled_code.is_none() {
            return None;
        }
        let plan = self.method_call_plan_for(method_sym, owner, &def, invocant, args);
        // A chain of guarded plans at its length cap leaves the call to the
        // full path.
        let plan = self.chain_guarded_plan(&key, plan)?;
        self.store_method_call_plan(key, plan.clone());
        plan
    }
}
