//! The truth of an instance of a user class: its class's `Bool`, when one
//! is declared, or `Mu.Bool` (definedness).
//!
//! `if $obj` on an ordinary object asked the full method resolution for
//! `Bool` on every test, only to find none (~3k instructions); a class that
//! declares `Bool` then ran it through the general method entry, which
//! resolved it again (~20k instructions against ~11k for the explicit call
//! `$obj.Bool`). The test now asks the memoized `(class, Bool)` probe first
//! and runs a declared `Bool` through the receiver's method-call plan, as
//! the plain call does.

use super::*;

impl Interpreter {
    /// The truth of the instance `val` of `class_name`, running its class's
    /// `Bool` when one is declared. An error that `Bool` raises is stored in
    /// `error`, and the value's raw truth is answered.
    // Cost: O(1) for a class without `Bool` (one memoized probe); otherwise
    // the `Bool` call.
    pub(super) fn instance_truthy(
        &mut self,
        val: &Value,
        class_name: Symbol,
        error: &mut Option<RuntimeError>,
    ) -> bool {
        let cn = class_name.as_str();
        // A `WalkList` is a List: its candidates decide.
        if class_name == crate::sym!("WalkList") {
            return !crate::runtime::utils::value_to_list(val).is_empty();
        }
        // A mixin type composed on another thread is registered first, as
        // the resolution below does.
        self.adopt_published_mixin(cn);
        // No level of the class's MRO declares `Bool` and no composed
        // built-in role answers it, so the resolution below could only answer
        // `None`: skip it, as the type-object arm does.
        let bool_sym = crate::symbol::wk::bool_method();
        if !self.class_may_declare_method(class_name, bool_sym) {
            // An object of an `is Seq` class is as true as the sequence it
            // carries, which may have to be pulled for that.
            if let ValueView::Instance { attributes, .. } = val.view()
                && attributes.contains_key(crate::symbol::wk::seq_payload())
            {
                let seq = attributes
                    .as_map()
                    .get(crate::symbol::wk::seq_payload())
                    .cloned();
                return seq.is_none_or(|seq| self.eval_truthy(&seq));
            }
            // An object of an `is Proc` class is as true as its exit status.
            if let ValueView::Instance { attributes, .. } = val.view()
                && attributes.contains_key("exitcode")
                && self.types.class_mro(cn).contains(&crate::sym!("Proc"))
            {
                return crate::value::proc_status::exit_status(&attributes.as_map()) == (0, 0);
            }
            return val.truthy();
        }
        // A user `Bool` the class resolves to a compiled method runs as the
        // plain call `$obj.Bool` does, through its plan.
        let caller_code = self.current_code;
        if let Some(result) = self.try_internal_method_plan_call(bool_sym, val) {
            // Slice F: a user `Bool` run by this internal coercion can mutate
            // a captured-outer caller lexical; drain its writeback to the
            // caller's slot (see `coerce_numeric_bridge_value`).
            self.reconcile_caller_after_internal_dispatch(caller_code);
            return match result {
                Ok(result) => result.truthy(),
                Err(e) => {
                    if !e.is_method_not_found_for("Bool") {
                        *error = Some(e);
                    }
                    val.truthy()
                }
            };
        }
        // A composed role's `Bool` (`Numeric.Bool` of a `does Real` class,
        // ADR-11276 §9.179) is a method too.
        let declares_bool = match loan_env!(self, resolve_method_with_owner(cn, "Bool", &[])) {
            Ok(resolved) => resolved.is_some(),
            Err(e) => {
                *error = Some(e);
                return val.truthy();
            }
        };
        if declares_bool
            || crate::builtins::method_table::composed_roles::role_declares(self, cn, bool_sym)
        {
            let result = self.try_compiled_method_or_interpret(val.clone(), "Bool", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            match result {
                Ok(result) => return result.truthy(),
                Err(e) if !e.is_method_not_found_for("Bool") => *error = Some(e),
                Err(_) => {}
            }
        }
        val.truthy()
    }
}
