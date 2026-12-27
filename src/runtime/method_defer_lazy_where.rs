//! A multi method's deferral chain runs a candidate's `where` when the chain
//! reaches it (#20076).
//!
//! Rakudo trial-binds a deferred multi candidate only when `nextsame` /
//! `callsame` / `nextwith` advances to it, so its `where` clauses and subset
//! predicates run once, then. mutsu built the method deferral frame by
//! matching every remaining candidate up front (`matched_deferral_candidates`),
//! which ran the predicates of candidates the chain never reached, and the
//! candidate's bind ran them a second time when it was reached.
//!
//! A candidate whose signature runs a predicate now joins the frame with only its
//! arity and types matched ([`Interpreter::method_joins_chain`]);
//! the advance matches it against the arguments it is about to call with (the
//! frame's, or a `nextwith`'s), skips it when it does not bind, and lets its
//! bind trust that match. A candidate without predicates is matched when the
//! frame is built, as before: its match runs no user code.

use super::*;

impl Interpreter {

    /// Whether the multi candidate `def` is one the chain of a call with `args`
    /// tries: its arity and types take them. A predicate of its signature is
    /// left for the chain to run.
    // Cost: the signature match, O(p), p = parameters.
    pub(super) fn method_joins_chain(
        &mut self,
        receiver_class: &str,
        def: &MethodDef,
        args: &[Value],
        role_bindings: Option<&rustc_hash::FxHashMap<String, Value>>,
        invocant: &Value,
    ) -> Result<bool, RuntimeError> {
        if !self.types.deferral_match_runs_predicate(def) {
            return self.method_args_match_for_invocant(receiver_class, def, args, role_bindings, Some(invocant));
        }
        let call = super::resolution_lazy_where::CallShape {
            class_name: receiver_class,
            arg_values: args,
            invocant: Some(invocant),
            role_bindings,
        };
        self.method_args_match_nominal(&call, def)
    }

    /// Whether the deferred multi candidate `def` binds `args` on `invocant`:
    /// the match the frame build left for the chain to make (see the module
    /// docs). On a match the caller's call of the candidate trusts it, as a
    /// resolved winner's does (`skip_constraint_recheck`), so its predicates
    /// run once.
    // Cost: the signature match, O(p) plus each predicate's own cost.
    pub(super) fn deferred_method_candidate_binds(
        &mut self,
        receiver_class: &str,
        def: &MethodDef,
        args: &[Value],
        invocant: &Value,
    ) -> Result<bool, RuntimeError> {
        let role_bindings = self.types.registry().get_role_param_bindings(receiver_class);
        let binds = self.method_args_match_for_invocant(
            receiver_class,
            def,
            args,
            role_bindings.as_ref(),
            Some(invocant),
        )?;
        Ok(binds)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether matching the method candidate `def` runs a predicate (a `where`
    /// clause or a subset's) or takes an argument apart, so the deferral chain
    /// matches it only when it reaches it.
    // Cost: O(p), p = the candidate's parameters.
    pub(super) fn deferral_match_runs_predicate(&self, def: &MethodDef) -> bool {
        def.is_multi
            && def
                .param_defs
                .iter()
                .any(|pd| {
                    self.param_runs_constraint_predicate(pd)
                        || super::resolution_lazy_where::unpacks_positional(pd)
                })
    }
}
