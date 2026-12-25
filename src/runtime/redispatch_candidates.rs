//! Which candidate of a multi sub a `nextsame`/`nextwith` goes to (#23287).
//!
//! Rakudo decides the candidates of a deferral chain once, from the call that
//! started it: those whose parameters accept its arguments nominally, a `where`
//! clause, a subset's condition and a literal left aside. `nextwith(...)` and
//! `callwith(...)` hand the next of them other arguments and never look for a
//! candidate that suits those better, so
//! `multi f(Int) { nextwith("s") }; multi f(Str) {...}; multi f(Any) {...}`
//! reaches the `Any` candidate, and a candidate that cannot bind the new
//! arguments dies.

use super::types::strip_type_smiley;
use super::*;
use crate::runtime::call_site::CallSite;
use crate::value::LiteralValueExt;

impl Interpreter {
    /// The next candidate of the chain `candidates` for `call_args`, with its
    /// index and whether it accepted them whole; the last is `false` for one
    /// whose bind has to raise.
    // Cost: O(c * m), c = candidates left, m = cost of one signature match.
    pub(super) fn next_multi_candidate(
        &mut self,
        candidates: &MultiRemaining,
        call_args: &[Value],
    ) -> Result<Option<(usize, std::sync::Arc<FunctionDef>, bool)>, RuntimeError> {
        let selected_by = candidates.selected_by();
        for (i, cand) in candidates.iter() {
            // The chain goes on after the candidate the call selected: one
            // before it, `f(0)` for the call `f(1)`, had refused the call.
            if let Some(first_args) = &selected_by
                && (candidates.precedes_selected(i) || !self.accepts_nominally(first_args, cand)?)
            {
                continue;
            }
            if self.args_match_multi_candidate_in_scope(call_args, cand, &CallSite::none())? {
                return Ok(Some((i, std::sync::Arc::clone(cand), true)));
            }
            // Refused by a condition only: the next candidate takes them.
            if selected_by.is_some() && !self.accepts_nominally(call_args, cand)? {
                return Ok(Some((i, std::sync::Arc::clone(cand), false)));
            }
        }
        Ok(None)
    }

    /// Whether the parameters of `cand` accept `args` by arity, names and
    /// nominal types alone.
    // Cost: O(p) for the copied parameters plus one signature match.
    fn accepts_nominally(
        &mut self,
        args: &[Value],
        cand: &std::sync::Arc<FunctionDef>,
    ) -> Result<bool, RuntimeError> {
        let conditional = cand.param_defs.iter().any(|pd| {
            pd.where_constraint.is_some()
                || pd.literal_value.is_some()
                || pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(|tc| self.types.constraint_is_subset(strip_type_smiley(tc).0))
        });
        if !conditional {
            return self.args_match_multi_candidate_in_scope(args, cand, &CallSite::none());
        }
        let mut nominal = FunctionDef::clone(cand);
        for pd in std::sync::Arc::make_mut(&mut nominal.param_defs) {
            crate::runtime::resolution_lazy_where::drop_where_clause(pd);
            if let Some(literal) = pd.literal_value.take()
                && pd.type_constraint.is_none()
            {
                let value = literal.to_value();
                pd.type_constraint =
                    Some(crate::runtime::utils::value_type_name(&value).to_string());
            }
            if let Some(tc) = &pd.type_constraint {
                let (base, smiley) = strip_type_smiley(tc);
                if self.types.constraint_is_subset(base) {
                    let nominal_base = self.types.dispatch_subset_chain_base(base);
                    pd.type_constraint =
                        Some(format!("{nominal_base}{}", smiley.unwrap_or_default()));
                }
            }
        }
        self.args_match_multi_candidate_in_scope(args, &nominal, &CallSite::none())
    }
}
