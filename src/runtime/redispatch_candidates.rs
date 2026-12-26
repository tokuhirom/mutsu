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
use crate::symbol::Symbol;
use crate::runtime::call_site::CallSite;
use crate::value::LiteralValueExt;

/// A positional parameter's declared nominal type, and whether a `where`, a
/// subset or a literal narrows it further.
pub(super) type DeferralSlot = (Symbol, bool);

impl Interpreter {
    /// The next candidate of the chain `candidates` for `call_args`, with its
    /// index and whether it accepted them whole; the last is `false` for one
    /// whose bind has to raise.
    // Cost: O(c * (m + f * p)), c = candidates left, m = cost of one signature
    // match, f = candidates of the family, p = parameters.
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
            let first_args = selected_by.as_deref().map_or(call_args, |args| args.as_slice());
            let mut yields = false;
            for other in candidates.family() {
                yields = yields || self.yields_to_default(cand, other, first_args)?;
            }
            if yields {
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

    /// Put the candidates of a deferral chain in the order it visits them:
    /// [`Self::sort_candidates_by_specificity`], and within that no candidate
    /// before one that is narrower by its declared types. The specificity
    /// key counts typed parameters and falls back to declaration order, so
    /// `Cool` declared before `Int` stood before it, and a `nextwith` from the
    /// `Int` candidate took `Cool` for one the call had refused.
    // Cost: as `narrower_first`; the by-name chains are memoized per registry
    // generation.
    pub(super) fn sort_deferral_chain(
        &self,
        candidates: &mut Vec<(String, std::sync::Arc<FunctionDef>)>,
    ) {
        self.sort_candidates_by_specificity(candidates);
        let slots: Vec<_> = candidates
            .iter()
            .map(|(_, def)| {
                self.deferral_slots(&crate::runtime::dispatch::dispatch_visible_params(def))
            })
            .collect();
        if let Some(order) = self.narrower_first(&slots) {
            *candidates = order.into_iter().map(|i| candidates[i].clone()).collect();
        }
    }

    /// The order that puts no candidate before one narrower by its declared
    /// types, and otherwise keeps the given one: the indices into `slots`,
    /// or `None` when they stand so already.
    // Cost: O(c^3) reads for c candidates over O(c^2 * p * r) type
    // comparisons; O(c^2 * p * r) when the order holds.
    pub(super) fn narrower_first(
        &self,
        slots: &[Option<Vec<DeferralSlot>>],
    ) -> Option<Vec<usize>> {
        let _scope = self.conformance_scope();
        let n = slots.len();
        let narrower: Vec<Vec<usize>> = (0..n)
            .map(|i| (0..n).filter(|&j| j != i && self.declared_narrower(&slots[j], &slots[i])).collect())
            .collect();
        if narrower.iter().enumerate().all(|(i, before)| before.iter().all(|&j| j < i)) {
            return None;
        }
        let mut placed = vec![false; n];
        let mut left: Vec<usize> = (0..n).collect();
        let mut order = Vec::with_capacity(n);
        while !left.is_empty() {
            // The first candidate nothing left is narrower than. A cycle
            // cannot come from the type order; take the first one then.
            let at = left
                .iter()
                .position(|&i| narrower[i].iter().all(|&j| placed[j]))
                .unwrap_or(0);
            let next = left.remove(at);
            placed[next] = true;
            order.push(next);
        }
        Some(order)
    }

    /// Whether `cand` is no candidate of the chain a call with `args` started
    /// because `default`, declared `is default`, takes its place: the call
    /// accepts it, the two tie, and nothing but the trait decides between
    /// them. Rakudo keeps the default alone then, so its `nextsame` goes past
    /// the other one. The same for a `default` that `is item` picks out of the
    /// tie (`dispatch_item_traits`).
    // Cost: O(p * a) plus one signature match, p = parameters, a = arguments;
    // O(p) unless `default` carries the trait or a candidate has an `is item`.
    pub(super) fn yields_to_default(
        &mut self,
        cand: &FunctionDef,
        default: &std::sync::Arc<FunctionDef>,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        use crate::runtime::dispatch::dispatch_visible_params;
        let picked = if default.is_default {
            !cand.is_default
        } else {
            !cand.is_default
                && self.item_traits_pick(
                    &dispatch_visible_params(default),
                    &dispatch_visible_params(cand),
                    args,
                )
        };
        Ok(picked
            && self.tie_without_conditions(
                &dispatch_visible_params(cand),
                &dispatch_visible_params(default),
            )
            && self.accepts_nominally(args, default)?)
    }

    /// Whether two signatures declare the same types position by position and
    /// neither has a condition the call tries by binding: a `where`, a subset,
    /// a literal, a named parameter, a sub-signature. A `:D` or `:U` does not
    /// tell them apart, as in Rakudo.
    // Cost: O(p), p = parameters.
    pub(super) fn tie_without_conditions(&self, a: &[&ParamDef], b: &[&ParamDef]) -> bool {
        // `*%h` takes what is left over and refuses nothing.
        let positional = |params: &[&'_ ParamDef]| params.iter().filter(|pd| !is_named_slurpy(pd)).count();
        if positional(a) != positional(b) {
            return false;
        }
        a.iter()
            .filter(|pd| !is_named_slurpy(pd))
            .zip(b.iter().filter(|pd| !is_named_slurpy(pd)))
            .all(|(a, b)| {
                let plain = |pd: &ParamDef| !pd.named && pd.sub_signature.is_none();
                let optional = |pd: &ParamDef| pd.optional_marker || pd.default.is_some();
                plain(a)
                    && plain(b)
                    && optional(a) == optional(b)
                    && a.is_variadic() == b.is_variadic()
                    && match (self.nominal_slot(a), self.nominal_slot(b)) {
                        (Some(a), Some(b)) => a == b && !a.1,
                        (None, None) => a.type_constraint == b.type_constraint && a.where_constraint.is_none() && b.where_constraint.is_none(),
                        _ => false,
                    }
            })
    }

    /// The declared nominal type of each positional of `params`, and whether it
    /// carries a condition on top. `None` for a signature whose order the
    /// types alone do not say: an optional or slurpy positional, a coercion.
    // Cost: O(p), p = parameters.
    pub(super) fn deferral_slots(&self, params: &[&ParamDef]) -> Option<Vec<DeferralSlot>> {
        params
            .iter()
            .filter(|pd| !pd.named && !is_named_slurpy(pd))
            .map(|pd| {
                if pd.is_variadic() || pd.optional_marker || pd.default.is_some() {
                    return None;
                }
                self.nominal_slot(pd)
            })
            .collect()
    }

    /// The [`DeferralSlot`] of one positional, `None` for a coercion.
    // Cost: O(n), n = length of the type name.
    fn nominal_slot(&self, pd: &ParamDef) -> Option<DeferralSlot> {
        let mut refined = pd.where_constraint.is_some() || pd.literal_value.is_some();
        let nominal = match (&pd.type_constraint, &pd.literal_value) {
            (Some(tc), _) => {
                if crate::type_smiley::split_coercion(tc).is_some() {
                    return None;
                }
                let base = strip_type_smiley(tc).0;
                refined |= self.types.constraint_is_subset(base);
                Symbol::intern(&self.types.dispatch_subset_chain_base(base))
            }
            (None, Some(literal)) => {
                Symbol::intern(crate::runtime::utils::value_type_name(&literal.to_value()))
            }
            (None, None) => match pd.name.as_bytes().first() {
                Some(b'@') => Symbol::intern("Positional"),
                Some(b'%') => Symbol::intern("Associative"),
                Some(b'&') => Symbol::intern("Callable"),
                _ => crate::symbol::wk::any(),
            },
        };
        Some((nominal, refined))
    }

    /// Whether the candidate of the slots `a` is narrower than that of `b`: at
    /// least as narrow on every positional and narrower on one.
    // Cost: O(p * r), p = positionals, r = one type comparison.
    fn declared_narrower(
        &self,
        a: &Option<Vec<DeferralSlot>>,
        b: &Option<Vec<DeferralSlot>>,
    ) -> bool {
        let (Some(a), Some(b)) = (a, b) else {
            return false;
        };
        if a.len() != b.len() {
            return false;
        }
        let mut narrower = false;
        for (&(type_a, refined_a), &(type_b, refined_b)) in a.iter().zip(b) {
            if type_a == type_b {
                if refined_b && !refined_a {
                    return false;
                }
                narrower |= refined_a && !refined_b;
            } else if self.nominal_type_conforms(type_a, type_b)
                && !self.nominal_type_conforms(type_b, type_a)
            {
                narrower = true;
            } else {
                return false;
            }
        }
        narrower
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

/// Whether `pd` is `*%rest`: a method has an implicit one, and it takes no
/// positional.
// Cost: O(1).
fn is_named_slurpy(pd: &ParamDef) -> bool {
    (pd.slurpy || pd.double_slurpy) && pd.name.starts_with('%')
}
