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

use super::multi_declared_order::DeclaredShape;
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
            if self.out_of_chain(cand, candidates.family(), first_args)? {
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

    /// Put the candidates of a deferral chain in the order it visits them: by
    /// the tiers their declared types give ([`Self::declared_tiers`]), and
    /// within one in declaration order. Candidates without a declaration stamp
    /// keep the order of [`Self::sort_candidates_by_specificity`].
    // Cost: as `declared_tiers`; the by-name chains are memoized per registry
    // generation.
    pub(super) fn sort_deferral_chain(
        &self,
        candidates: &mut Vec<(String, std::sync::Arc<FunctionDef>)>,
    ) {
        self.sort_candidates_by_specificity(candidates);
        let shapes: Vec<_> = candidates.iter().map(|(_, def)| self.def_shape(def)).collect();
        let tiers = self.declared_tiers(&shapes);
        let mut order: Vec<usize> = (0..candidates.len()).collect();
        order.sort_by_key(|&i| (tiers[i], candidates[i].1.decl_order));
        *candidates = order.into_iter().map(|i| candidates[i].clone()).collect();
    }

    /// The [`DeclaredShape`] of a multi sub's candidate.
    // Cost: O(p), p = parameters.
    fn def_shape(&self, def: &FunctionDef) -> DeclaredShape {
        self.declared_shape(&crate::runtime::dispatch::dispatch_visible_params(def), None)
    }

    /// Whether `cand` is no candidate of the chain a call with `args` started:
    /// another one of `family` takes its place ([`Self::yields_in_tier`],
    /// [`Self::yields_to_item`]).
    // Cost: O(c * p) plus a signature match per rival, c = candidates, p =
    // parameters.
    pub(super) fn out_of_chain(
        &mut self,
        cand: &std::sync::Arc<FunctionDef>,
        family: &[std::sync::Arc<FunctionDef>],
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        for other in family {
            if self.yields_to_item(cand, other, args)? {
                return Ok(true);
            }
        }
        let Some(at) = family.iter().position(|def| std::sync::Arc::ptr_eq(def, cand)) else {
            return Ok(false);
        };
        let shapes: Vec<_> = family.iter().map(|def| self.def_shape(def)).collect();
        let defaults: Vec<bool> = family.iter().map(|def| def.is_default).collect();
        self.yields_in_tier(&shapes, &defaults, at, &mut |this, i| {
            this.accepts_nominally(args, &family[i])
        })
    }

    /// Whether `other`, whose `is item` parameter fits `args` better, takes the
    /// place of `cand`: the two tie, and nothing but the trait decides
    /// between them (`dispatch_item_traits`).
    // Cost: O(p) unless a candidate has an `is item`, then O(p * a) plus one
    // signature match, p = parameters, a = arguments.
    fn yields_to_item(
        &mut self,
        cand: &FunctionDef,
        other: &std::sync::Arc<FunctionDef>,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        use crate::runtime::dispatch::dispatch_visible_params;
        if cand.is_default || other.is_default {
            return Ok(false);
        }
        let (one, two) = (dispatch_visible_params(other), dispatch_visible_params(cand));
        Ok(self.item_traits_pick(&one, &two, args)
            && self.tie_without_conditions(&two, &one)
            && self.accepts_nominally(args, other)?)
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

    /// The [`DeferralSlot`] of one positional and whether it coerces; a
    /// coercion's type is the one it accepts.
    // Cost: O(n), n = length of the type name.
    pub(super) fn declared_slot(&self, pd: &ParamDef) -> (DeferralSlot, bool) {
        if let Some(slot) = self.nominal_slot(pd) {
            return (slot, false);
        }
        let accepted = pd
            .type_constraint
            .as_deref()
            .and_then(super::dispatch_candidates::coercion_accepted_constraint)
            .map_or("Any", |tc| strip_type_smiley(tc).0);
        ((Symbol::intern(accepted), pd.where_constraint.is_some()), true)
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
