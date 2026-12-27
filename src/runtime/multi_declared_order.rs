//! The order of a multi's candidates that their declared signatures give
//! (#24908): rakudo's topological sort, which no call's arguments enter.
//!
//! `callsame` and its relatives visit the candidates in this order. Two
//! candidates neither of which is narrower share a *tier*; within one, the
//! candidate declared first goes first. Of the candidates of a tier that take
//! the call's arguments and need no check by binding, the ones declared
//! `is default` stand alone, and otherwise one without an optional positional
//! puts those with one out of the running ([`Interpreter::yields_in_tier`]).

use super::multi_rank;
use super::redispatch_candidates::DeferralSlot;
use super::*;
use crate::symbol::Symbol;

/// What rakudo's sort reads of one signature.
pub(super) struct DeclaredShape {
    /// The nominal type of each positional (a coercion's is the type it
    /// accepts), whether a condition narrows it, and whether it coerces.
    slots: Vec<(DeferralSlot, bool)>,
    required: usize,
    slurpy: bool,
    /// Some part of the signature is only checked by binding: a `where`, a
    /// subset, a literal, a named parameter, a sub-signature, `is rw`.
    bind_check: bool,
    optional: bool,
}

impl DeclaredShape {
    /// Whether nothing but its types and arity decides if the candidate takes
    /// a call.
    // Cost: O(1).
    fn is_plain(&self) -> bool {
        !self.bind_check
    }
}

impl Interpreter {
    /// The [`DeclaredShape`] of a candidate; `invocant` is the type of a
    /// method's, which counts as its first positional.
    // Cost: O(p), p = parameters.
    pub(super) fn declared_shape(&self, params: &[&ParamDef], invocant: Option<Symbol>) -> DeclaredShape {
        let capture = params.iter().any(|pd| pd.is_capture_subsignature());
        let (count, required) = multi_rank::positional_arity(params);
        let mut slots: Vec<_> = invocant.map(|ty| ((ty, false), false)).into_iter().collect();
        if !capture {
            slots.extend(
                params
                    .iter()
                    .filter(|pd| !pd.named && !pd.is_variadic())
                    .map(|pd| self.declared_slot(pd)),
            );
        }
        let refined = slots.iter().any(|((_, refined), _)| *refined);
        let writable = params.iter().any(|pd| !pd.named && pd.traits.iter().any(|t| t == "rw"));
        DeclaredShape {
            required: if capture { 0 } else { required } + usize::from(invocant.is_some()),
            slurpy: capture || multi_rank::has_slurpy_positional(params),
            bind_check: capture || refined || writable || multi_rank::needs_named_bind_check(params),
            optional: count > required,
            slots,
        }
    }

    /// Rakudo's `is_narrower`: whether `a` comes before `b`.
    // Cost: O(p * r), p = positionals, r = one type comparison.
    fn shape_narrower(&self, a: &DeclaredShape, b: &DeclaredShape) -> bool {
        let compared = if a.slots.len() == b.slots.len() || a.required == b.required {
            a.slots.len().min(b.slots.len())
        } else {
            return !a.slurpy && b.slurpy;
        };
        let (mut narrower, mut tied) = (0, 0);
        for (&((type_a, refined_a), coerces_a), &((type_b, refined_b), coerces_b)) in
            a.slots.iter().zip(&b.slots).take(compared)
        {
            if type_a == type_b {
                if (refined_a, coerces_a) == (refined_b, coerces_b) {
                    tied += 1;
                } else if refined_a >= refined_b && coerces_a >= coerces_b {
                    narrower += 1;
                }
            } else {
                match (
                    self.nominal_type_conforms(type_a, type_b),
                    self.nominal_type_conforms(type_b, type_a),
                ) {
                    (true, false) => narrower += 1,
                    (false, true) => {}
                    _ => tied += 1,
                }
            }
        }
        if narrower + tied < compared {
            return false;
        }
        if narrower > 0 || a.slurpy != b.slurpy {
            return narrower > 0 || b.slurpy;
        }
        a.bind_check && !b.bind_check
    }

    /// The tier of each candidate: 0 for those nothing is narrower than, 1 for
    /// those only candidates of tier 0 are narrower than, and so on. A cycle
    /// (an arity mismatch can close one) shares a tier.
    // Cost: O(c^2 * p * r + c^2 * t), c = candidates, p = positionals, r = one
    // type comparison, t = tiers.
    pub(super) fn declared_tiers(&self, shapes: &[DeclaredShape]) -> Vec<usize> {
        let _scope = self.conformance_scope();
        let n = shapes.len();
        let before: Vec<Vec<usize>> = (0..n)
            .map(|j| (0..n).filter(|&i| i != j && self.shape_narrower(&shapes[i], &shapes[j])).collect())
            .collect();
        let mut tiers = vec![usize::MAX; n];
        let mut left: Vec<usize> = (0..n).collect();
        for tier in 0.. {
            if left.is_empty() {
                break;
            }
            let mut layer: Vec<usize> = left
                .iter()
                .copied()
                .filter(|&j| before[j].iter().all(|&i| tiers[i] < tier))
                .collect();
            if layer.is_empty() {
                layer.clone_from(&left);
            }
            for &j in &layer {
                tiers[j] = tier;
            }
            left.retain(|&j| tiers[j] == usize::MAX);
        }
        tiers
    }

    /// Whether the candidate `at` of `shapes` is out of the running because
    /// another plain candidate of its tier takes the call and stands before
    /// it: one that `is default`, or one with a fixed number of positionals.
    /// `takes(i)` answers whether candidate `i` accepts the call.
    // Cost: O(c) when no candidate can stand before it, else as
    // `declared_tiers` plus `takes` per rival; c = candidates.
    pub(super) fn yields_in_tier(
        &mut self,
        shapes: &[DeclaredShape],
        defaults: &[bool],
        at: usize,
        takes: &mut dyn FnMut(&mut Self, usize) -> Result<bool, RuntimeError>,
    ) -> Result<bool, RuntimeError> {
        if defaults[at] || !shapes[at].is_plain() {
            return Ok(false);
        }
        let rivals: Vec<usize> = (0..shapes.len())
            .filter(|&i| {
                i != at
                    && shapes[i].is_plain()
                    && (defaults[i]
                        || (shapes[at].optional && !shapes[i].optional && !shapes[i].slurpy))
            })
            .collect();
        if rivals.is_empty() {
            return Ok(false);
        }
        let tiers = self.declared_tiers(shapes);
        for i in rivals {
            if tiers[i] == tiers[at] && takes(self, i)? {
                return Ok(true);
            }
        }
        Ok(false)
    }
}
