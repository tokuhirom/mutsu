//! The conditional refutations of ADR-18874: a call to a routine with a user
//! trait is refuted only when the trait, which ran at BEGIN time, left the
//! routine's signature as written.

use crate::ast::{ParamDef, Stmt};
use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

/// The CHECK-time verdict split into what fails now and what waits: rakudo
/// reports a refuted call after the unit's CHECK phasers ran, so a unit with
/// a CHECK phase (CHECK phasers, or a BEGIN prologue that may queue check
/// code) holds it until the phase ends (`RunCheckCode`). A conditional
/// refutation (ADR-18874) is only judged there; a unit with no CHECK phase
/// ran no trait, and drops it.
// Cost: O(s), s = top-level statements.
pub(crate) fn defer_past_check_phase(
    verdict: Result<Vec<crate::unit_diagnostics::Refutation>, RuntimeError>,
    prologue_len: usize,
    stmts: &[Stmt],
) -> (
    Result<(), RuntimeError>,
    Option<Vec<crate::unit_diagnostics::Refutation>>,
) {
    let check_phase = prologue_len > 0
        || stmts.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Phaser {
                    kind: crate::ast::PhaserKind::Check,
                    ..
                }
            )
        });
    match verdict {
        Ok(refutations) if refutations.is_empty() => (Ok(()), None),
        Ok(refutations) if check_phase => {
            // A conditional refutation is judged by the signature the traits
            // left, so its callee's traits must have run before the report:
            // its declaration is in the BEGIN prologue. A routine whose trait
            // runs at BEGIN time is, whether the unit declares the trait or
            // imports it (#20097); one declared after the prologue's last
            // effect is left to the run-time binder (#20089).
            let prologue = &stmts[..prologue_len.min(stmts.len())];
            let refutations: Vec<_> = refutations
                .into_iter()
                .filter(|refutation| {
                    refutation
                        .conditions
                        .iter()
                        .all(|(name, declared)| declared_in(prologue, name, declared))
                })
                .collect();
            if refutations.is_empty() {
                (Ok(()), None)
            } else {
                (Ok(()), Some(refutations))
            }
        }
        Ok(refutations) => (
            super::report::grouped(
                refutations
                    .into_iter()
                    .filter(|refutation| refutation.conditions.is_empty())
                    .map(|refutation| refutation.error)
                    .collect(),
            ),
            None,
        ),
        Err(error) => (Err(error), None),
    }
}

/// Whether `stmts` declare the routine `name` with the parameters `declared`
/// (as written) among their scope members.
// Cost: O(s * p), s = statements walked, p = parameters compared.
fn declared_in(stmts: &[Stmt], name: &str, declared: &[ParamDef]) -> bool {
    let wanted = params_hash(declared);
    crate::ast::scope_members(stmts).any(|stmt| {
        matches!(stmt, Stmt::SubDecl { name: decl, param_defs, .. }
            if decl.resolve() == name && params_hash(param_defs) == wanted)
    })
}

/// A hash of `params` as written.
// Cost: O(p), p = the size of `params`.
fn params_hash(params: &[ParamDef]) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    params.hash(&mut hasher);
    hasher.finish()
}

impl Interpreter {
    /// Report the refutations the unit's CHECK-time pass held for the end of
    /// its compile phase (#18874), after its CHECK phasers ran: every
    /// unconditional one, and each conditional one whose callee's signature
    /// is still as written (ADR-18874). One error, as rakudo's
    /// `X::Comp::Group` when there are several.
    // Cost: O(r * p), r = held refutations, p = parameters of a callee.
    pub(crate) fn report_deferred_refutations(&mut self) -> Result<(), RuntimeError> {
        let held = crate::unit_diagnostics::take_deferred_refutations();
        if held.is_empty() {
            return Ok(());
        }
        let mut kept = Vec::with_capacity(held.len());
        for refutation in held {
            let stands = refutation
                .conditions
                .iter()
                .all(|(name, declared)| self.signature_as_declared(name, declared));
            if stands {
                kept.push(refutation.error);
            }
        }
        super::report::grouped(kept)
    }

    /// Whether the routine `name` reaches still has the signature `declared`
    /// spells: no `Signature` bound to its `$!signature`, and each
    /// `Parameter` of its signature as the declaration builds it (its
    /// `$!flags` word, name and type). A trait that rewrote any of them
    /// through the MOP, or a routine that cannot be read, is not judged.
    // Cost: O(p), p = parameters.
    fn signature_as_declared(&mut self, name: &str, declared: &[ParamDef]) -> bool {
        let Some(routine) = self.declared_routine(name, declared) else {
            return false;
        };
        let ValueView::Sub(data) = routine.view() else {
            return false;
        };
        if data.routine_cell.bound_signature().is_some() {
            return false;
        }
        let signature = self.sub_signature_value(&data);
        let ValueView::Instance { attributes, .. } = signature.view() else {
            return false;
        };
        let params = attributes
            .as_map()
            .get("params")
            .map(crate::value::to_list::value_to_list)
            .unwrap_or_default();
        params.len() == declared.len()
            && params.iter().zip(declared).all(|(current, declared)| {
                let written = crate::value::signature::fresh_parameter_value_from_param_def(declared, None);
                same_parameter(current, &written)
            })
    }
}

impl Interpreter {
    /// The routine `name` declared with the parameters `declared`: the
    /// `multi` candidate whose parameters are those, or the `only` sub.
    // Cost: O(f log f + c * p), f = registered functions, c = candidates.
    fn declared_routine(&mut self, name: &str, declared: &[ParamDef]) -> Option<Value> {
        if let Some(candidate) = self.declared_candidate_sub(name, declared) {
            return Some(candidate);
        }
        // The routine the program reaches as `&name`, whose signature the
        // trait saw and may have rewritten in place (Deps' `is injected` sets
        // each Parameter's `$!flags` optional, #20089), under any role the
        // trait mixed in. A Sub rebuilt from the declaration would show the
        // signature as written.
        let (routine, _) = crate::value::routine_cell::peel_mixins(&self.resolve_code_var(name));
        if matches!(routine.view(), ValueView::Sub(_)) {
            return Some((*routine).clone());
        }
        let def = self.resolve_function(name)?;
        Some(self.sub_value_from_function_def((*def).clone()))
    }
}

/// Whether the `Parameter` `current` binds as `written` does: the same
/// `$!flags` word (optionality, named-ness, slurpiness, `is rw`/`copy`/`raw`,
/// ...), name and type.
// Cost: O(m), m = mixin layers around `current`.
fn same_parameter(current: &Value, written: &Value) -> bool {
    // A role mixed into the parameter wraps the instance the trait edited.
    let (current, _) = crate::value::routine_cell::peel_mixins(&current.deref_container());
    let (ValueView::Instance { attributes: a, .. }, ValueView::Instance { attributes: b, .. }) =
        (current.view(), written.view())
    else {
        return false;
    };
    let (a, b) = (a.as_map(), b.as_map());
    ["flags", "name", "type"].iter().all(|key| {
        let text = |map: &crate::value::AttrMap| {
            map.get(*key)
                .map(|v| v.deref_container().to_string_value())
                .unwrap_or_default()
        };
        text(&a) == text(&b)
    })
}
