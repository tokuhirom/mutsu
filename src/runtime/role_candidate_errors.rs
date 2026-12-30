//! `X::Role::Parametric::NoSuchCandidate`: what a role application whose
//! arguments no candidate of the role takes reports. Rakudo selects a role
//! candidate by multi dispatch, so the message lists the call and the
//! candidate signatures as `X::Multi::NoMatch` does (#24671).

use super::*;
use crate::ast::ParamDef;

/// The parameter every role candidate has ahead of the written ones: the type
/// it is composed into.
const COMPOSER_PARAMETER: &str = "::$?CLASS ::::?CLASS Mu";

/// What precedes the composing type in the message.
const CALLER: &str = "Cannot resolve caller (";

/// The signature of a role candidate as rakudo shows it. An untyped scalar
/// parameter of a role takes `Mu`.
// Cost: O(p), p = parameters.
fn candidate_signature(params: &[ParamDef], interp: &Interpreter) -> String {
    let mut params = params.to_vec();
    for param in &mut params {
        if param.type_constraint.is_none()
            && param.literal_value.is_none()
            && !param.slurpy
            && !param.onearg
            && !param.name.starts_with(['@', '%', '&'])
        {
            param.type_constraint = Some("Mu".to_string());
        }
    }
    let written = Interpreter::build_signature_string(&params, None, Some(interp));
    match written.strip_prefix('(') {
        Some(rest) if rest != ")" => format!("({COMPOSER_PARAMETER}, {rest}"),
        _ => format!("({COMPOSER_PARAMETER})"),
    }
}

impl Interpreter {
    /// Whether every candidate of the role `base` has a type parameter that
    /// must be given: the bare `R` cannot make a class to call a method on.
    // Cost: O(c * p), c = candidates, p = their parameters.
    pub(crate) fn role_needs_arguments(&self, base: &str) -> bool {
        self.types
            .registry()
            .role_candidates
            .get(base)
            .is_some_and(|candidates| {
                !candidates.is_empty()
                    && candidates.iter().all(|candidate| {
                        candidate.type_param_defs.iter().any(|param| {
                            (!param.named || param.required)
                                && !param.is_variadic()
                                && !param.optional_marker
                                && param.default.is_none()
                        })
                    })
            })
    }

    /// The error of mixing the bare role `base` into `target` when every
    /// candidate of the role needs an argument (`5 but R`).
    // Cost: O(1) for a plain role; else O(c * p), c = candidates, p = their
    // parameters.
    pub(crate) fn check_role_mixed_in_bare(
        &mut self,
        target: &Value,
        base: &str,
    ) -> Result<(), RuntimeError> {
        if !self.role_needs_arguments(base) {
            return Ok(());
        }
        let mixed = format!(
            "{}+{{{}}}",
            crate::value::types::what_type_name(target),
            crate::value::user_facing_type_name(base)
        );
        let error = self.no_role_candidate(base, &[]);
        // As in `X::Multi::NoMatch`, a candidate with a `where` lists the
        // values, and a type object among them is in parentheses.
        let mixed = if error.message.contains(" where { ... }") {
            format!("({mixed})")
        } else {
            format!("{mixed}:U")
        };
        Err(composed_into(error, &mixed))
    }

    /// The error of applying the role `base` to `args`, which no candidate
    /// takes. The composing type is the parameterized role itself, as for
    /// `R["a"]` in an expression; [`composed_into`] names a class instead.
    // Cost: O(c * p + a), c = candidates, p = their parameters, a = arguments.
    pub(crate) fn no_role_candidate(&mut self, base: &str, args: &[Value]) -> RuntimeError {
        let candidates = self
            .types
            .registry()
            .role_candidates
            .get(base)
            .cloned()
            .unwrap_or_default();
        let signatures: Vec<String> = candidates
            .iter()
            .map(|candidate| candidate_signature(&candidate.type_param_defs, self))
            .collect();
        let shown = if args.is_empty() {
            crate::value::user_facing_type_name(base).into_owned()
        } else {
            crate::value::parametric_role_display_name(base, args)
        };
        let types = if super::call_value_profile::signatures_have_where(&signatures) {
            self.call_values_profile(args)
        } else {
            let call = super::dispatch_proto_call::multi_call_profile("", args);
            call.strip_prefix('(')
                .and_then(|types| types.strip_suffix(')'))
                .unwrap_or_default()
                .to_string()
        };
        let separator = if types.is_empty() { "" } else { ", " };
        let mut message = format!(
            "No appropriate parametric role variant available for '{}':\n    \
             {CALLER}{shown}{separator}{types}); none of these signatures matches:",
            crate::value::user_facing_type_name(base)
        );
        for signature in &signatures {
            message.push_str("\n        ");
            message.push_str(signature);
        }
        RuntimeError::typed_msg("X::Role::Parametric::NoSuchCandidate", message)
    }
}

/// `err`, with the class `class` as the composing type when it is a
/// [`Interpreter::no_role_candidate`] error.
// Cost: O(n), n = length of the message; O(1) for another error.
pub(super) fn composed_into(err: RuntimeError, class: &str) -> RuntimeError {
    let is_no_candidate = err.exception.as_ref().is_some_and(|ex| {
        matches!(ex.view(), ValueView::Instance { class_name, .. }
            if class_name.as_str() == "X::Role::Parametric::NoSuchCandidate")
    });
    if !is_no_candidate {
        return err;
    }
    let Some((before, call)) = err.message.split_once(CALLER) else {
        return err;
    };
    // The composing type ends at the first argument; a parameterized name
    // (`Q[Int,Str]`) has no blank behind its commas.
    let Some(end) = call.find(", ").into_iter().chain(call.find(')')).min() else {
        return err;
    };
    let message = format!(
        "{before}{CALLER}{}{}",
        crate::value::user_facing_type_name(class),
        &call[end..]
    );
    RuntimeError::typed_msg("X::Role::Parametric::NoSuchCandidate", message)
}
