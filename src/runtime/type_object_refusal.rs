//! What a method of a built-in class dies with when it is called on the type
//! object: `Pair.key`, `Channel.send(1)`, `Promise.keep` (#24348).
//!
//! mutsu's rows of such a method take the instance only, so the call finds no
//! implementation. The method exists all the same, and rakudo's error says what
//! is wrong with the invocant instead of "No such method".

use super::*;
use crate::builtins::rakudo_candidates::core_method_candidates;

impl Interpreter {
    /// The error of `method` called on the type object `target` when the
    /// built-in class, or the one a user class derives from, declares the
    /// method for its instances; `None` when no built-in class declares it.
    // Cost: O(m * a), m = MRO length of the class, a = ancestry length of a
    // built-in class; then the message's length.
    pub(super) fn type_object_refusal(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let ValueView::Package(class) = target.view() else {
            return None;
        };
        let type_name = crate::value::user_facing_type_name(class.as_str());
        self.type_object_refusal_as(target, &type_name, method, args)
    }

    /// [`Self::type_object_refusal`] with the type called `type_name`.
    // Cost: that of `type_object_refusal`.
    pub(super) fn type_object_refusal_as(
        &mut self,
        target: &Value,
        type_name: &str,
        method: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let ValueView::Package(class) = target.view() else {
            return None;
        };
        let owners = self.types.class_mro(class.as_str());
        let Some(facts) = owners
            .iter()
            .find_map(|owner| builtin_method_sigs::method_facts(owner.as_str(), method))
        else {
            // A method written in NQP (`Match.from`) has no signature to read.
            return owners
                .iter()
                .map(|owner| owner.as_str())
                .take_while(|owner| !matches!(*owner, "Any" | "Mu" | "Cool"))
                .any(|owner| builtin_method_sigs::declares_only_locally(owner, method))
                .then(|| undefined_numeric::no_attributes(type_name));
        };
        // A method every object has is no matter of the invocant's class.
        if matches!(facts.package, "Any" | "Mu" | "Cool") {
            return None;
        }
        let instances_only =
            |signature: &str| signature.split("$::").next().is_some_and(|inv| inv.contains(":D"));
        if let Some(refusal) = arity_refusal(facts.signature, args) {
            return Some(refusal);
        }
        if !facts.only {
            // Rakudo gets past the dispatch only when a candidate takes a type
            // object and this number of arguments.
            let binds = |signature: &&str| {
                !instances_only(signature) && arity_refusal(signature, args).is_none()
            };
            let signatures = builtin_method_sigs::candidate_signatures(facts.package, method)?;
            if !signatures.iter().any(binds) {
                return Some(methods_signature_errors::builtin_type_no_match(
                    type_name, false, method, args,
                ));
            }
        } else if instances_only(facts.signature) && !is_accessor(facts.package, method) {
            let invocant = facts.signature.trim_start_matches('(').split(":D").next()?;
            return Some(RuntimeError::parameter_invalid_concreteness(
                invocant, type_name, method, "self", true, true,
            ));
        }
        Some(undefined_numeric::no_attributes(type_name))
    }
}

/// Rakudo's refusal of a class method of `Promise` (`method in(Promise:U: ...)`)
/// called on a promise; `None` for every other call.
// Cost: O(1).
pub(super) fn promise_class_method_refusal(target: &Value, method: &str) -> Option<RuntimeError> {
    (matches!(target.view(), ValueView::Promise(_))
        && matches!(method, "in" | "at" | "start" | "anyof" | "allof"))
    .then(|| {
        RuntimeError::parameter_invalid_concreteness(
            "Promise", "Promise", method, "self", false, true,
        )
    })
}

/// The error of a call that passes `args` to a method with `signature` when
/// their number does not fit: it comes before the check of the invocant.
// Cost: O(s + a), s = length of the signature (it is parsed), a = arguments.
pub(super) fn arity_refusal(signature: &str, args: &[Value]) -> Option<RuntimeError> {
    use super::types::arity_message::{too_few_positionals, too_many_positionals};
    let (params, _) = builtin_method_sigs::signature_params(signature)?;
    let params: Vec<&crate::ast::ParamDef> = params.iter().filter(|p| !p.is_invocant).collect();
    let (most, required) = multi_rank::positional_arity(&params);
    let given = args.iter().filter(|arg| !arg.is_string_pair_value()).count();
    // The wording counts the invocant.
    let most = (!multi_rank::has_slurpy_positional(&params)).then_some(most + 1);
    if given < required {
        return Some(RuntimeError::new(too_few_positionals(required + 1, most, given + 1)));
    }
    most.filter(|most| given + 1 > *most)
        .map(|most| RuntimeError::new(too_many_positionals(required + 1, most, given + 1)))
}

/// Whether `method` is the accessor of a public attribute of `package`: it has
/// no line of its own in the setting's sources.
// Cost: O(1).
fn is_accessor(package: &str, method: &str) -> bool {
    core_method_candidates(package, method)
        .first()
        .is_some_and(|candidate| !candidate.file.starts_with("SETTING::"))
}
