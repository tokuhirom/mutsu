//! How the native construction path reads a class's user `new` candidates
//! before it decides whether the default constructor is the one that runs
//! ([`Interpreter::user_new_declines`]).

use super::*;

/// What decides a class's `new` candidates, computed once per class shape
/// ([`NativeCtorPlan::new_candidates`]).
pub(crate) enum NewCandidates {
    /// The argument type keys alone (no `where`/literal/subset/coercion/
    /// `is rw`/sub-signature parameter): the answer for one key list is
    /// memoized.
    TypeKeyed,
    /// Something in an argument's value. Each candidate a call with only
    /// named arguments can reach is listed by its required named parameters.
    ValueDependent(Vec<Vec<crate::ast::ParamDef>>),
}

impl NewCandidates {
    /// Whether a call with exactly the named arguments `args` passes every
    /// required parameter of some candidate of a value-dependent set.
    ///
    /// Such a call may be the candidate's, and only its value checks can tell.
    /// Those run user code (`where`, a subset's predicate), so asking them
    /// here and again in the dispatch would run each clause twice.
    // Cost: O(c * r * a), c = candidates, r = required named parameters of
    // one, a = arguments.
    pub(crate) fn value_checks_decide(&self, args: &[Value]) -> bool {
        let NewCandidates::ValueDependent(required) = self else {
            return false;
        };
        required.iter().any(|params| {
            params.iter().all(|pd| {
                args.iter().any(|arg| {
                    matches!(arg.view(), ValueView::Pair(key, _) if pd.answers_named_key(key.as_str()))
                })
            })
        })
    }
}

impl Interpreter {
    // Cost: O(m * c * p), m = MRO length, c = `new` candidates per class,
    // p = parameters.
    pub(super) fn new_candidates_of(&mut self, class_name: Symbol) -> NewCandidates {
        let (_, value_dependent) = self.method_candidate_shape(class_name.as_str(), "new");
        if !value_dependent {
            return NewCandidates::TypeKeyed;
        }
        let mro = self.types.class_mro(class_name.as_str());
        let registry = self.types.registry();
        let mut reachable = Vec::new();
        for owner in mro.iter() {
            let Some(defs) = registry
                .get_method_overloads_with_role_fallback_sym(*owner, crate::sym!("new"))
            else {
                continue;
            };
            for def in defs.iter() {
                let params = || def.param_defs.iter().filter(|pd| !pd.is_invocant);
                if params().any(|pd| pd.required && !pd.named) {
                    continue;
                }
                reachable.push(params().filter(|pd| pd.required).cloned().collect());
            }
        }
        NewCandidates::ValueDependent(reachable)
    }
}
