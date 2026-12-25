//! How the native construction path reads a class's user `new` candidates
//! before it decides whether the default constructor is the one that runs
//! ([`Interpreter::user_new_declines`]).

use super::*;

/// What decides a class's `new` candidates, computed once per class shape
/// ([`NativeCtorPlan::new_candidates`]).
pub(crate) enum NewCandidates {
    /// Nothing, for a call with only named arguments: every candidate
    /// requires a positional one, so none is ever reached. Holds the answer
    /// all such calls share, from the first of them.
    PositionalOnly(std::sync::OnceLock<bool>),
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
        let mro = self.types.class_mro(class_name.as_str());
        let registry = self.types.registry();
        let mut positional_only = None;
        let mut reachable = Vec::new();
        for owner in mro.iter() {
            let Some(defs) = registry
                .get_method_overloads_with_role_fallback_sym(*owner, crate::sym!("new"))
            else {
                continue;
            };
            for def in defs.iter() {
                let params: Vec<_> = def.param_defs.iter().filter(|pd| !pd.is_invocant).collect();
                let (_, required) = super::multi_rank::positional_arity(&params);
                *positional_only.get_or_insert(true) &= required > 0;
                if params.iter().any(|pd| pd.required && !pd.named) {
                    continue;
                }
                reachable.push(
                    params
                        .into_iter()
                        .filter(|pd| pd.required)
                        .cloned()
                        .collect(),
                );
            }
        }
        if positional_only == Some(true) {
            NewCandidates::PositionalOnly(std::sync::OnceLock::new())
        } else if value_dependent {
            NewCandidates::ValueDependent(reachable)
        } else {
            NewCandidates::TypeKeyed
        }
    }
}
