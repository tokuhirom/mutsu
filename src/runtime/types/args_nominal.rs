//! The parts of multi dispatch that come before any parameter is bound: which
//! named arguments a candidate takes, and the types of its parameters.

use super::super::*;
use crate::ast::ParamDef;

/// Whether a candidate with `params` takes the named argument `arg`: one of
/// its named parameters answers to the key, or a slurpy hash or capture
/// collects it.
// Cost: O(p), p = parameters.
pub(super) fn takes_named_argument(params: &[ParamDef], arg: &Value) -> bool {
    let arg = arg.unwrap_varref();
    let ValueView::Pair(key, _) = arg.view() else {
        return true;
    };
    params.iter().any(|pd| {
        if pd.named {
            // All of the parameter's external keys, so an aliased named
            // param (`:s(:$sort)`) is reached by either spelling.
            return pd.answers_named_key(key.as_str());
        }
        // A capture parameter with a sub-signature (`|(*@all, :$really!)`)
        // checks the named arguments against that.
        pd.is_capture_subsignature()
            || pd.slurpy
                && (pd.sigilless
                    || pd.name.starts_with('%')
                        && !pd.sub_signature.as_ref().is_some_and(Vec::is_empty))
            || pd.name.strip_prefix(':').is_some_and(|n| n == key.as_str())
    })
}

impl Interpreter {
    /// Whether every argument is of its parameter's type; `where` clauses and
    /// sub-signatures are not looked at.
    // Cost: O(n) type matches, n = pairs of `bound`.
    pub(super) fn nominal_types_accept<'a>(
        &mut self,
        mut bound: impl Iterator<Item = (&'a ParamDef, &'a Value)>,
    ) -> bool {
        bound.all(|(pd, arg)| {
            pd.is_variadic()
                || pd.type_constraint.as_deref().is_none_or(|constraint| {
                    self.type_matches_value(constraint, &arg.unwrap_varref())
                })
        })
    }
}
