//! `.arity` and `.count` of a code object or a `Signature`, selected by the
//! row that answers the call (ADR-11276 §9.218).
//!
//! The two methods share every step but the last: find the signature (or the
//! candidates of a multi dispatcher), then read either the required positional
//! count or the positional count. The row passes an [`ArityCount`], so no
//! helper on the way reads the method name again.

use crate::value::Value;
use crate::value::signature::SigInfo;


/// Which of `.arity` and `.count` a row selected.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ArityCount {
    /// `.arity`: the required positional parameters.
    Arity,
    /// `.count`: every positional parameter, `Inf` with a slurpy.
    Count,
}

impl ArityCount {
    /// The answer for one signature.
    // Cost: O(p), p = the signature's parameters.
    pub(crate) fn of_info(self, info: &SigInfo) -> Value {
        match self {
            Self::Arity => Value::int(crate::runtime::methods_signature_candidates::signature_required_positional_count(info)),
            Self::Count => crate::runtime::methods_signature_candidates::signature_count_value(info),
        }
    }

    /// The answer for a multi dispatcher: the smallest arity or the largest
    /// count over its candidates.
    // Cost: O(c * p), c = candidates, p = their parameters.
    pub(crate) fn of_candidates(self, infos: &[SigInfo]) -> Value {
        match self {
            Self::Arity => crate::runtime::methods_signature_candidates::candidate_arity_value(infos),
            Self::Count => crate::runtime::methods_signature_candidates::candidate_count_value(infos),
        }
    }
}
