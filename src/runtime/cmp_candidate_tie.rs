//! `infix:<cmp>`'s one tie among rakudo's own candidates (#20147).
//!
//! Rakudo declares `(Real:D $a, \b)`, `(\a, Real:D $b)`, `(Code:D $a, \b)`
//! and `(\a, Code:D $b)` besides the `(\a, \b)` catch-all. A `Real` against a
//! `Code` object binds a `Real:D` candidate and a `Code:D` one equally
//! narrowly, so the call is `X::Multi::Ambiguous`. No other pair of
//! `infix:<cmp>` candidates ties. `min`, `max` and `minmax` compare with
//! `cmp`, so they raise the same error for such a pair.

use crate::value::{Value, ValueView};

/// Whether `v` is a defined `Real` (`Real:D`).
// Cost: O(1).
fn is_real_d(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::Bool(_)
    )
}

/// Whether `v` is a defined `Code` (`Code:D`): a block, sub, method or
/// WhateverCode.
// Cost: O(1).
fn is_code_d(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

/// The `X::Multi::Ambiguous` `left cmp right` raises when one operand is a
/// `Real:D` and the other a `Code:D`, listing the tied candidates as rakudo
/// does; `None` for any other pair.
// Cost: O(1) to decline; O(c) for the error, c = `infix:<cmp>` candidates.
pub(crate) fn cmp_candidate_tie(left: &Value, right: &Value) -> Option<crate::value::RuntimeError> {
    let tied: [&str; 3] = if is_real_d(left) && is_code_d(right) {
        [":(Real:D $a, \\b)", ":(\\a, Code:D $b)", ":(\\a, \\b)"]
    } else if is_code_d(left) && is_real_d(right) {
        [":(\\a, Real:D $b)", ":(Code:D $a, \\b)", ":(\\a, \\b)"]
    } else {
        return None;
    };
    let candidates = crate::builtins::rakudo_candidates::core_sub_candidates("infix:<cmp>");
    let lines: String = tied
        .iter()
        .filter_map(|sig| candidates.iter().find(|c| c.signature == *sig))
        .map(|c| {
            format!(
                "\n  {} from {} line {}",
                c.signature.trim_start_matches(':'),
                c.file,
                c.line
            )
        })
        .collect();
    let message = format!(
        "Ambiguous call to 'infix:<cmp>({}, {})'; these signatures all match:{lines}",
        crate::runtime::value_type_name(left),
        crate::runtime::value_type_name(right)
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = crate::value::RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::symbol::Symbol::intern("X::Multi::Ambiguous"),
        attrs,
    )));
    Some(err)
}
