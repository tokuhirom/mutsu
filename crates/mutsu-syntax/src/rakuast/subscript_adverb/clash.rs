//! Combinations of subscript adverbs no single shape covers: two that choose
//! the answer (`:k:v`), `:exists` with `:k` or `:v`, and `:exists` with an
//! adverb whose value is known only when it runs (`:exists:kv($with)`).

use super::{apply_adverbs, exists_clashes, value_adverbs};
use crate::ast::subscript_adverb::{build_adverb_error_call, subscript_what};
use crate::ast::{Expr, LitView, Literal};

/// Whether the adverb value `value` is on, `None` when only running it tells.
// Cost: O(1).
pub(super) fn constant_truth(value: &Expr) -> Option<bool> {
    let Expr::Literal(literal) = value else {
        return None;
    };
    match literal.view() {
        LitView::Bool(on) => Some(on),
        LitView::Int(n) => Some(n != 0),
        _ => None,
    }
}

/// The one-dimensional `subscript` with `adverbs`, for which there is no
/// single shape: a choice between the shapes of its adverbs' values, or the
/// `X::Adverb` of adverbs that clash.
///
/// An array takes no notice of `:!v` and `:!delete`, and names a false adverb
/// with its `!`. A hash refuses `:!k:!v` like `:k:v`, and names neither with
/// one.
// Cost: O(2^d * n), d = adverbs with a value known at run time (at most the
// six built-in ones), n = nodes under the subscript.
pub(super) fn expand(subscript: &Expr, adverbs: &[(String, Expr)]) -> Option<Expr> {
    if let Some(at) = adverbs
        .iter()
        .position(|(_, value)| constant_truth(value).is_none())
    {
        let with = |on: bool| {
            let mut chosen = adverbs.to_vec();
            chosen[at].1 = Expr::Literal(Literal::truth(on));
            apply_adverbs(subscript.clone(), &chosen).map(Box::new)
        };
        return Some(Expr::Ternary {
            cond: Box::new(adverbs[at].1.clone()),
            then_expr: with(true)?,
            else_expr: with(false)?,
        });
    }
    let (target, index, positional) = match subscript {
        Expr::Index {
            target,
            index,
            is_positional,
            ..
        } => (target.as_ref(), Some(index.as_ref()), *is_positional),
        Expr::ZenSlice(target) => (
            target.as_ref(),
            None,
            !matches!(target.as_ref(), Expr::HashVar(_)),
        ),
        _ => return None,
    };
    let what = match index {
        // The candidates of `{ }` all report a slice.
        _ if !positional => "slice",
        Some(index) => subscript_what(target, index),
        None => subscript_what(target, &Expr::Literal(Literal::WHATEVER)),
    };
    let is_off = |(_, value): &&(String, Expr)| constant_truth(value) == Some(false);
    if positional {
        let kept: Vec<(String, Expr)> = adverbs
            .iter()
            .filter(|adverb| !(is_off(adverb) && matches!(adverb.0.as_str(), "v" | "delete")))
            .cloned()
            .collect();
        if kept.is_empty() {
            return Some(subscript.clone());
        }
        if kept.len() < adverbs.len() {
            return apply_adverbs(subscript.clone(), &kept);
        }
    }
    if value_adverbs(adverbs) < 2 && !exists_clashes(adverbs) {
        return None;
    }
    let one_key = index.is_some_and(|index| {
        subscript_what(&Expr::Literal(Literal::NIL), index) == "element access"
    });
    let names: Vec<String> = adverbs
        .iter()
        .filter(|adverb| positional || one_key || !(is_off(adverb) && adverb.0 == "delete"))
        .map(|adverb| match positional && is_off(&adverb) {
            true => format!("!{}", adverb.0),
            false => adverb.0.clone(),
        })
        .collect();
    Some(build_adverb_error_call(
        what,
        &target.sigiled_var_name().unwrap_or_default(),
        Some(target),
        &names,
        &[],
    ))
}
