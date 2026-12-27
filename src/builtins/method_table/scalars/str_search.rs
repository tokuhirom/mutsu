//! `Str`'s search and slice rows: `contains`, `starts-with`, `ends-with`,
//! `index` and `rindex` with one needle, and `substr` with a start and an
//! optional length.
//!
//! As with the text rows (`str.rs`), Rakudo declares each method on `Str` and
//! again on `Cool`, whose candidate stringifies the invocant. Both owners'
//! rows point at one handler, which reads the receiver through
//! `grapheme_index::with_str_index` (a `Str` is borrowed, anything else
//! stringified) and the needle through its string form.
//!
//! These are the pure candidates: the rows (`str_search_interp.rs`) call them
//! for a plain needle and the interpreter for every other form. `substr` is narrower still:
//! its row binds only a non-negative `Int` start and length inside the string
//! and declines anything else (a negative or `WhateverCode` position, a
//! `Range`, an out-of-range start that must answer a `Failure`).

use crate::builtins::grapheme_index::{find_graphemes, with_str_index};
use crate::builtins::str_prim::{self, Fold};
use crate::value::{RuntimeError, Value, ValueView};

/// The one-needle `contains` candidate shared by Str, Cool and Map.
// Cost: O(p + m), p = match position, m = chars of the needle (the invocant
// is borrowed).
pub(crate) fn contains(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let result = Ok(with_str_index(target, |text, idx| {
        str_prim::contains(text, idx, 0, &args[0], Fold::Exact)
    }));
    search_warning(target, "contains", result)
}

/// `Str.starts-with($needle)`.
// Cost: O(m), m = chars of the needle.
pub(crate) fn starts_with(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    affix(target, &args[0], true)
}

/// `Str.ends-with($needle)`.
// Cost: O(m), m = chars of the needle.
pub(crate) fn ends_with(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    affix(target, &args[0], false)
}

fn affix(target: &Value, needle: &Value, is_prefix: bool) -> Result<Value, RuntimeError> {
    let needle = needle.to_string_value();
    Ok(Value::truth(str_prim::affix_matches(
        target,
        &needle,
        is_prefix,
        Fold::Exact,
    )))
}

/// Whether `index`/`rindex` can read `needle` through its string form without
/// asking whether it is a list of needles.
// Cost: O(1).
pub(crate) fn is_scalar_needle(needle: &Value) -> bool {
    matches!(
        needle.view(),
        ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::Bool(_)
    )
}

/// The one-needle `index` candidate: the first grapheme position or `Nil`.
// Cost: O(p + m) amortized, p = match position, m = chars of the needle; the
// byte offset is converted through the cached grapheme index.
pub(crate) fn index(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let needle = args[0].to_string_value();
    let result = Ok(with_str_index(target, |s, idx| {
        match find_graphemes(s, idx, 0, &needle) {
            Some(pos) => Value::int(idx.grapheme_at(s, pos) as i64),
            None => Value::NIL,
        }
    }));
    search_warning(target, "index", result)
}

/// `index($needle, $from)` for a `Str` invocant and needle and an `Int`
/// position inside the string; `None` for any other form.
// Cost: O(d + m) amortized, d = chars from `$from` to the match, m = chars of
// the needle.
pub(crate) fn index_from(target: &Value, needle: &Value, from: &Value) -> Option<Value> {
    let (ValueView::Str(_), ValueView::Str(needle), ValueView::Int(from)) =
        (target.view(), needle.view(), from.view())
    else {
        return None;
    };
    let from = usize::try_from(from).ok()?;
    if needle.is_empty() {
        return None;
    }
    with_str_index(target, |s, idx| {
        (from <= idx.len()).then(|| {
            find_graphemes(s, idx, idx.byte_at(s, from), &needle)
                .map_or(Value::NIL, |pos| Value::int(idx.grapheme_at(s, pos) as i64))
        })
    })
}

/// The one-needle `rindex` candidate: the last grapheme position or `Nil`.
// Cost: O(n - p + m) amortized, p = match position, m = chars of the needle.
pub(crate) fn rindex(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let needle = args[0].to_string_value();
    let result = Ok(with_str_index(target, |s, idx| {
        match str_prim::rindex(s, idx, idx.len(), &needle) {
            Some(g) => Value::int(g as i64),
            None => Value::NIL,
        }
    }));
    search_warning(target, "rindex", result)
}

/// Add Rakudo's collection-search worry while preserving the ordinary
/// stringified-search answer.
// Cost: O(1), formatting one fixed-size warning and keeping the precomputed result.
fn search_warning(
    target: &Value,
    method: &str,
    result: Result<Value, RuntimeError>,
) -> Result<Value, RuntimeError> {
    let shape = match target.view() {
        ValueView::Array(_, kind) if kind.is_shaped() => Some(crate::value::DispatchShape::Array),
        _ => target.dispatch_shape(),
    };
    let message = match shape {
        Some(crate::value::DispatchShape::List) => {
            let advice = match method {
                "contains" => "did you mean '$item (elem) @list'?",
                "index" => "did you mean '.first( ..., :k)'?",
                "rindex" => "did you mean '.first( ..., :k, :end)'?",
                _ => return result,
            };
            format!("Calling '.{method}' on a List, {advice}")
        }
        Some(crate::value::DispatchShape::Array) => {
            let advice = match method {
                "contains" => "did you mean '$item (elem) @list'?",
                "index" => "did you mean '.first( ..., :k)'?",
                "rindex" => "did you mean '.first( ..., :k, :end)'?",
                _ => return result,
            };
            format!("Calling '.{method}' on a Array, {advice}")
        }
        _ if matches!(method, "contains" | "index") => {
            let kind = match target.view() {
                ValueView::Hash(_) => Some(if target.is_immutable_map() {
                    "Map"
                } else {
                    "Hash"
                }),
                ValueView::Scalar(_) if target.is_immutable_map() => Some("Map"),
                _ => None,
            };
            let (kind, instead) = match kind {
                Some(kind) => (kind, format!("{kind}{{needle}}:exists")),
                None if target.is_range() => (
                    "Range",
                    if method == "contains" {
                        "needle (elem) Range".to_string()
                    } else {
                        "Range.first(needle, :k)".to_string()
                    },
                ),
                None => return result,
            };
            let told =
                format!("Applying '.{method}' to a {kind} will look at its .Str representation.");
            // Rakudo wraps the text before the word that would fill the line.
            let ask = if told.len() + " Did".len() < 72 {
                " Did\nyou"
            } else {
                "\nDid you"
            };
            format!("{told}{ask} mean '{instead}'?")
        }
        _ => return result,
    };
    match result {
        Ok(value) => Err(RuntimeError::warn_signal_with_resume(message, value)),
        Err(error) => Err(error),
    }
}

/// `Str.substr($start, $len?)` for a non-negative `Int` start inside the
/// string and an optional non-negative `Int` length; `None` for any other
/// arguments (see the module docs).
// Cost: O(k) amortized, k = chars returned (`native_substr_slice`).
pub(crate) fn substr(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    crate::builtins::substr::native_substr_slice(target, &args[0], args.get(1))
}
