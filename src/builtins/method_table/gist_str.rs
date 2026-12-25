//! Which values' `gist` is their `Str` (ADR-11276 §9.237).

use crate::value::{Value, ValueView};

/// Whether `value`'s `gist` is its `Str`: Rakudo's `Numeric.gist` and
/// `Dateish.gist` are `self.Str`, so a role mixed into a number, an
/// `Instant`/`Duration` or a `Date`/`DateTime` that declares `Str` changes its
/// `gist` too, where a `List`'s or a `Str`'s `gist` stays its own.
// Cost: O(1) tag probes; O(n) to render the type name of an instance, n = its
// length.
pub(crate) fn gist_is_its_str(value: &Value) -> bool {
    match value.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Complex(..) => true,
        ValueView::Instance { .. } => matches!(
            crate::value::what_type_name(value).as_str(),
            "Instant" | "Duration" | "Date" | "DateTime"
        ),
        _ => false,
    }
}

/// The `.raku` of `value` when its `Str` answers `text`, for a value whose
/// `.raku` is written with it: Rakudo's `Int.raku` is `self.Str`, and
/// `Complex.raku` puts that in angle brackets.
// Cost: O(n), n = length of `text`.
pub(crate) fn raku_of_str(value: &Value, text: &str) -> Option<String> {
    match value.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => Some(text.to_string()),
        ValueView::Complex(..) => Some(format!("<{text}>")),
        _ => None,
    }
}
