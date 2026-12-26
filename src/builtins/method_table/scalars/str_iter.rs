//! `Str`'s iteration rows: `comb`, `words`, `lines` and `ords` with no
//! arguments, and `comb` with an `Int` or `Str` matcher.
//!
//! As with the text rows (`str.rs`), Rakudo declares each method on `Str`
//! and again on `Cool`, whose candidate stringifies the invocant. Both
//! owners' rows point at one handler. `comb`, `words` and `lines` answer a
//! lazy `Seq` over the receiver's string form (`value::str_iter_seq`), and
//! `ords` an eager `Seq` of the NFC codepoints.

use super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, StrIterMode, Value, ValueView};

/// The rows one owner declares.
macro_rules! iter_rows {
    ($owner:literal) => {
        &[
            MethodRow {
                owner: $owner,
                name: "comb",
                arity: 0,
                handler: Handler::Pure(comb),
                flags: RowFlags::NONE,
                named: &[],
            },
            MethodRow {
                owner: $owner,
                name: "words",
                arity: 0,
                handler: Handler::Pure(words),
                flags: RowFlags::NONE,
                named: &[],
            },
            // `words($limit)`: `*`, `Inf` or a count, read as `.Int`.
            MethodRow {
                owner: $owner,
                name: "words",
                arity: 1,
                handler: Handler::InterpPureFirst(words_limit, words_computed_limit),
                flags: RowFlags::ANY_ARGS,
                named: &[],
            },
            // `lines(:$chomp, :$count)`: `:count` answers the number of lines.
            MethodRow {
                owner: $owner,
                name: "lines",
                arity: 0,
                handler: Handler::Named(lines),
                flags: RowFlags::NONE,
                named: &["chomp", "count"],
            },
            MethodRow {
                owner: $owner,
                name: "lines",
                arity: 1,
                handler: Handler::InterpPureFirst(lines_plain_limit, lines_computed_limit),
                flags: RowFlags::ANY_ARGS,
                named: &["chomp"],
            },
            MethodRow {
                owner: $owner,
                name: "ords",
                arity: 0,
                handler: Handler::Pure(ords),
                flags: RowFlags::NONE,
                named: &[],
            },
        ]
    };
}

pub(super) static STR_ROWS: &[MethodRow] = iter_rows!("Str");
pub(super) static COOL_ROWS: &[MethodRow] = iter_rows!("Cool");

/// `Str.comb`: a lazy Seq of the graphemes.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`).
pub(crate) fn comb(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(crate::value::str_iter_seq(
        target,
        StrIterMode::Graphemes,
        None,
    ))
}

/// `Str.words`: a lazy Seq of the whitespace-separated words.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`).
pub(crate) fn words(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(crate::value::str_iter_seq(target, StrIterMode::Words, None))
}

/// `Str.words($limit)`: at most `$limit` words; `*` and `Inf` cap nothing.
/// A limit that is not a number is [`words_computed_limit`]'s.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`).
fn words_limit(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let limit = crate::value::str_iter_limit(args.first()?)?;
    Some(Ok(crate::value::str_iter_seq(
        target,
        StrIterMode::Words,
        limit,
    )))
}

/// `Str.lines(:$chomp = True, :$count)`: a lazy Seq of the lines, each
/// without its line ending unless `:!chomp`; with a true `:count`, the number
/// of lines.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`); `:count`
// is O(n), n = bytes of the invocant, and builds no line.
pub(crate) fn lines(
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let mode = StrIterMode::Lines {
        chomp: named.get("chomp").is_none_or(Value::truthy),
    };
    if named.get("count").is_some_and(Value::truthy) {
        let n = crate::value::str_iter_count(target, mode, None);
        return Some(Ok(Value::int(n as i64)));
    }
    Some(Ok(crate::value::str_iter_seq(target, mode, None)))
}

/// `Str.words($limit)` for a limit that is code (`* - 1`), which `.head` asks
/// with the words at hand.
// Cost: O(n), n = chars of the invocant, plus the call of the limit.
fn words_computed_limit(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if let Some(answer) = words_limit(target, args) {
        return Some(answer);
    }
    computed_limit(interp, words(target, &[]), args)
}

/// `Str.lines($limit)` with no adverb.
// Cost: O(1), as [`lines_limit`].
fn lines_plain_limit(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    lines_limit(target, args, Named::NONE)
}

/// `Str.lines($limit, :$chomp)` for any limit; see [`words_computed_limit`].
// Cost: O(1) for a number, else O(n), n = chars of the invocant, plus the call
// of the limit.
fn lines_computed_limit(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if let Some(answer) = lines_limit(target, args, named) {
        return Some(answer);
    }
    computed_limit(interp, lines(target, &[], named)?, args)
}

/// The first of `parts` as the code in `args` limits them; `None` for a limit
/// that is no code.
// Cost: O(p) plus the call, p = parts.
fn computed_limit(
    interp: &mut Interpreter,
    parts: Result<Value, RuntimeError>,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let limit = args.first()?;
    if !matches!(
        limit.view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    ) {
        return None;
    }
    Some(parts.and_then(|parts| interp.call_method_with_values(parts, "head", vec![limit.clone()])))
}

/// `Str.lines($limit, :$chomp = True)`: at most `$limit` lines.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`).
fn lines_limit(
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let limit = crate::value::str_iter_limit(args.first()?)?;
    let mode = StrIterMode::Lines {
        chomp: named.get("chomp").is_none_or(Value::truthy),
    };
    Some(Ok(crate::value::str_iter_seq(target, mode, limit)))
}

/// `Str.ords`: a Seq of the codepoints of the NFC form.
// Cost: O(n), n = chars of the invocant.
pub(crate) fn ords(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let ords: Vec<Value> = crate::builtins::grapheme_index::with_str(target, |s| {
        // A doubled marker is one literal U+10FFFD (ADR-17800).
        let text = crate::ucd::normalize::nfc_joined(s, "");
        crate::runtime::utf8_c8::unescape_literal_marker(&text)
            .chars()
            .map(|c| Value::int(i64::from(u32::from(c))))
            .collect()
    });
    Ok(Value::seq(ords))
}
