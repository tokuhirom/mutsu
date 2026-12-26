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
use crate::value::{RuntimeError, StrIterMode, Value};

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
                handler: Handler::InterpPureFirst(words_limit, words_of_any_limit),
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
                handler: Handler::Interp(lines_limit),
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
/// Any other limit is that of [`head_of_pieces`].
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`).
fn words_limit(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let limit = crate::value::str_iter_limit(args.first()?)?;
    Some(Ok(crate::value::str_iter_seq(
        target,
        StrIterMode::Words,
        limit,
    )))
}

/// `Str.words($limit)` for a limit that is no plain number.
// Cost: as [`head_of_pieces`].
fn words_of_any_limit(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(head_of_pieces(
        interp,
        target,
        StrIterMode::Words,
        args.first()?,
    ))
}

/// The pieces of `target` up to a `limit` that is no plain number, which
/// Rakudo gives to `head`: code is called with 0 and says how many to leave out
/// at the end (`.lines(*-2)`).
// Cost: O(n), n = bytes of the invocant, plus the call of the code.
fn head_of_pieces(
    interp: &mut Interpreter,
    target: &Value,
    mode: StrIterMode,
    limit: &Value,
) -> Result<Value, RuntimeError> {
    let code = crate::runtime::refused_argument::may_be_callable(limit);
    if !code {
        crate::builtins::split::require_limit_number(limit)?;
        let limit = limit.to_f64();
        if !limit.is_finite() {
            return Err(RuntimeError::cannot_convert_number(limit, "Int"));
        }
        return Ok(crate::value::str_iter_seq(
            target,
            mode,
            Some(limit.max(0.0) as usize),
        ));
    }
    let count = crate::value::str_iter_count(target, mode.clone(), None);
    let left_out = interp.eval_call_on_value(limit.clone(), vec![Value::int(0)])?;
    crate::builtins::split::require_limit_number(&left_out)?;
    let left_out = left_out.to_f64();
    if !left_out.is_finite() {
        return Err(RuntimeError::cannot_convert_number(left_out, "Int"));
    }
    let left_out = (-left_out).max(0.0) as usize;
    Ok(crate::value::str_iter_seq(
        target,
        mode,
        Some(count.saturating_sub(left_out)),
    ))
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

/// `Str.lines($limit, :$chomp = True)`: at most `$limit` lines.
// Cost: O(1), a lazy Seq over the invocant (`value::StrIterSpec`); as
// [`head_of_pieces`] for a limit that is no plain number.
fn lines_limit(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let mode = StrIterMode::Lines {
        chomp: named.get("chomp").is_none_or(Value::truthy),
    };
    let given = args.first()?;
    let Some(limit) = crate::value::str_iter_limit(given) else {
        return Some(head_of_pieces(interp, target, mode, given));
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
