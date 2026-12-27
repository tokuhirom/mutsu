use super::*;

/// Build an `X::Str::Numeric` error for a string that cannot be used as a
/// number, carrying rakudo's `source`, `pos` and `reason` attributes.
pub(crate) fn str_numeric_error(source: &str, pos: usize, reason: &str) -> RuntimeError {
    // Match Rakudo's `X::Str::Numeric.message`, which embeds the `⏏` position
    // marker via the source-indicator (e.g. `... in '5⏏ foo' (indicated by ⏏)`),
    // keeping this path consistent with `str_numeric_exception_attrs` (used by
    // the `.Int`/`.Num` coercions).
    let source_indicator = crate::runtime::str_numeric::build_source_indicator(source, pos);
    let msg = format!("Cannot convert string to number: {reason} {source_indicator}");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("source".to_string(), Value::str(source.to_string()));
    attrs.insert("pos".to_string(), Value::int(pos as i64));
    attrs.insert("reason".to_string(), Value::str(reason.to_string()));
    attrs.insert("target-name".to_string(), Value::str("Numeric".to_string()));
    attrs.insert("source-indicator".to_string(), Value::str(source_indicator));
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let ex = Value::make_instance(crate::sym!("X::Str::Numeric"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Raise `X::Str::Numeric` if `value` is a `Str` (or allomorph wrapping one)
/// that cannot be parsed as a number. The arithmetic operators do NOT call
/// this — they evaluate to the lazy Failure of [`str_numeric_operand_failure`]
/// instead — and neither do the generic comparators (`cmp`, `before`/`after`,
/// `min`/`max`), which compare strings as strings.
pub(crate) fn check_str_numeric(value: &Value) -> Result<(), RuntimeError> {
    // Hot path: only a bare or Mixin-wrapped Str can fail; everything else
    // (Int/Num/Rat/...) returns immediately without cloning or parsing.
    let s = match value.view() {
        ValueView::Str(s) => s,
        ValueView::Mixin(inner, _) => match inner.view() {
            ValueView::Str(s) => s,
            _ => return Ok(()),
        },
        _ => return Ok(()),
    };
    if let Some((pos, reason)) = crate::runtime::str_numeric::str_numeric_failure(&s) {
        return Err(str_numeric_error(&s, pos, &reason));
    }
    Ok(())
}

/// [`str_numeric_operand_failure`] of the first operand of a pair that has
/// one. `None` when the left operand is a `Failure` already: the operator
/// reads it as a number first, which throws it (`("a" + 1) + "b"`).
// Cost: O(n), n = length of a Str operand; O(1) otherwise.
pub(crate) fn operand_pair_failure(left: &Value, right: &Value) -> Option<Value> {
    str_numeric_operand_failure(left).or_else(|| {
        str_numeric_operand_failure(right)
            .filter(|_| !crate::value::failure_class::is_failure_value(left))
    })
}

/// The `Failure` a numeric operator evaluates to when an operand is a list
/// that `.is-lazy`, which has no `.elems` to count.
// Cost: O(1), plus the pipe stages of a lazy list.
pub(crate) fn lazy_operand_failure(value: &Value) -> Option<Value> {
    crate::builtins::methods_0arg::is_lazy_count_source(value)
        .then(|| crate::runtime::utils::cannot_lazy_failure("elems"))
}

/// The lazy `Failure` (wrapping X::Str::Numeric) an arithmetic operator
/// evaluates to when `value` is a `Str` (or allomorph wrapping one) that
/// cannot be parsed as a number, or the one of [`lazy_operand_failure`];
/// `None` for every other operand.
/// Cost: O(n), n = length of a Str operand; O(1) otherwise.
pub(crate) fn str_numeric_operand_failure(value: &Value) -> Option<Value> {
    // The usual operand, before the probes for the unusual ones (#24883).
    if value.as_int().is_some() {
        return None;
    }
    // A Str-valued enum numifies through its value (`Enumeration.Numeric` is
    // `$!value.Numeric`), so `enum T (A => "text")` makes `A == A` the same
    // Failure as `"text" == "text"` -- and `A != A` is True, not a throw.
    if let ValueView::Enum {
        value: crate::value::EnumValue::Str(s),
        ..
    } = value.view()
    {
        crate::runtime::str_numeric::str_numeric_failure(s)?;
        return Some(crate::builtins::methods_0arg::str_numeric_failure(s));
    }
    // `Match.Numeric` is `self.Str.Numeric`: a plain match's text is parsed
    // as a number wherever the match is an operand.
    if value.match_dispatch_class() == "Match"
        && let Some(text) = value.match_str_value()
    {
        let text = text.to_string_value();
        crate::runtime::str_numeric::str_numeric_failure(&text)?;
        return Some(crate::builtins::methods_0arg::str_numeric_failure(&text));
    }
    let s = match value.view() {
        ValueView::Str(s) => s,
        ValueView::Mixin(inner, _) => match inner.view() {
            ValueView::Str(s) => s,
            _ => return None,
        },
        ValueView::LazyList(_) | ValueView::Array(..) => return lazy_operand_failure(value),
        _ => return None,
    };
    crate::runtime::str_numeric::str_numeric_failure(&s)?;
    Some(crate::builtins::methods_0arg::str_numeric_failure(&s))
}
