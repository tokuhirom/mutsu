//! `Cool`'s numification, shared by the numeric rows Rakudo declares on `Cool`.
//!
//! `Cool.sin` is `self.Numeric.sin` in Rakudo, so the one row serves every
//! `Cool` receiver the table reaches: a `Str` numifies by parsing (and a
//! non-numeric one is the `X::Str::Numeric` `Failure` `.Numeric` gives), a
//! `List`, `Array` or `Hash` by its element count, and a number is itself.
//! The numeric owners' rows (`Int.sin`, `Rat.sin`, ...) read their receiver
//! through the same function, so there is one implementation however the call
//! arrives.

use crate::value::{RuntimeError, Value, ValueView};
use std::borrow::Cow;

/// The error of a computing method (`.sqrt`, `.round`, ...) whose receiver or
/// argument [`numify`] could not read. Only the conversions (`.Int`, `.Num`)
/// answer the `Failure` itself: `Cool.sqrt` calls `.sqrt` on it, which throws.
// Cost: O(1), plus the message.
pub(crate) fn thrown(failure: Value) -> RuntimeError {
    failure.mark_failure_handled();
    let error = match failure.view() {
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .get(crate::sym!("exception"))
            .cloned()
            .map(RuntimeError::from_exception_value),
        _ => None,
    };
    error.unwrap_or_else(|| RuntimeError::new("Died"))
}

/// The number `target` stands for in a `Cool` numeric method: the receiver
/// itself when it is a number, the parsed value of a `Str`, the element count
/// of a `List`, `Array`, `Seq` or `Hash`, the seconds of an `Instant` or
/// `Duration`. A `Str` that is not numeric is the
/// `Failure` in `Err`: a conversion answers it, any other method throws it
/// ([`thrown`]).
// Cost: O(n) for a Str, n = chars (the parse); O(1) otherwise.
pub(crate) fn numify(target: &Value) -> Result<Cow<'_, Value>, Value> {
    if let ValueView::Str(s) = target.view() {
        return match numify_str(&s) {
            Some(number) => Ok(Cow::Owned(number)),
            None => Err(crate::builtins::methods_0arg::str_numeric_failure(&s)),
        };
    }
    // A value of an enum is the number it stands for.
    if let ValueView::Enum { value, .. } = target.view() {
        return numify(&value.to_value()).map(|number| Cow::Owned(number.into_owned()));
    }
    // A `Match` numifies its matched text (`Match.Numeric` is
    // `self.Str.Numeric`), never its captures.
    if target.is_match_instance() {
        let s = target.to_string_value();
        return match numify_str(&s) {
            Some(number) => Ok(Cow::Owned(number)),
            None => Err(crate::builtins::methods_0arg::str_numeric_failure(&s)),
        };
    }
    if let Some(failure) = crate::runtime::utils::lazy_operand_failure(target) {
        return Err(failure);
    }
    if let Some(seconds) = temporal_seconds(target) {
        return Ok(Cow::Owned(seconds));
    }
    if let Some(elems) = numeric_range_elems(target) {
        return Ok(Cow::Owned(elems));
    }
    // A `StrDistance` numifies to its edit distance.
    if let Some(distance) =
        crate::builtins::methods_0arg::dispatch_core_math::str_distance_of(target)
    {
        return Ok(Cow::Owned(Value::int(distance as i64)));
    }
    let count = match target.view() {
        ValueView::Hash(map) => Some(map.len()),
        // A `List`, an `Array` and the list-likes (`Seq`, `Slip`, ...).
        _ => target.as_list_items().map(<[Value]>::len),
    };
    Ok(match count {
        Some(count) => Cow::Owned(Value::int(count as i64)),
        None => Cow::Borrowed(target),
    })
}

/// The element count of a `Range` (`Range.Numeric` is `elems`): an `Int`, or
/// `Inf` for an endless one with numeric endpoints. `None` for any other
/// receiver, an endless string range included (rakudo cannot count it).
// Cost: O(1) for numeric endpoints (O(b) for big-Int ones, b = size in bits);
// O(e) for others, e = elements.
pub(crate) fn numeric_range_elems(target: &Value) -> Option<Value> {
    if let ValueView::GenericRange { start, end, .. } = target.view() {
        let numeric = [start.as_ref(), end.as_ref()].iter().all(|e| {
            matches!(
                e.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
            )
        });
        if !numeric {
            if crate::builtins::methods_0arg::is_infinite_range(target) {
                return None;
            }
            return super::super::range::numeric_coercion(target, "Numeric").ok();
        }
    } else if !target.is_range() {
        return None;
    }
    let elems = crate::runtime::Interpreter::range_elems_f64(target).max(0.0);
    Some(if elems.is_finite() {
        Value::int(elems as i64)
    } else {
        Value::num(elems)
    })
}

/// The seconds of an `Instant` or `Duration`: both do `Real`, whose numeric
/// methods are `self.Bridge.METHOD`. `None` for any other receiver.
// Cost: O(a), a = attributes of the instance (one lookup in a copy of the map).
pub(crate) fn temporal_seconds(target: &Value) -> Option<Value> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if class_name != crate::sym!("Instant") && class_name != crate::sym!("Duration") {
        return None;
    }
    Some(
        attributes
            .as_map()
            .get("value")
            .cloned()
            .unwrap_or_else(|| Value::int(0)),
    )
}

/// The number a `Str` numifies to the way `.Numeric` does: an integer, a
/// decimal (a `Rat`, so `"-5.9".abs` is the `Rat` 5.9, not the `Num`
/// 5.9000000000000004 an `f64` parse gave), or a `Rat`/`Complex` string
/// (`"6+8i"`, `"1/2"`); `None` when it is not a number.
// Cost: O(n), n = chars of the string.
pub(crate) fn numify_str(s: &str) -> Option<Value> {
    if let Ok(i) = s.parse::<i64>() {
        return Some(Value::int(i));
    }
    crate::runtime::str_numeric::parse_raku_str_to_numeric(s)
}
