//! Date, Instant, and Duration arithmetic helpers.

use super::rat::to_big_rat_parts;
use crate::value::temporal_core;
use crate::value::temporal_second::{
    DateTimeParts, datetime_to_tai_nanos, seconds_of_nanos, tai_nanos_to_datetime,
};
use crate::value::{Value, ValueView, make_big_rat_arith};
use num_traits::{FromPrimitive, Zero};

/// Whether `value` is a `Date` or an instance of a class descending from it.
// Cost: O(1).
fn is_date_like(value: &Value) -> bool {
    match value.view() {
        ValueView::Mixin(inner, _) => is_date_like(inner),
        ValueView::Instance { attributes, .. } => temporal_core::is_date(&attributes.as_map()),
        _ => false,
    }
}

/// Check if a value is a Date, Instant, or Duration instance (temporal operand for arithmetic).
pub(crate) fn is_temporal_operand(value: &Value) -> bool {
    is_date_like(value)
        || match value.view() {
            ValueView::Mixin(inner, _) => is_temporal_operand(inner),
            // What a closure or an accessor returned can still be its container.
            ValueView::ContainerRef(_) => is_temporal_operand(&value.deref_container()),
            // Duck-typed like `is_date_like`: a `class G is DateTime` subclass
            // subtracts and adds exactly as `DateTime` does.
            ValueView::Instance { class_name, .. } => {
                class_name == crate::sym!("Instant")
                    || class_name == crate::sym!("Duration")
                    || instance_datetime_parts(value).is_some()
            }
            _ => false,
        }
}

/// The days since 1970-01-01 of a `Date`; `None` for any other value.
// Cost: O(1).
pub(crate) fn instance_days(value: &Value) -> Option<i64> {
    match value.view() {
        ValueView::Mixin(inner, _) => instance_days(inner),
        ValueView::Instance { attributes, .. } if is_date_like(value) => {
            let (year, month, day) = temporal_core::date_attrs(&attributes.as_map());
            Some(temporal_core::civil_to_epoch_days(year, month, day))
        }
        _ => None,
    }
}

/// Build a new Date-shaped instance for an arithmetic result: clones
/// `original`'s full attribute set (preserving any custom subclass
/// attributes, e.g. a `Date::YearDay`-style formatter) and overwrites
/// `year`/`month`/`day` with the recomputed date, keeping `original`'s own
/// class and the roles mixed into it. Mirrors Rakudo's `Date::infix:<+>`/`infix:<->`, which are
/// `self.clone(:days(...))` — a clone, not a fresh plain `Date`.
pub(crate) fn rebuild_date_like(original: &Value, new_days: i64) -> Value {
    if let ValueView::Mixin(inner, mixins) = original.view() {
        let rebuilt = rebuild_date_like(inner, new_days);
        return Value::mixin_with_state(rebuilt, (**mixins).clone());
    }
    let class_name = match original.view() {
        ValueView::Instance { class_name, .. } => class_name,
        _ => crate::sym!("Date"),
    };
    let (y, m, d) = crate::builtins::methods_0arg::temporal::epoch_days_to_civil(new_days);
    let mut attrs = match original.view() {
        ValueView::Instance { attributes, .. } => attributes.to_map(),
        _ => crate::value::AttrMap::new(),
    };
    attrs.insert(crate::sym!("year"), Value::int(y));
    attrs.insert(crate::sym!("month"), Value::int(m));
    attrs.insert(crate::sym!("day"), Value::int(d));
    attrs.insert(temporal_core::DATE_MARK, Value::TRUE);
    Value::make_instance(class_name, attrs)
}

pub(crate) fn instance_instant_value(value: &Value) -> Option<f64> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Instant") => attributes
            .as_map()
            .get(crate::sym!("value"))
            .and_then(crate::runtime::to_float_value),
        _ => None,
    }
}

pub(crate) fn instance_instant_raw(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Instant") => {
            attributes.as_map().get(crate::sym!("value")).cloned()
        }
        _ => None,
    }
}

pub(crate) fn value_sub(a: Value, b: Value) -> Value {
    let (l, r) = crate::runtime::coerce_numeric(a, b);
    if let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r)) {
        return make_big_rat_arith(an * &bd - bn * &ad, ad * bd);
    }
    Value::num(
        crate::runtime::to_float_value(&l).unwrap_or(0.0)
            - crate::runtime::to_float_value(&r).unwrap_or(0.0),
    )
}

/// Whether `value` is a `Duration`.
// Cost: O(1).
pub(crate) fn is_duration(value: &Value) -> bool {
    instance_duration_raw_value(value).is_some()
}

/// Return the raw stored `value` of a Duration instance (a Rational), if any.
pub(crate) fn instance_duration_raw_value(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Duration") => {
            attributes.as_map().get(crate::sym!("value")).cloned()
        }
        _ => None,
    }
}

/// Build a Duration instance storing the given (already Rational) value.
pub(crate) fn make_duration_from_value(val: Value) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("value".to_string(), val);
    Value::make_instance(crate::sym!("Duration"), attrs)
}

pub(crate) fn instance_datetime_parts(value: &Value) -> Option<DateTimeParts> {
    match value.view() {
        ValueView::Mixin(inner, _) => instance_datetime_parts(inner),
        ValueView::Instance { attributes, .. }
            if temporal_core::is_datetime(&attributes.as_map()) =>
        {
            Some(crate::builtins::methods_0arg::temporal::datetime_attrs(
                &(attributes).as_map(),
            ))
        }
        _ => None,
    }
}

/// `original`, whose fields are `parts`, moved by `nanos` nanoseconds.
// Cost: O(a + l), a = attributes of the instance, l = leap seconds (a table of
// 28).
pub(super) fn shift_datetime(original: &Value, parts: &DateTimeParts, nanos: i128) -> Value {
    let moved = tai_nanos_to_datetime(datetime_to_tai_nanos(parts) + nanos, parts.6);
    rebuild_datetime_like(original, moved)
}

/// Build a new DateTime-shaped instance for an arithmetic result while
/// retaining the operand's concrete class and any subclass attributes.
/// DateTime arithmetic is defined in terms of cloning the receiver, so a
/// `DateTime` subclass (for example `Interval`) must remain that subclass.
fn rebuild_datetime_like(original: &Value, parts: DateTimeParts) -> Value {
    let (year, month, day, hour, minute, second, timezone) = parts;
    let mixin_state = match original.view() {
        ValueView::Mixin(_, mixins) => Some(mixins.clone()),
        _ => None,
    };
    let source = match original.view() {
        ValueView::Mixin(inner, _) => inner.as_ref(),
        _ => original,
    };
    let (class_name, mut attrs) = match source.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => (class_name, attributes.to_map()),
        _ => (crate::sym!("DateTime"), crate::value::AttrMap::new()),
    };
    attrs.insert(crate::sym!("year"), Value::int(year));
    attrs.insert(crate::sym!("month"), Value::int(month));
    attrs.insert(crate::sym!("day"), Value::int(day));
    attrs.insert(crate::sym!("hour"), Value::int(hour));
    attrs.insert(crate::sym!("minute"), Value::int(minute));
    attrs.insert(crate::sym!("second"), second.value().clone());
    attrs.insert(crate::sym!("timezone"), Value::int(timezone));
    attrs.insert(temporal_core::DATETIME_MARK, Value::TRUE);
    // Rakudo builds the sum from the Instant (`self.new($instant, :timezone)`),
    // which does not pass the formatter along: `~($dt + $dur)` is ISO.
    attrs.remove("formatter");
    let rebuilt = Value::make_instance(class_name, attrs);
    match mixin_state {
        Some(mixins) => Value::mixin_with_state(rebuilt, (*mixins).clone()),
        None => rebuilt,
    }
}

pub(crate) fn make_duration_value(secs: f64) -> Value {
    make_duration(secs)
}

pub(crate) fn make_duration(secs: f64) -> Value {
    make_duration_real(&Value::num(secs))
}

/// Build a Duration from a Real number of seconds, stored the way Rakudo
/// stores it: a nanosecond-truncated Rat ([`tai_rat`]).
// Cost: O(d), see [`tai_rat`].
pub(crate) fn make_duration_real(secs: &Value) -> Value {
    make_duration_from_value(tai_rat(secs))
}

/// The TAI seconds an Instant or Duration stores for the Real `secs`: a Rat
/// truncated toward zero to whole nanoseconds, as Rakudo stores them
/// (`Duration.new(1/3).tai` is `333333333/1000000000`). Inf and NaN keep
/// their degenerate Rats (`1/0`, `-1/0`, `0/0`).
// Cost: O(d), d = digits of the operand's numerator and denominator.
pub(crate) fn tai_rat(secs: &Value) -> Value {
    const NANOS: i64 = 1_000_000_000;
    let nanos = match to_big_rat_parts(secs) {
        Some((n, d)) if !d.is_zero() => (n * NANOS) / d,
        Some(_) => return super::rat::real_to_rat(secs),
        None => {
            let f = crate::runtime::to_float_value(secs).unwrap_or(0.0);
            if !f.is_finite() {
                return super::rat::real_to_rat(&Value::num(f));
            }
            match num_bigint::BigInt::from_f64((f * NANOS as f64).trunc()) {
                Some(n) => n,
                None => return super::rat::real_to_rat(&Value::num(f)),
            }
        }
    };
    crate::value::make_big_rat(nanos, num_bigint::BigInt::from(NANOS))
}

/// The TAI seconds of the POSIX timestamp `posix` (a Real), stored as
/// [`tai_rat`] stores them: `Instant.from-posix(1/3)` keeps the exact
/// fraction (to the nanosecond) instead of going through a Num.
// Cost: O(d + log L), d as for [`tai_rat`], L = leap-second table entries.
pub(crate) fn posix_to_tai(posix: &Value, prefer_leap_second: bool) -> Value {
    tai_rat(&tai_from_posix(posix, prefer_leap_second))
}

/// `Rakudo::Internals.tai-from-posix`: the POSIX time `posix` plus the TAI-UTC
/// offset at it, in `posix`'s own numeric type (an Int stays an Int). At the
/// POSIX second a leap second was inserted before, `prefer_leap_second` picks
/// the leap second itself, one TAI second earlier, as rakudo does.
// Cost: O(L), L = leap-second table entries.
pub(crate) fn tai_from_posix(posix: &Value, prefer_leap_second: bool) -> Value {
    let f = crate::runtime::to_float_value(posix).unwrap_or(0.0);
    let mut leap = temporal_core::leap_seconds_at(f.floor() as i64);
    if prefer_leap_second && temporal_core::follows_leap_second(f.floor() as i64) {
        leap -= 1;
    }
    if let ValueView::Int(i) = posix.view()
        && let Some(sum) = i.checked_add(leap)
    {
        return Value::int(sum);
    }
    value_add(posix.clone(), Value::int(leap))
}

/// `a + b` over Real values, exact when both are Rat/Int (as for an Instant
/// or Duration's stored seconds), else in Num — the Real arithmetic of
/// Rakudo's `Instant`/`Duration` operators (`$a.tai + $b`).
// Cost: O(1) for native operands; O(d) for big rationals, d = digits.
pub(crate) fn value_add(a: Value, b: Value) -> Value {
    let (l, r) = crate::runtime::coerce_numeric(a, b);
    if let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r)) {
        return make_big_rat_arith(an * &bd + bn * &ad, ad * bd);
    }
    Value::num(
        crate::runtime::to_float_value(&l).unwrap_or(0.0)
            + crate::runtime::to_float_value(&r).unwrap_or(0.0),
    )
}

/// Whether `value` is an `Int` to rakudo's operator candidates: a `Bool`, an
/// `IntStr`, an enum of Ints and an object of an `Int` subclass are.
// Cost: O(1).
fn is_int_operand(value: &Value) -> bool {
    match value.view() {
        ValueView::Bool(_) | ValueView::Int(_) => true,
        ValueView::Enum { value, .. } => matches!(value.to_value().view(), ValueView::Int(_)),
        ValueView::Mixin(inner, _) => is_int_operand(inner),
        ValueView::Instance { attributes, .. } => {
            crate::value::numeric_payload::numeric_payload_of(&attributes)
                .is_some_and(|payload| matches!(payload.view(), ValueView::Int(_)))
        }
        _ => false,
    }
}

/// The temporal operand `moment` as it stands beside `other`, which is about
/// to be numified: a `Date` is moved only by what is an `Int` before that
/// (`$date + 1`), and is its day count beside anything else (`$date + (1, 2)`).
// Cost: O(1).
pub(crate) fn beside_operand(moment: Value, other: &Value) -> Value {
    if instance_days(&moment).is_some() && !is_int_operand(other) {
        return crate::runtime::coerce_to_numeric(moment);
    }
    moment
}

/// The operands of `+` / `-` as the candidate rakudo picks for them sees them,
/// when one is a `Date`, a `DateTime`, an `Instant` or a `Duration`:
///
/// - `Date` beside an `Int` (a `Bool`, an `IntStr`) moves by days, and two
///   `Date`s subtract as days: both stay as they are.
/// - Beside anything else a `Date` is its day count and a `DateTime` its
///   `Instant` (`$date + 1.5`, `$date + "1"`, `$dt - $date`).
/// - A `DateTime` beside a `Duration` or another `DateTime` has a candidate of
///   its own.
/// - A string, a `Bool` or an allomorph is a number.
///
/// Any other pair is returned unchanged.
// Cost: O(n), n = length of a Str operand to numify; O(1) otherwise.
pub(super) fn numify_beside_temporal(left: Value, right: Value) -> (Value, Value) {
    if !is_temporal_operand(&left) && !is_temporal_operand(&right) {
        return (left, right);
    }
    if super::moment::is_settled_pair(&left, &right) {
        return (left, right);
    }
    let is_date = |v: &Value| instance_days(v).is_some();
    let moves_by_days =
        (is_date(&left) && is_int_operand(&right)) || (is_date(&right) && is_int_operand(&left));
    let both_dates = is_date(&left) && is_date(&right);
    let is_datetime = |v: &Value| instance_datetime_parts(v).is_some();
    let own_datetime_candidate = (is_datetime(&left) || is_datetime(&right))
        && [&left, &right]
            .iter()
            .all(|v| is_datetime(v) || is_duration(v));
    let operand = |v: Value| {
        if is_date(&v) {
            if moves_by_days || both_dates {
                return v;
            }
            return crate::runtime::coerce_to_numeric(v);
        }
        if let Some(parts) = instance_datetime_parts(&v) {
            return if own_datetime_candidate {
                v
            } else {
                instant_of(&parts)
            };
        }
        match v.view() {
            ValueView::Str(_) | ValueView::Bool(_) => crate::runtime::coerce_to_numeric(v),
            ValueView::Mixin(inner, _) if !is_temporal_operand(inner) => {
                crate::runtime::coerce_to_numeric(v)
            }
            // `$duration + set(1, 2)`: a collection is its count.
            ValueView::Nil
            | ValueView::Package(_)
            | ValueView::Array(..)
            | ValueView::Slip(_)
            | ValueView::Seq(_)
            | ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Capture { .. } => crate::runtime::coerce_to_numeric(v),
            _ => v,
        }
    };
    (operand(left), operand(right))
}

/// The `Instant` a `DateTime`'s fields name.
// Cost: O(l), l = leap seconds (a table of 28).
fn instant_of(parts: &DateTimeParts) -> Value {
    let mut attrs = std::collections::HashMap::new();
    let seconds = seconds_of_nanos(datetime_to_tai_nanos(parts));
    attrs.insert("value".to_string(), seconds);
    Value::make_instance(crate::sym!("Instant"), attrs)
}

/// A `DateTime` as the `Real` it is: its `Instant`. Any other value as it is.
// Cost: O(l) for a `DateTime`, l = leap seconds (a table of 28); O(1) otherwise.
pub(crate) fn datetime_as_instant(value: Value) -> Value {
    match instance_datetime_parts(&value) {
        Some(parts) => instant_of(&parts),
        None => value,
    }
}

/// A `DateTime` as an operand of `*`, `/`, `%`, `**` or a prefix `-`: the Num
/// its `Instant` bridges to. Any other value as it is.
// Cost: O(l) for a `DateTime`, l = leap seconds (a table of 28); O(1) otherwise.
pub(crate) fn datetime_as_num(value: Value) -> Value {
    match instance_datetime_parts(&value) {
        Some(parts) => Value::num(seconds_of_nanos(datetime_to_tai_nanos(&parts)).to_f64()),
        None => value,
    }
}
