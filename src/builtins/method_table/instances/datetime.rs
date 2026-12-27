//! `DateTime`'s own rows (ADR-11276 §9.18): the time of day, the UTC offset,
//! the Julian dates, the coercions and the renderings.
//!
//! The handlers take the instance's attributes, so an instance of a subclass
//! (no shape) is answered by the same rows through their owner (ADR-11276
//! §9.87).

use super::temporal::{reclass, with_attrs, with_attrs_class};
use super::{Handler, MethodRow, RowFlags};
use crate::builtins::methods_0arg::temporal;
use crate::builtins::methods_0arg::temporal_dispatch::gcd_i64;
use crate::value::temporal_core::datetime_attrs;
use crate::value::{AttrMap, RuntimeError, Value, ValueView};
use std::collections::HashMap;

pub(super) static ROWS: &[MethodRow] = &[
    super::narrow_row!("DateTime", "second", 0, second_row),
    super::narrow_row!("DateTime", "timezone", 0, timezone_row),
    super::definite_row!("DateTime", "offset", 0, timezone_row),
    super::definite_row!("DateTime", "offset-in-hours", 0, offset_in_hours_row),
    super::definite_row!("DateTime", "offset-in-minutes", 0, offset_in_minutes_row),
    super::definite_row!("DateTime", "whole-second", 0, whole_second_row),
    super::definite_row!("DateTime", "hh-mm-ss", 0, hh_mm_ss_row),
    posix_row(0),
    posix_row(1),
    super::definite_row!("DateTime", "utc", 0, utc_row),
    super::definite_row!("DateTime", "julian-date", 0, julian_date_row),
    super::definite_row!(
        "DateTime",
        "modified-julian-date",
        0,
        modified_julian_date_row
    ),
    super::definite_row!("DateTime", "day-fraction", 0, day_fraction_row),
    super::narrow_row!("DateTime", "Date", 0, to_date_row),
    super::narrow_row!("DateTime", "DateTime", 0, to_datetime_row),
    super::definite_row!("DateTime", "Instant", 0, instant_row),
    super::narrow_row!("DateTime", "Numeric", 0, instant_row),
    super::narrow_row!("DateTime", "Real", 0, instant_row),
    super::narrow_row!("DateTime", "WHICH", 0, which_row),
    super::narrow_row!("DateTime", "raku", 0, raku_row),
    super::narrow_row!("DateTime", "Str", 0, str_row),
    super::narrow_row!("DateTime", "gist", 0, str_row),
];

/// `DateTime.second`: the number the value was made with, in its own type.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn second(attributes: &AttrMap) -> Value {
    datetime_attrs(attributes).5.value().clone()
}

/// `DateTime.timezone` (and `offset`): the offset from UTC in seconds.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn timezone(attributes: &AttrMap) -> Value {
    Value::int(datetime_attrs(attributes).6)
}

/// The exact `Rat` `timezone / divisor`.
fn offset_in(attributes: &AttrMap, divisor: i64) -> Value {
    let timezone = datetime_attrs(attributes).6;
    let gcd = gcd_i64(timezone.abs(), divisor).max(1);
    Value::rat_raw(timezone / gcd, divisor / gcd)
}

/// `DateTime.offset-in-hours`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn offset_in_hours(attributes: &AttrMap) -> Value {
    offset_in(attributes, 3600)
}

/// `DateTime.offset-in-minutes`: a `Rat`, a whole one included.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn offset_in_minutes(attributes: &AttrMap) -> Value {
    offset_in(attributes, 60)
}

/// `DateTime.whole-second`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn whole_second(attributes: &AttrMap) -> Value {
    Value::int(datetime_attrs(attributes).5.floor())
}

/// `DateTime.hh-mm-ss`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn hh_mm_ss(attributes: &AttrMap) -> Value {
    let (_, _, _, hour, minute, second, _) = datetime_attrs(attributes);
    Value::str(format!("{:02}:{:02}:{:02}", hour, minute, second.floor()))
}

/// `DateTime.posix($ignore-timezone?, :$real)`: the seconds since the epoch, of
/// the wall-clock time read as UTC when `$ignore-timezone` is true, with the
/// second as it is under `:real`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn posix_of(attributes: &AttrMap, ignore_timezone: bool, real: bool) -> Value {
    let mut parts = datetime_attrs(attributes);
    if ignore_timezone {
        parts.6 = 0;
    }
    let posix = temporal::whole_posix(&parts);
    if !real {
        return Value::int(posix);
    }
    let second = &parts.5;
    second.plus(posix - second.floor()).value().clone()
}

/// A `posix` row taking `arity` positional arguments (none, or
/// `$ignore-timezone`) and the `:real` adverb.
const fn posix_row(arity: u8) -> MethodRow {
    MethodRow {
        owner: "DateTime",
        name: "posix",
        arity,
        handler: Handler::Named(posix_handler),
        flags: RowFlags::DEFINITE_MULTI,
        named: &["real"],
    }
}

fn posix_handler(
    target: &Value,
    args: &[Value],
    named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ignore_timezone = args.first().is_some_and(Value::truthy);
    let real = named.get("real").is_some_and(|v| v.truthy());
    with_attrs(target, |attributes| {
        posix_of(attributes, ignore_timezone, real)
    })
}

/// `DateTime.utc` (`in-timezone(0)`): the same instant at offset zero, keeping
/// the formatter. Leap-second aware: `19:59:60-04:00` is `23:59:60Z`.
// Cost: O(a + l), a = attributes of the instance, l = leap seconds (a table of
// 28).
pub(crate) fn utc(attributes: &AttrMap, class: &str) -> Value {
    reclass(
        temporal::with_formatter(
            temporal::make_datetime(utc_parts(attributes)),
            attributes.get("formatter").cloned(),
        ),
        class,
    )
}

/// The components of the instant in UTC, which is what the Julian dates
/// count from.
fn utc_parts(attributes: &AttrMap) -> temporal::DateTimeParts {
    temporal::in_timezone(&datetime_attrs(attributes), 0)
}

/// `DateTime.julian-date`: of the instant in UTC, exact unless the second
/// is a `Num`.
// Cost: O(a + l), a = attributes of the instance, l = leap seconds (a table of
// 28).
pub(crate) fn julian_date(attributes: &AttrMap) -> Result<Value, RuntimeError> {
    temporal::julian_date(&utc_parts(attributes))
}

/// `DateTime.modified-julian-date`: of the instant in UTC, exact unless the second
/// is a `Num`.
// Cost: O(a + l), a = attributes of the instance, l = leap seconds (a table of
// 28).
pub(crate) fn modified_julian_date(attributes: &AttrMap) -> Result<Value, RuntimeError> {
    temporal::modified_julian_date(&utc_parts(attributes))
}

/// `DateTime.day-fraction`: the fraction of the local day, exact unless the
/// second is a `Num`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn day_fraction(attributes: &AttrMap) -> Result<Value, RuntimeError> {
    temporal::day_fraction(&datetime_attrs(attributes))
}

/// `DateTime.Date`: the local date.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn to_date(attributes: &AttrMap) -> Value {
    let (year, month, day, ..) = datetime_attrs(attributes);
    temporal::make_date(year, month, day)
}

/// `DateTime.DateTime`: the value itself, formatter included.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn to_datetime(attributes: &AttrMap) -> Value {
    temporal::with_formatter(
        temporal::make_datetime(datetime_attrs(attributes)),
        attributes.get("formatter").cloned(),
    )
}

/// `DateTime.Instant` (and `Numeric`, `Real`): the `Instant` the value names.
// Cost: O(a + l), a = attributes of the instance, l = leap seconds (a table of
// 28).
pub(crate) fn instant(attributes: &AttrMap) -> Value {
    let nanos = temporal::datetime_to_tai_nanos(&datetime_attrs(attributes));
    let mut attrs = HashMap::new();
    attrs.insert("value".to_string(), temporal::seconds_of_nanos(nanos));
    Value::make_instance(crate::sym!("Instant"), attrs)
}

/// `DateTime.WHICH`: a `ValueObjAt` naming the value by its ISO 8601 form.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn which(attributes: &AttrMap, class: &str) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert(
        "WHICH".to_string(),
        Value::str(format!(
            "{class}|{}",
            temporal::format_datetime(&datetime_attrs(attributes))
        )),
    );
    Value::make_instance(crate::sym!("ValueObjAt"), attrs)
}

/// `DateTime.raku`: the numeric-argument constructor call, the second as it
/// stringifies and a non-UTC offset as a trailing `:timezone(N)`.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn raku(attributes: &AttrMap, class: &str) -> Value {
    let class = crate::value::user_facing_type_name(class);
    let (year, month, day, hour, minute, second, timezone) = datetime_attrs(attributes);
    let second = second.value().to_string_value();
    let mut text = format!("{class}.new({year},{month},{day},{hour},{minute},{second}");
    if timezone != 0 {
        text.push_str(&format!(",:timezone({timezone})"));
    }
    text.push(')');
    Value::str(text)
}

/// `DateTime.Str` (and `gist`): the ISO 8601 form. A value made with a
/// `:formatter` is rendered by running that Callable, which only the
/// interpreter can do, so it answers `None` and takes the interpreter's path.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn str_of(attributes: &AttrMap) -> Option<Value> {
    if attributes.contains_key("formatter") {
        return None;
    }
    Some(Value::str(temporal::format_datetime(&datetime_attrs(
        attributes,
    ))))
}

macro_rules! class_row_fns {
    ($($row:ident => $handler:ident),* $(,)?) => {
        $(
            fn $row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
                with_attrs_class(target, $handler)
            }
        )*
    };
}

/// `DateTime.utc`: a subclass instance keeps its class and attributes, as
/// Rakudo's `in-timezone(0)` clone does.
fn utc_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    let result = utc(&attributes.as_map(), "DateTime");
    Some(Ok(super::temporal_shift::rebless_datetime_result(
        result,
        class_name,
        &attributes,
    )))
}

class_row_fns! {
    which_row => which,
    raku_row => raku,
}

macro_rules! attr_row_fns {
    ($($row:ident => $handler:ident),* $(,)?) => {
        $(
            fn $row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
                with_attrs(target, $handler)
            }
        )*
    };
}

attr_row_fns! {
    second_row => second,
    timezone_row => timezone,
    offset_in_hours_row => offset_in_hours,
    offset_in_minutes_row => offset_in_minutes,
    whole_second_row => whole_second,
    hh_mm_ss_row => hh_mm_ss,
    to_date_row => to_date,
    to_datetime_row => to_datetime,
    instant_row => instant,
}

/// A row for a handler that can fail.
macro_rules! fallible_row_fns {
    ($($row:ident => $handler:ident),* $(,)?) => {
        $(
            fn $row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
                match target.view() {
                    ValueView::Instance { attributes, .. } => Some($handler(&attributes.as_map())),
                    _ => None,
                }
            }
        )*
    };
}

fallible_row_fns! {
    day_fraction_row => day_fraction,
    julian_date_row => julian_date,
    modified_julian_date_row => modified_julian_date,
}

fn str_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Instance { attributes, .. } => str_of(&attributes.as_map()).map(Ok),
        _ => None,
    }
}
