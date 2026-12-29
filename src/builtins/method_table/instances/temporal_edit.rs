//! `Date`'s and `DateTime`'s `truncated-to`, `in-timezone`, `local` and `clone`
//! rows (ADR-11276 §9.34, §9.127).
//!
//! The functions take the receiver and read its attributes, so an instance of a
//! subclass (which has no shape) is answered by the same rows through their
//! owner (`runtime/methods_temporal.rs`), and keeps its class through
//! [`rebless_date_result`] / [`rebless_datetime_result`].

use super::temporal_shift::{
    has_date_attrs, has_datetime_attrs, keep_formatter, rebless_date_result,
    rebless_datetime_result,
};
use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::builtins::methods_0arg::temporal;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    super::narrow_row!("Date", "truncated-to", 1, truncated_to_row),
    super::narrow_row!("DateTime", "truncated-to", 1, truncated_to_row),
    super::narrow_row!("DateTime", "in-timezone", 1, in_timezone_row),
    clone_row("Date", date_clone_row),
    clone_row("DateTime", datetime_clone_row),
    MethodRow {
        owner: "DateTime",
        name: "local",
        arity: 0,
        handler: Handler::Interp(local_row),
        flags: RowFlags::NONE,
        named: &[],
    },
];

/// A `clone` row: the overrides are the call's named arguments, every one of
/// them (Rakudo's `clone(*%_)`).
const fn clone_row(
    owner: &'static str,
    handler: crate::builtins::method_table::InterpFn,
) -> MethodRow {
    MethodRow {
        owner,
        name: "clone",
        arity: 0,
        handler: Handler::Interp(handler),
        flags: RowFlags::ANY_NAMED.or(RowFlags::DEFINITE),
        named: &[],
    }
}

/// `clone`, the clone of an object, with the overrides of the attributes its
/// class adds to `Date` or `DateTime` (`$day.clone(:note<b>)`). The fields of
/// the date are already set.
// Cost: O(n), n = named arguments.
fn override_own_attributes(clone: Value, named: &[Value]) -> Value {
    const FIELDS: &[&str] = &[
        "year",
        "month",
        "day",
        "hour",
        "minute",
        "second",
        "timezone",
        "formatter",
    ];
    if let ValueView::Instance { attributes, .. } = clone.view() {
        for arg in named {
            if let ValueView::Pair(key, value) = arg.view()
                && !FIELDS.contains(&key.as_str())
                && attributes.contains_key(key.as_str())
            {
                attributes.insert(key.to_string(), value.clone());
            }
        }
    }
    clone
}

/// `Date.clone(*%overrides)`; a subclass keeps its class and attributes.
// Cost: O(a + n), a = attributes of the instance, n = named arguments, plus one call of a
// callable day.
fn date_clone_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !has_date_attrs(&attributes) || has_datetime_attrs(&attributes) {
        return None;
    }
    let (year, month, day) = temporal::date_attrs(&attributes.as_map());
    let formatter = attributes.as_map().get(crate::sym!("formatter")).cloned();
    let mut overrides = named.pairs().to_vec();
    if let Err(error) = interp.resolve_day_from_end(&mut overrides, (year, month)) {
        return Some(Err(error));
    }
    Some(
        date_clone(year, month, day, formatter, &overrides)
            .map(|v| rebless_date_result(v, class_name, &attributes))
            .map(|v| override_own_attributes(v, &overrides)),
    )
}

/// `DateTime.clone(*%overrides)`; a subclass keeps its class and attributes.
// Cost: O(a + n), a = attributes of the instance, n = named arguments, plus one call of a
// callable day.
fn datetime_clone_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !has_datetime_attrs(&attributes) {
        return None;
    }
    let parts = temporal::datetime_attrs(&attributes.as_map());
    let formatter = attributes.as_map().get(crate::sym!("formatter")).cloned();
    let mut overrides = named.pairs().to_vec();
    if let Err(error) = interp.resolve_day_from_end(&mut overrides, (parts.0, parts.1)) {
        return Some(Err(error));
    }
    Some(
        datetime_clone(parts, formatter, &overrides)
            .map(|v| rebless_datetime_result(v, class_name, &attributes))
            .map(|v| override_own_attributes(v, &overrides)),
    )
}

fn truncated_to_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    truncated_to(target, args)
}

fn in_timezone_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    in_timezone(target, args.first())
}

/// `DateTime.local`: the same moment in the `$*TZ` offset.
fn local_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let tz = interp
        .env()
        .get("*TZ")
        .and_then(|v| v.deref_container().as_int())
        .unwrap_or(0);
    in_timezone(target, Some(&Value::int(tz)))
}

/// `truncated-to($unit)` of a `Date` or `DateTime` instance (a subclass keeps
/// its class), or `None` for any other receiver.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn truncated_to(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if has_datetime_attrs(&attributes) {
        let parts = temporal::datetime_attrs(&attributes.as_map());
        Some(datetime_truncated_to(parts, args).map(|v| {
            rebless_datetime_result(keep_formatter(v, &attributes), class_name, &attributes)
        }))
    } else if has_date_attrs(&attributes) {
        let (year, month, day) = temporal::date_attrs(&attributes.as_map());
        Some(
            date_truncated_to(year, month, day, args).map(|v| {
                rebless_date_result(keep_formatter(v, &attributes), class_name, &attributes)
            }),
        )
    } else {
        None
    }
}

/// 0 for the type object `Int`; any other value as it is.
// Cost: O(1).
fn zero_for_int(value: &Value) -> Value {
    match value.view() {
        ValueView::Package(name) if name == crate::sym!("Int") => Value::int(0),
        _ => value.clone(),
    }
}

/// `in-timezone($offset)` of a `DateTime` instance (no argument keeps the
/// offset), or `None` for any other receiver.
// Cost: O(a), a = attributes of the instance.
pub(crate) fn in_timezone(
    target: &Value,
    offset: Option<&Value>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !has_datetime_attrs(&attributes) {
        return None;
    }
    let mut parts = temporal::datetime_attrs(&attributes.as_map());
    if let Some(offset) = offset {
        // `Int` is 0 here, as every type object but `Str`.
        let offset = match super::temporal_shift::whole_count(&zero_for_int(offset)) {
            Ok(offset) => offset,
            Err(error) => return Some(Err(error)),
        };
        // Leap-second aware: 23:59:60 survives a round trip unchanged.
        parts = temporal::in_timezone(&parts, offset);
    }
    Some(Ok(rebless_datetime_result(
        keep_formatter(temporal::make_datetime(parts), &attributes),
        class_name,
        &attributes,
    )))
}

/// Date.clone with optional overrides.
pub(crate) fn date_clone(
    mut year: i64,
    mut month: i64,
    mut day: i64,
    existing_formatter: Option<Value>,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let mut formatter = existing_formatter;
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view() {
            match key.as_str() {
                "year" => year = value.to_f64() as i64,
                "month" => month = value.to_f64() as i64,
                "day" => day = value.to_f64() as i64,
                // A type object (`:formatter(Callable)`, what `.now.formatter` returns)
                // resets to the default formatter.
                "formatter" => {
                    formatter =
                        (!matches!(value.view(), ValueView::Package(_))).then(|| value.clone());
                }
                _ => {}
            }
        }
    }
    temporal::validate_date(year, month, day)?;
    Ok(temporal::make_date_with_formatter(
        year, month, day, formatter,
    ))
}

/// DateTime.clone with optional overrides.
pub(crate) fn datetime_clone(
    parts: temporal::DateTimeParts,
    existing_formatter: Option<Value>,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let (mut year, mut month, mut day, mut hour, mut minute, mut second, mut timezone) = parts;
    let mut formatter = existing_formatter;
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view() {
            match key.as_str() {
                "year" => year = value.to_f64() as i64,
                "month" => month = value.to_f64() as i64,
                "day" => day = value.to_f64() as i64,
                "hour" => hour = value.to_f64() as i64,
                "minute" => minute = value.to_f64() as i64,
                "second" => second = temporal::second_of(value),
                "timezone" => timezone = value.to_f64() as i64,
                // A type object (`:formatter(Callable)`, what `.now.formatter` returns)
                // resets to the default formatter.
                "formatter" => {
                    formatter =
                        (!matches!(value.view(), ValueView::Package(_))).then(|| value.clone());
                }
                _ => {}
            }
        }
    }
    let parts = (year, month, day, hour, minute, second, timezone);
    temporal::validate_datetime(&parts)?;
    Ok(temporal::with_formatter(
        temporal::make_datetime(parts),
        formatter,
    ))
}

/// The refusal of a unit `truncated-to` does not have. A `Date` has none
/// below the week: it is a whole day already.
// Cost: O(n), n = length of the unit.
fn cannot_truncate(owner: &str, unit: &str) -> RuntimeError {
    RuntimeError::new(format!("Cannot truncate {owner} object to '{unit}'"))
}

/// The unit given to `truncated-to`, a native `str`.
// Cost: O(n), n = length of the unit.
fn unit_name(args: &[Value]) -> Result<String, RuntimeError> {
    let Some(unit) = args.first().map(Value::deref_container) else {
        return Ok(String::new());
    };
    if unit.is_numeric() {
        return Err(crate::runtime::nqp_ops_coerce::cannot_unbox(
            "string", &unit,
        ));
    }
    super::temporal::sep_arg(&unit)
}

/// Date.truncated-to
fn date_truncated_to(
    year: i64,
    month: i64,
    day: i64,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let unit = unit_name(args)?;
    match unit.as_str() {
        "year" | "years" => Ok(temporal::make_date(year, 1, 1)),
        "month" | "months" => Ok(temporal::make_date(year, month, 1)),
        "week" | "weeks" => {
            let days = temporal::civil_to_epoch_days(year, month, day);
            let dow = temporal::day_of_week(days); // 1=Mon..7=Sun
            let monday = days - (dow - 1);
            let (ny, nm, nd) = temporal::epoch_days_to_civil(monday);
            Ok(temporal::make_date(ny, nm, nd))
        }
        _ => Err(cannot_truncate("Date", &unit)),
    }
}

/// DateTime.truncated-to
fn datetime_truncated_to(
    parts: temporal::DateTimeParts,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let (year, month, day, hour, minute, second, timezone) = parts;
    let unit = unit_name(args)?;
    let ((year, month, day), hour, minute, second) = match unit.as_str() {
        "year" | "years" => ((year, 1, 1), 0, 0, 0),
        "month" | "months" => ((year, month, 1), 0, 0, 0),
        "week" | "weeks" => {
            let days = temporal::civil_to_epoch_days(year, month, day);
            let monday = days - (temporal::day_of_week(days) - 1);
            (temporal::epoch_days_to_civil(monday), 0, 0, 0)
        }
        "day" | "days" => ((year, month, day), 0, 0, 0),
        "hour" | "hours" => ((year, month, day), hour, 0, 0),
        "minute" | "minutes" => ((year, month, day), hour, minute, 0),
        "second" | "seconds" => ((year, month, day), hour, minute, second.floor()),
        _ => {
            return Err(cannot_truncate("DateTime", &unit));
        }
    };
    Ok(temporal::make_datetime((
        year,
        month,
        day,
        hour,
        minute,
        second.into(),
        timezone,
    )))
}
