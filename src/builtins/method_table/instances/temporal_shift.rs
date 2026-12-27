//! `Date`'s and `DateTime`'s `later` and `earlier` rows (ADR-11276 §9.34), and
//! the helpers the derived-value rows share (`keep_formatter`, the subclass
//! re-bless).
//!
//! The units are the call's named arguments (`.later(:2days, :1hour)`, a
//! `Handler::Named` row) or one positional list of pairs
//! (`.later((:2hours, :30minutes))`, the order of application; a row of arity
//! 1). An instance of a subclass, which has no shape, reaches the same rows
//! through their owner (`runtime/methods_temporal.rs`, ADR-11276 §9.127).

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::builtins::methods_0arg::temporal::{self, Second};
use crate::value::{RuntimeError, Value, ValueView};

const fn row(owner: &'static str, name: &'static str, handler: Handler) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity: 0,
        handler,
        // Rakudo's `*%unit`: every named argument is a unit, and an unknown
        // one fails in the handler (`:3fortnights`).
        flags: RowFlags::ANY_NAMED,
        named: &[],
    }
}

pub(super) static ROWS: &[MethodRow] = &[
    row("Date", "later", Handler::Named(later_row)),
    row("Date", "earlier", Handler::Named(earlier_row)),
    row("DateTime", "later", Handler::Named(later_row)),
    row("DateTime", "earlier", Handler::Named(earlier_row)),
    list_row("Date", "later", later_list_row),
    list_row("Date", "earlier", earlier_list_row),
    list_row("DateTime", "later", later_list_row),
    list_row("DateTime", "earlier", earlier_list_row),
];

/// A row taking the units as one positional list of pairs.
const fn list_row(
    owner: &'static str,
    name: &'static str,
    handler: crate::builtins::method_table::NarrowFn,
) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity: 1,
        handler: Handler::Narrow(handler),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    }
}

fn later_list_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    later_earlier(target, "later", args)
}

fn earlier_list_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    later_earlier(target, "earlier", args)
}

fn later_row(
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    later_earlier(target, "later", named.pairs())
}

fn earlier_row(
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    later_earlier(target, "earlier", named.pairs())
}

/// `later` or `earlier` of a `Date` or `DateTime` instance (a subclass keeps
/// its class), or `None` for any other receiver.
// Cost: O(a + u), a = attributes of the instance, u = unit arguments.
pub(crate) fn later_earlier(
    target: &Value,
    method: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if args.is_empty() && (has_date_attrs(&attributes) || has_datetime_attrs(&attributes)) {
        return Some(Err(RuntimeError::new("No time unit supplied")));
    }
    // Several named units have no defined order of application; Rakudo
    // refuses them and asks for a positional list of pairs instead.
    let named_units = args
        .iter()
        .filter(|a| matches!(a.view(), ValueView::Pair(..)))
        .count();
    if named_units > 1 && (has_date_attrs(&attributes) || has_datetime_attrs(&attributes)) {
        return Some(Err(RuntimeError::new(
            "More than one time unit supplied. Please provide these as a List of\nPairs to indicate order of application if this is intended.",
        )));
    }
    if has_datetime_attrs(&attributes) {
        let parts = temporal::datetime_attrs(&attributes.as_map());
        Some(datetime_later_earlier(parts, args, method).map(|v| {
            rebless_datetime_result(keep_formatter(v, &attributes), class_name, &attributes)
        }))
    } else if has_date_attrs(&attributes) {
        let (year, month, day) = temporal::date_attrs(&attributes.as_map());
        Some(
            date_later_earlier(year, month, day, args, method).map(|v| {
                rebless_date_result(keep_formatter(v, &attributes), class_name, &attributes)
            }),
        )
    } else {
        None
    }
}

/// Read a `:2hours`/`:30minutes`-style adverb argument regardless of Pair
/// flavour (ADR-0021): these adverbs are commonly collected into a list
/// literal (`.later((:2hours, :30minutes))`), which is a positional
/// (`ValuePair`) context, not a call site — the named flavour is not
/// guaranteed. A `Str`-keyed positional Pair is treated identically.
fn temporal_adverb_pair(v: &Value) -> Option<(String, Value)> {
    match v.view() {
        ValueView::Pair(key, value) => Some((key.clone(), value.clone())),
        ValueView::ValuePair(key, value) => match key.view() {
            ValueView::Str(s) => Some((s.to_string(), value.clone())),
            _ => None,
        },
        _ => None,
    }
}

pub(crate) fn has_date_attrs(attributes: &crate::gc::Gc<crate::value::InstanceAttrs>) -> bool {
    attributes.contains_key("year")
        && attributes.contains_key("month")
        && attributes.contains_key("day")
}

pub(crate) fn has_datetime_attrs(attributes: &crate::gc::Gc<crate::value::InstanceAttrs>) -> bool {
    has_date_attrs(attributes)
        && attributes.contains_key("hour")
        && attributes.contains_key("minute")
        && attributes.contains_key("second")
        && attributes.contains_key("timezone")
}

/// Carry the invocant's `:formatter` over to a value derived from it. Rakudo
/// passes `:&!formatter` along in `later`/`earlier`/`truncated-to`/
/// `in-timezone` (and so `utc`/`local`), so the derived value renders through
/// the same formatter -- against its own fields, since nothing is cached.
// Cost: O(a), a = attributes of the result (one copy when a formatter exists).
pub(crate) fn keep_formatter(
    result: Value,
    original_attrs: &crate::gc::Gc<crate::value::InstanceAttrs>,
) -> Value {
    temporal::with_formatter(
        result,
        original_attrs
            .as_map()
            .get(crate::sym!("formatter"))
            .cloned(),
    )
}

pub(crate) fn rebless_datetime_result(
    result: Value,
    target_class_name: crate::symbol::Symbol,
    original_attrs: &crate::gc::Gc<crate::value::InstanceAttrs>,
) -> Value {
    if target_class_name == crate::sym!("DateTime") {
        return result;
    }
    let ValueView::Instance {
        class_name,
        attributes,
        id,
    } = result.view()
    else {
        return result;
    };
    if class_name != crate::sym!("DateTime") {
        return result;
    }
    let merged = (**original_attrs).clone();
    for key in [
        "year", "month", "day", "hour", "minute", "second", "timezone",
    ] {
        if let Some(value) = attributes.as_map().get(key) {
            merged.insert(key.to_string(), value.clone());
        }
    }
    let mut merged_map = (merged).to_map();
    // The result decides the formatter: `.clone(:formatter(Callable))` resets it.
    if !attributes.as_map().contains_key(crate::sym!("formatter")) {
        merged_map.remove("formatter");
    }
    Value::instance_parts(
        target_class_name,
        crate::gc::Gc::new(crate::value::InstanceAttrs::new(
            target_class_name,
            merged_map,
            id,
            true,
        )),
        id,
    )
}

pub(crate) fn rebless_date_result(
    result: Value,
    target_class_name: crate::symbol::Symbol,
    original_attrs: &crate::gc::Gc<crate::value::InstanceAttrs>,
) -> Value {
    if target_class_name == crate::sym!("Date") {
        return result;
    }
    let ValueView::Instance {
        class_name,
        attributes,
        id,
    } = result.view()
    else {
        return result;
    };
    if class_name != crate::sym!("Date") {
        return result;
    }
    let merged = (**original_attrs).clone();
    for key in ["year", "month", "day"] {
        if let Some(value) = attributes.as_map().get(key) {
            merged.insert(key.to_string(), value.clone());
        }
    }
    Value::instance_parts(
        target_class_name,
        crate::gc::Gc::new(crate::value::InstanceAttrs::new(
            target_class_name,
            (merged).to_map(),
            id,
            true,
        )),
        id,
    )
}

/// The count of a `Date` shift: a native int, which takes an Int and nothing
/// else.
// Cost: O(1).
pub(crate) fn native_count(value: &Value) -> Result<i64, RuntimeError> {
    let value = value.deref_container();
    match value.view() {
        ValueView::Package(name) => Err(RuntimeError::new(format!(
            "Cannot unbox a type object ({name}) to int."
        ))),
        // An `IntStr` holds an Int.
        ValueView::Mixin(inner, _) if !inner.is_str_value() => native_count(inner),
        _ => Ok(
            crate::runtime::nqp_native_operand::nqp_native_int_operand(&value)?
                .as_int()
                .unwrap_or_default(),
        ),
    }
}

/// The number of units `earlier` moves by: `-$amount`, so the amount is read as
/// a number whatever it is.
// Cost: O(n), n = length of a Str amount; O(1) otherwise.
fn negated(amount: &Value) -> Result<Value, RuntimeError> {
    let amount = amount.deref_container();
    if let Some(text) = amount.as_str()
        && crate::runtime::str_numeric::parse_raku_str_to_numeric(text.trim()).is_none()
        && !text.trim().is_empty()
    {
        return Err(crate::builtins::methods_0arg::str_numeric_error(text));
    }
    crate::builtins::arith_negate(crate::runtime::coerce_to_numeric(amount))
}

/// The count of a `DateTime` shift by minutes and longer units: `$amount.Int`
/// as a native int.
// Cost: O(n), n = length of a Str amount; O(1) otherwise.
pub(super) fn whole_count(amount: &Value) -> Result<i64, RuntimeError> {
    let amount = amount.deref_container();
    if let ValueView::Package(name) = amount.view() {
        if name == crate::sym!("Int") {
            return native_count(&amount);
        }
        if name == crate::sym!("Str") {
            return Err(crate::runtime::undefined_numeric::wants_defined(
                "Str", "Str", "Int",
            ));
        }
    }
    let number = match amount.as_str() {
        Some(text) if !text.trim().is_empty() => {
            crate::runtime::str_numeric::parse_raku_str_to_numeric(text.trim())
                .ok_or_else(|| crate::builtins::methods_0arg::str_numeric_error(text))?
        }
        _ => crate::runtime::coerce_to_numeric(amount),
    };
    if matches!(number.view(), ValueView::BigInt(_)) {
        return native_count(&number);
    }
    let float = number.to_f64();
    if !float.is_finite() {
        return Err(cannot_convert_to_int(float));
    }
    Ok(float.trunc() as i64)
}

/// The refusal of an infinite amount.
// Cost: O(1).
fn cannot_convert_to_int(amount: f64) -> RuntimeError {
    RuntimeError::typed_msg(
        "X::Numeric::CannotConvert",
        format!(
            "Cannot convert {} to Int",
            Value::num(amount).to_string_value()
        ),
    )
}

/// Date.later / Date.earlier
fn date_later_earlier(
    year: i64,
    month: i64,
    day: i64,
    args: &[Value],
    method: &str,
) -> Result<Value, RuntimeError> {
    let earlier = method != "later";
    let mut y = year;
    let mut m = month;
    let mut d = day;

    let mut apply_pair = |key: &str, value: &Value| -> Result<(), RuntimeError> {
        // The arithmetic is that of native ints: it wraps.
        let amount = if earlier {
            native_count(&negated(value)?)?
        } else {
            native_count(value)?
        };
        match key {
            "day" | "days" => {
                let days = temporal::civil_to_epoch_days(y, m, d).wrapping_add(amount);
                let (ny, nm, nd) = temporal::epoch_days_to_civil(days);
                y = ny;
                m = nm;
                d = nd;
            }
            "week" | "weeks" => {
                let days =
                    temporal::civil_to_epoch_days(y, m, d).wrapping_add(amount.wrapping_mul(7));
                let (ny, nm, nd) = temporal::epoch_days_to_civil(days);
                y = ny;
                m = nm;
                d = nd;
            }
            "month" | "months" => {
                let total_months = (y * 12 + (m - 1)).wrapping_add(amount);
                y = total_months.div_euclid(12);
                m = total_months.rem_euclid(12) + 1;
                let max_d = temporal::days_in_month(y, m);
                if d > max_d {
                    d = max_d;
                }
            }
            "year" | "years" => {
                y = y.wrapping_add(amount);
                let max_d = temporal::days_in_month(y, m);
                if d > max_d {
                    d = max_d;
                }
            }
            _ => {
                return Err(RuntimeError::new(format!(
                    "Cannot use '{amount} {key}' as a unit on a Date"
                )));
            }
        }
        Ok(())
    };

    for arg in args {
        if let Some((key, value)) = temporal_adverb_pair(arg) {
            apply_pair(&key, &value)?;
            continue;
        }
        if let Some(items) = arg.as_list_items() {
            for item in items.iter() {
                if let Some((key, value)) = temporal_adverb_pair(item) {
                    apply_pair(&key, &value)?;
                }
            }
        }
    }
    Ok(temporal::make_date(y, m, d))
}

/// DateTime.later / DateTime.earlier
fn datetime_later_earlier(
    parts: temporal::DateTimeParts,
    args: &[Value],
    method: &str,
) -> Result<Value, RuntimeError> {
    let earlier = method != "later";
    let (mut y, mut m, mut d, mut h, mut mi, mut s, timezone) = parts;

    let clip_non_leap_second = |y: i64, m: i64, d: i64, h: i64, mi: i64, s: &mut Second| {
        if *s < 60 || temporal::validate_datetime(&(y, m, d, h, mi, s.clone(), timezone)).is_ok() {
            return;
        }
        *s = s.plus(-1);
    };

    let mut apply_pair = |key: &str, value: &Value| -> Result<(), RuntimeError> {
        let negative;
        let value = if earlier {
            negative = negated(value)?;
            &negative
        } else {
            value
        };
        match key {
            "second" | "seconds" => {
                if let Some(text) = value.as_str() {
                    whole_count(&Value::str(text.to_string()))?;
                }
                let amount = crate::runtime::coerce_to_numeric(value.clone());
                if !amount.to_f64().is_finite() {
                    return Err(cannot_convert_to_int(amount.to_f64()));
                }
                // The moment is a native int of seconds.
                if amount.to_f64().abs() >= i64::MAX as f64 {
                    return Err(match native_count(&amount) {
                        Err(error) => error,
                        Ok(_) => cannot_convert_to_int(amount.to_f64()),
                    });
                }
                let nanos = temporal::datetime_to_tai_nanos(&(y, m, d, h, mi, s.clone(), timezone));
                let (ny, nm, nd, nh, nmi, ns, _) =
                    temporal::tai_nanos_to_datetime(nanos + temporal::nanos_of(&amount), timezone);
                y = ny;
                m = nm;
                d = nd;
                h = nh;
                mi = nmi;
                s = ns;
            }
            // Minutes and hours move the wall clock (a leap second in between
            // is not counted, as in Rakudo); only `seconds` is Instant-based.
            "minute" | "minutes" | "hour" | "hours" => {
                let amount = whole_count(value)?;
                let (minutes, hours) = if key.starts_with("hour") {
                    (mi, h.wrapping_add(amount))
                } else {
                    let minutes = mi.wrapping_add(amount);
                    (minutes.rem_euclid(60), h + minutes.div_euclid(60))
                };
                let day_shift = hours.div_euclid(24);
                let (ny, nm, nd) = temporal::epoch_days_to_civil(
                    temporal::civil_to_epoch_days(y, m, d) + day_shift,
                );
                y = ny;
                m = nm;
                d = nd;
                h = hours.rem_euclid(24);
                mi = minutes;
                clip_non_leap_second(y, m, d, h, mi, &mut s);
            }
            "day" | "days" => {
                let amount = whole_count(value)?;
                let days = temporal::civil_to_epoch_days(y, m, d).wrapping_add(amount);
                let (ny, nm, nd) = temporal::epoch_days_to_civil(days);
                y = ny;
                m = nm;
                d = nd;
                clip_non_leap_second(y, m, d, h, mi, &mut s);
            }
            "week" | "weeks" => {
                let amount = whole_count(value)?;
                let days =
                    temporal::civil_to_epoch_days(y, m, d).wrapping_add(amount.wrapping_mul(7));
                let (ny, nm, nd) = temporal::epoch_days_to_civil(days);
                y = ny;
                m = nm;
                d = nd;
                clip_non_leap_second(y, m, d, h, mi, &mut s);
            }
            "month" | "months" => {
                let amount = whole_count(value)?;
                let total_months = (y * 12 + (m - 1)).wrapping_add(amount);
                y = total_months.div_euclid(12);
                m = total_months.rem_euclid(12) + 1;
                let max_d = temporal::days_in_month(y, m);
                if d > max_d {
                    d = max_d;
                }
                clip_non_leap_second(y, m, d, h, mi, &mut s);
            }
            "year" | "years" => {
                let amount = whole_count(value)?;
                y = y.wrapping_add(amount);
                let max_d = temporal::days_in_month(y, m);
                if d > max_d {
                    d = max_d;
                }
                clip_non_leap_second(y, m, d, h, mi, &mut s);
            }
            // rakudo leaves the DateTime alone for a unit it does not know
            // (`:sec(5)`, `:min(1)`, `:frobs(2)`), without raising anything.
            _ => {}
        }
        Ok(())
    };

    for arg in args {
        if let Some((key, value)) = temporal_adverb_pair(arg) {
            apply_pair(&key, &value)?;
            continue;
        }
        if let Some(items) = arg.as_list_items() {
            for item in items.iter() {
                if let Some((key, value)) = temporal_adverb_pair(item) {
                    apply_pair(&key, &value)?;
                }
            }
        }
    }
    Ok(temporal::make_datetime((y, m, d, h, mi, s, timezone)))
}
