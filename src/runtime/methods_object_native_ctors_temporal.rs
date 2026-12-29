use super::*;
use num_traits::ToPrimitive;
use std::collections::HashMap;

fn string_has_numeric_tz_offset(s: &str) -> bool {
    match s.find(['T', 't']) {
        Some(pos) => {
            let time_part = &s[pos + 1..];
            time_part.contains('+') || time_part.contains('-')
        }
        None => false,
    }
}


/// The Failure of `Date.new` and `DateTime.new` for a call with neither a
/// positional argument nor a `:year` (or `:date`).
// Cost: O(a), a = arguments.
pub(super) fn no_candidate_for_named(class: &str, args: &[Value]) -> Value {
    let names: Vec<String> = args
        .iter()
        .filter_map(|arg| match arg.view() {
            ValueView::Pair(key, _) => Some(key.to_string()),
            _ => None,
        })
        .collect();
    let refusal = RuntimeError::new(if names.is_empty() {
        format!("Cannot call {class}.new with no parameters")
    } else {
        format!(
            "Cannot call {class}.new with these named parameters: {}",
            names.join(" ")
        )
    });
    let exception = HashMap::from([("exception".to_string(), refusal.exception_value())]);
    crate::value::failure_class::new_failure(exception)
}

pub(crate) fn build_native_date(args: &[Value]) -> Result<Value, RuntimeError> {
    use crate::builtins::methods_0arg::temporal;
    let mut year: i64 = 1970;
    let mut month: i64 = 1;
    let mut day: i64 = 1;
    let mut positional = Vec::new();
    let mut has_named = false;
    let mut formatter: Option<Value> = None;
    for arg in args {
        let arg = arg.deref_container();
        if let ValueView::Pair(key, value) = arg.view() {
            let value = value.deref_container();
            match key.as_str() {
                "year" => {
                    year = date_part(&value)?;
                    has_named = true;
                }
                "month" => {
                    month = date_part(&value)?;
                }
                "day" => {
                    day = date_part(&value)?;
                }
                "formatter" => {
                    formatter = Some(value);
                }
                _ => {}
            }
        } else {
            Interpreter::unhandled_failure_error(&arg)?;
            positional.push(arg);
        }
    }
    // `Date.new(<2024>)`: an allomorph is a string first.
    if let [text] = positional.as_mut_slice()
        && crate::value::types::is_plain_allomorph(text)
    {
        *text = Value::str(text.to_string_value());
    }
    // A lone Int, or a year and a month, matches no candidate; the only one of a
    // list or a `*` neither.
    if positional.len() == 2
        || positional.len() > 3
        || matches!(positional.as_slice(), [v] if v.is_numeric() || is_no_moment(v))
    {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::sym!("Date")),
            "new",
            args,
        ));
    }
    // Positional args: a date string, a DateTime/Instant, or y/m/d.
    if let Some(v) = positional.first() {
        match v.view() {
            ValueView::Str(s) if positional.len() == 1 => {
                let (y, m, d) = temporal::parse_date_string(&s)?;
                year = y;
                month = m;
                day = d;
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("DateTime") => {
                let (y, m, d, _, _, _, _) = temporal::datetime_attrs(&attributes.as_map());
                // The source's formatter carries over unless one is given.
                if formatter.is_none() {
                    formatter = attributes.as_map().get(crate::sym!("formatter")).cloned();
                }
                year = y;
                month = m;
                day = d;
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Date") => {
                let (y, m, d) = temporal::date_attrs(&attributes.as_map());
                if formatter.is_none() {
                    formatter = attributes.as_map().get(crate::sym!("formatter")).cloned();
                }
                year = y;
                month = m;
                day = d;
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Instant") => {
                let tai = attributes.as_map().get(crate::sym!("value")).cloned();
                let nanos = temporal::nanos_of(&tai.unwrap_or(Value::int(0)));
                (year, month, day, ..) = temporal::tai_nanos_to_datetime(nanos, 0);
            }
            _ => {
                // y/m/d as Int:D. A type object (e.g. `Date.new(Int, 1, 1)`)
                // matches no candidate — Rakudo dies here rather than
                // coercing to 0 (roast .../multi-no-match.t).
                for comp in positional.iter().take(3) {
                    if matches!(comp.view(), ValueView::Package(_)) {
                        return Err(super::methods_signature_errors::builtin_method_no_match(
                            &Value::package(crate::sym!("Date")),
                            "new",
                            args,
                        ));
                    }
                }
                year = date_part(v)?;
                if let Some(v2) = positional.get(1) {
                    month = date_part(v2)?;
                }
                if let Some(v3) = positional.get(2) {
                    day = date_part(v3)?;
                }
            }
        }
    } else if !has_named {
        return Ok(no_candidate_for_named("Date", args));
    }
    temporal::validate_date(year, month, day)?;
    Ok(temporal::make_date_with_formatter(
        year, month, day, formatter,
    ))
}

/// Whether `value` can stand for no point in time: a `*`, code or a
/// collection.
// Cost: O(1).
fn is_no_moment(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Whatever
            | ValueView::ValuePair(..)
            | ValueView::Array(..) | ValueView::Hash(_) | ValueView::Seq(_)
    ) || value.is_range()
        || is_code(value)
}

/// Whether `value` is code: a block, a routine, a `WhateverCode` or a regex.
// Cost: O(1).
fn is_code(value: &Value) -> bool {
    super::refused_argument::is_code(value) || Interpreter::is_regex_like_value(value)
}

/// The seconds of an epoch given as a `Bool`, an enum's member, a `Complex` or
/// a `Duration`. `None` for every other value.
// Cost: O(1).
fn epoch_seconds(value: &Value) -> Result<Option<Value>, RuntimeError> {
    Ok(match value.view() {
        ValueView::Bool(b) => Some(Value::int(i64::from(b))),
        ValueView::Enum {
            value: crate::value::EnumValue::Int(n),
            ..
        } => Some(Value::int(*n)),
        ValueView::Complex(re, im) if im != 0.0 => {
            return Err(crate::builtins::methods_0arg::complex_not_real_error(
                re, im, "Int", value,
            ));
        }
        ValueView::Complex(re, _) => Some(Value::num(re)),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Duration") => {
            attributes.as_map().get(crate::sym!("value")).cloned()
        }
        _ => None,
    })
}

/// A year, a month or a day as the `Int` it stands for.
// Cost: O(1), plus reading a string.
fn date_part(value: &Value) -> Result<i64, RuntimeError> {
    if is_code(value) || matches!(value.view(), ValueView::Whatever) {
        return Err(super::methods_signature_errors::builtin_method_no_match(value, "Int", &[]));
    }
    Ok(to_int(value))
}

/// `DateTime.new($epoch, :hour(5))`: only a timezone and a formatter go with an
/// epoch, an `Instant` or a `Date`. A string takes any named argument.
// Cost: O(n), n = arguments.
fn refuse_named_beside_epoch(first: &Value, args: &[Value]) -> Result<(), RuntimeError> {
    if matches!(first.view(), ValueView::Str(_)) {
        return Ok(());
    }
    let unexpected: Vec<String> = args
        .iter()
        .filter_map(|arg| match arg.deref_container().view() {
            ValueView::Pair(key, _) if !matches!(key.as_str(), "timezone" | "formatter") => {
                Some(format!("`{key}`"))
            }
            _ => None,
        })
        .collect();
    if unexpected.is_empty() {
        return Ok(());
    }
    if matches!(first.view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("Date"))
    {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::sym!("DateTime")),
            "new",
            args,
        ));
    }
    let plural = if unexpected.len() > 1 { "s" } else { "" };
    Err(RuntimeError::new(format!(
        "Unexpected named parameter{plural} {} passed. Were you trying to use the named parameter \
         form of .new() but accidentally passed one named parameter as a positional?",
        unexpected.join(", ")
    )))
}

/// Build a `DateTime` from `.new` arguments as pure data: parse named
/// (`year`..`second`/`timezone`/`date`/`formatter`) and positional args (a
/// datetime string, a posix epoch as Int/BigInt/Num/Rat, a `Date`/`Instant`,
/// or `y, mo, d, h, mi, s`), validate, and construct the `DateTime`. A
/// `:formatter` is only attached: it runs when the value is stringified.
/// All parsing/validation (`temporal::*`) is self-free.
pub(crate) fn build_native_datetime(args: &[Value]) -> Result<Value, RuntimeError> {
    use crate::builtins::methods_0arg::temporal;
    let mut year: i64 = 1970;
    let mut month: i64 = 1;
    let mut day: i64 = 1;
    let mut hour: i64 = 0;
    let mut minute: i64 = 0;
    let mut second = temporal::Second::from(0);
    let mut timezone: i64 = 0;
    let mut timezone_set = false;
    let mut formatter: Option<Value> = None;
    let mut positional = Vec::new();
    let mut has_named = false;
    for arg in args {
        let arg = arg.deref_container();
        if let ValueView::Pair(key, value) = arg.view() {
            let value = value.deref_container();
            match key.as_str() {
                "year" => {
                    year = date_part(&value)?;
                    has_named = true;
                }
                "month" => {
                    month = date_part(&value)?;
                }
                "day" => {
                    day = date_part(&value)?;
                }
                "hour" => {
                    hour = date_part(&value)?;
                }
                "minute" => {
                    minute = date_part(&value)?;
                }
                "second" => {
                    second = temporal::second_of(&value);
                }
                "timezone" => {
                    timezone = date_part(&value)?;
                    timezone_set = true;
                }
                "date" => {
                    if let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = value.view()
                        && class_name == crate::sym!("Date")
                    {
                        let (y, m, d) = temporal::date_attrs(&attributes.as_map());
                        year = y;
                        month = m;
                        day = d;
                        has_named = true;
                    }
                }
                "formatter" => {
                    // An undefined formatter (`:formatter(Callable)` — e.g.
                    // JSON round-tripping a null formatter) means "no
                    // formatter", same as rakudo.
                    if !matches!(value.view(), ValueView::Package(_) | ValueView::Nil) {
                        formatter = Some(value);
                    }
                }
                _ => {}
            }
        } else {
            Interpreter::unhandled_failure_error(&arg)?;
            positional.push(arg);
        }
    }
    // rakudo's positional candidates take one argument (an epoch, Instant,
    // Str or Date) or six (`$y, $mo, $d, $h, $mi, $s`); any other count
    // matches no candidate.
    if positional.len() > 1 && positional.len() != 6
        || matches!(positional.as_slice(), [v] if is_no_moment(v))
    {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::sym!("DateTime")),
            "new",
            args,
        ));
    }
    if positional.len() == 6 {
        year = date_part(&positional[0])?;
        month = date_part(&positional[1])?;
        day = date_part(&positional[2])?;
        hour = date_part(&positional[3])?;
        minute = date_part(&positional[4])?;
        second = temporal::second_of(&positional[5]);
        has_named = true;
    } else if let Some(v) = positional.first() {
        refuse_named_beside_epoch(v, args)?;
        let seconds = epoch_seconds(v)?;
        let v = seconds.as_ref().unwrap_or(v);
        // A Date is taken by name (`:date`), never by position.
        if is_code(v)
            || v.is_package_value()
            || matches!(v.view(), ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Date" | "DateTime"))
        {
            return Err(super::methods_signature_errors::builtin_method_no_match(
                &Value::package(crate::sym!("DateTime")),
                "new",
                args,
            ));
        }
        match v.view() {
            ValueView::Str(s) => {
                if timezone_set && string_has_numeric_tz_offset(&s) {
                    let message =
                        "DateTime.new(Str): :timezone argument not allowed with a timestamp offset"
                            .to_string();
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("message".to_string(), Value::str(message.clone()));
                    let ex = Value::make_instance(
                        crate::sym!("X::DateTime::TimezoneClash"),
                        attrs,
                    );
                    let mut err = RuntimeError::new(message);
                    err.exception = Some(Box::new(ex));
                    return Err(err);
                }
                let (y, mo, d, h, mi, sec, tz) = temporal::parse_datetime_string(&s)?;
                year = y;
                month = mo;
                day = d;
                hour = h;
                minute = mi;
                second = sec;
                if !timezone_set {
                    timezone = tz;
                }
                has_named = true;
            }
            ValueView::BigInt(epoch) => {
                let total = epoch.as_ref().clone() + num_bigint::BigInt::from(timezone);
                let secs_per_day = num_bigint::BigInt::from(86_400i64);
                let day_secs_big = ((&total % &secs_per_day) + &secs_per_day) % &secs_per_day;
                let epoch_days_big = (&total - &day_secs_big) / &secs_per_day;
                let epoch_days = epoch_days_big.to_i64().ok_or_else(|| {
                    RuntimeError::new("X::DateTime::Range: epoch day out of range".to_string())
                })?;
                let day_secs = day_secs_big.to_i64().ok_or_else(|| {
                    RuntimeError::new("X::DateTime::Range: day second out of range".to_string())
                })?;
                let (y, m, d) = temporal::epoch_days_to_civil(epoch_days);
                year = y;
                month = m;
                day = d;
                hour = day_secs / 3600;
                minute = (day_secs % 3600) / 60;
                second = (day_secs % 60).into();
                has_named = true;
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Date") => {
                let (y, m, d) = temporal::date_attrs(&attributes.as_map());
                if formatter.is_none() {
                    formatter = attributes.as_map().get(crate::sym!("formatter")).cloned();
                }
                year = y;
                month = m;
                day = d;
                hour = 0;
                minute = 0;
                second = 0.into();
                has_named = true;
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Instant") => {
                let val = attributes
                    .as_map()
                    .get(crate::sym!("value"))
                    .cloned()
                    .unwrap_or(Value::int(0));
                let nanos = temporal::nanos_of(&val);
                (year, month, day, hour, minute, second, _) =
                    temporal::tai_nanos_to_datetime(nanos, timezone);
                has_named = true;
            }
            ValueView::Rat(_, 0) | ValueView::FatRat(_, 0) => {
                return Err(RuntimeError::rational_method_divide_by_zero("floor"));
            }
            // Any other real number is its seconds, an allomorph (`<1.5>`) too.
            _ if v.is_numeric() || matches!(v.view(), ValueView::Mixin(..)) => {
                let epoch = temporal::second_of(v).value().clone();
                (year, month, day, hour, minute, second, _) =
                    temporal::posix_to_datetime(epoch, timezone);
                has_named = true;
            }
            _ => {
                return Err(super::methods_signature_errors::builtin_method_no_match(
                    &Value::package(crate::sym!("DateTime")),
                    "new",
                    args,
                ));
            }
        }
    }
    if !has_named {
        return Ok(no_candidate_for_named("DateTime", args));
    }
    let parts = (year, month, day, hour, minute, second, timezone);
    temporal::validate_datetime(&parts)?;
    let dt = temporal::make_datetime(parts);
    Ok(temporal::with_formatter(dt, formatter))
}

/// Build a `Duration` instance from `.new` arguments as pure data: the
/// seconds argument is stored as a `Rational` (matching Rakudo, where
/// `Duration.new(...).tai` is always a `Rat`); `Inf`/`-Inf`/`NaN` map to the
/// degenerate Rats `1/0`/`-1/0`/`0/0`. A non-numeric string argument is an
/// `X::Str::Numeric` error (the one fallible built-in builder).
pub(crate) fn build_native_duration_value(args: &[Value]) -> Result<Value, RuntimeError> {
    let secs = if let Some(arg) = args.first() {
        if let ValueView::Str(s) = arg.view() {
            match s.parse::<f64>() {
                Ok(f) => f,
                Err(_) => {
                    let mut err = RuntimeError::new(format!(
                        "Cannot convert string to number: base-10 number must begin with valid digits or '.' in '{}'",
                        *s
                    ));
                    let mut eattrs = HashMap::new();
                    eattrs.insert("source".to_string(), Value::str(s.to_string()));
                    eattrs.insert("pos".to_string(), Value::int(0));
                    eattrs.insert(
                        "reason".to_string(),
                        Value::str(
                            "base-10 number must begin with valid digits or '.'".to_string(),
                        ),
                    );
                    err.exception = Some(Box::new(Value::make_instance(
                        crate::sym!("X::Str::Numeric"),
                        eattrs,
                    )));
                    return Err(err);
                }
            }
        } else {
            // Counted in nanoseconds, a whole number.
            if let ValueView::Complex(re, im) = arg.view()
                && im != 0.0
            {
                let nanos = Value::complex(re * 1e9, im * 1e9);
                return Err(crate::builtins::methods_0arg::complex_not_real_error(
                    re * 1e9,
                    im * 1e9,
                    "Int",
                    &nanos,
                ));
            }
            to_float_value(arg).unwrap_or(0.0)
        }
    } else {
        0.0
    };
    let val = if secs.is_infinite() {
        if secs > 0.0 {
            Value::rat_raw(1, 0)
        } else {
            Value::rat_raw(-1, 0)
        }
    } else if secs.is_nan() {
        Value::rat_raw(0, 0)
    } else {
        match args.first() {
            Some(v) => crate::builtins::arith::tai_rat(v),
            None => crate::value::make_rat(0, 1),
        }
    };
    let mut attrs = HashMap::new();
    attrs.insert("value".to_string(), val);
    Ok(Value::make_instance(crate::sym!("Duration"), attrs))
}
