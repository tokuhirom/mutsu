use crate::value::ValueMap;
use crate::value::{RuntimeError, Value, ValueView};
use std::collections::HashMap;

use crate::value::temporal_core::format_year_part;
pub(crate) use crate::value::temporal_core::{
    LEAP_SECONDS, civil_to_epoch_days, date_attrs, datetime_attrs, datetime_to_posix, daycount,
    epoch_days_to_civil, format_date, format_datetime, instant_to_posix, make_date,
    make_date_with_formatter, posix_to_instant,
};
pub(crate) use crate::value::temporal_second::{
    DateTimeParts, Second, civil_of_seconds, datetime_to_tai_nanos, in_timezone, nanos_of,
    posix_to_datetime, seconds_of_nanos, tai_nanos_to_datetime, tai_to_posix, whole_posix,
};

/// Check if a year is a leap year.
pub fn is_leap_year(year: i64) -> bool {
    (year % 4 == 0 && year % 100 != 0) || year % 400 == 0
}

/// Days in a given month (1-based) for a given year.
pub fn days_in_month(year: i64, month: i64) -> i64 {
    match month {
        1 | 3 | 5 | 7 | 8 | 10 | 12 => 31,
        4 | 6 | 9 | 11 => 30,
        2 => {
            if is_leap_year(year) {
                29
            } else {
                28
            }
        }
        _ => 0,
    }
}

/// Validate a civil date. Returns Ok(()) or an error.
pub fn validate_date(year: i64, month: i64, day: i64) -> Result<(), RuntimeError> {
    if !(1..=12).contains(&month) {
        return Err(make_temporal_out_of_range_error_int(
            "Month", month, "1..12",
        ));
    }
    let max_day = days_in_month(year, month);
    if day < 1 || day > max_day {
        return Err(make_temporal_out_of_range_error_int(
            "Day",
            day,
            &format!("1..{}", max_day),
        ));
    }
    Ok(())
}

/// A rejected `Date`/`DateTime` FIELD (year, month, day, hour, minute).
/// rakudo raises the dedicated `X::Temporal::OutOfRange` for these, so a
/// `CATCH { when X::Temporal::OutOfRange { … } }` written against the
/// documented type actually catches them.
///
/// Deliberately NOT the whole `X::OutOfRange` family in this file: rakudo
/// leaves `Second` (including the leap-second rejection) and
/// `minutes of timezone` as the plain `X::OutOfRange`, because those come out
/// of its signature/`Instant` checks rather than the date-field validator.
/// Verified field by field against `raku` — see `tmp` probes in the PR.
fn make_temporal_out_of_range_error_int(what: &str, got: i64, range: &str) -> RuntimeError {
    make_out_of_range_error_int_as("X::Temporal::OutOfRange", what, got, range)
}

fn make_out_of_range_error_int(what: &str, got: i64, range: &str) -> RuntimeError {
    make_out_of_range_error_int_as("X::OutOfRange", what, got, range)
}

fn make_out_of_range_error_int_as(
    class_name: &str,
    what: &str,
    got: i64,
    range: &str,
) -> RuntimeError {
    let msg = format!("{} out of range. Is: {}, should be in {}", what, got, range);
    let mut attrs = ValueMap::default();
    attrs.insert("what".to_string(), Value::str(what.to_string()));
    attrs.insert("got".to_string(), Value::int(got));
    attrs.insert("range".to_string(), Value::str(range.to_string()));
    attrs.insert("message".to_string(), Value::str(msg));
    RuntimeError::typed(class_name, attrs)
}

fn make_out_of_range_error(what: &str, got: String, range: &str) -> RuntimeError {
    // Parse `got` as an int or fall back to a string value.
    let got_val = got
        .parse::<i64>()
        .map(Value::int)
        .unwrap_or_else(|_| Value::str(got.clone()));
    let msg = format!("{} out of range. Is: {}, should be in {}", what, got, range);
    let mut attrs = ValueMap::default();
    attrs.insert("what".to_string(), Value::str(what.to_string()));
    attrs.insert("got".to_string(), got_val);
    attrs.insert("range".to_string(), Value::str(range.to_string()));
    attrs.insert("message".to_string(), Value::str(msg));
    RuntimeError::typed("X::OutOfRange", attrs)
}

/// X::OutOfRange for a `second` value in `[60, 61)` that is not a legal leap
/// second (wrong time-of-day or not a UTC leap-second insertion day). Raku's
/// own `X::OutOfRange` for this specific rejection carries a `.comment`
/// explaining why -- absent on the plain month/day/hour/minute/second-range
/// rejections above -- along with the usual `.what`/`.got`/`.range`.
fn make_leap_second_out_of_range_error(second: &Second, comment: String) -> RuntimeError {
    let msg = format!(
        "Second out of range. Is: {}, should be in 0..^60; {comment}",
        second.value().to_string_value()
    );
    let mut attrs = ValueMap::default();
    attrs.insert("what".to_string(), Value::str("Second".to_string()));
    attrs.insert("got".to_string(), second.value().clone());
    attrs.insert("range".to_string(), Value::str("0..^60".to_string()));
    attrs.insert("comment".to_string(), Value::str(comment));
    attrs.insert("message".to_string(), Value::str(msg));
    RuntimeError::typed("X::OutOfRange", attrs)
}

fn is_valid_utc_leap_second_day(year: i64, month: i64, day: i64) -> bool {
    // LEAP_SECONDS includes a base offset entry at 1972-01-01 (not a leap second day),
    // so skip it and map thresholds to the preceding UTC date.
    LEAP_SECONDS.iter().skip(1).any(|(threshold, _)| {
        let insertion_day = threshold.div_euclid(86_400) - 1;
        let (y, m, d) = epoch_days_to_civil(insertion_day);
        y == year && m == month && d == day
    })
}

/// Validate full DateTime components, including leap-second legality.
// Cost: O(l), l = leap seconds (a table of 28), for a second from 60 on; O(1)
// otherwise.
pub(crate) fn validate_datetime(parts: &DateTimeParts) -> Result<(), RuntimeError> {
    let (year, month, day, hour, minute, second, _) = parts;
    validate_date(*year, *month, *day)?;
    if !(0..=23).contains(hour) {
        return Err(make_temporal_out_of_range_error_int("Hour", *hour, "0..23"));
    }
    if !(0..=59).contains(minute) {
        return Err(make_temporal_out_of_range_error_int(
            "Minute", *minute, "0..^60",
        ));
    }
    if !(*second >= 0 && *second < 61) {
        let got = second.value().to_string_value();
        return Err(make_out_of_range_error("Second", got, "^61"));
    }
    if *second < 60 {
        return Ok(());
    }

    // Leap second values [60, 61) are only valid at UTC 23:59 on an insertion day.
    let (utc_year, utc_month, utc_day, utc_hour, utc_minute, _) =
        civil_of_seconds(whole_posix(parts) - second.floor());
    if utc_hour != 23 || utc_minute != 59 {
        return Err(make_leap_second_out_of_range_error(
            second,
            "a leap second can occur only at 23:59".to_string(),
        ));
    }
    if !is_valid_utc_leap_second_day(utc_year, utc_month, utc_day) {
        let date = format_date(utc_year, utc_month, utc_day);
        return Err(make_leap_second_out_of_range_error(
            second,
            format!("There is no leap second on UTC {date}"),
        ));
    }
    Ok(())
}

/// Day of week (1=Monday .. 7=Sunday) from epoch days.
pub fn day_of_week(days: i64) -> i64 {
    (days + 3).rem_euclid(7) + 1
}

/// Day of year (1-based).
pub fn day_of_year(year: i64, month: i64, day: i64) -> i64 {
    let mut doy = 0;
    for m in 1..month {
        doy += days_in_month(year, m);
    }
    doy + day
}

/// ISO week number and week year.
/// Returns (week_year, week_number).
pub fn iso_week(year: i64, month: i64, day: i64) -> (i64, i64) {
    let days = civil_to_epoch_days(year, month, day);
    let dow = day_of_week(days); // 1=Mon..7=Sun
    // Thursday of this week
    let thu = days + (4 - dow);
    let (thu_year, _, _) = epoch_days_to_civil(thu);
    // Jan 4 of that year is always in week 1
    let jan4 = civil_to_epoch_days(thu_year, 1, 4);
    let jan4_dow = day_of_week(jan4);
    let week1_mon = jan4 - (jan4_dow - 1);
    let week_number = (thu - week1_mon) / 7 + 1;
    (thu_year, week_number)
}

/// The second an argument of `DateTime.new` or `clone` names: a number as it
/// is, anything else numified.
// Cost: O(1) for a number; O(n) for a string, n = its length.
pub(crate) fn second_of(value: &Value) -> Second {
    match value.view() {
        ValueView::Str(_) | ValueView::Bool(_) | ValueView::Mixin(..) => {
            Second::new(crate::runtime::coerce_to_numeric(value.clone()))
        }
        _ => Second::new(value.clone()),
    }
}

/// Create a DateTime instance.
// Cost: O(1).
pub(crate) fn make_datetime(parts: DateTimeParts) -> Value {
    // Store epoch for backward compat
    let epoch_secs = datetime_to_posix(&parts);
    let (year, month, day, hour, minute, second, timezone) = parts;
    let mut attrs = HashMap::new();
    attrs.insert("year".to_string(), Value::int(year));
    attrs.insert("month".to_string(), Value::int(month));
    attrs.insert("day".to_string(), Value::int(day));
    attrs.insert("hour".to_string(), Value::int(hour));
    attrs.insert("minute".to_string(), Value::int(minute));
    attrs.insert("second".to_string(), second.value().clone());
    attrs.insert("timezone".to_string(), Value::int(timezone));
    attrs.insert("epoch".to_string(), Value::num(epoch_secs));
    Value::make_instance(crate::sym!("DateTime"), attrs)
}

/// Whether `value` is a Date/DateTime carrying a user `:formatter`. Its
/// stringification must go through `Str` (which calls the formatter against
/// this very value); the pure renderer only knows the default ISO format.
// Cost: O(1).
pub fn carries_formatter(value: &Value) -> bool {
    matches!(value.view(), ValueView::Instance { attributes, .. }
        if attributes.contains_key("formatter")
            && attributes.contains_key("year")
            && attributes.contains_key("month")
            && attributes.contains_key("day"))
}

/// Attach an optional formatter to an existing Date or DateTime instance. The
/// formatter is not run here: `Str`/`gist` call it against whichever value
/// they stringify, so a converted or derived value renders its own fields.
pub fn with_formatter(value: Value, formatter: Option<Value>) -> Value {
    let Some(formatter) = formatter else {
        return value;
    };
    let ValueView::Instance {
        class_name,
        attributes,
        id,
    } = value.view()
    else {
        return value;
    };
    let mut updated = attributes.to_map();
    updated.insert("formatter".to_string(), formatter);
    Value::write_back_sharing(&attributes, class_name, updated, id)
}

/// Format a date in one of Raku's `Dateish` orderings (`yyyy-mm-dd`,
/// `mm-dd-yyyy`, `dd-mm-yyyy`, `mm-dd`, `yyyy-mm`), joined by `sep` (default `-`).
pub fn format_date_ordered(order: &str, year: i64, month: i64, day: i64, sep: &str) -> String {
    let y = format_year_part(year);
    let m = format!("{:02}", month);
    let d = format!("{:02}", day);
    match order {
        "mm-dd-yyyy" => format!("{m}{sep}{d}{sep}{y}"),
        "dd-mm-yyyy" => format!("{d}{sep}{m}{sep}{y}"),
        "mm-dd" => format!("{m}{sep}{d}"),
        "yyyy-mm" => format!("{y}{sep}{m}"),
        // "yyyy-mm-dd"
        _ => format!("{y}{sep}{m}{sep}{d}"),
    }
}

/// Build a structured X::Temporal::InvalidFormat error carrying `invalid-str`
/// (the offending input) and `target` (the type being constructed, e.g.
/// 'DateTime' / 'Date').
/// Rakudo's `X::Temporal::InvalidFormat`: `"Invalid <target> string
/// '<invalid-str>'; use <format> instead"`, with all three as attributes.
// Cost: O(n), n = the invalid string's length.
fn temporal_invalid_format_error(invalid_str: &str, target: &str, format: &str) -> RuntimeError {
    let message = format!("Invalid {target} string '{invalid_str}'; use {format} instead");
    let mut attrs = HashMap::new();
    attrs.insert(
        "invalid-str".to_string(),
        Value::str(invalid_str.to_string()),
    );
    attrs.insert("target".to_string(), Value::str(target.to_string()));
    attrs.insert("format".to_string(), Value::str(format.to_string()));
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let ex = Value::make_instance(crate::sym!("X::Temporal::InvalidFormat"), attrs);
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(ex));
    err
}

/// The number `text` writes, when it is digits only and as many as `count`
/// allows.
// Cost: O(n), n = length of the text.
fn digits(text: &str, count: impl std::ops::RangeBounds<usize>) -> Option<i64> {
    if !count.contains(&text.chars().count()) {
        return None;
    }
    text.chars().try_fold(0i64, |number, c| {
        let digit = crate::builtins::unicode::unicode_decimal_digit_value(c)?;
        number.checked_mul(10)?.checked_add(i64::from(digit))
    })
}

/// The year, month and day of `yyyy-mm-dd`, unchecked: a year has four digits
/// or more and may be signed, a month and a day have two.
// Cost: O(n), n = length of the text.
fn date_fields(text: &str) -> Option<(i64, i64, i64)> {
    let (sign, rest) = match text.strip_prefix('-') {
        Some(rest) => (-1, rest),
        None => (1, text.strip_prefix('+').unwrap_or(text)),
    };
    let mut parts = rest.split('-');
    let year = sign * digits(parts.next()?, 4..)?;
    let month = digits(parts.next()?, 2..=2)?;
    let day = digits(parts.next()?, 2..=2)?;
    parts.next().is_none().then_some((year, month, day))
}

/// Parse an ISO 8601 date string (YYYY-MM-DD, -YYYY-MM-DD, +YYYY-MM-DD).
pub fn parse_date_string(s: &str) -> Result<(i64, i64, i64), RuntimeError> {
    let make_err = || temporal_invalid_format_error(s, "Date", "yyyy-mm-dd");

    let (year, month, day) = date_fields(s).ok_or_else(make_err)?;
    validate_date(year, month, day)?;
    Ok((year, month, day))
}

/// Parse an ISO 8601 DateTime string.
/// Supports: YYYY-MM-DDThh:mm:ssZ, YYYY-MM-DDThh:mm:ss+HH:MM, etc.
/// Also supports leading + sign (e.g., +2000-01-01T12:00:00Z).
pub(crate) fn parse_datetime_string(s: &str) -> Result<DateTimeParts, RuntimeError> {
    let make_err = || {
        temporal_invalid_format_error(
            s,
            "DateTime",
            "an ISO 8601 timestamp (yyyy-mm-ddThh:mm:ssZ or yyyy-mm-ddThh:mm:ss+01:00)",
        )
    };

    // Split on T/t. A date-only string (`2023-03-04`) is valid: the time
    // defaults to midnight UTC (`DateTime.new("2023-03-04")` -> ...T00:00:00Z).
    let Some(t_pos) = s.find(['T', 't']) else {
        let (year, month, day) = date_fields(s).ok_or_else(make_err)?;
        validate_date(year, month, day)?;
        return Ok((year, month, day, 0, 0, 0.into(), 0));
    };
    let (date_part, time_tz_with_t) = s.split_at(t_pos);
    let time_tz = &time_tz_with_t[1..];

    let (year, month, day) = date_fields(date_part).ok_or_else(make_err)?;
    validate_date(year, month, day)?;

    // Parse time and timezone
    // Time can end with Z, +HH:MM, -HH:MM, +HHMM, -HHMM, or nothing (implies UTC)
    let (time_part, timezone) = if let Some(stripped) = time_tz
        .strip_suffix('Z')
        .or_else(|| time_tz.strip_suffix('z'))
    {
        (stripped, 0i64)
    } else if let Some(pos) = time_tz.rfind('+') {
        if pos > 0 {
            let tz = parse_tz_offset(&time_tz[pos..]).ok_or_else(make_err)??;
            (&time_tz[..pos], tz)
        } else {
            (time_tz, 0)
        }
    } else if let Some(pos) = time_tz.rfind('-').filter(|pos| *pos > 0) {
        let tz = parse_tz_offset(&time_tz[pos..]).ok_or_else(make_err)??;
        (&time_tz[..pos], tz)
    } else {
        (time_tz, 0)
    };

    let time_parts: Vec<&str> = time_part.split(':').collect();
    let [hour, minute, second] = time_parts[..] else {
        return Err(make_err());
    };
    let hour = digits(hour, 2..=2).ok_or_else(make_err)?;
    let minute = digits(minute, 2..=2).ok_or_else(make_err)?;
    let second = parse_second(second).ok_or_else(make_err)?;

    let parts = (year, month, day, hour, minute, second, timezone);
    validate_datetime(&parts)?;
    Ok(parts)
}

/// The seconds of a timestamp: `05` is an `Int`, `05.50` (or `05,50`) an exact
/// `Rat`. At most twelve digits may follow the point.
// Cost: O(n), n = length of the text.
fn parse_second(text: &str) -> Option<Second> {
    let Some((whole, fraction)) = text.split_once(['.', ',']) else {
        return digits(text, 2..=2).map(Second::from);
    };
    let places = fraction.chars().count() as u32;
    let scale = 10i64.pow(places.min(12));
    let numerator = digits(whole, 2..=2)? * scale + digits(fraction, 1..=12)?;
    Some(Second::new(crate::value::make_rat(numerator, scale)))
}

/// The seconds of a timezone such as `+05:30`, `-0500` or `+09`; `None` when
/// `text` has another shape.
// Cost: O(n), n = length of the text.
fn parse_tz_offset(text: &str) -> Option<Result<i64, RuntimeError>> {
    let (sign, rest) = match text.strip_prefix('-') {
        Some(rest) => (-1, rest),
        None => (1, text.strip_prefix('+')?),
    };
    let (hours, minutes) = match rest.char_indices().nth(2) {
        None => (rest, "00"),
        Some((at, c)) => (&rest[..at], &rest[if c == ':' { at + 1 } else { at }..]),
    };
    let (hours, minutes) = (digits(hours, 2..=2)?, digits(minutes, 2..=2)?);
    if minutes > 59 {
        return Some(Err(make_out_of_range_error_int(
            "minutes of timezone",
            minutes,
            "0..^60",
        )));
    }
    Some(Ok(sign * (hours * 3600 + minutes * 60)))
}

/// Julian Date from DateTime: exact, unless the second is a `Num`.
///
/// Rakudo computes `julian-date` as `modified-julian-date + 2_400_000.5`, and
/// `2_400_000.5` is a `Rat` literal, so the expression stays rational for a
/// rational second.
// Cost: O(l), l = leap seconds (a table of 28).
pub(crate) fn julian_date(parts: &DateTimeParts) -> Result<Value, RuntimeError> {
    crate::builtins::arith_add(
        modified_julian_date(parts)?,
        crate::value::make_rat(4_800_001, 2),
    )
}

/// Modified Julian Date from DateTime: the days since 1858-11-17 plus the
/// [`day_fraction`].
// Cost: O(l), l = leap seconds (a table of 28).
pub(crate) fn modified_julian_date(parts: &DateTimeParts) -> Result<Value, RuntimeError> {
    let (year, month, day, ..) = parts;
    crate::builtins::arith_add(
        Value::int(daycount(*year, *month, *day)),
        day_fraction(parts)?,
    )
}

/// Number of seconds in the given UTC date. Normally 86400, but 86401 on a
/// day where a positive leap second was inserted (the leap second is the
/// final 23:59:60 of that UTC day).
pub fn seconds_in_day(year: i64, month: i64, day: i64) -> i64 {
    // POSIX timestamp for 00:00:00 of the day AFTER (year, month, day).
    let next_day_posix = (civil_to_epoch_days(year, month, day) + 1) * 86_400;
    for &(threshold, _) in LEAP_SECONDS {
        if threshold == next_day_posix {
            return 86_401;
        }
    }
    86_400
}

/// The fraction of the day that has passed: a `Num` for a `Num` second, an
/// exact `Rat` otherwise. A leap-second day has 86401 seconds.
// Cost: O(l), l = leap seconds (a table of 28).
pub(crate) fn day_fraction(parts: &DateTimeParts) -> Result<Value, RuntimeError> {
    let (year, month, day, hour, minute, second, _) = parts;
    crate::builtins::arith_div(
        second.plus(hour * 3_600 + minute * 60).value().clone(),
        Value::int(seconds_in_day(*year, *month, *day)),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_civil_epoch_roundtrip() {
        let test_cases = vec![
            (2000, 1, 1),
            (1970, 1, 1),
            (2024, 2, 29),
            (1969, 12, 31),
            (1, 1, 1),
        ];
        for (y, m, d) in test_cases {
            let days = civil_to_epoch_days(y, m, d);
            let (y2, m2, d2) = epoch_days_to_civil(days);
            assert_eq!(
                (y, m, d),
                (y2, m2, d2),
                "roundtrip failed for {}-{}-{}",
                y,
                m,
                d
            );
        }
    }

    #[test]
    fn test_day_of_week() {
        // 2000-02-28 is Monday (1)
        let days = civil_to_epoch_days(2000, 2, 28);
        assert_eq!(day_of_week(days), 1);
        // 1970-01-01 (epoch) is Thursday (4)
        assert_eq!(day_of_week(0), 4);
    }

    #[test]
    fn test_parse_date_string() {
        assert!(parse_date_string("2010-01-01").is_ok());
        assert!(parse_date_string("malformed").is_err());
        assert!(parse_date_string("2010-00-23").is_err());
        assert!(parse_date_string("2010-13-23").is_err());
        assert!(parse_date_string("1999-02-29").is_err());
        assert!(parse_date_string("2000-02-29").is_ok());
    }
}
