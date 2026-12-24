//! The second of a `DateTime`, and the moments counted in nanoseconds.
//!
//! Rakudo keeps the second as the Real it was given (`57.182` is a `Rat`,
//! `1.5e0` a `Num`), and counts an `Instant` in whole nanoseconds, so neither
//! goes through a Num here (#23515).

use super::rat_parts::to_big_rat_parts;
use super::temporal_core::{
    LEAP_SECONDS, civil_to_epoch_days, epoch_days_to_civil, leap_seconds_at,
};
use crate::value::{Value, ValueView, make_big_rat, make_big_rat_arith};
use num_bigint::BigInt;
use num_integer::Integer;
use num_traits::{Signed, ToPrimitive, Zero};

/// Nanoseconds in a second.
pub const NANOS: i64 = 1_000_000_000;

/// A `DateTime`'s fields: year, month, day, hour, minute, second and timezone.
pub type DateTimeParts = (i64, i64, i64, i64, i64, Second, i64);

/// The second of a `DateTime`, a defined Real number.
#[derive(Clone, Debug)]
pub struct Second(Value);

impl From<i64> for Second {
    // Cost: O(1).
    fn from(whole: i64) -> Self {
        Second(Value::int(whole))
    }
}

impl Second {
    /// The number `value` holds; anything else counts as 0.
    // Cost: O(1).
    pub fn new(value: Value) -> Self {
        match value.view() {
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..) => Second(value),
            _ => Second::from(0),
        }
    }

    /// The number itself, in the type it was given in.
    // Cost: O(1).
    pub fn value(&self) -> &Value {
        &self.0
    }

    // Cost: O(1) for native values; O(d) for big rationals, d = digits.
    pub fn to_f64(&self) -> f64 {
        self.0.to_f64()
    }

    /// The whole seconds, rounded down.
    // Cost: as `to_f64`.
    pub fn floor(&self) -> i64 {
        if let Some(whole) = self.0.as_int() {
            return whole;
        }
        match to_big_rat_parts(&self.0) {
            Some((n, d)) if !d.is_zero() => n.div_floor(&d).to_i64().unwrap_or(0),
            _ => self.to_f64().floor() as i64,
        }
    }

    // Cost: as `to_f64`.
    pub fn is_whole(&self) -> bool {
        if self.0.as_int().is_some() {
            return true;
        }
        match to_big_rat_parts(&self.0) {
            Some((n, d)) if !d.is_zero() => (n % d).is_zero(),
            _ => self.to_f64().fract() == 0.0,
        }
    }

    /// The nanoseconds past the whole second, truncated.
    // Cost: as `to_f64`.
    fn nanos(&self) -> i64 {
        if self.0.as_int().is_some() {
            return 0;
        }
        match to_big_rat_parts(&self.0) {
            Some((n, d)) if !d.is_zero() => (n.mod_floor(&d) * NANOS / d).to_i64().unwrap_or(0),
            _ => {
                let second = self.to_f64();
                ((second - second.floor()) * NANOS as f64) as i64
            }
        }
    }

    /// The microseconds of the second, rounded to the nearest.
    // Cost: as `to_f64`.
    pub fn micros(&self) -> i64 {
        const MICROS: i64 = 1_000_000;
        match to_big_rat_parts(&self.0) {
            Some((n, d)) if !d.is_zero() => {
                let doubled: BigInt = n * MICROS * 2 + &d;
                doubled.div_floor(&(d * 2)).to_i64().unwrap_or(0)
            }
            _ => (self.to_f64() * MICROS as f64 + 0.5) as i64,
        }
    }

    /// `delta` seconds more, in the same type.
    // Cost: as `to_f64`.
    pub fn plus(&self, delta: i64) -> Self {
        if delta == 0 {
            return self.clone();
        }
        Second(match self.0.view() {
            ValueView::Int(n) => Value::int(n.saturating_add(delta)),
            ValueView::Num(n) => Value::num(n + delta as f64),
            _ => match to_big_rat_parts(&self.0) {
                Some((n, d)) => make_big_rat_arith(n + &d * delta, d),
                None => Value::num(self.to_f64() + delta as f64),
            },
        })
    }
}

impl PartialEq for Second {
    // Cost: as `to_f64`.
    fn eq(&self, other: &Self) -> bool {
        match (to_big_rat_parts(&self.0), to_big_rat_parts(&other.0)) {
            (Some((an, ad)), Some((bn, bd))) => an * bd == bn * ad,
            _ => self.to_f64() == other.to_f64(),
        }
    }
}

impl PartialOrd<i64> for Second {
    // Cost: as `to_f64`.
    fn partial_cmp(&self, other: &i64) -> Option<std::cmp::Ordering> {
        match to_big_rat_parts(&self.0) {
            Some((n, d)) if !d.is_zero() => Some(n.cmp(&(d * *other))),
            _ => self.to_f64().partial_cmp(&(*other as f64)),
        }
    }
}

impl PartialEq<i64> for Second {
    // Cost: as `to_f64`.
    fn eq(&self, other: &i64) -> bool {
        self.partial_cmp(other) == Some(std::cmp::Ordering::Equal)
    }
}

/// The nanoseconds in `seconds` (a Real number), truncated toward zero, as
/// rakudo counts an `Instant` and a `Duration`.
// Cost: O(1) for native values; O(d) for big rationals, d = digits.
pub fn nanos_of(seconds: &Value) -> i128 {
    // Far past any second an `i64` counts, with room to add many of them.
    const LIMIT: i128 = 1 << 110;
    let nanos = match to_big_rat_parts(seconds) {
        Some((n, d)) if !d.is_zero() => {
            let nanos = (n.abs() * NANOS / d).to_i128().unwrap_or(LIMIT);
            if n.is_negative() { -nanos } else { nanos }
        }
        _ => (seconds.to_f64() * NANOS as f64) as i128,
    };
    nanos.clamp(-LIMIT, LIMIT)
}

/// `nanos` as seconds: always a `Rat`, also a whole one.
// Cost: O(1).
pub fn seconds_of_nanos(nanos: i128) -> Value {
    make_big_rat(BigInt::from(nanos), BigInt::from(NANOS))
}

/// The whole POSIX second `parts` are in. A leap second has the number of the
/// second after it.
// Cost: O(1).
pub fn whole_posix(parts: &DateTimeParts) -> i64 {
    let (year, month, day, hour, minute, second, timezone) = parts;
    let days = civil_to_epoch_days(*year, *month, *day);
    let in_day = hour * 3_600 + minute * 60 + second.floor();
    // The year of a huge POSIX time is past what an `i64` counts in seconds.
    days.saturating_mul(86_400)
        .saturating_add(in_day - timezone)
}

/// The TAI second `parts` are in, a leap second told from the one after it.
// Cost: O(l), l = leap seconds (a table of 28).
fn whole_tai(parts: &DateTimeParts) -> i64 {
    let posix = whole_posix(parts);
    posix + leap_seconds_at(posix) - i64::from(parts.5.floor() >= 60)
}

/// The moment of `parts` in TAI nanoseconds.
// Cost: O(l), l = leap seconds (a table of 28).
pub fn datetime_to_tai_nanos(parts: &DateTimeParts) -> i128 {
    i128::from(whole_tai(parts)) * i128::from(NANOS) + i128::from(parts.5.nanos())
}

/// The POSIX second of a TAI second, and whether that is a leap second.
// Cost: O(l), l = leap seconds (a table of 28).
pub fn tai_to_posix(tai: i64) -> (i64, bool) {
    // The first entry is the 1972 base offset, not an inserted leap second.
    for &(threshold, cumulative) in &LEAP_SECONDS[1..] {
        if tai == threshold + (cumulative - 1) {
            return (threshold, true);
        }
    }
    let mut posix = tai;
    for _ in 0..3 {
        posix = tai - leap_seconds_at(posix);
    }
    (posix, false)
}

/// The fields of a TAI second in `timezone`, with a whole second.
// Cost: O(l), l = leap seconds (a table of 28).
fn tai_to_parts(tai: i64, timezone: i64) -> DateTimeParts {
    let (posix, is_leap) = tai_to_posix(tai);
    // The second before a leap one has its day, hour and minute.
    let (year, month, day, hour, minute, second) =
        civil_of_seconds(posix - i64::from(is_leap) + timezone);
    let second = second + i64::from(is_leap);
    (year, month, day, hour, minute, second.into(), timezone)
}

/// The date and time `seconds` after 1970-01-01T00:00:00.
// Cost: O(1).
pub fn civil_of_seconds(seconds: i64) -> (i64, i64, i64, i64, i64, i64) {
    let (year, month, day) = epoch_days_to_civil(seconds.div_euclid(86_400));
    let in_day = seconds.rem_euclid(86_400);
    let minutes = in_day / 60;
    (year, month, day, minutes / 60, minutes % 60, in_day % 60)
}

/// The fields of a moment in `timezone`; its second is a `Rat`, as rakudo's
/// `DateTime.new(Instant)` makes it.
// Cost: O(l), l = leap seconds (a table of 28).
pub fn tai_nanos_to_datetime(nanos: i128, timezone: i64) -> DateTimeParts {
    // Past any date a `DateTime` can name.
    const LIMIT: i128 = (i64::MAX / 4) as i128 * NANOS as i128;
    let nanos = nanos.clamp(-LIMIT, LIMIT);
    let whole = nanos.div_euclid(i128::from(NANOS)) as i64;
    let rest = nanos.rem_euclid(i128::from(NANOS));
    let mut parts = tai_to_parts(whole, timezone);
    let second = i128::from(parts.5.floor()) * i128::from(NANOS) + rest;
    parts.5 = Second(seconds_of_nanos(second));
    parts
}

/// `parts` in another timezone. The second stays as it is where the offsets
/// differ by whole minutes.
// Cost: O(l), l = leap seconds (a table of 28).
pub fn in_timezone(parts: &DateTimeParts, timezone: i64) -> DateTimeParts {
    if timezone == parts.6 {
        return parts.clone();
    }
    let mut moved = tai_to_parts(whole_tai(parts), timezone);
    moved.5 = parts.5.plus(moved.5.floor() - parts.5.floor());
    moved
}

/// The fields of the POSIX time `posix`, a Real number, in `timezone`.
// Cost: O(1) for native values; O(d) for big rationals, d = digits.
pub fn posix_to_datetime(posix: Value, timezone: i64) -> DateTimeParts {
    let local = Second::new(posix).plus(timezone);
    let whole = local.floor();
    let (year, month, day, hour, minute, second) = civil_of_seconds(whole);
    let second = local.plus(second - whole);
    (year, month, day, hour, minute, second, timezone)
}
