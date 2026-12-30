//! The core moments: an object that is exactly a `Date`, a `DateTime`, an
//! `Instant` or a `Duration`, with no role mixed in. Rakudo has operator
//! candidates for them that read the fields, so neither an object's
//! `Numeric`, `Real` nor `Bridge` is asked.

use super::rat::to_big_rat_parts;
use super::temporal::{instance_datetime_parts, instance_days};
use crate::value::temporal_second::datetime_to_tai_nanos;
use crate::value::{Value, ValueView};
use num_traits::Signed;
use std::cmp::Ordering;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Moment {
    Date,
    DateTime,
    Instant,
    Duration,
}

impl Moment {
    // Cost: O(1).
    fn of(value: &Value) -> Option<Moment> {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return None;
        };
        if class_name == crate::sym!("Date") {
            Some(Moment::Date)
        } else if class_name == crate::sym!("DateTime") {
            Some(Moment::DateTime)
        } else if class_name == crate::sym!("Instant") {
            Some(Moment::Instant)
        } else if class_name == crate::sym!("Duration") {
            Some(Moment::Duration)
        } else {
            None
        }
    }
}

/// Whether `+` and `-` read `left` and `right` as they stand: two moments that
/// have a candidate of their own, or a moment beside a number it is moved by.
// Cost: O(1).
pub(crate) fn is_settled_pair(left: &Value, right: &Value) -> bool {
    use Moment::{DateTime, Duration, Instant};
    let moved_by = |moment: Moment, number: &Value| match number.view() {
        ValueView::Int(_) => moment != DateTime,
        // `now - Inf` is refused, elsewhere.
        ValueView::Num(n) => n.is_finite() && matches!(moment, Instant | Duration),
        ValueView::Rat(_, d) => d != 0 && matches!(moment, Instant | Duration),
        _ => false,
    };
    match (Moment::of(left), Moment::of(right)) {
        (Some(l), Some(r)) => {
            l == r
                || matches!(
                    (l, r),
                    (Instant | DateTime, Duration) | (Duration, Instant | DateTime)
                )
        }
        (Some(l), None) => moved_by(l, right),
        (None, Some(r)) => moved_by(r, left),
        (None, None) => false,
    }
}

/// The order of two moments of one class, or of a `Duration` and a number;
/// `Some(None)` is an unordered pair, `None` anything else. Two `Duration`s,
/// and a `Duration` and a number, compare as `Num`s; the others exactly.
// Cost: O(d + l), d = digits of an `Instant`'s seconds, l = leap seconds (a
// table of 28).
pub(crate) fn order(left: &Value, right: &Value) -> Option<Option<Ordering>> {
    let (l, r) = (Moment::of(left), Moment::of(right));
    match (l, r) {
        (Some(Moment::Date), Some(Moment::Date)) => {
            Some(Some(instance_days(left)?.cmp(&instance_days(right)?)))
        }
        (Some(Moment::DateTime), Some(Moment::DateTime)) => {
            let nanos = |v: &Value| Some(datetime_to_tai_nanos(&instance_datetime_parts(v)?));
            Some(Some(nanos(left)?.cmp(&nanos(right)?)))
        }
        (Some(Moment::Instant), Some(Moment::Instant)) => {
            seconds_order(&seconds(left)?, &seconds(right)?).map(Some)
        }
        (Some(Moment::Duration), Some(Moment::Duration))
        | (Some(Moment::Duration), None)
        | (None, Some(Moment::Duration)) => Some(num_of(left)?.partial_cmp(&num_of(right)?)),
        _ => None,
    }
}

/// The seconds an `Instant` or a `Duration` holds.
// Cost: O(1).
fn seconds(value: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    attributes.as_map().get(crate::sym!("value")).cloned()
}

/// A `Duration` or a plain number as a finite `Num`.
// Cost: O(d), d = digits of a `Duration`'s seconds.
fn num_of(value: &Value) -> Option<f64> {
    let num = match value.view() {
        ValueView::Int(n) => n as f64,
        ValueView::Num(n) => n,
        ValueView::Rat(..) => value.to_f64(),
        ValueView::Instance { .. } => seconds(value)?.to_f64(),
        _ => return None,
    };
    num.is_finite().then_some(num)
}

/// The order of two rationals; `None` when one is no finite number.
// Cost: O(1) for denominators and numerators of a machine word, else O(d), d =
// their digits.
fn seconds_order(left: &Value, right: &Value) -> Option<Ordering> {
    if let (ValueView::Rat(an, ad), ValueView::Rat(bn, bd)) = (left.view(), right.view())
        && ad > 0
        && bd > 0
    {
        return Some((an as i128 * bd as i128).cmp(&(bn as i128 * ad as i128)));
    }
    let ((an, ad), (bn, bd)) = (to_big_rat_parts(left)?, to_big_rat_parts(right)?);
    (ad.is_positive() && bd.is_positive()).then(|| (an * bd).cmp(&(bn * ad)))
}
