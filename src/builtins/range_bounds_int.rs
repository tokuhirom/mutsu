//! Integer-bound analysis shared by `Range.int-bounds` and `Range.minmax`.
//!
//! Rakudo derives both from the same two facts about a Range's endpoints:
//! whether the range is `is-int` (both endpoints are genuine `Int`s, in which
//! case an excluded end is simply a +1/-1 adjustment), and — when it is not —
//! whether the endpoints still admit integer bounds at all.
//!
//! The integer-bound rule, verified against `raku` v2026.06:
//!
//! * both endpoints must be finite Reals (`1..Inf`, `-Inf..5`, `1..*`,
//!   `NaN..NaN` and `'a'..'z'` have none);
//! * the **lower** endpoint must already be integral — `(1.1..5.2).int-bounds`
//!   is `False`, it is NOT rounded outward;
//! * the lower bound is `min.floor + excludes-min`;
//! * the upper bound is `max.floor`, minus one more when the max is excluded
//!   *and* integral (`1..^5.0` is `(1, 4)` but `1..^5.5` is `(1, 5)`).

use crate::builtins::arith::range::range_bounds;
use crate::builtins::arith::{arith_add, arith_mul, arith_sub};
use crate::value::{Value, ValueView};
use num_traits::Zero;

/// The endpoints of a Range, an enum member as the value it stands for.
// Cost: O(1).
fn numeric_bounds(range_val: &Value) -> Option<(Value, Value, bool, bool)> {
    let (start, end, excl_start, excl_end) = range_bounds(range_val)?;
    Some((
        start.range_endpoint(),
        end.range_endpoint(),
        excl_start,
        excl_end,
    ))
}

/// The i64 Range variants use `i64::MIN`/`i64::MAX` as a sentinel for an open
/// (`-Inf`/`Inf`/`*`) end. The sentinel only means "open" when it appears
/// alone: `int64.Range` is the genuine full-i64 range and has concrete bounds.
fn open_i64_end(range_val: &Value) -> bool {
    match range_val.view() {
        ValueView::Range(s, e)
        | ValueView::RangeExcl(s, e)
        | ValueView::RangeExclStart(s, e)
        | ValueView::RangeExclBoth(s, e) => (s == i64::MIN) ^ (e == i64::MAX),
        _ => false,
    }
}

/// `Range.is-int` in Rakudo's sense: both endpoints are genuine integers.
/// A `Whatever`/infinite end is not one, so `1..*` is not `is-int` here even
/// though the i64 variants store it as `i64::MAX`.
fn endpoints_are_int(range_val: &Value, start: &Value, end: &Value) -> bool {
    if open_i64_end(range_val) {
        return false;
    }
    let is_int = |v: &Value| {
        matches!(
            v.view(),
            ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)
        )
    };
    is_int(start) && is_int(end)
}

/// `Range.is-int`: whether `range_val` is a Range whose endpoints are both
/// genuine integers (`1..*`, `1..Inf` and `*..5` are not). `None` for a value
/// that is not a Range. The one rule `int-bounds` and `minmax` share.
// Cost: O(1).
pub(crate) fn range_is_int(range_val: &Value) -> Option<bool> {
    let (start, end, ..) = numeric_bounds(range_val)?;
    Some(endpoints_are_int(range_val, &start, &end))
}

/// `floor` of a finite Real endpoint, as an `Int`/`BigInt`. `None` for
/// anything without a finite real value (`Inf`, `NaN`, `Whatever`, a `Str`
/// endpoint, a zero-denominator Rat, ...).
fn endpoint_floor(v: &Value) -> Option<Value> {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => Some(v.clone()),
        ValueView::Bool(b) => Some(Value::int(i64::from(b))),
        ValueView::Num(f) => {
            if f.is_finite() {
                num_traits::FromPrimitive::from_f64(f.floor()).map(Value::from_bigint)
            } else {
                None
            }
        }
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => {
            let q = n / d;
            let r = n % d;
            if r != 0 && (n < 0) != (d < 0) {
                Some(Value::int(q - 1))
            } else {
                Some(Value::int(q))
            }
        }
        ValueView::BigRat(n, d) if !d.is_zero() => {
            use num_integer::Integer;
            use num_traits::Signed;
            let (q, r) = n.div_rem(d);
            if !r.is_zero() && n.is_negative() != d.is_negative() {
                Some(Value::bigint(q - 1))
            } else {
                Some(Value::bigint(q))
            }
        }
        _ => None,
    }
}

/// Is this endpoint exactly an integer (so an excluded end shifts the bound)?
fn endpoint_is_integral(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => true,
        ValueView::Num(f) => f.is_finite() && f.floor() == f,
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => n % d == 0,
        ValueView::BigRat(n, d) if !d.is_zero() => (n % d).is_zero(),
        _ => false,
    }
}

fn add_int(v: &Value, delta: i64) -> Value {
    match v.view() {
        ValueView::Int(i) => match i.checked_add(delta) {
            Some(n) => Value::int(n),
            None => Value::bigint(num_bigint::BigInt::from(i) + delta),
        },
        ValueView::BigInt(n) => Value::bigint(n.as_ref() + delta),
        // A `Bool` end is the integer it numifies to (`(True..5).minmax` is `(1 5)`).
        ValueView::Bool(b) => Value::int(i64::from(b) + delta),
        _ => v.clone(),
    }
}

/// `(from, to)` integer bounds of a Range, or `None` when the range has none.
/// Returns `None` for a non-Range value too — callers gate on the type first.
pub(crate) fn range_int_bounds(range_val: &Value) -> Option<(Value, Value)> {
    let (start, end, excl_start, excl_end) = numeric_bounds(range_val)?;
    if open_i64_end(range_val) {
        return None;
    }
    // The lower endpoint is never rounded outward: a fractional min simply has
    // no integer bounds (raku: `(1.1..5.2).int-bounds` is False).
    if !endpoint_is_integral(&start) {
        return None;
    }
    let from = endpoint_floor(&start)?;
    let to = endpoint_floor(&end)?;
    let from = if excl_start { add_int(&from, 1) } else { from };
    let to = if excl_end && endpoint_is_integral(&end) {
        add_int(&to, -1)
    } else {
        to
    };
    Some((from, to))
}

/// `Range.minmax`: the `(min, max)` pair with excluded ends folded in.
///
/// `Err(())` marks the raku error case — a non-`is-int` Range with an excluded
/// end, where the excluded bound cannot be named as a concrete value. Callers
/// turn that into `X::AdHoc: Cannot return minmax on Range with excluded ends`.
pub(crate) fn range_minmax(range_val: &Value) -> Option<Result<(Value, Value), ()>> {
    let (start, end, excl_start, excl_end) = numeric_bounds(range_val)?;
    if endpoints_are_int(range_val, &start, &end) {
        let min = add_int(&start, i64::from(excl_start));
        let max = add_int(&end, -i64::from(excl_end));
        return Some(Ok((min, max)));
    }
    if excl_start || excl_end {
        return Some(Err(()));
    }
    Some(Ok((
        open_end_value(range_val, &start, true),
        open_end_value(range_val, &end, false),
    )))
}

/// Render an endpoint for `minmax`, mapping the i64 open-end sentinel and a
/// `Whatever` end to the infinity they stand for (`(1..Inf).minmax` is
/// `(1, Inf)`, not the raw `i64::MAX`), exactly as `Range.bounds` does.
fn open_end_value(range_val: &Value, endpoint: &Value, is_start: bool) -> Value {
    if matches!(
        endpoint.view(),
        ValueView::Whatever | ValueView::HyperWhatever
    ) {
        return Value::num(if is_start {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        });
    }
    if open_i64_end(range_val) {
        match endpoint.view() {
            ValueView::Int(i64::MIN) if is_start => return Value::num(f64::NEG_INFINITY),
            ValueView::Int(i64::MAX) if !is_start => return Value::num(f64::INFINITY),
            _ => {}
        }
    }
    endpoint.clone()
}

/// The ends of a Range as the values arithmetic on it uses: an open end is
/// the infinity it stands for, an enum member its value.
// Cost: O(1).
pub(crate) fn arith_bounds(range_val: &Value) -> Option<(Value, Value, bool, bool)> {
    let (start, end, excl_start, excl_end) = numeric_bounds(range_val)?;
    Some((
        open_end_value(range_val, &start, true),
        open_end_value(range_val, &end, false),
        excl_start,
        excl_end,
    ))
}

/// The Failure of a positional subscript that is no `Int`: `NaN` or an
/// infinity, alone or in a list of indices (`@a[Inf]`, `@a[0, NaN]`), or a
/// Range that starts at `-Inf` (`@a[-Inf..2]`, `@a[*..2]`). An itemized Range
/// stands for its count, which is no `Int` either. `None` for every other
/// index.
// Cost: O(1), O(k) for a list of k indices.
pub(crate) fn no_int_index_failure(index: &Value) -> Option<Value> {
    let range = index.descalarize();
    let no_int = |value: &Value| match value.view() {
        ValueView::Num(number) if !number.is_finite() => Some(
            crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
                value, number,
            ),
        ),
        _ => None,
    };
    if let ValueView::Array(indices, _) = index.view() {
        return indices.iter().find_map(|index| no_int(index.descalarize()));
    }
    if let Some(failure) = no_int(range) {
        return Some(failure);
    }
    if !range.is_range() {
        return None;
    }
    let (start, ..) = arith_bounds(range)?;
    if !matches!(start.view(), ValueView::Num(f64::NEG_INFINITY)) {
        return None;
    }
    let refused = if matches!(index.view(), ValueView::Scalar(_)) {
        f64::INFINITY
    } else {
        f64::NEG_INFINITY
    };
    Some(
        crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
            &Value::num(refused),
            refused,
        ),
    )
}

/// `Range.sum`, or `None` when the elements have to be added up.
///
/// From a rational start the elements are `first, first + 1, …`, so `n` of them
/// sum to `n * first + n * (n - 1) / 2`. `Num` elements are added one by one:
/// each step rounds.
// Cost: O(b), b = size of the ends in bits.
pub(crate) fn range_sum(range_val: &Value) -> Option<Value> {
    let (start, end, excl_start, excl_end) = arith_bounds(range_val)?;
    let infinity = |v: &Value, f: f64| matches!(v.view(), ValueView::Num(n) if n == f);
    // `<1/0>` is as far away as `Inf`.
    let ends_nowhere = match end.view() {
        ValueView::Rat(n, 0) | ValueView::FatRat(n, 0) => n > 0,
        _ => infinity(&end, f64::INFINITY),
    };
    if infinity(&start, f64::NEG_INFINITY) {
        let sum = if ends_nowhere {
            f64::NAN
        } else {
            f64::NEG_INFINITY
        };
        return Some(Value::num(sum));
    }
    if ends_nowhere {
        let is_finite = match start.view() {
            ValueView::Num(n) => n.is_finite(),
            _ => endpoint_floor(&start).is_some(),
        };
        return is_finite.then(|| Value::num(f64::INFINITY));
    }
    let (first, steps) = if let Some((from, to)) = range_int_bounds(range_val) {
        let steps = arith_sub(to, from.clone());
        (from, steps)
    } else {
        if !matches!(
            start.view(),
            ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..)
        ) {
            return None;
        }
        endpoint_floor(&end)?;
        let first = if excl_start {
            arith_add(start, Value::int(1)).ok()?
        } else {
            start
        };
        let span = arith_sub(end, first.clone());
        let steps = endpoint_floor(&span)?;
        let last_excluded = excl_end && endpoint_is_integral(&span);
        (first, add_int(&steps, -i64::from(last_excluded)))
    };
    let count = add_int(&steps, 1).to_bigint();
    if count <= num_bigint::BigInt::zero() {
        return Some(Value::int(0));
    }
    let pairs = &count * (&count - 1) / 2;
    arith_add(
        arith_mul(first, Value::from_bigint(count)),
        Value::from_bigint(pairs),
    )
    .ok()
}
