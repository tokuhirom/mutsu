//! Sequences over exact numbers too large or too fine for a `Num`:
//! `2**70, 2**71 ... 2**73`, `$a, $a - 0.25 ... $a - 1` for a big `$a`,
//! `1/3**30, 1/3**29, 1/3**28 ... 1`. `eval_sequence` deduces a pattern with
//! `f64` gaps and ratios, which such seeds overflow or round away; here the
//! step, the ratio and every comparison with the endpoint are exact.

use super::*;
use crate::builtins::arith::{arith_add, arith_div, arith_mul, arith_sub};
use crate::runtime::compare_values;
use crate::value::seq_gen::{EndpointKind, SeqMode};

/// The integers a `Num` holds exactly end here.
const NUM_EXACT: u64 = 1 << 53;
/// Two fractions with larger denominators can lie closer together than the
/// tolerance of the `f64` deduction.
const FINE_DENOMINATOR: u64 = 1_000_000;

/// What the seeds of an exact sequence make of it.
pub(super) enum ExactStart {
    /// The terms the seeds stand for, and how the ones after them follow.
    Runs(Vec<Value>, SeqMode),
    /// The first term is already past the endpoint: only these are left.
    Ended(Vec<Value>),
}

/// Whether `v` is an exact number with a value (`1/0` has none).
// Cost: O(1).
fn is_exact(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => true,
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d != 0,
        ValueView::BigRat(_, d) => d.sign() != num_bigint::Sign::NoSign,
        _ => false,
    }
}

/// Whether `f64` arithmetic on `v` may lose a part of it.
// Cost: O(1).
fn needs_exact(v: &Value) -> bool {
    match v.view() {
        ValueView::BigInt(_) | ValueView::BigRat(..) | ValueView::FatRat(..) => true,
        ValueView::Int(i) => i.unsigned_abs() > NUM_EXACT,
        ValueView::Rat(n, d) => {
            n.unsigned_abs() > NUM_EXACT || d.unsigned_abs() > FINE_DENOMINATOR
        }
        _ => false,
    }
}

/// `b / a`, an `Int` where the quotient of two `Int`s or `Rat`s is whole.
// Cost: O(b), b = bits of the operands.
fn exact_ratio(a: &Value, b: &Value) -> Option<Value> {
    let ratio = arith_div(b.clone(), a.clone()).ok()?;
    match ratio.view() {
        ValueView::Rat(n, 1) => Some(Value::int(n)),
        _ => Some(ratio),
    }
}

/// Whether `next`, which follows `last`, lies beyond `end`. A sequence of
/// alternating signs passes it where the distance from zero does.
// Cost: O(b), b = bits of the operands.
pub(super) fn exact_term_is_past(mode: &SeqMode, last: &Value, next: &Value, end: &Value) -> bool {
    let zero = Value::int(0);
    match mode {
        SeqMode::ExactStep(step) => {
            let order = compare_values(next, end);
            if compare_values(step, &zero) > 0 {
                order > 0
            } else {
                order < 0
            }
        }
        SeqMode::ExactRatio(ratio) if compare_values(ratio, &zero) > 0 => {
            let order = compare_values(next, end);
            if compare_values(ratio, &Value::int(1)) > 0 {
                order > 0
            } else {
                order < 0
            }
        }
        SeqMode::ExactRatio(_) => {
            let size = |v: &Value| {
                if compare_values(v, &zero) < 0 {
                    arith_sub(zero.clone(), v.clone())
                } else {
                    v.clone()
                }
            };
            let end = size(end);
            compare_values(&size(last), &end) == -compare_values(&size(next), &end)
        }
        _ => false,
    }
}

/// The start of the sequence `seeds ... end` when its seeds are exact numbers
/// and a `Num` would lose a part of one. `None` leaves it to the general
/// deduction.
// Cost: O(n), n = number of seeds.
pub(super) fn exact_sequence_start(
    seeds: &[Value],
    end: Option<&EndpointKind>,
) -> Option<ExactStart> {
    if !seeds.iter().all(is_exact) {
        return None;
    }
    let limit = match end {
        Some(EndpointKind::Value(v)) if is_exact(v) || matches!(v.view(), ValueView::Num(n) if !n.is_nan()) => {
            Some(v)
        }
        Some(EndpointKind::Value(_)) => return None,
        _ => None,
    };
    if !seeds.iter().any(needs_exact) {
        return None;
    }
    // The last three seeds decide; the ones before them are terms as written.
    let (before, pattern) = seeds.split_at(seeds.len().saturating_sub(3));
    let first = pattern.first()?;
    let mode = match pattern {
        // A lone seed counts towards the endpoint.
        [a] => {
            let down = limit.is_some_and(|end| compare_values(a, end) > 0);
            SeqMode::ExactStep(Value::int(if down { -1 } else { 1 }))
        }
        [a, b] => SeqMode::ExactStep(arith_sub(b.clone(), a.clone())),
        [a, b, c] => {
            let step = arith_sub(b.clone(), a.clone());
            let zero = Value::int(0);
            if compare_values(&step, &arith_sub(c.clone(), b.clone())) == 0 {
                SeqMode::ExactStep(step)
            } else if pattern.iter().all(|v| compare_values(v, &zero) != 0)
                && let (Some(ratio), Some(next)) = (exact_ratio(a, b), exact_ratio(b, c))
                && compare_values(&ratio, &next) == 0
            {
                SeqMode::ExactRatio(ratio)
            } else {
                SeqMode::Undeducible(pattern.to_vec())
            }
        }
        _ => return None,
    };
    if matches!(mode, SeqMode::Undeducible(_)) {
        return Some(ExactStart::Runs(seeds.to_vec(), mode));
    }
    let mut terms = before.to_vec();
    let alternates = matches!(&mode, SeqMode::ExactRatio(r) if compare_values(r, &Value::int(0)) < 0);
    if let Some(end) = limit
        && !alternates
        && exact_term_is_past(&mode, first, first, end)
    {
        return Some(ExactStart::Ended(terms));
    }
    // Every term after the first is computed, and has the type that gives.
    let mut last = first.clone();
    terms.push(last.clone());
    for _ in 1..pattern.len() {
        let next = exact_next(&mode, &last)?;
        if let Some(end) = limit
            && exact_term_is_past(&mode, &last, &next, end)
        {
            return Some(ExactStart::Ended(terms));
        }
        terms.push(next.clone());
        last = next;
    }
    Some(ExactStart::Runs(terms, mode))
}

/// The term after `last`.
// Cost: O(b^2), b = bits of the operands.
pub(super) fn exact_next(mode: &SeqMode, last: &Value) -> Option<Value> {
    match mode {
        SeqMode::ExactStep(step) => arith_add(last.clone(), step.clone()).ok(),
        SeqMode::ExactRatio(ratio) => Some(arith_mul(last.clone(), ratio.clone())),
        _ => None,
    }
}
