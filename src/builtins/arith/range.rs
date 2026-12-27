//! Range-arithmetic helpers: the ends of a Range, and `Range op Real`.

use crate::value::{Value, ValueView};

/// Extract `(start, end, excl_start, excl_end)` from any Range variant
/// (the int-endpoint variants or a `GenericRange`). Returns `None` for
/// non-Range values.
pub(crate) fn range_bounds(range_val: &Value) -> Option<(Value, Value, bool, bool)> {
    Some(match range_val.view() {
        ValueView::Range(a, b) => (Value::int(a), Value::int(b), false, false),
        ValueView::RangeExcl(a, b) => (Value::int(a), Value::int(b), false, true),
        ValueView::RangeExclStart(a, b) => (Value::int(a), Value::int(b), true, false),
        ValueView::RangeExclBoth(a, b) => (Value::int(a), Value::int(b), true, true),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => (
            start.as_ref().clone(),
            end.as_ref().clone(),
            excl_start,
            excl_end,
        ),
        _ => return None,
    })
}

/// The number a `Range` operator takes beside its Range: a real number, an
/// allomorph by its number. `None` for anything else, with which the Range
/// numifies instead.
// Cost: O(1).
fn real_operand(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Bool(_) => Some(value.clone()),
        ValueView::Scalar(inner) => real_operand(inner),
        ValueView::Mixin(inner, _) => real_operand(inner),
        ValueView::Instance { .. }
            if super::temporal::is_duration(value)
                || super::temporal::instance_instant_value(value).is_some() =>
        {
            Some(value.clone())
        }
        _ => None,
    }
}

/// `Range op Real` (and `Real op Range`): the Range with `op` applied to both
/// ends, which keeps the excluded ends and the roles mixed into the Range.
/// `None` when `range` is no Range or `real` no real number.
// Cost: O(1) plus two applications of `op`.
pub(crate) fn range_arith(
    range: &Value,
    real: &Value,
    op: &impl Fn(Value, Value) -> Value,
) -> Option<Value> {
    match range.view() {
        ValueView::Scalar(inner) => return range_arith(inner, real, op),
        ValueView::Mixin(inner, mixins) if inner.descalarize().is_range() => {
            let result = range_arith(inner, real, op)?;
            return Some(Value::mixin_with_state(result, (**mixins).clone()));
        }
        _ => {}
    }
    if !range.is_range() {
        return None;
    }
    let real = real_operand(real)?;
    let (start, end, excl_start, excl_end) =
        crate::builtins::range_bounds_int::arith_bounds(range)?;
    // An end that is no number is the Failure its own arithmetic answers.
    let shifted = |end: Value| {
        crate::runtime::utils::str_numeric_operand_failure(&end)
            .unwrap_or_else(|| op(end, real.clone()))
    };
    Some(canonical_int_range(
        shifted(start),
        shifted(end),
        excl_start,
        excl_end,
    ))
}

/// `range` as an instance of the subclass of Range that `like` is one of, with
/// the attributes of `like`; `range` itself when `like` carries no range.
// Cost: O(a), a = attributes of `like`.
pub(crate) fn in_class_of(like: &Value, range: Value) -> Value {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = like.view()
    else {
        return range;
    };
    let payload = crate::symbol::wk::range_payload();
    let mut attributes = attributes.as_map().clone();
    if !range.is_range() || !attributes.contains_key(payload) {
        return range;
    }
    attributes.insert(payload, range);
    Value::make_instance(class_name, attributes)
}

/// Build a Range value, collapsing to the canonical integer-range variant
/// (`Range`/`RangeExcl`/`RangeExclStart`/`RangeExclBoth`) when both endpoints
/// are `Int`, so the result is `eqv` to a literal range (e.g. `(2..^5) * 5`
/// must equal `10..^25`); so is `Int..Inf`. Falls back to `GenericRange` for non-Int endpoints.
pub(crate) fn canonical_int_range(
    start: Value,
    end: Value,
    excl_start: bool,
    excl_end: bool,
) -> Value {
    if let (Some(a), Some(b)) = (start.as_int(), end.as_int()) {
        return int_range(a, b, excl_start, excl_end);
    }
    if let (ValueView::Int(a), ValueView::Num(f64::INFINITY), false, false) =
        (start.view(), end.view(), excl_start, excl_end)
    {
        return Value::range(a, i64::MAX);
    }
    Value::generic_range(start, end, excl_start, excl_end)
}

/// A range between two genuine `Int` endpoints (the one constructor for
/// `a..b`, `a..^b`, `a^..b` and `a^..^b` over plain integers).
///
/// The compact kinds (`Range`, `RangeExcl`, ...) store an open end -- `1..*`,
/// `1..Inf` -- as the sentinel `i64::MAX` (an open start as `i64::MIN`), so a
/// range that really ends at `9223372036854775807` or starts at
/// `-9223372036854775808` would read as open (`.infinite`, `.elems`, a lazy
/// iteration). Such a range stays a `GenericRange` of two `Int`s, the same
/// shape `1..2**70` already has, and every compact range keeps meaning what
/// its bounds say.
// Cost: O(1).
pub(crate) fn int_range(a: i64, b: i64, excl_start: bool, excl_end: bool) -> Value {
    if b == i64::MAX || a == i64::MIN {
        return Value::generic_range(Value::int(a), Value::int(b), excl_start, excl_end);
    }
    match (excl_start, excl_end) {
        (false, false) => Value::range(a, b),
        (false, true) => Value::range_excl(a, b),
        (true, false) => Value::range_excl_start(a, b),
        (true, true) => Value::range_excl_both(a, b),
    }
}

/// The ends of a numeric range as exact numbers, for comparisons a `Num` is
/// too coarse for: it holds neither `2**53 + 1` nor every rational next to an
/// end. An open end is `None`.
struct ExactRange {
    start: Option<Value>,
    end: Option<Value>,
    excl_start: bool,
    excl_end: bool,
}

/// Whether `v` is an integer or a rational with a value.
// Cost: O(1).
fn is_exact(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => true,
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d != 0,
        ValueView::BigRat(_, d) => !num_traits::Zero::is_zero(d),
        _ => false,
    }
}

impl ExactRange {
    /// `None` when `range` is no Range or an end is neither exact nor open.
    // Cost: O(1).
    fn of(range: &Value) -> Option<Self> {
        let (start, end, excl_start, excl_end) = range_bounds(range)?;
        // The compact kinds write an open end as `i64::MAX`, an open start as
        // `i64::MIN` (see `int_range`).
        let compact = !matches!(range.view(), ValueView::GenericRange { .. });
        let exact = |bound: Value, sentinel: i64, limit: f64| {
            let open = match bound.view() {
                ValueView::Whatever | ValueView::HyperWhatever => true,
                ValueView::Num(n) => n == limit,
                ValueView::Int(n) => compact && n == sentinel,
                _ => false,
            };
            match open {
                true => Some(None),
                false => is_exact(&bound).then_some(Some(bound)),
            }
        };
        Some(Self {
            start: exact(start, i64::MIN, f64::NEG_INFINITY)?,
            end: exact(end, i64::MAX, f64::INFINITY)?,
            excl_start,
            excl_end,
        })
    }
}

/// Whether an integer or a rational `val` lies in `range`, compared exactly.
/// `None` when `val` or an end is anything else.
// Cost: O(1), or O(d) for numbers of `d` digits.
pub(crate) fn exact_in_range(range: &Value, val: &Value) -> Option<bool> {
    use crate::runtime::compare_values;
    if !is_exact(val) {
        return None;
    }
    let range = ExactRange::of(range)?;
    let above = range.start.is_none_or(|start| {
        let order = compare_values(val, &start);
        order > 0 || (order == 0 && !range.excl_start)
    });
    let below = range.end.is_none_or(|end| {
        let order = compare_values(val, &end);
        order < 0 || (order == 0 && !range.excl_end)
    });
    Some(above && below)
}

/// Whether the range `inner` lies in the range `outer`, compared exactly.
/// `None` when an end is neither exact nor open.
// Cost: O(1), or O(d) for ends of `d` digits.
pub(crate) fn exact_range_in_range(inner: &Value, outer: &Value) -> Option<bool> {
    let (inner, outer) = (ExactRange::of(inner)?, ExactRange::of(outer)?);
    // How far the end of `inner` lies inside the one of `outer`.
    let inside = |end: &Option<Value>, limit: &Option<Value>, sign: i32| match (end, limit) {
        (Some(end), Some(limit)) => sign * crate::runtime::compare_values(end, limit),
        (Some(_), None) => 1,
        (None, Some(_)) => -1,
        (None, None) => 0,
    };
    let start = inside(&inner.start, &outer.start, 1);
    let end = inside(&inner.end, &outer.end, -1);
    Some(
        (start > 0 || (start == 0 && (inner.excl_start || !outer.excl_start)))
            && (end > 0 || (end == 0 && (inner.excl_end || !outer.excl_end))),
    )
}
