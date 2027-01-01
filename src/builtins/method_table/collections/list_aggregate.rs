//! Aggregate and combinator methods shared by the method table and cascade.

use super::{Handler, MethodRow, RowFlags};
use crate::runtime;
use crate::value::compare::may_hold_object;
use crate::value::{RuntimeError, Value, ValueView, const_str_eq};
use num_bigint::BigInt as NumBigInt;

macro_rules! rows {
    ($owner:literal: $($name:literal => $handler:ident $([$flags:expr])?),* $(,)?) => {
        &[$(MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Narrow($handler),
            flags: RowFlags::NONE$(.or($flags))?,
            named: &[],
        }),*]
    };
}

pub(super) static ANY_ROWS: &[MethodRow] = rows!["Any":
    "min" => min [RowFlags::CONSUMES.or(RowFlags::PULL_ONE)],
    "max" => max [RowFlags::CONSUMES.or(RowFlags::PULL_ONE)],
    "minmax" => minmax [RowFlags::CONSUMES.or(RowFlags::PULL_ONE).or(RowFlags::DEFINITE_MULTI)],
    "sum" => sum [RowFlags::CONSUMES.or(RowFlags::PULL_ONE)],
];

pub(super) static LIST_ROWS: &[MethodRow] = rows!["List":
    "permutations" => permutations,
    "combinations" => combinations,
];

/// `combinations($of)`: the first row to take a `Range` argument, so it opts
/// in to every plain argument. Rakudo declares it on `List` and on `Any`
/// (`self.list.combinations(|c)`), which a `Seq`, a `Range` or a `Str`
/// reaches (ADR-11276 §9.100).
pub(super) static LIST_COMBINATIONS_OF: &[MethodRow] =
    &[combinations_of_row("List"), combinations_of_row("Any")];

const fn combinations_of_row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "combinations",
        arity: 1,
        handler: Handler::Narrow(combinations_of),
        // `Any`'s candidate takes a type object too (`Str.combinations(1)`).
        flags: if const_str_eq(owner, "Any") {
            RowFlags::ANY_ARGS
                .or(RowFlags::TYPE_OBJECT_OK)
                .or(RowFlags::CONSUMES)
        } else {
            RowFlags::ANY_ARGS
        },
        named: &[],
    }
}

fn plain_extrema_items(target: &Value) -> Option<Vec<Value>> {
    // A `Date`, `DateTime`, `Instant`, `Duration` or `Pair` is one item and
    // has no other to compare with.
    if super::any_collection::scalar_like(target)
        || matches!(
            target.view(),
            ValueView::Pair(..) | ValueView::ValuePair(..)
        )
    {
        return Some(vec![target.clone()]);
    }
    let items: Vec<Value> = match target.view() {
        // An element may sit in a container of its own (after `@a.sort`).
        ValueView::Array(items, _) => items.iter().map(Value::deref_container).collect(),
        ValueView::Bool(_)
        | ValueView::Str(_)
        | ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Complex(..) => vec![target.clone()],
        _ => return None,
    };
    if items.iter().all(plain_extrema_value) {
        Some(items)
    } else {
        None
    }
}

fn plain_extrema_value(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Bool(_)
            | ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
    )
}

fn extrema(target: &Value, args: &[Value], want_max: bool) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    // A lazy list has no extremum to find (#12971); a `Range` answers its own
    // bounds through its rows.
    if !target.is_range() && crate::builtins::methods_0arg::is_value_lazy(target) {
        return Some(Err(RuntimeError::cannot_lazy(if want_max {
            "max"
        } else {
            "min"
        })));
    }
    if let ValueView::Hash(map) = target.view() {
        let mut best: Option<(Value, &str)> = None;
        for key in map.keys() {
            let typed_key = map.typed_key(key);
            // Its class may say how it is ordered.
            if may_hold_object(&typed_key) {
                return None;
            }
            if best.as_ref().is_none_or(|(current, _)| {
                let ordering = crate::runtime::compare_values(&typed_key, current);
                (want_max && ordering > 0) || (!want_max && ordering < 0)
            }) {
                best = Some((typed_key, key.as_str()));
            }
        }
        let best = best.and_then(|(_, key)| target.hash_pair_at(key));
        return Some(Ok(best.unwrap_or_else(|| {
            Value::num(if want_max {
                f64::NEG_INFINITY
            } else {
                f64::INFINITY
            })
        })));
    }
    let items = plain_extrema_items(target)?;
    let Some(mut best) = items.first().cloned() else {
        return Some(Ok(if want_max {
            Value::num(f64::NEG_INFINITY)
        } else {
            Value::num(f64::INFINITY)
        }));
    };
    for item in items.iter().skip(1) {
        let ordering = crate::runtime::compare_values(item, &best);
        if (want_max && ordering > 0) || (!want_max && ordering < 0) {
            best = item.clone();
        }
    }
    Some(Ok(best))
}

// Cost: O(e), e = plain positional elements compared with the running extremum.
pub(crate) fn min(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    extrema(target, args, false)
}

// Cost: O(e), e = plain positional elements compared with the running extremum.
pub(crate) fn max(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    extrema(target, args, true)
}

/// The inclusive range from the minimum to maximum values in an Any receiver's list.
// Cost: O(e), e = elements and their minimum/maximum candidates.
pub(crate) fn minmax(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if !target.is_range() && crate::builtins::methods_0arg::is_value_lazy(target) {
        return Some(Err(RuntimeError::cannot_lazy("minmax")));
    }
    let list_target = crate::runtime::utils::hashlike_receiver_as_pairs_list(target, "minmax")
        .unwrap_or_else(|| target.clone());
    let items = match list_target.view() {
        ValueView::Array(items, ..) => items.to_vec(),
        _ => crate::runtime::utils::value_to_list_for_receiver(&list_target),
    };
    let is_junction = crate::runtime::default_order::is_junction;
    if items
        .iter()
        .any(|item| may_hold_object(item) || is_junction(item))
    {
        return None;
    }
    Some(crate::runtime::minmax_bounds::minmax_of(items.iter()))
}

/// The sum of the Int range `start..end` (both inclusive; `None` past the
/// `i64` limits, which only an exclusive end at `i64::MIN` or start at
/// `i64::MAX` reaches, an empty range). `raw_end` is the range's stored end:
/// `i64::MAX` is an unbounded one (`1..*`), whose sum is `Inf` as in Rakudo.
/// Computed in big integers, so a range whose sum exceeds `i64` is exact.
// Cost: O(1) (fixed-width big-integer arithmetic on two `i64` bounds).
fn int_range_sum(start: Option<i64>, end: Option<i64>, raw_end: i64) -> Value {
    let (Some(start), Some(end)) = (start, end) else {
        return Value::int(0);
    };
    if raw_end == i64::MAX {
        return Value::num(f64::INFINITY);
    }
    if start > end {
        return Value::int(0);
    }
    let (start, end) = (NumBigInt::from(start), NumBigInt::from(end));
    let n = &end - &start + 1;
    Value::from_bigint((start + end) * n / 2)
}

/// Whether adding `value` needs more than the pure arithmetic: a type object
/// or `Nil`, which `+` warns about or refuses, an object, which numifies
/// through its own method, a value with no number at all, or a string that
/// does not parse as one.
// Cost: O(1); O(t) for a string of t bytes.
pub(crate) fn is_dispatched_addend(value: &Value) -> bool {
    let dispatched = |v: &Value| {
        v.is_package_value()
            || v.is_nil()
            || matches!(v.view(), ValueView::Instance { .. })
            // A `.map` that has not run yet does not know its count.
            || v.seq_body_of().is_some_and(|body| body.is_map_grep_source())
            || crate::runtime::require_numeric_candidate(v).is_err()
            || matches!(v.view(), ValueView::Str(s)
                if crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_none())
            || matches!(v.view(), ValueView::Enum { value: crate::value::EnumValue::Str(s), .. }
                if crate::runtime::str_numeric::parse_raku_str_to_numeric(s).is_none())
    };
    dispatched(value) || (value.is_container_ref() && dispatched(&value.deref_container()))
}

/// Whether summing the array or list `target` adds a value that is not a plain
/// number ([`is_dispatched_addend`]). An
/// element that was never assigned (`my @a; @a[2] = 1`) is skipped without a
/// warning, as in rakudo, and so is any slot of a shaped array.
// Cost: O(e), e = elements.
pub(crate) fn has_dispatched_addend(target: &Value) -> bool {
    let ValueView::Array(items, ..) = target.view() else {
        return false;
    };
    items.shape.is_none()
        && items.iter().enumerate().any(|(i, v)| {
            is_dispatched_addend(v)
                && items
                    .initialized
                    .as_ref()
                    .is_none_or(|assigned| assigned.contains(&i))
        })
}

/// The sum of `items` when they are all machine integers, in containers or not,
/// and so is every partial sum.
// Cost: O(e), e = elements up to the first that is no such integer.
fn machine_int_sum<'a>(mut items: impl Iterator<Item = &'a Value>) -> Option<i64> {
    items.try_fold(0i64, |sum, item| {
        let int = match item.view() {
            ValueView::Int(int) => int,
            ValueView::ContainerRef(_) => item.with_deref(|held| match held.view() {
                ValueView::Int(int) => Some(int),
                _ => None,
            })?,
            _ => return None,
        };
        sum.checked_add(int)
    })
}

/// Sum values in an Any receiver's list, preserving numeric promotion and Junctions.
// Cost: O(e + t + b), e = elements, t = numeric string bytes parsed, b = arithmetic digit growth.
pub(crate) fn sum(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(items, ..) => {
            if let Some(sum) = machine_int_sum(items.iter()) {
                return Some(Ok(Value::int(sum)));
            }
            // `Interpreter::undefined_aggregate` folds these: the addend warns.
            if has_dispatched_addend(target) {
                return None;
            }
            if items
                .iter()
                .any(|v| matches!(v.view(), ValueView::Junction { .. }))
            {
                let result = items.iter().cloned().try_fold(
                    Value::int(0),
                    |acc, item| -> Result<Value, RuntimeError> {
                        crate::builtins::methods_0arg::collection::add_with_junction_threading(
                            acc, item,
                        )
                    },
                );
                return Some(result);
            }
            Some(items.iter().cloned().try_fold(Value::int(0), |sum, item| {
                // `"a" but 3` adds its own text, which is no number.
                if matches!(item.view(), ValueView::Mixin(..)) {
                    crate::runtime::utils::check_str_numeric(&item)?;
                }
                crate::builtins::arith_add(sum, item)
            }))
        }
        // An Int range's sum is closed-form; an end of `i64::MAX` is `*`/`Inf`.
        ValueView::Range(a, b) => Some(Ok(int_range_sum(Some(a), Some(b), b))),
        ValueView::RangeExcl(a, b) => Some(Ok(int_range_sum(Some(a), b.checked_sub(1), b))),
        ValueView::RangeExclStart(a, b) => Some(Ok(int_range_sum(a.checked_add(1), Some(b), b))),
        ValueView::RangeExclBoth(a, b) => {
            Some(Ok(int_range_sum(a.checked_add(1), b.checked_sub(1), b)))
        }
        ValueView::GenericRange { .. } => {
            let sum = crate::builtins::range_bounds_int::range_sum(target);
            Some(sum.map_or_else(
                || {
                    // A string that is no number ends the sum.
                    runtime::value_to_list(target).into_iter().try_fold(
                        Value::int(0),
                        |sum, item| {
                            crate::runtime::utils::check_str_numeric(&item)?;
                            crate::builtins::arith_add(sum, item)
                        },
                    )
                },
                Ok,
            ))
        }
        _ => {
            let list_target = crate::runtime::utils::hashlike_receiver_as_pairs_list(target, "sum")
                .unwrap_or_else(|| target.clone());
            let items = crate::runtime::utils::value_to_list_for_receiver(&list_target);
            if let Some(sum) = machine_int_sum(items.iter()) {
                return Some(Ok(Value::int(sum)));
            }
            if items.iter().any(is_dispatched_addend) {
                return None;
            }
            if items
                .iter()
                .any(|v| matches!(v.view(), ValueView::Junction { .. }))
            {
                return Some(items.into_iter().try_fold(
                    Value::int(0),
                    |acc, item| -> Result<Value, RuntimeError> {
                        crate::builtins::methods_0arg::collection::add_with_junction_threading(
                            acc, item,
                        )
                    },
                ));
            }
            Some(
                items
                    .into_iter()
                    .try_fold(Value::int(0), crate::builtins::arith_add),
            )
        }
    }
}

/// Return the lazy sequence of permutations of a List or Array.
// Cost: O(e) to snapshot, plus bigint work for e! when e > 20; O(e) per permutation pulled.
pub(crate) fn permutations(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if let Some(err) = crate::runtime::type_object_refusal::undefined_list_call(
        target,
        crate::sym!("permutations"),
    ) {
        return Some(Err(err));
    }
    // A lazy or infinite receiver has no end to enumerate (`X::Cannot::Lazy`).
    if let Some(err) = super::super::lazy_refusal_error("permutations", target) {
        return Some(Err(err));
    }
    let items = if crate::runtime::utils::is_shaped_array(target) {
        crate::runtime::utils::shaped_array_leaves(target)
    } else {
        target
            .as_list_items()
            .map(|items| items.to_vec())
            .unwrap_or_else(|| runtime::value_to_list(target))
    };
    if items.len() > 20 {
        let ll = crate::value::LazyList::new_refused_permutations(items.len());
        return Some(Ok(Value::lazy_list(crate::gc::Gc::new(ll))));
    }
    Some(Ok(
        crate::builtins::methods_0arg::collection::permutations_seq(items),
    ))
}

/// Return every subset of a List or Array as a lazy sequence.
// Cost: O(e) per call to snapshot the receiver; O(k) per combination pulled.
pub(crate) fn combinations(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if let Some(err) = crate::runtime::type_object_refusal::undefined_list_call(
        target,
        crate::sym!("combinations"),
    ) {
        return Some(Err(err));
    }
    // A lazy or infinite receiver has no end to enumerate (`X::Cannot::Lazy`).
    if let Some(err) = super::super::lazy_refusal_error("combinations", target) {
        return Some(Err(err));
    }
    let items = if crate::runtime::utils::is_shaped_array(target) {
        crate::runtime::utils::shaped_array_leaves(target)
    } else {
        target
            .as_list_items()
            .map(|items| items.to_vec())
            .unwrap_or_else(|| runtime::value_to_list(target))
    };
    let n = items.len() as i64;
    Some(Ok(
        crate::builtins::methods_0arg::collection::combinations_seq(items, 0, n),
    ))
}

/// `combinations($of)`: the subsets of a size, or of every size in a `Range`.
/// A negative size has no subsets. The row admits any plain argument
/// (`RowFlags::ANY_ARGS`), so a `Range` reaches it; this is also the native
/// cascade's one-argument `combinations`.
// Cost: O(e) per call to snapshot the receiver; O(k) per combination pulled.
pub(crate) fn combinations_of(
    target: &Value,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    use crate::builtins::methods_0arg::collection::combinations_seq;
    let [arg] = args else {
        return None;
    };
    if let Some(err) = crate::runtime::type_object_refusal::undefined_list_call(
        target,
        crate::sym!("combinations"),
    ) {
        return Some(Err(err));
    }
    // A `$k` read out of a variable is an itemized Range or Int.
    let arg = arg.descalarize();
    // `self.list.combinations` counts the list first: a lazy one throws
    // (`(1..*).combinations(2)` is `X::Cannot::Lazy`), never hangs.
    if crate::builtins::methods_0arg::is_lazy_count_source(target)
        || crate::builtins::methods_0arg::is_infinite_range(target)
    {
        return Some(Ok(crate::runtime::utils::cannot_lazy_failure("elems")));
    }
    let items = target
        .as_list_items()
        .map(|items| items.to_vec())
        .unwrap_or_else(|| runtime::value_to_list_for_receiver(target));
    match arg.view() {
        ValueView::Range(a, b) => Some(Ok(combinations_seq(items, a, b))),
        ValueView::RangeExcl(a, b) => Some(Ok(combinations_seq(items, a, b - 1))),
        ValueView::RangeExclStart(a, b) => Some(Ok(combinations_seq(items, a + 1, b))),
        ValueView::RangeExclBoth(a, b) => Some(Ok(combinations_seq(items, a + 1, b - 1))),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            let mut lo = runtime::to_int(start);
            let mut hi = runtime::to_int(end);
            if excl_start {
                lo += 1;
            }
            if excl_end {
                hi -= 1;
            }
            Some(Ok(combinations_seq(items, lo, hi)))
        }
        _ => {
            let k = runtime::to_int(arg);
            if items.is_empty() {
                // Rakudo's `combinations` of nothing does not read the size.
                Some(Ok(combinations_seq(items, 0, 0)))
            } else if k < 0 {
                Some(Ok(Value::seq(Vec::new())))
            } else {
                Some(Ok(combinations_seq(items, k, k)))
            }
        }
    }
}
