//! Numeric and list coercions shared by Range rows and cascade callers.

use crate::value::{RuntimeError, Value, ValueView};

/// `Range.Numeric` (and `.Int`, `.Real`, `.Num` through the cascade): the
/// number of elements. An unbounded range yields `Inf` for the real-valued
/// coercions and fails for `.Int`. `target` is a Range.
// Cost: O(1) for an Int range or Int/BigInt endpoints, O(e) otherwise.
pub(crate) fn numeric_coercion(target: &Value, method: &str) -> Result<Value, RuntimeError> {
    let endless = crate::value::flat::endless_range_number(target).or_else(|| {
        crate::builtins::methods_0arg::is_infinite_range(target).then_some(f64::INFINITY)
    });
    if let Some(count) = endless {
        return if method == "Int" {
            // Asked for its number of elements, not for the Int of a Num.
            let refused =
                crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
                    &Value::num(count),
                    count,
                );
            crate::runtime::Interpreter::unhandled_failure_error(&refused)?;
            Ok(refused)
        } else {
            Ok(Value::num(count))
        };
    }
    if let ValueView::GenericRange { start, end, .. } = target.view()
        && matches!(start.view(), ValueView::Int(_) | ValueView::BigInt(_))
        && matches!(end.view(), ValueView::Int(_) | ValueView::BigInt(_))
    {
        let exact = crate::value::radix_numeric::coerce_to_numeric(target.clone());
        return Ok(if method == "Num" {
            Value::num(exact.to_f64())
        } else {
            exact
        });
    }
    let count = match target.view() {
        ValueView::Range(s, e) => (e - s + 1).max(0),
        ValueView::RangeExcl(s, e) | ValueView::RangeExclStart(s, e) => (e - s).max(0),
        ValueView::RangeExclBoth(s, e) => (e - s - 1).max(0),
        _ => crate::runtime::utils::value_to_list(target).len() as i64,
    };
    Ok(if method == "Num" {
        Value::num(count as f64)
    } else {
        Value::int(count)
    })
}

/// `Range.Numeric`.
// Cost: see [`numeric_coercion`].
pub(crate) fn numeric(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    target
        .is_range()
        .then(|| numeric_coercion(target, "Numeric"))
}

/// `Range.list` (and `.Array`, through [`listify`]'s cascade caller):
/// the elements. An unbounded range stays lazy: a lazy List for `.list`, a
/// lazy Array for `.Array` (Rakudo: `(1..*).list.^name` is `List`,
/// `(1.5..*).Array.is-lazy`). `want_array` makes the result a real `@`-sigiled
/// Array whose aggregate elements are itemized.
// Cost: O(1) for an unbounded range; O(e) otherwise, e = elements.
pub(crate) fn listify(target: &Value, want_array: bool) -> Option<Result<Value, RuntimeError>> {
    let wrap = |items: Vec<Value>| {
        if want_array {
            crate::runtime::utils::itemize_real_array_elements(Value::real_array(items))
        } else {
            Value::array(items)
        }
    };
    if let Some(ll) = crate::runtime::unbounded_range::lazy_list(target) {
        return Some(Ok(if want_array {
            Value::lazy_tailed_array_of(ll)
        } else {
            Value::lazy_list(crate::gc::Gc::new(ll.with_list_context()))
        }));
    }
    let open = |a: i64, b: i64| b == i64::MAX || a == i64::MIN;
    match target.view() {
        ValueView::Range(a, b) if open(a, b) => {
            Some(Ok(crate::runtime::utils::coerce_to_array(target.clone())))
        }
        ValueView::Range(a, b) => Some(Ok(wrap((a..=b).map(Value::int).collect()))),
        ValueView::RangeExcl(a, b) if open(a, b) => {
            Some(Ok(crate::runtime::utils::coerce_to_array(target.clone())))
        }
        ValueView::RangeExcl(a, b) => Some(Ok(wrap((a..b).map(Value::int).collect()))),
        ValueView::RangeExclStart(a, b) if open(a, b) => {
            Some(Ok(crate::runtime::utils::coerce_to_array(target.clone())))
        }
        ValueView::RangeExclStart(a, b) => Some(Ok(wrap((a + 1..=b).map(Value::int).collect()))),
        ValueView::RangeExclBoth(a, b) if open(a, b) => {
            Some(Ok(crate::runtime::utils::coerce_to_array(target.clone())))
        }
        ValueView::RangeExclBoth(a, b) => Some(Ok(wrap((a + 1..b).map(Value::int).collect()))),
        ValueView::GenericRange { .. } => {
            Some(Ok(wrap(crate::runtime::utils::value_to_list(target))))
        }
        _ => None,
    }
}

/// `Range.list`.
// Cost: see [`listify`].
pub(crate) fn list(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    listify(target, false)
}
