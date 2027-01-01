//! The fold behind `minmax`: `infix:<minmax>`, `[minmax]`, `&minmax` and
//! `.minmax` (rakudo's `Any.minmax`).

use crate::value::{RuntimeError, Value, ValueView};
use crate::vm::vm_undefined_operands::is_undefined_operand;

/// How values are ordered: `cmp`, or the `:by` of the call.
pub(crate) trait MinmaxOrder {
    /// What `value` is compared by.
    // Cost: that of the `:by` call; O(1) without one.
    fn key(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        Ok(value.clone())
    }

    /// The order of two keys.
    // Cost: that of the comparison.
    fn compare(&mut self, left: &Value, right: &Value) -> Result<i32, RuntimeError>;
}

/// A comparison of the values themselves.
impl<F: FnMut(&Value, &Value) -> Result<i32, RuntimeError>> MinmaxOrder for F {
    fn compare(&mut self, left: &Value, right: &Value) -> Result<i32, RuntimeError> {
        self(left, right)
    }
}

/// The range of the values folded so far, with the keys of its ends: a key is
/// asked for once for each value.
struct Fold {
    bounds: Bounds,
    lo_key: Value,
    hi_key: Value,
}

/// The range that covers the values folded so far.
struct Bounds {
    lo: Value,
    hi: Value,
    excludes_lo: bool,
    excludes_hi: bool,
}

/// The endpoints and exclusions of a Range, an endpoint written as an
/// allomorph (`<42>..<43>`) being that allomorph.
// Cost: O(1).
fn range_bounds(value: &Value) -> Option<Bounds> {
    let mut bounds = held_bounds(value)?;
    if let Some((lo, hi)) = value.range_written_ends() {
        bounds.lo = lo.clone();
        bounds.hi = hi.clone();
    }
    Some(bounds)
}

/// The endpoints as the Range holds them, and its exclusions.
// Cost: O(1).
fn held_bounds(value: &Value) -> Option<Bounds> {
    // An open end is held as the extreme of `i64`.
    let ints = |a, b, excludes_lo, excludes_hi| Bounds {
        lo: match a {
            i64::MIN => Value::num(f64::NEG_INFINITY),
            _ => Value::int(a),
        },
        hi: match b {
            i64::MAX => Value::num(f64::INFINITY),
            _ => Value::int(b),
        },
        excludes_lo,
        excludes_hi,
    };
    Some(match value.view() {
        ValueView::Range(a, b) => ints(a, b, false, false),
        ValueView::RangeExcl(a, b) => ints(a, b, false, true),
        ValueView::RangeExclStart(a, b) => ints(a, b, true, false),
        ValueView::RangeExclBoth(a, b) => ints(a, b, true, true),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => Bounds {
            lo: written_end(start, f64::NEG_INFINITY),
            hi: written_end(end, f64::INFINITY),
            excludes_lo: excl_start,
            excludes_hi: excl_end,
        },
        _ => return None,
    })
}

/// An endpoint, a `*` being the infinity it stands for.
// Cost: O(1).
fn written_end(end: &Value, infinity: f64) -> Value {
    match end.view() {
        ValueView::Whatever | ValueView::HyperWhatever => Value::num(infinity),
        _ => end.clone(),
    }
}

/// `left cmp right` as a sign, or the ambiguity of a `Real` and a `Code`.
// Cost: that of the comparison.
fn order(left: &Value, right: &Value) -> Result<i32, RuntimeError> {
    match crate::runtime::cmp_candidate_tie::cmp_candidate_tie(left, right) {
        Some(err) => Err(err),
        None => Ok(crate::runtime::compare_values(left, right)),
    }
}

/// What nothing folds to.
// Cost: O(1).
fn no_bounds() -> Bounds {
    Bounds {
        lo: Value::num(f64::INFINITY),
        hi: Value::num(f64::NEG_INFINITY),
        excludes_lo: false,
        excludes_hi: false,
    }
}

/// Widen `so_far` by `value`: a Range by its endpoints, a list by the range
/// of its elements, any other value by itself. An undefined value takes no
/// part.
// Cost: O(e) comparisons, e = elements of `value`, nested lists included.
fn widen(
    so_far: &mut Option<Fold>,
    value: &Value,
    order: &mut dyn MinmaxOrder,
) -> Result<(), RuntimeError> {
    let held = value;
    let value = held.deref_container();
    let value = value.descalarize();
    let range = match range_bounds(value) {
        Some(range) => Some(range),
        None => {
            let numbers = crate::builtins::map_hash_coerce::number_string_items(value);
            let storage = numbers
                .map(Value::array)
                .or_else(|| value.list_subclass_storage());
            match storage.as_ref().unwrap_or(value).as_list_items() {
                // A `Seq` is no `Positional`: it is one value, and no endpoint.
                Some(_) if crate::runtime::value_type_name(value) == "Seq" => None,
                Some(items) => Some(bounds_of(items.iter(), order)?.unwrap_or_else(no_bounds)),
                None => None,
            }
        }
    };
    let Some(range) = range else {
        crate::runtime::Interpreter::unhandled_failure_error(value)?;
        if is_undefined_operand(value) {
            return Ok(());
        }
        // A `by` that stores into the element gets its container; the end is
        // what the element holds afterwards, except for the first one.
        let key = if !held.is_container_ref() {
            order.key(value)?
        } else if so_far.is_none() {
            order.key(&crate::vm::vm_element_callbacks::start_value(held))?
        } else {
            order.key(held)?
        };
        let Some(so_far) = so_far else {
            *so_far = Some(Fold {
                bounds: Bounds {
                    lo: value.clone(),
                    hi: value.clone(),
                    excludes_lo: false,
                    excludes_hi: false,
                },
                lo_key: key.clone(),
                hi_key: key,
            });
            return Ok(());
        };
        let stored = held.deref_container();
        let value = stored.descalarize();
        // One value moves one end, as in rakudo: `my $y; $y minmax= 4` folds 4
        // into `Inf..-Inf` and answers `4..-Inf`.
        if order.compare(&key, &so_far.lo_key)? < 0 {
            so_far.bounds.lo = value.clone();
            so_far.lo_key = key;
        } else if order.compare(&key, &so_far.hi_key)? > 0 {
            so_far.bounds.hi = value.clone();
            so_far.hi_key = key;
        }
        return Ok(());
    };
    let lo_key = order.key(&range.lo)?;
    let hi_key = order.key(&range.hi)?;
    let Some(so_far) = so_far else {
        *so_far = Some(Fold {
            bounds: range,
            lo_key,
            hi_key,
        });
        return Ok(());
    };
    if order.compare(&lo_key, &so_far.lo_key)? < 0 {
        so_far.bounds.lo = range.lo;
        so_far.bounds.excludes_lo = range.excludes_lo;
        so_far.lo_key = lo_key;
    }
    if order.compare(&hi_key, &so_far.hi_key)? > 0 {
        so_far.bounds.hi = range.hi;
        so_far.bounds.excludes_hi = range.excludes_hi;
        so_far.hi_key = hi_key;
    }
    Ok(())
}

// Cost: O(e) comparisons, e = elements, nested lists included.
fn bounds_of<'a>(
    values: impl Iterator<Item = &'a Value>,
    order: &mut dyn MinmaxOrder,
) -> Result<Option<Bounds>, RuntimeError> {
    let mut so_far = None;
    for value in values {
        widen(&mut so_far, value, order)?;
    }
    Ok(so_far.map(|fold: Fold| fold.bounds))
}

/// The Range `minmax` answers for `values`; `Inf..-Inf` for none.
// Cost: O(e) comparisons, e = elements, nested lists included.
pub(crate) fn minmax_of<'a>(
    values: impl Iterator<Item = &'a Value>,
) -> Result<Value, RuntimeError> {
    minmax_by(values, &mut order)
}

/// [`minmax_of`] with the ordering `by` in place of `cmp`.
// Cost: O(e) calls of `by`, e = elements, nested lists included.
pub(crate) fn minmax_by<'a>(
    values: impl Iterator<Item = &'a Value>,
    by: &mut dyn MinmaxOrder,
) -> Result<Value, RuntimeError> {
    let Bounds {
        lo,
        hi,
        excludes_lo,
        excludes_hi,
    } = bounds_of(values, by)?.unwrap_or_else(no_bounds);
    // A Hash or a Set is an endpoint as it is, unless it stands above a number.
    let is_whole = |v: &Value| v.is_quanthash() || matches!(v.view(), ValueView::Hash(_));
    if is_whole(&lo) || (is_whole(&hi) && !lo.is_numeric()) {
        let bare = |v: Value| v.with_hash_itemized(false);
        return Ok(Value::generic_range(
            bare(lo),
            bare(hi),
            excludes_lo,
            excludes_hi,
        ));
    }
    crate::vm::vm_misc_typed_range::range_of_endpoints(
        endpoint(lo)?,
        endpoint(hi)?,
        excludes_lo,
        excludes_hi,
    )
}

/// An endpoint as the Range holds it. The endpoints are `Real`s: a `Match` is
/// compared as the `Cool` it is, then numifies through its text (a
/// non-numeric one is a `Failure`).
// Cost: O(s), s = length of a Match's text.
fn endpoint(value: Value) -> Result<Value, RuntimeError> {
    if value.match_str_value().is_none() {
        return Ok(value);
    }
    match crate::runtime::utils::str_numeric_operand_failure(&value) {
        Some(failure) => Ok(failure),
        None => crate::builtins::arith_add(Value::int(0), value),
    }
}
