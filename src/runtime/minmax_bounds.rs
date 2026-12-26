//! The fold behind `minmax`: `infix:<minmax>`, `[minmax]`, `&minmax` and
//! `.minmax` (rakudo's `Any.minmax`).

use crate::value::{RuntimeError, Value, ValueView};
use crate::vm::vm_undefined_operands::is_undefined_operand;

/// How two values are ordered: `cmp`, or the `:by` of the call.
type Order<'o> = dyn FnMut(&Value, &Value) -> Result<i32, RuntimeError> + 'o;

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

/// Widen `bounds` by `value`: a Range by its endpoints, a list by the range
/// of its elements, any other value by itself. An undefined value takes no
/// part.
// Cost: O(e) comparisons, e = elements of `value`, nested lists included.
fn widen(
    bounds: &mut Option<Bounds>,
    value: &Value,
    order: &mut Order<'_>,
) -> Result<(), RuntimeError> {
    let value = value.deref_container();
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
        let Some(so_far) = bounds else {
            *bounds = Some(Bounds {
                lo: value.clone(),
                hi: value.clone(),
                excludes_lo: false,
                excludes_hi: false,
            });
            return Ok(());
        };
        // One value moves one end, as in rakudo: `my $y; $y minmax= 4` folds 4
        // into `Inf..-Inf` and answers `4..-Inf`.
        if order(value, &so_far.lo)? < 0 {
            so_far.lo = value.clone();
        } else if order(value, &so_far.hi)? > 0 {
            so_far.hi = value.clone();
        }
        return Ok(());
    };
    let Some(so_far) = bounds else {
        *bounds = Some(range);
        return Ok(());
    };
    if order(&range.lo, &so_far.lo)? < 0 {
        so_far.lo = range.lo;
        so_far.excludes_lo = range.excludes_lo;
    }
    if order(&range.hi, &so_far.hi)? > 0 {
        so_far.hi = range.hi;
        so_far.excludes_hi = range.excludes_hi;
    }
    Ok(())
}

// Cost: O(e) comparisons, e = elements, nested lists included.
fn bounds_of<'a>(
    values: impl Iterator<Item = &'a Value>,
    order: &mut Order<'_>,
) -> Result<Option<Bounds>, RuntimeError> {
    let mut bounds = None;
    for value in values {
        widen(&mut bounds, value, order)?;
    }
    Ok(bounds)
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
    by: &mut Order<'_>,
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
