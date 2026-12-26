//! `$uni[...]`: the codepoints of a `Uni`, `NFC`, `NFD`, `NFKC` or `NFKD`.
//!
//! `Uni.AT-POS` answers a `Failure` for a position it does not have, and a list
//! of positions holds that `Failure`. A range dies there instead, unless it
//! has no end (`[1..*]`): then it stops at the last codepoint.
use super::vm_range_subscript::slice_position;
use super::*;
use crate::value::UniData;

impl Interpreter {
    /// The value of `$uni[index]`.
    // Cost: O(1) for a position; O(k) for a slice of k places, plus one call
    // per code index.
    pub(super) fn uni_positional_read(
        &mut self,
        uni: &UniData,
        index: &Value,
    ) -> Result<Value, RuntimeError> {
        match index.view() {
            ValueView::Whatever => return Ok(uni_window(uni, 0, uni.len() as i64)),
            ValueView::Sub(code) => {
                let at = self.call_subscript_code_checked(&code, uni.len() as i64)?;
                crate::vm::vm_var_ops::throw_if_failure(&at)?;
                if at.is_range() || at.as_list_items().is_some() {
                    return self.uni_positional_read(uni, &at);
                }
                return Ok(uni_codepoint(uni, &at)
                    .unwrap_or_else(|at| out_of_range_failure("Effective index", at, uni)));
            }
            _ => {}
        }
        if let Some((start, end)) = range_window(index, uni.len()) {
            return match (start..end).find(|at| !(0..uni.len() as i64).contains(at)) {
                Some(at) => Err(out_of_range(at, uni)),
                None => Ok(uni_window(uni, start, end)),
            };
        }
        let Some(places) = index.as_list_items() else {
            return Ok(uni_codepoint(uni, index)
                .unwrap_or_else(|at| out_of_range_failure("Index", at, uni)));
        };
        let places: Vec<Value> = places.to_vec();
        let mut read = Vec::with_capacity(places.len());
        for place in &places {
            let place = match place.view() {
                ValueView::Sub(code) => {
                    self.call_subscript_code_checked(&code, uni.len() as i64)?
                }
                _ => place.clone(),
            };
            read.push(if place.is_range() || place.as_list_items().is_some() {
                self.uni_positional_read(uni, &place)?
            } else {
                uni_codepoint(uni, &place)
                    .unwrap_or_else(|at| out_of_range_failure("Index", at, uni))
            });
        }
        Ok(Value::array(read))
    }

    /// Dies unless `uni` has every place the slice `index` names: an adverbed
    /// slice (`$uni[1, 5]:v`) reads each of them.
    // Cost: as `uni_positional_read`.
    pub(crate) fn require_uni_slice(
        &mut self,
        uni: &UniData,
        index: &Value,
    ) -> Result<(), RuntimeError> {
        let read = self.uni_positional_read(uni, index)?;
        for value in read.as_list_items().into_iter().flatten() {
            crate::vm::vm_var_ops::throw_if_failure(value)?;
        }
        Ok(())
    }
}

/// The codepoint at the position `index` names, or that position when `uni`
/// does not have it.
// Cost: O(1).
fn uni_codepoint(uni: &UniData, index: &Value) -> Result<Value, i64> {
    let at = slice_position(index).unwrap_or_else(|| crate::runtime::to_int(index));
    usize::try_from(at)
        .ok()
        .and_then(|place| uni.codes.as_slice().get(place))
        .map(|codepoint| Value::int(i64::from(*codepoint)))
        .ok_or(at)
}

/// The codepoints of the places `start..end`, all of which `uni` has.
// Cost: O(k), k = places.
fn uni_window(uni: &UniData, start: i64, end: i64) -> Value {
    let places = start as usize..end.max(start) as usize;
    Value::array(
        uni.codes.as_slice()[places]
            .iter()
            .map(|codepoint| Value::int(i64::from(*codepoint)))
            .collect(),
    )
}

/// The half-open window of places a range subscript names; a range without an
/// end stops after `len` places. `None` for any other index.
// Cost: O(1).
pub(super) fn range_window(index: &Value, len: usize) -> Option<(i64, i64)> {
    use super::vm_var_index_ops::{generic_range_endpoint_as_f64, generic_range_window};
    use super::vm_var_ops::range_end_is_unbounded;
    let len = len as i64;
    let (start, last, open_end) = match index.view() {
        ValueView::Range(a, b) => (a, b, false),
        ValueView::RangeExcl(a, b) => (a, b, true),
        ValueView::RangeExclStart(a, b) => (a + 1, b, false),
        ValueView::RangeExclBoth(a, b) => (a + 1, b, true),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            let endpoint = |value: &Value| match value.view() {
                ValueView::Whatever => f64::INFINITY,
                _ => generic_range_endpoint_as_f64(value),
            };
            let (from, to) = (endpoint(start), endpoint(end));
            if to == f64::INFINITY {
                let (from, _) = generic_range_window(from, len as f64, excl_start, true);
                return Some((from, len.max(from)));
            }
            return Some(generic_range_window(from, to, excl_start, excl_end));
        }
        _ => return None,
    };
    if range_end_is_unbounded(last) {
        return Some((start, len.max(start)));
    }
    Some((start, if open_end { last } else { last + 1 }))
}

// Cost: O(1).
fn places_of(uni: &UniData) -> String {
    format!("0..{}", uni.len() as i64 - 1)
}

// Cost: O(1).
fn out_of_range(at: i64, uni: &UniData) -> RuntimeError {
    RuntimeError::out_of_range("Index", Value::int(at), &places_of(uni))
}

// Cost: O(1).
fn out_of_range_failure(what: &str, at: i64, uni: &UniData) -> Value {
    RuntimeError::out_of_range_failure(what, Value::int(at), &places_of(uni))
}
