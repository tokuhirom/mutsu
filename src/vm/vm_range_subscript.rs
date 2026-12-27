//! Positional subscripts that read several elements of a `Range`
//! (`(1..5)[*]`, `(1..5)[0, *-1]`, `(1..5)[2..9]`), and the refusal of a
//! position before the first element inside any slice.

use super::vm_var_index_ops::{int_range_element, int_range_last, range_params};
use super::*;

/// The elements of a `Range` as a subscript reads them.
enum RangeElements {
    /// Whole numbers from `start` to `last`, `None` for an open end.
    Ints { start: i64, last: Option<i128> },
    /// Any other endpoints: the elements, listed once.
    Listed(Vec<Value>),
}

impl RangeElements {
    // Cost: O(1) over whole numbers, O(e) otherwise, e = elements of `range`.
    fn of(range: &Value) -> Self {
        match range_params(range) {
            Some((start, end, _, excl_end)) => RangeElements::Ints {
                start,
                last: int_range_last(range, end, excl_end),
            },
            None => RangeElements::Listed(crate::runtime::utils::value_to_list(range)),
        }
    }

    /// Element `i`, `Nil` past the end.
    // Cost: O(1).
    fn get(&self, range: &Value, i: i64) -> Value {
        match self {
            RangeElements::Ints { start, last } => int_range_element(range, *start, *last, i),
            RangeElements::Listed(items) => usize::try_from(i)
                .ok()
                .and_then(|i| items.get(i).cloned())
                .unwrap_or(Value::NIL),
        }
    }

    /// How many elements there are, `None` for an open end.
    // Cost: O(1).
    fn len(&self) -> Option<i64> {
        match self {
            RangeElements::Ints { last: None, .. } => None,
            RangeElements::Ints {
                start,
                last: Some(last),
            } => Some(i64::try_from((last - i128::from(*start) + 1).max(0)).unwrap_or(i64::MAX)),
            RangeElements::Listed(items) => Some(items.len() as i64),
        }
    }
}

/// [`range_params`] of the range of positions `positions`, which also knows an
/// excluded open end (`0..^Inf`, `0 ..^ *`): there is no last position to
/// leave out.
// Cost: O(1).
fn position_params(positions: &Value) -> Option<(i64, i64, bool, bool)> {
    if let ValueView::GenericRange {
        start,
        end,
        excl_start,
        ..
    } = positions.view()
        && match end.view() {
            ValueView::Whatever | ValueView::HyperWhatever => true,
            ValueView::Num(n) => n == f64::INFINITY,
            _ => false,
        }
    {
        let from_start = Value::generic_range(
            start.as_ref().clone(),
            Value::int(i64::MAX),
            excl_start,
            false,
        );
        return range_params(&from_start);
    }
    range_params(positions)
}

/// `X::OutOfRange` for the position `i` of a slice, which is before the first
/// element.
// Cost: O(1).
pub(super) fn position_error(i: i64) -> RuntimeError {
    RuntimeError::out_of_range("Index", Value::int(i), "0..^Inf")
}

/// The whole number a position written inside a slice names, `None` for a
/// value that is not a number.
// Cost: O(1), O(b) for a string of b bytes.
pub(super) fn slice_position(position: &Value) -> Option<i64> {
    match position.view() {
        ValueView::Int(i) => Some(i),
        ValueView::Num(n) if n.is_finite() => Some(n.trunc() as i64),
        ValueView::Rat(_, d) | ValueView::FatRat(_, d) if d != 0 => {
            Some(position.to_f64().trunc() as i64)
        }
        ValueView::Str(s) => s.trim().parse().ok(),
        ValueView::Bool(b) => Some(i64::from(b)),
        ValueView::Mixin(inner, _) => slice_position(inner),
        ValueView::Scalar(inner) => slice_position(inner),
        ValueView::ContainerRef(_) => slice_position(&position.deref_container()),
        _ => None,
    }
}

/// Refuse what a subscript's code answered when it names a position before
/// the first element: `@a[*-5..*-1]` of three elements does not read the last
/// three.
// Cost: O(1) for a range, O(p) for a list of p positions.
pub(super) fn check_computed_positions(positions: &Value) -> Result<(), RuntimeError> {
    let before_first = if positions.is_range() {
        range_params(positions)
            .filter(|(start, end, _, excl_end)| {
                *start < 0 && *start <= end.saturating_sub(i64::from(*excl_end))
            })
            .map(|(start, ..)| start)
    } else {
        positions
            .as_list_items()
            .and_then(|items| items.iter().filter_map(slice_position).find(|i| *i < 0))
    };
    match before_first {
        Some(i) => Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(i)),
        None => Ok(()),
    }
}

impl Interpreter {
    /// Read the elements of `range` that the list or range `positions` names.
    /// A position past the end reads `Nil`; one in an open-ended range of
    /// positions ends the slice there.
    // Cost: O(p) over whole-number endpoints, p = positions named; O(e + p)
    // otherwise, e = elements of `range`.
    pub(super) fn slice_of_range(
        &mut self,
        range: &Value,
        positions: &Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let elements = RangeElements::of(range);
        if let Some((first, end, _, excl_end)) = position_params(positions) {
            if first < 0 && first <= end.saturating_sub(i64::from(excl_end)) {
                return Err(position_error(first));
            }
            let stop = if crate::vm::vm_var_ops::range_end_is_unbounded(end) {
                match elements.len() {
                    Some(len) => len,
                    // `(1..*)[2..*]` goes on without end, as its source does.
                    None => {
                        return self.try_compiled_method_or_interpret(
                            range.clone(),
                            "skip",
                            vec![Value::int(first)],
                        );
                    }
                }
            } else {
                end.saturating_add(i64::from(!excl_end))
            };
            return Ok(Value::array(
                (first..stop).map(|i| elements.get(range, i)).collect(),
            ));
        }
        let positions = crate::runtime::utils::value_to_list(positions);
        let len = elements.len().unwrap_or(i64::MAX);
        let mut out = Vec::with_capacity(positions.len());
        for position in &positions {
            let computed = self.eval_whatever_code_index(position, len);
            let position = computed.as_ref().unwrap_or(position);
            if position.is_range()
                || position.as_list_items().is_some()
                || matches!(position.view(), ValueView::Whatever)
            {
                self.stack.push(range.clone());
                self.stack.push(position.clone());
                self.exec_index_op_with_positional(is_positional)?;
                out.push(self.stack.pop().unwrap_or(Value::NIL));
                continue;
            }
            match slice_position(position) {
                Some(i) if i < 0 => return Err(position_error(i)),
                Some(i) => out.push(elements.get(range, i)),
                None => out.push(Value::NIL),
            }
        }
        Ok(Value::array(out))
    }
}
