//! The elements of a Range that the pure expansion (`value::to_list`) cannot
//! list: its ends are objects, type objects or values of different kinds. Such a
//! Range steps by `.succ` while the value is not `after` its end by `cmp`, and
//! one whose start has no `.succ` refuses to iterate (#25433).

use super::*;
use std::cmp::Ordering;

/// How many elements of such a Range are listed before the rest is left to be
/// computed on demand.
const LISTED_AT_ONCE: usize = 1000;

/// Whether the Range from `start` to `end` steps by method calls. Numbers,
/// strings and a pair of them are listed by the pure expansion, and a code end
/// (`0 .. *-1`) waits for the array it indexes.
// Cost: O(1).
pub(super) fn steps_by_calls(start: &Value, end: &Value) -> bool {
    let is_code = |v: &Value| {
        matches!(
            v.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        )
    };
    let is_plain = |v: &Value| {
        v.is_numeric()
            || v.is_str_value()
            || matches!(
                v.view(),
                ValueView::Whatever
                    | ValueView::HyperWhatever
                    | ValueView::Bool(_)
                    | ValueView::Enum { .. }
                    | ValueView::Mixin(..)
                    | ValueView::Scalar(_)
            )
    };
    if is_code(start) || is_code(end) {
        return false;
    }
    match start.view() {
        ValueView::Whatever | ValueView::HyperWhatever => false,
        // `-Inf` is its own `.succ`.
        ValueView::Num(n) if n.is_infinite() || n.is_nan() => false,
        // A string start compares its end as text.
        ValueView::Str(_) => matches!(end.view(), ValueView::Instance { .. }),
        _ => !is_plain(start) || !is_plain(end),
    }
}

impl Interpreter {
    /// The elements of a Range that [`steps_by_calls`]; `None` for one that
    /// another path lists (two `Date`s, a `Date` without an end).
    // Cost: O(min(n, LISTED_AT_ONCE)) calls of `.succ` and `cmp`, n = elements of
    // the range; the rest, and a range without an end, is computed on demand.
    pub(super) fn walked_range_list(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } = value.view()
        else {
            return Ok(None);
        };
        let is_date = |v: &Value| {
            matches!(v.view(), ValueView::Instance { attributes, .. }
                if crate::value::temporal_core::is_date(&attributes.as_map()))
        };
        if !steps_by_calls(start, end)
            || (is_date(start) && is_date(end))
            || crate::runtime::unbounded_range::first(value).is_some()
        {
            return Ok(None);
        }
        let (start, end) = (start.as_ref().clone(), end.as_ref().clone());
        let endless = matches!(end.view(), ValueView::Whatever | ValueView::HyperWhatever)
            || (end.is_numeric() && end.to_f64() == f64::INFINITY);
        let mut current = if excl_start {
            self.try_compiled_method_or_interpret(start.clone(), "succ", vec![])?
        } else {
            start.clone()
        };
        if !endless && !self.range_goes_on(&current, &end, excl_end)? {
            return Ok(Some(Value::array(Vec::new())));
        }
        if self.collect_can_methods(&start, "succ").is_empty() {
            let mut attrs = crate::value::ValueMap::default();
            attrs.insert("min".to_string(), start);
            return Err(RuntimeError::typed("X::Range::CannotIterate", attrs));
        }
        if endless {
            return Ok(Some(self.endless_succ_seq(current)?));
        }
        // The one element of `Str..Str` is not stepped.
        if excl_end || !is_str_type(&current) || !is_str_type(&end) {
            let mut items = Vec::new();
            loop {
                if items.len() >= LISTED_AT_ONCE {
                    return self.rest_of_walk(items, current, end, excl_end).map(Some);
                }
                let next = match crate::builtins::value_succ(&current) {
                    Some(next) => next,
                    None => {
                        self.try_compiled_method_or_interpret(current.clone(), "succ", vec![])?
                    }
                };
                items.push(std::mem::replace(&mut current, next));
                if !self.range_goes_on(&current, &end, excl_end)? {
                    break;
                }
            }
            return Ok(Some(Value::array(items)));
        }
        Ok(Some(Value::array(vec![current])))
    }

    /// Whether `current` is still inside a range that ends at `end`.
    // Cost: O(1) plus the dispatched `cmp`.
    fn range_goes_on(
        &mut self,
        current: &Value,
        end: &Value,
        excl_end: bool,
    ) -> Result<bool, RuntimeError> {
        // Two type objects are the same without a look at their text.
        let same_type = matches!((current.view(), end.view()),
            (ValueView::Package(a), ValueView::Package(b)) if a == b);
        let order = if same_type {
            if is_str_type(current) {
                // Read as text, which warns.
                self.coerce_str_compare_sources(current.clone(), Value::str(String::new()), None)?;
            }
            Ordering::Equal
        } else {
            crate::runtime::methods_collection_ops::sort::dispatched_cmp_ordering(
                self, current, end,
            )?
        };
        Ok(match order {
            Ordering::Less => true,
            Ordering::Equal => !excl_end,
            Ordering::Greater => false,
        })
    }
}

// Cost: O(1).
fn is_str_type(value: &Value) -> bool {
    matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Str"))
}
