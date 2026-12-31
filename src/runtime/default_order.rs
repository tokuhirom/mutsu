//! The order `sort`, `min`, `max` and `minmax` use when the call names none:
//! `cmp`. The pure `compare_values` is that order for built-in values; an
//! object that stringifies or numifies through a method of its class is
//! ordered by `Interpreter::cmp_value`, which calls the method.

use crate::runtime::Interpreter;
use crate::value::compare::may_hold_object;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// Whether `value` is, or holds in a pair or a list, an object that only
    /// `cmp_value` can order. A value nested deeper than the bound, which may
    /// contain itself, is taken to hold one: `cmp_value` guards the stack.
    // Cost: O(n), n = nested values, with one memoized method probe an object.
    pub(crate) fn needs_dispatched_order(&mut self, value: &Value) -> bool {
        may_hold_object(value) && self.holds_dispatched_order(value, 32)
    }

    /// [`Self::needs_dispatched_order`] down to `depth` levels.
    // Cost: as there.
    fn holds_dispatched_order(&mut self, value: &Value, depth: u8) -> bool {
        if depth == 0 {
            return true;
        }
        let value = value.deref_container();
        let value = value.descalarize();
        match value.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_stringifier_operand(value)
                    || ["Bridge", "Numeric", "Num"]
                        .into_iter()
                        .any(|name| self.has_user_method(class_name.as_str(), name))
                        && self.is_real_role_object(value)
                    // Refused there.
                    || self.is_outside_any(value)
            }
            ValueView::Pair(_, held) => self.holds_dispatched_order(held, depth - 1),
            ValueView::ValuePair(key, held) => {
                self.holds_dispatched_order(key, depth - 1) || self.holds_dispatched_order(held, depth - 1)
            }
            _ => value
                .as_list_items()
                .is_some_and(|items| items.iter().any(|item| self.holds_dispatched_order(item, depth - 1))),
        }
    }

    /// `left cmp right` as a sign, or the ambiguity of a `Real` and a `Code`.
    // Cost: that of the comparison, plus `needs_dispatched_order`'s.
    pub(crate) fn default_order(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<i32, RuntimeError> {
        if let Some(err) = crate::runtime::cmp_candidate_tie::cmp_candidate_tie(left, right) {
            return Err(err);
        }
        self.order_by_cmp(left, right)
    }

    /// [`Self::default_order`] for values that no such ambiguity can meet: the
    /// keys a `:by` answers.
    // Cost: that of the comparison, plus `needs_dispatched_order`'s.
    pub(crate) fn order_by_cmp(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<i32, RuntimeError> {
        // The order of a Junction is a Junction, which is neither of the orders
        // an extreme is looked for with.
        if is_junction(left) || is_junction(right) {
            return Ok(0);
        }
        if self.needs_dispatched_order(left) || self.needs_dispatched_order(right) {
            return crate::runtime::methods_collection_ops::sort::dispatched_cmp_ordering(
                self, left, right,
            )
            .map(|order| order as i32);
        }
        // A string is compared with the text of the other side.
        if left.is_str_value() != right.is_str_value() {
            self.reify_for_pure_text(left)?;
            self.reify_for_pure_text(right)?;
        }
        Ok(crate::runtime::compare_values(left, right))
    }

    /// The Range `minmax` answers for `values`; `Inf..-Inf` for none.
    // Cost: O(e) comparisons, e = elements, nested lists included.
    pub(crate) fn minmax_of<'a>(
        &mut self,
        values: impl Iterator<Item = &'a Value>,
    ) -> Result<Value, RuntimeError> {
        let range =
            crate::runtime::minmax_bounds::minmax_by(values, &mut |left: &Value, right: &Value| {
                self.default_order(left, right)
            })?;
        self.thread_range_ends(range)
    }

    /// The Range `minmax` answers; one with a Junction for an end is a Junction
    /// of Ranges, as `..` makes it.
    // Cost: O(1), or a Range for each pair of eigenstates.
    pub(crate) fn thread_range_ends(&mut self, range: Value) -> Result<Value, RuntimeError> {
        let ends = match range.view() {
            ValueView::GenericRange {
                start,
                end,
                excl_start: false,
                excl_end: false,
            } if is_junction(start) || is_junction(end) => ((**start).clone(), (**end).clone()),
            _ => return Ok(range),
        };
        self.stack.push(ends.0);
        self.stack.push(ends.1);
        self.exec_make_range_op()?;
        Ok(self.stack.pop().unwrap_or(range))
    }
}

/// Whether `value` is a Junction, itself or in a container.
// Cost: O(1).
pub(crate) fn is_junction(value: &Value) -> bool {
    match value.view() {
        ValueView::Junction { .. } => true,
        ValueView::ContainerRef(..) | ValueView::Scalar(..) => matches!(
            value.deref_container().descalarize().view(),
            ValueView::Junction { .. }
        ),
        _ => false,
    }
}
