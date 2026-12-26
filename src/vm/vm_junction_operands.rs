//! A `Junction` operand of a built-in infix: the operator runs once for each
//! eigenstate and answers a Junction of the results (#24296).
//!
//! The arithmetic and comparison operators thread in
//! `eval_binary_with_junctions`, over a function of two values. The operators
//! here work on the stack, so the whole opcode is run again for each
//! eigenstate.

use super::vm_call_autothread::unwrap_junction_value;
use super::vm_helpers_lazy::thread_right_first;
use super::*;

/// What runs an infix on the two operands on top of the stack.
type InfixOp = fn(&mut Interpreter) -> Result<(), RuntimeError>;

/// Whether `value` may be a Junction, in a container or not.
// Cost: O(1), tag probes.
#[inline]
fn may_be_junction(value: &Value) -> bool {
    value.is_junction_value() || value.is_container_ref() || value.is_scalar_item_value()
}

impl Interpreter {
    /// Threads the infix `name`, which `op` runs, over the Junctions among its
    /// two operands on the stack, and leaves the resulting Junction there.
    /// `false`, with the stack as it was, when neither operand is one or a
    /// user's candidate takes it whole.
    // Cost: O(1) without a Junction; else e calls of `op`, e = eigenstates.
    #[inline]
    pub(super) fn thread_infix(&mut self, name: &str, op: InfixOp) -> Result<bool, RuntimeError> {
        let [.., left, right] = self.stack.as_slice() else {
            return Ok(false);
        };
        if !may_be_junction(left) && !may_be_junction(right) {
            return Ok(false);
        }
        self.thread_infix_operands(name, op, true)
    }

    /// [`Self::thread_infix`] for an infix that takes its left operand whole.
    // Cost: as `thread_infix`.
    #[inline]
    pub(super) fn thread_infix_right(
        &mut self,
        name: &str,
        op: InfixOp,
    ) -> Result<bool, RuntimeError> {
        if !self.stack.last().is_some_and(may_be_junction) {
            return Ok(false);
        }
        self.thread_infix_operands(name, op, false)
    }

    // Cost: e calls of `op`, e = eigenstates; O(c) with a user's infix, c = its
    // candidates.
    #[cold]
    fn thread_infix_operands(
        &mut self,
        name: &str,
        op: InfixOp,
        left_too: bool,
    ) -> Result<bool, RuntimeError> {
        let [.., left, right] = self.stack.as_slice() else {
            return Ok(false);
        };
        let (left, right) = (left.clone(), right.clone());
        let of_left = if left_too {
            unwrap_junction_value(&left)
        } else {
            None
        };
        let of_right = unwrap_junction_value(&right);
        let over_right = match (&of_left, &of_right) {
            (None, None) => return Ok(false),
            (Some((left, _)), Some((right, _))) => thread_right_first(left, right),
            (left, _) => left.is_none(),
        };
        if self.user_infix_override(name) && self.user_infix_accepts_junction(name, &left, &right) {
            return Ok(false);
        }
        let Some((kind, eigenstates)) = (if over_right { of_right } else { of_left }) else {
            return Ok(false);
        };
        let below = self.stack.len() - 2;
        self.stack.truncate(below);
        let mut results = Vec::with_capacity(eigenstates.len());
        for eigenstate in eigenstates.iter() {
            let (l, r) = if over_right {
                (left.clone(), eigenstate.clone())
            } else {
                (eigenstate.clone(), right.clone())
            };
            self.stack.push(l);
            self.stack.push(r);
            // Over the Junction of the other operand, if that is one too.
            op(self)?;
            results.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        self.stack.push(Value::junction(kind, results));
        Ok(true)
    }

    /// `min` and `max` with a Junction operand: the operand itself is the
    /// answer, chosen by the truth of the threaded comparison, as in Rakudo's
    /// `(a cmp b) >= 0 ?? b !! a`. `None` when neither operand is a Junction.
    // Cost: O(1) without a Junction; else e comparisons, e = pairs of eigenstates.
    pub(super) fn min_max_of_junction(
        &mut self,
        is_min: bool,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !may_be_junction(left) && !may_be_junction(right) {
            return Ok(None);
        }
        if unwrap_junction_value(left).is_none() && unwrap_junction_value(right).is_none() {
            return Ok(None);
        }
        let takes_right = self.eval_binary_with_junctions(
            left.clone(),
            right.clone(),
            if is_min {
                |vm, l, r| {
                    Ok(Value::truth(!vm.orders_as(
                        l,
                        r,
                        std::cmp::Ordering::Less,
                    )?))
                }
            } else {
                |vm, l, r| {
                    Ok(Value::truth(!vm.orders_as(
                        l,
                        r,
                        std::cmp::Ordering::Greater,
                    )?))
                }
            },
        )?;
        let chosen = if takes_right.truthy() { right } else { left };
        Ok(Some(chosen.clone()))
    }

    /// Whether `left cmp right` is `order`.
    // Cost: as `cmp`.
    fn orders_as(
        &mut self,
        left: Value,
        right: Value,
        order: std::cmp::Ordering,
    ) -> Result<bool, RuntimeError> {
        let answer = self.cmp_value(left, right)?;
        Ok(crate::runtime::methods_collection_ops::sort::sort_result_to_ordering(&answer) == order)
    }
}
