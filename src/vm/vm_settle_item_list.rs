//! A `List` that has not run yet, held in a `$` container
//! (`my $l = @a.map({...}).List`).
//!
//! It is stored as a `Seq` body behind a `List` view (`SeqView::ItemList`), so
//! that its source runs on the first read, as Rakudo's does. An operator or a
//! core routine that asks whether an operand is an itemized List looks for an
//! itemized `Array` node: the operand is turned into one where it is read.

use super::*;
use crate::value::SeqView;

impl Interpreter {
    /// `value` as the itemized List it is when it is a `$`-held List still
    /// backed by a `Seq` body; any other value, and a List that is lazy, as it
    /// is.
    // Cost: O(1) for any other value; else O(e) plus the source's own work,
    // e = elements.
    pub(crate) fn settle_item_list(&mut self, value: Value) -> Result<Value, RuntimeError> {
        // Tag-probed before `view()`, which materializes a lazy `Match`.
        if !value.is_seq_value() {
            return Ok(value);
        }
        let body = match value.view() {
            ValueView::Seq(body) if body.view() == SeqView::ItemList && !body.is_lazy() => {
                std::sync::Arc::clone(&body)
            }
            _ => return Ok(value),
        };
        Ok(Value::array(self.reify_seq_body(&body)?).item())
    }

    /// [`Self::settle_item_list`] for each argument of a core routine.
    // Cost: O(n) tag probes, n = arguments, plus what each one settled costs.
    pub(crate) fn settle_item_list_args(&mut self, args: &mut [Value]) -> Result<(), RuntimeError> {
        for arg in args.iter_mut().filter(|arg| arg.is_seq_value()) {
            *arg = self.settle_item_list(arg.clone())?;
        }
        Ok(())
    }

    /// [`Self::settle_item_list`] for the `n` operands on top of the stack.
    // Cost: as `settle_item_list_args`.
    pub(super) fn settle_item_list_operands(&mut self, n: usize) -> Result<(), RuntimeError> {
        let base = self.stack.len().saturating_sub(n);
        for at in base..self.stack.len() {
            if self.stack[at].is_seq_value() {
                let operand = std::mem::replace(&mut self.stack[at], Value::NIL);
                self.stack[at] = self.settle_item_list(operand)?;
            }
        }
        Ok(())
    }

    /// The number a `Seq` or a List behind one is to a numeric operator: how
    /// many elements it has. Any other value as it is.
    // Cost: O(1) for any other value; else the source's own work.
    pub(crate) fn seq_operand_count(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !value.holds_seq_body() {
            return Ok(value);
        }
        self.stack.push(value);
        self.exec_num_coerce_op()?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }
}
