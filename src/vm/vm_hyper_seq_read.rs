//! What reading a `HyperSeq` or `RaceSeq` without a method call does to it
//! (#24302): `for`, a store, `|$s`, an operator that iterates its operand.
//!
//! Such a sequence hands out one iterator. Rakudo's readers either take it
//! (the sequence is consumed) or go through `.cache` (it stays readable); both
//! throw `X::Seq::Consumed` once the iterator is gone. The methods are in
//! `builtins/method_table/instances/hyper_seq.rs`.

use super::*;
use crate::value::HyperRead;

impl Interpreter {
    /// `value` as a reader that iterates it once sees it: a hyper or race
    /// sequence becomes a `Seq` of its elements and is consumed. A `$` around
    /// it, and every other value, stay.
    // Cost: O(1) unless `value` is such a sequence, then its pending stage plus
    // O(n), n = its elements.
    pub(crate) fn take_hyper_seq(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !value.holds_seq_body() || value.is_seq_value() {
            return Ok(value);
        }
        self.read_hyper_seq(&value, HyperRead::Iterator)?;
        let items = match value.view() {
            ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => items.to_vec(),
            _ => return Ok(value),
        };
        Ok(Value::seq(items))
    }

    /// Note that `value` is read as `read` says, running its pending stage,
    /// when it is a hyper or race sequence, also one held in a `$` for a
    /// reader that caches it.
    // Cost: O(1) plus the pending stage.
    pub(crate) fn read_hyper_seq(
        &mut self,
        value: &Value,
        read: HyperRead,
    ) -> Result<(), RuntimeError> {
        if !value.holds_seq_body() || value.is_seq_value() {
            return Ok(());
        }
        let held = match read {
            HyperRead::Cache => value.descalarize(),
            _ => value,
        };
        let body = match held.view() {
            ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => std::sync::Arc::clone(&body),
            _ => return Ok(()),
        };
        self.reify_hyper_stage(held)?;
        if body.read_hyper(read) {
            Ok(())
        } else {
            Err(crate::builtins::method_table::hyper_seq_consumed_error(
                held,
            ))
        }
    }
}
