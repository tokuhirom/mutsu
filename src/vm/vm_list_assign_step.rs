//! The run-time parts of a list assignment to slices whose width the source
//! does not say: `(@a[@i], %h{f()}, $c) = LIST`.
//!
//! The compiler (`compiler/list_assign_slices.rs`) evaluates such a subscript
//! first, keeps it with its width, and takes that many values for the target.

use super::*;
use crate::opcode::ListAssignStep;

impl Interpreter {
    /// [`OpCode::ListAssignStep`].
    // Cost: O(k) for a width, k = selected elements; O(n) for the snapshot and
    // for a take, n = values left; plus the calls of a WhateverCode subscript.
    pub(super) fn list_assign_step(&mut self, step: ListAssignStep) -> Result<(), RuntimeError> {
        match step {
            ListAssignStep::Width {
                is_positional,
                after_rest,
            } => {
                let index = self.stack.pop().unwrap_or(Value::NIL);
                let target = self.stack.pop().unwrap_or(Value::NIL);
                let (index, width) = self.sized_subscript(index, &target, is_positional)?;
                self.stack.push(index);
                self.stack.push(Value::int(match width {
                    Some(width) => width as i64,
                    None => i64::from(!after_rest),
                }));
            }
            ListAssignStep::Snapshot => {
                if !self.stack.last().is_some_and(stays_lazy) {
                    // A `gather` or `.map` that has not run yet has no elements.
                    if let Some(list) = self.stack.last().map(Value::deref_container)
                        && let ValueView::Seq(body) = list.descalarize().view()
                    {
                        self.pull_seq_values(&body)?;
                    }
                    self.exec_decont_list_elems_op()?;
                }
            }
            ListAssignStep::Take {
                offset,
                at_most_one,
            } => {
                let width = self.stack.pop().unwrap_or(Value::NIL);
                let list = self.stack.pop().unwrap_or(Value::NIL);
                let mut count = width.as_int().map_or(1, |n| n.max(0) as usize);
                if at_most_one {
                    count = count.min(1);
                }
                let (rest, values) = self.take_values(list, count, offset as usize)?;
                self.stack.push(rest);
                self.stack.push(values);
            }
        }
        Ok(())
    }

    /// `index` with its `*`, WhateverCodes and endless Ranges settled for
    /// `target`, as a list, and the number of elements it selects; `None` for
    /// a subscript that names one element.
    fn sized_subscript(
        &mut self,
        index: Value,
        target: &Value,
        is_positional: bool,
    ) -> Result<(Value, Option<usize>), RuntimeError> {
        let mut index = self.itemized_as_single_subscript(index.into_deref(), is_positional)?;
        let target = target.deref_container().descalarize().clone();
        if is_positional {
            index = self.resolve_whatever_index_for_target(index, Some(&target));
        } else if matches!(index.view(), ValueView::Whatever)
            && let ValueView::Hash(map) = target.view()
        {
            index = Value::array(map.keys().map(|key| Value::str(key.to_string())).collect());
        } else if matches!(index.view(), ValueView::Whatever)
            && matches!(
                target.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
        {
            let keys = self.try_compiled_method_or_interpret(target, "keys", vec![])?;
            index = Value::array(crate::runtime::value_to_list(&keys));
        }
        if !super::vm_hyper_method_ops::hyper_subscript_index_is_slice(&index) {
            return Ok((Value::array(vec![index]), None));
        }
        let keys = crate::runtime::value_to_list(&index);
        let width = keys.len();
        Ok((Value::array(keys), Some(width)))
    }

    /// `count` values past the first `offset`, after what
    /// follows them.
    fn take_values(
        &mut self,
        list: Value,
        count: usize,
        offset: usize,
    ) -> Result<(Value, Value), RuntimeError> {
        let (rest, values) = if stays_lazy(&list) {
            // The variable that keeps the list between two takes itemized it.
            let list = list.deref_container().descalarize().clone();
            let skipped = Value::int(offset as i64);
            let mut from = self.try_compiled_method_or_interpret(list, "skip", vec![skipped])?;
            // Read twice below.
            if matches!(from.view(), ValueView::Seq(_)) {
                from = self.try_compiled_method_or_interpret(from, "cache", vec![])?;
            }
            // Read now, or the elements still to be computed count as missing.
            let mut head = match from.view() {
                ValueView::LazyList(lazy) => self.force_lazy_list_vm_n(&lazy, count)?,
                ValueView::Seq(body) => {
                    self.reify_seq_body_prefix(&body, count)?;
                    crate::runtime::value_to_list(&from)
                }
                _ => crate::runtime::value_to_list(&from),
            };
            head.truncate(count);
            let count = Value::int(count as i64);
            let rest = self.try_compiled_method_or_interpret(from, "skip", vec![count])?;
            (rest, head)
        } else {
            let mut values = crate::runtime::value_to_list(&list);
            let mut from = values.split_off(offset.min(values.len()));
            let rest = from.split_off(count.min(from.len()));
            (Value::real_array(rest), from)
        };
        Ok((rest, Value::array(values)))
    }
}

/// Whether the right-hand side `list` has no end to read up to.
fn stays_lazy(list: &Value) -> bool {
    let list = list.deref_container();
    Interpreter::is_lazy_pipe_source(list.descalarize())
}
