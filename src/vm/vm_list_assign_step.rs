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
            ListAssignStep::Values(count) => {
                let list = self.stack.pop().unwrap_or(Value::NIL);
                let values = self.leading_values(list, count as usize)?;
                self.stack.push(Value::real_array(values));
            }
            ListAssignStep::Spread(count) => {
                let list = self.stack.pop().unwrap_or(Value::NIL);
                let values = self.leading_values(list, count as usize)?;
                self.stack.extend(values.into_iter().rev());
            }
            ListAssignStep::Settle(count) => self.settle_values(count as usize)?,
        }
        Ok(())
    }

    /// The first `count` values of `list`, off their containers.
    // Cost: O(count) for a list of plain elements; else a slice subscript and
    // one element read per value.
    fn leading_values(&mut self, list: Value, count: usize) -> Result<Vec<Value>, RuntimeError> {
        let list = list.into_deref();
        let own_comma = !self.dispatch.user_declared_infix_ops.is_empty()
            && self
                .dispatch
                .user_declared_infix_ops
                .contains_key("infix:<,>");
        if !own_comma && let Some(values) = plain_leading_values(&list, count) {
            return Ok(values);
        }
        self.stack.push(list);
        let keys = (0..count as i64).map(Value::int);
        if own_comma {
            // The program's own comma operator lists the targets as well.
            self.stack.extend(keys);
            if !self.try_comma_overload(count as u32)? {
                let from = self.stack.len().saturating_sub(count);
                let keys = self.stack.split_off(from);
                self.stack.push(Value::array(keys));
            }
        } else {
            self.stack.push(Value::array(keys.collect()));
        }
        self.exec_index_op_with_positional(true)?;
        self.decont_native_pos_ref_on_top()?;
        self.exec_decont_list_elems_op()?;
        let taken = self.stack.pop().unwrap_or(Value::NIL);
        // A value the list does not have is what the subscript says it is.
        (0..count as i64)
            .map(|at| {
                self.stack.push(taken.clone());
                self.stack.push(Value::int(at));
                self.exec_index_op_with_positional(true)?;
                Ok(self.stack.pop().unwrap_or(Value::NIL))
            })
            .collect()
    }

    /// [`ListAssignStep::Settle`].
    /// A Slip among them gives its elements, as in the list they were written
    /// as.
    // Cost: O(count + s), s = elements of Slips, plus the FETCH of each Proxy.
    fn settle_values(&mut self, count: usize) -> Result<(), RuntimeError> {
        let from = self.stack.len().saturating_sub(count);
        let mut values = self.stack.split_off(from);
        for value in &mut values {
            let plain = std::mem::replace(value, Value::NIL)
                .into_deref()
                .into_descalarized();
            *value = if plain.is_proxy_value() {
                self.auto_fetch_proxy(&plain)?
            } else {
                plain
            };
        }
        if values
            .iter()
            .any(|value| matches!(value.view(), ValueView::Slip(_)))
        {
            let mut items = Vec::with_capacity(count);
            for value in values {
                match value.view() {
                    ValueView::Slip(slipped) => items.extend(slipped.iter().cloned()),
                    _ => items.push(value),
                }
            }
            values = self.leading_values(Value::array(items), count)?;
        }
        self.stack.extend(values.into_iter().rev());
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

/// The first `count` elements of `list`, off their containers, when it is an
/// Array or a List that has them all as ordinary values.
// Cost: O(count).
fn plain_leading_values(list: &Value, count: usize) -> Option<Vec<Value>> {
    let list = list.descalarize();
    let ValueView::Array(items, kind) = list.view() else {
        return None;
    };
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, list);
    if items.len() < count {
        return None;
    }
    (0..count as i64)
        .map(|at| {
            let value = items.plain_positional_read(kind, at)?.into_descalarized();
            (!value.is_proxy_value() && !value.is_container_ref()).then_some(value)
        })
        .collect()
}
