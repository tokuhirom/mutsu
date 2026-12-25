//! The targets of an element-wise assignment whose left side is not a plain
//! variable: `@a.values »+=» 1`, `(%h.values) X= 5`, `$c.a Z+= 1, 2` (#23204).
//!
//! The left side denotes containers -- the elements of an `Array`, the values
//! of a `Hash`, or the containers a `List`/`Seq` holds. `OpCode::AssignTargets`
//! settles them before the operator runs, so the left side is evaluated (and a
//! `Seq` pulled) once; `OpCode::AssignThroughTargets` stores the results
//! through them. A left element that is no container is immutable, as in
//! Rakudo.

use super::*;
use crate::ast::ReadonlyKind;
use crate::value::ValueView;

impl Interpreter {
    /// Replace the left side on the stack by its assignment targets: for a
    /// hyper operator the structure it descends into (an `Array` and a `Hash`
    /// stay themselves), for `X`/`Z` the List of the element containers.
    // Cost: O(e), e = elements of the left side.
    pub(super) fn exec_assign_targets(&mut self, hyper: bool) -> Result<(), RuntimeError> {
        let left = self.stack.pop().unwrap_or(Value::NIL);
        // `my \x = @a[0, 2]; x X= 5`: the name's cell holds a slice, whose
        // elements are the targets.
        let left = if !hyper && left.is_container_ref() && left.is_bound_slice() {
            left.deref_container()
        } else {
            left
        };
        // A deferred `.grep` or `.map` runs now: its elements are the targets.
        self.reify_map_grep_seq(&left)?;
        let targets = match left.view() {
            ValueView::ContainerRef(_)
            | ValueView::HashEntryRef { .. }
            | ValueView::Proxy { .. } => {
                if hyper {
                    left
                } else {
                    Value::array(vec![left])
                }
            }
            // `$(@a) X+= 1`: one item, and no container to assign to.
            ValueView::Array(_, kind) if !hyper && kind.is_real_array() && kind.is_itemized() => {
                return Err(RuntimeError::new(
                    "Cannot assign to a readonly variable or a value",
                ));
            }
            ValueView::Array(_, kind) if !hyper && kind.is_real_array() => {
                match Self::array_element_cells(&left) {
                    Some(cells) => Value::array(cells),
                    None => left,
                }
            }
            ValueView::Array(_, kind) if kind.is_real_array() => left,
            ValueView::Hash(_) if hyper => left,
            // `%h X= 3`: a hash lists its Pairs, which take no assignment.
            ValueView::Hash(_)
            | ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_) => {
                let bare = if hyper {
                    left.descalarize().clone()
                } else {
                    left
                };
                Value::array(self.cross_operand_list(&bare)?)
            }
            _ => left,
        };
        self.stack.push(targets);
        Ok(())
    }

    /// Store the results of an element-wise assignment through the targets
    /// `OpCode::AssignTargets` left under them.
    // Cost: O(r), r = leaves of the result.
    pub(super) fn exec_assign_through_targets(
        &mut self,
        source: crate::opcode::ThroughSource,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::ThroughSource;
        let top = self.stack.pop().unwrap_or(Value::NIL);
        let value = match source {
            // `[targets, result]`: the hyper operator's result is the value.
            ThroughSource::Hyper => {
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                self.store_through_targets(&targets, &top, true)?;
                top
            }
            // `[targets, results, mutated]`: the per-pair results are the value.
            ThroughSource::Meta => {
                let results = self.stack.pop().unwrap_or(Value::NIL);
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                // An empty right side pairs with nothing: no target is
                // assigned, not even an immutable one.
                if !crate::runtime::value_to_list(&results).is_empty() {
                    self.store_meta_results(&targets, &top)?;
                }
                results
            }
            // `[targets, result, right]`: a right side that may be longer than
            // the target cycles it, each step seeing the updated slot.
            ThroughSource::Cycled(op) => {
                let right = top;
                let top = self.stack.pop().unwrap_or(Value::NIL);
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                let op = Value::str(op.as_str().to_string());
                let merged = self.builtin_hyper_assign_merge(&[
                    targets.descalarize().clone(),
                    top.clone(),
                    right,
                    op,
                ])?;
                self.store_through_targets(&targets, &merged, true)?;
                self.builtin_hyper_assign_view(&[merged, top])?
            }
        };
        self.stack.push(value);
        Ok(())
    }

    /// Store the results of an `X`/`Z` assignment, one for each target: it is
    /// assigned whole, as `=` assigns it (`@a X= [5, 6]` makes each element
    /// that array, `($a, @b) X= 5` makes `@b` `[5]`).
    // Cost: O(r), r = elements stored.
    fn store_meta_results(&mut self, targets: &Value, result: &Value) -> Result<(), RuntimeError> {
        use crate::runtime::utils::{is_shaped_array, shaped_array_leaves};
        if is_shaped_array(targets) && is_shaped_array(result) {
            self.check_aggregate_element_types(targets, &shaped_array_leaves(result))?;
            targets.replace_container_contents(result);
            return Ok(());
        }
        let cells = match targets.view() {
            ValueView::Array(items, kind) if !kind.is_real_array() => items.to_vec(),
            _ => return self.store_through_targets(targets, result, false),
        };
        let results = crate::runtime::value_to_list_for_receiver(result);
        for (cell, item) in cells.iter().zip(results) {
            // `Z+=` stops at the shorter side: a target it did not reach is
            // still itself.
            if is_same_cell(cell, &item) {
                continue;
            }
            let stored = match cell.view() {
                ValueView::ContainerRef(held) => {
                    if matches!(
                        held.readonly_kind(),
                        Some(ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep)
                    ) {
                        return Err(self.assignment_ro_error_for(held.load()));
                    }
                    self.assign_lvalue_container(cell, item).transpose()?
                }
                ValueView::Array(_, kind) if kind.is_real_array() => {
                    self.store_into_aggregate_lvalue(cell, item)?
                }
                ValueView::Hash(_) => self.store_into_aggregate_lvalue(cell, item)?,
                ValueView::Array(..) | ValueView::Junction { .. } => {
                    self.store_through_targets(cell, &item, false)?;
                    continue;
                }
                _ => self.assign_lvalue_container(cell, item).transpose()?,
            };
            if stored.is_none() {
                return Err(RuntimeError::assignment_ro_value(cell.clone()));
            }
        }
        Ok(())
    }

    // Cost: O(r), r = leaves of `result`.
    fn store_through_targets(
        &mut self,
        target: &Value,
        result: &Value,
        hyper: bool,
    ) -> Result<(), RuntimeError> {
        match target.view() {
            ValueView::ContainerRef(cell) => {
                let held = cell.load();
                if descends_together(&held, result) {
                    return self.store_through_targets(&held, result, hyper);
                }
                // An element that holds a bare value is named by the refusal.
                if matches!(
                    cell.readonly_kind(),
                    Some(ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep)
                ) {
                    return Err(self.assignment_ro_error_for(held));
                }
            }
            ValueView::Array(_, kind) => {
                let cells = if kind.is_real_array() {
                    Self::array_element_cells(target)
                } else {
                    Some(crate::runtime::value_to_list_for_receiver(target))
                };
                // A native or shaped array has no element containers to hand
                // out: it takes its merged contents whole.
                let results = crate::runtime::value_to_list_for_receiver(result);
                let Some(cells) = cells else {
                    let mut merged = crate::runtime::value_to_list_for_receiver(target);
                    for (slot, item) in merged.iter_mut().zip(results) {
                        *slot = item;
                    }
                    self.store_into_aggregate_lvalue(target, Value::array(merged))?;
                    return Ok(());
                };
                for (cell, item) in cells.iter().zip(&results) {
                    // `Z+=` stops at the shorter side: a target it did not
                    // reach is still itself.
                    if !is_same_cell(cell, item) {
                        self.store_through_targets(cell, item, hyper)?;
                    }
                }
                return Ok(());
            }
            ValueView::Hash(_) => {
                if let ValueView::Hash(results) = result.view() {
                    let cells = target
                        .hash_element_cells(|key, cell| (key.to_string(), cell))
                        .unwrap_or_default();
                    // A key only the right side has is a new entry.
                    if cells.len() == results.len()
                        && cells.iter().all(|(key, _)| results.contains_key(key))
                    {
                        for (key, cell) in &cells {
                            if let Some(item) = results.get(key) {
                                self.store_through_targets(cell, item, hyper)?;
                            }
                        }
                        return Ok(());
                    }
                }
                self.store_into_aggregate_lvalue(target, result.clone())?;
                return Ok(());
            }
            // `(@a | @b) X+= 1` assigns the result to `@a` and to `@b`; a hyper
            // operator has a result for each.
            ValueView::Junction { values, .. } => {
                let states: Vec<Value> = values.iter().cloned().collect();
                let results = match (hyper, result.view()) {
                    (true, ValueView::Junction { values, .. }) if values.len() == states.len() => {
                        Some(values.iter().cloned().collect::<Vec<_>>())
                    }
                    _ => None,
                };
                for (i, state) in states.iter().enumerate() {
                    if !matches!(state.view(), ValueView::Array(_, kind) if kind.is_real_array())
                        && !matches!(state.view(), ValueView::Hash(_))
                    {
                        return Err(RuntimeError::assignment_ro_value(state.clone()));
                    }
                    match &results {
                        Some(results) => self.store_through_targets(state, &results[i], hyper)?,
                        None => {
                            let _stored = self.store_into_aggregate_lvalue(
                                state,
                                Value::array(vec![result.clone()]),
                            )?;
                        }
                    }
                }
                return Ok(());
            }
            ValueView::Pair(_, held) | ValueView::ValuePair(_, held) => {
                if let ValueView::Pair(_, item) | ValueView::ValuePair(_, item) = result.view() {
                    return self.store_through_targets(held, item, hyper);
                }
            }
            _ => {}
        }
        match self.assign_lvalue_container(target, result.clone()) {
            Some(stored) => stored.map(|_| ()),
            None => Err(RuntimeError::assignment_ro_value(target.clone())),
        }
    }
}

/// Whether both are the one Scalar container.
// Cost: O(1).
pub(super) fn is_same_cell(a: &Value, b: &Value) -> bool {
    match (a.view(), b.view()) {
        (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        _ => false,
    }
}

/// Whether a hyper operator's `result` for a container holding `held` is the
/// element-wise one (`»+=»` over a nested array), stored element by element, and
/// not one value for the container.
// Cost: O(1).
fn descends_together(held: &Value, result: &Value) -> bool {
    matches!(
        (held.view(), result.view()),
        (
            ValueView::Array(..),
            ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
        ) | (ValueView::Hash(_), ValueView::Hash(_))
    )
}
