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

/// Which assignment stores through the targets.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ThroughStore {
    /// `X=` and `Z=`: each target takes a result whole.
    Meta,
    /// `»+=»`: the leaves of the result are assigned.
    Hyper,
    /// `».=method`: as `Hyper`, and what held an array takes a new one.
    Method,
}

/// The value of `left »+=» right` beside a `right` that is no list: the left
/// side itself, whose elements a later store reaches (`(@a »+=» 1)[0] = 7`).
/// `None` for one scalar, whose value is the result.
// Cost: O(1).
fn assigned_side(targets: &Value) -> Option<Value> {
    let held = targets.deref_container();
    match held.view() {
        ValueView::Array(..) | ValueView::Hash(_) if targets.is_container_ref() => {
            Some(held.item())
        }
        ValueView::Array(..) | ValueView::Hash(_) => Some(held),
        _ => None,
    }
}

/// The value of `left »+=» right` for a list on the right: each array that
/// stands beside a list answers a new one with the same element containers.
/// `None` where `left` is not such an array.
// Cost: O(e), e = elements of `left` at the levels beside a list.
fn array_of_assigned(left: &Value, right: &Value) -> Option<Value> {
    let held = left.deref_container();
    let right = right.deref_container();
    let ValueView::Array(data, kind) = held.view() else {
        return None;
    };
    if !kind.is_real_array() || !super::vm_hyper_ops::is_listy(&right) {
        return None;
    }
    let mut cells = Interpreter::array_element_cells(held.descalarize())?;
    let is_array = |cell: &Value| {
        cell.with_deref(
            |held| matches!(held.view(), ValueView::Array(_, kind) if kind.is_real_array()),
        )
    };
    if cells.iter().any(is_array) {
        let beside = crate::runtime::value_to_list(right.descalarize());
        for (cell, item) in cells.iter_mut().zip(beside.iter().cycle()) {
            if let Some(answer) = array_of_assigned(cell, item) {
                *cell = answer.item().into_container_ref();
            }
        }
    }
    let mut answer = crate::value::ArrayData::new(cells);
    answer.value_type = data.value_type.clone();
    answer.declared_type = data.declared_type.clone();
    Some(Value::array_with_kind(
        crate::gc::Gc::new(answer),
        crate::value::ArrayKind::Array,
    ))
}

impl Interpreter {
    // Cost: O(1) for a scalar cell, plus any user-defined store.
    pub(super) fn store_hyper_leaf(
        &mut self,
        cell: &Value,
        result: &Value,
    ) -> Result<(), RuntimeError> {
        self.store_through_targets(cell, result, ThroughStore::Hyper)
    }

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

    /// The value of `targets »OP=» right` (`plain`: of `targets »=» right`),
    /// `result` being what the operator answered.
    // Cost: O(1), or as `array_of_assigned`.
    fn hyper_assigned_value(
        &self,
        targets: &Value,
        result: Value,
        right: &Value,
        plain: bool,
    ) -> Value {
        let aggregate = targets.with_deref(|held| match held.view() {
            ValueView::Array(_, kind) => kind.is_real_array(),
            held => matches!(held, ValueView::Hash(_)),
        });
        if let Some(array) = array_of_assigned(targets, right) {
            return if targets.is_container_ref() {
                array.item()
            } else {
                array
            };
        }
        // `@a »=» 3` answers a new array of values.
        if plain && aggregate {
            return if targets.is_container_ref() {
                result.item()
            } else {
                result
            };
        }
        assigned_side(targets).unwrap_or(result)
    }

    /// Store the results of an element-wise assignment through the targets
    /// `OpCode::AssignTargets` left under them. Nobody reads the value of a
    /// `sunk` one.
    // Cost: O(r), r = leaves of the result.
    pub(super) fn exec_assign_through_targets(
        &mut self,
        source: crate::opcode::ThroughSource,
        sunk: bool,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::ThroughSource;
        let top = self.stack.pop().unwrap_or(Value::NIL);
        let value = match source {
            // `[targets, result]`: the targets are the value, or a new array of
            // their containers.
            ThroughSource::Hyper => {
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                self.store_through_targets(&targets, &top, ThroughStore::Hyper)?;
                match self.topic_state.hyper_assigned.take() {
                    _ if sunk => top,
                    Some((right, plain)) => self.hyper_assigned_value(&targets, top, &right, plain),
                    None => assigned_side(&targets).unwrap_or(top),
                }
            }
            // `[targets, result]`: what the targets hold now is the value.
            ThroughSource::HyperMethod(method) => {
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                let held = targets.deref_container();
                // `$n».=succ` steps the one element of a list of `$n`'s value.
                if !held.is_nil()
                    && !matches!(held.view(), ValueView::Package(_))
                    && is_one_item(&held)
                {
                    return Err(self.assignment_ro_error_for(held));
                }
                // A nodal method answers one value for each top element, which
                // the element takes whole (`@a».=reverse`).
                let cells = super::vm_hyper_method_ops::is_nodal_list_method(method.as_str())
                    .then(|| Self::array_element_cells(held.descalarize()))
                    .flatten();
                match cells {
                    Some(cells) => self.store_meta_results(&Value::array(cells), &top)?,
                    None => self.store_through_targets(&targets, &top, ThroughStore::Method)?,
                }
                if targets.is_container_ref() {
                    targets.deref_container().item()
                } else {
                    // The answer is assigned to the array: its elements are
                    // new containers, and one bound before (`my \e := @a[0]`)
                    // is of the old contents.
                    targets.renew_element_containers();
                    targets
                }
            }
            // `[targets, result, right]`: a right side that may be longer than
            // the target cycles it, each step seeing the updated slot.
            ThroughSource::Cycled(op) => {
                let right = top;
                let top = self.stack.pop().unwrap_or(Value::NIL);
                let targets = self.stack.pop().unwrap_or(Value::NIL);
                let mut args = vec![targets.deref_container().descalarize().clone(), top.clone()];
                // `«=«` has no operator to apply again: the last write stays.
                if op.as_str() != "=" {
                    args.extend([right, Value::str(op.as_str().to_string())]);
                }
                let merged = self.builtin_hyper_assign_merge(&args)?;
                self.store_through_targets(&targets, &merged, ThroughStore::Hyper)?;
                let view = self.builtin_hyper_assign_view(&[merged, top])?;
                if targets.is_container_ref() {
                    view.item()
                } else {
                    view
                }
            }
        };
        self.stack.push(value);
        Ok(())
    }

    /// Store the results of an `X`/`Z` assignment, one for each target: it is
    /// assigned whole, as `=` assigns it (`@a X= [5, 6]` makes each element
    /// that array, `($a, @b) X= 5` makes `@b` `[5]`).
    // Cost: O(r), r = elements stored.
    pub(super) fn store_meta_results(
        &mut self,
        targets: &Value,
        result: &Value,
    ) -> Result<(), RuntimeError> {
        use crate::runtime::utils::{is_shaped_array, shaped_array_leaves};
        if is_shaped_array(targets) && is_shaped_array(result) {
            self.check_aggregate_element_types(targets, &shaped_array_leaves(result))?;
            targets.replace_container_contents(result);
            return Ok(());
        }
        let cells = match targets.view() {
            ValueView::Array(items, kind) if !kind.is_real_array() => items.to_vec(),
            _ => return self.store_through_targets(targets, result, ThroughStore::Meta),
        };
        let results = crate::runtime::value_to_list_for_receiver(result);
        for (cell, item) in cells.iter().zip(results) {
            // `Z+=` stops at the shorter side: a target it did not reach is
            // still itself.
            if !is_same_cell(cell, &item) {
                self.store_meta_target(cell, item)?;
            }
        }
        Ok(())
    }

    /// Assign `item` to one target of an `X`/`Z` assignment.
    // Cost: O(e), e = elements stored in an aggregate; O(1) for a scalar.
    pub(super) fn store_meta_target(
        &mut self,
        cell: &Value,
        item: Value,
    ) -> Result<(), RuntimeError> {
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
            // `@a[0, (1, 2)] Z= 5, 6`: a list assignment, which gives the
            // elements it has no value for their default.
            ValueView::Array(listed, _) => {
                let mut values = crate::runtime::value_to_list_for_receiver(&item);
                if values.len() < listed.len() {
                    values.resize(listed.len(), Value::NIL);
                }
                return self.store_through_targets(cell, &Value::array(values), ThroughStore::Meta);
            }
            ValueView::Junction { .. } => {
                return self.store_through_targets(cell, &item, ThroughStore::Meta);
            }
            _ => self.assign_lvalue_container(cell, item).transpose()?,
        };
        if stored.is_none() {
            return Err(RuntimeError::assignment_ro_value(cell.clone()));
        }
        Ok(())
    }

    // Cost: O(r), r = leaves of `result`.
    fn store_through_targets(
        &mut self,
        target: &Value,
        result: &Value,
        store: ThroughStore,
    ) -> Result<(), RuntimeError> {
        match target.view() {
            ValueView::ContainerRef(cell) => {
                let held = cell.load();
                // An array two variables share sits in a cell of its own.
                let shared = held.deref_container();
                let (whole, items) = (shared.descalarize(), result.descalarize());
                if descends_together(whole, items) {
                    self.store_through_targets(whole, items, store)?;
                    // `.=` assigns its answer, a new array or hash, to the
                    // variable or element that held the stepped one.
                    if store == ThroughStore::Method
                        && !target.is_immutable_element()
                        && matches!(whole.view(), ValueView::Array(_, kind) if kind.is_real_array())
                            | matches!(whole.view(), ValueView::Hash(_))
                    {
                        cell.store(whole.aggregate_value_copy().item());
                    }
                    return Ok(());
                }
                if self.hyper_container_elements(whole).is_some() {
                    return self.store_through_targets(whole, items, store);
                }
                // The items of a Range or a Seq are values.
                if store != ThroughStore::Meta
                    && matches!(
                        whole.view(),
                        ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                            | ValueView::Seq(_)
                    )
                {
                    let items = Value::array(self.cross_operand_list(whole)?);
                    return self.store_through_targets(&items, result, store);
                }
                // An element that holds a bare value is named by the refusal.
                if matches!(
                    cell.readonly_kind(),
                    Some(ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep)
                ) {
                    return Err(self.assignment_ro_error_for(held));
                }
            }
            ValueView::Array(..) if crate::runtime::utils::is_shaped_array(target) => {
                if crate::value::shaped_array::shaped_array_has_rows(target) {
                    // The result is of the same structure, or no fit for one.
                    if !has_rows(result) {
                        return Err(RuntimeError::assignment_to_shaped(
                            &crate::value::shaped_array::shaped_array_shape(target)
                                .unwrap_or_default(),
                        ));
                    }
                    let leaves = crate::runtime::utils::shaped_array_leaves(result);
                    self.check_aggregate_element_types(target, &leaves)?;
                    target.replace_container_contents(
                        &crate::runtime::utils::replace_shaped_leaves(target, &leaves),
                    );
                    return Ok(());
                }
                self.store_into_aggregate_lvalue(target, result.clone())?;
                return Ok(());
            }
            ValueView::Array(_, kind) => {
                // With other threads around, each element is assigned on its
                // own: storing the contents whole would undo a `push` that came
                // in between (#25695).
                let threads = crate::value::container_lock::multi_mutator_threads_live();
                let cells = if kind.is_real_array() {
                    (threads || holds_shared_elements(target) || has_nil(result))
                        .then(|| Self::array_element_cells(target))
                        .flatten()
                } else {
                    Some(crate::runtime::value_to_list_for_receiver(target))
                };
                // A native or shaped array has no element containers to hand
                // out, and no one else holds one of an array of plain values:
                // each takes its merged contents whole.
                let results = crate::runtime::value_to_list_for_receiver(result);
                let Some(cells) = cells else {
                    if threads
                        && let Some(stored) =
                            crate::runtime::native_pos_ref::store_elements(target, &results)
                    {
                        return stored;
                    }
                    let copy = crate::value::container_read::shared_snapshot(target);
                    let mut merged =
                        crate::runtime::value_to_list_for_receiver(copy.as_ref().unwrap_or(target));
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
                        self.store_through_targets(cell, item, store)?;
                    }
                }
                return Ok(());
            }
            ValueView::Hash(entries) => {
                if store != ThroughStore::Meta
                    && target.is_immutable_map()
                    && let Some(held) = entries.values().next()
                {
                    return Err(self.assignment_ro_error_for(held.deref_container()));
                }
                if let ValueView::Hash(results) = result.descalarize().view() {
                    // Each key of the result is assigned on its own; an entry
                    // of the target it does not name stays.
                    for (key, item) in results.iter() {
                        if let Some(cell) = target.hash_slot_ref(key, true) {
                            self.store_through_targets(&cell, item, store)?;
                        }
                    }
                    return Ok(());
                }
                self.store_into_aggregate_lvalue(target, result.clone())?;
                return Ok(());
            }
            // The weights of a QuantHash are stored in it, wherever it is held.
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
                if store != ThroughStore::Meta
                    && super::vm_hyper_quanthash::quanthash_kind(result.descalarize())
                        .is_some() =>
            {
                if let Some(weight) = super::vm_hyper_quanthash::fixed_weight(target) {
                    return Err(self.assignment_ro_error_for(weight));
                }
                return super::vm_hyper_quanthash::store_all_weights(target, result.descalarize());
            }
            // `(@a | @b) X+= 1` assigns the result to `@a` and to `@b`; a hyper
            // operator has a result for each.
            ValueView::Junction { values, .. } => {
                let states: Vec<Value> = values.iter().cloned().collect();
                let results = match (store, result.view()) {
                    (
                        ThroughStore::Hyper | ThroughStore::Method,
                        ValueView::Junction { values, .. },
                    ) if values.len() == states.len() => {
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
                        Some(results) => self.store_through_targets(state, &results[i], store)?,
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
            // An object of a class that is an Array or a Hash keeps itself; its
            // elements are assigned.
            ValueView::Instance { .. } => {
                if let Some(elements) = self.hyper_container_elements(target)
                    && let Some(results) = self.hyper_container_elements(result)
                {
                    return self.store_through_targets(&elements, &results, store);
                }
            }
            ValueView::Pair(_, held) | ValueView::ValuePair(_, held) => {
                if let ValueView::Pair(_, item) | ValueView::ValuePair(_, item) = result.view() {
                    // A Pair that met no partner is its own result.
                    if is_same_cell(held, item) {
                        return Ok(());
                    }
                    return self.store_through_targets(held, item, store);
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

/// Whether an element of the array `target` may have another holder: it is in
/// a container of its own, or is an aggregate.
// Cost: O(e), e = elements, stopping at the first such element.
fn holds_shared_elements(target: &Value) -> bool {
    let ValueView::Array(items, _) = target.view() else {
        return true;
    };
    items.iter().any(|item| {
        matches!(
            item.view(),
            ValueView::ContainerRef(_)
                | ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Proxy { .. }
        )
    })
}

/// Whether a result is `Nil`, which resets an element to its default.
// Cost: O(e), e = elements, stopping at the first such element.
fn has_nil(result: &Value) -> bool {
    matches!(result.view(), ValueView::Array(items, _) if items.iter().any(Value::is_nil))
}

/// Whether some element of the array `value` is an array itself.
// Cost: O(e), e = elements, stopping at the first such element.
fn has_rows(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(items, _)
        if items.iter().any(|item| matches!(item.view(), ValueView::Array(..))))
}

/// Whether a hyper method takes `held` as one item and not as a list.
// Cost: O(1).
fn is_one_item(held: &Value) -> bool {
    matches!(
        held.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Enum { .. }
            | ValueView::Regex(_)
    )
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
            | (
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
    )
}
