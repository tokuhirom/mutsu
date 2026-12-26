//! A mutable QuantHash's `.pairs` / `.values` weight carriers, and the
//! container they write through (ADR-19693 D1, stage 5).
//!
//! A `BagHash`/`MixHash`/`SetHash` weight is no element cell: assigning zero
//! removes the key, and mutsu's QuantHash value is replaced, not mutated, on
//! every weight write. So a `.pairs` Pair (and a `.values` weight cell)
//! carries the container of the variable that holds the QuantHash, and a
//! weight store replaces the QuantHash INSIDE that container. The variable's
//! own slot holds the same container, so the caller reads the write without
//! any write-back by the variable's name, and so does a closure that kept the
//! Pair, or a method that iterated an attribute (`$!bag.pairs`).

use super::*;

impl Interpreter {
    /// Read the current weight behind a carrier Pair. Its stored value remains
    /// suitable for ordinary data consumers, while `.value` must be live for a
    /// following compound assignment. The `Pair.value` row answers it, from
    /// every entry: the Pair carries the weight's container (ADR-19693's
    /// descriptor), so nothing reads the QuantHash's variable by name
    /// (ADR-21132 D1).
    // Cost: O(1) expected (one weight-map probe).
    pub(crate) fn quanthash_weight_pair_value(pair: &Value) -> Option<Value> {
        let source = pair.quanthash_weight_source()?;
        let key = match pair.view() {
            ValueView::Pair(key, _) => Value::str(key.clone()),
            ValueView::ValuePair(key, _) => key.clone(),
            _ => return None,
        };
        let (store_key, _) = crate::runtime::utils::quanthash_elem_entry(&key);
        let ValueView::ContainerRef(cell) = source.view() else {
            return None;
        };
        match Some(cell.load()).as_ref().map(Value::view) {
            Some(ValueView::Set(set, true)) => {
                Some(Value::truth(set.elements.contains(&store_key)))
            }
            Some(ValueView::Bag(bag, true)) => Some(
                bag.counts
                    .get(&store_key)
                    .map(|weight| Value::from_bigint(weight.clone()))
                    .unwrap_or_else(|| Value::int(0)),
            ),
            Some(ValueView::Mix(mix, true)) => Some(
                mix.weights
                    .get(&store_key)
                    .map(|weight| crate::value::mix_weight_to_value(weight.clone()))
                    .unwrap_or_else(|| Value::int(0)),
            ),
            _ => None,
        }
    }

    /// Produce `.pairs`/`.values` for a mutable QuantHash. A QuantHash weight is not an
    /// element cell: assigning zero removes the key, so the pair carries the
    /// container of the QuantHash's variable as dedicated lvalue metadata
    /// instead, and a weight store replaces the QuantHash inside that
    /// container (ADR-19693 stage 5: no write by the variable's name).
    // Cost: O(n), n = elements of the QuantHash.
    pub(super) fn try_quanthash_weight_pair_producer(
        &mut self,
        code: &CompiledCode,
        target: &Value,
        target_name: &str,
        target_slot: Option<u32>,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        if !matches!(method, "pairs" | "values") || !args.is_empty() || target_name.is_empty() {
            return None;
        }
        if !matches!(
            target.view(),
            ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
        ) {
            return None;
        }
        let source = self.quanthash_variable_cell(code, target_name, target_slot, target)?;
        let weights: Vec<(Value, Value)> = match target.view() {
            ValueView::Set(set, true) => set
                .iter()
                .map(|key| (set.typed_key(key), Value::TRUE))
                .collect(),
            ValueView::Bag(bag, true) => bag
                .iter()
                .map(|(key, weight)| (bag.typed_key(key), Value::from_bigint(weight.clone())))
                .collect(),
            ValueView::Mix(mix, true) => mix
                .iter()
                .map(|(key, weight)| {
                    (
                        mix.typed_key(key),
                        crate::value::mix_weight_to_value(weight.clone()),
                    )
                })
                .collect(),
            _ => return None,
        };
        Some(Value::seq(
            weights
                .into_iter()
                .map(|(key, weight)| {
                    if method == "pairs" {
                        Value::quanthash_weight_pair(key, weight, source.clone())
                    } else {
                        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(weight));
                        crate::value::register_quanthash_weight_ref(&cell, source.clone(), key);
                        Value::container_ref(cell)
                    }
                })
                .collect(),
        ))
    }

    /// The container of the variable `name` that holds the mutable QuantHash
    /// `target`, boxing the variable's slot into one when it has none yet:
    /// a local (by its compiled slot), an attribute (`!name`), or a captured
    /// outer / package variable (its env entry, promoted in place). `None`
    /// when no container holding `target` can be had, and the producer then
    /// declines.
    // Cost: O(l), l = locals of the frame (the by-name slot fallback).
    fn quanthash_variable_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        slot: Option<u32>,
        target: &Value,
    ) -> Option<Value> {
        if name.starts_with(['@', '&']) {
            return None;
        }
        let mut cell = self.capture_rw_arg_cell(code, name, target.clone(), slot);
        if !cell.is_container_ref() {
            cell = self.capture_outer_scalar_cell(name)?;
        }
        let ValueView::ContainerRef(c) = cell.view() else {
            return None;
        };
        let holds_target = matches!(
            c.load().view(),
            ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
        );
        holds_target.then_some(cell)
    }

    /// Set the weight of the element OBJECT `elem` in the mutable QuantHash
    /// held by the container `source` (a `.pairs` Pair's or a `.values`
    /// weight cell's source, ADR-19693 stage 5), in the QuantHash itself, so
    /// every holder reads the write. Nothing is written by name.
    /// No-op (and Ok) when `source` is no container or no longer holds a
    /// mutable QuantHash.
    // Cost: O(1) expected.
    pub(crate) fn quanthash_set_weight_in_cell(
        source: &Value,
        elem: &Value,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let ValueView::ContainerRef(cell) = source.view() else {
            return Ok(());
        };
        let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
        crate::vm::vm_loop_writeback_quant::store_quanthash_weight(
            &cell.load(),
            key,
            Some(&elem),
            value,
        )?;
        Ok(())
    }
}

/// A container that holds the weight of the single key `index` in the mutable
/// QuantHash `target` and writes it through: `my $p = (a => $bag<a>)`. `None`
/// for any other target and for a slice.
// Cost: O(1) expected.
pub(super) fn weight_cell_of(target: &Value, index: &Value) -> Option<Value> {
    let held = target.deref_container();
    let held = held.descalarize();
    if !crate::runtime::quanthash_elem_ref::is_mutable_quanthash(held)
        || matches!(
            index.view(),
            ValueView::Junction { .. }
                | ValueView::Sub(_)
                | ValueView::Whatever
                | ValueView::HyperWhatever
        )
        || super::vm_subscript_invocant_ref::selects_a_slice(index)
    {
        return None;
    }
    let weight = crate::runtime::quanthash_elem_ref::weight_of(held, index);
    // The weight is stored in the QuantHash itself, which a container of our
    // own shares with the variable.
    let source = if target.is_container_ref() {
        target.clone()
    } else {
        Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            held.clone(),
        )))
    };
    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(weight));
    crate::value::register_quanthash_weight_ref(&cell, source, index.clone());
    Some(Value::container_ref(cell))
}

/// [`weight_cell_of`] the element a weight reference stands for; `None` for
/// any other value.
// Cost: O(1) expected.
pub(super) fn weight_cell_of_reference(reference: &Value) -> Option<Value> {
    let (target, key) = crate::runtime::quanthash_elem_ref::referenced_element(reference)?;
    weight_cell_of(&target, &key)
}

/// The `.values` weight cell at `index` of the list `container`, if that
/// element is one: `my @c := $bag.values.List; @c[0]++` steps the weight.
// Cost: O(1).
pub(super) fn quanthash_weight_element(
    container: Option<&Value>,
    index: &Value,
) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    let ValueView::Array(items, _) = container?.view() else {
        return None;
    };
    let item = items
        .get(crate::vm::vm_var_multidim_helpers::index_to_usize(index)?)?
        .clone();
    let ValueView::ContainerRef(cell) = item.view() else {
        return None;
    };
    (cell.may_have_side_edges() && crate::value::quanthash_weight_ref(&cell).is_some())
        .then(|| cell.clone())
}
