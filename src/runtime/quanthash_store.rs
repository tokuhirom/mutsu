//! `STORE` on a mutable QuantHash (`SetHash`/`BagHash`/`MixHash`) —
//! re-initialize the container from the assigned list.
//!
//! Raku reaches this through `%h = ...` on a tied variable and through an
//! explicit `$b.STORE(...)`; mutsu additionally routes the QuantHash-subclass
//! declaration (`my %b is AccountableBagHash = ...`) here via
//! `vm_baggy_subclass_delegate.rs`, so the folding lives in one place.
//!
//! The store keys are the same `.WHICH`-derived keys every other QuantHash
//! write uses (`runtime::utils::quanthash_elem_entry`), and non-`Str` elements
//! are recorded in `original_keys` so they decode back to the element object.
//! Building them with the raw stringification instead — which this code did
//! until 2026-09 — made `$b.STORE(a => 42); $b<a>` read 0: the reader looks up
//! `Str|a` and the store had written `a`.

use crate::runtime::utils::{
    quanthash_elem_entry, record_quanthash_original, value_to_list_for_receiver,
};
use crate::value::ValueMap;
use crate::value::{RuntimeError, Value, ValueView};
use std::collections::HashMap;

/// One folded entry: the storage key, the element object behind it, and the
/// weight the assigned list gave it, not yet converted to what the container
/// stores.
struct Entry {
    key: String,
    elem: Value,
    weight: Value,
}

impl Entry {
    // Cost: O(1), or as the element's `.WHICH`.
    fn new(elem: &Value, weight: Value) -> Self {
        let (key, elem) = quanthash_elem_entry(elem);
        // A hash's Pair holds the element's container.
        Entry {
            key,
            elem,
            weight: weight.deref_container(),
        }
    }
}

/// The `key => weight` entries a `STORE` on `target` assigns.
///
/// Rakudo has two candidates: `STORE(\to-store)` takes the items of one list
/// (Pairs give explicit weights, bare elements count 1), and
/// `STORE(\objects, \values)` zips two parallel lists as keys to weights. An
/// undefined list, no list and three or more find the refusal every immutable
/// value answers, `X::Assignment::RO`; an endless one is `X::Cannot::Lazy`.
// Cost: O(n), n = items of the lists.
fn fold_entries(target: &Value, args: &[Value]) -> Result<Vec<Entry>, RuntimeError> {
    if args.is_empty()
        || args.len() > 2
        || args
            .iter()
            .any(|arg| matches!(arg.view(), ValueView::Nil | ValueView::Package(_)))
    {
        return Err(store_refusal(target));
    }
    if args
        .iter()
        .any(|arg| crate::runtime::Interpreter::is_lazy_for_coerce(arg.descalarize()))
    {
        return Err(RuntimeError::cannot_lazy_with_action(
            "initialize",
            crate::runtime::value_type_name(target),
        ));
    }
    let items = value_to_list_for_receiver(&args[0]);
    if let Some(weights) = args.get(1) {
        return Ok(items
            .iter()
            .zip(value_to_list_for_receiver(weights))
            .map(|(elem, weight)| Entry::new(elem, weight))
            .collect());
    }
    Ok(items
        .iter()
        .map(crate::builtins::map_hash_coerce::unwrap_contained_pair)
        .map(|item| match item.view() {
            ValueView::Pair(k, w) => Entry::new(&Value::str(k.clone()), w.clone()),
            ValueView::ValuePair(k, w) => Entry::new(k, w.clone()),
            _ => Entry::new(&item, Value::int(1)),
        })
        .collect())
}

/// `Cannot modify an immutable SetHash (SetHash(a))`: what a `STORE` that has
/// no candidate, or whose container is immutable, answers.
// Cost: O(n), n = elements of `target` (its gist).
fn store_refusal(target: &Value) -> RuntimeError {
    RuntimeError::assignment_ro_typename(
        crate::runtime::value_type_name(target),
        &crate::runtime::utils::gist_value(target),
    )
}

/// Refuse `%s = Int` and `%s = Nil` for the QuantHash `held` by the variable:
/// `STORE` has no candidate for an undefined list.
// Cost: O(1), or as `store_refusal`.
pub(crate) fn refuse_undefined_store(
    held: Option<&Value>,
    assigned: &Value,
) -> Result<(), RuntimeError> {
    match held {
        Some(held) if matches!(assigned.view(), ValueView::Nil | ValueView::Package(_)) => {
            Err(store_refusal(held))
        }
        _ => Ok(()),
    }
}

/// Whether `target` is a mutable QuantHash.
// Cost: O(1).
fn is_mutable_quanthash(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
    )
}

/// Build the replacement container for `STORE` on `target`; an immutable
/// `Set`, `Bag` or `Mix` refuses it.
// Cost: O(n), n = items stored.
pub(crate) fn quanthash_store(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    if !is_mutable_quanthash(target) {
        return Err(store_refusal(target));
    }
    store_entries(target, &fold_entries(target, args)?)
}

impl crate::runtime::Interpreter {
    /// Apply the declared element parameter to STORE's keys before replacing
    /// the container's entries, using the same checks as its constructor.
    // Cost: O(n) plus the element checks or coercions, n = input items.
    pub(crate) fn typed_quanthash_store(
        &mut self,
        target: &Value,
        args: &[Value],
        constraint: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        if !is_mutable_quanthash(target) {
            return Ok(None);
        }
        let Some((_, type_args)) = Self::parse_parametric_type_name(constraint) else {
            return quanthash_store(target, args).map(Some);
        };
        let mut entries = fold_entries(target, args)?;
        let keys = entries.iter().map(|entry| entry.elem.clone()).collect();
        let keys = self.apply_quanthash_element_param(&Some(type_args), keys)?;
        for (entry, key) in entries.iter_mut().zip(keys) {
            (entry.key, entry.elem) = quanthash_elem_entry(&key);
        }
        store_entries(target, &entries).map(Some)
    }
}

/// The container of `target`'s kind that holds `entries`: a Set keeps the
/// truthy ones, a Bag adds up the counts of a key, a Mix the weights.
// Cost: O(n), n = entries.
fn store_entries(target: &Value, entries: &[Entry]) -> Result<Value, RuntimeError> {
    use crate::runtime::Interpreter;
    let mut originals: ValueMap = ValueMap::default();
    for e in entries {
        record_quanthash_original(&mut originals, &e.key, &e.elem);
    }
    Ok(match target.view() {
        ValueView::Set(..) => {
            let elems = entries
                .iter()
                .filter(|e| e.weight.truthy())
                .map(|e| e.key.clone())
                .collect();
            Value::set_hash_typed(elems, originals)
        }
        ValueView::Bag(..) => {
            let mut counts: HashMap<String, num_bigint::BigInt> = HashMap::new();
            for e in entries {
                *counts.entry(e.key.clone()).or_default() +=
                    Interpreter::bag_assignment_count(&e.weight)?;
            }
            counts.retain(|_, count| num_traits::Signed::is_positive(count));
            Value::bag_hash_typed_big(counts, originals)
        }
        _ => {
            let mut weights: HashMap<String, crate::value::MixWeight> = HashMap::new();
            for e in entries {
                let weight = Interpreter::mix_assignment_weight(&e.weight)?;
                let sum = match weights.remove(&e.key) {
                    Some(held) => held.plus(weight),
                    None => weight,
                };
                weights.insert(e.key.clone(), sum);
            }
            Value::mix_hash_with_original_keys(weights, originals)
        }
    })
}
