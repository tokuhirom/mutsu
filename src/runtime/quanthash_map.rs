//! Mapping the weights of a `Set`, `Bag` or `Mix` (and their `Hash` forms): the
//! walk that a hyper method (`$bag».succ`) and the `*map` family
//! (`$bag.deepmap(*+1)`) share.

use super::Interpreter;
use crate::value::{RuntimeError, Value, ValueMap, ValueView};

/// Which QuantHash a hyper is walking, and how its result is rebuilt.
///
/// A hyper over a Bag/Mix/Set works exactly like a hyper over a Hash: the
/// method is applied to each *weight*, and the result is a QuantHash of the
/// same type built from the **original elements** paired with the mapped
/// weights. `<a a b>.Bag>>.uc` is still `a => 2, b => 1` — `.uc` never sees the
/// elements, only the counts (`2.uc` is `"2"`, which coerces back to `2`).
///
/// The per-type coercion mirrors Rakudo's `deepmap` candidates
/// (`Baggy`/`Mixy`/`MixHash`/`Set`/`SetHash`): a Bag count truncates to `Int`
/// and the element is dropped at `<= 0`; an immutable `Mix` truncates to `Int`
/// too (keeping negatives, dropping `0`) while a `MixHash` keeps the full
/// `Real` weight; a Set feeds the mapper `1` and keeps the element when the
/// result is truthy.
#[derive(Clone, Copy)]
pub(crate) enum QuantHashHyper {
    Bag { mutable: bool },
    Mix { mutable: bool },
    Set { mutable: bool },
}

// Cost: O(1).
pub(crate) fn quanthash_hyper_kind(target: &Value) -> Option<QuantHashHyper> {
    match target.view() {
        ValueView::Bag(_, mutable) => Some(QuantHashHyper::Bag { mutable }),
        ValueView::Mix(_, mutable) => Some(QuantHashHyper::Mix { mutable }),
        ValueView::Set(_, mutable) => Some(QuantHashHyper::Set { mutable }),
        _ => None,
    }
}

/// Split a QuantHash's `elem => weight` pair list (as produced by
/// `hyper_source_items`) into the parallel element and weight lists. The
/// weights become the hyper's items, so the method is applied to them; the
/// elements are kept aside to rebuild the result.
// Cost: O(n), n = elements.
pub(crate) fn split_quanthash_items(
    kind: QuantHashHyper,
    items: &[Value],
) -> (Vec<Value>, Vec<Value>) {
    let mut elems = Vec::with_capacity(items.len());
    let mut weights = Vec::with_capacity(items.len());
    for item in items {
        let (elem, weight) = match item.view() {
            ValueView::Pair(k, v) => (Value::str(k.to_string()), v.clone()),
            ValueView::ValuePair(k, v) => ((*k).clone(), (*v).clone()),
            // A bare element (no weight recorded): a Set entry, whose weight is 1.
            _ => (item.clone(), Value::int(1)),
        };
        elems.push(elem);
        // Rakudo's Set/SetHash `deepmap` calls the mapper with the Int `1`, not
        // with the `True` that `.values` reports.
        weights.push(match kind {
            QuantHashHyper::Set { .. } => Value::int(1),
            _ => weight,
        });
    }
    (elems, weights)
}

/// `.Int` on a mapped weight, the way Rakudo's Baggy/Mixy `deepmap` coerces it:
/// truncating towards zero. This is deliberately not plain
/// [`crate::runtime::utils::to_int`], which parses a string as an integer and so
/// reads the `"1.5"` that `(a => 1.5).Mix>>.Str` produces as `0` — dropping the
/// element instead of weighting it `1`.
// Cost: O(1), O(c) for a string of c chars.
fn hyper_weight_as_int(v: &Value) -> i64 {
    match crate::runtime::utils::to_float_value(v) {
        Some(f) => f.trunc() as i64,
        // Not a number at all (a list, an instance, ...): fall back to the
        // general coercion, which counts elements the way `.Int` on a Cool does.
        None => crate::runtime::utils::to_int(v),
    }
}

/// Rebuild the QuantHash result of a hyper from the original elements and the
/// per-weight method results. See [`QuantHashHyper`] for the coercion rules.
// Cost: O(n), n = elements.
pub(crate) fn rebuild_quanthash_hyper(
    kind: QuantHashHyper,
    elems: &[Value],
    results: &[Value],
) -> Value {
    let mut originals = ValueMap::default();
    match kind {
        QuantHashHyper::Bag { mutable } => {
            let mut counts = std::collections::HashMap::new();
            for (elem, result) in elems.iter().zip(results) {
                let count = hyper_weight_as_int(result);
                if count <= 0 {
                    continue;
                }
                let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
                crate::runtime::utils::record_quanthash_original(&mut originals, &key, &elem);
                *counts.entry(key).or_insert(0) += count;
            }
            if mutable {
                Value::bag_hash_typed(counts, originals)
            } else {
                Value::bag_typed(counts, originals)
            }
        }
        QuantHashHyper::Mix { mutable } => {
            let mut weights = std::collections::HashMap::new();
            for (elem, result) in elems.iter().zip(results) {
                // An immutable Mix truncates the mapped weight to Int; a
                // MixHash keeps it Real. Either way a zero weight drops the
                // element (a negative one does not).
                let weight = if mutable {
                    crate::runtime::utils::to_float_value(result).unwrap_or(0.0)
                } else {
                    hyper_weight_as_int(result) as f64
                };
                if weight == 0.0 {
                    continue;
                }
                let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
                crate::runtime::utils::record_quanthash_original(&mut originals, &key, &elem);
                *weights.entry(key).or_insert(0.0) += weight;
            }
            if mutable {
                Value::mix_hash_with_original_keys(weights, originals)
            } else {
                Value::mix_with_original_keys(weights, originals)
            }
        }
        QuantHashHyper::Set { mutable } => {
            let mut set = std::collections::HashSet::new();
            for (elem, result) in elems.iter().zip(results) {
                if result.truthy() {
                    crate::runtime::utils::quanthash_insert_set(&mut set, &mut originals, elem);
                }
            }
            if mutable {
                Value::set_hash_typed(set, originals)
            } else {
                Value::set_typed(set, originals)
            }
        }
    }
}

/// Which of the `*map` methods walks a QuantHash.
#[derive(Clone, Copy, PartialEq)]
pub(crate) enum WeightMap {
    Deep,
    Duck,
    Node,
}

/// Rakudo's refusal to store into an immutable associative, which names the
/// still empty result: `Cannot modify an immutable Bag (Bag())`.
// Cost: O(1).
pub(crate) fn immutable_result_error(type_name: &str) -> RuntimeError {
    let shown = match type_name {
        "Map" => "Map.new(())".to_string(),
        name => format!("{name}()"),
    };
    RuntimeError::assignment_ro_typename(type_name, &shown)
}

impl Interpreter {
    /// `deepmap`, `duckmap` or `nodemap` of a QuantHash: the block gets each
    /// weight, and the result is a QuantHash of the same type. `None` for any
    /// other receiver.
    // Cost: O(n) block calls, n = elements.
    pub(crate) fn map_quanthash_weights(
        &mut self,
        block: &Value,
        target: &Value,
        how: WeightMap,
    ) -> Option<Result<Value, RuntimeError>> {
        let target = target.descalarize();
        let kind = quanthash_hyper_kind(target)?;
        let (type_name, mutable) = match kind {
            QuantHashHyper::Set { mutable } => ("Set", mutable),
            QuantHashHyper::Bag { mutable } => ("Bag", mutable),
            QuantHashHyper::Mix { mutable } => ("Mix", mutable),
        };
        if how == WeightMap::Duck && !mutable {
            return Some(Err(immutable_result_error(type_name)));
        }
        let mapped = self.map_weights_of(kind, block, target, how);
        Some(mapped.map(|mapped| self.typed_as_quanthash(mapped, target)))
    }

    /// The new quant hash `built` with the element type of `source`, whose
    /// elements it holds.
    // Cost: O(1).
    pub(crate) fn typed_as_quanthash(&mut self, built: Value, source: &Value) -> Value {
        match self.types.container_type_metadata(source) {
            Some(info) if self.quanthash_key_type(source).is_some() => {
                self.tag_container_metadata(built, info)
            }
            _ => built,
        }
    }

    // Cost: O(n) block calls, n = elements.
    fn map_weights_of(
        &mut self,
        kind: QuantHashHyper,
        block: &Value,
        target: &Value,
        how: WeightMap,
    ) -> Result<Value, RuntimeError> {
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::calling(Some(block));
        let items = crate::runtime::value_to_list(target);
        let (elems, weights) = split_quanthash_items(kind, &items);
        let mut kept = Vec::with_capacity(elems.len());
        let mut mapped = Vec::with_capacity(elems.len());
        for (elem, weight) in elems.into_iter().zip(weights) {
            // Only `deepmap` hands the block the Int `1` of a Set's element.
            let weight = match kind {
                QuantHashHyper::Set { .. } if how != WeightMap::Deep => Value::TRUE,
                _ => weight,
            };
            let result = match self
                .call_until_no_redo(|vm| vm.call_sub_value(block.clone(), vec![weight.clone()]))
            {
                Ok(result) => result.deref_container(),
                Err(e) if e.is_own_next() => continue,
                Err(e) if e.is_own_last() => break,
                Err(_) if how == WeightMap::Duck => weight,
                Err(e) => return Err(e),
            };
            if matches!(result.view(), ValueView::Slip(items) if items.is_empty()) {
                continue;
            }
            if !matches!(kind, QuantHashHyper::Set { .. })
                && let Some(failure) = crate::runtime::utils::str_numeric_operand_failure(&result)
                && let Some(err) = self.failure_to_runtime_error_if_unhandled(&failure)
            {
                return Err(err);
            }
            kept.push(elem);
            mapped.push(result);
        }
        // `Mix.nodemap` keeps the weights as they are, as a `MixHash` does;
        // `Mix.deepmap` stores them as Ints.
        if how == WeightMap::Node && matches!(kind, QuantHashHyper::Mix { mutable: false }) {
            let mixed =
                rebuild_quanthash_hyper(QuantHashHyper::Mix { mutable: true }, &kept, &mapped);
            if let ValueView::Mix(data, _) = mixed.view() {
                return Ok(Value::mix_parts(data.clone(), false));
            }
        }
        Ok(rebuild_quanthash_hyper(kind, &kept, &mapped))
    }
}
