//! The elements of a parameterized QuantHash container (`my %s is SetHash[Int]`,
//! `has Str %.s is SetHash`): each must be of the parameter's type.

use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// `instance`, a QuantHash, with its elements checked against the type
    /// parameter `constraint`, or coerced to it.
    // Cost: O(n), n = number of elements.
    pub(crate) fn typed_quanthash_elements(
        &mut self,
        mut instance: Value,
        constraint: &str,
    ) -> Result<Value, RuntimeError> {
        if constraint.starts_with(char::is_uppercase) && constraint != "Any" && constraint != "Mu" {
            // The store is `.WHICH`-keyed with the element objects
            // recorded in `original_keys` (decode via `typed_key`).
            // Each element must satisfy the parameter type; a
            // coercion parameter (`Int()`) coerces the element and
            // re-keys it under the coerced object's `.WHICH`.
            let coercion = crate::type_smiley::split_coercion(constraint);
            let is_coercion = coercion.is_some();
            let target_type =
                coercion.map_or_else(|| constraint.to_string(), |(target, _)| target.to_string());
            let entries: Vec<(String, Value)> = match instance.view() {
                ValueView::Mix(m, _) => m
                    .weights
                    .keys()
                    .map(|k| (k.clone(), m.typed_key(k)))
                    .collect(),
                ValueView::Bag(b, _) => b
                    .counts
                    .keys()
                    .map(|k| (k.clone(), b.typed_key(k)))
                    .collect(),
                ValueView::Set(s, _) => s
                    .elements
                    .iter()
                    .map(|k| (k.clone(), s.typed_key(k)))
                    .collect(),
                _ => vec![],
            };
            // old store key -> (new store key, final element)
            let mut rekeyed: std::collections::HashMap<String, (String, Value)> =
                std::collections::HashMap::new();
            for (key, elem) in &entries {
                let final_elem = if self.type_matches_value(&target_type, elem) {
                    elem.clone()
                } else if is_coercion {
                    let coerced = loan_env!(
                        self,
                        try_coerce_value_for_constraint(constraint, elem.clone())
                    )?;
                    if !self.type_matches_value(&target_type, &coerced) {
                        return Err(self.type_check_binding_failure(&target_type, elem));
                    }
                    coerced
                } else {
                    return Err(self.type_check_binding_failure(&target_type, elem));
                };
                let (new_key, final_elem) =
                    crate::runtime::utils::quanthash_elem_entry(&final_elem);
                rekeyed.insert(key.clone(), (new_key, final_elem));
            }
            let needs_rekey = rekeyed.iter().any(|(old, (new, _))| old != new);
            if needs_rekey {
                let mut originals = ValueMap::default();
                instance = match instance.view() {
                    ValueView::Mix(data, mutable) => {
                        let mut weights = std::collections::HashMap::new();
                        for (k, w) in data.weights.iter() {
                            let (nk, el) = &rekeyed[k];
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                nk,
                                el,
                            );
                            {
                                let e = weights
                                    .entry(nk.clone())
                                    .or_insert(crate::value::MixWeight::Int(0));
                                *e = crate::builtins::mix_weight::add(e.clone(), w.clone());
                            }
                        }
                        let new_data =
                            crate::value::MixData::with_original_keys(weights, originals);
                        Value::mix_parts(crate::gc::Gc::new(new_data), mutable)
                    }
                    ValueView::Bag(data, mutable) => {
                        let mut counts = std::collections::HashMap::new();
                        for (k, c) in data.counts.iter() {
                            let (nk, el) = &rekeyed[k];
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                nk,
                                el,
                            );
                            *counts
                                .entry(nk.clone())
                                .or_insert_with(|| num_bigint::BigInt::from(0)) += c.clone();
                        }
                        let new_data = crate::value::BagData::with_original_keys(counts, originals);
                        Value::bag_parts(crate::gc::Gc::new(new_data), mutable)
                    }
                    ValueView::Set(data, mutable) => {
                        let mut elements = std::collections::HashSet::new();
                        for k in data.elements.iter() {
                            let (nk, el) = &rekeyed[k];
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                nk,
                                el,
                            );
                            elements.insert(nk.clone());
                        }
                        let new_data =
                            crate::value::SetData::with_original_keys(elements, originals);
                        Value::set_parts(crate::gc::Gc::new(new_data), mutable)
                    }
                    _ => instance,
                };
            }
        }
        Ok(instance)
    }
}
