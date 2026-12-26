//! Split out of native_supply_methods.rs. See that file for the shared
//! helpers and the `QuitOutcome` enum.
use super::native_methods::*;
use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// `Supply.unique` / `Supply.squish` — filters duplicate values (any
    /// earlier one for `unique`, the one right before for `squish`).
    /// Supports `:as` and `:with`, and `:expires` for `unique`.
    // Cost: O(1) to build over a live or on-demand source; per value later,
    // O(s) comparisons, s = keys seen (`unique`) or 1 (`squish`).
    pub(super) fn supply_unique(
        &mut self,
        attributes: &AttrMap,
        args: &[Value],
        squish: bool,
    ) -> Result<Value, RuntimeError> {
        let as_fn = crate::runtime::call_helpers::named_value(args, "as");
        let with_fn = crate::runtime::call_helpers::named_value(args, "with");
        let expires = crate::runtime::call_helpers::named_value(args, "expires");

        let values = match attributes.get("values").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.to_vec(),
            _ => Vec::new(),
        };

        // `:expires` only applies to `unique`.
        let expires_secs = expires.as_ref().filter(|_| !squish).map(Value::to_f64);
        // Over a live source the stage is a per-tap recipe (ADR-18443), with
        // its own expiry clock per tap.
        if Self::stage_is_live_recipe(attributes) {
            return Ok(Self::mark_live_recipe(Self::make_on_demand_dedup_supply(
                Self::supply_from_attrs(attributes),
                squish,
                as_fn,
                with_fn,
                expires_secs,
            )));
        }
        // A live (Supplier-backed) source gets a real pipeline stage: its
        // own derived supplier, fed by a unique-transform tap on the
        // source, exactly as `map`/`grep`/`flat` do. It used to keep the
        // SOURCE's supplier_id and ride `unique_filter`/`unique_as`/
        // `unique_with`/`unique_expires` marker attributes consumed at tap
        // time, which made `unique` uncomposable in both directions (issue
        // #8474).
        if let Some(source_sid) = crate::runtime::native_methods::supplier_id_from_attrs(attributes)
        {
            let downstream_sid = crate::runtime::native_methods::next_supplier_id();
            let expires_seconds = expires.as_ref().map(Value::to_f64);
            crate::runtime::native_methods::register_supplier_unique_transform_tap(
                source_sid,
                downstream_sid,
                as_fn,
                with_fn,
                expires_seconds,
                squish,
            );

            let mut new_attrs = HashMap::new();
            new_attrs.insert("values".to_string(), Value::array(Vec::new()));
            new_attrs.insert("taps".to_string(), Value::array(Vec::new()));
            new_attrs.insert("supplier_id".to_string(), Value::int(downstream_sid as i64));
            // rakudo answers False for `.unique.live` even over a live
            // source (unlike `.map`/`.grep`) -- matches `produce`/`batch`'s
            // own `live: FALSE`.
            new_attrs.insert("live".to_string(), Value::FALSE);
            if let Some(scheduler) = attributes.get("scheduler") {
                new_attrs.insert("scheduler".to_string(), scheduler.clone());
            }
            return Ok(Value::make_instance(crate::sym!("Supply"), new_attrs));
        }

        // An on-demand or channel-backed source is tapped per tap of the
        // derived supply, as rakudo's `supply { whenever self { ... } }`:
        // running it to completion here would never end while one of its
        // `whenever`s follows a live supply (Red's `ResultSeq.Supply`).
        if attributes.contains_key("on_demand_callback")
            || Self::is_channel_backed_source(attributes)
            || attributes.contains_key("head_limit")
            // A callback runs per tap over a finite source as well.
            || as_fn.is_some()
            || with_fn.is_some()
        {
            return Ok(Self::make_on_demand_dedup_supply(
                Self::supply_from_attrs(attributes),
                squish,
                as_fn,
                with_fn,
                expires_secs,
            ));
        }

        // For non-supplier or non-expires case, filter values directly
        let mut seen_keys: Vec<Value> = Vec::new();
        let mut unique_items: Vec<Value> = Vec::new();
        let mut quit = None;
        for item in values {
            let checked = self.with_catch_marker(|this| {
                let key = match &as_fn {
                    Some(func) => this.call_supply_callback(func.clone(), vec![item.clone()])?,
                    None => item.clone(),
                };
                for seen in &seen_keys {
                    let is_same = match &with_fn {
                        Some(func) => {
                            let pair = if squish {
                                vec![seen.clone(), key.clone()]
                            } else {
                                vec![key.clone(), seen.clone()]
                            };
                            this.call_supply_callback(func.clone(), pair)?.truthy()
                        }
                        None => values_identical(seen, &key),
                    };
                    if is_same {
                        return Ok((key, true));
                    }
                }
                Ok((key, false))
            });
            match checked {
                Ok((key, repeated)) => {
                    // `squish` compares each value with the one right before
                    // it, `unique` with every one kept.
                    if squish {
                        seen_keys.clear();
                    }
                    if squish || !repeated {
                        seen_keys.push(key);
                    }
                    if !repeated {
                        unique_items.push(item);
                    }
                }
                Err(err) => {
                    quit = Some(super::methods_supply_dispatch::supply_stage_quit_reason(err)?);
                    break;
                }
            }
        }

        let throws = quit.is_some() && !squish;
        let supply = super::methods_supply_dispatch::static_supply_from_stage(
            unique_items,
            attributes,
            quit,
        );
        // Rakudo's `unique` is a `supply` block, so its quit throws under a tap
        // without a handler; the quit of any other static stage does not.
        if throws && let ValueView::Instance { attributes, .. } = supply.view() {
            attributes.insert("quit_throws".to_string(), Value::TRUE);
        }
        Ok(supply)
    }

    /// Supply.classify(mapper) — returns a Supply that emits Pair(key, Supply) for each
    /// classification group. The mapper can be a Block, Hash, or Array.
    pub(super) fn supply_classify(
        &mut self,
        attributes: &AttrMap,
        args: &[Value],
        categorize: bool,
    ) -> Result<Value, RuntimeError> {
        let mapper = args.first().cloned().unwrap_or(Value::NIL);
        // Over a live source the stage is a per-tap recipe (ADR-18443).
        if Self::stage_is_live_recipe(attributes) {
            return Ok(Self::make_on_demand_buffer_supply(
                Self::supply_from_attrs(attributes),
                if categorize { "categorize" } else { "classify" },
                mapper,
            ));
        }

        if let Some(ValueView::Int(source_supplier_id)) =
            attributes.get("supplier_id").map(Value::view)
        {
            let source_sid = source_supplier_id as u64;
            // Create a new supplier for the classify output
            let classify_supplier_id = next_supplier_id();
            // Register a classify tap on the source supplier
            register_supplier_classify_tap(source_sid, mapper, classify_supplier_id, categorize);
            // Return a Supply backed by the classify supplier
            let mut supply_attrs = HashMap::new();
            supply_attrs.insert("values".to_string(), Value::array(Vec::new()));
            supply_attrs.insert("taps".to_string(), Value::array(Vec::new()));
            supply_attrs.insert("live".to_string(), Value::TRUE);
            supply_attrs.insert(
                "supplier_id".to_string(),
                Value::int(classify_supplier_id as i64),
            );
            return Ok(Value::make_instance(crate::sym!("Supply"), supply_attrs));
        }

        // Non-live supply: process all values upfront
        let values = match attributes.get("values").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.to_vec(),
            _ => Vec::new(),
        };
        let mut keys_order: Vec<Value> = Vec::new();
        let mut buckets: HashMap<String, Vec<Value>> = HashMap::new();
        for val in values {
            let mapped = self.apply_classify_mapper(&mapper, &val)?;
            let keys = if categorize {
                flatten_categorize_keys(mapped)
            } else {
                vec![mapped]
            };
            for key in keys {
                let key_str = key.to_string_value();
                if !buckets.contains_key(&key_str) {
                    keys_order.push(key);
                }
                buckets.entry(key_str).or_default().push(val.clone());
            }
        }
        // Build result as array of pairs (key => Supply)
        let mut result_values = Vec::new();
        for key in keys_order {
            let key_str = key.to_string_value();
            let items = buckets.remove(&key_str).unwrap_or_default();
            let mut sub_attrs = HashMap::new();
            sub_attrs.insert("values".to_string(), Value::array(items));
            sub_attrs.insert("taps".to_string(), Value::array(Vec::new()));
            sub_attrs.insert("live".to_string(), Value::FALSE);
            let sub_supply = Value::make_instance(crate::sym!("Supply"), sub_attrs);
            result_values.push(Value::value_pair(key, sub_supply));
        }
        let mut new_attrs = HashMap::new();
        new_attrs.insert("values".to_string(), Value::array(result_values));
        new_attrs.insert("taps".to_string(), Value::array(Vec::new()));
        new_attrs.insert("live".to_string(), Value::FALSE);
        Ok(Value::make_instance(crate::sym!("Supply"), new_attrs))
    }

    /// Apply a classify mapper (Block/Hash/Array) to a value.
    pub(super) fn apply_classify_mapper(
        &mut self,
        mapper: &Value,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        match mapper.view() {
            ValueView::Hash(map) => {
                let key = value.to_string_value();
                if let Some(v) = map.get(&key) {
                    Ok(v.clone())
                } else if let Some(def) = &map.default {
                    // Honor the hash's `is default(...)` value for missing keys
                    // (e.g. `is default(())` makes a categorize value uncategorized).
                    Ok((**def).clone())
                } else {
                    Ok(Value::int(0))
                }
            }
            ValueView::Array(items, ..) => {
                let idx = value.to_f64() as usize;
                if idx < items.len() {
                    Ok(items[idx].clone())
                } else {
                    Ok(Value::NIL)
                }
            }
            _ => {
                // Assume callable (Sub, block, etc.)
                self.call_supply_callback(mapper.clone(), vec![value.clone()])
            }
        }
    }

    /// Handle a ClassifyCheck action during supplier emit.
    pub(super) fn handle_classify_emit(
        &mut self,
        source_supplier_id: u64,
        tap_index: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let (mapper, classify_supplier_id, mut seen_keys, mut key_supplier_ids, categorize) =
            match get_classify_state(source_supplier_id, tap_index) {
                Some(state) => state,
                None => return Ok(()),
            };

        let mapped = self.apply_classify_mapper(&mapper, &value)?;
        // `.classify` produces a single key; `.categorize` produces a list of
        // keys (a value may go to several buckets, or to none for `()`).
        let keys: Vec<Value> = if categorize {
            flatten_categorize_keys(mapped)
        } else {
            vec![mapped]
        };

        for key in keys {
            let key_str = key.to_string_value();

            // Find or create sub-supplier for this key
            let sub_supplier_id = if let Some((_, sid)) = key_supplier_ids
                .iter()
                .find(|(k, _)| k.to_string_value() == key_str)
            {
                *sid
            } else {
                // New key — create sub-supplier and its Supply
                let sub_sid = next_supplier_id();
                seen_keys.push(key.clone());
                key_supplier_ids.push((key.clone(), sub_sid));

                // Update state before emitting (so it's visible to callbacks)
                update_classify_state(
                    source_supplier_id,
                    tap_index,
                    seen_keys.clone(),
                    key_supplier_ids.clone(),
                );

                // Create a Supply for this sub-supplier
                let mut sub_supply_attrs = HashMap::new();
                sub_supply_attrs.insert("values".to_string(), Value::array(Vec::new()));
                sub_supply_attrs.insert("taps".to_string(), Value::array(Vec::new()));
                sub_supply_attrs.insert("live".to_string(), Value::TRUE);
                sub_supply_attrs.insert("supplier_id".to_string(), Value::int(sub_sid as i64));
                // A group Supply is preserving (rakudo backs each bucket with a
                // `Supplier::Preserving`): the Pair reaches the outer tap before
                // any value lands in the bucket, so a consumer that taps the
                // group later — the usual shape, since the outer tap only
                // collects the pairs — must still see everything emitted while
                // it was not listening. Without this the bucket's values were
                // dropped and a late tap saw only `done`.
                sub_supply_attrs.insert("preserving".to_string(), Value::TRUE);
                let sub_supply = Value::make_instance(crate::sym!("Supply"), sub_supply_attrs);

                // Emit Pair(key, supply) to the classify supplier's taps
                let pair = Value::value_pair(key, sub_supply);
                let actions = supplier_emit_collect(classify_supplier_id, &pair);
                self.run_supplier_emit_actions(actions);

                sub_sid
            };

            // Emit the value to the sub-supplier
            let actions = supplier_emit_collect(sub_supplier_id, &value);
            self.run_supplier_emit_actions(actions);
        }

        Ok(())
    }

    /// Run the callback/head-limit actions produced by a supplier emit.
    fn run_supplier_emit_actions(&mut self, actions: Vec<SupplierEmitAction>) {
        for action in actions {
            match action {
                SupplierEmitAction::Call(tap, emitted, delay_seconds) => {
                    crate::runtime::native_methods::sleep_for_supply_delay(delay_seconds);
                    let _ = self.call_supply_callback(tap, vec![emitted]);
                }
                SupplierEmitAction::HeadLimitReached { supplier_id: sid2 } => {
                    let deferred_promises = supplier_done_deferred(sid2);
                    for done_cb in take_supplier_done_callbacks(sid2) {
                        let _ = self.invoke_done_callback(done_cb);
                    }
                    for (promise, result) in deferred_promises {
                        promise.keep(result, String::new(), String::new());
                    }
                }
                SupplierEmitAction::ChannelSend { channel, value } => {
                    self.channel_send_value(&channel, value);
                }
                _ => {}
            }
        }
    }

}

/// Flatten a `.categorize` mapper result into a list of keys.
/// Lists/Arrays/Seqs/Slips contribute their elements; an empty list
/// contributes no keys (the value is dropped); anything else is a single key.
pub(super) fn flatten_categorize_keys(mapped: Value) -> Vec<Value> {
    match mapped.view() {
        ValueView::Array(items, ..) => return items.iter().cloned().collect(),
        ValueView::Seq(items) => {
            return items.iter().cloned().collect();
        }
        ValueView::Slip(items) => {
            return items.iter().cloned().collect();
        }
        // An empty/undefined mapper result contributes no keys.
        ValueView::Nil => return Vec::new(),
        _ => {}
    }
    vec![mapped]
}
