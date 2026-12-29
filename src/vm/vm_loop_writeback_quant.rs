use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Set a single weight on a mutable QuantHash bound to a scalar `source`,
    /// coercing the assigned value the same way an element store (`$b<k> = v`)
    /// does: Int for Bag, Real for Mix, truthiness for Set. A non-numeric `Str`
    /// raises X::Str::Numeric, and a zero weight removes the key (Raku semantics).
    /// No-op (and Ok) if `source` does not hold a mutable QuantHash.
    pub(crate) fn quanthash_set_weight(
        &mut self,
        source: &str,
        key: String,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        self.quanthash_set_weight_impl(source, key, None, value)
    }

    /// Like [`Self::quanthash_set_weight`] but keyed by the element OBJECT (the pair
    /// key of a `.pairs`/`.kv` writeback): computes the `.WHICH` store key and
    /// records the element in `original_keys` on insert.
    pub(crate) fn quanthash_set_weight_elem(
        &mut self,
        source: &str,
        elem: &Value,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
        self.quanthash_set_weight_impl(source, key, Some(&elem), value)
    }

    fn quanthash_set_weight_impl(
        &mut self,
        source: &str,
        key: String,
        elem: Option<&Value>,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let source_val = self.get_env_with_main_alias(source);
        let Some(source_val) = source_val else {
            return Ok(());
        };
        // A QuantHash an escaping closure captured sits in a shared
        // `ContainerRef`: classify its contents and store the new weight map
        // back INTO the cell, so every closure sharing it sees the write
        // (#9488).
        if let ValueView::ContainerRef(cell) = source_val.view() {
            let inner = cell.load();
            let value = &self.settle_weight(&inner, value.clone())?;
            store_quanthash_weight(&inner, key, elem, value)?;
            return Ok(());
        }
        let value = &self.settle_weight(&source_val, value.clone())?;
        store_quanthash_weight(&source_val, key, elem, value)?;
        Ok(())
    }

    /// Write the loop variable back to a mutable QuantHash weight during
    /// `for $b.values` (`$_ = X for $b.values` / `for $b.values -> $v { $v = X }`,
    /// `$b` a MixHash/BagHash/SetHash). The key at iteration position `idx` comes
    /// from the pre-captured key order (same unmodified weight map → identical
    /// iteration order as the materialized `.values` list).
    pub(super) fn write_back_quanthash_value_item(
        &mut self,
        source: &str,
        param_name: Option<&str>,
        idx: usize,
        hash_keys: &Option<Vec<String>>,
    ) -> Result<(), RuntimeError> {
        let loop_var = param_name.unwrap_or("_");
        let Some(current) = self.env().get(loop_var).cloned() else {
            return Ok(());
        };
        let Some(keys) = hash_keys else {
            return Ok(());
        };
        let Some(key) = keys.get(idx).cloned() else {
            return Ok(());
        };
        self.quanthash_set_weight(source, key, &current.deref_container())
    }

    /// Write a mutable QuantHash weight back from an rw for-loop param: either
    /// `for $b.kv -> \k, \v { v = X }` (key from the `\k` param, value from `\v`)
    /// or `for $b.values -> $v is rw { $v = X }` (key from the captured order at
    /// `idx`, value from the single rw param / `$_`). Coercion may raise
    /// X::Str::Numeric; weight 0 removes the key.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn write_back_quanthash_rw(
        &mut self,
        source: &str,
        rw_param_names: &[String],
        param_name: Option<&str>,
        idx: usize,
        batch: Option<&Value>,
        hash_keys: &Option<Vec<String>>,
    ) -> Result<(), RuntimeError> {
        if let Some(batch) = batch {
            // `.kv -> \k, \v`: the key is the first param, the value the second.
            if rw_param_names.len() < 2 {
                return Ok(());
            }
            // A writable multi-parameter binds its chunk slot RAW (ADR-0045 row
            // 16), so the param may hold a `ContainerRef` rather than the weight
            // itself. A QuantHash weight is not a stored element container
            // (ADR-0036 §2.4), so this arm wants the VALUE -- handing the cell to
            // `quanthash_set_weight_elem` set every weight to 1.
            // The cell is the one the batch holds; a sigilless parameter is not
            // in the env.
            let held = match batch.view() {
                ValueView::Array(items, _) => items.get(1).cloned(),
                _ => None,
            };
            let Some(value) = held
                .filter(Value::is_container_ref)
                .or_else(|| self.env().get(&rw_param_names[1]).cloned())
            else {
                return Ok(());
            };
            let value = value.deref_container();
            // The key is the one the iteration started from; a read-only key
            // parameter (`-> $k, \v`) need not be in the env at all.
            if let Some(key) = hash_keys.as_ref().and_then(|keys| keys.get(idx)).cloned() {
                return self.quanthash_set_weight(source, key, &value);
            }
            let Some(key) = self.env().get(&rw_param_names[0]).cloned() else {
                return Ok(());
            };
            let key = key.deref_container();
            self.quanthash_set_weight_elem(source, &key, &value)
        } else {
            // `.values -> $v is rw`: single rw param, key by captured order.
            let var = rw_param_names
                .first()
                .map(String::as_str)
                .or(param_name)
                .unwrap_or("_");
            let Some(value) = self.env().get(var).cloned() else {
                return Ok(());
            };
            let Some(keys) = hash_keys else {
                return Ok(());
            };
            let Some(key) = keys.get(idx).cloned() else {
                return Ok(());
            };
            self.quanthash_set_weight(source, key, &value.deref_container())
        }
    }

    /// Write the loop variable back to a hash value during `for %h.values`
    /// (`$_ = X for %h.values` / `for %h.values -> $v { $v = X }`). The hash key
    /// at iteration position `idx` comes from the pre-captured key order, so the
    /// value lands on the same key the `.values` list yielded. Skips the rebuild
    /// when the value is provably unchanged (read-only loops stay O(n)).
    pub(super) fn write_back_hash_value_item(
        &mut self,
        code: &CompiledCode,
        source: &str,
        param_name: Option<&str>,
        idx: usize,
        hash_keys: &Option<Vec<String>>,
    ) {
        let loop_var = param_name.unwrap_or("_");
        let Some(current) = self.env().get(loop_var).cloned() else {
            return;
        };
        let Some(keys) = hash_keys else {
            return;
        };
        let Some(key) = keys.get(idx) else {
            return;
        };
        // The source may hold a shared `ContainerRef` cell (a `:=`-bound hash —
        // `my %h := %g`); deref to read the inner Hash and write back THROUGH the
        // cell so the bound source observes the value mutation (Stage 1).
        let raw_source = self.get_env_with_main_alias(source);
        let Some(hash_items) = raw_source.as_ref().and_then(|v| {
            let inner = v.deref_container();
            match inner.view() {
                ValueView::Hash(hash_items) => Some(hash_items.clone()),
                _ => None,
            }
        }) else {
            return;
        };
        if hash_items.get(key).is_some_and(|existing| {
            crate::vm::vm_loop_writeback::loop_var_unchanged(&current, existing)
        }) {
            return;
        }
        let mut updated = hash_items.as_ref().clone();
        updated.insert(key.clone(), current);
        let updated_value = Value::hash_with_data(Value::hash_arc(updated));
        self.write_back_container_source(code, source, None, &raw_source, updated_value);
    }

    /// Write back modified loop variable to the original scalar variable.
    /// Used when iterating over a list of scalar variables like `for ($a, $b, $c)`.
    ///
    /// A MULTI-parameter loop chunks the source, so `idx` counts chunks, not
    /// items, and each of the chunk's `arity` slots has its own source variable
    /// and its own parameter. `rw_param_names` is the per-slot alias marker
    /// (empty for a slot whose parameter is a plain readonly binding, which
    /// cannot have been written and must not overwrite its source), the same
    /// distinction [`Self::write_back_for_rw_param`] makes for an `@`-array
    /// source. Without this the single-slot path below wrote the whole CHUNK
    /// over the FIRST source variable: `for ($a, $b) -> \x, \y { x = 9; y = 8 }`
    /// left `$a` holding `(9, 8)` and `$b` untouched.
    /// Route a `for ($a, $b, ...)` per-iteration source writeback to the
    /// single- or multi-parameter form. A multi-parameter loop chunks the
    /// source, so it needs the per-slot form. Inline so the per-iteration call
    /// of a loop with no source variables costs its one test, not a call.
    ///
    /// An item that is its variable's own container has nothing to write back:
    /// each store went to the container, and a rebind of the parameter
    /// (`$_ := 5`) is none of the variable's business.
    #[inline]
    pub(super) fn write_back_to_source_vars(
        &mut self,
        code: &CompiledCode,
        spec: &crate::opcode::ForLoopSpec,
        param_name: Option<&str>,
        idx: usize,
        arity: usize,
        item: Option<&Value>,
    ) {
        // A loop that owns its topic slot cannot write `$_`
        // (`ForLoopSpec::topic_slot_only`), so there is nothing to write back,
        // and the env's `_` it would read is the enclosing topic.
        // Nor can a named parameter bound only in its slot
        // (`param_slot_only`): it is readonly, and the env's name it would read
        // is an enclosing binding's.
        if spec.source_var_names.is_empty() || spec.topic_slot_only || spec.param_slot_only {
            return;
        }
        // The loop keeps no item when the names do not line up with its items.
        let Some(item) = item else {
            return;
        };
        if spec.chunks_items() {
            self.write_back_to_source_vars_multi(code, spec, idx, arity.max(1), Some(item));
        } else if !item.is_container_ref() {
            self.write_back_to_source_var(
                code,
                &spec.source_var_names,
                &spec.source_var_locals,
                param_name,
                idx,
            );
        }
    }

    pub(super) fn write_back_to_source_vars_multi(
        &mut self,
        code: &CompiledCode,
        spec: &crate::opcode::ForLoopSpec,
        idx: usize,
        arity: usize,
        chunk: Option<&Value>,
    ) {
        let cells = chunk.and_then(Value::as_list_items);
        let base = idx * arity;
        for (j, pname) in spec.rw_param_names.iter().enumerate() {
            let is_container = cells
                .as_ref()
                .is_some_and(|items| items.get(j).is_some_and(Value::is_container_ref));
            if pname.is_empty() || is_container || crate::term_names::term_spelling(pname).is_some()
            {
                continue;
            }
            let Some(target) = spec
                .source_var_names
                .get(base + j)
                .filter(|t| !t.is_empty())
            else {
                continue;
            };
            let Some(current_val) = self.env().get(pname).cloned() else {
                continue;
            };
            self.store_loop_source_var(
                code,
                &spec.source_var_locals,
                base + j,
                target,
                current_val,
            );
        }
    }

    pub(super) fn write_back_to_source_var(
        &mut self,
        code: &CompiledCode,
        source_var_names: &[String],
        source_var_locals: &[Option<u32>],
        param_name: Option<&str>,
        idx: usize,
    ) {
        if source_var_names.is_empty() || idx >= source_var_names.len() {
            return;
        }
        let var_name = param_name.unwrap_or("_");
        let Some(current_val) = self.env().get(var_name).cloned() else {
            return;
        };
        let target = source_var_names[idx].clone();
        if target.is_empty() {
            return;
        }
        self.store_loop_source_var(code, source_var_locals, idx, &target, current_val);
    }

    /// Whether item `idx` of a `for ($a, $b)` is read from a variable that is a
    /// value and no container: a read-only parameter, a `:=` to a value.
    // Cost: O(m), m = bytes of the name; O(1) when the source is no such list.
    pub(super) fn loop_source_var_is_value(
        &self,
        spec: &crate::opcode::ForLoopSpec,
        idx: usize,
    ) -> bool {
        spec.source_var_names
            .get(idx)
            .is_some_and(|name| self.name_is_readonly_binding(name))
    }

    /// Store one loop-source variable, preferring the compiler-baked slot.
    ///
    /// §1.5: write straight into the compiler-baked local slot when known,
    /// instead of re-resolving `target` by name; fall back to the by-name search
    /// only when the compiler recorded no slot (`our`/global/undeclared target).
    fn store_loop_source_var(
        &mut self,
        code: &CompiledCode,
        source_var_locals: &[Option<u32>],
        idx: usize,
        target: &str,
        value: Value,
    ) {
        self.env_mut().insert(target.to_string(), value.clone());
        match source_var_locals.get(idx).copied().flatten() {
            Some(slot) => {
                let slot = slot as usize;
                if slot < self.locals.len() {
                    self.locals[slot] = value;
                }
            }
            None => self.update_local_if_exists(code, target, &value),
        }
    }

    /// Write back the named rw param to the source container at the given index.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn write_back_for_rw_param(
        &mut self,
        code: &CompiledCode,
        source_var: &Option<String>,
        param_name: Option<&str>,
        rw_param_names: &[String],
        idx: usize,
        arity: usize,
        kv_mode: bool,
        hash_keys: &Option<Vec<String>>,
    ) {
        let Some(source) = source_var else {
            return;
        };
        // A sigilless parameter of several lives in its slot, bound to the
        // element's own container if it has one: the env holds no value of it.
        if rw_param_names
            .last()
            .is_some_and(|name| crate::term_names::term_spelling(name).is_some())
        {
            return;
        }
        if source.starts_with('@') || source.starts_with('%') {
            // For hash sources, read as array for writeback. The source may hold
            // a shared `ContainerRef` cell (a `:=`-bound array) — deref to read
            // the inner Array and write back THROUGH the cell (Stage 1).
            let source_val = self.get_env_with_main_alias(source);
            let (items, kind) = if source.starts_with('@') {
                match source_val
                    .as_ref()
                    .map(|v| v.deref_container())
                    .and_then(Value::into_array)
                {
                    Some((items, kind)) => (items, kind),
                    _ => return,
                }
            } else {
                // Hash: can't do positional writeback easily; use hash-specific logic
                // The hash source may be a shared `ContainerRef` cell (a
                // `:=`-bound hash); deref to read the inner Hash and write back
                // THROUGH the cell so the bound source observes the mutation.
                if kv_mode && arity > 1 && rw_param_names.len() >= 2 {
                    // For %hash.kv -> $key, $val is rw: read $key and $val, update hash
                    let key_name = &rw_param_names[0];
                    let val_name = &rw_param_names[1];
                    if let Some(key) = self.env().get(key_name).cloned()
                        && let Some(val) = self.env().get(val_name).cloned()
                        && let Some(hash_items) = source_val.as_ref().and_then(|v| {
                            let inner = v.deref_container();
                            match inner.view() {
                                ValueView::Hash(h) => Some(h.clone()),
                                _ => None,
                            }
                        })
                    {
                        let mut updated = hash_items.as_ref().clone();
                        let key_str = key.to_string_value();
                        updated.insert(key_str, val);
                        let updated_value = Value::hash_with_data(Value::hash_arc(updated));
                        self.write_back_container_source(
                            code,
                            source,
                            None,
                            &source_val,
                            updated_value,
                        );
                    }
                } else if !kv_mode {
                    // %hash.values -> $val is rw: positional writeback using pre-captured key order
                    let var_name = param_name.unwrap_or("_");
                    if let Some(keys) = hash_keys
                        && let Some(val) = self.env().get(var_name).cloned()
                        && let Some(hash_items) = source_val.as_ref().and_then(|v| {
                            let inner = v.deref_container();
                            match inner.view() {
                                ValueView::Hash(h) => Some(h.clone()),
                                _ => None,
                            }
                        })
                        && idx < keys.len()
                    {
                        let mut updated = hash_items.as_ref().clone();
                        updated.insert(keys[idx].clone(), val);
                        let updated_value = Value::hash_with_data(Value::hash_arc(updated));
                        self.write_back_container_source(
                            code,
                            source,
                            None,
                            &source_val,
                            updated_value,
                        );
                    }
                }
                return;
            };
            if kv_mode && arity > 1 && rw_param_names.len() >= 2 {
                // .kv mode: chunk is [key, val]. Write back val at key position.
                let val_name = &rw_param_names[1];
                if let Some(val) = self.env().get(val_name).cloned()
                    && idx < items.len()
                {
                    let mut updated = items.to_vec();
                    updated[idx] = val;
                    let updated_value = Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(updated)),
                        kind,
                    );
                    self.write_back_container_source(
                        code,
                        source,
                        None,
                        &source_val,
                        updated_value,
                    );
                }
            } else if kv_mode {
                // `-> \k, *@r`: the items are keys and values in turn, whose
                // positions are not the source's.
            } else if !rw_param_names.is_empty() {
                // Multi-param rw: read each named param and write back to the
                // array. Also the `arity == 1` multi-param case a trailing slurpy
                // produces (`for @a <-> $x, *@r`): the single-param branch below
                // would write the whole chunk over `items[idx]`, since a
                // multi-param loop has no `param_name` and falls back to `$_`.
                let base = idx * arity;
                let mut updated = items.to_vec();
                for (j, pname) in rw_param_names.iter().enumerate() {
                    if base + j < updated.len()
                        && let Some(val) = self.env().get(pname).cloned()
                    {
                        updated[base + j] = val;
                    }
                }
                let updated_value = Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(updated)),
                    kind,
                );
                self.write_back_container_source(code, source, None, &source_val, updated_value);
            } else {
                // Single-param rw: read the named param (or $_) and write back
                let var_name = param_name.unwrap_or("_");
                let Some(current_val) = self.env().get(var_name).cloned() else {
                    return;
                };
                // A multi-dimensional shaped array iterates its leaves (#14248).
                if kind.is_shaped()
                    && let Some(updated) =
                        crate::vm::vm_loop_writeback_shaped::shaped_leaf_writeback(
                            source_val.as_ref(),
                            idx,
                            &current_val,
                        )
                {
                    if let Some(updated_value) = updated {
                        self.write_back_container_source(
                            code,
                            source,
                            None,
                            &source_val,
                            updated_value,
                        );
                    }
                    return;
                }
                if idx >= items.len() {
                    return;
                }
                // Skip the O(n) rebuild when the rw variable is unchanged — a
                // read-only `<->` loop (`for @big <-> $x { $s += $x }`) would
                // otherwise be O(n^2). See `loop_var_unchanged`.
                if crate::vm::vm_loop_writeback::loop_var_unchanged(&current_val, &items[idx]) {
                    return;
                }
                let mut updated = items.to_vec();
                updated[idx] = current_val;
                let updated_value = Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(updated)),
                    kind,
                );
                self.write_back_container_source(code, source, None, &source_val, updated_value);
            }
        } else if source.starts_with('%') {
            // Hash writeback: not straightforward by index; skip for now
        } else {
            // A mutable QuantHash bound to a scalar (`for $b.values -> $v is rw`,
            // `for $b.kv -> \k, \v`) is written back to its weights by
            // `write_back_quanthash_rw` *before* the body-result match (its
            // coercion can throw). Skip the generic scalar writeback here, which
            // would otherwise clobber `$b` with the bare weight value.
            // `$b` may hold its QuantHash in a container cell (a `.values` /
            // `.pairs` producer boxes it, ADR-19693): look inside it.
            if matches!(
                self.get_env_with_main_alias(source)
                    .map(|v| v.deref_container())
                    .as_ref()
                    .map(Value::view),
                Some(ValueView::Bag(_, true) | ValueView::Mix(_, true) | ValueView::Set(_, true))
            ) {
                return;
            }
            // Scalar binding: write back directly
            // For kv_mode with arity > 1 on a Pair source (e.g. `for $pair.kv -> $key, $value is rw`),
            // read the value from the second rw param and reconstruct the Pair.
            if kv_mode && arity > 1 && rw_param_names.len() >= 2 {
                if let Some(existing) = self.get_env_with_main_alias(source) {
                    let val_name = &rw_param_names[1];
                    if let Some(val) = self.env().get(val_name).cloned() {
                        let writeback_val = match existing.view() {
                            ValueView::Pair(key, _) => Value::pair(key.clone(), val),
                            ValueView::ValuePair(key, _) => Value::value_pair(key.clone(), val),
                            _ => return,
                        };
                        self.set_env_with_main_alias(source, writeback_val.clone());
                        self.update_local_if_exists(code, source, &writeback_val);
                    }
                }
                return;
            }
            let var_name = param_name.unwrap_or("_");
            let Some(current_val) = self.env().get(var_name).cloned() else {
                return;
            };
            // If the source variable holds a Pair, update only the pair's value
            // (this handles `for $pair.value -> $v is rw { ... }`). The source may
            // be a `ContainerRef` (a closure-captured / `:=`-bound `$pair`); deref
            // it to inspect the Pair and write back THROUGH the shared container so
            // we don't clobber `$pair` itself with a bare scalar.
            let raw_source = self.get_env_with_main_alias(source);
            let inner = raw_source.as_ref().map(|v| v.deref_container());
            let writeback_val = match inner.as_ref().map(Value::view) {
                Some(ValueView::Pair(key, _)) => Value::pair(key.clone(), current_val),
                Some(ValueView::ValuePair(key, _)) => Value::value_pair(key.clone(), current_val),
                _ => current_val,
            };
            if let Some(ValueView::ContainerRef(arc)) = raw_source.as_ref().map(Value::view) {
                arc.lock().unwrap().clone_from(&writeback_val);
            } else {
                self.set_env_with_main_alias(source, writeback_val.clone());
                self.update_local_if_exists(code, source, &writeback_val);
            }
        }
    }
}

/// Set `key`'s weight in the mutable QuantHash `container` from `value` (Int
/// for Bag, Real for Mix, truthiness for Set; a zero weight removes the key),
/// in its own node, so every holder reads the new weight and its identity
/// stays. `elem` is the element OBJECT behind a `.WHICH` key, recorded in
/// `original_keys` on insert. `false`, with nothing written, when `container`
/// is not a mutable QuantHash.
///
/// Shared with the QuantHash-subclass delegation
/// (`vm_baggy_subclass_delegate.rs`), whose backing store is a plain
/// QuantHash value rather than a named variable.
// Cost: O(1) expected.
pub(crate) fn store_quanthash_weight(
    container: &Value,
    key: String,
    elem: Option<&Value>,
    value: &Value,
) -> Result<bool, RuntimeError> {
    let record = |originals: &mut Option<ValueMap>, key: &str| {
        if let Some(el) = elem {
            crate::runtime::utils::record_quanthash_original(
                originals.get_or_insert_with(Default::default),
                key,
                el,
            );
        }
    };
    let forget = |originals: &mut Option<ValueMap>, key: &str| {
        if let Some(ok) = originals.as_mut() {
            ok.remove(key);
        }
    };
    match container.view() {
        ValueView::Bag(bag, true) => {
            let count = crate::runtime::Interpreter::bag_assignment_count(value)?;
            // SAFETY: audited aliased in-place container write; see
            // `value::aliased_mut` (no other borrow into the node is live).
            let b = unsafe { crate::value::gc_contents_mut(&bag) };
            // A Bag holds positive integer counts: a weight of 0 *or below*
            // removes the element (negative counts are not representable),
            // unlike a Mix where a negative weight is retained.
            if !num_traits::Signed::is_positive(&count) {
                b.counts.remove(&key);
                forget(&mut b.original_keys, &key);
            } else {
                record(&mut b.original_keys, &key);
                b.counts.insert(key, count);
            }
        }
        ValueView::Mix(mix, true) => {
            let weight = crate::runtime::Interpreter::mix_assignment_weight(value)?;
            // SAFETY: as above.
            let m = unsafe { crate::value::gc_contents_mut(&mix) };
            if weight == 0.0 {
                m.remove(&key);
                forget(&mut m.original_keys, &key);
            } else {
                record(&mut m.original_keys, &key);
                m.insert(key, weight);
            }
        }
        ValueView::Set(set, true) => {
            let present = value.truthy();
            // SAFETY: as above.
            let s = unsafe { crate::value::gc_contents_mut(&set) };
            if present {
                record(&mut s.original_keys, &key);
                s.elements.insert(key);
            } else {
                s.elements.remove(&key);
                forget(&mut s.original_keys, &key);
            }
        }
        _ => return Ok(false),
    }
    Ok(true)
}
