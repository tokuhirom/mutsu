use super::*;
use crate::value::{JunctionKind, SeqView};

impl Interpreter {
    // Cost: O(e), e = elements in a deferred map/grep index; eager sequences
    // cost O(e) to copy and other values are O(1).
    fn normalize_delete_seq_index(&mut self, value: &Value) -> Result<Option<Value>, RuntimeError> {
        match value.view() {
            // One held in a `$` container is a single subscript.
            ValueView::Seq(body) if matches!(body.view(), SeqView::ItemSeq | SeqView::ItemList) => {
                Ok(Some(self.itemized_seq_subscript(value.clone())?))
            }
            ValueView::Seq(body) => {
                let body = std::sync::Arc::clone(&body);
                if body.is_gather_source() || body.is_unread_whole() {
                    self.pull_seq_body(&body)?;
                }
                Ok(Some(Value::array_with_kind(
                    crate::value::Value::array_arc(body.to_vec()),
                    crate::value::ArrayKind::List,
                )))
            }
            ValueView::Slip(items) => Ok(Some(Value::array_with_kind(
                crate::value::Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            ))),
            ValueView::Scalar(inner) => self.normalize_delete_seq_index(inner),
            ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) => {
                let inner = cell.load();
                self.normalize_delete_seq_index(&inner)
            }
            _ => Ok(None),
        }
    }

    /// The keys a range names under `{ }` (`%h{'a'..'c'}:delete`), as a list.
    /// Any other index is left as it is, and so is a range without an end.
    // Cost: O(k), k = keys of the range.
    fn range_as_keys(target: &Value, idx: Value) -> Value {
        let keyed = target.with_deref(|v| {
            matches!(
                v.view(),
                ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
        });
        if keyed
            && idx.is_range()
            && !crate::runtime::Interpreter::range_elems_f64(&idx).is_infinite()
        {
            return Value::array(crate::runtime::utils::value_to_list(&idx));
        }
        idx
    }

    /// Trim trailing "holes" from a named array variable after deletion.
    /// A hole is a deleted slot or an uninitialized `Package("Any")`/typed
    /// gap marker — the same predicate `ArrayData::hole_at` implements.
    /// Explicitly assigned slots are tracked via the array's own embedded
    /// `initialized` set and are NOT trimmed.
    fn trim_trailing_array_holes(&mut self, place: StorePlace, var_name: &str) {
        // The same root `unmark_initialized_indices` recorded the holes on (a
        // unit lexical slot, or the array inside a `ContainerRef` cell).
        let Some(mut container) = self.place_root_mut(place, var_name) else {
            return;
        };
        container.with_array_mut(|items, kind| {
            // A shaped array is fixed-size: `:delete` empties a slot, it never
            // shortens the array. Trimming is only right for an unshaped one
            // (`my @a; @a[0] = 1; @a[0,1]:delete` really does leave `[]`), so a
            // trailing delete on `my @z[3]` must keep all three slots — and the
            // shape metadata that goes with them.
            if kind.is_shaped() {
                return;
            }
            // Container identity (§3): trim through the shared backing node.
            let arr = crate::value::gc_data_mut(items);
            // ADR-0049 slice 5: fold onto `ArrayData::hole_at`'s embedded
            // `value_type`/`initialized` -- this used to open-code its own
            // copy of the predicate, consulting the name-keyed
            // `var_type_constraint(var_name)` side table (ADR-0042's target
            // for retirement) instead of the array's own embedded
            // `value_type`, which could diverge for a bound/aliased array
            // whose name carries no constraint of its own.
            arr.trim_trailing_holes();
        });
    }

    /// The bookkeeping every `:delete` of the array slots `idx` addresses on
    /// `var_name` does once the slots hold the hole marker, shared by the
    /// plain `:delete` and its adverb companions (`:v:delete`, #11320):
    /// drop the slots from the `initialized` set (which `:exists` reads,
    /// through `ArrayData::hole_at`), and
    /// trim trailing holes.
    // Cost: O(k + n), k = addressed indices, n = array length (the first
    // delete materializes the `initialized` set; the trim walks the tail).
    pub(crate) fn finish_array_slot_delete(
        &mut self,
        place: StorePlace,
        var_name: &str,
        idx: &Value,
    ) {
        self.unmark_initialized_indices(place, var_name, idx);
        self.trim_trailing_array_holes(place, var_name);
    }

    /// Fast path for simple `%h{$key}:delete` — skip metadata lookups.
    #[inline]
    fn try_fast_hash_delete(
        &mut self,
        code: &CompiledCode,
        place: StorePlace,
        var_name: &str,
        slot: Option<u32>,
        idx: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !var_name.starts_with('%') || var_name == "%*ENV" {
            return None;
        }
        if !self.local_bind_pairs.is_empty() {
            return None;
        }
        // Reject complex index types
        if matches!(
            idx.view(),
            ValueView::Array(..)
                | ValueView::Whatever
                | ValueView::GenericRange { .. }
                // A bare type object key coerces to "" (warning / user .Str) —
                // handled on the slow path.
                | ValueView::Package(..)
        ) {
            return None;
        }
        // ADR-0042 slice 1: read the target hash's own embedded metadata
        // instead of the scope-blind name-keyed map. `container_type_metadata`
        // (true iff `value_type` OR `key_type` OR `declared_type` is set)
        // rather than `element_constraint_for` so a key-only object hash
        // (`my %h{Int}`, empty `value_type`) still bails to the slow path.
        // Scoped tightly: `current` clones the hash's Arc, and the
        // `strong_count` check below (the "does an external binding exist"
        // heuristic) counts every live clone — an unscoped `current` here
        // inflated it by one and permanently disabled this fast path (see
        // the identical bug fixed in `try_fast_hash_element_assign`,
        // `vm_var_assign_element.rs`).
        {
            let current = self
                .place_env_get(place, var_name)
                .cloned()
                .unwrap_or(Value::NIL);
            if self.types.has_container_type_metadata(&current)
                || self.lexicals.is_readonly(var_name)
            {
                return None;
            }
        }
        match self.place_env_get(place, var_name).map(Value::view) {
            Some(ValueView::Hash(hash_arc)) => {
                let strong_count = crate::gc::Gc::strong_count_of(&hash_arc);
                if strong_count > 2 {
                    return None;
                }
                // A `Slot` place mutates the slot's own node; only a `Named`
                // target keeps a second copy in a local slot to drop first.
                let local_slot = if strong_count == 2 && place == StorePlace::Named {
                    Some(self.resolve_local_slot(code, slot, var_name)?)
                } else {
                    None
                };
                if hash_arc.has_type_meta() {
                    return None;
                }
                // A `:delete` of an absent key yields the hash's `is default(...)`
                // value (Raku semantics), not Nil. Capture it before the env
                // borrow is released for the mutating remove below.
                let container_default = hash_arc.default.as_deref().cloned();
                let key = idx.to_string_value();
                if let Some(slot) = local_slot {
                    self.locals[slot] = Value::NIL;
                }
                let removed = self
                    .place_env_get_mut(place, var_name)
                    .and_then(|v| {
                        // Container identity (§3): remove through the shared
                        // backing node.
                        v.with_hash_mut(|hash| crate::value::gc_data_mut(hash).remove(&key))
                    })
                    .flatten();
                // An absent key deletes to Any (typed hashes never take this
                // fast path, so the hole type is always Any here).
                let removed = removed
                    .or(container_default)
                    .unwrap_or_else(|| Value::package(crate::symbol::wk::any()))
                    .into_deref();
                if let Some(slot) = local_slot
                    && let Some(env_val) = self.place_env_get(place, var_name).cloned()
                {
                    self.locals[slot] = env_val;
                }
                Some(Ok(removed))
            }
            _ => None,
        }
    }

    // Cost: O(1) amortized for a single index on a plain array (trailing holes are
    // trimmed, each at most once); O(k) for a slice, k = indices. A shaped target pays
    // `delete_array_multidim`'s O(E).
    pub(super) fn exec_delete_index_named_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        kind: SubscriptKind,
    ) -> Result<(), RuntimeError> {
        // `%*ENV<K>:delete` in a sub edits the frame overlay's copy of the
        // base-tier hash; publish it like an element store (#16559).
        let process_env =
            self.process_hash_store_begin(crate::vm::vm_value_helpers::const_str(code, name_idx));
        let sym = code.const_sym(name_idx);
        let hidden = slot
            .is_none()
            .then(|| self.hidden_package_scalar_cell(sym.as_str()))
            .flatten();
        let result = if let Some(cell) = hidden {
            // The name shows a caller's variable; the delete looks it up often.
            let shown = self.env().get_sym(sym).cloned();
            self.env_mut().insert_sym(sym, cell);
            let result = self.exec_delete_index_named_op_unpublished(code, name_idx, slot, kind);
            if let Some(shown) = shown {
                self.env_mut().insert_sym(sym, shown);
            }
            result
        } else {
            self.exec_delete_index_named_op_unpublished(code, name_idx, slot, kind)
        };
        if process_env && result.is_ok() {
            self.publish_process_hash_store();
        }
        result
    }

    fn exec_delete_index_named_op_unpublished(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        kind: SubscriptKind,
    ) -> Result<(), RuntimeError> {
        if kind == SubscriptKind::Positional
            && let Some(index) = self.stack.last()
        {
            self.refuse_no_int_index(index)?;
        }
        // A Junction deletes under each of its eigenstates.
        if self.stack.last().is_some_and(Value::is_junction_value) {
            let target = slot
                .and_then(|s| self.locals.get(s as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned());
            if !target.as_ref().is_some_and(takes_junction_keys)
                && let Some(index) = self.stack.pop()
                && let Some((junction, keys)) = eigenstate_keys(&index, kind)
            {
                drop(target);
                let mut removed = Vec::with_capacity(keys.len());
                for key in keys {
                    self.stack.push(key);
                    self.exec_delete_index_named_op_unpublished(code, name_idx, slot, kind)?;
                    removed.push(self.stack.pop().unwrap_or(Value::NIL));
                }
                self.stack.push(Value::junction(junction, removed));
                return Ok(());
            }
        }
        if kind == SubscriptKind::Associative
            && let Some(keys) = self.stack.last().and_then(keys_with_junction)
        {
            self.stack.pop();
            let mut removed = Vec::with_capacity(keys.len());
            for key in keys {
                self.stack.push(super::vm_var_index_ops::one_key(&key));
                self.exec_delete_index_named_op_unpublished(code, name_idx, slot, kind)?;
                removed.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::array(removed));
            return Ok(());
        }
        // A user `postcircumfix` candidate takes `:delete` itself (#14538).
        if kind != SubscriptKind::Unknown
            && let Some(index) = self.stack.last().cloned()
        {
            let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let target = slot
                .and_then(|s| self.locals.get(s as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned());
            let _ = var_name;
            if let Some(target) = target
                && let Some(answer) = self.user_postcircumfix_for_exists_delete(
                    &target,
                    &index,
                    "delete",
                    true,
                    kind == SubscriptKind::Positional,
                )?
            {
                self.stack.pop();
                self.stack.push(answer);
                return Ok(());
            }
        }
        if let Some(err) = slot
            .and_then(|s| self.locals.get(s as usize))
            .or_else(|| self.env().get_sym(code.const_sym(name_idx)))
            .and_then(|target| super::vm_capture_element_store::capture_delete_error(target, kind))
        {
            return Err(err);
        }
        if kind == SubscriptKind::Positional
            && let Some(target) = slot
                .and_then(|s| self.locals.get(s as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
        {
            let index = self.stack.last().cloned();
            self.refuse_positional_delete(&target, index.as_ref())?;
        }
        if kind == SubscriptKind::Associative
            && let Some(target) = slot
                .and_then(|s| self.locals.get(s as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
        {
            self.refuse_keyless_delete(&target)?;
            if let Some(index) = self.stack.last().cloned()
                && let Some(answer) = self.delete_from_stash(&target, &index)
            {
                self.stack.pop();
                self.stack.push(answer?);
                return Ok(());
            }
        }
        // A whole-container `:=` bound variable (`my %g := %h`) holds a shared
        // `ContainerRef` cell. The delete logic operates on plain Hash/Array
        // values read from env, so temporarily unwrap the cell's inner container
        // into env for the duration of the op, then write the mutated result
        // back through the cell (so every alias observes the delete) and restore
        // the cell in env and the local slot.
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // ADR-0068: the delete restructures an aliased container in place. An
        // attribute hash is shared by the instance and this frame's env, so
        // two threads deleting from (or inserting into) it race on the backing
        // map (#11701). Held for the whole op: the region below runs no user
        // Raku code beyond the key sequence's own evaluation.
        let _struct_guard = self.named_root_struct_guard(code, slot, &var_name);
        // A user object key of a `Str`-keyed hash is deleted under its `.Str`
        // (#13293).
        if let Some(last) = self.stack.last()
            && Self::index_may_run_str(last)
            && let Some(hash) = slot
                .and_then(|s| self.locals.get(s as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
        {
            let key = self.stack.pop().unwrap_or(Value::NIL);
            let key = self.key_to_delete(&hash, key)?;
            self.stack.push(key);
        }
        // Materialize a lazy key sequence before refreshing a scalar-held
        // target from its local slot.  The sequence may close over that same
        // target (`$store.pairs.grep(...).map(*.key)`); replacing the env
        // mirror first would make the deferred iterator observe a different
        // container and the subsequent delete would silently select nothing.
        if let Some(index) = self.stack.last().cloned()
            && let Some(index) = self.normalize_delete_seq_index(&index)?
            && let Some(top) = self.stack.last_mut()
        {
            *top = index;
        }
        if kind == SubscriptKind::Associative
            && let Some(top) = self.stack.last_mut()
            && let Some(keys) = range_of_keys(top)
        {
            *top = keys;
        }
        let place = self.store_place(code, slot, false, &var_name);
        let home = self.enter_delete_home(code, slot, &var_name, place)?;
        let place = home.place;
        let result = self.exec_delete_index_named_op_inner(code, name_idx, slot, place, kind);
        self.exit_delete_home(code, slot, &var_name, home);
        result
    }

    fn exec_delete_index_named_op_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        place: StorePlace,
        kind: SubscriptKind,
    ) -> Result<(), RuntimeError> {
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        self.lazy_index_on_top(
            |vm| {
                vm.place_env_get(place, &var_name)
                    .cloned()
                    .unwrap_or(Value::NIL)
            },
            kind == SubscriptKind::Associative || var_name.starts_with('%'),
        )?;
        let idx = self.stack.pop().unwrap_or(Value::NIL);
        crate::vm::vm_var_ops::throw_if_failure(&idx)?;
        let idx = self.itemized_seq_subscript(idx)?;
        // Method-produced key lists are lazy `Seq`s (`%h.keys`, `grep`, and
        // `map` all use this representation).  In a hash subscript they are
        // ordinary multi-key slices, just like a parenthesized list; leaving
        // the Seq opaque makes `:delete` stringify the whole sequence and
        // remove one nonexistent key instead of deleting each selected key.
        let idx = self.normalize_delete_seq_index(&idx)?.unwrap_or(idx);
        // An *itemized* list subscript (`@a[$(7,8,9)]:delete`) is a SINGLE
        // subscript, not a slice. Only a POSITIONAL one numifies (to its
        // `.Int`, the element count); a HASH subscript keeps the value itself
        // as the key, so `%c{$(1, 2)}:delete` removes the key the matching
        // `%c{$(1, 2)} = …` wrote.
        //
        // The opcode records no bracket kind, so the target decides: unlike the
        // read and `:exists` paths (which carry `is_positional` / `kind`), this
        // one only has the variable name. A `%h`-shaped target is exactly the
        // case that must not numify.
        if let Some(target) = self.place_env_get(place, &var_name).cloned() {
            let parts = crate::runtime::methods_shaped_hash::shaped_hash_parts(&idx);
            if let Some(list) = self.shaped_hash_prefix_op(
                &target,
                &parts,
                crate::runtime::methods_shaped_hash::PrefixOp::Delete,
            )? {
                self.stack.push(list);
                return Ok(());
            }
        }
        let target_is_hash = self
            .place_env_get(place, &var_name)
            .map(|v| matches!(v.deref_container().view(), ValueView::Hash(_)))
            .unwrap_or(false);
        let target_is_array = self
            .place_env_get(place, &var_name)
            .is_some_and(|v| matches!(v.deref_container().view(), ValueView::Array(..)));
        let mut idx = crate::vm::vm_positional_index_key::string_range_subscript(idx);
        if !target_is_hash {
            idx = self.complex_subscript(idx)?;
        }
        if target_is_array {
            idx = self.aggregate_index_to_int(idx)?;
            idx = self.object_index_as_int(idx)?;
        }
        let idx = match idx.view() {
            ValueView::Array(items, crate::value::ArrayKind::ItemList) if !target_is_hash => {
                Value::int(items.len() as i64)
            }
            ValueView::Scalar(inner)
                if !target_is_hash
                    && (inner.is_range() || matches!(inner.view(), ValueView::Array(..))) =>
            {
                Value::int(crate::runtime::utils::value_to_list(inner).len() as i64)
            }
            // A hash subscript keeps the itemized value as ONE key. Wrapped in
            // a `Scalar` so the slice machinery below — which matches on
            // `ValueView::Array` regardless of `ArrayKind`, in a dozen places —
            // leaves it alone and it reaches the single-key tail.
            ValueView::Array(
                _,
                crate::value::ArrayKind::ItemList
                | crate::value::ArrayKind::ItemArray
                | crate::value::ArrayKind::ItemShaped,
            ) if target_is_hash => Value::scalar(idx.clone()),
            _ => idx,
        };
        let idx = match self.place_env_get(place, &var_name) {
            Some(target) => Self::range_as_keys(target, idx),
            None => idx,
        };
        // A positional `@a[$i]:delete` with a type-object index (`$i`
        // undefined) is not a hash lookup, and — unlike an `Instance`/`Mixin`
        // target — has no DELETE-POS to dispatch to either: raku's
        // `postcircumfix:<[ ]>` refuses to index with a type object at all.
        let target_is_array = self
            .place_env_get(place, &var_name)
            .map(|v| matches!(v.deref_container().view(), ValueView::Array(..)))
            .unwrap_or(false);
        if target_is_array && crate::vm::vm_var_ops::is_type_object_index(&idx) {
            return Err(self.type_object_index_error(&idx, None, Some(&var_name)));
        }
        let idx = if target_is_array {
            let array = self
                .place_env_get(place, &var_name)
                .map_or(Value::NIL, Value::deref_container);
            let one = !matches!(
                idx.view(),
                ValueView::Array(..) | ValueView::Sub(_) | ValueView::Whatever
            );
            if !matches!(idx.view(), ValueView::Array(keys, _) if keys.is_empty())
                && let Some(refusal) =
                    native_delete_refusal(array.descalarize(), one).or_else(|| {
                        super::vm_shaped_bounds::slot_refusal(array.descalarize(), false, 1)
                    })
            {
                return Err(refusal);
            }
            self.shaped_subscript(&array, std::slice::from_ref(&idx))?;
            let idx = self.resolved_slice_index(idx, &array)?;
            crate::vm::vm_positional_index_key::positional_store_index(idx)?
        } else {
            idx
        };
        // An `is Hash`/`is Map` subclass instance (`$h<k>:delete`): delegate
        // DELETE-KEY to the backing `__mutsu_hash_storage` directly, ahead of
        // the `declares`-gated block below (which only recognizes a
        // user-DECLARED DELETE-KEY method — our native storage delegation
        // isn't a registered `MethodDef`, so it would otherwise silently fall
        // through here, `$h<k>:delete` a no-op). `try_hash_storage_delegate_mut`
        // itself defers to a real user override when the class declares one.
        if let Some(target) = self.place_env_get(place, &var_name).cloned()
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && (attributes.contains_key(crate::symbol::wk::hash_storage())
                || attributes.contains_key(crate::symbol::wk::baggy_data()))
        {
            // `$h{7, 8}:delete` deletes one key after the other.
            if let ValueView::Array(keys, kind) = idx.view()
                && !kind.is_itemized()
                && keys.len() > 1
                && attributes.contains_key(crate::symbol::wk::hash_storage())
                && !self.has_user_method_including_role(class_name.as_str(), "DELETE-KEY")
            {
                let mut deleted = Vec::with_capacity(keys.len());
                for key in keys.iter() {
                    let key = key.deref_container();
                    if let Some(result) = self.try_hash_storage_delegate_mut(
                        &var_name,
                        &target,
                        "DELETE-KEY",
                        std::slice::from_ref(&key),
                    ) {
                        deleted.push(result?);
                    }
                }
                self.stack.push(Value::array(deleted));
                return Ok(());
            }
            let idx_arg = match idx.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                ValueView::Seq(items) if items.len() == 1 => items[0].clone(),
                ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            let delegated = self.try_hash_storage_delegate_mut(
                &var_name,
                &target,
                "DELETE-KEY",
                std::slice::from_ref(&idx_arg),
            );
            // The QuantHash twin — see `vm_baggy_subclass_delegate.rs`.
            let delegated = match delegated {
                Some(result) => Some(result),
                None => self.try_baggy_storage_delegate_mut(
                    &var_name,
                    &target,
                    "DELETE-KEY",
                    &[idx_arg],
                ),
            };
            if let Some(result) = delegated {
                self.stack.push(result?);
                return Ok(());
            }
        }
        // A user-defined Positional/Associative object (`$q[1]:delete` /
        // `$q<k>:delete`) dispatches the raku subscript protocol
        // (DELETE-POS/DELETE-KEY). Where the opcode does not know the
        // subscript kind, pick by the index's type, falling back to whichever
        // protocol method the class declares.
        // The variable may hold the object through a `:=`-bound cell, or as the
        // `Proxy` an rw accessor / subscript handed back (`my $t := $d<a><b>`,
        // Red's JSON items): the delete addresses what that FETCHes to.
        let held = self
            .place_env_get(place, &var_name)
            .cloned()
            .map(|value| value.deref_container());
        let object_target = match held {
            Some(value) if value.is_proxy_value() => self.auto_fetch_proxy(&value).ok(),
            other => other,
        }
        .map(|value| value.descalarize().clone())
        // A composed aggregate deletes through its roles' `DELETE-KEY` /
        // `DELETE-POS` (#21224).
        .map(|value| Self::aggregate_current_view(&value).unwrap_or(value));
        if let Some(target) = object_target
            && matches!(
                target.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            )
        {
            // A WhateverCode subscript (`$q[*-1]:delete`) is positional by
            // construction: resolve it against the object's `.elems`, as the
            // read path does, so it reaches DELETE-POS with the computed index
            // (POFile's `$po[*-10]:delete` expects DELETE-POS(-8) and its
            // IncorrectIndex). It used to fall to DELETE-KEY with an empty key.
            let idx = if let ValueView::Sub(data) = idx.view() {
                let elems =
                    self.try_compiled_method_or_interpret(target.clone(), "elems", vec![])?;
                let len = match elems.view() {
                    ValueView::Int(n) => n,
                    _ => crate::runtime::value_to_list(&elems).len() as i64,
                };
                self.call_subscript_code(&data, len)
            } else {
                self.resolve_whatever_index_for_target(idx.clone(), Some(&target))
            };
            let (primary, secondary) = match kind {
                SubscriptKind::Positional => ("DELETE-POS", None),
                SubscriptKind::Associative => ("DELETE-KEY", None),
                SubscriptKind::Unknown if matches!(idx.view(), ValueView::Int(_)) => {
                    ("DELETE-POS", Some("DELETE-KEY"))
                }
                SubscriptKind::Unknown => ("DELETE-KEY", Some("DELETE-POS")),
            };
            // A punned role that supplies the protocol itself is a `Mixin`, not an
            // `Instance` (`role R does Associative { method DELETE-KEY($k) {...} }`),
            // and its methods live on the composed roles rather than on a class.
            let declares = |vm: &mut Self, name: &str| match target.view() {
                ValueView::Instance { class_name, .. } => {
                    vm.has_user_method(class_name.as_str(), name)
                }
                _ => vm.types.mixin_role_has_method(&target, name),
            };
            let method = if declares(self, primary) {
                Some(primary)
            } else if let Some(secondary) = secondary
                && declares(self, secondary)
            {
                Some(secondary)
            } else {
                None
            };
            if method.is_none() {
                self.refuse_object_delete(&target, kind)?;
            }
            // An `is Array` instance's elements are its storage's.
            if method.is_none()
                && let Some(mut storage) =
                    self.storage_behind_subscript(&target, true, "DELETE-POS")
            {
                let idx = self.storage_store_index(idx, &target);
                let result = Self::delete_from_storage(&mut storage, idx)?;
                self.stack.push(result);
                return Ok(());
            }
            if let Some(m) = method {
                // A multi-element subscript (`%h<e f>:delete` / `$q[1,2]:delete`)
                // is a SLICE: the protocol method takes ONE key/index, so call it
                // per element and return the list of deleted values. A one-element
                // list unwraps to the bare key (a single scalar result).
                let slice_keys: Option<Vec<Value>> = match idx.view() {
                    ValueView::Array(items, _) if items.len() != 1 => {
                        Some(items.iter().cloned().collect())
                    }
                    ValueView::Seq(items) if items.len() != 1 => {
                        Some(items.iter().cloned().collect())
                    }
                    ValueView::Slip(items) if items.len() != 1 => {
                        Some(items.iter().cloned().collect())
                    }
                    _ => None,
                };
                if let Some(keys) = slice_keys {
                    let mut results = Vec::with_capacity(keys.len());
                    for k in keys {
                        results.push(self.try_compiled_method_or_interpret(
                            target.clone(),
                            m,
                            vec![crate::vm::vm_positional_index_key::protocol_method_key(
                                m, k,
                            )],
                        )?);
                    }
                    self.stack.push(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        crate::value::ArrayKind::List,
                    ));
                    return Ok(());
                }
                let idx_arg = match idx.view() {
                    ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                    ValueView::Seq(items) if items.len() == 1 => items[0].clone(),
                    ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                    _ => idx.clone(),
                };
                let key = crate::vm::vm_positional_index_key::protocol_method_key(m, idx_arg);
                let out = self.try_compiled_method_or_interpret(target, m, vec![key])?;
                self.stack.push(out);
                return Ok(());
            }
        }
        // A plain role mixin around a Hash has no user-defined DELETE-KEY
        // method, but its inner Hash is still the mutable associative value.
        // Reach it directly before the generic container path, which only
        // recognizes an exact Hash and would otherwise return the wrong value
        // without removing the entry.
        if let Some(target) = self.place_env_get(place, &var_name).cloned()
            && let ValueView::Mixin(inner, _) = target.view()
            && matches!(inner.view(), ValueView::Hash(_))
        {
            let idx_arg = match idx.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                ValueView::Seq(items) if items.len() == 1 => items[0].clone(),
                ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                _ => idx.clone(),
            };
            let result = self.hash_delete_key_value(inner.as_ref(), &idx_arg)?;
            self.stack.push(result);
            return Ok(());
        }
        // Fast path for simple hash delete
        let idx = match self.place_env_get(place, &var_name).cloned() {
            Some(target) => {
                let idx = self.coerced_hash_index(&target, idx)?;
                self.validate_object_hash_index(&target, &idx)?;
                idx
            }
            None => idx,
        };
        if let Some(result) = self.try_fast_hash_delete(code, place, &var_name, slot, &idx) {
            self.stack.push(result?);
            return Ok(());
        }
        let declared_type_del = self
            .place_env_get(place, &var_name)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v))
            .and_then(|info| info.declared_type);
        let _target_is_mixhash = declared_type_del.as_deref().is_some_and(|t| t == "MixHash");
        let _target_is_baghash = declared_type_del.as_deref().is_some_and(|t| t == "BagHash");
        let _target_is_sethash = declared_type_del.as_deref().is_some_and(|t| t == "SetHash");
        // Note: Bag/Set immutability checks for :delete are intentionally
        // omitted here because Bag/BagHash and Set/SetHash share the same
        // Value variants and the declared_type metadata is not always
        // available (e.g., in set operator internals). The Mix check below
        // is kept because Mix operations are less commonly used internally.
        // Sync $*HOME when deleting from %*ENV
        if var_name == "%*ENV" {
            // `%*ENV` is never mirrored into the process environment
            // (#11241); only `$*HOME` follows a deleted `%*ENV<HOME>`.
            let deletes_home = match idx.view() {
                ValueView::Array(keys, ..) => keys.iter().any(|k| k.to_string_value() == "HOME"),
                _ => idx.to_string_value() == "HOME",
            };
            if deletes_home {
                self.env_mut().insert("$*HOME".to_string(), Value::NIL);
                self.env_mut().insert("*HOME".to_string(), Value::NIL);
            }
        }
        // Save type metadata before delete (Arc::make_mut may change pointer)
        let saved_meta = self
            .place_env_get(place, &var_name)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v));
        // Save container default (pointer-keyed) before delete so we can
        // re-apply it after `Arc::make_mut` changes the pointer. Only
        // trust this when a name-based `var_default` is also registered
        // for this variable: Arc pointers can be reused across
        // allocations, so a stale pointer-keyed entry from a freed
        // same-named container must not leak into the new container.
        // Prefer the value-carried default (HashData/ArrayData) so `:delete` of
        // an absent key yields the default even when the container arrived via a
        // parameter (whose name does not resolve through the by-name `var_default`).
        let saved_default = self
            .place_env_get(place, &var_name)
            .and_then(|v| self.container_default(v))
            .or_else(|| self.var_default(&var_name).cloned());
        // Resolve WhateverCode indices (e.g. *-1) for array targets
        let idx = if let Some(container) = self.place_env_get(place, &var_name).cloned() {
            self.resolved_slice_index(idx, &container)?
        } else {
            idx
        };
        // A nested single-dim slice delete (`@a[(3, (30, (5,)))]:delete`) returns
        // the deleted values in the index tree's shape and removes every leaf slot.
        if let Some(inner) = Self::nested_index_elements(&idx)
            && inner
                .iter()
                .any(|e| Self::nested_index_elements(e).is_some())
            && matches!(
                self.place_env_get(place, &var_name).map(Value::view),
                Some(ValueView::Array(..))
            )
        {
            return self.exec_nested_slice_delete(code, place, &var_name, slot, &inner);
        }
        // For typed arrays (e.g. `my Int @a`), deleted elements become
        // the type object (e.g. `Int`) instead of `Any`.
        // A container without a by-name constraint (a role attribute reached
        // through a mixin) still carries its element type on the value.
        let declared = loan_env!(self, var_type_constraint(&var_name));
        let hole_type = self
            .declared_element_type(&var_name, declared)
            .or_else(|| {
                saved_meta
                    .as_ref()
                    .map(|m| m.value_type.clone())
                    .filter(|t| !t.is_empty())
            })
            // The hole of a coercion type is its target's type object.
            .map_or_else(
                || "Any".to_string(),
                |t| self.nominal_type_object_name_for_constraint(&t),
            );
        // For object hashes, convert index to WHICH-based key format
        let is_obj_hash_del = loan_env!(self, var_hash_key_constraint(&var_name)).is_some();
        let idx = if is_obj_hash_del
            && !matches!(idx.view(), ValueView::Whatever | ValueView::Array(..))
        {
            // Convert index value to a Str containing the WHICH key
            let which = self.which_key(&idx);
            // Check if the hash uses WHICH keys or encoded keys
            if let Some(ValueView::Hash(map)) =
                self.place_env_get(place, &var_name).map(Value::view)
            {
                if map.contains_key(&which) {
                    Value::str(which)
                } else {
                    let encoded = Value::hash_key_encode(&idx);
                    Value::str(encoded)
                }
            } else {
                Value::str(which)
            }
        } else if is_obj_hash_del && let ValueView::Array(keys, ..) = idx.view() {
            // Resolve user-defined `WHICH` identities before the
            // interpreter-free keying below (`which_identity`).
            for k in keys.iter() {
                self.warm_which_identity(k);
            }
            // Convert array of keys to WHICH format
            let converted: Vec<Value> = keys
                .iter()
                .map(|k| {
                    let which = crate::runtime::utils::value_which_key(k);
                    if let Some(ValueView::Hash(map)) =
                        self.place_env_get(place, &var_name).map(Value::view)
                        && map.contains_key(&which)
                    {
                        Value::str(which)
                    } else {
                        let encoded = Value::hash_key_encode(k);
                        Value::str(encoded)
                    }
                })
                .collect();
            Value::array(converted)
        } else if Self::key_runs_str(&idx)
            && !matches!(
                self.place_env_get(place, &var_name)
                    .map(|v| v.descalarize().view()),
                Some(ValueView::Hash(map)) if map.key_type.is_some()
            )
            && !matches!(
                self.place_env_get(place, &var_name)
                    .map(|v| v.descalarize().view()),
                Some(ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..))
            )
        {
            // A bare type object key coerces to "" (warning / user .Str) before
            // the delete, matching the store/read/exists paths. A quanthash
            // keeps its keys as they are.
            Value::str(self.plain_hash_key(&idx)?)
        } else if let Some(held) = self
            .place_env_get(place, &var_name)
            .map(|v| v.descalarize().clone())
        {
            // A `$` holding an object hash has no key constraint of its own
            // (the constraint belongs to the hash it holds).
            self.object_hash_delete_key(&held, idx)
        } else {
            idx
        };
        let idx = match self.place_env_get(place, &var_name).cloned() {
            Some(held) => self.quanthash_changed_subscript(&held, idx)?,
            None => idx,
        };
        // Save idx for unmark step (idx is consumed by delete_from_container)
        let idx_for_unmark = idx.clone();
        let result = if let Some(container) = self.place_env_get_mut(place, &var_name) {
            // A `Map` refuses every removal, including of a key it does not
            // hold. Unlike the quanthashes below it is not an X::Assignment::RO
            // but a plain X::AdHoc, so it has its own guard.
            if !names_nothing(&idx) {
                crate::runtime::refuse_map_removal(container)?;
                crate::runtime::refuse_quanthash_removal(container)?;
            }
            Self::delete_from_container(container, idx, &hole_type)?
        } else {
            delete_from_missing_container(idx)
        };
        self.finish_array_slot_delete(place, &var_name, &idx_for_unmark);
        // If the deleted value is a hole (Nil or type object like Package("Any")),
        // substitute the container's default value if one was set via `is default(...)`.
        // For a SLICE delete (`%h<a b c>:delete`) the result is a list whose
        // absent-key entries are holes — replace each of them with the default,
        // so `my %h is default(42); %h<a b c>:delete` yields `(1, 2, 42)`.
        let is_hole = |v: &Value| matches!(v.view(), ValueView::Nil | ValueView::Package(_));
        let result = if let Some(def) = &saved_default {
            match result.view() {
                _ if is_hole(&result) => def.clone(),
                ValueView::Array(items, kind) => {
                    let replaced: Vec<Value> = items
                        .iter()
                        .map(|v| if is_hole(v) { def.clone() } else { v.clone() })
                        .collect();
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(replaced)),
                        kind,
                    )
                }
                ValueView::Seq(items) => {
                    let replaced: Vec<Value> = items
                        .iter()
                        .map(|v| if is_hole(v) { def.clone() } else { v.clone() })
                        .collect();
                    Value::seq(replaced)
                }
                ValueView::Slip(items) => {
                    let replaced: Vec<Value> = items
                        .iter()
                        .map(|v| if is_hole(v) { def.clone() } else { v.clone() })
                        .collect();
                    Value::seq(replaced)
                }
                _ => result,
            }
        } else {
            result
        };
        // Re-register type metadata if it was lost due to Arc::make_mut. Hashes
        // embed metadata in `HashData`, so the re-tagged value is written back
        // (no-op Arc for array/instance side-table containers).
        if let Some(info) = saved_meta
            && let Some(container) = self.place_env_get(place, &var_name).cloned()
            && !self.types.has_container_type_metadata(&container)
        {
            let tagged = self.tag_container_metadata(container, info);
            self.place_env_insert(place, &var_name, tagged.clone());
            self.place_write_slot(place, code, slot, &var_name, tagged);
        }
        // Re-register container default if it was lost due to Arc::make_mut.
        // Use the pointer-keyed container_default saved before delete so we
        // don't inherit a leaked default from a same-named variable in an
        // outer scope.
        if let Some(def) = saved_default
            && let Some(container) = self.place_env_get(place, &var_name).cloned()
            && self.container_default(&container).is_none()
        {
            let tagged = self.tag_container_default(container, def);
            self.place_env_insert(place, &var_name, tagged);
        }
        // Sync env value to locals so reads through locals see the
        // updated container after delete (Arc::make_mut may have changed
        // the container pointer).
        if let Some(container) = self.place_env_get(place, &var_name).cloned() {
            self.place_write_slot(place, code, slot, &var_name, container);
        }
        self.stack.push(result);
        Ok(())
    }

    /// Plain `:delete` on a nested single-dim slice (`@a[(3, (30, (5,)))]:delete`):
    /// return the deleted values in the index tree's shape (missing slots read as
    /// the array's hole type) and remove every addressed leaf slot.
    fn exec_nested_slice_delete(
        &mut self,
        code: &CompiledCode,
        place: StorePlace,
        var_name: &str,
        slot: Option<u32>,
        inner: &[Value],
    ) -> Result<(), RuntimeError> {
        let declared = loan_env!(self, var_type_constraint(var_name));
        let hole_type = self
            .declared_element_type(var_name, declared)
            .unwrap_or_else(|| "Any".to_string());
        // Snapshot the pre-delete contents for the returned (value) tree. The
        // whole `ArrayData` is kept so the hole predicate sees the same
        // `initialized` set and element type the live array has. `keep_missing`
        // is true here, so no slot is dropped either way -- but the snapshot
        // must not look like a differently-typed array.
        let data_snap: crate::value::ArrayData =
            match self.place_env_get(place, var_name).map(Value::view) {
                Some(ValueView::Array(items, ..)) => crate::value::ArrayData::clone(&**items),
                _ => crate::value::ArrayData::new(Vec::new()),
            };
        let missing = Value::package(crate::symbol::Symbol::intern(&hole_type));
        // Plain `:delete` returns the values, keeping missing slots (as the hole).
        let result = Value::array(Self::format_positional_slice_level(
            &data_snap,
            crate::runtime::PositionalMissing::Default(&missing),
            inner,
            "v",
            true,
            None,
            Some(&mut Default::default()),
        ));
        // Remove every leaf index through the shared flat-delete machinery.
        let mut leaves = Vec::new();
        Self::collect_slice_leaf_indices(inner, &mut leaves);
        let flat_idx = Value::array(leaves.iter().map(|i| Value::int(*i)).collect::<Vec<_>>());
        if let Some(container) = self.place_env_get_mut(place, var_name) {
            let _ = Self::delete_from_container(container, flat_idx.clone(), &hole_type)?;
        }
        self.finish_array_slot_delete(place, var_name, &flat_idx);
        if let Some(container) = self.place_env_get(place, var_name).cloned() {
            self.place_write_slot(place, code, slot, var_name, container);
        }
        self.stack.push(result);
        Ok(())
    }

    pub(crate) fn exec_delete_index_expr_op(
        &mut self,
        kind: SubscriptKind,
    ) -> Result<(), RuntimeError> {
        if let Some(list) = self.slip_target_as_list(1) {
            return self
                .exec_delete_index_expr_op(kind)
                .map_err(|err| crate::vm::vm_slip_element_store::name_slip_refusal(err, &list));
        }
        self.lazy_index_on_top(
            |vm| vm.stack[vm.stack.len() - 2].clone(),
            kind == SubscriptKind::Associative,
        )?;
        let idx = self.stack.pop().unwrap_or(Value::NIL);
        crate::vm::vm_var_ops::throw_if_failure(&idx)?;
        let mut idx = self.itemized_seq_subscript(idx)?;
        if kind == SubscriptKind::Positional {
            idx = self.converted_subscript(idx)?;
        }
        let mut target = self.stack.pop().unwrap_or(Value::NIL);
        if !takes_junction_keys(&target)
            && let Some((junction, keys)) = eigenstate_keys(&idx, kind)
        {
            let mut removed = Vec::with_capacity(keys.len());
            for key in keys {
                self.stack.push(target.clone());
                self.stack.push(key);
                self.exec_delete_index_expr_op(kind)?;
                removed.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::junction(junction, removed));
            return Ok(());
        }
        if kind == SubscriptKind::Associative
            && let Some(keys) = keys_with_junction(&idx)
        {
            let mut removed = Vec::with_capacity(keys.len());
            for key in keys {
                self.stack.push(target.clone());
                self.stack.push(super::vm_var_index_ops::one_key(&key));
                self.exec_delete_index_expr_op(kind)?;
                removed.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::array(removed));
            return Ok(());
        }
        // A user `postcircumfix` candidate takes `:delete` itself (#14538).
        if kind != SubscriptKind::Unknown
            && let Some(answer) = self.user_postcircumfix_for_exists_delete(
                &target,
                &idx,
                "delete",
                true,
                kind == SubscriptKind::Positional,
            )?
        {
            self.stack.push(answer);
            return Ok(());
        }
        if let Some(err) = super::vm_capture_element_store::capture_delete_error(&target, kind) {
            return Err(err);
        }
        if kind == SubscriptKind::Associative {
            self.refuse_keyless_delete(&target)?;
        } else if kind == SubscriptKind::Positional {
            self.refuse_positional_delete(&target, Some(&idx))?;
        }
        let idx = if kind == SubscriptKind::Positional {
            crate::vm::vm_positional_index_key::positional_store_index(idx)?
        } else if let Some(keys) = range_of_keys(&idx) {
            keys
        } else {
            idx
        };
        if matches!(target.view(), ValueView::Array(..))
            && crate::vm::vm_var_ops::is_type_object_index(&idx)
        {
            return Err(self.type_object_index_error(&idx, Some(&target), None));
        }
        // An object reached through an expression (`$m.num1<k>:delete`,
        // `make()<k>:delete`) that declares the subscript protocol itself.
        if let Some(answer) = self.delete_through_subscript_protocol(&target, &idx, kind)? {
            self.stack.push(answer);
            return Ok(());
        }
        self.refuse_object_delete(&target, kind)?;
        // An `is Array` / `is Hash` instance (`$b.items[*-1]:delete`): its
        // elements are its storage's.
        let positional = kind == SubscriptKind::Positional;
        let idx = if positional {
            self.storage_store_index(idx, &target)
        } else {
            idx
        };
        let protocol = if positional {
            "DELETE-POS"
        } else {
            "DELETE-KEY"
        };
        if kind != SubscriptKind::Unknown
            && let Some(mut storage) = self.storage_behind_subscript(&target, positional, protocol)
        {
            let result = Self::delete_from_storage(&mut storage, idx)?;
            self.stack.push(result);
            return Ok(());
        }
        // A `Map` held in a `$` (`Map.new(...)`) refuses here just as `my %h is
        // Map` does in the named op.
        if !names_nothing(&idx) {
            crate::runtime::refuse_map_removal(&target)?;
            crate::runtime::refuse_quanthash_removal(&target)?;
        }
        let idx = Self::range_as_keys(&target, idx);
        let idx = self.coerced_hash_index(&target, idx)?;
        self.validate_object_hash_index(&target, &idx)?;
        let idx = self.object_hash_delete_key(&target, idx);
        let idx = self.quanthash_changed_subscript(&target, idx)?;
        let result = Self::delete_from_container(&mut target, idx, "Any")?;
        self.stack.push(result);
        Ok(())
    }

    /// Delete from an `is Array` / `is Hash` instance's storage; an Array is
    /// shortened past the last element left, as a plain one is.
    // Cost: O(k + t), k = indices, t = trailing holes trimmed.
    pub(crate) fn delete_from_storage(
        storage: &mut Value,
        idx: Value,
    ) -> Result<Value, RuntimeError> {
        let indices: Vec<usize> = crate::vm::vm_storage_backed_instance::slice_keys(&idx)
            .unwrap_or_else(|| vec![idx.clone()])
            .iter()
            .filter_map(|i| usize::try_from(crate::runtime::utils::to_int(i)).ok())
            .collect();
        let result = Self::delete_from_container(storage, idx, "Any")?;
        storage.with_array_mut(|items, _| {
            let array = crate::value::gc_data_mut(items);
            let elems = array.items().len();
            let initialized = array
                .initialized
                .get_or_insert_with(|| (0..elems).collect());
            for i in &indices {
                initialized.remove(i);
            }
            array.trim_trailing_holes();
        });
        Ok(result)
    }

    pub(crate) fn delete_from_container(
        container: &mut Value,
        idx: Value,
        hole_type: &str,
    ) -> Result<Value, RuntimeError> {
        if names_nothing(&idx) {
            return Ok(Value::array(Vec::new()));
        }
        if matches!(container.view(), ValueView::Array(_, kind) if kind.is_immutable_list()) {
            return Err(RuntimeError::new("Can not remove elements from a List"));
        }
        // Container identity (§3): delete through the shared backing node so
        // every by-value holder of the same container observes the removal.
        if let Some(removed) = container.with_hash_mut(|hash| match idx.view() {
            ValueView::Whatever => {
                let h = crate::value::gc_data_mut(hash);
                let removed: Vec<Value> = h.values().map(Value::deref_container).collect();
                h.clear();
                Value::array(removed)
            }
            ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {
                let h = crate::value::gc_data_mut(hash);
                let removed: Vec<Value> = h.values().map(Value::deref_container).collect();
                h.clear();
                Value::array(removed)
            }
            ValueView::Array(keys, ..) => {
                let h = crate::value::gc_data_mut(hash);
                let removed = keys
                    .iter()
                    .map(|key| {
                        // An absent key deletes to the hole type object
                        // (`Any`, or the value type of a typed hash), not Nil.
                        h.remove(&key.to_string_value())
                            .unwrap_or_else(|| {
                                Value::package(crate::symbol::Symbol::intern(hole_type))
                            })
                            .into_deref()
                    })
                    .collect();
                Value::array(removed)
            }
            _ => crate::value::gc_data_mut(hash)
                .remove(&idx.to_string_value())
                .unwrap_or_else(|| Value::package(crate::symbol::Symbol::intern(hole_type)))
                .into_deref(),
        }) {
            return Ok(removed);
        }
        if let ValueView::Package(type_name) = container.view()
            && (type_name == crate::sym!("Hash") || type_name == crate::sym!("Hash:U"))
        {
            // `:delete` on the Hash TYPE OBJECT (`Hash<z>:delete`) yields Nil
            // (raku: S32-hash/delete.t) — there is no container whose hole
            // default could apply, unlike an absent key of a real hash.
            return Ok(match idx.view() {
                ValueView::Array(keys, ..) => Value::array(vec![Value::NIL; keys.len()]),
                _ => Value::NIL,
            });
        }
        if matches!(container.view(), ValueView::Array(..)) {
            return delete_from_array(container, idx, hole_type);
        }
        // QuantHash stores are `.WHICH`-keyed; drop the recorded element
        // object together with the entry.
        let qh_remove_set = |set: &mut crate::value::SetData, key: &Value| -> bool {
            let (k, _) = crate::runtime::utils::quanthash_elem_entry(key);
            let removed = set.elements.remove(&k);
            if let Some(ok) = set.original_keys.as_mut() {
                ok.remove(&k);
            }
            removed
        };
        if let Some(removed) = container.with_set_mut(|set, _| match idx.view() {
            ValueView::Whatever => {
                let s = crate::value::gc_data_mut(set);
                s.original_keys = None;
                let removed = s.elements.drain().map(|_| Value::TRUE).collect();
                Value::array(removed)
            }
            ValueView::Array(keys, ..) => {
                let s = crate::value::gc_data_mut(set);
                let removed = keys
                    .iter()
                    .map(|key| Value::truth(qh_remove_set(s, key)))
                    .collect();
                Value::array(removed)
            }
            _ => Value::truth(qh_remove_set(crate::value::gc_data_mut(set), &idx)),
        }) {
            return Ok(removed);
        }
        let qh_remove_bag =
            |bag: &mut crate::value::BagData, key: &Value| -> Option<num_bigint::BigInt> {
                let (k, _) = crate::runtime::utils::quanthash_elem_entry(key);
                let removed = bag.counts.remove(&k);
                if let Some(ok) = bag.original_keys.as_mut() {
                    ok.remove(&k);
                }
                removed
            };
        if let Some(removed) = container.with_bag_mut(|bag, _| match idx.view() {
            ValueView::Whatever => {
                let b = crate::value::gc_data_mut(bag);
                b.original_keys = None;
                let removed = b.counts.drain().map(|(_, n)| Value::from_bigint(n));
                Value::array(removed.collect())
            }
            ValueView::Array(keys, ..) => {
                let b = crate::value::gc_data_mut(bag);
                let removed = keys
                    .iter()
                    .map(|key| Value::from_bigint(qh_remove_bag(b, key).unwrap_or_default()))
                    .collect();
                Value::array(removed)
            }
            _ => Value::from_bigint(
                qh_remove_bag(crate::value::gc_data_mut(bag), &idx).unwrap_or_default(),
            ),
        }) {
            return Ok(removed);
        }
        let qh_remove_mix =
            |mix: &mut crate::value::MixData, key: &Value| -> Option<crate::value::MixWeight> {
                let (k, _) = crate::runtime::utils::quanthash_elem_entry(key);
                let removed = mix.weights.remove(&k);
                if let Some(ok) = mix.original_keys.as_mut() {
                    ok.remove(&k);
                }
                removed
            };
        if let Some(removed) = container.with_mix_mut(|mix, _| match idx.view() {
            ValueView::Whatever => {
                let m = crate::value::gc_data_mut(mix);
                m.original_keys = None;
                let removed = m.weights.drain().map(|(_, w)| w.to_value()).collect();
                Value::array(removed)
            }
            ValueView::Array(keys, ..) => {
                let m = crate::value::gc_data_mut(mix);
                let removed = keys
                    .iter()
                    .map(|key| qh_remove_mix(m, key).unwrap_or_default().to_value())
                    .collect();
                Value::array(removed)
            }
            _ => qh_remove_mix(crate::value::gc_data_mut(mix), &idx)
                .unwrap_or_default()
                .to_value(),
        }) {
            return Ok(removed);
        }
        if has_unremovable_elements(container) {
            return Err(RuntimeError::new(format!(
                "Can not remove elements from a {}",
                crate::runtime::value_type_name(container)
            )));
        }
        Ok(match idx.view() {
            ValueView::Array(keys, ..) => Value::array(vec![Value::NIL; keys.len()]),
            _ => Value::NIL,
        })
    }
}

/// The keys a `{2..5}` subscript names. An endless range has no such list.
// Cost: O(k), k = keys of the range.
fn range_of_keys(idx: &Value) -> Option<Value> {
    if !idx.is_range() || crate::builtins::methods_0arg::is_infinite_range(idx) {
        return None;
    }
    Some(Value::array_with_kind(
        Value::array_arc(crate::runtime::utils::value_to_list(idx)),
        crate::value::ArrayKind::List,
    ))
}

/// The keys that a `:delete` under the Junction `idx` threads over, and its
/// kind; `None` when it is no Junction. Between braces a list or a range in it
/// is one key.
// Cost: O(j), j = eigenstates.
pub(crate) fn eigenstate_keys(
    idx: &Value,
    kind: SubscriptKind,
) -> Option<(JunctionKind, Vec<Value>)> {
    let ValueView::Junction {
        kind: junction,
        values,
    } = idx.view()
    else {
        return None;
    };
    let key = |value: &Value| match kind {
        SubscriptKind::Associative => super::vm_var_index_ops::one_key(value),
        _ => value.clone(),
    };
    Some((junction, values.iter().map(key).collect()))
}

/// The keys of the slice `idx` when one of them is a Junction, which a
/// `:delete` then takes one by one.
// Cost: O(k), k = keys.
fn keys_with_junction(idx: &Value) -> Option<Vec<Value>> {
    match idx.view() {
        ValueView::Array(keys, kind)
            if !kind.is_itemized() && keys.iter().any(Value::is_junction_value) =>
        {
            Some(keys.to_vec())
        }
        _ => None,
    }
}

/// Whether `target` is an object hash whose key may be a Junction itself.
// Cost: O(1).
pub(crate) fn takes_junction_keys(target: &Value) -> bool {
    let target = target.deref_container();
    let target = target.descalarize();
    matches!(target.view(), ValueView::Hash(hash)
        if hash.key_type.as_deref().is_some_and(|key| matches!(key, "Mu" | "Junction")))
}

/// Whether the subscript `idx` is the empty list, which names no element.
// Cost: O(1).
pub(super) fn names_nothing(idx: &Value) -> bool {
    matches!(idx.view(), ValueView::Array(keys, kind) if !kind.is_itemized() && keys.is_empty())
}

/// Empty the slots `leaves` of the array `container`, for a `:delete` whose
/// subscript is not on an `@` variable. The array's storage is shared, so its
/// owner sees the change. Dies for a value whose elements cannot be removed.
// Cost: O(k + n), k = `leaves`, n = array length (the first delete
// materializes the `initialized` set; the trim walks the tail).
pub(crate) fn delete_unnamed_array_slots(
    container: &Value,
    leaves: &[i64],
) -> Result<(), RuntimeError> {
    let mut container = container.deref_container().descalarize().clone();
    let is_list = matches!(container.view(), ValueView::Array(_, kind) if !kind.is_real_array());
    if is_list || has_unremovable_elements(&container) {
        return Err(RuntimeError::new(format!(
            "Can not remove elements from a {}",
            crate::runtime::value_type_name(&container)
        )));
    }
    container
        .with_array_mut(|items, kind| {
            // Container identity (§3): write through the shared node.
            let data = crate::value::gc_data_mut(items);
            let elem_type = data.value_type.as_deref().unwrap_or("Any").to_string();
            if crate::runtime::native_types::is_native_array_element_type(&elem_type) {
                return Err(native_array_delete_error(&elem_type));
            }
            let nominal = crate::type_smiley::split_coercion(&elem_type)
                .map_or(elem_type.as_str(), |(target, _)| target);
            let hole = Value::package(crate::symbol::Symbol::intern(nominal));
            let len = data.len();
            for i in leaves.iter().filter_map(|i| usize::try_from(*i).ok()) {
                if i < len {
                    data.replace_elem_raw(i, hole.clone());
                    data.initialized
                        .get_or_insert_with(|| (0..len).collect())
                        .remove(&i);
                }
            }
            // A shaped array is fixed-size: a delete never shortens it.
            if !kind.is_shaped() {
                data.trim_trailing_holes();
            }
            Ok(())
        })
        .unwrap_or(Ok(()))
}

/// The `X::Delete` for a `:delete` on an array of the native type `elem`,
/// which has no empty slots.
// Cost: O(1).
fn native_array_delete_error(elem: &str) -> RuntimeError {
    RuntimeError::typed(
        "X::Delete",
        [(
            "message".to_string(),
            Value::str(format!(
                "Cannot delete from a native {} array",
                crate::runtime::native_types::native_family_name(elem)
            )),
        )]
        .into_iter()
        .collect(),
    )
}

/// The refusal of a `:delete` of the native array `array` through a subscript,
/// which names the element type when it is `one` element of a list; `None` for
/// any other value.
// Cost: O(d), d = dimensions.
pub(crate) fn native_delete_refusal(array: &Value, one: bool) -> Option<RuntimeError> {
    let ValueView::Array(items, _) = array.view() else {
        return None;
    };
    let elem = items
        .value_type
        .as_deref()
        .filter(|ty| crate::runtime::native_types::is_native_array_element_type(ty))?;
    let rows = crate::runtime::utils::shaped_array_shape(array).is_some_and(|s| s.len() > 1);
    if one && !rows {
        return Some(native_array_delete_error(elem));
    }
    super::vm_shaped_bounds::slot_refusal(array, false, 1)
}

/// The refusal of a `:delete` from a list whose elements cannot be removed.
// Cost: O(1).
pub(crate) fn refuse_list_removal(container: &Value) -> Result<(), RuntimeError> {
    let container = container.descalarize();
    let is_list = matches!(
        container.view(),
        ValueView::Slip(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_)
    ) || matches!(container.view(), ValueView::Array(_, kind) if kind.is_immutable_list());
    if is_list || has_unremovable_elements(container) {
        return Err(RuntimeError::new(format!(
            "Can not remove elements from a {}",
            crate::runtime::value_type_name(container)
        )));
    }
    Ok(())
}

/// Whether `container` is a defined value with elements that `:delete` cannot
/// take out: a Range, a Seq, a Capture, or a lone Str or number.
// Cost: O(1).
fn has_unremovable_elements(container: &Value) -> bool {
    matches!(
        container.descalarize().view(),
        ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::Seq(_)
            | ValueView::LazyList(_)
            | ValueView::Capture { .. }
            | ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
    )
}

/// Delete element(s) from an array container.
/// When idx is a single value, delete that one element.
/// When idx is an Array, delete each element (slice delete).
/// When idx is a Range, expand to indices and delete each.
/// Delete element(s) from an array container.
/// When idx is a single value, delete that one element.
/// When idx is an Array, delete each element (slice delete).
/// When idx is a Range, expand to indices and delete each.
fn delete_from_array(
    container: &mut Value,
    idx: Value,
    hole_type: &str,
) -> Result<Value, RuntimeError> {
    match idx.view() {
        ValueView::Whatever => {
            // `@a[*]:delete` — delete all elements, returning the
            // previous contents of the array.
            let len = match container.view() {
                ValueView::Array(items, ..) => items.len(),
                _ => 0,
            };
            let indices: Vec<Value> = (0..len as i64).map(Value::int).collect();
            let mut results = Vec::with_capacity(indices.len());
            for i in indices {
                let r = crate::vm::vm_var_multidim_helpers::delete_array_multidim(
                    container,
                    std::slice::from_ref(&i),
                    hole_type,
                )
                .unwrap_or_else(|_| Value::package(crate::symbol::Symbol::intern(hole_type)));
                results.push(r);
            }
            Ok(Value::array(results))
        }
        ValueView::Array(indices, ..) => {
            let indices_vec: Vec<Value> = indices.to_vec();
            let mut results = Vec::with_capacity(indices_vec.len());
            for i in indices_vec {
                let r = crate::vm::vm_var_multidim_helpers::delete_array_multidim(
                    container,
                    std::slice::from_ref(&i),
                    hole_type,
                )
                .unwrap_or_else(|_| Value::package(crate::symbol::Symbol::intern(hole_type)));
                results.push(r);
            }
            Ok(Value::array(results))
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            let expanded = crate::runtime::utils::value_to_list(&idx);
            let mut results = Vec::with_capacity(expanded.len());
            for i in expanded {
                let r = crate::vm::vm_var_multidim_helpers::delete_array_multidim(
                    container,
                    std::slice::from_ref(&i),
                    hole_type,
                )
                .unwrap_or_else(|_| Value::package(crate::symbol::Symbol::intern(hole_type)));
                results.push(r);
            }
            Ok(Value::array(results))
        }
        ValueView::Int(at) if at < 0 => Ok(RuntimeError::out_of_range_failure(
            "Effective index",
            Value::int(at),
            "0..^Inf",
        )),
        _ => {
            let r = crate::vm::vm_var_multidim_helpers::delete_array_multidim(
                container,
                std::slice::from_ref(&idx),
                hole_type,
            )?;
            Ok(r)
        }
    }
}

fn delete_from_missing_container(idx: Value) -> Value {
    // Deleting from a container that was never vivified: every addressed
    // slot is absent, so each deletes to the Any hole (matching raku's
    // `my %j; (%j<x>:delete).raku` → `Any`), not Nil.
    let missing = Value::package(crate::symbol::wk::any());
    match idx.view() {
        ValueView::Array(keys, ..) => Value::array(vec![missing; keys.len()]),
        _ => missing,
    }
}

pub(super) fn mix_weight_as_value(weight: crate::value::MixWeight) -> Value {
    crate::value::mix_weight_to_value(weight)
}
