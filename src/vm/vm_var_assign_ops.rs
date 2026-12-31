use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::container_lock::ContainerStructGuard;

/// The tag of the `Pair` [`crate::vm::vm_var_assign_ops::bind_index_marker`] builds. Only the
/// marker helpers below may name it.
pub(super) const BIND_INDEX_MARKER: &str = "__mutsu_bind_index_value";

/// What a shaped array is filled from when `value` is assigned to it: one
/// list, range or hash gives its elements even out of a `$` variable
/// (`my $l = (1, 2); my @a[2]; @a = $l`), where a plain array takes it as one
/// element.
// Cost: O(1).
pub(crate) fn shaped_store_source(value: Value) -> Result<Value, RuntimeError> {
    let value = value.deitemize_for_sigil_bind();
    if matches!(value.view(), ValueView::Slip(items) if items.is_empty()) {
        return Err(RuntimeError::new(
            "Cannot Empty a shaped array as its size is fixed",
        ));
    }
    let bare = match value.view() {
        ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemSeq => {
            Some(body.as_bare_seq_view())
        }
        _ => None,
    };
    Ok(bare.map_or(value, Value::seq_body))
}

impl Interpreter {
    /// Return the default fill value for a native type constraint.
    /// For `int`/`uint` variants returns `Value::int(0)`,
    /// for `num` variants returns `Value::num(0.0)`,
    /// for `str` returns `Value::str("")`,
    /// otherwise returns `Value::package("Any")`.
    pub(crate) fn native_fill_for_constraint(constraint: Option<&str>) -> Value {
        match constraint {
            Some(
                "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16"
                | "uint32" | "uint64" | "byte" | "atomicint",
            ) => Value::int(0),
            Some("num" | "num32" | "num64") => Value::num(0.0),
            Some("str") => Value::str(String::new()),
            // A boxed typed array (e.g. `my Int @a`) fills empty slots with the
            // element type's type object, so holes gist as `(Int)` and roundtrip
            // through `.raku`. Strip any smiley/coercion suffix first.
            Some(c) => {
                let base = crate::type_smiley::split_coercion(c)
                    .map_or(c, |(b, _)| b)
                    .trim_end_matches(":D")
                    .trim_end_matches(":U");
                if base.is_empty() || base == "Any" || base == "Mu" || base.contains('[') {
                    Value::package(crate::symbol::wk::any())
                } else {
                    Value::package(Symbol::intern(base))
                }
            }
            None => Value::package(crate::symbol::wk::any()),
        }
    }

    /// Auto-vivify `items` to at least `new_len` elements, filling new slots
    /// with `fill`. Uses fallible reservation (`try_reserve`) so an absurd
    /// index (e.g. `@a[9999999999999] = 1`) yields a catchable `X::` instead of
    /// an uncatchable `handle_alloc_error` abort that `try {}` cannot recover
    /// from. (raku aborts with a MoarVM panic on the same input.)
    ///
    /// **This guard is only as good as the allocator's answer, which is a
    /// property of the host, not of mutsu.** `try_reserve` reports failure only
    /// when the kernel actually refuses the mapping, i.e. when the request
    /// exceeds the ~128 TiB user address space, or when `vm.overcommit_memory`
    /// is `0`/`2` and the heuristic rejects it. Under `vm.overcommit_memory=1`
    /// (common in containers) a 80 TiB reservation *succeeds* and the `resize`
    /// below then faults in pages until the machine dies. Nothing here bounds
    /// the request itself, so do not write a test that asserts the catchable
    /// error: its verdict would be owned by `/proc/sys/vm/overcommit_memory`.
    /// Bounding the request needs a deterministic cap decided up front (raku
    /// does exactly that for string repeat: max 4294967295 graphemes); until
    /// that exists this stays a best-effort mitigation.
    ///
    /// `pub(crate)` so other fallible allocation sites (e.g. shaped-array
    /// construction in `make_shaped_array_seeded`) can reuse the same guard.
    pub(crate) fn autoviv_resize(
        items: &mut Vec<Value>,
        new_len: usize,
        fill: Value,
    ) -> Result<(), RuntimeError> {
        if new_len > items.len() {
            items
                .try_reserve(new_len - items.len())
                .map_err(|_| autoviv_alloc_error(new_len))?;
            items.resize(new_len, fill);
        }
        Ok(())
    }

    /// [`Self::autoviv_resize`] on an array node: grow it with `fill` hole
    /// markers through its named raw writer (ADR-19506), so no caller needs
    /// the node's element vector.
    // Cost: O(new_len - e), e = elements.
    pub(crate) fn autoviv_grow(
        items: &mut crate::value::ArrayData,
        new_len: usize,
        fill: Value,
    ) -> Result<(), RuntimeError> {
        items
            .try_grow_with(new_len, fill)
            .map_err(|_| autoviv_alloc_error(new_len))
    }

    /// A whole-array assignment to a fixed-dimension array that
    /// `current` holds, from a place with no local slot (a store from a nested
    /// routine or closure reaches the variable by name): the list refills the
    /// shape (padding with the element default, dying on overflow) instead of
    /// replacing the array by a plain one (a multi-dimensional one takes the
    /// rows as its declaration does). `None` when `current` is not such an
    /// array, or the assigned value carries a shape of its own.
    // Cost: O(n), n = elements of the shape.
    pub(crate) fn refill_shaped_array(
        &mut self,
        current: &Value,
        assigned: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // A jagged array (#19282) keeps its shape as a shaped one does.
        if let Some(shape) = current.with_deref(crate::value::shaped_array::jagged_array_shape)
            && crate::value::shaped_array::jagged_array_shape(assigned).is_none()
        {
            let current = current.deref_container();
            return self
                .refill_jagged_array(&current, &shape, assigned.clone())
                .map(Some);
        }
        if let Some(copied) = self.assign_from_shaped(Some(current), assigned)? {
            return Ok(Some(copied));
        }
        let Some(shape) = current.with_deref(crate::runtime::utils::shaped_array_shape) else {
            return Ok(None);
        };
        let assigned = &shaped_store_source(assigned.clone())?;
        let has_own_shape = crate::runtime::utils::shaped_array_shape(assigned).is_some()
            || matches!(
                assigned.view(),
                ValueView::Array(
                    _,
                    crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped
                )
            );
        if has_own_shape {
            return Ok(None);
        }
        if shape.len() > 1 {
            // The rows are taken elementwise, with the declaration's own checks.
            let dims = Value::array(shape.iter().map(|&d| Value::int(d as i64)).collect());
            let filled = self.try_native_array_construct(
                crate::sym!("Array"),
                "Array",
                &None,
                &[
                    Value::pair("shape".to_string(), dims),
                    Value::pair("data".to_string(), assigned.clone()),
                ],
            )?;
            let current = current.deref_container();
            return Ok(Some(match self.types.container_type_metadata(&current) {
                Some(info) => self.tag_container_metadata(filled, info),
                None => filled,
            }));
        }
        let current = current.deref_container();
        self.reify_unread_lists(assigned)?;
        let mut items = shaped_source_items(assigned);
        if let Some(info) = self.types.container_type_metadata(&current) {
            for item in &mut items {
                let held = self
                    .types
                    .native_value_in_object(&info.value_type, &item.deref_container());
                if let Some(held) = held {
                    *item = held;
                    continue;
                }
                if !item.is_nil() && !self.declared_type_accepts(&info.value_type, item)? {
                    if let Some(refusal) = self.native_element_refusal(&info.value_type, item, None)
                    {
                        return Err(refusal);
                    }
                    return Err(self.typecheck_assignment_failure(&info.value_type, item, None));
                }
            }
            items = self.coerced_elements(&info.value_type, items)?;
            if crate::runtime::native_types::is_native_array_element_type(&info.value_type) {
                items = items
                    .into_iter()
                    .map(|item| Self::wrap_native_int_by_constraint(&info.value_type, item))
                    .collect::<Result<_, _>>()?;
            }
        }
        let item_count = items.len();
        let mut shaped_items = shaped_assign_items(items, shape[0])?;
        if item_count < shape[0] {
            let default = self.typed_container_default(&current);
            Self::autoviv_resize(&mut shaped_items, shape[0], default)?;
        }
        let mut out = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(shaped_items)),
            crate::value::ArrayKind::Shaped,
        );
        crate::runtime::utils::mark_shaped_array(&out, Some(&shape));
        if let Some(info) = self.types.container_type_metadata(&current) {
            out = self.tag_container_metadata(out, info);
        }
        Ok(Some(self.decay_nil_container_elements(out)))
    }

    /// Element-assign into a punned role object (`$obj{k} = v` / `$obj[i] = v`)
    /// by mutating the container attribute its role delegates the subscript to.
    ///
    /// The Mixin-owned role cell is the store of record for role attributes
    /// (every sigil is seeded into it), so the mutated container is written
    /// there: that is what the delegation forwarder reads, and it reaches every
    /// alias — including an object held in an attribute or a collection element,
    /// which the caller-side env writeback never could.
    ///
    /// Returns the same `Mixin` when the assignment applied, preserving aliases;
    /// returns `None` when `target` is not a role mixin or no delegated container
    /// accepted the index.
    pub(crate) fn assign_role_mixin_element(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        range_slice: &Option<(Vec<usize>, Vec<Value>)>,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return Ok(None);
        };
        let (inner, mixins) = (inner.clone(), mixins.clone());
        let mut updated_mixins = (*mixins).clone();
        // A role mixed directly onto an Array keeps the Array as the Mixin's
        // inner value.  Indexed stores must mutate that backing Array in place;
        // treating it as an ordinary named variable would instead fall through
        // to a fresh Hash and lose both the role and the array contents.  Use
        // the same small container-slot helper as delegated role attributes,
        // then copy its rebuilt backing node into the original node so aliases
        // of the Mixin continue to observe the write.
        if let ValueView::Array(old_gc, kind) = inner.view() {
            let mut updated = Value::array_with_kind(old_gc.clone(), kind);
            if assign_mixin_container_slot(&mut updated, idx, val, range_slice)? {
                if let ValueView::Array(new_gc, _) = updated.view()
                    && !crate::gc::Gc::ptr_eq(&old_gc, &new_gc)
                {
                    array_inplace_reassign(&old_gc, &new_gc, kind);
                }
                return Ok(Some(target.clone()));
            }
        }
        // A role mixed into a Hash keeps the Hash as the Mixin's inner value.
        // Handle ordinary associative stores before the role-attribute
        // delegation below: the generic variable-assignment path only knows
        // how to mutate an exact Hash, so without this arm it replaces the
        // whole Mixin with a new one-entry Hash and silently drops every
        // existing entry.
        if range_slice.is_none()
            && !matches!(
                idx.view(),
                ValueView::Array(..)
                    | ValueView::Seq(_)
                    | ValueView::HyperSeq(_)
                    | ValueView::RaceSeq(_)
                    | ValueView::Slip(_)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Whatever
                    | ValueView::Junction { .. }
            )
            && let ValueView::Hash(hash) = inner.view()
        {
            // A role mixed onto the Hash that overrides `ASSIGN-KEY` (the
            // standard idiom for an LRU cache, a restricted-key hash, a
            // validating hash, ...) must run that override on `%h<k> = v`,
            // not have the subscript write straight into the backing
            // storage and skip it entirely. `nextsame`/`callsame` inside the
            // override reaches the real Hash via
            // `native_mixin_base_next_candidate`.
            if self.types.mixin_role_has_method(target, "ASSIGN-KEY") {
                let key = if hash.key_type.is_some() {
                    idx.clone()
                } else if Self::key_runs_str(idx) {
                    Value::str(self.plain_hash_key(idx)?)
                } else {
                    idx.clone()
                };
                self.try_compiled_method_or_interpret(
                    target.clone(),
                    "ASSIGN-KEY",
                    vec![key, Self::itemize_value(val.clone())],
                )?;
                return Ok(Some(target.clone()));
            }
            let object_hash = hash.key_type.is_some();
            let key = if object_hash {
                crate::runtime::utils::value_which_key(idx)
            } else if Self::key_runs_str(idx) {
                self.plain_hash_key(idx)?
            } else {
                idx.to_string_value()
            };
            // A `:=` of a literal (`%h<k> := 42`) arrives as a read-only cell,
            // which the entry keeps (rakudo refuses a later `%h<k> = v` on it);
            // a plain store into an entry that was bound that way is refused.
            if let ValueView::ContainerRef(cell) = val.view() {
                if cell.is_readonly() {
                    if object_hash {
                        crate::vm::vm_var_assign_index_named::note_object_key(&hash, &key, idx);
                    }
                    inner.hash_assign_at(&key, val.clone());
                    return Ok(Some(target.clone()));
                }
            } else {
                Self::check_assign_key_writable(&hash, &key)?;
            }
            if object_hash {
                crate::vm::vm_var_assign_index_named::note_object_key(&hash, &key, idx);
            }
            inner.hash_assign_at(&key, Self::itemize_value(val.clone()));
            return Ok(Some(target.clone()));
        }
        // Refresh each marker from the live role cell before mutating, so an
        // element write made directly inside a role method (`%!h<k> = 1`) is
        // not overwritten by a stale construction seed.
        let role_attribute_values: Vec<(String, Value)> = updated_mixins
            .iter()
            .filter_map(|(key, _)| {
                key.strip_prefix("__mutsu_attr__").and_then(|bare| {
                    updated_mixins
                        .role_attribute_by_name(bare)
                        .map(|v| (bare.to_string(), v))
                })
            })
            .collect();
        for (key, attr_value) in updated_mixins.iter_mut() {
            if let Some(bare) = key.strip_prefix("__mutsu_attr__")
                && let Some((_, cur)) = role_attribute_values.iter().find(|(name, _)| name == bare)
            {
                *attr_value = cur.clone();
            }
        }
        // A role can delegate ASSIGN-KEY to a user-defined container subclass,
        // not just to a plain Hash.  EERPG::Inventory's `commodities` attribute
        // is an AccountableBagHash; treating that instance as an opaque role
        // attribute here let `%inventory{$commodity} = $weight` fall through
        // and bypass Accountable's negative-weight check.  Dispatch the
        // delegated method on the live attribute value so its native
        // `nextsame` candidate still mutates the shared backing store.
        if range_slice.is_none()
            && let Some(attr_key) = self
                .types
                .delegated_mixin_attr_key(&updated_mixins, "ASSIGN-KEY")
            && let Some(attr_value) = updated_mixins.get(&attr_key)
            && matches!(
                attr_value.deref_container().view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            )
        {
            self.try_compiled_method_or_interpret(
                attr_value.deref_container(),
                "ASSIGN-KEY",
                vec![idx.clone(), Self::itemize_value(val.clone())],
            )?;
            return Ok(Some(target.clone()));
        }
        // Which delegation applies is decided by the *delegate container*, not by
        // the index's Rust type: an object-hash key (`$conv{Str} = ...`) is a
        // `Package`, and testing `idx` for `Str` sent it down the ASSIGN-POS
        // branch and then out of this path entirely, replacing the role object
        // with a plain Hash. `handles <AT-KEY>` alone is also enough to make the
        // subscript assignable — raku's `AT-KEY` yields the delegate hash's own rw
        // container — and `DBDish::TypeConverter` delegates exactly
        // `<AT-KEY EXISTS-KEY>` and relies on that.
        let hash_delegate = |me: &Self, name: &str| {
            me.types
                .delegated_mixin_attr_key(&updated_mixins, name)
                .filter(|k| {
                    matches!(
                        updated_mixins.get(k).map(Value::view),
                        Some(ValueView::Hash(_))
                    )
                })
        };
        let delegated_attr_key =
            match hash_delegate(self, "ASSIGN-KEY").or_else(|| hash_delegate(self, "AT-KEY")) {
                Some(k) => Some(k),
                None if matches!(idx.view(), ValueView::Str(_)) => self
                    .types
                    .delegated_mixin_attr_key(&updated_mixins, "ASSIGN-KEY")
                    .or_else(|| {
                        self.types
                            .delegated_mixin_attr_key(&updated_mixins, "AT-KEY")
                    }),
                None => self
                    .types
                    .delegated_mixin_attr_key(&updated_mixins, "ASSIGN-POS")
                    .or_else(|| {
                        self.types
                            .delegated_mixin_attr_key(&updated_mixins, "AT-POS")
                    }),
            };
        let mut assigned_key: Option<String> = None;
        if let Some(attr_key) = delegated_attr_key {
            // The delegate hash owns the keying rule: an object hash is
            // `.WHICH`-keyed, a plain hash stringifies (a bare type object with
            // Rakudo's string-context warning).
            let delegate_key = match updated_mixins.get(&attr_key).map(Value::view) {
                Some(ValueView::Hash(hd)) if hd.key_type.is_some() => {
                    Some(Value::str(crate::runtime::utils::value_which_key(idx)))
                }
                Some(ValueView::Hash(_)) if !matches!(idx.view(), ValueView::Str(_)) => {
                    Some(Value::str(self.plain_hash_key(idx)?))
                }
                _ => None,
            };
            let effective_idx = delegate_key.as_ref().unwrap_or(idx);
            if let Some(attr_value) = updated_mixins.get_mut(&attr_key)
                && assign_mixin_container_slot(attr_value, effective_idx, val, range_slice)?
            {
                // An object-hash delegate also records the original key object, so
                // `.keys` answers the type object rather than its `.WHICH` string.
                if let Some(dk) = &delegate_key
                    && let Some(attr_value) = updated_mixins.get_mut(&attr_key)
                    && matches!(attr_value.view(), ValueView::Hash(hd) if hd.key_type.is_some())
                {
                    attr_value.with_hash_mut(|arc| {
                        crate::gc::Gc::make_mut(arc)
                            .original_keys
                            .get_or_insert_with(Default::default)
                            .insert(dk.to_string_value(), idx.clone());
                    });
                }
                assigned_key = Some(attr_key);
            }
        }
        if assigned_key.is_none() {
            for (key, attr_value) in updated_mixins.iter_mut() {
                if !key.starts_with("__mutsu_attr__") {
                    continue;
                }
                if assign_mixin_container_slot(attr_value, idx, val, range_slice)? {
                    assigned_key = Some(key.clone());
                    break;
                }
            }
        }
        let Some(assigned_key) = assigned_key else {
            return Ok(None);
        };
        if let Some(bare) = assigned_key.strip_prefix("__mutsu_attr__")
            && let Some(new_value) = updated_mixins.get(&assigned_key)
        {
            // `updated_mixins` is a deep composition copy, so its role cell is
            // detached from the Mixin held by an attribute, a lexical alias, or
            // a collection element. Publish the changed delegate into the
            // original live cell instead. The marker map remains a
            // construction-time seed; the next delegated write refreshes its
            // working copy from this cell before applying another change.
            mixins.set_role_attribute_by_name(bare, new_value.clone());
        }
        // Role-cell mutation is already visible through every alias of this
        // Mixin. Returning the original value is important for a plain lexical:
        // replacing it with the deep-copied `updated_mixins` would silently
        // detach aliases that still point at the old role cell.
        Ok(Some(Value::mixin_parts(inner, mixins)))
    }

    /// The error of `value[$i] := ...` or `value<k> := ...` for a value that
    /// has no element slot to bind: a number or a string, a `Seq`, a `Range`.
    // Cost: O(1).
    pub(crate) fn element_bind_refusal(value: &Value, positional: bool) -> Option<RuntimeError> {
        let value = value.descalarize();
        let refused = value.holds_seq_body()
            || value.is_range()
            || crate::vm::vm_var_assign_index_named::is_bare_scalar(value);
        refused.then(|| {
            if positional {
                RuntimeError::bind_lhs()
            } else {
                RuntimeError::bind(&crate::value::types::what_type_name(value))
            }
        })
    }

    /// Whether `val` is the marker a `:=` to an index carries (see
    /// [`crate::vm::vm_var_assign_ops::bind_index_marker`]).
    // Cost: O(1).
    pub(crate) fn is_bind_index_value(val: &Value) -> bool {
        match val.view() {
            ValueView::Pair(name, _) => name == BIND_INDEX_MARKER,
            ValueView::ValuePair(name, _) => name.as_str() == Some(BIND_INDEX_MARKER),
            _ => false,
        }
    }

    /// Unwrap a [`crate::vm::vm_var_assign_ops::bind_index_marker`] to `(value, first_source)`.
    /// `value` is the RHS value being bound; `first_source` is the name of the
    /// single source variable when the bind is the common `LHS := $scalar`
    /// shape. Returns `(val, None)` for a plain (non-bind) value, so callers can
    /// treat the non-bind path unchanged.
    // Cost: O(s), s = number of sources.
    pub(crate) fn unwrap_bind_index_value(val: Value) -> (Value, Option<String>) {
        match split_bind_index_marker(val) {
            // More than one name is a list bound to the one element.
            Ok((value, sources)) => match <[Option<String>; 1]>::try_from(sources) {
                Ok([source]) => (value, source),
                Err(_) => (value, None),
            },
            Err(val) => (val, None),
        }
    }

    pub(crate) fn assign_varref_target(
        &mut self,
        source_name: &str,
        source_index: Option<usize>,
        value: Value,
    ) -> Result<(), RuntimeError> {
        // Handle indexed source encoding: "varname\x00idx\x00index_str"
        if let Some(sep_pos) = source_name.find("\x00idx\x00") {
            let var_name = &source_name[..sep_pos];
            let idx_str = &source_name[sep_pos + 5..];
            // `value` is consumed by exactly one of the branches below; the
            // `Option` shuffle lets the array closure take it while keeping it
            // available for the hash fallthrough when the target is not an array.
            let mut value = Some(value);
            if let Ok(i) = idx_str.parse::<usize>() {
                let Some(container) = self.env_mut().get_mut(var_name) else {
                    return Err(RuntimeError::assignment_ro(None));
                };
                if let Some(res) = container.with_array_mut(|items, _| {
                    let arr = crate::value::gc_data_mut(items);
                    let fill = arr.gap_fill(Value::package(crate::symbol::wk::any()));
                    Self::autoviv_grow(arr, i + 1, fill)?;
                    arr.replace_elem_raw(i, value.take().unwrap_or(Value::NIL));
                    Ok::<(), RuntimeError>(())
                }) {
                    res?;
                    return Ok(());
                }
            }
            let value = value.take().unwrap_or(Value::NIL);
            if self
                .env_mut()
                .get_mut(source_name)
                .and_then(|v| {
                    v.with_hash_mut(|hash| {
                        let h = crate::value::gc_data_mut(hash);
                        h.insert(idx_str.to_string(), value);
                    })
                })
                .is_some()
            {
                return Ok(());
            }
            return Err(RuntimeError::assignment_ro(None));
        }
        if let Some(i) = source_index {
            let Some(container) = self.env_mut().get_mut(source_name) else {
                return Err(RuntimeError::assignment_ro(None));
            };
            let Some(res) = container.with_array_mut(|items, _| {
                let arr = crate::value::gc_data_mut(items);
                let fill = arr.gap_fill(Value::package(crate::symbol::wk::any()));
                Self::autoviv_grow(arr, i + 1, fill)?;
                arr.replace_elem_raw(i, value);
                Ok::<(), RuntimeError>(())
            }) else {
                return Err(RuntimeError::assignment_ro(None));
            };
            res?;
            return Ok(());
        }
        self.env_mut().insert(source_name.to_string(), value);
        Ok(())
    }

    /// The number of elements a `WhateverCode` index of `target` counts from
    /// when `target` is an object whose class has its own `AT-POS`; `None` for
    /// any other value.
    // Cost: the object's `elems`; O(1) to decline.
    pub(crate) fn user_at_pos_elems(&mut self, target: &Value) -> Option<i64> {
        let target = target.deref_container();
        let target = target.descalarize();
        self.is_user_at_pos_instance(target)
            .then(|| self.subscripted_elems(target))
    }

    /// [`Self::resolve_whatever_index_for_target`] for a store. A code object
    /// between braces is the key itself (`%h{$block} = 1`): only `[...]`
    /// calls it (#24405).
    // Cost: O(k), k = the listed keys; else as `resolve_whatever_index_for_target`.
    pub(crate) fn resolve_store_index(
        &mut self,
        idx: Value,
        target: Option<&Value>,
        is_positional: bool,
    ) -> Value {
        if !is_positional && index_has_code(&idx) {
            return idx;
        }
        self.resolve_whatever_index_for_target(idx, target)
    }

    pub(crate) fn resolve_whatever_index_for_target(
        &mut self,
        idx: Value,
        target: Option<&Value>,
    ) -> Value {
        // A Buf/Blob (or other storage-backed native array) is Positional too:
        // `$buf[*-1] +&= 0x7F` resolves `*-1` against its element count.
        let positional_len = |v: &Value| match v.view() {
            ValueView::Array(items, ..) => {
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, v);
                Some(items.len())
            }
            ValueView::Instance { attributes, .. }
                if crate::value::value_buf::has_buf_elems(&attributes) =>
            {
                Some(crate::value::value_buf::buf_len_or_zero(&attributes))
            }
            // An `is Array` instance's elements are its storage's (#23244).
            _ => match crate::vm::vm_storage_backed_instance::storage_backed_step_target(v, true)
                .as_ref()
                .map(Value::view)
            {
                Some(ValueView::Array(items, ..)) => Some(items.len()),
                _ => None,
            },
        };
        let target_array_len = match target.map(Value::view) {
            // A `:=`-bound array is held in a `ContainerRef` cell; descend it so
            // a from-end index (`@a[*-1]`) resolves the real length instead of 0
            // (which would yield a negative effective index and X::OutOfRange).
            Some(ValueView::ContainerRef(_)) => {
                target.and_then(|t| positional_len(t.deref_container().descalarize()))
            }
            Some(_) => target.map(Value::descalarize).and_then(positional_len),
            None => None,
        };
        let len = match target_array_len {
            Some(len) => len as i64,
            // An object that answers `AT-POS` itself counts its own `elems`.
            None => match target {
                Some(target) if index_has_code(&idx) => self.user_at_pos_elems(target).unwrap_or(0),
                _ => 0,
            },
        };
        // Bare Whatever (*) in array subscript means all indices: 0, 1, ..., len-1
        if matches!(idx.view(), ValueView::Whatever) {
            let indices: Vec<Value> = (0..len).map(Value::int).collect();
            return Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(indices)),
                crate::value::ArrayKind::List,
            );
        }
        // An unbounded-end Range subscript means "from this index to the end"
        // when the target is an array. Resolve it against the target's current
        // length before the assignment path's finite-range gate; otherwise the
        // i64::MAX sentinel is mistaken for a real bound and the slice expands
        // to 100,000 elements. Keep an unbounded range untouched for targets
        // without a positional length (notably hash slices), so this resolution
        // never turns an infinite range into an eager enumeration there.
        if let Some(array_len) = target_array_len
            && let Some(indices) =
                crate::runtime::utils::expand_unbounded_range_dim(&idx, array_len)
        {
            return Value::array(indices);
        }
        if let ValueView::Sub(data) = idx.view() {
            let result = self.call_subscript_code(&data, len);
            return result;
        }
        // Resolve Array of WhateverCode indices: @a[*-3, *-2, *-1]
        if let ValueView::Array(items, kind) = idx.view() {
            let mut needs_resolve = false;
            for item in items.iter() {
                if matches!(item.view(), ValueView::Sub(_)) {
                    needs_resolve = true;
                    break;
                }
            }
            if needs_resolve {
                let mut resolved = Vec::with_capacity(items.len());
                for item in items.iter() {
                    if let ValueView::Sub(data) = item.view() {
                        let result = self.call_subscript_code(&data, len);
                        resolved.push(result);
                    } else {
                        resolved.push(item.clone());
                    }
                }
                return Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(resolved)),
                    kind,
                );
            }
        }
        idx
    }

    /// Store a REBUILT container back under `var_name` while preserving the
    /// binding's container identity.
    ///
    /// ADR-0039 slice 2: a runtime helper that rebuilds a whole container from
    /// scratch (the `.map` rw element writeback, `classify`/`categorize`'s
    /// `:into` target, ...) used to drop the fresh node into `env` under the
    /// bare name. That is only observable through a by-name read -- the owning
    /// frame's local slot still points at the ORIGINAL node -- so once `@`/`%`
    /// reads resolve through their slot the rebuild is silently lost. Copying
    /// the rebuilt contents into the existing backing node instead makes the
    /// update visible to every holder of that container (the slot, a by-value
    /// capture, a `:=` alias), which is what Raku container identity means
    /// (ADR-0039 §2/§3: in-place mutation needs no write handle, only the
    /// right node).
    ///
    /// Falls back to a plain env insert when the name currently holds no
    /// container of the same kind (autovivification, a type change, a `Bag`
    /// replacing a `Hash`), which is a genuine rebinding rather than a
    /// mutation.
    pub(crate) fn store_container_preserving_identity(&mut self, var_name: &str, new_val: Value) {
        // Probe READ-ONLY: `env_root_descended_mut` would promote a parent-tier
        // entry into this frame's overlay, which is a real change in env shape
        // for a `:=`-bound target (`:into(my %b := BagHash.new)`).
        let current = self.env().get(var_name).map(|v| v.clone().into_deref());
        let rebuilt = current
            .as_ref()
            .and_then(|cur| Self::container_rebuild_in_place(cur, &new_val));
        drop(current);
        match rebuilt {
            Some(updated) => {
                if let Some(mut container) = self.env_root_descended_mut(var_name) {
                    *container = updated;
                }
            }
            None => {
                self.env_mut().insert(var_name.to_string(), new_val);
            }
        }
    }

    /// Copy `new_val`'s container contents into the node `current` already
    /// holds, when the two are the same container kind backed by different
    /// nodes. Returns the value backed by the ORIGINAL node — every holder of
    /// it (a local slot, a by-value capture, a `:=` alias) therefore observes
    /// the rebuild. `None` means this is a genuine REBINDING rather than a
    /// mutation (autovivification, a type change, a `Bag` replacing a `Hash`,
    /// or the two already being the same node), and the caller should store
    /// `new_val` normally.
    pub(crate) fn container_rebuild_in_place(current: &Value, new_val: &Value) -> Option<Value> {
        let old_view = current.view();
        let new_view = new_val.view();
        match (&old_view, &new_view) {
            (ValueView::Array(old_gc, _), ValueView::Array(new_gc, kind))
                if !crate::gc::Gc::ptr_eq(old_gc, new_gc) =>
            {
                Some(array_inplace_reassign(old_gc, new_gc, *kind))
            }
            (ValueView::Hash(old_gc), ValueView::Hash(new_gc))
                if !crate::gc::Gc::ptr_eq(old_gc, new_gc) =>
            {
                Some(hash_inplace_reassign(old_gc, new_gc))
            }
            // ADR-0039 slice 2: the QuantHash kinds, for the same reason
            // and by the same rule. `classify(..., :into(my %b :=
            // BagHash.new))` rebuilds the bag and used to drop the fresh
            // node into `env`, which only a by-name read could see; the
            // binding's own slot kept the empty original
            // (`roast/S32-list/classify.t` 25-27).
            (ValueView::Set(old_gc, _), ValueView::Set(new_gc, m)) => {
                quanthash_inplace_reassign(old_gc, new_gc, |gc| Value::set_parts(gc, *m))
            }
            (ValueView::Bag(old_gc, _), ValueView::Bag(new_gc, m)) => {
                quanthash_inplace_reassign(old_gc, new_gc, |gc| Value::bag_parts(gc, *m))
            }
            (ValueView::Mix(old_gc, _), ValueView::Mix(new_gc, m)) => {
                quanthash_inplace_reassign(old_gc, new_gc, |gc| Value::mix_parts(gc, *m))
            }
            _ => None,
        }
    }

    /// [`crate::vm::vm_var_assign_ops::array_inplace_reassign`] for a caller whose `new_gc` is an
    /// ELEMENT-level rebuild rather than a whole rebuilt container: the
    /// declared container metadata (`my CSV::Field @f`'s element type, an `is
    /// default(...)`, a shape) lives on `old_gc` and the rebuild does not carry
    /// it, so the plain form's wholesale overwrite would erase it. Fields the
    /// rebuild *does* set still win. ADR-0039 slice 2.
    pub(crate) fn array_inplace_reassign_inheriting_meta(
        old_gc: &crate::gc::Gc<crate::value::ArrayData>,
        new_gc: &crate::gc::Gc<crate::value::ArrayData>,
        kind: ArrayKind,
    ) -> Value {
        array_inplace_reassign_inner(old_gc, new_gc, kind, true)
    }

    /// Splice a freshly-minted/reused `:=` bind `container` into every
    /// ancestor call frame that already owns `name` in its saved env, so the
    /// binding survives that frame's later env restore (on return) instead of
    /// reverting to the stale pre-bind value. Shared by the `SetLocal`
    /// (`vm_var_assign_set_local.rs`, two branches) and `SetGlobal`
    /// (`vm_exec_dispatch.rs`) `:=`-bind handlers, which used to carry three
    /// near-identical copies of this loop.
    ///
    /// This used to also patch `frame.saved_locals[i]`, where `i` was found
    /// by searching the CURRENTLY EXECUTING frame's own `code.locals` for
    /// `name` — an index that is generally wrong for `frame`, an ancestor
    /// call frame belonging to a (possibly different) compiled function.
    /// `VmCallFrame` carries no per-frame locals-name table (see
    /// `src/vm.rs`), so there was no way to look up the *right* index for an
    /// arbitrary ancestor frame at that call site.
    ///
    /// That patch was confirmed dead code and removed
    /// (`todo/tickets/bind-alias-saved-locals-wrong-frame-index.md`,
    /// resolved 2026-08): the `saved_env` splice below, keyed by name rather
    /// than slot index, is what actually carries the binding correctly. When
    /// the ancestor frame's env is restored on return, its `saved_env`
    /// already holds the shared `ContainerRef`, and the "lazy sync" blocks in
    /// both `exec_get_local_op` (`vm_var_assign_local_get.rs`) and
    /// `exec_set_local_op_inner` (`vm_var_assign_set_local.rs`) adopt that
    /// `ContainerRef` from `env` back into `locals` on the next read/write of
    /// the name in that frame — which is why `t/bind-source-tracks-through-call-chain.t`
    /// and `t/bind-alias-reverse-write.t` pass, and why deleting the
    /// `saved_locals[i]` patch produces byte-identical output even for a
    /// recursive same-function bind
    /// (`t/bind-alias-recursive-frame-index.t`).
    ///
    /// `source_is_own_frame_lexical` is the frame-ownership gate that keeps the
    /// by-name match honest — see
    /// [`bind_source_is_own_frame_lexical`](Self::bind_source_is_own_frame_lexical).
    /// When the bind's source is a lexical THIS invocation declared, every
    /// ancestor frame that owns the same name owns a *different* variable, and
    /// splicing the shared cell into them silently aliases N independent
    /// lexicals into one cell (the recursion clobber this gate fixes).
    pub(super) fn propagate_bind_to_ancestor_frames(
        &mut self,
        name: &str,
        source_is_own_frame_lexical: bool,
        container: &Value,
    ) {
        if source_is_own_frame_lexical {
            return;
        }
        // Only the INNERMOST ancestor frame that declares the name is the scope
        // this bind's source resolved in — exactly the tier the env chain's own
        // lookup stops at, since a callee's env is an `Env::scoped_child` of its
        // caller's. Frames further out that happen to declare the same name hold
        // variables this bind is *shadowed by*, not aliases of it, and writing
        // the shared cell into them corrupted an unrelated caller's lexical (the
        // mirror image, one frame up, of the recursion clobber the gate above
        // rules out). So: splice once, then stop.
        //
        // This used to have to be a blanket write over every matching frame,
        // because an alias CHAIN through raw parameters
        // (`method new(\p) { self.bless!SET-SELF: p }` ->
        // `method !SET-SELF(\p) { $!x := p }`, roast S32-list/tail.t's
        // `PredictiveIterator`) reached the caller ONLY by that blanket write
        // finding a frame that happened to declare the same name. Now that a
        // sigilless/raw parameter genuinely binds the caller's container
        // (`ParamDef::binds_caller_container`), the chain is carried by the
        // shared cell itself and needs no by-name reach, so the splice can be
        // narrowed to the one frame it belongs in.
        let spliced = self.call_frames.iter_mut().rev().any(|frame| {
            let owns = frame.saved_env.contains_key_own_tier(name);
            if owns {
                frame.saved_env.insert(name.to_string(), container.clone());
            }
            owns
        });
        // The splice reaches the ancestor's env, not its slot. Have the call
        // site that returns into it drain the cell into the slot too, so the
        // slot holds the container its overlay now names (ADR-0097 §15).
        if spliced {
            self.record_caller_var_writeback(name);
        }
    }

    /// True when the `:=` bind source `name` is a lexical **this invocation
    /// declared itself**, rather than a free variable whose declaring scope
    /// lives in an ancestor call frame.
    ///
    /// [`propagate_bind_to_ancestor_frames`](Self::propagate_bind_to_ancestor_frames)
    /// can only find an ancestor's declaring scope by name, and a bare name is
    /// not an identity: under recursion every ancestor invocation of the same
    /// routine legitimately declares its own independent lexical under that
    /// name. Splicing the bind's shared `ContainerRef` into all of them aliased
    /// what Raku scopes as N separate variables into one cell, so
    /// `sub rec($n) { my $v = $n; ...; my $x := $v; $x = 999 }` reported `999`
    /// at *every* recursion level instead of only the base case
    /// (`t/bind-alias-recursive-frame-index.t`).
    ///
    /// The primary signal is the **compiler's own resolution of the bind
    /// source**, carried on the `VarRef` the `WrapVarRef` site pushed
    /// (`Value::varref_slot`): a real slot index means the source was compiled
    /// as a `GetLocal` of this very code unit, so it unambiguously denotes this
    /// invocation's own lexical; the `u32::MAX` sentinel is the compiler's
    /// explicit "known NOT a local of this frame" (the source read compiled to
    /// `GetGlobal`), which is exactly the free-variable case the propagation
    /// exists for. That is a genuine identity token rather than a name, and it
    /// is already trusted verbatim elsewhere for the same reason (see
    /// `exec_wrap_var_ref_op` and `t/list-alias-shadowed-name.t`). It only
    /// describes `source_name`, so it is consulted only when the sigilless
    /// alias chain did not redirect the bind to a different `resolved_source`.
    ///
    /// A `VarRef` built without compiler slot info (`slot: None`, the legacy
    /// constructors) and the redirected-source case fall back to a name-based
    /// conjunction of two signals that each cover the other's failure mode:
    ///
    /// * `code.locals` contains the name — the routine has a slot for it, i.e.
    ///   the name is not free here. Alone this is not enough: `code.locals` is
    ///   function-wide, so a `my $v` in a *sibling* (possibly never executed)
    ///   block satisfies it while the live read still resolves to an outer
    ///   frame's variable (the same hazard the `source_in_same_scope` comment in
    ///   `vm_var_assign_set_local.rs` documents).
    /// * the name is declared in the CURRENT env's own overlay tier — the exact
    ///   mirror of the [`Env::contains_key_own_tier`] test the ancestor loop
    ///   applies, so "this frame declares it" is decided by the same rule as
    ///   "that frame declares it". Alone this is not enough either: a frame
    ///   whose env got flattened (`Env::flattened`, e.g. past
    ///   `MAX_OVERLAY_DEPTH`) carries inherited names in its own tier, which
    ///   would wrongly suppress a genuine free-variable propagation — and
    ///   `code.locals` rules that out, since a free variable has no slot here.
    ///
    /// MUST be evaluated BEFORE the bind handler writes the shared container
    /// into the env under the source's name: that write would make the
    /// own-tier test trivially true for every bind.
    pub(super) fn bind_source_is_own_frame_lexical(
        &self,
        code: &CompiledCode,
        source_name: &str,
        resolved_source: &str,
        bind_source_slot: Option<u32>,
    ) -> bool {
        // An attribute slot's source is this frame's invocant's attribute,
        // never a caller's binding (`bind_source_is_attr_slot`).
        if crate::vm::vm_local_cell_adoption::bind_source_is_attr_slot(
            code,
            bind_source_slot,
            resolved_source,
        ) {
            return true;
        }
        if source_name == resolved_source
            && let Some(slot) = bind_source_slot
        {
            // `u32::MAX` is the compiler's explicit "not a local of this frame".
            return slot != u32::MAX;
        }
        code.locals.iter().any(|n| n == resolved_source)
            && self.env().contains_key_own_tier(resolved_source)
    }

    /// The `Hash` twin of
    /// [`Interpreter::array_inplace_reassign_inheriting_meta`].
    pub(crate) fn hash_inplace_reassign_inheriting_meta(
        old_gc: &crate::gc::Gc<crate::value::HashData>,
        new_gc: &crate::gc::Gc<crate::value::HashData>,
    ) -> Value {
        hash_inplace_reassign_inner(old_gc, new_gc, true)
    }
}

pub(crate) fn autoviv_alloc_error(new_len: usize) -> RuntimeError {
    RuntimeError::new(format!(
        "Cannot autovivify array to {new_len} elements: memory allocation failed"
    ))
}

/// The Array that `=` makes of `raw` for the array `target` holds: a shaped one
/// takes a list out of a `$` variable apart ([`shaped_store_source`]), and a
/// quant hash as one element (see [`shaped_source_items`]).
// Cost: O(n), n = elements of `raw`.
pub(crate) fn array_for_target(target: &Value, raw: Value) -> Result<Value, RuntimeError> {
    let shaped = target
        .with_deref(crate::runtime::utils::shaped_array_shape)
        .is_some();
    let raw = if shaped {
        shaped_store_source(raw)?
    } else {
        raw
    };
    if shaped
        && matches!(
            raw.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        )
    {
        return Ok(Value::real_array(vec![raw]));
    }
    Ok(crate::runtime::coerce_to_array(raw))
}

/// The items a one-dimensional shaped array takes from the assigned value: a
/// quant hash is one item, not its Pairs.
// Cost: O(n), n = elements of `assigned`.
pub(crate) fn shaped_source_items(assigned: &Value) -> Vec<Value> {
    match assigned.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => vec![assigned.clone()],
        _ => crate::runtime::value_to_list(assigned),
    }
}

/// The items a whole-array assignment gives a one-dimensional shaped array
/// of `len` slots: rakudo refuses more items than slots, naming the first
/// index past the end, instead of dropping the extras.
// Cost: O(1) (a length comparison); the items are moved, not copied.
pub(crate) fn shaped_assign_items(
    items: Vec<Value>,
    len: usize,
) -> Result<Vec<Value>, RuntimeError> {
    if items.len() > len {
        return Err(RuntimeError::new(format!(
            "Index {} for dimension 1 out of range (must be 0..{})",
            len,
            len.saturating_sub(1)
        )));
    }
    Ok(items)
}

pub(crate) fn assign_mixin_container_slot(
    attr_value: &mut Value,
    idx: &Value,
    val: &Value,
    range_slice: &Option<(Vec<usize>, Vec<Value>)>,
) -> Result<bool, RuntimeError> {
    match attr_value.view() {
        ValueView::Array(items, kind) if !matches!(idx.view(), ValueView::Str(_)) => {
            let mut updated = (**items).clone();
            if let Some((slice_indices, vals)) = range_slice {
                if let Some(max_idx) = slice_indices.last().copied()
                    && max_idx >= updated.len()
                {
                    crate::runtime::Interpreter::autoviv_grow(
                        &mut updated,
                        max_idx + 1,
                        Value::package(crate::symbol::wk::any()),
                    )?;
                }
                for (offset, i) in slice_indices.iter().enumerate() {
                    updated.replace_elem_raw(*i, vals.get(offset).cloned().unwrap_or(Value::NIL));
                }
            } else if let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(idx) {
                crate::runtime::Interpreter::autoviv_grow(
                    &mut updated,
                    i + 1,
                    Value::package(crate::symbol::wk::any()),
                )?;
                updated.replace_elem_raw(i, val.clone());
            } else {
                return Ok(false);
            }
            *attr_value = Value::array_with_kind(crate::gc::Gc::new(updated), kind);
            Ok(true)
        }
        ValueView::Hash(hash) if matches!(idx.view(), ValueView::Str(_)) => {
            let mut updated = (**hash).clone();
            updated.insert(idx.to_string_value(), val.clone());
            *attr_value = Value::hash_with_data(Value::hash_arc(updated));
            Ok(true)
        }
        ValueView::Nil if !matches!(idx.view(), ValueView::Str(_)) => {
            let mut updated = Vec::new();
            if let Some((slice_indices, vals)) = range_slice {
                if let Some(max_idx) = slice_indices.last().copied() {
                    crate::runtime::Interpreter::autoviv_resize(
                        &mut updated,
                        max_idx + 1,
                        Value::package(crate::symbol::wk::any()),
                    )?;
                }
                for (offset, i) in slice_indices.iter().enumerate() {
                    updated[*i] = vals.get(offset).cloned().unwrap_or(Value::NIL);
                }
            } else if let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(idx) {
                crate::runtime::Interpreter::autoviv_resize(
                    &mut updated,
                    i + 1,
                    Value::package(crate::symbol::wk::any()),
                )?;
                updated[i] = val.clone();
            } else {
                return Ok(false);
            }
            *attr_value = Value::real_array(updated);
            Ok(true)
        }
        ValueView::Nil if matches!(idx.view(), ValueView::Str(_)) => {
            let mut updated = ValueMap::default();
            updated.insert(idx.to_string_value(), val.clone());
            *attr_value = Value::hash_with_data(Value::hash_arc(updated));
            Ok(true)
        }
        _ => Ok(false),
    }
}

/// The marker an indexed `:=` hands the index-assign ops
/// ([`OpCode::IndexBindValue`]): the bound value and the names of its
/// source variables, tagged so [`crate::runtime::Interpreter::unwrap_bind_index_value`] can tell
/// it from an ordinary value.
// Cost: O(1).
pub(crate) fn bind_index_marker(value: Value, sources: Value) -> Value {
    Value::pair(
        BIND_INDEX_MARKER.to_string(),
        Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(vec![value, sources])),
            crate::value::ArrayKind::List,
        ),
    )
}

/// Split a [`bind_index_marker`] into the bound value and the name of
/// each source variable (`None` for a source that is not a plain
/// variable); a value that is no marker comes back as `Err(val)`.
// Cost: O(s), s = number of sources.
pub(crate) fn split_bind_index_marker(val: Value) -> Result<(Value, Vec<Option<String>>), Value> {
    let payload = match val.view() {
        ValueView::Pair(name, payload) if name == BIND_INDEX_MARKER => payload,
        ValueView::ValuePair(name, payload) if name.as_str() == Some(BIND_INDEX_MARKER) => payload,
        _ => return Err(val),
    };
    let ValueView::Array(items, ..) = payload.view() else {
        return Ok((payload.clone(), Vec::new()));
    };
    let value = items.first().cloned().unwrap_or(Value::NIL);
    let sources = match items.get(1).map(Value::view) {
        Some(ValueView::Array(srcs, ..)) => srcs
            .iter()
            .map(|src| match src.view() {
                ValueView::Str(s) if !s.is_empty() => Some(s.to_string()),
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    };
    Ok((value, sources))
}

pub(crate) fn varref_target(value: &Value) -> Option<(String, Option<usize>)> {
    let (name, _, index) = value.as_varref()?;
    Some((name.resolve(), index.map(|i| i as usize)))
}

pub(crate) fn make_varref_value(name: String, value: Value, source_index: Option<usize>) -> Value {
    Value::varref(Symbol::intern(&name), value, source_index.map(|i| i as u32))
}

pub(super) fn quant_hash_trait_from_constraint(constraint: &str) -> Option<&'static str> {
    let base = constraint
        .split_once('[')
        .map(|(head, _)| head)
        .unwrap_or(constraint);
    match base {
        "Mix" => Some("Mix"),
        "MixHash" => Some("MixHash"),
        "Bag" => Some("Bag"),
        "BagHash" => Some("BagHash"),
        _ => None,
    }
}

/// After assigning to a hash variable, check if any values in the new hash
/// reference the old hash Arc (captured on the RHS before assignment).
/// If so, replace them with the new hash's Arc to create a true circular
/// reference, matching Raku's container semantics for `%h = :b(%h)`.
pub(super) fn fixup_circular_hash_refs(new_val: &mut Value, old_ptr: &Option<usize>) {
    let Some(old_ptr) = old_ptr else { return };
    new_val.with_hash_mut(|new_arc| {
        // Check if any values in the hash reference the old Arc.
        let has_old_ref = new_arc.values().any(|v| {
            if let ValueView::Hash(inner_arc) = v.view() {
                crate::gc::Gc::as_ptr(&inner_arc) as usize == *old_ptr
            } else {
                false
            }
        });
        if !has_old_ref {
            return;
        }
        // Build a new map where old-hash references are replaced with
        // a placeholder, then wrap it in an Arc and fix up the placeholder.
        let mut new_map = ValueMap::default();
        let mut circular_keys = Vec::new();
        for (k, v) in new_arc.iter() {
            if let ValueView::Hash(inner_arc) = v.view()
                && crate::gc::Gc::as_ptr(&inner_arc) as usize == *old_ptr
            {
                circular_keys.push(k.clone());
                // Placeholder - will be replaced below
                new_map.insert(k.clone(), Value::NIL);
                continue;
            }
            new_map.insert(k.clone(), v.clone());
        }
        // Create the new Arc with the map
        let result_arc = Value::hash_arc(new_map);
        // Now fix up the circular references: set the placeholder values
        // to point to the result_arc itself.
        // SAFETY: result_arc was just created here; building a
        // self-referential cycle requires the in-place write (a freshly
        // created Arc cannot be made cyclic via `get_mut`). See
        // `gc_contents_mut`; no borrow into the map is live across the write.
        // Inventory bucket (a) — provably-unique (docs/gc-contents-mut-inventory.md).
        debug_assert_eq!(
            result_arc.strong_count(),
            1,
            "fixup_circular_hash: aliased &mut requires a uniquely-owned freshly-created node"
        );
        let data = unsafe { crate::value::gc_contents_mut(&result_arc) };
        for key in &circular_keys {
            data.map
                .insert(key.clone(), Value::hash_with_data(result_arc.clone()));
        }
        *new_arc = result_arc;
    });
}

/// Check if a value contains a reference to the given array Arc pointer,
/// either directly or nested inside hash values.
/// `seen_hashes` tracks hash Arc pointers already visited to avoid infinite
/// recursion on self-referencing hashes.
pub(crate) fn value_contains_array_ref(
    v: &Value,
    old_ptr: usize,
    seen_hashes: &mut Vec<usize>,
) -> bool {
    match v.view() {
        ValueView::Array(inner_arc, _) => crate::gc::Gc::as_ptr(&inner_arc) as usize == old_ptr,
        ValueView::Hash(map) => {
            let hash_ptr = crate::gc::Gc::as_ptr(&map) as usize;
            if seen_hashes.contains(&hash_ptr) {
                return false;
            }
            seen_hashes.push(hash_ptr);
            let result = map
                .values()
                .any(|hv| value_contains_array_ref(hv, old_ptr, seen_hashes));
            seen_hashes.pop();
            result
        }
        _ => false,
    }
}

/// Replace old array Arc references with the new array Arc, recursively
/// traversing into hash values. Preserves hash self-references when
/// cloning hash maps.
/// `seen_hashes` tracks hash Arc pointers already visited to avoid infinite
/// recursion on self-referencing hashes.
pub(crate) fn replace_array_refs_in_value(
    v: &mut Value,
    old_ptr: usize,
    new_array: &crate::gc::Gc<crate::value::ArrayData>,
    kind: ArrayKind,
    seen_hashes: &mut Vec<usize>,
) {
    // A leaf or a lazy Match (an action's `$/` sits in the env this runs
    // over) holds no array: skip it on its tag, since `view()` would
    // materialize the Match (#12917).
    if v.is_scalar_leaf() || v.is_lazy_match_value() {
        return;
    }
    let found = match v.view() {
        ValueView::Array(inner_arc, held)
            if crate::gc::Gc::as_ptr(&inner_arc) as usize == old_ptr =>
        {
            Some(held)
        }
        _ => None,
    };
    if let Some(held) = found {
        // What was in a Scalar stays in one.
        let kind = if held.is_itemized() {
            kind.itemize()
        } else {
            kind
        };
        *v = Value::array_with_kind(new_array.clone(), kind);
        return;
    }
    v.with_hash_mut(|map| {
        let hash_ptr = crate::gc::Gc::as_ptr(map) as usize;
        if seen_hashes.contains(&hash_ptr) {
            return;
        }
        seen_hashes.push(hash_ptr);
        // Check if any values in this hash contain the old array ref
        let needs_fixup = map
            .values()
            .any(|hv| value_contains_array_ref(hv, old_ptr, &mut seen_hashes.clone()));
        if needs_fixup {
            // Clone the map, but track self-referencing hash keys so we
            // can preserve the circular hash structure in the new Arc.
            let mut new_map = ValueMap::default();
            let mut self_ref_keys = Vec::new();
            for (k, hv) in map.iter() {
                if let ValueView::Hash(inner_arc) = hv.view()
                    && crate::gc::Gc::as_ptr(&inner_arc) as usize == hash_ptr
                {
                    self_ref_keys.push(k.clone());
                    new_map.insert(k.clone(), Value::NIL);
                } else {
                    new_map.insert(k.clone(), hv.clone());
                }
            }
            let new_hash_arc = Value::hash_arc(new_map);
            let new_hash_ptr = crate::gc::Gc::as_ptr(&new_hash_arc) as usize;
            // Mark the new hash as seen so recursive calls don't
            // re-enter it via self-referencing values.
            seen_hashes.push(new_hash_ptr);
            // SAFETY: new_hash_arc was just created here; the
            // self-reference insert and the in-place recursive fixup must
            // alias it. See `gc_contents_mut`.
            // Inventory bucket (a) — provably-unique (docs/gc-contents-mut-inventory.md).
            debug_assert_eq!(
                new_hash_arc.strong_count(),
                1,
                "replace_array_refs_in_value: aliased &mut requires a uniquely-owned freshly-created node"
            );
            let data = unsafe { crate::value::gc_contents_mut(&new_hash_arc) };
            for key in &self_ref_keys {
                data.map
                    .insert(key.clone(), Value::hash_with_data(new_hash_arc.clone()));
            }
            for hv in data.map.values_mut() {
                replace_array_refs_in_value(hv, old_ptr, new_array, kind, seen_hashes);
            }
            seen_hashes.pop();
            *map = new_hash_arc;
        }
        seen_hashes.pop();
    });
}

/// Fix up circular references in array assignment.
/// When `@a = 42, @a`, the RHS contains a reference to the old array.
/// Replace that reference with the new array to create a circular structure.
/// Also handles cross-type cycles like `@b = %h, @b` where `%h` contains `@b`.
pub(super) fn fixup_circular_array_refs(new_val: &mut Value, old_ptr: &Option<usize>) {
    let Some(old_ptr) = old_ptr else { return };
    new_val.with_array_mut(|new_arc, kind| {
        let mut seen_hashes = Vec::new();
        let has_old_ref = new_arc
            .iter()
            .any(|v| value_contains_array_ref(v, *old_ptr, &mut seen_hashes));
        if !has_old_ref {
            return;
        }
        // Build a new items list, replacing old-array references with Nil placeholders
        let mut new_items: Vec<Value> = Vec::with_capacity(new_arc.len());
        let mut circular_indices = Vec::new();
        let mut hash_fixup_indices = Vec::new();
        for (i, v) in new_arc.iter().enumerate() {
            if let ValueView::Array(inner_arc, _) = v.view()
                && crate::gc::Gc::as_ptr(&inner_arc) as usize == *old_ptr
            {
                circular_indices.push(i);
                new_items.push(Value::NIL); // placeholder
            } else if matches!(v.view(), ValueView::Hash(_)) {
                let mut seen = Vec::new();
                if value_contains_array_ref(v, *old_ptr, &mut seen) {
                    hash_fixup_indices.push(i);
                }
                new_items.push(v.clone());
            } else {
                new_items.push(v.clone());
            }
        }
        let result_arc = crate::value::Value::array_arc(new_items);
        // SAFETY: result_arc was just created here; building a
        // self-referential cycle and the in-place recursive fixup must alias
        // it. See `gc_contents_mut`.
        // Inventory bucket (a) — provably-unique (docs/gc-contents-mut-inventory.md).
        debug_assert_eq!(
            result_arc.strong_count(),
            1,
            "fixup_circular_array_refs: aliased &mut requires a uniquely-owned freshly-created node"
        );
        let data = unsafe { crate::value::gc_contents_mut(&result_arc) };
        // An element of an Array is in a Scalar.
        let element_kind = if kind.is_real_array() {
            kind.itemize()
        } else {
            *kind
        };
        for idx in &circular_indices {
            data.replace_elem_raw(
                *idx,
                Value::array_with_kind(result_arc.clone(), element_kind),
            );
        }
        for idx in &hash_fixup_indices {
            let mut seen = Vec::new();
            replace_array_refs_in_value(
                data.elem_slot_raw(*idx).expect("element index in range"),
                *old_ptr,
                &result_arc,
                *kind,
                &mut seen,
            );
        }
        *new_arc = result_arc;
    });
}

/// Copy a rebuilt QuantHash's data into the original backing node, so every
/// holder of that node (a local slot, a by-value capture, a `:=` alias) sees
/// the rebuild. `None` when the two are already the same node, which leaves
/// the caller's env entry untouched. ADR-0039 slice 2.
fn quanthash_inplace_reassign<T: crate::gc::Trace + Clone + 'static>(
    old_gc: &crate::gc::Gc<T>,
    new_gc: &crate::gc::Gc<T>,
    rebuild: impl FnOnce(crate::gc::Gc<T>) -> Value,
) -> Option<Value> {
    if crate::gc::Gc::ptr_eq(old_gc, new_gc) {
        return None;
    }
    let data = (**new_gc).clone();
    // SAFETY: single audited aliased in-place container write
    // (`value::aliased_mut`); `data` is a fresh clone and no borrow into
    // `old_gc`'s contents is live across the write.
    unsafe {
        *crate::value::gc_contents_mut(old_gc) = data;
    }
    Some(rebuild(old_gc.clone()))
}

/// Container identity (§3, splice.t): copy `new_gc`'s array contents into the
/// original backing `old_gc` in place — preserving the pointer identity every
/// by-value holder of `old_gc` shares (an `@a` captured into a list `(0, @a)` /
/// a `\param`) — and redirect any self-reference that (after circular-ref
/// fixup) pointed at the about-to-be-dropped `new_gc` back to `old_gc`. Returns
/// the `Array` value that should be stored in the slot (backed by `old_gc`).
pub(crate) fn array_inplace_reassign(
    old_gc: &crate::gc::Gc<crate::value::ArrayData>,
    new_gc: &crate::gc::Gc<crate::value::ArrayData>,
    kind: ArrayKind,
) -> Value {
    array_inplace_reassign_inner(old_gc, new_gc, kind, false)
}

/// A native array has no element containers: what a `for` topic or a `:=` holds
/// is a reference to the slot, so `@n = 7, 8` is seen through it, and a slot
/// past the new end reads as zero (#23222). mutsu gives such a slot a cell; an
/// assignment stores into the cells `old` handed out instead of replacing them.
// Cost: O(1) unless `old` has a native element type; else O(e), e = its
// elements.
fn refill_native_element_cells(
    old: &crate::gc::Gc<crate::value::ArrayData>,
    new_data: &mut crate::value::ArrayData,
) {
    if old.native_element_refusal().is_none() {
        return;
    }
    let zero = old
        .value_type
        .as_deref()
        .and_then(crate::native_values::native_element_default)
        .unwrap_or(Value::NIL);
    let cells: Vec<(usize, Value)> = old
        .iter()
        .enumerate()
        .filter(|(_, slot)| slot.is_container_ref())
        .map(|(i, slot)| (i, slot.clone()))
        .collect();
    for (i, slot) in cells {
        let ValueView::ContainerRef(cell) = slot.view() else {
            continue;
        };
        match new_data.get(i).map(Value::deref_container) {
            Some(value) => {
                cell.store(value);
                new_data.replace_elem_raw(i, slot.clone());
            }
            None => {
                cell.store(zero.clone());
            }
        }
    }
}

fn array_inplace_reassign_inner(
    old_gc: &crate::gc::Gc<crate::value::ArrayData>,
    new_gc: &crate::gc::Gc<crate::value::ArrayData>,
    kind: ArrayKind,
    inherit_meta: bool,
) -> Value {
    let new_ptr = crate::gc::Gc::as_ptr(new_gc) as usize;
    // Another thread may be restructuring either node (ADR-0068): the source
    // is copied under its stripe, then the target is read and refilled under
    // its own. A caller that already holds a guard over the target keeps it.
    let source = ContainerStructGuard::acquire(new_ptr);
    let mut new_data = (**new_gc).clone();
    drop(source);
    let target = ContainerStructGuard::acquire(crate::gc::Gc::as_ptr(old_gc) as usize);
    if inherit_meta {
        new_data.value_type = new_data.value_type.or_else(|| old_gc.value_type.clone());
        new_data.key_type = new_data.key_type.or_else(|| old_gc.key_type.clone());
        new_data.declared_type = new_data
            .declared_type
            .or_else(|| old_gc.declared_type.clone());
        new_data.default = new_data.default.or_else(|| old_gc.default.clone());
        new_data.shape = new_data.shape.or_else(|| old_gc.shape.clone());
        new_data.initialized = new_data.initialized.or_else(|| old_gc.initialized.clone());
    } else {
        // A whole-container `@a = RHS` is a list assignment (#10360): the
        // container keeps its own `is default(...)`, and every element of
        // the new contents is a present one -- iterating the RHS yields a
        // hole as its default (or `Any`), never as an absence.
        new_data.settle_for_list_assignment(kind);
        new_data.default = old_gc.default.clone();
        // The descriptor belongs to the destination container, not to the
        // source whose node was cloned: `@e = @a; @e.name` is `@e`.
        new_data.descriptor_name = old_gc.descriptor_name.clone();
        // So does its element type: new contents that carry none (shaped
        // for a slot whose code declares no type, such as a parameter
        // bound to a `my Int @a`) leave the container's own.
        keep_container_type(
            &mut new_data.value_type,
            &mut new_data.declared_type,
            &old_gc.value_type,
            &old_gc.declared_type,
        );
    }
    let mut seen = Vec::new();
    new_data.rewrite_items_raw(|_, item| {
        if !item.is_scalar_leaf() {
            replace_array_refs_in_value(item, new_ptr, old_gc, kind, &mut seen);
        }
    });
    if !inherit_meta {
        refill_native_element_cells(old_gc, &mut new_data);
    }
    // The refill is the same object: it keeps the container's identity,
    // and the roles `does` composed onto it (ADR-20967), which the fresh
    // contents do not carry (#21619).
    new_data.which_id.inherit(&old_gc.which_id);
    new_data.composition = old_gc.composition.copy_for_clone();
    new_data.lazy_tail = old_gc.tail_after_store(new_data.lazy_tail.take());
    // SAFETY: single audited aliased in-place write; `new_data` is a fresh
    // clone and no borrow into `old_gc`'s contents is live across the write.
    let old_data = unsafe { std::mem::replace(crate::value::gc_contents_mut(old_gc), new_data) };
    drop(target);
    // A live `for` loop over this node keeps the elements it started with,
    // as rakudo's iterator keeps the storage the assignment replaced (#22125).
    // So does an unread `@a.map(...)` or `@a.kv` (#23156, #23201).
    let loops = super::vm_for_source_detach::live_loop_may_read(old_gc)
        && old_gc.native_element_refusal().is_none();
    let lists = crate::value::live_lists::has_readers(old_gc);
    if loops || lists {
        let old = Value::array_with_kind(crate::gc::Gc::new(old_data), kind);
        if lists {
            crate::value::live_lists::hand_over(old_gc, &old);
        }
        if loops {
            super::vm_for_source_detach::hand_over_old_contents(old_gc, old);
        }
    }
    Value::array_with_kind(old_gc.clone(), kind)
}

/// Ensure a `@`/`%`-var value-assignment owns a DISTINCT container, matching
/// Raku `=` copy semantics (`my @b = @a` yields `@b !=:= @a`). If the
/// array/hash's backing `Gc` is *shared* with another holder, return a fresh-
/// `Gc` shallow copy (elements/values stay shared references — only the outer
/// container is duplicated). A singly-owned `Gc` is already exclusive and
/// returned unchanged; non-container values pass through. Without this, mutsu's
/// historical copy-on-write masking (a shared `Gc` that only *appears*
/// independent because the next mutation reallocated) breaks once whole-
/// container reassignment writes in place (§3): the in-place write would reach
/// the aliased source. Thin wrapper over [`Value::detach_shared_container`]
/// (also used by `is copy` parameter binding).
pub(super) fn detach_shared_container(val: Value) -> Value {
    val.detach_shared_container()
}

/// What `@y = LIST` / `%y = LIST` answers after a store through the variable's
/// `cell`: the array or hash that was assigned to, not `written`, the one built
/// from the list. `.map({ @y = $_, $_ })` collects one `@y` as often as it runs.
// Cost: O(1).
pub(super) fn stored_aggregate(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    written: Value,
) -> Value {
    let stored = cell.load();
    if matches!(stored.view(), ValueView::Array(..) | ValueView::Hash(..)) {
        stored
    } else {
        written
    }
}

/// Store a whole-container reassignment through a `ContainerRef` cell while
/// PRESERVING the inner container's identity: when the cell currently holds
/// an Array/Hash and the new value is the same container kind, copy the new
/// contents into the EXISTING backing `Gc` (via `*_inplace_reassign`) instead
/// of swapping the cell to a fresh pointer. A boxed captured `@a`/`%h`
/// (escape analysis promotes captured+mutated outer containers to cells)
/// whole-reassigned from a nested frame otherwise orphans every by-value
/// holder of the old backing `Gc` (e.g. `%h` captured into a list). Non
/// matching shapes fall back to a plain store.
///
/// Skips the in-place path (falling through to a plain store) when `name`
/// is one of the anonymous container slots (`@__ANON_ARRAY__`,
/// `%__ANON_HASH__`) that every bare `my @ = ...`/`my % = ...` expression
/// declaration shares: each such declaration is a DISTINCT logical
/// variable that merely reuses the slot NAME, so preserving the cell's
/// old backing `Gc` would incorrectly alias two unrelated declarations —
/// exactly the exclusion the sibling in-place-reassign call sites already
/// apply (`vm_var_assign_set_local.rs`'s `is_anon_container`,
/// `vm_exec_dispatch.rs`'s `SetGlobal` handler, `vm_misc_assign.rs`'s
/// array/hash guards). This cell-store path was the one exclusion missed
/// — reachable whenever an anonymous container's declaration is captured
/// into a `ContainerRef` cell (escape analysis promotes a
/// captured-and-mutated outer container to a cell), which silently
/// aliased two sibling `my @ = (^N).map(&callback)` results decoded in
/// separate recursive calls (`CBOR::Simple`'s `decode-array` on a nested
/// indefinite-length array).
pub(super) fn cell_store_preserving_container_identity(
    name: &str,
    arc: &crate::gc::Gc<crate::value::ContainerCell>,
    val: &Value,
) {
    cell_store_keeping_identity(name, arc, CellContents::Shared(val));
}

/// Store what a match gave the variable `name`, which its regex declares
/// (`:my $x = 1;`), into the cell the regex shares with the block around it.
// Cost: as `cell_store_preserving_container_identity`.
pub(crate) fn store_declared_by_regex(
    name: &str,
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    val: &Value,
) {
    cell_store_preserving_container_identity(name, cell, val);
}

/// [`cell_store_preserving_container_identity`] of a value the caller gives
/// up: the entries of a Hash nobody else holds are moved, not copied
/// ([`hash_inplace_refill`]).
// Cost: as `cell_store_preserving_container_identity`, less the copy.
pub(super) fn cell_store_giving_up(
    name: &str,
    arc: &crate::gc::Gc<crate::value::ContainerCell>,
    val: Value,
) {
    cell_store_keeping_identity(name, arc, CellContents::Given(val));
}

/// What a whole-container store puts into a cell.
enum CellContents<'v> {
    /// The caller goes on using the value.
    Shared(&'v Value),
    /// The store may take the value apart.
    Given(Value),
}

impl CellContents<'_> {
    // Cost: O(1).
    fn value(&self) -> &Value {
        match self {
            CellContents::Shared(val) => val,
            CellContents::Given(val) => val,
        }
    }
}

// Cost: see `cell_store_preserving_container_identity`.
fn cell_store_keeping_identity(
    name: &str,
    arc: &crate::gc::Gc<crate::value::ContainerCell>,
    contents: CellContents<'_>,
) {
    let val = contents.value();
    // Only an `@`/`%` variable IS its container. A scalar that holds one
    // (`$e = @a`) is rebound by its next assignment, never written into:
    // `$e = [9]` from a routine must leave `@a` alone (#16888, EEL 0.3's
    // fork copier restoring `$alias = %state`).
    let plain_store = crate::runtime::utils::has_anon_marker(name)
        || !(name.starts_with('@') || name.starts_with('%'));
    // A deferred element token only reaches a by-name store as a `:=` rebind
    // (`$*p := $*p<k>`; a plain `=` reads it through first), so it replaces
    // the cell's contents. Storing *through* a cell that still holds the
    // previous token would materialize that earlier key instead of extending
    // the walk.
    if matches!(val.view(), ValueView::HashEntryRef { .. }) {
        *arc.lock().unwrap() = val.clone();
        return;
    }
    // A `:=`-rebindable `@`/`%` (some routine binds it) holds its container
    // behind a binding cell: the container to fill in place is the one at
    // the end of that chain, not the binding (#17585).
    let value_cell = if plain_store {
        arc.clone()
    } else {
        crate::runtime::Interpreter::value_cell_of(arc)
    };
    // The in-place reassign below overwrites the cell's node with
    // `gc_contents_mut`, which frees the node's old buffer. A reader of
    // that node holds the node's ADR-0068 stripe, not the cell's mutex, so
    // the write must hold the cell's and the node's stripes as every other
    // in-place container writer does; under the mutex alone a concurrent
    // `@a[$i]` read indexed the freed buffer (#18651). Taken before the
    // mutex, in the order every stripe-and-mutex holder uses.
    let _structure = if plain_store {
        None
    } else {
        crate::value::container_lock::ContainerStructGuard::acquire_for_celled(&value_cell)
    };
    let mut inner = value_cell.lock().unwrap();
    let mut old_hash = None;
    let replacement = match (inner.view(), val.view()) {
        (ValueView::Hash(old_gc), ValueView::Hash(new_gc))
            if !plain_store
                && !crate::gc::Gc::ptr_eq(&old_gc, &new_gc)
                // A `Map` is immutable: overwriting its published node in
                // place frees the table under a lock-free reader on
                // another thread (and changes every alias of the Map), so
                // the cell just takes the new value (#17149).
                && old_gc.declared_type.as_deref() != Some("Map") =>
        {
            old_hash = Some(old_gc.clone());
            None
        }
        (ValueView::Array(old_gc, _), ValueView::Array(new_gc, kind))
            if !plain_store && !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) =>
        {
            Some(array_inplace_reassign(&old_gc, &new_gc, kind))
        }
        _ => None,
    };
    if let Some(old_gc) = old_hash {
        *inner = match contents {
            CellContents::Given(val) => hash_inplace_refill(&old_gc, val),
            CellContents::Shared(val) => match val.view() {
                ValueView::Hash(new_gc) => hash_inplace_reassign(&old_gc, &new_gc),
                _ => return,
            },
        };
        return;
    }
    match replacement {
        Some(v) => *inner = v,
        None => {
            drop(inner);
            // A cell holding a `HashEntryRef` deferred token (a boxed
            // `\target` bound to a missing hash key) materializes on first
            // write: `store_through_cell` installs the cell at the token's
            // path before storing, so the hash and the binding stay aliased.
            Value::store_through_cell(arc, val);
        }
    }
}

/// The `Hash` analogue of [`array_inplace_reassign`]. Redirects any
/// self-referencing hash value that pointed at `new_gc` back to `old_gc`.
/// A whole-container assignment's new contents take the destination's
/// element type and declared type when they carry none themselves.
// Cost: O(1).
fn keep_container_type<T: Clone, D: Clone>(
    value_type: &mut Option<T>,
    declared_type: &mut Option<D>,
    old_value_type: &Option<T>,
    old_declared_type: &Option<D>,
) {
    if value_type.is_none() {
        *value_type = old_value_type.clone();
    }
    if declared_type.is_none() {
        *declared_type = old_declared_type.clone();
    }
}

pub(crate) fn hash_inplace_reassign(
    old_gc: &crate::gc::Gc<crate::value::HashData>,
    new_gc: &crate::gc::Gc<crate::value::HashData>,
) -> Value {
    hash_inplace_reassign_inner(old_gc, new_gc, false)
}

/// [`hash_inplace_reassign`] of a value the caller gives up: the entries of a
/// Hash nobody else holds are moved into `old_gc`, not copied (#23857). A
/// `new` that is no Hash comes back as it is.
// Cost: O(n) to look for self-references, n = entries; plus a copy of them
// when `new` is shared.
pub(crate) fn hash_inplace_refill(
    old_gc: &crate::gc::Gc<crate::value::HashData>,
    mut new: Value,
) -> Value {
    let refilled = new.with_hash_mut(|new_gc| {
        if new_gc.strong_count() != 1 {
            return hash_inplace_reassign(old_gc, new_gc);
        }
        let new_ptr = crate::gc::Gc::as_ptr(new_gc) as usize;
        let mut new_data = std::mem::take(new_gc.make_mut());
        // A copy starts without published snapshots; so does this.
        new_data.snapshot_version = Default::default();
        hash_refill_from(old_gc, new_data, new_ptr, false)
    });
    refilled.unwrap_or(new)
}

fn hash_inplace_reassign_inner(
    old_gc: &crate::gc::Gc<crate::value::HashData>,
    new_gc: &crate::gc::Gc<crate::value::HashData>,
    inherit_meta: bool,
) -> Value {
    let new_ptr = crate::gc::Gc::as_ptr(new_gc) as usize;
    // As for arrays.
    let source = ContainerStructGuard::acquire(new_ptr);
    let new_data = (**new_gc).clone();
    drop(source);
    hash_refill_from(old_gc, new_data, new_ptr, inherit_meta)
}

/// Make `new_data`, the contents of the node at `new_ptr`, those of `old_gc`.
// Cost: O(n), n = entries.
fn hash_refill_from(
    old_gc: &crate::gc::Gc<crate::value::HashData>,
    mut new_data: crate::value::HashData,
    new_ptr: usize,
    inherit_meta: bool,
) -> Value {
    let target = ContainerStructGuard::acquire(crate::gc::Gc::as_ptr(old_gc) as usize);
    if inherit_meta {
        new_data.value_type = new_data.value_type.or_else(|| old_gc.value_type.clone());
        new_data.key_type = new_data.key_type.or_else(|| old_gc.key_type.clone());
        new_data.declared_type = new_data
            .declared_type
            .or_else(|| old_gc.declared_type.clone());
        new_data.default = new_data.default.or_else(|| old_gc.default.clone());
        new_data.descriptor_name = new_data
            .descriptor_name
            .or_else(|| old_gc.descriptor_name.clone());
    } else {
        // As for arrays: the destination keeps its own descriptor, and
        // its key/value type when the new contents carry none (an object
        // hash `%h{Any}` bound to a parameter, ADR-12529 slice 55).
        new_data.descriptor_name = old_gc.descriptor_name.clone();
        if new_data.key_type.is_none() {
            new_data.key_type = old_gc.key_type.clone();
        }
        keep_container_type(
            &mut new_data.value_type,
            &mut new_data.declared_type,
            &old_gc.value_type,
            &old_gc.declared_type,
        );
    }
    for v in new_data.map.values_mut() {
        if let ValueView::Hash(inner) = v.view()
            && crate::gc::Gc::as_ptr(&inner) as usize == new_ptr
        {
            *v = Value::hash_with_data(old_gc.clone());
        }
    }
    // The refill is the same object: it keeps the container's identity,
    // and the roles `does` composed onto it (ADR-20967), which the fresh
    // contents do not carry (#21619).
    new_data.which_id.inherit(&old_gc.which_id);
    new_data.composition = old_gc.composition.copy_for_clone();
    // SAFETY: as above — single audited aliased in-place write.
    let old_data = unsafe { std::mem::replace(crate::value::gc_contents_mut(old_gc), new_data) };
    drop(target);
    drop(old_data);
    Value::hash_with_data(old_gc.clone())
}

impl crate::runtime::type_state::TypeState {
    pub(super) fn delegated_mixin_attr_key(
        &self,
        mixins: &crate::value::MixinOverrides,
        method_name: &str,
    ) -> Option<String> {
        self.delegated_role_attr_key_from_mixins(mixins, method_name)
    }
}

/// Whether a subscript is a `WhateverCode` (`*-1`) or a list with one in it.
// Cost: O(k), k = indices of a list.
pub(crate) fn index_has_code(index: &Value) -> bool {
    match index.view() {
        ValueView::Sub(_) => true,
        ValueView::Array(items, _) => items.iter().any(|i| matches!(i.view(), ValueView::Sub(_))),
        _ => false,
    }
}
