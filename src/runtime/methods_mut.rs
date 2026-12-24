use super::*;
use crate::symbol::Symbol;
use crate::value::AttrMap;
use crate::value::ValueMap;

impl Interpreter {







    pub(crate) fn normalize_push_unshift_args(args: Vec<Value>) -> Vec<Value> {
        args.into_iter()
            .flat_map(|arg| match arg.view() {
                ValueView::Slip(items) => items
                    .iter()
                    .cloned()
                    .map(normalize_push_unshift_arg)
                    .collect::<Vec<_>>(),
                _ => vec![normalize_push_unshift_arg(arg)],
            })
            .collect()
    }




    pub(crate) fn value_to_non_negative_i64(value: &Value) -> Option<i64> {
        match value.view() {
            ValueView::Int(i) => Some(i),
            ValueView::Num(f) => Some(f as i64),
            ValueView::BigInt(i) => num_traits::ToPrimitive::to_i64(i.as_ref()),
            _ => None,
        }
    }

    /// The name of an env variable bound to the array node `needle`, for an
    /// error message that reports the variable (a failed element type check);
    /// empty when no binding holds it. Only error paths call this. A binding
    /// held in a shared `ContainerRef` cell (every escaping-captured container
    /// has one, ADR-16595) is matched through the cell.
    // Cost: O(v), v = env bindings.
    pub(crate) fn array_binding_name(
        &self,
        needle: &crate::gc::Gc<crate::value::ArrayData>,
    ) -> String {
        self.env
            .iter()
            .find_map(|(name, bound)| match bound.deref_container().view() {
                ValueView::Array(existing, ..) if crate::gc::Gc::ptr_eq(&existing, needle) => {
                    Some(name.resolve().to_string())
                }
                _ => None,
            })
            .unwrap_or_default()
    }

    /// The hash twin of [`Self::array_binding_name`].
    // Cost: O(n), n = env entries.
    pub(crate) fn hash_binding_name(
        &self,
        needle: &crate::gc::Gc<crate::value::HashData>,
    ) -> String {
        self.env
            .iter()
            .find_map(|(name, bound)| match bound.deref_container().view() {
                ValueView::Hash(existing) if crate::gc::Gc::ptr_eq(&existing, needle) => {
                    Some(name.resolve().to_string())
                }
                _ => None,
            })
            .unwrap_or_default()
    }

    pub(crate) fn overwrite_array_bindings_by_identity(
        &mut self,
        needle: &crate::gc::Gc<crate::value::ArrayData>,
        replacement: Value,
    ) {
        // ADR-0039 slice 2: copy the replacement's contents into `needle`
        // ITSELF first, so every holder of that node observes the element
        // write — a local slot, a by-value capture, a `:=` alias — not just the
        // `env` keys the by-name sweep below can see. The sweep still runs, to
        // give each env entry the replacement's array KIND and to reach any
        // holder that has already moved off this node; but it is no longer the
        // only route, which is what `$h.bag[2] = 'x'` needed: the mutation
        // replaced `env`'s `@alias` while the binding's own slot kept the
        // original node (`t/attribute-accessor-container-identity.t` 5/7).
        let replacement = match replacement.view() {
            ValueView::Array(new_gc, kind) if !crate::gc::Gc::ptr_eq(needle, &new_gc) => {
                Self::array_inplace_reassign_inheriting_meta(needle, &new_gc, kind)
            }
            _ => replacement,
        };
        let mut keys: Vec<Symbol> = Vec::new();
        // Slice 2a: a `=`-array-shared scalar (`my $n = @z`) holds the array
        // inside a shared `ContainerRef` cell, so its inner Arc — not the
        // variable's own value — matches `needle`. Write the replacement THROUGH
        // the cell (never replace the var's value, which would sever the share)
        // so every alias of the cell observes the element write.
        let mut cells: Vec<crate::gc::Gc<crate::value::ContainerCell>> = Vec::new();
        for (name, value) in self.env.iter() {
            // A scalar leaf or a lazy Match (`$/`) holds no array; skip it on
            // its tag, since `view()` would materialize the Match (#12917).
            if value.is_scalar_leaf() || value.is_lazy_match_value() {
                continue;
            }
            match value.view() {
                ValueView::Array(existing, ..) if crate::gc::Gc::ptr_eq(&existing, needle) => {
                    keys.push(*name);
                }
                ValueView::ContainerRef(cell) => {
                    if let ValueView::Array(existing, ..) = cell.lock().unwrap().view()
                        && crate::gc::Gc::ptr_eq(&existing, needle)
                    {
                        cells.push(cell.clone());
                    }
                }
                _ => {}
            }
        }
        for key in keys {
            // Slice F (env<->locals coherence): this writes the replacement into
            // `env` by name, but the caller's local slot still holds the old Arc.
            // Record the name so the call-site `apply_pending_rw_writeback` drains
            // it into the local slot — otherwise a mutation through a Pair value
            // (`$p = ($a => $a); $p.value[0] = x`) updates `env` `$a` but leaves
            // the locals `$a` stale without the reverse pull.
            self.coherence.pending_rw_writeback_sources
                .push(key.resolve().to_string());
            self.env.insert_sym(key, replacement.clone());
        }
        for cell in cells {
            cell.store(replacement.clone());
        }
    }

    pub(crate) fn overwrite_hash_bindings_by_identity(
        &mut self,
        needle: &crate::gc::Gc<crate::value::HashData>,
        replacement: Value,
    ) {
        // ADR-0039 slice 2 — see the array counterpart above.
        let replacement = match replacement.view() {
            ValueView::Hash(new_gc) if !crate::gc::Gc::ptr_eq(needle, &new_gc) => {
                Self::hash_inplace_reassign_inheriting_meta(needle, &new_gc)
            }
            _ => replacement,
        };
        let mut keys: Vec<Symbol> = Vec::new();
        let mut cells: Vec<crate::gc::Gc<crate::value::ContainerCell>> = Vec::new();
        for (name, value) in self.env.iter() {
            match value.view() {
                ValueView::Hash(existing) if crate::gc::Gc::ptr_eq(&existing, needle) => {
                    keys.push(*name);
                }
                ValueView::ContainerRef(cell) => {
                    if let ValueView::Hash(existing) = cell.lock().unwrap().view()
                        && crate::gc::Gc::ptr_eq(&existing, needle)
                    {
                        cells.push(cell.clone());
                    }
                }
                _ => {}
            }
        }
        for key in keys {
            // Slice F (env<->locals coherence): see the array counterpart above.
            self.coherence.pending_rw_writeback_sources
                .push(key.resolve().to_string());
            self.env.insert_sym(key, replacement.clone());
        }
        for cell in cells {
            cell.store(replacement.clone());
        }
    }

    /// Find all Instance values in the env whose attributes contain an array
    /// with the same Arc pointer as `needle`, and replace that attribute with
    /// `replacement`. This handles clone semantics where multiple instances
    /// share the same array container.
    pub(crate) fn propagate_shared_array_in_instances(
        &mut self,
        needle: &crate::gc::Gc<crate::value::ArrayData>,
        replacement: &Value,
    ) {
        let mut updates: Vec<(Symbol, Symbol)> = Vec::new();
        for (var_name, value) in self.env.iter() {
            if let ValueView::Instance { attributes, .. } = value.view() {
                for (attr_key, attr_val) in attributes.as_map().iter() {
                    if let ValueView::Array(arc, ..) = attr_val.view()
                        && crate::gc::Gc::ptr_eq(&arc, needle)
                    {
                        updates.push((*var_name, *attr_key));
                    }
                }
            }
        }
        for (var_name, attr_key) in updates {
            if let Some(ValueView::Instance { attributes, .. }) =
                self.env.get_sym(var_name).map(Value::view)
            {
                // The env binding shares this instance's live cell, so the in-place
                // insert is visible without rebuilding/re-inserting the value.
                attributes.insert(attr_key, replacement.clone());
            }
        }
    }

    /// Same as `propagate_shared_array_in_instances` but for Hash attributes.
    pub(crate) fn propagate_shared_hash_in_instances(
        &mut self,
        needle: &crate::gc::Gc<crate::value::HashData>,
        replacement: &Value,
    ) {
        let mut updates: Vec<(Symbol, Symbol)> = Vec::new();
        for (var_name, value) in self.env.iter() {
            if let ValueView::Instance { attributes, .. } = value.view() {
                for (attr_key, attr_val) in attributes.as_map().iter() {
                    if let ValueView::Hash(arc) = attr_val.view()
                        && crate::gc::Gc::ptr_eq(&arc, needle)
                    {
                        updates.push((*var_name, *attr_key));
                    }
                }
            }
        }
        for (var_name, attr_key) in updates {
            if let Some(ValueView::Instance { attributes, .. }) =
                self.env.get_sym(var_name).map(Value::view)
            {
                // Shared live cell — in-place insert is visible to the env binding.
                attributes.insert(attr_key, replacement.clone());
            }
        }
    }

    pub(crate) fn propagate_mixin_update_by_arc(
        &mut self,
        old_mixins: &crate::gc::Gc<crate::value::MixinOverrides>,
        new_mixin: &Value,
    ) {
        // Update top-level env bindings
        let top_keys: Vec<Symbol> = self
            .env
            .iter()
            .filter_map(|(sym, val)| match val.view() {
                ValueView::Mixin(_, existing_mixins)
                    if crate::gc::Gc::ptr_eq(existing_mixins, old_mixins) =>
                {
                    Some(*sym)
                }
                _ => None,
            })
            .collect();
        for key in top_keys {
            self.env.insert_sym(key, new_mixin.clone());
        }
        // Update captured envs inside Sub/Block values stored in the env
        let sub_keys: Vec<Symbol> = self
            .env
            .iter()
            .filter_map(|(sym, val)| {
                if let ValueView::Sub(_) = val.view() {
                    Some(*sym)
                } else {
                    None
                }
            })
            .collect();
        for key in sub_keys {
            if let Some(ValueView::Sub(data)) = self.env.get_sym(key).map(Value::view) {
                let sub_data = data.clone();
                let closure_keys: Vec<Symbol> = sub_data
                    .env
                    .iter()
                    .filter_map(|(sym, val)| match val.view() {
                        ValueView::Mixin(_, existing_mixins)
                            if crate::gc::Gc::ptr_eq(existing_mixins, old_mixins) =>
                        {
                            Some(*sym)
                        }
                        _ => None,
                    })
                    .collect();
                if !closure_keys.is_empty()
                    && let Some(sub_val) = self.env.get_mut_sym(key)
                {
                    sub_val.with_sub_mut(|data_arc| {
                        let data_mut = crate::gc::Gc::make_mut(data_arc);
                        for closure_key in closure_keys {
                            data_mut.env.insert_sym(closure_key, new_mixin.clone());
                        }
                    });
                }
            }
        }
        // Also update wrappers in wrap_chains that captured the old mixin
        if !crate::value::RoutineCell::any_wrapped() {
            return;
        }
        let cells: Vec<crate::value::RoutineCell> =
            self.dispatch.wraps.read().wrapped_cells.values().cloned().collect();
        for cell in cells {
            cell.edit_wrappers(|chain| {
                for (_handle_id, wrapper) in chain.iter_mut() {
                    update_mixin_in_sub(old_mixins, new_mixin, wrapper);
                }
            });
        }
        self.dispatch.write_wraps(|wraps| {
            for wrapper in wraps.handle_routines.values_mut() {
                update_mixin_in_sub(old_mixins, new_mixin, wrapper);
            }
        });
    }

}

fn apply_hash_assignment_entry(updated: &mut ValueMap, item: Value) -> bool {
    let item = item.into_descalarized();
    match item.view() {
        ValueView::Pair(key, boxed) => {
            updated.insert(key.clone(), boxed.clone());
            true
        }
        ValueView::ValuePair(key, boxed) => {
            updated.insert(key.to_string_value(), boxed.clone());
            true
        }
        ValueView::Hash(map) => {
            updated.extend(map.map.clone());
            true
        }
        _ => false,
    }
}

fn normalize_hash_like_assignment(existing_hash: ValueMap, value: Value) -> Value {
    let normalized_value = value.into_descalarized();
    match normalized_value.view() {
        ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Hash(..) => {
            let mut updated = existing_hash;
            let _ = apply_hash_assignment_entry(&mut updated, normalized_value.clone());
            Value::hash(updated)
        }
        ValueView::Array(items, _) => {
            let mut updated = existing_hash;
            let mut iter = items.iter().cloned();
            if let Some(first) = iter.next()
                && !apply_hash_assignment_entry(&mut updated, first)
            {
                // Preserve existing hash when comma assignment returns [<hash>, <pair>].
            }
            for item in iter {
                if !apply_hash_assignment_entry(&mut updated, item) {
                    return Value::array_with_kind(items.clone(), ArrayKind::List);
                }
            }
            Value::hash(updated)
        }
        ValueView::Seq(_) | ValueView::Slip(_) => {
            let items = crate::runtime::utils::value_to_list(&normalized_value);
            let mut updated = existing_hash;
            let mut iter = items.iter().cloned();
            if let Some(first) = iter.next()
                && !apply_hash_assignment_entry(&mut updated, first)
            {
                // Preserve existing hash when comma assignment returns [<hash>, <pair>].
            }
            for item in iter {
                if !apply_hash_assignment_entry(&mut updated, item) {
                    return Value::array_with_kind(
                        crate::value::Value::array_arc(items.clone()),
                        ArrayKind::List,
                    );
                }
            }
            Value::hash(updated)
        }
        _ => normalized_value.clone(),
    }
}

pub(crate) fn normalize_rw_accessor_assignment(
    current: Option<Value>,
    value: Value,
    preserve_hash_entries: bool,
    attr_sigil: char,
) -> Value {
    // A `$`-sigil accessor REBINDS on assignment: whatever the attribute
    // currently holds (even a real Array/Hash object, e.g. from a
    // `has $.x is rw = [...]` default, or an earlier `.x = [...]`
    // store) is irrelevant to what `.x = newval` stores next. Only
    // `@`/`%` sigils flow an assignment INTO the existing container,
    // preserving its identity and `is default(...)` -- matching plain
    // Raku container semantics (`my $x = [1,2,3]; $x = <a b>` rebinds
    // `$x` outright; `my @a = 1,2,3; @a = <a b>` assigns into `@a`).
    // Without this gate, a scalar attribute whose CURRENT value merely
    // happens to be an Array/Hash silently coerced every later
    // assignment (including a `.=` coercion's own result) back into
    // that shape -- `has $.x is rw; .x = [...]; .x .= Hash` produced an
    // Array of the Hash's pairs instead of the Hash itself (#9005).
    if !matches!(attr_sigil, '@' | '%') {
        return value;
    }
    let force_hash_context = attr_sigil == '%';
    let current = current.map(Value::into_descalarized);
    if force_hash_context && !preserve_hash_entries {
        let value = value.into_descalarized();
        let source = value.clone();
        let result = match value.view() {
            ValueView::Hash(_) => value,
            ValueView::Array(items, _)
                if items.iter().any(|item| {
                    !matches!(
                        item.descalarize().view(),
                        ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Hash(..)
                    )
                }) =>
            {
                // Hash.STORE list-contextualizes a flat alternating list as
                // key/value pairs. Build it directly so a Nil value remains
                // Nil until the target container's default-decay step below.
                let mut map = ValueMap::default();
                let mut iter = items.iter().cloned();
                while let Some(key) = iter.next() {
                    let val = iter.next().unwrap_or(Value::NIL);
                    map.insert(key.into_descalarized().to_string_value(), val);
                }
                Value::hash(map)
            }
            _ => normalize_hash_like_assignment(ValueMap::default(), value),
        };
        // An object-hash attribute keeps the assigned key objects.
        let result = match current.as_ref().map(Value::view) {
            Some(ValueView::Hash(h)) if h.key_type.is_some() => {
                let key_type = h.key_type.clone().unwrap_or_default();
                super::object_hash_assign::retag_assigned_object_hash(
                    result, &source, &key_type,
                )
            }
            _ => result,
        };
        return carry_container_default(current.as_ref(), result);
    }
    match current.as_ref().map(Value::view) {
        Some(ValueView::Hash(_)) if !preserve_hash_entries => {
            let value = value.into_descalarized();
            let result = if matches!(value.view(), ValueView::Hash(_)) {
                value
            } else {
                normalize_hash_like_assignment(ValueMap::default(), value)
            };
            carry_container_default(current.as_ref(), result)
        }
        Some(ValueView::Hash(existing_hash)) => {
            // The existing container's `is default(...)` is carried onto
            // the result by `carry_container_default` below, so a
            // whole-hash rw-accessor writeback (`$o.h<k> = v`, which
            // round-trips the whole hash) does not strip the element
            // default.
            // Carry the object-hash `original_keys` from BOTH
            // sides of the merge: the store keys are `.WHICH` strings, and
            // losing the key objects would make the later re-tag treat
            // them as raw Str keys and double-encode them.
            let mut merged_orig = existing_hash.original_keys.clone().unwrap_or_default();
            if let ValueView::Hash(new_hash) = value.descalarize().view()
                && let Some(ref new_orig) = new_hash.original_keys
            {
                merged_orig.extend(new_orig.clone());
            }
            let mut result = carry_container_default(
                current.as_ref(),
                normalize_hash_like_assignment(existing_hash.map.clone(), value),
            );
            if !merged_orig.is_empty() {
                result.with_hash_mut(|arc| {
                    if arc.original_keys.is_none() {
                        crate::gc::Gc::make_mut(arc).original_keys = Some(merged_orig);
                    }
                });
            }
            result
        }
        Some(ValueView::Array(existing_items, _)) => {
            let result = match existing_items.default.as_deref() {
                // `@attr = Nil` is a one-element *list* assignment whose
                // single `Nil` element resets to the owning container's
                // own default (raku: `[42]`). `coerce_to_array` is
                // deliberately type-blind and hardcodes `Any` for a `Nil`
                // RHS, which is only correct when no default is declared.
                Some(def) if value.is_nil() => Value::real_array(vec![def.clone()]),
                _ => match value.view() {
                    ValueView::Seq(items) => Value::real_array(
                        items
                            .iter()
                            .cloned()
                            .map(Value::itemize_for_element_store)
                            .collect(),
                    ),
                    ValueView::Slip(items) => Value::real_array(
                        items
                            .iter()
                            .cloned()
                            .map(Value::itemize_for_element_store)
                            .collect(),
                    ),
                    _ => crate::runtime::utils::coerce_to_array(value),
                },
            };
            carry_container_default(current.as_ref(), result)
        }
        _ => value,
    }
}

/// Raku's `=` assigns *into* an existing `Array`/`Hash` container, so the
/// container's own `is default(...)` survives a whole-container
/// assignment through an rw accessor (`$o.a = <x y>; $o.a[10]` still
/// yields the default). `coerce_to_array` /
/// `normalize_hash_like_assignment` build a fresh container out of the
/// RHS alone and cannot know about the old one, so re-attach the
/// outgoing container's embedded default here. Only fills a hole: an RHS
/// that carries its own `is default(...)` keeps it.
fn carry_container_default(current: Option<&Value>, mut result: Value) -> Value {
    let existing_default = match current.map(Value::view) {
        Some(ValueView::Array(items, _)) => items.default.clone(),
        Some(ValueView::Hash(items)) => items.default.clone(),
        _ => None,
    };
    let Some(def) = existing_default else {
        return result;
    };
    let tagged = result
        .with_array_mut(|items, _kind| {
            let data = crate::gc::Gc::make_mut(items);
            if data.default.is_none() {
                data.default = Some(def.clone());
            }
        })
        .is_some();
    if !tagged {
        result.with_hash_mut(|items| {
            let data = crate::gc::Gc::make_mut(items);
            if data.default.is_none() {
                data.default = Some(def.clone());
            }
        });
    }
    result
}

/// ADR-0040 slice 1: this used to STRIP an incoming Scalar wrapper /
/// itemized-Array kind on the way into push/unshift, because mutsu did
/// not itemize at the store and any incoming itemization was thus a
/// leftover to discard. Under the store-side model that is exactly
/// backwards: an aggregate handed to push/unshift as a single element
/// (the one-arg rule) must become the STORED element's itemization, so
/// this now itemizes instead of stripping — the one counter-current the
/// ADR names (§2 part 3).
fn normalize_push_unshift_arg(arg: Value) -> Value {
    // `push`/`unshift` COPY: raku stores the pushed value, never the
    // container it was read out of. Only a *bind* aliases. The argument can
    // be a first-class element cell whenever it came from a read that does
    // not decontainerize — a method return, most visibly `.value` on a Pair
    // that carries an element container (ADR-0036) — and storing that cell
    // would make every later write to the source rewrite the pushed
    // element. Pinned by `t/pairs-element-container.t`.
    arg.into_deref().itemize_for_element_store()
}

pub(crate) fn normalize_incdec_source_for_mut(value: Value) -> Value {
    match value.view() {
        ValueView::Nil => Value::int(0),
        ValueView::Package(name) => match name.as_str() {
            "Num" | "num" => Value::num(0.0),
            "Rat" => crate::value::make_rat(0, 1),
            "Complex" => Value::complex(0.0, 0.0),
            _ => Value::int(0),
        },
        _ => value,
    }
}

/// `.=succ`'s new value -- the same routine as `.succ` and `++`
/// (`builtins::value_succ`, ADR-0118).
pub(crate) fn increment_mut_target_value(value: &Value) -> Value {
    crate::builtins::value_succ(value).unwrap_or_else(|| Value::int(1))
}

/// `.=pred`'s new value -- the same routine as `.pred` and `--`.
pub(crate) fn decrement_mut_target_value(value: &Value) -> Value {
    crate::builtins::value_pred(value).unwrap_or_else(|| Value::int(-1))
}

fn update_mixin_in_sub(
    old_mixins: &crate::gc::Gc<crate::value::MixinOverrides>,
    new_mixin: &Value,
    sub_val: &mut Value,
) {
    sub_val.with_sub_mut(|data_arc| {
        let closure_keys: Vec<Symbol> = data_arc
            .env
            .iter()
            .filter_map(|(sym, val)| match val.view() {
                ValueView::Mixin(_, existing_mixins)
                    if crate::gc::Gc::ptr_eq(existing_mixins, old_mixins) =>
                {
                    Some(*sym)
                }
                _ => None,
            })
            .collect();
        if !closure_keys.is_empty() {
            let data_mut = crate::gc::Gc::make_mut(data_arc);
            for key in closure_keys {
                data_mut.env.insert_sym(key, new_mixin.clone());
            }
        }
    });
}

impl crate::runtime::type_state::TypeState {
    /// The class in `class_name`'s MRO (most-derived first) that *locally*
    /// declares `attr`. For a same-named attribute redeclared in a child, this is
    /// the child; the instance's bare attribute key mirrors this class's value
    /// (what a public `$.attr` accessor reads). Returns `None` if undeclared.
    fn most_derived_attr_declarer(&mut self, class_name: &str, attr: &str) -> Option<String> {
        let mro = self.class_mro(class_name);
        for cn in mro.iter() {
            if let Some(cd) = self.registry().classes.get(cn.as_str())
                && cd.attributes.iter().any(|a| a.name == attr)
            {
                return Some(cn.resolve());
            }
        }
        None
    }

    /// Write `value` for a class-qualified attribute assignment (`$o.C::attr = …`).
    /// When `attr` is stored per-class (a same-named attribute redeclared across
    /// the hierarchy, so the instance carries `"C\0attr"` keys), target the
    /// qualifier's own key so sibling classes' copies are untouched, and keep the
    /// bare key in sync only when `qualifier` is the most-derived declarer (the
    /// bare key is what the public `$.attr` accessor reads). Otherwise (the common
    /// single-class case, no qualified key) fall back to the bare key as before.
    // Cost: O(m), m = MRO length, plus one copy of the key.
    pub(crate) fn store_qualified_attr(
        &mut self,
        updated: &mut AttrMap,
        instance_class: &str,
        qualifier: &str,
        attr: &str,
        value: Value,
    ) {
        let Some(key) = self.qualified_attr_key(updated, qualifier, attr) else {
            updated.insert(attr.to_string(), value);
            return;
        };
        let owner_is_most_derived = self
            .most_derived_attr_declarer(instance_class, attr)
            .is_some_and(|owner| key.strip_prefix(owner.as_str()).is_some_and(|k| k.starts_with('\0')));
        updated.insert(key, value.clone());
        if owner_is_most_derived {
            updated.insert(attr.to_string(), value);
        }
    }

    /// The per-class storage key of the attribute `attr` that `qualifier`
    /// declares or inherits, when the instance keeps one (a same-named
    /// attribute redeclared along the hierarchy).
    // Cost: O(m), m = MRO length of `qualifier`, plus one copy of the key.
    pub(crate) fn qualified_attr_key(
        &mut self,
        attrs: &AttrMap,
        qualifier: &str,
        attr: &str,
    ) -> Option<String> {
        let owner = self.most_derived_attr_declarer(qualifier, attr)?;
        ["", "$", "@", "%", "&"]
            .iter()
            .map(|sigil| format!("{owner}\0{sigil}{attr}"))
            .find(|key| attrs.contains_key(key))
    }
}
