use super::*;
use crate::value::ValueMap;
use crate::value::types::is_stash_class_name;

impl Interpreter {
    /// Rich :exists adverb handler supporting negation, parameterized arg,
    /// zen slice, and secondary adverbs (:kv, :!kv, :p, :!p, :!v).
    // Cost: O(1) for a single index (bounds check plus hole probe); O(k) for a slice,
    // k = indices; O(j) for a Junction key, j = eigenstates.
    pub(super) fn exec_exists_index_adv_op(
        &mut self,
        flags: u32,
        array_var_name: Option<String>,
    ) -> Result<(), crate::value::RuntimeError> {
        let negated_flag = flags & 1 != 0;
        let has_arg = flags & 2 != 0;
        let is_zen = flags & 4 != 0;
        let adverb_bits = (flags >> 4) & 0xF;
        let kind = SubscriptKind::from_flags(flags);

        // Pop arg if present (it's on top of stack)
        let arg_val = if has_arg {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };

        // An `is rw` accessor answers a Proxy (`.col<k>:exists`, Red's JSON
        // column): the subscripted object is what it FETCHes.
        if !is_zen && self.stack.len() >= 2 {
            let n = self.stack.len();
            if self.stack[n - 2].is_proxy_value() {
                let proxy = self.stack[n - 2].clone();
                self.stack[n - 2] = self.auto_fetch_proxy(&proxy)?;
            }
            // A lazy-tailed array reifies the indices asked about
            // (ADR-19760).
            let (target, index) = (self.stack[n - 2].clone(), self.stack[n - 1].clone());
            self.reify_array_for_index(&target, &index)?;
        }

        // Determine effective negation
        let effective_negated = if has_arg {
            !arg_val.truthy() // falsy arg => negate
        } else {
            negated_flag
        };

        // A user `postcircumfix` candidate takes `:exists` itself (#14538).
        if !is_zen && adverb_bits == 0 && kind != SubscriptKind::Unknown && self.stack.len() >= 2 {
            let n = self.stack.len();
            let (target, index) = (self.stack[n - 2].clone(), self.stack[n - 1].clone());
            if let Some(answer) = self.user_postcircumfix_for_exists_delete(
                &target,
                &index,
                "exists",
                !effective_negated,
                kind == SubscriptKind::Positional,
            )? {
                self.stack.truncate(n - 2);
                self.stack.push(answer);
                return Ok(());
            }
        }

        // A `[ ]` subscript addresses the element its `Int` names, and an object
        // with its own `EXISTS-POS` is handed that `Int` (`@o[1.2]:exists` calls
        // `EXISTS-POS(1)`, #15996). A user `postcircumfix:<[ ]>` has already had
        // the raw index above.
        // The key-returning forms (`:exists:kv`, `:k`, `:p`) keep the index as
        // written: `@a[1.7]:exists:kv` answers `(1.7, True)`.
        if !is_zen
            && adverb_bits == 0
            && kind == SubscriptKind::Positional
            && let Some(index) = self.stack.last_mut()
        {
            *index = Self::positional_index_as_int(index.clone());
        }

        // Check for invalid adverb combos — die at runtime
        match adverb_bits {
            6 | 7 => {
                // InvalidK, InvalidNotK
                return Err(crate::value::RuntimeError::new(
                    "Unsupported combination of :exists and :k adverbs".to_string(),
                ));
            }
            8 => {
                // InvalidV
                return Err(crate::value::RuntimeError::new(
                    "Unsupported combination of :exists and :v adverbs".to_string(),
                ));
            }
            _ => {}
        }

        // Plain :exists returns a Bool, even when a Junction key threads the
        // lookup. Apply the ordinary existence check to each eigenstate and
        // collapse using the Junction's own Bool rule. Secondary adverbs keep
        // their key/value result shape and are handled below.
        if !is_zen
            && adverb_bits == 0
            && self.stack.len() >= 2
            && let ValueView::Junction {
                kind: junction_kind,
                values,
            } = self.stack[self.stack.len() - 1].view()
        {
            let values = values.to_vec();
            let target = self.stack[self.stack.len() - 2].clone();
            self.stack.truncate(self.stack.len() - 2);
            let mut results = Vec::with_capacity(values.len());
            for key in values {
                self.stack.push(target.clone());
                self.stack.push(key);
                // Negation belongs to the final Bool, after Junction
                // collapse; `:!exists` on `any(hit, miss)` is False.
                self.exec_exists_index_adv_op(flags & !3, array_var_name.clone())?;
                results.push(self.stack.pop().unwrap_or(Value::FALSE));
            }
            self.stack.push(Value::truth(
                Value::junction(junction_kind, results).truthy() ^ effective_negated,
            ));
            return Ok(());
        }

        // A shaped hash (#19283) takes a key prefix (`%h<a>:exists`) as every
        // entry under it.
        if !is_zen && adverb_bits == 0 && self.stack.len() >= 2 {
            let n = self.stack.len();
            let (target, index) = (self.stack[n - 2].clone(), self.stack[n - 1].clone());
            let parts = Self::shaped_hash_parts(&index);
            if let Some(list) = self.shaped_hash_prefix_op(
                &target,
                &parts,
                crate::runtime::methods_shaped_hash::PrefixOp::Exists {
                    negated: effective_negated,
                },
            )? {
                self.stack.truncate(n - 2);
                self.stack.push(list);
                return Ok(());
            }
        }

        // Whether the *index form* is a slice (list, Range, zen, `*`), as opposed
        // to a single index. It is the form that decides the result shape, not
        // how many indices the form happened to produce: `@a[0,]:exists` and
        // `@a[0..0]:exists` are one-element slices and answer `(True,)`, while
        // `@a[0]:exists` and `@a[(0)]:exists` answer a bare `True`. Counting
        // indices instead collapsed every one-element slice to a scalar.
        let index_is_slice;
        let (target, indices) = if is_zen {
            index_is_slice = true;
            let target = self.stack.pop().unwrap_or(Value::NIL);
            Self::throw_if_failure(&target)?;
            let len = match target.view() {
                ValueView::Array(items, ..) => items.len(),
                _ => 0,
            };
            let idxs: Vec<i64> = (0..len as i64).collect();
            (target, idxs)
        } else {
            let mut idx = self.stack.pop().unwrap_or(Value::NIL);
            Self::throw_if_failure(&idx)?;
            // An *itemized* list subscript (`@a[$(7,8,9)]:exists`) is a SINGLE
            // subscript, not a slice. Only a POSITIONAL one numifies (to its
            // `.Int`, the element count); a HASH subscript keeps the value
            // itself as the key, so `%c{$(1, 2)}:exists` asks about the key the
            // matching `%c{$(1, 2)} = …` wrote.
            if kind == SubscriptKind::Positional {
                match idx.view() {
                    ValueView::Array(items, crate::value::ArrayKind::ItemList) => {
                        idx = Value::int(items.len() as i64);
                    }
                    ValueView::Scalar(inner)
                        if inner.is_range() || matches!(inner.view(), ValueView::Array(..)) =>
                    {
                        idx = Value::int(crate::runtime::utils::value_to_list(inner).len() as i64);
                    }
                    _ => {}
                }
            } else if matches!(
                idx.view(),
                ValueView::Array(
                    _,
                    crate::value::ArrayKind::ItemList | crate::value::ArrayKind::ItemArray
                )
            ) {
                // A hash subscript keeps the itemized value as ONE key. Wrapped
                // in a `Scalar` so the slice machinery below — which matches on
                // `ValueView::Array` regardless of `ArrayKind` — leaves it
                // alone and it reaches the single-key tail, where it
                // stringifies to `"1 2"`, the key the matching write stored.
                idx = Value::scalar(idx.clone());
            }
            // A Range index is a *slice* index, exactly like a list one: it names
            // one index (or key) per element and gets one answer per element.
            // Expanding it here, above every target dispatch, is what makes that
            // true for all of them at once -- Array, Hash, Set, Bag, Mix, Stash,
            // Instance -- instead of adding a Range arm per target kind. Without
            // it a Range fell through to the single-key tail, was stringified
            // ("0..1") and looked up as one key, so `@a[0..1]:exists` answered a
            // single False. The value adverbs never had the bug because
            // `nested_index_elements` (which they go through) expands a Range the
            // same way.
            let idx_from_range = !is_zen && idx.is_range();
            if idx_from_range {
                idx = Value::array(crate::runtime::utils::value_to_list(&idx));
            }
            let target = self.stack.pop().unwrap_or(Value::NIL);
            Self::throw_if_failure(&target)?;
            // Resolve slot refs and Scalar containers to the underlying value,
            // like every subscript READ does (vm_var_index_ops): a chained
            // `@in[0]{$key}:exists` pops the element as an itemized (`$%(...)`)
            // hash — a Scalar wrapper — which no target arm below matched, so
            // the lookup always answered False (Text::CSV's csv(key => ...)
            // died with error 4001 on data whose key existed).
            let target = match target.view() {
                ValueView::HashEntryRef { .. } => target.hash_entry_read(),
                ValueView::Scalar(inner) => inner.clone(),
                ValueView::ContainerRef(_) => target.deref_container(),
                _ => target,
            };
            // A finite `Seq` answers a positional `:exists` from its cache, as
            // its plain `[ ]` read does (`$seq[1]:exists`, Iter::Able's
            // `how[$idx]:exists` with a Seq filler).
            let target = match target.view() {
                ValueView::Seq(body) if kind == SubscriptKind::Positional && !body.is_lazy() => {
                    Value::array_with_kind(
                        Value::array_arc(body.to_vec()),
                        crate::value::ArrayKind::List,
                    )
                }
                _ => target,
            };
            if kind != SubscriptKind::Positional {
                idx = self.prepare_hash_subscript_index(&target, idx)?;
            }
            // A nested single-dim slice (`@a[(3, (30, (5,)))]:exists`) preserves
            // its index-tree shape in the result, so it recurses rather than
            // walking a flat pair list. Distinct from a multidim `@a[1;2]` walk.
            if let Some(inner) = Self::nested_index_elements(&idx)
                && inner
                    .iter()
                    .any(|e| Self::nested_index_elements(e).is_some())
                && let Some(items) = Self::positional_exists_items(&target)
            {
                let adverb = match adverb_bits {
                    1 => "kv",
                    2 => "not-kv",
                    3 => "p",
                    4 => "not-p",
                    _ => "none",
                };
                let out = Self::nested_exists_slice(&items, &inner, effective_negated, adverb);
                self.stack.push(Value::array(out));
                return Ok(());
            }
            // An Associative container under a *positional* subscript is not
            // indexed by key: `Hash`/`Set`/`Bag`/`Mix` do `Associative` but not
            // `Positional`, so raku reads `$c[0]` through `Any.EXISTS-POS` — the
            // container is a one-element list holding itself. Only the recorded
            // bracket can tell this from `$c{0}`, which stays a key lookup and
            // falls through to the arms below.
            if kind == SubscriptKind::Positional
                && target.is_one_element_under_positional_subscript()
                && let Some(result) = self.instance_exists_pos_result(
                    &target,
                    &idx,
                    effective_negated,
                    adverb_bits,
                    kind,
                )?
            {
                self.stack.push(result);
                return Ok(());
            }
            if let Some(map) = match target.view() {
                ValueView::Hash(map) => Some(map.clone()),
                // A Pair answers `<key>:exists` for its own key: treat it as a
                // single-entry map (`(a => 5)<a>:exists` is True, `<b>` False).
                // ADR-0021: a Pair held in a variable or built outside a call
                // argument list mints the positional flavour by default, so
                // accept `ValuePair` identically.
                ValueView::Pair(key, value) => {
                    let mut m = ValueMap::default();
                    m.insert((*key).clone(), (*value).clone());
                    match Value::hash(m).view() {
                        ValueView::Hash(map) => Some(map.clone()),
                        _ => None,
                    }
                }
                ValueView::ValuePair(key, value) => {
                    let mut m = ValueMap::default();
                    m.insert(key.to_string_value(), (*value).clone());
                    match Value::hash(m).view() {
                        ValueView::Hash(map) => Some(map.clone()),
                        _ => None,
                    }
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if is_stash_class_name(class_name.as_str()) => {
                    match attributes.as_map().get("symbols").map(Value::view) {
                        Some(ValueView::Hash(map)) => Some(map.clone()),
                        _ => None,
                    }
                }
                _ => None,
            } {
                if adverb_bits == 5 {
                    return Err(crate::value::RuntimeError::new(
                        "Unsupported combination of :exists and :v adverbs".to_string(),
                    ));
                }
                match idx.view() {
                    ValueView::Array(items, ..) => {
                        // Multi-dimensional hash path (%h{a;b;c}:exists): if we can
                        // traverse through nested hashes, treat this as a single exists.
                        // A Range index is never that -- `%h{'a'..'b'}` asks for two
                        // keys of one hash, so it must not be read as a path into a
                        // nested one (`my %h = a => {b => 1}` would otherwise answer a
                        // single True instead of `(True, False)`).
                        if items.len() > 1 && !idx_from_range {
                            // `cur` is owned: a `&Value` obtained through a view
                            // guard could not outlive the guard's borrow.
                            let mut cur: Value = target.clone();
                            let mut traversed_nested = false;
                            let mut path_exists: Option<bool> = None;
                            for (i, key) in items.iter().enumerate() {
                                let next = if let ValueView::Hash(cur_map) = cur.view() {
                                    let key_s = key.to_string_value();
                                    cur_map.get(&key_s).cloned()
                                } else if traversed_nested {
                                    path_exists = Some(false);
                                    break;
                                } else {
                                    break;
                                };
                                if let Some(next) = next {
                                    if i + 1 == items.len() {
                                        path_exists = Some(!matches!(next.view(), ValueView::Nil));
                                    } else if matches!(next.view(), ValueView::Hash(_)) {
                                        traversed_nested = true;
                                        cur = next;
                                    } else if traversed_nested {
                                        path_exists = Some(false);
                                        break;
                                    } else {
                                        break;
                                    }
                                } else {
                                    if traversed_nested {
                                        path_exists = Some(false);
                                    }
                                    break;
                                }
                            }
                            if traversed_nested {
                                let exists = path_exists.unwrap_or(false);
                                self.stack.push(Value::truth(exists ^ effective_negated));
                                return Ok(());
                            }
                        }
                        let is_obj_hash = self.is_object_hash(&target);
                        if is_obj_hash {
                            // Resolve user-defined `WHICH` identities before the
                            // interpreter-free keying below (`which_identity`).
                            for k in items.iter() {
                                self.warm_which_identity(k);
                            }
                        }
                        let pairs: Vec<(Value, bool)> = items
                            .iter()
                            .map(|k| {
                                let key = if is_obj_hash {
                                    let which = crate::runtime::utils::value_which_key(k);
                                    if map.contains_key(&which) {
                                        which
                                    } else {
                                        Value::hash_key_encode(k)
                                    }
                                } else {
                                    k.to_string_value()
                                };
                                (k.clone(), map.contains_key(&key))
                            })
                            .collect();
                        let result = match adverb_bits {
                            0 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            1 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(key.clone());
                                        vals.push(Value::truth(*exists ^ effective_negated));
                                    }
                                }
                                Value::array(vals)
                            }
                            2 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(key.clone());
                                    vals.push(Value::truth(*exists ^ effective_negated));
                                }
                                Value::array(vals)
                            }
                            3 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(Value::value_pair(
                                            key.clone(),
                                            Value::truth(*exists ^ effective_negated),
                                        ));
                                    }
                                }
                                Value::array(vals)
                            }
                            4 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(Value::value_pair(
                                        key.clone(),
                                        Value::truth(*exists ^ effective_negated),
                                    ));
                                }
                                Value::array(vals)
                            }
                            5 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            _ => Value::NIL,
                        };
                        self.stack.push(result);
                        return Ok(());
                    }
                    // Whatever (*) — all hash keys.
                    ValueView::Whatever => {
                        let pairs: Vec<(Value, bool)> =
                            map.keys().map(|k| (Value::str(k.clone()), true)).collect();
                        let result = match adverb_bits {
                            0 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            1 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(key.clone());
                                        vals.push(Value::truth(*exists ^ effective_negated));
                                    }
                                }
                                Value::array(vals)
                            }
                            2 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(key.clone());
                                    vals.push(Value::truth(*exists ^ effective_negated));
                                }
                                Value::array(vals)
                            }
                            3 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(Value::value_pair(
                                            key.clone(),
                                            Value::truth(*exists ^ effective_negated),
                                        ));
                                    }
                                }
                                Value::array(vals)
                            }
                            4 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(Value::value_pair(
                                        key.clone(),
                                        Value::truth(*exists ^ effective_negated),
                                    ));
                                }
                                Value::array(vals)
                            }
                            5 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            _ => Value::NIL,
                        };
                        self.stack.push(result);
                        return Ok(());
                    }
                    ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {
                        let pairs: Vec<(Value, bool)> =
                            map.keys().map(|k| (Value::str(k.clone()), true)).collect();
                        let result = match adverb_bits {
                            0 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            1 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(key.clone());
                                        vals.push(Value::truth(*exists ^ effective_negated));
                                    }
                                }
                                Value::array(vals)
                            }
                            2 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(key.clone());
                                    vals.push(Value::truth(*exists ^ effective_negated));
                                }
                                Value::array(vals)
                            }
                            3 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    if *exists {
                                        vals.push(Value::value_pair(
                                            key.clone(),
                                            Value::truth(*exists ^ effective_negated),
                                        ));
                                    }
                                }
                                Value::array(vals)
                            }
                            4 => {
                                let mut vals = Vec::new();
                                for (key, exists) in &pairs {
                                    vals.push(Value::value_pair(
                                        key.clone(),
                                        Value::truth(*exists ^ effective_negated),
                                    ));
                                }
                                Value::array(vals)
                            }
                            5 => Value::array(
                                pairs
                                    .iter()
                                    .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                                    .collect(),
                            ),
                            _ => Value::NIL,
                        };
                        self.stack.push(result);
                        return Ok(());
                    }
                    _ => {
                        // For object hashes, use WHICH for lookup, fallback to hash_key_encode
                        let lookup_key = if self.is_object_hash(&target) {
                            let which = self.which_key(&idx);
                            if map.contains_key(&which) {
                                which
                            } else {
                                Value::hash_key_encode(&idx)
                            }
                        } else if matches!(idx.view(), ValueView::Package(_)) {
                            // A bare type object key coerces to "" (warning /
                            // user .Str), matching the store/read paths.
                            self.coerce_type_object_hash_key(&idx)?
                        } else {
                            idx.to_string_value()
                        };
                        let exists = map.contains_key(&lookup_key);
                        let result_bool = exists ^ effective_negated;
                        let key = idx.clone();
                        let result = match adverb_bits {
                            0 | 5 => Value::truth(result_bool),
                            // :kv — filter by actual existence, not negated result
                            1 => {
                                if exists {
                                    Value::array(vec![key, Value::truth(result_bool)])
                                } else {
                                    Value::array(Vec::new())
                                }
                            }
                            2 => Value::array(vec![key, Value::truth(result_bool)]),
                            // :p — filter by actual existence, not negated result
                            3 => {
                                if exists {
                                    Value::value_pair(key, Value::truth(result_bool))
                                } else {
                                    Value::array(Vec::new())
                                }
                            }
                            4 => Value::value_pair(key, Value::truth(result_bool)),
                            _ => Value::truth(result_bool),
                        };
                        self.stack.push(result);
                        return Ok(());
                    }
                }
            }
            if let ValueView::Set(set, _) = target.view() {
                let exists_for_key =
                    |key: &Value| set.contains(&crate::runtime::utils::quanthash_elem_entry(key).0);
                let result = match idx.view() {
                    ValueView::Array(items, ..) => Value::array(
                        items
                            .iter()
                            .map(|k| Value::truth(exists_for_key(k) ^ effective_negated))
                            .collect(),
                    ),
                    _ => Value::truth(exists_for_key(&idx) ^ effective_negated),
                };
                self.stack.push(result);
                return Ok(());
            }
            if let ValueView::Bag(bag, _) = target.view() {
                let exists_for_key = |key: &Value| {
                    bag.contains_key(&crate::runtime::utils::quanthash_elem_entry(key).0)
                };
                let result = match idx.view() {
                    ValueView::Array(items, ..) => Value::array(
                        items
                            .iter()
                            .map(|k| Value::truth(exists_for_key(k) ^ effective_negated))
                            .collect(),
                    ),
                    _ => Value::truth(exists_for_key(&idx) ^ effective_negated),
                };
                self.stack.push(result);
                return Ok(());
            }
            if let ValueView::Mix(mix, _) = target.view() {
                let exists_for_key = |key: &Value| {
                    mix.contains_key(&crate::runtime::utils::quanthash_elem_entry(key).0)
                };
                let result = match idx.view() {
                    ValueView::Array(items, ..) => Value::array(
                        items
                            .iter()
                            .map(|k| Value::truth(exists_for_key(k) ^ effective_negated))
                            .collect(),
                    ),
                    _ => Value::truth(exists_for_key(&idx) ^ effective_negated),
                };
                self.stack.push(result);
                return Ok(());
            }
            if let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            {
                let is_stash =
                    is_stash_class_name(class_name.as_str()) && attributes.contains_key("symbols");
                if !is_stash
                    && let Some(result) = self.instance_exists_pos_result(
                        &target,
                        &idx,
                        effective_negated,
                        adverb_bits,
                        kind,
                    )?
                {
                    self.stack.push(result);
                    return Ok(());
                }
            }
            // A mixin answers `:exists` through EXISTS-KEY / EXISTS-POS exactly
            // as an instance does, and for the same two reasons. A role mixed
            // into a container may supply them itself — a `does Associative`
            // role delegating to a private hash (`has %!store handles <AT-KEY
            // EXISTS-KEY>`) is the common shape, and punning such a role builds
            // a mixin, not an Instance. Where the role supplies nothing, method
            // dispatch reaches the inner container's own EXISTS-KEY/EXISTS-POS,
            // so a plain `%h but R` / `@a but R` answers for its contents.
            // Without this the subscript fell through every container arm below
            // and answered False for everything.
            if matches!(target.view(), ValueView::Mixin(..))
                && let Some(result) = self.instance_exists_pos_result(
                    &target,
                    &idx,
                    effective_negated,
                    adverb_bits,
                    kind,
                )?
            {
                self.stack.push(result);
                return Ok(());
            }
            // A plain scalar is a one-element list holding itself under a
            // positional subscript, so `$i[0]:exists` is True on a defined value
            // and False everywhere else — raku's `Any.EXISTS-POS`. These reached
            // the generic tail below, whose array backing is empty for anything
            // that is not an array, and answered False for every index including
            // 0. Routing them through the same helper the Instance and Mixin arms
            // use gets slices and `:!exists` right for free, and answers an
            // *associative* subscript (`5<a>:exists`) False, because no
            // EXISTS-KEY is found on a scalar.
            if target.is_one_element_scalar()
                && let Some(result) = self.instance_exists_pos_result(
                    &target,
                    &idx,
                    effective_negated,
                    adverb_bits,
                    kind,
                )?
            {
                self.stack.push(result);
                return Ok(());
            }
            // An itemized/parenthesised single index is not a slice; an Array,
            // Range (expanded above), `*` or `+Inf` index is.
            index_is_slice = matches!(idx.view(), ValueView::Array(..) | ValueView::Whatever)
                || matches!(idx.view(), ValueView::Num(f) if f.is_infinite() && f.is_sign_positive());
            let idxs = match idx.view() {
                ValueView::Int(i) => vec![i],
                // `@a[*-1]:exists` — a WhateverCode index stands for a concrete
                // index once applied to the array's length. Unresolved it fell
                // into the generic tail and answered False for every array.
                ValueView::Sub(..) => {
                    let resolved = self.resolve_whatever_index_by_elems(&target, &idx)?;
                    vec![crate::runtime::to_int(&resolved)]
                }
                // An Array-valued index is a *slice* — one answer per index —
                // whatever the target is. `@a[0;1]` is the other subscript, and
                // it never reaches here: the compiler routes `Expr::MultiDimIndex`
                // to __mutsu_multidim_exists_adverb (compiler/expr_data.rs), so
                // the separator the user wrote is what decides, not whether the
                // target happens to be shaped.
                ValueView::Array(items, ..) => items
                    .iter()
                    .map(|v| match v.view() {
                        ValueView::Int(i) => i,
                        _ => {
                            let n = v.to_bigint();
                            n.try_into().unwrap_or(0)
                        }
                    })
                    .collect(),
                // Whatever (*) — treat as zen slice (all elements)
                ValueView::Whatever => {
                    let len = match target.view() {
                        ValueView::Array(items, ..) => items.len(),
                        _ => 0,
                    };
                    (0..len as i64).collect()
                }
                ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {
                    let len = match target.view() {
                        ValueView::Array(items, ..) => items.len(),
                        _ => 0,
                    };
                    (0..len as i64).collect()
                }
                _ => {
                    // A positional `:exists`/`:delete` with a type-object
                    // index (`@a[$i]:exists` where `$i` is undefined) is not
                    // a hash lookup: raku's `postcircumfix:<[ ]>` refuses to
                    // index with a type object at all, rather than
                    // stringifying it into an (always-missing) key.
                    if kind == SubscriptKind::Positional && Self::is_type_object_index(&idx) {
                        return Err(Self::type_object_index_error());
                    }
                    // A bare type object key coerces to "" (warning / user .Str)
                    // before lookup, matching the store/read paths.
                    let pkg_key = if matches!(idx.view(), ValueView::Package(_)) {
                        Some(self.coerce_type_object_hash_key(&idx)?)
                    } else {
                        None
                    };
                    // For hash access, delegate to single key exists
                    let exists =
                        match (target.view(), idx.view()) {
                            (ValueView::Hash(map), ValueView::Str(key)) => {
                                map.contains_key(key.as_str())
                            }
                            (ValueView::Hash(map), _) => {
                                map.contains_key(&pkg_key.unwrap_or_else(|| idx.to_string_value()))
                            }
                            (ValueView::Set(set, _), _) => {
                                set.contains(&crate::runtime::utils::quanthash_elem_entry(&idx).0)
                            }
                            (ValueView::Bag(bag, _), _) => bag
                                .contains_key(&crate::runtime::utils::quanthash_elem_entry(&idx).0),
                            (ValueView::Mix(mix, _), _) => mix
                                .contains_key(&crate::runtime::utils::quanthash_elem_entry(&idx).0),
                            (
                                ValueView::Instance {
                                    class_name,
                                    attributes,
                                    ..
                                },
                                ValueView::Str(key),
                            ) if is_stash_class_name(class_name.as_str()) => {
                                if let Some(ValueView::Hash(symbols)) =
                                    attributes.as_map().get("symbols").map(Value::view)
                                {
                                    symbols.contains_key(key.as_str())
                                } else {
                                    false
                                }
                            }
                            (
                                ValueView::Instance {
                                    class_name,
                                    attributes,
                                    ..
                                },
                                _,
                            ) if is_stash_class_name(class_name.as_str()) => {
                                if let Some(ValueView::Hash(symbols)) =
                                    attributes.as_map().get("symbols").map(Value::view)
                                {
                                    symbols.contains_key(&idx.to_string_value())
                                } else {
                                    false
                                }
                            }
                            _ => false,
                        };
                    let result = Value::truth(exists ^ effective_negated);
                    self.stack.push(result);
                    return Ok(());
                }
            };
            (target, idxs)
        };

        // A lazy `@`-array answers `:exists` the way Rakudo's `EXISTS-POS`
        // does: reify through the index, then ask whether the slot is there.
        // A source that can never end (an infinite arithmetic/geometric
        // sequence, `xx *`) has every non-negative index, so it answers
        // without generating anything; any other lazy source (a closure
        // sequence, whose generator may `last`, a gather, a map/grep pipe, a
        // `lazy`-marked finite list) is pulled up to the largest index asked
        // for, and an index past its end does not exist (#11098). Only the
        // plain `:exists` form (no :kv/:p adverbs) is special-cased here. (L2)
        // A prior `@a[i]:delete` on this same array (L2c, bounded reify) keeps
        // the array lazy afterward instead of collapsing it to a plain Array,
        // so an index the general (non-lazy) path below would have marked
        // deleted must still report `False` here.
        if let ValueView::LazyList(ll) = target.view()
            && ll.in_array_context()
            && ll.is_genuinely_lazy()
            && matches!(adverb_bits, 0 | 5)
            && !is_zen
        {
            let reified_len = if ll.never_ends() {
                usize::MAX
            } else {
                let needed = indices
                    .iter()
                    .filter(|&&i| i >= 0)
                    .map(|&i| (i as usize).saturating_add(1))
                    .max()
                    .unwrap_or(0);
                self.force_lazy_list_vm_n(&ll, needed)?.len()
            };
            let vals: Vec<Value> = indices
                .iter()
                .map(|&i| {
                    let deleted = i >= 0 && ll.is_deleted_index(i as usize);
                    let present = i >= 0 && (i as usize) < reified_len;
                    Value::truth((present && !deleted) ^ effective_negated)
                })
                .collect();
            self.stack.push(if vals.len() == 1 {
                vals.into_iter().next().unwrap()
            } else {
                Value::array(vals)
            });
            return Ok(());
        }

        // Uni: check exists based on codepoint count
        if let ValueView::Uni(u) = target.view() {
            let len = u.text().chars().count() as i64;
            if indices.len() == 1 && !is_zen {
                let i = indices[0];
                let exists = i >= 0 && i < len;
                let result = exists ^ effective_negated;
                self.stack.push(Value::truth(result));
                return Ok(());
            }
            let vals: Vec<Value> = indices
                .iter()
                .map(|&i| {
                    let exists = i >= 0 && i < len;
                    Value::truth(exists ^ effective_negated)
                })
                .collect();
            self.stack.push(Value::array(vals));
            return Ok(());
        }

        // A (reified) `Seq` answers `[i]:exists` through its cache, like the
        // `Array` it indexes as (`Seq.EXISTS-POS`).
        let target = match target.view() {
            ValueView::Seq(body) => Value::array(body.iter().cloned().collect()),
            _ => target,
        };

        // Owned clone of the array backing (a view guard's borrow cannot
        // outlive the match), so the slice stays valid below.
        let arr_data: Option<(crate::gc::Gc<crate::value::ArrayData>, bool)> = match target.view() {
            ValueView::Array(items, kind) => {
                Some((items.clone(), kind == crate::value::ArrayKind::Shaped))
            }
            _ => None,
        };
        // An in-range slot exists unless it is a `Nil` (deleted) or an
        // unassigned gap — `ArrayData::hole_at` reads the embedded
        // `initialized` set, the same predicate `:k`/`:p` use in
        // builtins_multidim_subscript, so `:exists` agrees with them.
        //
        // A shaped array is NOT exempt: it is fixed-size, but `my @a[3]` starts
        // with every slot unassigned and raku reports `@a[0]:exists` as False
        // until something is written there (`shaped_array_unassigned` seeds the
        // empty `initialized` set that says so).
        //
        // The probe holds the node's stripe: another thread may be
        // restructuring a shared array (ADR-0068 §20).
        let slot_present_at = |i: i64| -> bool {
            i >= 0
                && arr_data.as_ref().is_some_and(|(data, _)| {
                    let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(
                        None, &target,
                    );
                    !data.hole_at(i as usize)
                })
        };
        // `hole_at` is the whole answer: a `:delete` records the hole in the
        // array's own `initialized` set, which -- unlike the name-keyed
        // deleted-index table the lazy branch above consults -- moves with
        // `shift`/`unshift`/`splice` and forgets the hole when an element
        // write fills it (#10360).

        let is_multi = index_is_slice;

        if !is_multi {
            // Single index
            let i = indices[0];
            let exists = slot_present_at(i);
            let result_bool = exists ^ effective_negated;
            let key = Value::int(i);
            let result = match adverb_bits {
                0 | 5 => Value::truth(result_bool),
                // :kv — return (index, bool) if exists, else ()
                1 => {
                    if exists {
                        Value::array(vec![key, Value::truth(result_bool)])
                    } else {
                        Value::array(Vec::new())
                    }
                }
                // :!kv — always return (index, bool)
                2 => Value::array(vec![key, Value::truth(result_bool)]),
                // :p — return Pair if exists, else ()
                3 => {
                    if exists {
                        Value::value_pair(key, Value::truth(result_bool))
                    } else {
                        Value::array(Vec::new())
                    }
                }
                // :!p — always return Pair
                4 => Value::value_pair(key, Value::truth(result_bool)),
                _ => Value::truth(result_bool),
            };
            self.stack.push(result);
            return Ok(());
        }

        // Multi-index: compute (index, exists_bool) pairs
        let pairs: Vec<(i64, bool)> = indices.iter().map(|&i| (i, slot_present_at(i))).collect();

        let result = match adverb_bits {
            0 => {
                // Plain :exists — list of Bools
                let vals: Vec<Value> = pairs
                    .iter()
                    .map(|(_, e)| Value::truth(*e ^ effective_negated))
                    .collect();
                Value::array(vals)
            }
            1 => {
                // :kv — filter by original exists, interleave (index, bool)
                let mut vals = Vec::new();
                for (i, exists) in &pairs {
                    if *exists {
                        vals.push(Value::int(*i));
                        vals.push(Value::truth(*exists ^ effective_negated));
                    }
                }
                Value::array(vals)
            }
            2 => {
                // :!kv — no filter, interleave all (index, bool)
                let mut vals = Vec::new();
                for (i, exists) in &pairs {
                    vals.push(Value::int(*i));
                    vals.push(Value::truth(*exists ^ effective_negated));
                }
                Value::array(vals)
            }
            3 => {
                // :p — filter by original exists, return Pairs
                let mut vals = Vec::new();
                for (i, exists) in &pairs {
                    if *exists {
                        vals.push(Value::value_pair(
                            Value::int(*i),
                            Value::truth(*exists ^ effective_negated),
                        ));
                    }
                }
                Value::array(vals)
            }
            4 => {
                // :!p — no filter, return all Pairs
                let mut vals = Vec::new();
                for (i, exists) in &pairs {
                    vals.push(Value::value_pair(
                        Value::int(*i),
                        Value::truth(*exists ^ effective_negated),
                    ));
                }
                Value::array(vals)
            }
            5 => {
                // :!v — no filter, return all Bools
                let vals: Vec<Value> = pairs
                    .iter()
                    .map(|(_, e)| Value::truth(*e ^ effective_negated))
                    .collect();
                Value::array(vals)
            }
            _ => Value::NIL,
        };

        self.stack.push(result);
        Ok(())
    }
}
