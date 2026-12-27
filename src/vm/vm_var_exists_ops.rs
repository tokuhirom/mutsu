use super::*;
use crate::value::ValueMap;
use crate::value::types::is_stash_class_name;

/// Whether `target` is a hash with no role composed onto it that holds the
/// plain key `index` with an ordinary value. `false` decides nothing: the
/// general path answers a miss, a bound entry and every other target.
// Cost: O(1) expected (one hash probe; an `Int` key is formatted first).
fn holds_plain_key(target: &Value, index: &Value) -> bool {
    target.is_hash_view_value()
        && Interpreter::aggregate_current_view(target).is_none()
        && super::vm_var_index_ops::hash_fast_path_element(target, index).is_some()
}

/// What `%h<key>:exists` with the adverb of `adverb_bits` answers for one key.
/// Asked alone, a `:p` or `:kv` leaves out what the `:exists` denies; together
/// with a `:delete` or a `:!delete`, a key that was not there.
// Cost: O(1).
pub(super) fn single_key_exists(
    key: Value,
    exists: bool,
    negated: bool,
    adverb_bits: u32,
    deletes: bool,
) -> Value {
    let answer = Value::truth(exists ^ negated);
    if !matches!(adverb_bits, 1..=4) {
        return answer;
    }
    let keeps_all = matches!(adverb_bits, 2 | 4);
    let shown = if deletes {
        exists || keeps_all
    } else {
        exists ^ negated
    };
    match adverb_bits {
        _ if !shown => Value::array(Vec::new()),
        // Rakudo hands out the native comparison itself.
        _ if keeps_all && !deletes => Value::int(1),
        1 | 2 => Value::array(vec![key, answer]),
        _ => Value::value_pair(key, answer),
    }
}

impl Interpreter {
    /// Whether the index on top of the stack goes unchanged to the
    /// `EXISTS-POS` of the object below it.
    // Cost: O(1) amortized.
    fn exists_index_stays_as_written(&mut self) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        if !crate::vm::vm_positional_index_key::is_int_as_written(index) {
            return false;
        }
        let target = target.clone();
        self.declares_element_accessor(&target, "EXISTS-POS")
    }

    /// The leading elements of the Range or lazy list `target` that a
    /// positional `:exists` at `index` asks about, as a List: a source without
    /// an end is read only as far as the index goes. An index that counts from
    /// the end reads it whole.
    // Cost: O(n), n = the highest index asked about, or the elements.
    fn generated_items_asked_about(
        &mut self,
        target: Value,
        index: &Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::LazyList(list) = target.view() {
            return Ok(Value::array(self.force_lazy_list_for_index(&list, index)?));
        }
        let items = match super::vm_var_index_ops::seq_subscript_needed_count(index) {
            Some(needed) => {
                let count = Value::int(i64::try_from(needed).unwrap_or(i64::MAX));
                self.try_compiled_method_or_interpret(target, "head", vec![count])?
            }
            None => self.try_compiled_method_or_interpret(target, "List", Vec::new())?,
        };
        let items = self.force_lazy_if_needed(items)?;
        Ok(Value::array(crate::runtime::utils::value_to_list(&items)))
    }

    /// Rich :exists adverb handler supporting negation, parameterized arg,
    /// zen slice, and secondary adverbs (:kv, :!kv, :p, :!p, :!v).
    // Cost: O(1) for a single index (bounds check plus hole probe); O(k) for a slice,
    // k = indices; O(j) for a Junction key, j = eigenstates.
    pub(super) fn exec_exists_index_adv_op(
        &mut self,
        flags: u32,
        array_var_name: Option<String>,
    ) -> Result<(), crate::value::RuntimeError> {
        // `%h<k>:exists` of a plain hash that holds the key. A miss, and
        // every form with an argument, a second adverb, a zen slice or a
        // delete, goes on below.
        if flags & !1 == SubscriptKind::Associative.to_flag_bits()
            && let [.., target, index] = self.stack.as_slice()
            && holds_plain_key(target, index)
        {
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(Value::truth(flags & 1 == 0));
            return Ok(());
        }
        let negated_flag = flags & 1 != 0;
        let has_arg = flags & 2 != 0;
        let is_zen = flags & 4 != 0;
        let adverb_bits = (flags >> 4) & 0xF;
        let kind = SubscriptKind::from_flags(flags);
        // Each index is deleted as it is asked about, so naming one again
        // finds nothing there (`@a[1, 1]:exists:delete`).
        let deletes = flags & crate::opcode::EXISTS_THEN_DELETE != 0;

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
            // A composed aggregate answers through its roles' `EXISTS-KEY` /
            // `EXISTS-POS`, whichever holder it is reached through (#21224).
            if let Some(view) = Self::aggregate_current_view(&self.stack[n - 2]) {
                self.stack[n - 2] = view;
            }
            // The elements of an `is Array` / `is Hash` instance are its
            // storage's (`$h<a>:exists:kv`).
            if adverb_bits != 0 && kind != SubscriptKind::Unknown {
                let positional = kind == SubscriptKind::Positional;
                let protocol = if positional {
                    "EXISTS-POS"
                } else {
                    "EXISTS-KEY"
                };
                let target = self.stack[n - 2].clone();
                if let Some(storage) = self.storage_behind_subscript(&target, positional, protocol)
                {
                    self.stack[n - 2] = storage;
                }
            }
            // A lazy-tailed array reifies the indices asked about
            // (ADR-19760).
            let (target, index) = (self.stack[n - 2].clone(), self.stack[n - 1].clone());
            if kind == SubscriptKind::Positional {
                self.refuse_open_start_index(&index)?;
            }
            self.reify_array_for_index(&target, &index)?;
        }

        // A Capture is subscripted as the list or the hash of its arguments.
        let target_at = self.stack.len().checked_sub(if is_zen { 1 } else { 2 });
        if let Some(at) = target_at
            && let Some(part) = super::vm_capture_element_store::capture_part(
                &self.stack[at],
                kind == SubscriptKind::Positional,
            )
        {
            self.stack[at] = part;
        }

        if !is_zen {
            self.seq_subscript_on_top()?;
        }
        if !is_zen && let Some(index) = self.stack.pop() {
            let index = self.itemized_seq_subscript(index)?;
            let index = crate::vm::vm_positional_index_key::slip_subscript(index);
            let index = match kind {
                SubscriptKind::Positional => {
                    let index = self.complex_subscript(index)?;
                    let index = self.aggregate_index_to_int(index)?;
                    self.object_index_as_int(index)?
                }
                SubscriptKind::Associative => {
                    crate::vm::vm_positional_index_key::hash_key_slice(index)
                }
                SubscriptKind::Unknown => index,
            };
            self.stack.push(index);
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

        // A Slip has the elements a List of them has.
        if !is_zen {
            self.slip_target_as_list(1);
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
            && !self.exists_index_stays_as_written()
            && let Some(index) = self.stack.last_mut()
        {
            *index = crate::vm::vm_positional_index_key::positional_index_as_int(
                crate::vm::vm_positional_index_key::positional_store_index(index.clone())?,
            );
        }

        // Of those forms, a single index is looked up as its `Int` too, and
        // reported as it was written.
        let mut written_index = None;
        if !is_zen
            && adverb_bits != 0
            && kind == SubscriptKind::Positional
            && self.stack.len() >= 2
            && matches!(
                self.stack[self.stack.len() - 2].view(),
                ValueView::Array(..) | ValueView::Seq(_)
            )
            && let Some(index) = self.stack.last_mut()
        {
            let int = crate::vm::vm_positional_index_key::positional_index_as_int(
                crate::vm::vm_positional_index_key::positional_store_index(index.clone())?,
            );
            if matches!(int.view(), ValueView::Int(_)) {
                written_index = Some(std::mem::replace(index, int));
            }
        }

        // Check for invalid adverb combos — die at runtime
        if matches!(adverb_bits, 6..=8) {
            return Err(self.exists_adverb_conflict(flags, effective_negated));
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
            let parts = crate::runtime::methods_shaped_hash::shaped_hash_parts(&index);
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
            crate::vm::vm_var_ops::throw_if_failure(&target)?;
            let len = crate::vm::vm_slice_index_tree::array_len(&target).unwrap_or(0);
            let idxs: Vec<i64> = (0..len as i64).collect();
            (target, idxs)
        } else {
            let mut idx = self.stack.pop().unwrap_or(Value::NIL);
            // A handled Failure key is its `.Str` (see exec_index_op_with_positional).
            if kind != SubscriptKind::Positional && idx.is_failure_handled() {
                idx = Value::str(idx.to_string_value());
            }
            crate::vm::vm_var_ops::throw_if_failure(&idx)?;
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
                    crate::value::ArrayKind::ItemList
                        | crate::value::ArrayKind::ItemArray
                        | crate::value::ArrayKind::ItemShaped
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
            let target = self.stack.pop().unwrap_or(Value::NIL);
            crate::vm::vm_var_ops::throw_if_failure(&target)?;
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
                ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body)
                    if kind == SubscriptKind::Positional && !body.is_lazy() =>
                {
                    // An unread Seq pulls up to the index, as the read does.
                    if target.is_unread_list() || body.awaits_vm_reify() {
                        match super::vm_var_index_ops::seq_subscript_needed_count(&idx) {
                            Some(needed) => self.reify_seq_body_prefix(&body, needed)?,
                            None => self.pull_seq_body(&body)?,
                        }
                    }
                    Value::array_with_kind(
                        Value::array_arc(body.to_vec()),
                        crate::value::ArrayKind::List,
                    )
                }
                _ => target,
            };
            let target = if kind == SubscriptKind::Positional
                && (target.is_range() || matches!(target.view(), ValueView::LazyList(_)))
            {
                self.generated_items_asked_about(target, &idx)?
            } else {
                target
            };
            if kind != SubscriptKind::Associative {
                idx = self.resolved_slice_index(idx, &target)?;
            }
            if idx.is_range() {
                idx = Value::array(crate::runtime::utils::value_to_list(&idx));
            }
            if kind != SubscriptKind::Positional {
                idx = self.prepare_hash_subscript_index(&target, idx)?;
            }
            // A value with no keys answers `False` for each key, as an empty
            // Hash does (`vm_keyless_subscript`).
            let target = if kind == SubscriptKind::Associative
                && self.is_keyless_subscript_target(&target, "EXISTS-KEY")
            {
                if matches!(idx.view(), ValueView::Whatever) {
                    let keys = 0..crate::runtime::value_to_list(&target).len() as i64;
                    idx = Value::array(keys.map(Value::int).collect());
                }
                Value::hash(ValueMap::default())
            } else {
                target
            };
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
                let mut seen = rustc_hash::FxHashSet::default();
                let out = Self::nested_exists_slice(
                    &mut |i| {
                        let there = match target.view() {
                            ValueView::Array(data, ..) => {
                                let _read =
                                    crate::value::container_lock::ContainerStructGuard::acquire_for(
                                        None, &target,
                                    );
                                usize::try_from(i).is_ok_and(|i| !data.hole_at(i))
                            }
                            _ => crate::runtime::exists_among(&items, i),
                        };
                        there && (!deletes || seen.insert(i))
                    },
                    &inner,
                    effective_negated,
                    adverb,
                );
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
                    deletes,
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
                    match attributes
                        .as_map()
                        .get(crate::sym!("symbols"))
                        .map(Value::view)
                    {
                        Some(ValueView::Hash(map)) => Some(map.clone()),
                        _ => None,
                    }
                }
                _ => None,
            } {
                if adverb_bits == 5 {
                    let source = subscript_error_source(&target);
                    let nogo = ["exists".to_string(), "v".to_string()];
                    return Err(RuntimeError::x_adverb("slice", &source, &nogo, &[]));
                }
                match idx.view() {
                    ValueView::Array(items, ..) => {
                        // A list key is a slice, one answer per key, even when
                        // the first key holds a hash (`$m<a b>:exists` with
                        // `a => {...}`): a `%h{a;b}` path compiles to
                        // `__mutsu_multidim_exists_adverb` and never gets here.
                        let is_obj_hash = self.is_object_hash(&target);
                        if is_obj_hash {
                            // Resolve user-defined `WHICH` identities before the
                            // interpreter-free keying below (`which_identity`).
                            for k in items.iter() {
                                self.warm_which_identity(k);
                            }
                        }
                        let mut seen = rustc_hash::FxHashSet::default();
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
                                let there = map.contains_key(&key);
                                (k.clone(), there && (!deletes || seen.insert(key)))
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
                            map.keys().map(|k| (map.typed_key(k), true)).collect();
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
                            map.keys().map(|k| (map.typed_key(k), true)).collect();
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
                        } else if Self::key_runs_str(&idx) {
                            // A bare type object key coerces to "" (warning /
                            // user .Str), matching the store/read paths.
                            self.plain_hash_key(&idx)?
                        } else {
                            idx.to_string_value()
                        };
                        let exists = map.contains_key(&lookup_key);
                        let key = idx.clone();
                        let beside_delete = flags & crate::opcode::EXISTS_BESIDE_DELETE != 0;
                        let result = single_key_exists(
                            key,
                            exists,
                            effective_negated,
                            adverb_bits,
                            deletes || beside_delete,
                        );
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
                        deletes,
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
                    deletes,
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
                    deletes,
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
                    let len = crate::vm::vm_slice_index_tree::array_len(&target).unwrap_or(0);
                    (0..len as i64).collect()
                }
                ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {
                    let len = crate::vm::vm_slice_index_tree::array_len(&target).unwrap_or(0);
                    (0..len as i64).collect()
                }
                _ => {
                    // A positional `:exists`/`:delete` with a type-object
                    // index (`@a[$i]:exists` where `$i` is undefined) is not
                    // a hash lookup: raku's `postcircumfix:<[ ]>` refuses to
                    // index with a type object at all, rather than
                    // stringifying it into an (always-missing) key.
                    if kind == SubscriptKind::Positional
                        && crate::vm::vm_var_ops::is_type_object_index(&idx)
                    {
                        return Err(self.type_object_index_error(&idx, Some(&target), None));
                    }
                    // A bare type object key coerces to "" (warning / user .Str)
                    // before lookup, matching the store/read paths.
                    let pkg_key = if Self::key_runs_str(&idx) {
                        Some(self.plain_hash_key(&idx)?)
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
                                if let Some(ValueView::Hash(symbols)) = attributes
                                    .as_map()
                                    .get(crate::sym!("symbols"))
                                    .map(Value::view)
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
                                if let Some(ValueView::Hash(symbols)) = attributes
                                    .as_map()
                                    .get(crate::sym!("symbols"))
                                    .map(Value::view)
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
            ValueView::Array(items, kind) => Some((items.clone(), kind.is_shaped())),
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
            let key = written_index.unwrap_or_else(|| Value::int(i));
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
        let mut seen = rustc_hash::FxHashSet::default();
        let pairs: Vec<(i64, bool)> = indices
            .iter()
            .map(|&i| (i, slot_present_at(i) && (!deletes || seen.insert(i))))
            .collect();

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

    /// The X::Adverb of `:exists` beside `:k` or `:v`, for the subscript on
    /// top of the stack.
    // Cost: O(1).
    fn exists_adverb_conflict(&self, flags: u32, negated: bool) -> RuntimeError {
        let is_zen = flags & 4 != 0;
        let target = self
            .stack
            .len()
            .checked_sub(if is_zen { 1 } else { 2 })
            .map_or(Value::NIL, |at| self.stack[at].deref_container());
        let what = match self.stack.last() {
            _ if SubscriptKind::from_flags(flags) == SubscriptKind::Associative => "slice",
            _ if is_zen && target.is_hash_view_value() => "slice",
            _ if is_zen => "zen slice",
            Some(index) if matches!(index.view(), ValueView::Whatever) => "whatever slice",
            Some(index)
                if matches!(index.view(), ValueView::LazyList(_))
                    || Self::nested_index_elements(index).is_some() =>
            {
                "slice"
            }
            _ => "element access",
        };
        let value_adverb = match (flags >> 4) & 0xF {
            6 => "k",
            7 => "!k",
            _ => "v",
        };
        let mut nogo = vec![
            if negated { "!exists" } else { "exists" }.to_string(),
            value_adverb.to_string(),
        ];
        if flags & crate::opcode::EXISTS_THEN_DELETE != 0 {
            nogo.push("delete".to_string());
        }
        RuntimeError::x_adverb(what, &subscript_error_source(&target), &nogo, &[])
    }
}

/// What an X::Adverb calls the subscripted value: the variable it was declared
/// as, or its type.
// Cost: O(n), n = length of the name.
fn subscript_error_source(target: &Value) -> String {
    crate::runtime::container_descriptor_source(target)
        .unwrap_or_else(|| crate::value::what_type_name(target))
}
