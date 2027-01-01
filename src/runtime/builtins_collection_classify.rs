use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// The error of the function `classify` or `categorize` (`name`) with a
    /// test that can neither be called nor looked up in. The method takes a
    /// `Whatever` too, and words its own refusals.
    // Cost: O(1) type checks.
    pub(super) fn classify_test_refusal(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let test = args
            .iter()
            .find(|arg| !matches!(arg.view(), ValueView::Pair(..)))?;
        let test = test.deref_container().descalarize().clone();
        let undefined = matches!(test.view(), ValueView::Package(_) | ValueView::Nil);
        // A regex is code, called with the first value.
        if Self::is_regex_like_value(&test) {
            let values = args.iter().filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
            return values
                .skip(1)
                .flat_map(crate::runtime::utils::value_to_list)
                .next()
                .map(|first| super::refused_argument::regex_called_directly(&[first]));
        }
        if matches!(test.view(), ValueView::Junction { .. })
            || !undefined
                && ["Callable", "Associative", "Iterable"]
                    .into_iter()
                    .any(|role| self.type_matches_value(role, &test))
        {
            return None;
        }
        let smiley = if undefined { 'U' } else { 'D' };
        let type_name = crate::value::what_type_name(&test);
        Some(super::methods_signature_errors::make_multi_no_match_error_detailed(
            &format!("{name}-list"),
            "Hash[Mu,Mu,Any]",
            true,
            &format!("{type_name}:{smiley}, List:D"),
            &[],
        ))
    }

    /// Cost: O(e * d) average, e = elements of the source, d = key path length
    /// (1 for a plain classify; categories per element for `categorize`): one
    /// mapper call and one amortized hash upsert per key per element, plus the
    /// chars of each key's stringification. A lazy source throws before reaching
    /// here.
    pub(super) fn builtin_classify(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        /// The classifier key an array/hash mapper yields for an index or key
        /// it does not hold: the `Any` type object, which is what the
        /// equivalent subscript read (`@mapper[6]`, `%mapper<z>`) answers.
        fn mapper_miss() -> Value {
            Value::package(crate::symbol::wk::any())
        }

        /// The text a bucket is filed under until `classify_finish_hash` files
        /// it by identity: that of the key itself for a `Str`, and with
        /// `by_object` its `.WHICH` for any other key, so that `1` and `"1"`
        /// stay apart.
        fn bucket_key(key: &Value, by_object: bool) -> String {
            if by_object && !matches!(key.view(), ValueView::Str(_)) {
                ["\0", &crate::runtime::utils::value_which_key(key)].concat()
            } else {
                key.to_string_value()
            }
        }

        /// File `item` under `path`; `false` when there is a hash of nested
        /// buckets already, to which an item alone cannot be added.
        fn insert_nested_bucket(
            buckets: &mut ValueMap,
            path: &[Value],
            item: Value,
            by_object: bool,
        ) -> Result<bool, RuntimeError> {
            if path.is_empty() {
                return Ok(true);
            }
            // A bucket is an Array, whose elements default to `Any`.
            let item = crate::builtins::method_table::nil_to_any(item);
            // The bucket of most items is there already.
            if let [only] = path
                && let ValueView::Str(key) = only.view()
                && let Some(entry) = buckets.get_mut(key.as_str())
                && matches!(entry.view(), ValueView::Array(..))
            {
                entry.with_array_mut(|values, _| crate::gc::Gc::make_mut(values).push(item));
                return Ok(true);
            }
            let key = bucket_key(&path[0], by_object);
            if path.len() == 1 {
                let entry = buckets
                    .entry(key)
                    .or_insert_with(|| Value::real_array(Vec::new()));
                let is_array = matches!(entry.view(), ValueView::Array(..));
                let is_hash = matches!(entry.view(), ValueView::Hash(_));
                if is_array {
                    entry.with_array_mut(|values, _| crate::gc::Gc::make_mut(values).push(item));
                    Ok(true)
                } else if is_hash {
                    Ok(false)
                } else {
                    *entry = Value::real_array(vec![item]);
                    Ok(true)
                }
            } else {
                let entry = buckets
                    .entry(key)
                    .or_insert_with(|| Value::hash(ValueMap::default()));
                let is_hash = matches!(entry.view(), ValueView::Hash(_));
                let is_array = matches!(entry.view(), ValueView::Array(..));
                // Record the next path component's key object in the nested
                // hash's `original_keys` so the multi-level result can be
                // re-keyed by `.WHICH` per level (nested buckets are `Mu`-keyed
                // object hashes in raku, like the top level).
                let recurse = |map: &mut crate::gc::Gc<crate::value::HashData>,
                               item: Value|
                 -> Result<bool, RuntimeError> {
                    let data = crate::gc::Gc::make_mut(map);
                    if !matches!(path[1].view(), ValueView::Str(_)) {
                        data.original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(bucket_key(&path[1], by_object), path[1].clone());
                    }
                    insert_nested_bucket(&mut data.map, &path[1..], item, by_object)
                };
                if is_hash {
                    entry
                        .with_hash_mut(|map| recurse(map, item.clone()))
                        .unwrap()
                } else if is_array {
                    Err(RuntimeError::new(
                        "Type Array does not support associative indexing.",
                    ))
                } else {
                    *entry = Value::hash(ValueMap::default());
                    entry
                        .with_hash_mut(|map| recurse(map, item.clone()))
                        .unwrap_or(Ok(true))
                }
            }
        }

        /// File each of `elements` under `path`, whose bucket is made even
        /// when there is none.
        fn file_slip(
            buckets: &mut ValueMap,
            path: &[Value],
            elements: &[Value],
            by_object: bool,
        ) -> Result<bool, RuntimeError> {
            if elements.is_empty() {
                if insert_nested_bucket(buckets, path, Value::NIL, by_object)? {
                    drop_last_of_bucket(buckets, path, by_object);
                }
                return Ok(true);
            }
            let mut filed = true;
            for element in elements {
                filed &= insert_nested_bucket(buckets, path, element.clone(), by_object)?;
            }
            Ok(filed)
        }

        /// Take the last item out of the bucket under `path`.
        // Cost: O(d), d = levels of the path.
        fn drop_last_of_bucket(buckets: &mut ValueMap, path: &[Value], by_object: bool) {
            let [first, rest @ ..] = path else { return };
            let Some(entry) = buckets.get_mut(&bucket_key(first, by_object)) else {
                return;
            };
            if rest.is_empty() {
                entry.with_array_mut(|values, _| crate::gc::Gc::make_mut(values).pop());
            } else {
                entry.with_hash_mut(|map| {
                    drop_last_of_bucket(&mut crate::gc::Gc::make_mut(map).map, rest, by_object);
                });
            }
        }

        // Extract variable names from arg_sources for :into writeback
        let arg_sources = self.dispatch.take_pending_call_arg_sources();
        let mut mapper: Option<Value> = None;
        let mut as_mapper: Option<Value> = None;
        let mut into_target_raw: Option<Value> = None;
        let mut into_target: Option<Value> = None;
        let mut into_varname: Option<String> = None;
        let mut positional: Vec<Value> = Vec::new();
        for arg in args {
            let fetched_arg = self.auto_fetch_proxy(arg)?;
            match fetched_arg.view() {
                ValueView::Pair(key, value) if key == "as" => {
                    as_mapper = Some(self.auto_fetch_proxy(value)?)
                }
                ValueView::Pair(key, value) if key == "into" => {
                    // Look up the variable name from arg_sources metadata
                    // The compiler encodes FatArrow args as "key=varname"
                    if let Some(ref sources) = arg_sources
                        && let Some(varname) = sources
                            .iter()
                            .flatten()
                            .find_map(|source| source.strip_prefix("into="))
                    {
                        into_varname = Some(varname.to_string());
                    }
                    // Fallback: search env for a variable with matching identity
                    if into_varname.is_none() {
                        into_varname = self.find_var_by_identity(value);
                    }
                    into_target_raw = Some(value.clone());
                    into_target = Some(self.auto_fetch_proxy(value)?);
                }
                _ => {
                    if mapper.is_none() {
                        mapper = Some(fetched_arg.clone());
                    } else {
                        positional.push(fetched_arg.clone());
                    }
                }
            }
        }
        if let Some(target) = into_target.as_ref() {
            refuse_classify_target(name, &target.deref_container())?;
        }
        let Some(mapper) = mapper else {
            return Ok(into_target.unwrap_or_else(|| Value::hash(ValueMap::default())));
        };

        // A list element that is a named-marker `Pair` is data here, not a
        // call-site named argument — decay it to a positional `ValuePair` so
        // the classifier block receives it as its topic.
        fn callable_item(item: &Value) -> Value {
            match item.view() {
                ValueView::Pair(k, v) => Value::value_pair(Value::str_from(k), v.clone()),
                _ => item.clone(),
            }
        }

        // Check for lazy lists — classify/categorize cannot operate on lazy lists
        for arg in &positional {
            let is_lazy = matches!(arg.view(), ValueView::LazyList(_));
            if is_lazy {
                let mut attrs = HashMap::new();
                attrs.insert(
                    "action".to_string(),
                    Value::str_from(if name == "categorize" {
                        ".categorize-list"
                    } else {
                        ".classify-list"
                    }),
                );
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!("Cannot {}-list a lazy list", name)),
                );
                let exception = Value::make_instance(crate::sym!("X::Cannot::Lazy"), attrs);
                let mut err = RuntimeError::new("X::Cannot::Lazy");
                err.exception = Some(Box::new(exception));
                return Err(err);
            }
        }

        // Flatten list/array arguments into individual items and force lazy inputs.
        let bare_items = positional
            .iter()
            .all(super::methods_collection_ops::first_chunked::holds_bare_items);
        let mut items = Vec::new();
        for arg in &positional {
            match arg.view() {
                ValueView::Array(values, ..) => items.extend(values.iter().cloned()),
                ValueView::Seq(values) => items.extend(values.iter().cloned()),
                ValueView::Slip(values) => items.extend(values.iter().cloned()),
                ValueView::LazyList(ll) => items.extend(self.force_lazy_list_bridge(&ll)?),
                // A Hash receiver iterates its own pairs even when the hash is
                // held in a scalar and therefore carries itemization metadata.
                // Set/Bag/Mix classify their elements as usual.
                ValueView::Hash(_) => {
                    items.extend(crate::runtime::utils::value_to_list_for_receiver(arg))
                }
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                    items.extend(crate::runtime::utils::value_to_list(arg))
                }
                _ if arg.is_range() => items.extend(crate::runtime::utils::value_to_list(arg)),
                _ => items.push(arg.clone()),
            }
        }
        // Object-hash key preservation (§3.3): when the classifier returns a
        // non-`Str` key (e.g. a Junction from `*.contains: any 'a','f'`), the
        // bucket key is stored under its stringification but the result must be
        // an *object hash* so `$result{ any(...) }` is a by-key lookup (not
        // junction autothreading) and `.keys` yields the real key objects.
        // Records each first-level non-Str key object under its encoded string.
        let mut object_keys: ValueMap = ValueMap::default();
        // Only a standalone classification or an object-hash `:into` target
        // keeps key objects; a plain `Hash` target stringifies its keys, as
        // `my %h; %h.classify-list({ $_ % 2 }, 1..6)` does in Rakudo.
        let keep_object_keys = !matches!(
            into_target.as_ref().map(Value::view),
            Some(ValueView::Hash(map)) if map.key_type.is_none()
        );
        // An `:into` object hash stores `.WHICH` keys: seed the (raw-string-
        // keyed) working buckets from its original key objects, and remember
        // its key type so the result keeps the object-hash identity.
        let mut into_key_type: Option<String> = None;
        let mut buckets: ValueMap = match into_target.as_ref().map(Value::view) {
            Some(ValueView::Hash(map)) => {
                into_key_type = map.key_type.clone();
                if map.has_typed_keys() {
                    let mut seeded = crate::value::user_key_map::with_capacity(map.len());
                    for (k, v) in map.iter() {
                        let obj = map.typed_key(k);
                        let str_key = bucket_key(&obj, keep_object_keys);
                        if !matches!(obj.view(), ValueView::Str(_)) {
                            object_keys.insert(str_key.clone(), obj);
                        }
                        seeded.insert(str_key, v.clone());
                    }
                    seeded
                } else {
                    map.as_ref().map.clone()
                }
            }
            _ => ValueMap::default(),
        };
        // Bag/Mix elements are stored by `.WHICH` key with the source objects
        // recorded in `original_keys` (see quanthash_keys.rs). Carry the
        // into-target's original keys forward and record every category key we
        // add, so the classified QuantHash keeps element identity (and its
        // `.WHICH` matches a freshly-constructed one — is-deeply / eqv).
        let mut bag_originals: ValueMap = ValueMap::default();
        let mut mix_originals: ValueMap = ValueMap::default();
        let mut bag_counts: Option<HashMap<String, num_bigint::BigInt>> =
            match into_target.as_ref().map(Value::view) {
                Some(ValueView::Bag(b, _)) => {
                    if let Some(ref orig) = b.original_keys {
                        bag_originals.extend(orig.iter().map(|(k, v)| (k.clone(), v.clone())));
                    }
                    Some(b.counts.clone())
                }
                _ => None,
            };
        let mut mix_counts: Option<HashMap<String, crate::value::MixWeight>> =
            match into_target.as_ref().map(Value::view) {
                Some(ValueView::Mix(m, _)) => {
                    if let Some(ref orig) = m.original_keys {
                        mix_originals.extend(orig.iter().map(|(k, v)| (k.clone(), v.clone())));
                    }
                    Some(m.weights.clone())
                }
                _ => None,
            };

        let flat_type = match into_target.as_ref().map(Value::view) {
            Some(ValueView::Bag(..)) => Some("BagHash"),
            Some(ValueView::Mix(..)) => Some("MixHash"),
            _ => None,
        };
        let mut bucket_paths = super::classify_paths::BucketPaths::new(name, flat_type);

        // The hash the buckets go into, with its key and value types.
        let into_hash = into_target
            .as_ref()
            .map(|target| target.deref_container().descalarize().clone())
            .filter(|target| matches!(target.view(), ValueView::Hash(_)));

        let mut light_test = self.light_mapper(Some(&mapper));
        let mut light_as = self.light_mapper(as_mapper.as_ref());

        // What the mapper gave for the item before.
        let mut previous: Option<Value> = None;
        for item in &items {
            let mapped = match mapper.view() {
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => {
                    // The first item is asked before the loop starts.
                    let _loop = previous
                        .is_some()
                        .then(crate::runtime::loop_handler_depth::LoopHandlerGuard::new);
                    let mapped = self.call_classify_callable(
                        &mapper,
                        &mut light_test,
                        callable_item(item),
                        bare_items,
                    );
                    let mapped = match (mapped, previous.take()) {
                        // `last` ends the walk with the buckets made so far.
                        (Err(e), Some(_)) if e.is_own_last() => break,
                        // The item of a `next` goes where the one before went.
                        (Err(e), Some(before)) if e.is_own_next() || e.is_own_redo() => before,
                        (mapped, _) => mapped?,
                    };
                    // What it holds is taken as the text of a key.
                    self.reify_for_pure_text(&mapped)?;
                    previous = Some(mapped.clone());
                    mapped
                }
                // `classify(*)` / `categorize(*)` classify on the *identity* of
                // each element (documented under `multi method classify(Whatever)`;
                // Rakudo 2023.02 added it). It behaves exactly like a `{ $_ }`
                // block mapper, so a list-valued element becomes a multi-level
                // path for `classify` and several categories for `categorize`.
                ValueView::Whatever => callable_item(item),
                // A mapper miss is whatever the corresponding *subscript* read
                // would yield, which is the `Any` type object — `@mapper[6]`
                // and `%mapper<z>` both answer `(Any)`, and `raku` keys the
                // bucket by exactly that. Substituting a literal `Nil` here
                // made an out-of-range classifier key gist as `Nil` instead of
                // `(Any)` (only in this array/hash-as-mapper form; the
                // block-mapper form, which really does read the subscript, was
                // always right).
                ValueView::Hash(map) => map
                    .get(&item.to_string_value())
                    .cloned()
                    .unwrap_or_else(mapper_miss),
                ValueView::Array(values, kind) => {
                    let idx = self.mapper_position(item)?;
                    let found = usize::try_from(idx).ok().and_then(|i| values.get(i));
                    match found {
                        Some(value) => value.clone(),
                        None if kind.is_real_array() => mapper_miss(),
                        // A List has no default: a miss is `Nil`.
                        None => Value::NIL,
                    }
                }
                // A Seq, a List that views one, a Slip and a Range answer an
                // index as their subscript does, pulling no more than they need.
                _ if mapper.is_range()
                    || matches!(
                        mapper.view(),
                        ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_)
                    ) =>
                {
                    let idx = Value::int(self.mapper_position(item)?);
                    self.call_method_with_values(mapper.clone(), "AT-POS", vec![idx])?
                }
                _ => Value::NIL,
            };
            // A Failure is no key: it throws as it is looked at.
            Self::unhandled_failure_error(&mapped)?;
            let mapped = if let ValueView::LazyList(ll) = mapped.view() {
                Value::array(self.force_lazy_list_bridge(&ll)?)
            } else {
                mapped
            };
            // ADR-0058: a mapper whose body is a `map`/`grep` hands back a
            // not-yet-run Seq, and `classify_paths` reads its
            // elements through pure code (`list_items`), which cannot pull. Without
            // this the whole categorization came out empty
            // (`roast/S32-list/categorize.t`'s multi-level row). The sibling
            // `LazyList` force above is the same guard for the older deferral.
            self.reify_map_grep_seq(&mapped)?;
            self.reify_gather_seq(&mapped)?;

            let mapped_item = if let Some(as_fn) = &as_mapper {
                let _loop = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
                let made = loop {
                    let item = callable_item(item);
                    match self.call_classify_callable(as_fn, &mut light_as, item, bare_items) {
                        Err(e) if e.is_own_redo() => {}
                        made => break made,
                    }
                };
                match made {
                    Err(e) if e.is_own_last() => break,
                    Err(e) if e.is_own_next() => continue,
                    made => made?,
                }
            } else {
                item.clone()
            };
            // The bucket has containers of its own.
            let mapped_item = mapped_item.into_deref();

            if bag_counts.is_some() || mix_counts.is_some() {
                for path in bucket_paths.of(mapped)? {
                    let (key, elem) = crate::runtime::utils::quanthash_elem_entry(&path[0]);
                    if let Some(counts) = bag_counts.as_mut() {
                        crate::runtime::utils::record_quanthash_original(
                            &mut bag_originals,
                            &key,
                            &elem,
                        );
                        *counts.entry(key.clone()).or_default() += 1;
                    }
                    if let Some(counts) = mix_counts.as_mut() {
                        crate::runtime::utils::record_quanthash_original(
                            &mut mix_originals,
                            &key,
                            &elem,
                        );
                        {
                            let e = counts.entry(key).or_insert(crate::value::MixWeight::Int(0));
                            *e = crate::builtins::mix_weight::add(e.clone(), crate::value::MixWeight::Int(1));
                        }
                    }
                }
                continue;
            }

            for path in &bucket_paths.of(mapped)? {
                if let Some(first) = path.first()
                    && keep_object_keys
                    && !matches!(first.view(), ValueView::Str(_))
                {
                    object_keys
                        .entry(bucket_key(first, true))
                        .or_insert_with(|| first.clone());
                }
                if let (Some(target), [first, ..]) = (into_hash.as_ref(), path.as_slice()) {
                    let bucket = buckets.get(&bucket_key(first, keep_object_keys));
                    self.check_classify_bucket(target, bucket, path, &mapped_item)?;
                }
                // A Slip of the `:as` mapper is pushed one element at a time.
                let slipped = as_mapper.is_some().then(|| mapped_item.view());
                let filed = if let Some(ValueView::Slip(elements)) = slipped {
                    file_slip(&mut buckets, path, &elements, keep_object_keys)?
                } else {
                    insert_nested_bucket(&mut buckets, path, mapped_item.clone(), keep_object_keys)?
                };
                if !filed {
                    let type_name = if into_target.is_none() { "Hash[Mu,Mu,Any]" } else { "Hash" };
                    crate::builtins::method_table::mutating::hash::warn_trailing_item(self, type_name, true)?;
                }
            }
        }

        // A quant hash target takes the new weights itself, and is the answer.
        if let Some(target) = into_target.as_ref().filter(|_| bag_counts.is_some() || mix_counts.is_some()) {
            let mut target = target.deref_container().descalarize().clone();
            if let Some(counts) = bag_counts {
                target.with_bag_mut(|bag, _| {
                    let data = crate::value::gc_data_mut(bag);
                    data.counts = counts;
                    data.original_keys = Some(bag_originals);
                });
            } else if let Some(weights) = mix_counts {
                target.with_mix_mut(|mix, _| {
                    let data = crate::value::gc_data_mut(mix);
                    data.weights = weights;
                    data.original_keys = Some(mix_originals);
                });
            }
            return Ok(target);
        }

        // Write back result to the caller's variable if :into was specified
        {
            let has_proxy = into_target_raw
                .as_ref()
                .is_some_and(|value| matches!(value.view(), ValueView::Proxy { .. }));
            let has_varname = into_varname.is_some();
            if has_proxy || has_varname {
                let mut updated: Option<Value> = None;
                if into_target.is_some() {
                    updated = Some(classify_finish_hash(
                        buckets.clone(),
                        object_keys.clone(),
                        into_key_type
                            .clone()
                            .or_else(|| (!object_keys.is_empty()).then(|| "Any".to_string())),
                    ));
                }
                if let Some(new_value) = updated {
                    if has_proxy {
                        self.store_proxy_lvalue(&into_target_raw.unwrap(), new_value)?;
                    } else if let Some(target) = into_target.as_ref().map(|t| t.clone().into_deref())
                        && Self::container_rebuild_in_place(&target, &new_value).is_some()
                    {
                        // The `:into` argument is the caller's aggregate itself:
                        // the rebuilt buckets are copied into its own node, so
                        // every holder of it (the caller's slot, a closure, a
                        // `:=` alias) sees them and no name is resolved
                        // (ADR-19693 D1, stage 5).
                    } else if let Some(ref vname) = into_varname {
                        // ADR-0039 slice 2: `:into(%h)` mutates the CALLER's
                        // hash, so the rebuilt buckets must be written through
                        // its own node -- a bare-name env replacement leaves
                        // the caller's local slot on the original container.
                        self.store_container_preserving_identity(vname, new_value);
                    }
                }
            }
        }


        // The standalone `.classify`/`.categorize` (no `:into` target) mints a
        // fresh `Hash[Mu,Mu]` (the `:{...}` shape); `classify-list`/`:into(%h)`
        // classify into an existing container and keep its type.
        let key_type = if into_target.is_none() {
            Some("Mu".to_string())
        } else {
            into_key_type.or_else(|| (!object_keys.is_empty()).then(|| "Any".to_string()))
        };
        Ok(classify_finish_hash(buckets, object_keys, key_type))
    }

    /// Refuse to file `item` under `path` in the hash `target`, whose entry for
    /// the first key is `bucket`: a new entry whose key or container is not of
    /// the hash's types, or an entry that holds a value to which nothing can be
    /// pushed.
    // Cost: O(1) for an entry that is a bucket; else as the type checks.
    fn check_classify_bucket(
        &mut self,
        target: &Value,
        bucket: Option<&Value>,
        path: &[Value],
        item: &Value,
    ) -> Result<(), RuntimeError> {
        let ValueView::Hash(map) = target.view() else {
            return Ok(());
        };
        if let Some(held) = bucket {
            let is_bucket =
                held.with_deref(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_)));
            if !is_bucket && crate::runtime::types::value_is_defined(held) {
                let held = held.deref_container();
                if path.len() == 1 {
                    self.call_method_with_values(held, "push", vec![item.clone()])?;
                } else {
                    return Err(RuntimeError::new(format!(
                        "Type {} does not support associative indexing.",
                        crate::runtime::value_type_name(&held)
                    )));
                }
            }
            return Ok(());
        }
        self.validate_object_hash_index(target, &path[0])?;
        let Some(of) = map.value_type.clone().filter(|of| !matches!(of.as_str(), "" | "Any" | "Mu"))
        else {
            return Ok(());
        };
        let made = if path.len() == 1 {
            Value::real_array(Vec::new())
        } else {
            Value::hash(ValueMap::default())
        };
        if self.declared_type_accepts(&of, &made)? {
            return Ok(());
        }
        let element = match map.descriptor_name.as_deref() {
            Some(name) if map.key_type.is_none() => {
                format!("{name}{{'{}'}}", path[0].to_string_value())
            }
            Some(name) => name.to_string(),
            None => "$".to_string(),
        };
        Err(self.type_check_element_failure(&element, &of, &made))
    }

    /// The index `item` is in a positional mapper: a string is read as a
    /// number, and one that is none throws.
    // Cost: O(l), l = the length of a string; else O(1).
    fn mapper_position(&mut self, item: &Value) -> Result<i64, RuntimeError> {
        let item = item.descalarize();
        if !matches!(item.view(), ValueView::Str(_)) {
            return Ok(crate::runtime::to_int(item));
        }
        let number = self.call_method_with_values(item.clone(), "Int", Vec::new())?;
        Self::unhandled_failure_error(&number)?;
        Ok(crate::runtime::to_int(&number))
    }

    /// Call a classify/categorize mapper (the classifier or the `:as` mapper)
    /// with `arg` both as the sole positional argument and as the
    /// dynamically-scoped topic `$_`.
    ///
    /// A bare WhateverCode mapper (`*.key`) compiles to a one-param closure
    /// whose param is literally named `"_"` — and `legacy_has_plain_positional_param`
    /// (`runtime/types/binding_signature.rs`) deliberately excludes `"_"` from
    /// ordinary positional binding: that shape's implicit argument is meant to
    /// arrive through the topic, set by whoever calls it (`.map`/`.grep`
    /// already do this per-element via `vm_call_map_block`'s `explicit_topic`),
    /// not through a real positional bind. Calling it with `call_sub_value`
    /// alone left `$_` unset, so `*.key` over a Pair/ValuePair element saw an
    /// `Any` invocant and `.key` failed (Acme::Insult::Lala's
    /// `.flat.classify(*.key, as => *.value)`).
    ///
    /// `light`: `func` for the light call, which is asked first.
    /// `bare`: an `arg` that is no container was not in one.
    fn call_classify_callable(
        &mut self,
        func: &Value,
        light: &mut crate::vm::LightMapper,
        arg: Value,
        bare: bool,
    ) -> Result<Value, RuntimeError> {
        if let Some(result) = self.call_light_mapper(light, &arg) {
            return result;
        }
        if let Some(result) = self.try_native_call_closure_light(func, std::slice::from_ref(&arg))
        {
            return result;
        }
        let saved_topic = self.env.get("_").cloned();
        let saved_dollar_topic = self.env.get("$_").cloned();
        self.env.insert("_".to_string(), arg.clone());
        self.env.insert("$_".to_string(), arg.clone());
        let result = if bare && matches!(func.view(), ValueView::Sub(_)) {
            let site = crate::vm::TopicArgSite {
                value_decides: true,
                ..Default::default()
            };
            // The value, as `call_sub_value` answers: every call of a mapper
            // that stores into an outer variable answers that one container.
            self.vm_call_on_value_at(func.clone(), vec![arg], None, site)
                .map(|v| v.deref_container())
        } else {
            self.call_sub_value(func.clone(), vec![arg])
        };
        match saved_topic {
            Some(v) => self.env.insert("_".to_string(), v),
            None => self.env.remove("_"),
        };
        match saved_dollar_topic {
            Some(v) => self.env.insert("$_".to_string(), v),
            None => self.env.remove("$_"),
        };
        result
    }


}

/// Wrap classify's bucket map in a `Hash`, marking it an *object hash*
/// (typed keys) when any classifier key was non-`Str` (e.g. a Junction). An
/// object hash makes `$result{ $key }` a by-key lookup rather than junction
/// autothreading, and `.keys` yield the real key objects.
/// Itemize each bucket's value list so `%classified<key>` behaves as a
/// single (non-flattening) array — Raku stores each bucket as `$[...]`, so
/// `my @a = %c<k>` yields one element and `for %c<k> {}` runs once. Recurses
/// into nested categorize buckets (multi-level paths become nested hashes).
fn itemize_bucket_value(mut v: Value, object_hash: bool) -> Value {
    if matches!(v.view(), ValueView::Array(..)) {
        let (items, kind) = v.into_array().unwrap();
        return Value::array_with_kind(items, kind.itemize());
    }
    v.with_hash_mut(|arc| {
        {
            let data = crate::gc::Gc::make_mut(arc);
            let keys: Vec<String> = data.map.keys().cloned().collect();
            for k in keys {
                if let Some(val) = data.map.remove(&k) {
                    data.map
                        .insert(k, itemize_bucket_value(val, object_hash));
                }
            }
            // When the top-level result is an object hash (standalone
            // classify/categorize, or `:into` an object hash), the nested
            // multi-level buckets are `Mu`-keyed object hashes too, like
            // raku. Classifying into a PLAIN hash keeps plain nested
            // buckets.
            if object_hash {
                data.key_type = Some("Mu".to_string());
            }
        }
        if object_hash {
            crate::runtime::utils::ensure_object_hash_which_keys(arc);
        }
    });
    v
}

/// Finish a classify/categorize bucket map: itemize the bucket values,
/// then (when `key_type` is `Some`) mark the result an object hash and
/// re-key it by `.WHICH` from the recorded key objects. The standalone
/// `.classify`/`.categorize` pass `Some("Mu")` — raku returns the same
/// `Hash[Mu,Mu]` shape as a `:{...}` literal; the `:into` forms pass the
/// target's own key type so the target's identity is preserved.
fn classify_finish_hash(
    buckets: ValueMap,
    object_keys: ValueMap,
    key_type: Option<String>,
) -> Value {
    let buckets: ValueMap = buckets
        .into_iter()
        .map(|(k, v)| (k, itemize_bucket_value(v, key_type.is_some())))
        .collect();
    let mut hash = Value::hash(buckets);
    hash.with_hash_mut(|arc| {
        {
            let data = crate::gc::Gc::make_mut(arc);
            data.key_type = key_type.clone();
            if !object_keys.is_empty() {
                data.original_keys = Some(object_keys.clone());
            }
        }
        if arc.key_type.is_some() {
            crate::runtime::utils::ensure_object_hash_which_keys(arc);
        }
    });
    hash
}

/// Refuse an `:into` target that counts nothing: an immutable Bag or Mix, and
/// a Set of either kind or a Map, which have no `classify-list`.
// Cost: O(1).
fn refuse_classify_target(name: &str, target: &Value) -> Result<(), RuntimeError> {
    let method = format!("{name}-list");
    let name = crate::runtime::value_type_name(target);
    match target.descalarize().view() {
        ValueView::Bag(_, false) | ValueView::Mix(_, false) => Err(RuntimeError::new(format!(
            "Cannot call '{method}' on an immutable '{name}'"
        ))),
        ValueView::Set(..) => Err(RuntimeError::meta_method_not_found(&method, name)),
        ValueView::Hash(_) if target.descalarize().is_immutable_map() => {
            Err(RuntimeError::meta_method_not_found(&method, name))
        }
        _ => Ok(()),
    }
}
