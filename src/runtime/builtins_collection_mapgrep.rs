use super::builtins_collection::format_first_result;
use super::*;

impl Interpreter {
    // Cost: O(n) to collect the list, n = elements; a junction of Callables
    // multiplies it by the junction's values.
    pub(super) fn builtin_map(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `map(&code, +values)`: a junction of Callables does not bind `&code`,
        // so the sub call autothreads over it (`map(any(*+1, *+2), 1, 2)` is
        // `any((2 3), (3 4))`). The method form refuses it instead (#21223).
        if let Some(ValueView::Junction { kind, values }) = args.first().map(Value::view) {
            let mut threaded = Vec::with_capacity(values.len());
            for code in values.iter() {
                let mut call_args = args.to_vec();
                call_args[0] = code.clone();
                threaded.push(self.builtin_map(&call_args)?);
            }
            return Ok(Value::junction(kind, threaded));
        }
        let func = self.loop_callback(args.iter().take(1).cloned().collect()).pop();
        let arg_sources = self.dispatch.call_arg_sources.clone().unwrap_or_default();
        // Check if the source is a single named array variable for rw writeback
        let source_var = if args.len() == 2 {
            arg_sources
                .get(1)
                .and_then(|entry| entry.as_ref())
                .filter(|name| name.starts_with('@'))
                .cloned()
        } else {
            None
        };
        if args.len() == 2 && crate::runtime::comb_regex_lazy::routes_to_method_form(&args[1]) {
            let method_args: Vec<Value> = func.into_iter().collect();
            return self.call_method_with_values(args[1].clone(), "map", method_args);
        }
        let mut list_items = Vec::new();
        // Rakudo's `map(&code, +values)` slurps under the single-argument rule:
        // exactly one list argument is flattened into its elements, but two or
        // more are each one element of their own. So
        // `map -> [$a, $b] {...}, (1,2), (3,4)` runs the block twice over two
        // pairs, not four times over four Ints — which is what makes
        // `Digest::RIPEMD`'s `map -> [&a,$b,@c,$d] {...}, (...), (...)` bind.
        let single_arg_rule = args.len() <= 2;
        for (idx, arg) in args.iter().skip(1).enumerate() {
            // ADR-0054 S2: a `Slip` ALWAYS flattens into a slurpy list
            // context, regardless of `single_arg_rule` -- see the identical
            // note in `builtin_grep`.
            if let ValueView::Slip(items) = arg.view() {
                list_items.extend(items.iter().cloned());
                continue;
            }
            if !single_arg_rule {
                list_items.push(arg.clone());
                continue;
            }
            // Check if this argument came from a $ variable (itemized container).
            // Scalar variables don't have a sigil prefix in arg_sources, while
            // @array and %hash variables start with '@' and '%' respectively.
            let is_itemized = arg_sources
                .get(idx + 1)
                .and_then(|entry| entry.as_ref())
                .is_some_and(|name| {
                    !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&')
                });
            // A `Seq` always flattens as a map list argument, even from a
            // scalar `$` source (`my $s = (1,2,3).Seq; map {...}, $s` iterates
            // its three elements in Rakudo) — a Seq is a sequence, not an
            // itemizable container. `dir` returns a Seq, so `map {...}, dir`
            // must iterate the IO::Path entries, not the whole Seq.
            if let ValueView::Seq(items) = arg.view() {
                list_items.extend(items.iter().cloned());
            } else if !is_itemized && crate::runtime::utils::is_shaped_array(arg) {
                list_items.extend(crate::runtime::utils::shaped_array_leaves(arg));
            } else if is_itemized {
                // Itemized containers (from $ variables) are NOT flattened
                list_items.push(arg.clone());
            } else {
                match arg.view() {
                    // An itemized array/list value (`$[...]` / `$(...)`, e.g. a
                    // sub-call result) is a single item regardless of arg source.
                    ValueView::Array(_, kind) if kind.is_itemized() => list_items.push(arg.clone()),
                    ValueView::Array(items, ..) => list_items.extend(items.iter().cloned()),
                    ValueView::Seq(items) => list_items.extend(items.iter().cloned()),
                    // An itemized hash (`$(%h)`, `%h.item`) is a single item, like the
                    // itemized Array arm above; only a bare one flattens to its pairs.
                    ValueView::Hash(map) if !arg.hash_is_itemized() => {
                        // Hashes in list context flatten to key-value Pairs.
                        // ADR-0021 I2: data-minted pairs default positional.
                        for (k, v) in map.iter() {
                            list_items.push(Value::value_pair(Value::str(k.clone()), v.clone()));
                        }
                    }
                    _ if arg.is_range() => {
                        // Route ranges through the unified pull iterator so an
                        // open-ended range (`1..Inf` == `Range(1, i64::MAX)`) is
                        // truncated at the cap instead of panicking with
                        // `capacity overflow` (analysis-2026-09 §8.2).
                        list_items.extend(crate::runtime::value_iterator::materialize_capped(
                            arg,
                            crate::runtime::utils::MAX_RANGE_EXPAND as usize,
                        ));
                    }
                    _ => list_items.push(arg.clone()),
                }
            }
        }
        if source_var.is_some() {
            // The listop twin of the method form's rw path (ADR-0058 §9.4):
            // `map { $_++ }, @a` writes its mutations back into `@a`, and used
            // to run the whole map RIGHT HERE to do it. It defers like every
            // other `.map` now; `SeqSource::MapGrep::rw_source` carries the
            // source container so the pull can publish the writeback in place,
            // with no frame and no name — which also keeps the container's
            // element-type metadata that the old `Value::real_array` rebuild
            // dropped.
            Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(list_items)),
                pos: 0,
                func,
                fatal: self.module.fatal_mode,
                mode: crate::value::MapGrepMode::MapRw(args[1].clone()),
                plan: Default::default(),
            }))
        } else {
            // Same deferral as dispatch_map_method: a callback containing
            // `return` must not run until the Seq is forced. A `...` stub
            // goes through `SeqSource::MapGrep` like everything else — see
            // the comment there.
            // ADR-0058 step 3: the listop `map &f, @xs` form defers exactly as
            // the method form does — the callback runs when something consumes
            // the Seq, not here. Without this the listop answered a `List`
            // where rakudo answers a `Seq`, ran its side effects at the call
            // instead of at first consumption, and let a `die` inside the
            // callback be caught by a `try` that merely enclosed the `map`.
            Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(list_items)),
                pos: 0,
                func,
                fatal: self.module.fatal_mode,
                mode: crate::value::MapGrepMode::Map,
                plan: Default::default(),
            }))
        }
    }

    pub(super) fn builtin_grep(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Parse named adverbs (:k, :v, :kv, :p) from args
        let mut has_k = false;
        let mut has_kv = false;
        let mut has_p = false;
        let mut positional_args: Vec<Value> = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "k" => has_k = value.truthy(),
                ValueView::Pair(key, value) if key == "kv" => has_kv = value.truthy(),
                ValueView::Pair(key, value) if key == "p" => has_p = value.truthy(),
                ValueView::Pair(key, value) if key == "v" => {
                    if !value.truthy() {
                        return Err(RuntimeError::new(
                            "X::Adverb: Unexpected adverb 'v' passed to grep",
                        ));
                    }
                }
                _ => positional_args.push(arg.clone()),
            }
        }
        let args = &positional_args;
        let func = args.first().cloned();
        // Check if the matcher is a Bool — this is always an error.
        // `grep $_ == 1, 1,2,3` passes a Bool as the matcher.
        if let Some(ValueView::Bool(_)) = func.as_ref().map(Value::view) {
            return Err(RuntimeError::match_bool(".grep"));
        }
        if args.len() == 1
            && matches!(
                args[0].view(),
                ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_)
            )
        {
            return Err(RuntimeError::typed_msg(
                "X::Match::Bool",
                "Cannot use Bool as Matcher with '.match'. Did you mean to use $_ ~~ ... instead?",
            ));
        }
        if args.len() == 2 && crate::runtime::comb_regex_lazy::routes_to_method_form(&args[1]) {
            let mut method_args: Vec<Value> = func.into_iter().collect();
            if has_k {
                method_args.push(Value::pair("k".to_string(), Value::TRUE));
            } else if has_kv {
                method_args.push(Value::pair("kv".to_string(), Value::TRUE));
            } else if has_p {
                method_args.push(Value::pair("p".to_string(), Value::TRUE));
            }
            return self.call_method_with_values(args[1].clone(), "grep", method_args);
        }
        let mut list_items = Vec::new();
        // `grep(&matcher, +values)` slurps under the same single-argument rule
        // as `map` above: two or more list arguments are two or more elements.
        let single_arg_rule = args.len() <= 2;
        for arg in args.iter().skip(1) {
            // ADR-0054 S2: a `Slip` ALWAYS flattens into a slurpy list
            // context (`+@list`), regardless of how many other list
            // arguments were given -- unlike Array/Seq, this is not gated by
            // `single_arg_rule`. Call-site `|EXPR` spreading no longer
            // pre-flattens an ordinary (non-`|`) Slip-valued argument before
            // grep ever sees it, so grep must flatten it here itself, same
            // as slurpy signature binding already does for user subs (§2.3).
            if let ValueView::Slip(items) = arg.view() {
                list_items.extend(items.iter().cloned());
                continue;
            }
            if !single_arg_rule {
                list_items.push(arg.clone());
                continue;
            }
            match arg.view() {
                // Only flatten List-kind arrays (from @-sigiled variables).
                // Array-kind (from [...] literals) are kept as individual items,
                // and itemized (`$(...)` / `$[...]`) values are a single item.
                ValueView::Array(items, kind)
                    if matches!(kind, crate::value::ArrayKind::List)
                        || (matches!(kind, crate::value::ArrayKind::Array) && args.len() == 2) =>
                {
                    list_items.extend(items.iter().cloned());
                }
                // A Seq (e.g. the result of `@a.sort`) is an iterable sequence and
                // is flattened into grep's list, mirroring `map` (which already
                // handles `Seq`). Without this, `grep { ... }, @a.sort`
                // greps over a single one-element list.
                ValueView::Seq(items) => {
                    list_items.extend(items.iter().cloned());
                }
                // A bare Hash in list context contributes its key-value Pairs,
                // so a matcher can use Pair methods such as `.value`. This is
                // the listop counterpart of the hash handling in `builtin_map`.
                ValueView::Hash(map) if !arg.hash_is_itemized() => {
                    for (key, value) in map.iter() {
                        list_items.push(map.typed_pair(key, value.clone()));
                    }
                }
                _ if arg.is_range() => {
                    // Route ranges through the unified pull iterator so an
                    // open-ended range (`1..Inf` == `Range(1, i64::MAX)`) is
                    // truncated at the cap instead of panicking with
                    // `capacity overflow` (analysis-2026-09 §8.2).
                    list_items.extend(crate::runtime::value_iterator::materialize_capped(
                        arg,
                        crate::runtime::utils::MAX_RANGE_EXPAND as usize,
                    ));
                }
                _ => list_items.push(arg.clone()),
            }
        }
        if has_k || has_kv || has_p {
            let original_items = list_items.clone();
            let (filtered, matched_indices) =
                self.eval_grep_over_items_indexed(func, list_items)?;
            // The grep loop's own indices, where it has them: re-deriving them
            // by scanning the source for a value `===` to each result element
            // cannot find a `Proxy` slot, which shifts every key after it.
            let indices = match matched_indices {
                Some(indices) => indices,
                None => crate::runtime::methods_collection_ops::compute_grep_indices(
                    &original_items,
                    &filtered,
                ),
            };
            if has_k {
                let idx_vals: Vec<Value> = indices.iter().map(|&i| Value::int(i as i64)).collect();
                Ok(Value::array(idx_vals))
            } else if has_kv {
                let items = if let ValueView::Array(items, ..) = filtered.view() {
                    items.to_vec()
                } else {
                    vec![filtered]
                };
                let mut result = Vec::new();
                for (i, item) in indices.iter().zip(items.iter()) {
                    result.push(Value::int(*i as i64));
                    result.push(item.clone());
                }
                Ok(Value::array(result))
            } else {
                // :p
                let items = if let ValueView::Array(items, ..) = filtered.view() {
                    items.to_vec()
                } else {
                    vec![filtered]
                };
                let mut result = Vec::new();
                for (i, item) in indices.iter().zip(items.iter()) {
                    // The key is the Int index (`3 => v`), not a Str ("3" => v).
                    result.push(Value::value_pair(Value::int(*i as i64), item.clone()));
                }
                Ok(Value::array(result))
            }
        } else {
            // The sub form returns a Seq like the method form (raku: `grep
            // *.so, @a` is a Seq, and a `--> Seq` return constraint on a sub
            // that ends in a grep call must pass).
            // ADR-0058 step 3b: the listop `grep &f, @xs` defers exactly as the
            // method form does -- the callback runs when something consumes the
            // Seq. The adverbed forms above keep the eager path; they need
            // positional indices over the whole result.
            // A single concrete-array source takes the same promoting arm the
            // method form does, so `grep({ $_ = 5 }, @a)` writes back through
            // `$_` into `@a` (rakudo: `[5 5 5]`). `builtin_grep` had no
            // `source_var` branch at all, which is why that row of ADR-0058
            // §9.2's table was wrong before deferral and would have stayed
            // wrong after it.
            // ... but ONLY for a source whose elements this call actually
            // greps over. An itemized array (`$(1,2,3)` / `$[1,2,3]`) is a
            // single item under the single-argument rule, so it must keep the
            // plain arm and grep the one already-built `list_items` entry --
            // routing it through the promoting arm greps its ELEMENTS instead
            // (`t/map-grep-itemized-arg.t`).
            let mode = match args.get(1).map(Value::view) {
                Some(ValueView::Array(_, kind))
                    if args.len() == 2 && !kind.is_itemized() && single_arg_rule =>
                {
                    crate::value::MapGrepMode::GrepArray(args[1].clone())
                }
                _ => crate::value::MapGrepMode::Grep,
            };
            Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(list_items)),
                pos: 0,
                func,
                fatal: self.module.fatal_mode,
                mode,
                plan: Default::default(),
            }))
        }
    }

    /// `snip(matcher, +values)` — split a list at positions where the matcher stops matching.
    pub(super) fn builtin_snip(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Err(RuntimeError::new("Too few positionals passed to 'snip'"));
        }
        let matcher = args[0].clone();
        let mut list_items = Vec::new();
        for arg in args.iter().skip(1) {
            match arg.view() {
                ValueView::Array(items, ..) => list_items.extend(items.iter().cloned()),
                _ => list_items.push(arg.clone()),
            }
        }
        self.eval_snip(matcher, list_items)
    }

    /// Core snip implementation shared by both sub and method forms.
    pub(crate) fn eval_snip(
        &mut self,
        matcher: Value,
        items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // Extract the list of matchers: if matcher is a list/array of callables/types,
        // use them in sequence; otherwise treat as a single matcher.
        let matchers: Vec<Value> = match matcher.view() {
            ValueView::Array(elems, ..) => elems.iter().cloned().collect(),
            ValueView::Seq(elems) => elems.iter().cloned().collect(),
            ValueView::Slip(elems) => elems.iter().cloned().collect(),
            _ => vec![matcher.clone()],
        };

        let mut result_groups: Vec<Value> = Vec::new();
        let mut current_group: Vec<Value> = Vec::new();
        let mut matcher_idx: usize = 0;

        for item in items {
            let current_matcher = matchers.get(matcher_idx);
            let matched = if let Some(m) = current_matcher {
                self.snip_matches(&item, m)?
            } else {
                // No more matchers — everything goes into the last group
                true
            };

            if matched {
                current_group.push(item);
            } else {
                // Snip here: save current group and start a new one
                result_groups.push(Value::array(current_group));
                current_group = vec![item];
                matcher_idx += 1;
            }
        }
        // Push the final group
        if !current_group.is_empty() {
            result_groups.push(Value::array(current_group));
        }

        // `snip` yields a `Seq` of `List`s (`.snip(...).raku` is `(...).Seq`).
        Ok(Value::seq(result_groups))
    }

    /// Check if a value matches a snip matcher (Callable or type object).
    fn snip_matches(&mut self, item: &Value, matcher: &Value) -> Result<bool, RuntimeError> {
        if matches!(matcher.view(), ValueView::Sub(_)) {
            let pred = self.call_sub_value(matcher.clone(), vec![item.clone()])?;
            Ok(self.eval_predicate_truthy(&pred))
        } else {
            self.try_smart_match(item, matcher)
        }
    }

    /// If `v` is a Buf/Blob, return its element bytes as a list of Int values.
    /// Raku iterates a Blob as its bytes, so list methods (`map`/`grep`/`first`)
    /// must expand it rather than treating the whole Blob as a single element.
    /// (Note: list-*assignment* keeps a Blob as one element — `my @a = $buf` —
    /// so this is used only by the iterating methods, not `value_to_list`.)
    pub(crate) fn buf_as_byte_items(v: &Value) -> Option<Vec<Value>> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = v.view()
            && crate::runtime::utils::is_native_elems_class(&class_name.resolve())
            && let Some(bytes) = crate::value::value_buf::buf_elems(&attributes)
        {
            return Some(bytes);
        }
        None
    }

    // Cost: O(n) in the number of searched elements, n = elements across the
    // flattened list arguments (they are gathered into one Vec before the scan,
    // so a match near the front still pays for the gather).
    pub(super) fn builtin_first(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Separate named args (Pairs) from positional args
        let mut positional = Vec::new();
        let mut has_v = false;
        let mut has_neg_v = false;
        let mut has_end = false;
        let mut has_k = false;
        let mut has_kv = false;
        let mut has_p = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "v" => {
                    if value.truthy() {
                        has_v = true;
                    } else {
                        has_neg_v = true;
                    }
                }
                ValueView::Pair(key, value) if key == "end" => {
                    if value.truthy() {
                        has_end = true;
                    }
                }
                ValueView::Pair(key, value) if key == "k" => {
                    has_k = value.truthy();
                }
                ValueView::Pair(key, value) if key == "kv" => {
                    has_kv = value.truthy();
                }
                ValueView::Pair(key, value) if key == "p" => {
                    has_p = value.truthy();
                }
                // `first` validates its adverbs instead of letting an unknown
                // one be swallowed, in the sub form too: rakudo answers
                // `first(* > 1, (1,2,3), :zzz)` with an `X::Adverb` Failure.
                // The method-form twin of this arm is in
                // `methods_collection_ops/first_polymod_tree.rs`.
                ValueView::Pair(key, _) => {
                    return Ok(RuntimeError::unexpected_adverb_failure(
                        std::slice::from_ref(key),
                        "first",
                        "List",
                    ));
                }
                _ => positional.push(arg.clone()),
            }
        }
        if has_neg_v {
            return Err(RuntimeError::new(
                "Throwing `:!v` on first is not supported",
            ));
        }
        let _ = has_v; // :v is the default behavior
        // Check for conflicting adverbs (X::Adverb)
        {
            let adverb_count = has_k as u8 + has_kv as u8 + has_p as u8;
            if adverb_count > 1 {
                let mut names = Vec::new();
                if has_k {
                    names.push("k");
                }
                if has_kv {
                    names.push("kv");
                }
                if has_p {
                    names.push("p");
                }
                let adverb_list = names
                    .iter()
                    .map(|n| format!("'{}'", n))
                    .collect::<Vec<_>>()
                    .join(", ");
                let mut err = RuntimeError::new(format!(
                    "Unsupported combination of adverbs ({}) passed to first on\n'List'.",
                    adverb_list
                ));
                err.exception = Some(Box::new(Value::make_instance(
                    crate::symbol::Symbol::intern("X::Adverb"),
                    std::collections::HashMap::new(),
                )));
                return Err(err);
            }
        }
        // Check for Bool matcher (X::Match::Bool)
        if matches!(
            positional.first().map(Value::view),
            Some(ValueView::Bool(_))
        ) {
            return Err(RuntimeError::match_bool(".first"));
        }
        let func = positional.first().cloned();
        // A gather-sourced / infinite-pipe target (same test `map`/`grep` use
        // above) must be pulled incrementally, not forced whole: `first`
        // routes to the method form, which has its own lazy-pull dispatch
        // (`try_lazy_gather_first`) that stops at the first match instead of
        // running the whole (possibly infinite) source. Without this, `first
        // {...}, gather {...}` fell through to the eager list-building loop
        // below, whose `_ => list_items.push(arg.clone())` catch-all pushed
        // the un-pulled `LazyList` as a single opaque item and matched the
        // predicate against the pipe itself instead of its elements.
        if positional.len() == 2 && crate::runtime::comb_regex_lazy::routes_to_method_form(&positional[1]) {
            // The matcher, then the adverbs (`:k`, `:end`, ...), as the
            // method form takes them.
            let method_args: Vec<Value> = func
                .into_iter()
                .chain(
                    args.iter()
                        .filter(|a| matches!(a.view(), ValueView::Pair(..)))
                        .cloned(),
                )
                .collect();
            let target = &positional[1];
            // A gather's coroutine list (or a pipe over one) is pulled one
            // element per test, as the method form's VM dispatch does;
            // `call_method_with_values` would force the whole list first.
            if let ValueView::LazyList(ll) = target.view()
                && ll.needs_vm_lazy_dispatch()
                && let Some(result) = self.try_lazy_gather_first(&ll, &method_args)
            {
                return result;
            }
            return self.call_method_with_values(target.clone(), "first", method_args);
        }
        let mut list_items = Vec::new();
        // `first(&test, +values)` slurps under the single-argument rule, the
        // same as `map`/`grep` above: exactly one list argument is flattened
        // into its elements, while two or more are each ONE element of their
        // own (`first { True }, (1,2), (3,4)` answers `(1, 2)`, not `1`).
        let single_arg_rule = positional.len() <= 2;
        for arg in positional.iter().skip(1) {
            // A `Slip` always flattens into a slurpy list, whatever the arity
            // (see the identical note in `builtin_grep`).
            if let ValueView::Slip(items) = arg.view() {
                list_items.extend(items.iter().cloned());
                continue;
            }
            if !single_arg_rule {
                list_items.push(arg.clone());
                continue;
            }
            match arg.view() {
                // An itemized Array/List (`$[1,2]`, `$(1,2)`, `.item`, or an
                // element read out of an Array, which stores it itemized) is
                // ONE item of the list `first` searches, as in `map`/`grep`.
                ValueView::Array(_, kind) if kind.is_itemized() => list_items.push(arg.clone()),
                ValueView::Array(items, ..) => list_items.extend(items.iter().cloned()),
                // A `Seq` always flattens into the list `first` searches, the
                // same as `map`/`grep` (see the identical arm there): a sole
                // Seq argument is the list itself, not one element of it.
                // Without this, `first { .can-install() }, map { ... }, @list`
                // pushed the whole `Seq` as one item and crashed with "No such
                // method 'can-install' for invocant of type 'Seq'" the moment
                // the predicate ran on it -- exactly the shape zef's CLI uses
                // to pick an install target (`Zef/CLI.rakumod`'s `str2cur`).
                ValueView::Seq(items) => list_items.extend(items.iter().cloned()),
                // A bare hash flattens to its pairs; an itemized one (`$(%h)`,
                // `%h.item`) is one item, as in `map`/`grep` above.
                ValueView::Hash(map) if !arg.hash_is_itemized() => {
                    for (k, v) in map.iter() {
                        list_items.push(Value::value_pair(Value::str(k.clone()), v.clone()));
                    }
                }
                _ if arg.is_range() => {
                    // Route ranges through the unified pull iterator so an
                    // open-ended range (`1..Inf` == `Range(1, i64::MAX)`) is
                    // truncated at the cap instead of panicking with
                    // `capacity overflow` (analysis-2026-09 §8.2).
                    list_items.extend(crate::runtime::value_iterator::materialize_capped(
                        arg,
                        crate::runtime::utils::MAX_RANGE_EXPAND as usize,
                    ));
                }
                _ => list_items.push(arg.clone()),
            }
        }
        if let Some((idx, value)) = self.find_first_match_over_items(func, &list_items, has_end)? {
            return Ok(format_first_result(idx, value, has_k, has_kv, has_p));
        }
        Ok(Value::NIL)
    }

    /// Find a variable name in the current environment whose value is identical
    /// (by Arc pointer) to the given value. Used for :into writeback.
    pub(super) fn find_var_by_identity(&self, value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Hash(target_arc) => {
                for (name, env_val) in self.env().iter() {
                    if let ValueView::Hash(env_arc) = env_val.view()
                        && crate::gc::Gc::ptr_eq(&target_arc, &env_arc)
                    {
                        return Some(name.resolve());
                    }
                }
                None
            }
            ValueView::Bag(target_arc, _) => {
                for (name, env_val) in self.env().iter() {
                    if let ValueView::Bag(env_arc, _) = env_val.view()
                        && crate::gc::Gc::ptr_eq(&target_arc, &env_arc)
                    {
                        return Some(name.resolve());
                    }
                }
                None
            }
            ValueView::Mix(target_arc, _) => {
                for (name, env_val) in self.env().iter() {
                    if let ValueView::Mix(env_arc, _) = env_val.view()
                        && crate::gc::Gc::ptr_eq(&target_arc, &env_arc)
                    {
                        return Some(name.resolve());
                    }
                }
                None
            }
            _ => None,
        }
    }
}
