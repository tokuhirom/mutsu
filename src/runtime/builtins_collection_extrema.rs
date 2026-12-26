use super::*;

impl Interpreter {


    /// Determine the arity of a callable for min/max/minmax by-block dispatch.
    /// Returns 1 for sort-key extractors, 2 for comparators.
    pub(crate) fn extrema_callable_arity(&self, callable: &Value) -> usize {
        match callable.view() {
            ValueView::Sub(data) => {
                if data.params.is_empty() {
                    1 // implicit $_ → arity 1
                } else {
                    data.params.len()
                }
            }
            ValueView::WeakSub(weak) => {
                if let Some(data) = weak.upgrade() {
                    if data.params.is_empty() {
                        1
                    } else {
                        data.params.len()
                    }
                } else {
                    2
                }
            }
            ValueView::Routine { .. } => {
                let (params, param_defs) = self.callable_signature(callable);
                if !param_defs.is_empty() {
                    let positional_count = param_defs
                        .iter()
                        .filter(|pd| !pd.named && !pd.slurpy && !pd.double_slurpy)
                        .count();
                    if positional_count > 0 {
                        return positional_count;
                    }
                }
                if params.is_empty() { 1 } else { params.len() }
            }
            _ => 2, // default to comparator
        }
    }

    fn extrema_from_values_by(
        &mut self,
        args: &[Value],
        want_max: bool,
        by: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // Determine if by-block is arity-1 (sort key) or arity-2 (comparator)
        // before borrowing self mutably for the block-call closure.
        let by_arity = by.map(|b| self.extrema_callable_arity(b));
        extrema_from_values_generic(args, want_max, by, by_arity, |c, a| {
            self.call_sub_value(c.clone(), a)
        })
    }


    fn extrema_from_hash(
        &mut self,
        map: &crate::gc::Gc<crate::value::HashData>,
        by: Option<Value>,
        want_max: bool,
    ) -> Result<Value, RuntimeError> {
        let mut best_pair: Option<Value> = None;
        let mut best_key: Option<Value> = None;

        for (k, v) in map.as_ref().iter() {
            // Object hashes store `.WHICH` string keys; expose the original
            // typed key both in the resulting Pair and in the default ordering.
            let pair = map.typed_pair(k, v.clone());
            let key = if let Some(by_callable) = &by {
                match self.call_sub_value(by_callable.clone(), vec![pair.clone()]) {
                    Ok(value) => value,
                    Err(_) => v.clone(),
                }
            } else {
                map.typed_key(k)
            };

            let replace = if let Some(current_key) = &best_key {
                let cmp = crate::runtime::compare_values(&key, current_key);
                (want_max && cmp > 0) || (!want_max && cmp < 0)
            } else {
                true
            };
            if replace {
                best_pair = Some(pair);
                best_key = Some(key);
            }
        }

        Ok(best_pair.unwrap_or_else(|| no_extremum(want_max)))
    }


    /// Cost: O(e) comparisons (or `:by` calls), e = elements of the flattened
    /// arguments; O(1) on a Range.
    pub(super) fn builtin_min(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (adverb, filtered_args) = extract_extrema_adverbs(args);
        if let Some(r) = self.range_extrema_sub_form(&filtered_args, "min", adverb.as_deref()) {
            return r;
        }
        let result = self.builtin_min_inner(&filtered_args)?;
        self.apply_extrema_adverb(&filtered_args, result, false, adverb.as_deref())
            .map(|result| Self::extremum_item(result, adverb.is_some()))
    }

    /// The sub forms `min($range, :k)` / `max($range, :kv)` must use the same
    /// Range-aware index logic as the method forms. When the only candidate is a
    /// Range (no `:by`), delegate to the method dispatch.
    fn range_extrema_sub_form(
        &mut self,
        filtered_args: &[Value],
        method: &str,
        adverb: Option<&str>,
    ) -> Option<Result<Value, RuntimeError>> {
        let [only] = filtered_args else { return None };
        if !crate::runtime::builtins_collection_minmax::value_is_rangey(only) {
            return None;
        }
        let has_by = filtered_args.iter().any(|a| {
            matches!(
                a.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            ) || matches!(a.view(), ValueView::Pair(n, _) if n == "by")
        });
        if has_by {
            return None;
        }
        let method_args = match adverb {
            Some(a) => vec![Value::pair(a.to_string(), Value::TRUE)],
            None => vec![],
        };
        Some(self.call_method_with_values(only.clone(), method, method_args))
    }

    fn builtin_min_inner(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let by = args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, value) if name == "by" => Some(value.clone()),
            ValueView::ValuePair(key, value)
                if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by") =>
            {
                Some(value.clone())
            }
            _ => None,
        });
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| {
                !matches!(arg.view(), ValueView::Pair(name, _) if name == "by")
                    && !matches!(arg.view(), ValueView::ValuePair(key, _) if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by"))
            })
            .cloned()
            .collect();

        if positional.len() == 1
            && let ValueView::Hash(map) = positional[0].view()
        {
            return self.extrema_from_hash(&map, by, false);
        }
        if positional.len() == 1
            && let ValueView::Instance { class_name, .. } = positional[0].view()
            && class_name == crate::sym!("Hash")
        {
            let method_args = by.map_or_else(Vec::new, |v| vec![v]);
            return self.call_method_with_values(positional[0].clone(), "min", method_args);
        }
        if positional.is_empty() {
            return Ok(no_extremum(false));
        }
        self.extrema_from_values_by(&positional, false, by.as_ref())
    }

    /// Cost: O(e) comparisons (or `:by` calls), e = elements of the flattened
    /// arguments; O(1) on a Range.
    pub(super) fn builtin_max(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (adverb, filtered_args) = extract_extrema_adverbs(args);
        if let Some(r) = self.range_extrema_sub_form(&filtered_args, "max", adverb.as_deref()) {
            return r;
        }
        let result = self.builtin_max_inner(&filtered_args)?;
        self.apply_extrema_adverb(&filtered_args, result, true, adverb.as_deref())
            .map(|result| Self::extremum_item(result, adverb.is_some()))
    }

    /// `max` and `min` keep the extremum in a scalar, so a list comes back as
    /// one item. An adverb answers a list of places instead.
    // Cost: O(1).
    fn extremum_item(result: Value, adverb: bool) -> Value {
        if adverb { result } else { Self::itemize_value(result) }
    }

    fn builtin_max_inner(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let by = args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, value) if name == "by" => Some(value.clone()),
            ValueView::ValuePair(key, value)
                if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by") =>
            {
                Some(value.clone())
            }
            _ => None,
        });
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| {
                !matches!(arg.view(), ValueView::Pair(name, _) if name == "by")
                    && !matches!(arg.view(), ValueView::ValuePair(key, _) if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by"))
            })
            .cloned()
            .collect();

        if positional.len() == 1
            && let ValueView::Hash(map) = positional[0].view()
        {
            return self.extrema_from_hash(&map, by, true);
        }
        if positional.len() == 1
            && let ValueView::Instance { class_name, .. } = positional[0].view()
            && class_name == crate::sym!("Hash")
        {
            let method_args = by.map_or_else(Vec::new, |v| vec![v]);
            return self.call_method_with_values(positional[0].clone(), "max", method_args);
        }
        if positional.is_empty() {
            return Ok(no_extremum(true));
        }
        self.extrema_from_values_by(&positional, true, by.as_ref())
    }
}

/// What `min` / `max` answers for nothing to compare: `Inf` / `-Inf`.
// Cost: O(1).
fn no_extremum(want_max: bool) -> Value {
    Value::num(if want_max {
        f64::NEG_INFINITY
    } else {
        f64::INFINITY
    })
}

pub(in crate::runtime) fn failure_exception_from_value(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::failure_class::is_failure_class(class_name) => attributes.as_map().get(crate::sym!("exception")).cloned(),
        ValueView::Mixin(inner, mixins) => {
            if let Some(mixed) = mixins.get("Failure")
                && let Some(ex) = failure_exception_from_value(mixed)
            {
                return Some(ex);
            }
            failure_exception_from_value(inner)
        }
        _ => None,
    }
}

fn is_failure_like(value: &Value) -> bool {
    failure_exception_from_value(value).is_some()
}

/// The min/max fold over a flat list of values; the `:by` block is called
/// through `call`. The `min`/`max` rows and the `min`/`max` routines reach it
/// through `extrema_from_values_by` (the VM's `try_native_extrema` is gone,
/// ADR-11276 §9.204), so the flatten / failure / `Any`-filter / fold logic
/// exists once. `by_arity` is the resolved arity of `by`
/// (`extrema_callable_arity`); 1 = sort-key mapper, otherwise a comparator.
pub(crate) fn extrema_from_values_generic<F>(
    args: &[Value],
    want_max: bool,
    by: Option<&Value>,
    by_arity: Option<usize>,
    mut call: F,
) -> Result<Value, RuntimeError>
where
    F: FnMut(&Value, Vec<Value>) -> Result<Value, RuntimeError>,
{
    if args.is_empty() {
        return Ok(Value::NIL);
    }

    // Flatten: if a single array/seq/list arg is provided, use its items.
    // `as_list_items` cannot cover `LazyList` (its cache lives behind a
    // `Mutex`, so there is no `&[Value]` to borrow), so a finite one
    // (e.g. a closure `...` sequence the caller already reified via
    // `reify_closure_seq_endpoint`) is handled here instead, by cloning
    // its cached elements. `!is_genuinely_lazy()` excludes an infinite
    // one (`1..Inf`, `... *`) whose cache, if populated at all, is only
    // ever a prefix — that stays a single candidate, same as before.
    let expanded: Vec<Value> = if args.len() == 1 {
        if let Some(items) = args[0].as_list_items() {
            items.to_vec()
        } else if args[0].is_range() {
            // Only a Range with a `:by` gets here: `max($r, :by(-*))`.
            crate::runtime::utils::value_to_list(&args[0])
        } else if let ValueView::LazyList(ll) = args[0].view()
            && !ll.is_genuinely_lazy()
            && let Some(cached) = ll.cache.lock().unwrap().clone()
        {
            cached
        } else {
            args.to_vec()
        }
    } else {
        args.to_vec()
    };

    if expanded.is_empty() {
        // Empty list: return Inf for min, -Inf for max
        return Ok(if want_max {
            Value::num(f64::NEG_INFINITY)
        } else {
            Value::num(f64::INFINITY)
        });
    }

    let failures: Vec<Value> = expanded
        .iter()
        .filter(|v| is_failure_like(v))
        .cloned()
        .collect();
    if failures.len() >= 2
        && let Some(ex) = failure_exception_from_value(&failures[0])
    {
        let mut err = RuntimeError::new(ex.to_string_value());
        err.exception = Some(Box::new(ex));
        return Err(err);
    }
    if failures.len() == 1 {
        return Ok(failures[0].clone());
    }

    let mut filtered: Vec<Value> = expanded
        .iter()
        .filter(|v| crate::runtime::types::value_is_defined(v))
        .cloned()
        .collect();
    if filtered.is_empty() {
        // Nothing but undefined values is an empty list to the fold.
        return Ok(Value::num(if want_max {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        }));
    }

    let mut best = filtered.remove(0);
    for value in filtered {
        let cmp = if let Some(by_block) = by {
            if by_arity == Some(1) {
                // Arity-1: use as sort key extractor
                let key_a = call(by_block, vec![value.clone()])?;
                let key_b = call(by_block, vec![best.clone()])?;
                crate::runtime::compare_values(&key_a, &key_b)
            } else {
                // Arity-2: use as comparator ($^a, $^b) => Order
                let result = call(by_block, vec![value.clone(), best.clone()])?;
                crate::runtime::builtins_collection_minmax::order_to_int(&result)
            }
        } else {
            // `min`/`max` compare with `cmp`, which has one candidate tie.
            if let Some(err) =
                crate::runtime::cmp_candidate_tie::cmp_candidate_tie(&value, &best)
            {
                return Err(err);
            }
            crate::runtime::compare_values(&value, &best)
        };
        if (want_max && cmp > 0) || (!want_max && cmp < 0) {
            best = value;
        }
    }
    Ok(best)
}

/// Whether the value of a `:by` can be called.
// Cost: O(1).
fn by_is_callable(by: &Value) -> bool {
    crate::runtime::refused_argument::may_be_callable(by.deref_container().descalarize())
}

/// Extract named adverbs (:k, :v, :kv, :p) from args for min/max.
pub(crate) fn extract_extrema_adverbs(args: &[Value]) -> (Option<String>, Vec<Value>) {
    let mut adverb = None;
    let mut positional = Vec::new();
    for arg in args {
        match arg.view() {
            // A `:by` that is no `Callable` is no `:&by`, so the candidate
            // without one takes the call.
            ValueView::Pair(name, value) if name == "by" => {
                if by_is_callable(value) {
                    positional.push(arg.clone()); // keep by pair for later extraction
                }
            }
            ValueView::ValuePair(key, value) if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by") =>
            {
                if by_is_callable(value) {
                    positional.push(arg.clone());
                }
            }
            // `:k`/`:v`/`:kv`/`:p` select what the extremum reports. A negated
            // form (`:!k`, Bool false) means "the value" (the default), but in
            // either case the adverb pair must be stripped from the positional
            // candidates so it never participates in the min/max comparison.
            ValueView::Pair(name, value) if matches!(name.as_str(), "k" | "v" | "kv" | "p") => {
                // Of several, the candidate declared first takes the call.
                let rank = |name: &str| ["k", "v", "kv", "p"].iter().position(|known| *known == name);
                if matches!(value.view(), ValueView::Bool(true))
                    && adverb.as_deref().is_none_or(|chosen| rank(name.as_str()) < rank(chosen))
                {
                    adverb = Some(name.clone());
                }
            }
            // Any other NAMED argument is swallowed by the implicit `*%_`
            // every Raku method carries -- it is not a min/max candidate.
            // (A *positional* `Pair`, the `ValuePair` flavour of ADR-0021,
            // still is one: `min((a => 1), (b => 2))` compares Pairs.)
            ValueView::Pair(..) => {}
            _ => positional.push(arg.clone()),
        }
    }
    (adverb, positional)
}
