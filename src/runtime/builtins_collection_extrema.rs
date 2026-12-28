use super::*;

/// Whether a call may leave out the positional parameter `param`.
// Cost: O(1).
fn is_optional(param: &ParamDef) -> bool {
    param.optional_marker || param.default.is_some()
}

/// The number of positionals a `by` block needs: 1 for a block that computes a
/// key (`$_`, or a second parameter that may be left out), 2 for a comparator.
// Cost: O(p), p = parameters.
pub(crate) fn key_or_comparator(params: &[String], defs: &[ParamDef]) -> usize {
    if defs.is_empty() {
        return params.len().max(1);
    }
    let needed = |def: &&ParamDef| !def.named && !def.slurpy && !is_optional(def);
    defs.iter().filter(needed).count().max(1)
}

impl Interpreter {


    /// Determine the arity of a callable for min/max/minmax by-block dispatch.
    /// Returns 1 for sort-key extractors, 2 for comparators.
    pub(crate) fn extrema_callable_arity(&self, callable: &Value) -> usize {
        match callable.view() {
            ValueView::Sub(data) => {
                key_or_comparator(&data.params, &data.param_defs)
            }
            ValueView::WeakSub(weak) => {
                if let Some(data) = weak.upgrade() {
                    key_or_comparator(&data.params, &data.param_defs)
                } else {
                    2
                }
            }
            ValueView::Routine { .. } => {
                let (params, param_defs) = self.callable_signature(callable);
                // A metaoperator (`&infix:<Rcmp>`) compares, though its
                // signature is `|args`.
                if param_defs.iter().any(crate::value::signature::is_capture_param) {
                    return 2;
                }
                if !param_defs.is_empty() {
                    let positional_count = param_defs
                        .iter()
                        .filter(|pd| !pd.named && !pd.slurpy && !pd.double_slurpy)
                        .filter(|pd| !is_optional(pd))
                        .count();
                    if positional_count > 0 {
                        return positional_count;
                    }
                }
                if params.is_empty() { 1 } else { params.len() }
            }
            // Called with an element, which is no cursor.
            _ if Self::is_regex_like_value(callable) => 1,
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
        extrema_from_values_generic(self, args, want_max, by, by_arity)
    }


    /// The extremal Pair of a Hash: by its key, or as `:by` orders the Pairs.
    // Cost: O(e) comparisons (or `:by` calls), e = entries.
    fn extrema_from_hash(
        &mut self,
        map: &crate::gc::Gc<crate::value::HashData>,
        by: Option<Value>,
        want_max: bool,
    ) -> Result<Value, RuntimeError> {
        if by.is_some() {
            let pairs = map
                .as_ref()
                .iter()
                .map(|(k, v)| map.typed_pair(k, v.clone()))
                .collect();
            return self.extrema_from_values_by(&[Value::array(pairs)], want_max, by.as_ref());
        }
        let mut best: Option<(Value, Value)> = None;
        for (k, v) in map.as_ref().iter() {
            // Object hashes store `.WHICH` string keys; expose the original
            // typed key both in the resulting Pair and in the default ordering.
            let key = map.typed_key(k);
            let replace = match &best {
                Some((current, _)) => {
                    let order = self.order_by_cmp(&key, current)?;
                    if want_max { order > 0 } else { order < 0 }
                }
                None => true,
            };
            if replace {
                best = Some((key, map.typed_pair(k, v.clone())));
            }
        }
        Ok(best.map_or_else(|| no_extremum(want_max), |(_, pair)| pair))
    }

    /// Cost: O(e) comparisons (or `:by` calls), e = elements of the flattened
    /// arguments; O(1) on a Range.
    pub(super) fn builtin_min(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (adverb, filtered_args) = extract_extrema_adverbs(args);
        if let Some(r) = self.range_extrema_sub_form(&filtered_args, "min", adverb.as_deref()) {
            return r;
        }
        if let Some(adverb) = adverb {
            return self.extremum_places_of_list(&filtered_args, false, &adverb);
        }
        // (A later call of the site on one plain Array skips the way here:
        // `vm_plain_builtin_call.rs`.)
        self.caches.native_arm_answered = Some(crate::sym!("min"));
        self.builtin_min_inner(&filtered_args)
            .map(Self::itemize_value)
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
        let (by, positional) = split_by_argument(args);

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
        if let Some(adverb) = adverb {
            return self.extremum_places_of_list(&filtered_args, true, &adverb);
        }
        // (A later call of the site on one plain Array skips the way here:
        // `vm_plain_builtin_call.rs`.)
        self.caches.native_arm_answered = Some(crate::sym!("max"));
        self.builtin_max_inner(&filtered_args)
            .map(Self::itemize_value)
    }

    /// `min`/`max` with an adverb over the flattened candidates, whose places
    /// are their indices.
    // Cost: O(e) comparisons (and `:by` calls), e = candidates.
    fn extremum_places_of_list(
        &mut self,
        args: &[Value],
        want_max: bool,
        adverb: &str,
    ) -> Result<Value, RuntimeError> {
        let (by, positional) = split_by_argument(args);
        let entries = flatten_candidates(&positional)
            .into_iter()
            .enumerate()
            .map(|(index, value)| (Value::int(index as i64), value))
            .collect();
        self.extremum_places(entries, by.as_ref(), want_max, adverb)
    }

    fn builtin_max_inner(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (by, positional) = split_by_argument(args);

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

/// The `:by` of a `min`/`max` call and the candidates beside it.
// Cost: O(a), a = arguments.
pub(crate) fn split_by_argument(args: &[Value]) -> (Option<Value>, Vec<Value>) {
    let mut by = None;
    let mut positional = Vec::new();
    for arg in args {
        match arg.view() {
            ValueView::Pair(name, value) if name == "by" => {
                by.get_or_insert_with(|| value.clone());
            }
            ValueView::ValuePair(key, value)
                if matches!(key.view(), ValueView::Str(name) if name.as_str() == "by") =>
            {
                by.get_or_insert_with(|| value.clone());
            }
            _ => positional.push(arg.clone()),
        }
    }
    (by, positional)
}

/// The candidates of a `min`/`max` call: the elements of a single list
/// argument, else the arguments themselves.
// Cost: O(e), e = candidates.
fn flatten_candidates(args: &[Value]) -> Vec<Value> {
    // Flatten: if a single array/seq/list arg is provided, use its items.
    // `as_list_items` cannot cover `LazyList` (its cache lives behind a
    // `Mutex`, so there is no `&[Value]` to borrow), so a finite one
    // (e.g. a closure `...` sequence the caller already reified via
    // `reify_closure_seq_endpoint`) is handled here instead, by cloning
    // its cached elements. `!is_genuinely_lazy()` excludes an infinite
    // one (`1..Inf`, `... *`) whose cache, if populated at all, is only
    // ever a prefix — that stays a single candidate, same as before.
    if args.len() == 1 {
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
    }
}

/// The min/max fold over a flat list of values. The `min`/`max` rows and the `min`/`max` routines reach it
/// through `extrema_from_values_by` (the VM's `try_native_extrema` is gone,
/// ADR-11276 §9.204), so the flatten / failure / `Any`-filter / fold logic
/// exists once. `by_arity` is the resolved arity of `by`
/// (`extrema_callable_arity`); 1 = sort-key mapper, otherwise a comparator.
// Cost: O(e) comparisons, and as many `by` calls, e = candidates.
fn extrema_from_values_generic(
    interp: &mut Interpreter,
    args: &[Value],
    want_max: bool,
    by: Option<&Value>,
    by_arity: Option<usize>,
) -> Result<Value, RuntimeError> {
    if args.is_empty() {
        return Ok(Value::NIL);
    }

    let expanded = flatten_candidates(args);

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

    // What a one-argument `by` answers for the best value so far: it is a key
    // function, called once for each value.
    let mut best: Option<(Value, Option<Value>)> = None;
    let key_function = by.filter(|_| by_arity == Some(1));
    let key_method = key_function.and_then(|by| key_method_name(interp, by, &expanded));
    let mut light = interp.light_mapper(key_function);
    for value in expanded {
        if !crate::runtime::types::value_is_defined(&value) {
            continue;
        }
        let key = match by {
            Some(by) if by_arity == Some(1) => {
                let known = key_method
                    .and_then(|method| interp.plain_accessor_value(&value, method))
                    .or_else(|| interp.call_light_mapper(&mut light, &value));
                Some(match known {
                    Some(key) => key?,
                    None => interp.call_sub_value(by.clone(), vec![value.clone()])?,
                })
            }
            _ => None,
        };
        let order = match (&best, by) {
            (None, _) => None,
            (Some((_, Some(best_key))), _) if key.is_some() => {
                let key = key.as_ref().unwrap_or(&value);
                Some(interp.order_by_cmp(key, best_key)?)
            }
            (Some((best, _)), Some(by)) => {
                let order = interp.call_sub_value(by.clone(), vec![value.clone(), best.clone()])?;
                Some(
                    crate::runtime::builtins_collection_minmax::answered_order(&order)
                        .map_or(0, |order| order as i32),
                )
            }
            (Some((best, _)), None) => Some(interp.default_order(&value, best)?),
        };
        if order.is_none_or(|order| if want_max { order > 0 } else { order < 0 }) {
            best = Some((value, key));
        }
    }
    // Nothing but undefined values is an empty list to the fold.
    Ok(best.map_or_else(|| no_extremum(want_max), |(value, _)| value))
}

/// The method `m` of a key function `{ .m }`, `*.m` or `-> $x { $x.m }` that
/// takes every one of `items` and is not wrapped.
// Cost: as `parameters_take_all`.
fn key_method_name(
    interp: &Interpreter,
    by: &Value,
    items: &[Value],
) -> Option<crate::symbol::Symbol> {
    use crate::runtime::methods_collection_ops::sort::{
        detect_simple_mapper_block, parameters_take_all,
    };
    let ValueView::Sub(data) = by.view() else {
        return None;
    };
    if interp.has_wrap_chain(&data) || !parameters_take_all(&data, items) {
        return None;
    }
    detect_simple_mapper_block(&data).map(|name| crate::symbol::Symbol::intern(&name))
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
                if matches!(value.view(), ValueView::Bool(true)) {
                    // Of several, the first of `:k`, `:v`, `:kv`, `:p` counts.
                    let rank = |name: &str| ["k", "v", "kv", "p"].iter().position(|n| *n == name);
                    if adverb.as_deref().is_none_or(|a| rank(name.as_str()) < rank(a)) {
                        adverb = Some(name.clone());
                    }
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
