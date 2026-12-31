use super::*;
use crate::runtime::seq_helpers::match_aside::regex_is_part_of_match;

/// What `~~` answers for the `$/` a regex match left: `$/` holds the list of a
/// `:g` match as one item, the operator answers the list itself.
// Cost: O(1).
pub(super) fn match_result_value(slash: Value) -> Value {
    // A tag probe first: viewing the value would force a lazy Match.
    if slash.is_array_view_value()
        && let ValueView::Array(items, kind) = slash.view()
        && kind.is_itemized()
    {
        return Value::array_with_kind(items.clone(), kind.decontainerize());
    }
    slash
}

/// Whether an operand, read through its container, is a list that `.is-lazy`.
// Cost: O(1), plus the pipe stages of a lazy list.
fn operand_is_lazy(value: &Value) -> bool {
    if value.is_container_ref() {
        return operand_is_lazy(&value.deref_container());
    }
    crate::builtins::methods_0arg::is_lazy_count_source(value.descalarize())
}

impl Interpreter {
    pub(crate) fn eval_binary_with_junctions(
        &mut self,
        left: Value,
        right: Value,
        f: fn(&mut Interpreter, Value, Value) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        // ADR-0058: every binary operator below reads its operands' elements
        // through pure code (set ops, comparison, `~`, ...), so a
        // still-deferred `.map` operand has to run its callback first.
        self.reify_map_grep_seq(&left)?;
        self.reify_map_grep_seq(&right)?;
        // Auto-FETCH Proxy containers in binary operations
        let left = loan_env!(self, auto_fetch_proxy(&left))?;
        let right = loan_env!(self, auto_fetch_proxy(&right))?;
        // An operator reads values. A closure that answers its own `$x`, or an
        // `is rw` accessor, hands back the variable's container (#24116).
        let left = left.into_deref().into_descalarized();
        let right = right.into_deref().into_descalarized();
        // A raw BOOT scalar box is its high-level value at an operator
        // (#12881).
        let left = left.hllize_operand();
        let right = right.hllize_operand();
        if let (
            ValueView::Junction {
                kind: left_kind,
                values: _,
            },
            ValueView::Junction {
                kind: right_kind,
                values: right_values,
            },
        ) = (left.view(), right.view())
            && crate::vm::vm_helpers_lazy::thread_right_first(&left_kind, &right_kind)
        {
            let results: Result<Vec<Value>, RuntimeError> = right_values
                .iter()
                .cloned()
                .map(|v| self.eval_binary_with_junctions(left.clone(), v, f))
                .collect();
            return Ok(Value::junction(right_kind, results?));
        }
        if let ValueView::Junction { kind, values } = left.view() {
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_binary_with_junctions(v, right.clone(), f))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        if let ValueView::Junction { kind, values } = right.view() {
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_binary_with_junctions(left.clone(), v, f))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        // Force LazyList values before arithmetic/comparison operations
        let left = self.force_lazy_if_needed(left)?;
        let right = self.force_lazy_if_needed(right)?;
        f(self, left, right)
    }

    /// [`Self::eval_binary_with_junctions`] of an operator that does not read a
    /// list that `.is-lazy`: a numeric one, which asks
    /// for its `.elems`, or `(elem)`. The list is not run but handed to
    /// `f` as it is, which answers a Failure.
    // Cost: as `eval_binary_with_junctions`.
    pub(crate) fn eval_counting_with_junctions(
        &mut self,
        left: Value,
        right: Value,
        f: fn(&mut Interpreter, Value, Value) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        // Two plain `Int`s are neither junctions, containers nor lists.
        if left.as_int().is_some() && right.as_int().is_some() {
            return f(self, left, right);
        }
        if !operand_is_lazy(&left) && !operand_is_lazy(&right) {
            return self.eval_binary_with_junctions(left, right, f);
        }
        // The other operand may be a junction or a list that is run.
        if let ValueView::Junction { kind, values } = left.view() {
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_counting_with_junctions(v, right.clone(), f))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        if let ValueView::Junction { kind, values } = right.view() {
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_counting_with_junctions(left.clone(), v, f))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        let mut read = |value: Value| {
            let value = loan_env!(self, auto_fetch_proxy(&value))?;
            let value = value.into_deref().into_descalarized().hllize_operand();
            if operand_is_lazy(&value) {
                Ok(value)
            } else {
                self.force_lazy_if_needed(value)
            }
        };
        let left = read(left)?;
        let right = read(right)?;
        f(self, left, right)
    }

    /// Extended smartmatch with junction threading.
    /// `rhs_is_match_regex` indicates the RHS was originally `m//`, which
    /// changes the failure return from Nil to False.
    pub(super) fn eval_smartmatch_with_junctions_ex(
        &mut self,
        left: Value,
        right: Value,
        negate: bool,
        rhs_is_match_regex: bool,
    ) -> Result<Value, RuntimeError> {
        // For !~~, compute ~~ first, then negate the collapsed boolean.
        if negate {
            let match_result =
                self.eval_smartmatch_with_junctions_ex(left, right, false, rhs_is_match_regex)?;
            let bool_val = match_result.truthy();
            return Ok(Value::truth(!bool_val));
        }
        // What `f()` hands back for `$x` is the variable's container (#24116).
        let left = left.into_deref();
        let right = right.into_deref();
        let (left, right) = match right.view() {
            // Elements are compared, or searched for regexes: other threads
            // may restructure the lists (ADR-0068).
            ValueView::Array(..) | ValueView::Hash(..) => {
                crate::value::container_read::read_operands(left, right)
            }
            // Any other matcher may be code that writes to the left side.
            _ => (left, right),
        };
        if regex_is_part_of_match(&left, &right) {
            return self.match_aside(|vm| vm.smartmatch_threaded(left, right, rhs_is_match_regex));
        }
        self.smartmatch_threaded(left, right, rhs_is_match_regex)
    }

    /// [`Self::eval_smartmatch_with_junctions_ex`] of a `~~`, whose regexes set
    /// the running scope's `$/`.
    // Cost: one match per eigenstate of either side.
    fn smartmatch_threaded(
        &mut self,
        left: Value,
        right: Value,
        rhs_is_match_regex: bool,
    ) -> Result<Value, RuntimeError> {
        if matches!(left.view(), ValueView::Junction { .. })
            && let Some(answer) = self.junction_topic_match(&left, &right)?
        {
            return Ok(Value::truth(answer));
        }
        // A regex with roles matches as the regex, unless a role brought an
        // `ACCEPTS` of its own.
        let right = if matches!(right.view(), ValueView::Mixin(..))
            && !self.types.mixin_composes_method(&right, "ACCEPTS")
        {
            right.without_regex_roles()
        } else {
            right
        };
        // A junction topic threads first, whatever the matcher is: the matcher
        // junction's `ACCEPTS` binds its topic as `Any`, so
        // `any(1,2) ~~ all(1,2)` is False.
        if let ValueView::Junction { kind, values } = left.view() {
            // When RHS is a non-junction regex and LHS is a junction,
            // return the Junction of Match/Nil results without collapsing.
            // For all other cases, collapse to Bool.
            let keep_junction = right.is_regex_shape();
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| {
                    self.eval_smartmatch_with_junctions_ex(
                        v,
                        right.clone(),
                        false,
                        rhs_is_match_regex,
                    )
                })
                .collect();
            let junction = Value::junction(kind, results?);
            if keep_junction {
                return Ok(junction);
            }
            return Ok(Value::truth(junction.truthy()));
        }
        if let ValueView::Junction { kind, values } = right.view() {
            // Evaluate junction elements with short-circuit semantics:
            // All: if any element is False, stop early (don't evaluate remaining).
            // Any: if any element is True, stop early.
            // One: always evaluate all (no short-circuit possible).
            let mut results = Vec::with_capacity(values.len());
            for v in values.iter() {
                let r = match super::vm_smartmatch_literal_lane::plain_number_match(&left, v) {
                    Some(matched) => Value::truth(matched),
                    None => self.eval_smartmatch_with_junctions_ex(
                        left.clone(),
                        v.clone(),
                        false,
                        rhs_is_match_regex,
                    )?,
                };
                let is_truthy = r.truthy();
                results.push(r);
                match kind {
                    crate::value::JunctionKind::All if !is_truthy => break, // short-circuit: All fails fast
                    crate::value::JunctionKind::Any if is_truthy => break, // short-circuit: Any succeeds fast
                    _ => {}
                }
            }
            // Smartmatch collapses junctions to Bool
            let junction = Value::junction(kind, results);
            return Ok(Value::truth(junction.truthy()));
        }
        // A match is what matching against it answers.
        if right.is_match_instance() {
            return Ok(right);
        }
        // One eigenstate against a type object: `@rows.all ~~ (Array:D | List:D)`
        // asks the same few questions of every row, which the type lane's memo
        // answers for a built-in scalar or container.
        let kind_and_type = right
            .package_symbol()
            .filter(|_| left.is_builtin_scalar() || Self::builtin_container_kind(&left).is_some());
        let Some(type_name) = kind_and_type else {
            return self.smart_match_op(left, right, rhs_is_match_regex);
        };
        if let Some(matched) = self.remembered_scalar_type_match(&left, type_name) {
            return Ok(Value::truth(matched));
        }
        self.arm_type_lane_witness();
        let answer = self.smart_match_op(left.clone(), right, rhs_is_match_regex)?;
        self.remember_scalar_type_match(&left, type_name, answer.truthy());
        Ok(answer)
    }

    pub(crate) fn smart_match_op(
        &mut self,
        left: Value,
        right: Value,
        rhs_is_match_regex: bool,
    ) -> Result<Value, RuntimeError> {
        // A Whatever *value* on the RHS smartmatches to True (`X ~~ *` is always
        // True per Whatever's ACCEPTS). The autoprime of a *syntactic* bare `*`
        // (`$x ~~ *` → `-> $a { $x ~~ $a }`) is handled at parse time in the
        // precedence parser, which can tell a bare `*` from a parenthesized `(*)`
        // / a variable holding a Whatever — those reach here as a Whatever value
        // and must be True, not re-primed. So do NOT autoprime here; fall through
        // to `vm_try_smart_match`, whose `pure_smart_match((_, Whatever)) => true`
        // arm returns True.
        let is_regex = right.is_regex_shape();
        let closure_scope = self.install_regex_closure_scope(&right);
        let matched = self.vm_try_smart_match(&left, &right);
        self.uninstall_regex_closure_scope(closure_scope);
        // Check for pending regex security error (set by regex parse/match)
        if let Some(err) = crate::runtime::runtime_init::take_pending_regex_error() {
            return Err(err);
        }
        // An exception raised while matching (`Any ~~ Pair` naming a missing
        // method, a user `ACCEPTS` that dies).
        let matched = matched?;
        if is_regex {
            // When $/ is a Junction (from :nth with junction argument),
            // the ~~ operator collapses the result to a Bool.
            // A bare block may hold its lexically captured `$/` in a shared
            // cell. Smartmatch returns the Match value, never the container
            // implementing that lexical binding.
            let slash = self
                .env()
                .get_sym(crate::symbol::wk::match_var())
                .cloned()
                .unwrap_or(Value::NIL);
            let slash = if slash.is_container_ref() {
                slash.into_deref()
            } else {
                slash
            };
            let slash = match_result_value(slash);
            if slash.is_junction_value() {
                Ok(Value::truth(matched))
            } else if matched {
                // For regex smartmatch, return the Match object (from $/) or Nil
                Ok(slash)
            } else if rhs_is_match_regex && slash.is_nil() {
                // Failed m// (non-global) returns False, not Nil.
                // But m:g// returns an empty list from $/, so we check that
                // $/ is Nil before returning False.
                Ok(Value::FALSE)
            } else {
                // Failed bare // returns Nil; m:g// returns $/ (empty list)
                Ok(slash)
            }
        } else {
            Ok(Value::truth(matched))
        }
    }

    /// Decont `:=`-bound `ContainerRef` cells inside an Array value.
    ///
    /// When an array element has been bound (`@a[1] := $var`), the element
    /// holds a shared `ContainerRef` cell. This method replaces every such
    /// cell with its current value, so that callers that snapshot or iterate
    /// elements (assignment copies, stringification, `say`, `gist`) see the
    /// live value instead of the cell.
    ///
    /// Every caller copies or renders the result, so a shared Array is read
    /// as a snapshot first and nothing here or after walks the live node
    /// (ADR-0068 §20).
    // Cost: O(e), e = elements; plus the snapshot's copy once a second mutator
    // thread exists.
    pub(super) fn resolve_bound_array_elements(&self, val: Value) -> Value {
        Self::with_element_values(crate::value::container_read::read_operand(val))
    }

    /// [`Self::resolve_bound_array_elements`] of the right side of a list
    /// assignment, which `container_read::assigned_list` has read already. A
    /// Hash stays itself: the assignment takes its Pairs, which share its
    /// elements' containers. What an Array with elements still to come answers
    /// is a new container, not a snapshot that keeps the identity.
    // Cost: as `resolve_bound_array_elements`; O(1) for a Hash.
    pub(super) fn resolve_assigned_elements(&self, val: Value) -> Value {
        match val.view() {
            ValueView::Hash(_) => val,
            ValueView::Array(items, _) if items.lazy_tail.is_some() => {
                match crate::value::container_lock::multi_mutator_threads_live() {
                    true => val.aggregate_value_copy(),
                    false => Self::with_element_values(val),
                }
            }
            _ => self.resolve_bound_array_elements(val),
        }
    }

    /// `val` with the values of its elements in place of their containers.
    // Cost: O(e), e = elements.
    fn with_element_values(val: Value) -> Value {
        if let ValueView::Array(items, kind) = val.view() {
            let needs_resolve = items
                .iter()
                .any(|v| v.is_container_ref() || v.is_hash_entry_ref_value());
            if !needs_resolve {
                return val;
            }
            let resolved: Vec<Value> = items
                .iter()
                .map(|v| match v.view() {
                    ValueView::ContainerRef(cell) => {
                        let inner = cell.load();
                        if matches!(inner.view(), ValueView::HashEntryRef { .. }) {
                            inner.hash_entry_read()
                        } else {
                            inner
                        }
                    }
                    ValueView::HashEntryRef { .. } => v.hash_entry_read(),
                    _ => v.clone(),
                })
                .collect();
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(resolved)),
                kind,
            )
        } else {
            val
        }
    }

    /// Extend an infinite closure-based sequence to at least `needed` elements
    /// by re-invoking its generator closure over the growing element history.
    /// Returns whatever is available (possibly fewer than `needed`) once the
    /// generator signals termination.
    // Cost: O(needed) for the copy, plus one generator call per new element.
    pub(crate) fn extend_closure_sequence(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.fill_closure_sequence(list, needed)?;
        Ok(list.cache_window(0, needed))
    }

    /// [`Self::extend_closure_sequence`] without the copy: generate until the
    /// cache holds `needed` elements or the sequence ends.
    // Cost: O(1) amortized per new element, plus the generator call.
    pub(super) fn fill_closure_sequence(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        // Fast path: already cached enough.
        {
            let cache = list.cache.lock().unwrap();
            if let Some(cached) = cache.as_ref()
                && cached.len() >= needed
            {
                return Ok(());
            }
        }

        if let Some(origin) = &list.generator_origin {
            return self.fill_from_generator_origin(list, origin, needed);
        }

        // Snapshot the PRISTINE trailing history from `generation_state`, not
        // `cache`, without holding either lock across user-code execution:
        // the generator closure may read several trailing elements (e.g. a
        // Fibonacci-style `1, 1, * + * ... *`). See the `generation_state`
        // field doc on `LazyList`.
        //
        // The history is MOVED out of `generation_state` for the run and
        // moved back below (on every exit path): cloning it in and back out
        // cost O(history) per pull, which made a one-element-per-iteration
        // consumer quadratic (#10780).
        //
        // `generation_state` is `None` while a generator call is in flight, so a
        // generator that reads past the elements it has so far (`{ @h[5] }`
        // for `my @h = 0, {...} ... *`) finds the list as short as it is and
        // does not start a second, empty-history generation.
        let Some(mut history) = list
            .generation_state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        else {
            return Ok(());
        };
        // `cache` and the history end at the same generator frontier, but
        // need not have the same length: a front mutation of a lazy
        // `@`-array (`shift`, `unshift`, `splice`) rewrites the cache's
        // prefix and leaves the generator's own history untouched, as
        // Rakudo's sequence iterator never sees the array it feeds (#10861).
        // So `needed` counts cache elements, and the cache receives exactly
        // the elements this call generates.
        let generated_from = history.len();
        let cached_len = list.cache.lock().unwrap().as_ref().map(Vec::len);
        let generated =
            self.generate_closure_sequence(list, &mut history, needed, generated_from, cached_len);
        // Publish the extended PRISTINE history back to `generation_state`.
        *list.generation_state.lock().unwrap() = Some(history);
        generated
    }

    /// A cloned lazy array pulls the elements past its own history from the
    /// array it was cloned from, so both see the generator's one output.
    // Cost: O(1) amortized per new element, plus the origin's generator call.
    fn fill_from_generator_origin(
        &mut self,
        list: &LazyList,
        origin: &LazyList,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        let (own_len, cached_len) = (
            list.generation_state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .as_ref()
                .map_or(0, Vec::len),
            list.cache
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .as_ref()
                .map_or(0, Vec::len),
        );
        // The history runs ahead of the cache by what a front mutation removed.
        let target = needed + own_len.saturating_sub(cached_len);
        let _producing = origin.claim_producer().map_err(RuntimeError::new)?;
        self.fill_closure_sequence(origin, target)?;
        let fresh: Vec<Value> = match origin
            .generation_state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .as_ref()
        {
            Some(history) if history.len() > own_len => {
                history[own_len..history.len().min(target)].to_vec()
            }
            _ => Vec::new(),
        };
        if fresh.is_empty() {
            return Ok(());
        }
        list.generation_state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get_or_insert_with(Vec::new)
            .extend_from_slice(&fresh);
        list.cache
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get_or_insert_with(Vec::new)
            .extend_from_slice(&fresh);
        Ok(())
    }

    /// Run a closure sequence's generator until the cache would hold
    /// `needed` elements (its `cached_len` plus what this call appends past
    /// `generated_from`) or the sequence ends.
    // Cost: O(1) amortized per new element, plus the generator call.
    fn generate_closure_sequence(
        &mut self,
        list: &LazyList,
        history: &mut Vec<Value>,
        needed: usize,
        generated_from: usize,
        cached_len: Option<usize>,
    ) -> Result<(), RuntimeError> {
        // The state is copied out for the run: a generator that reads its own
        // list (`my @h = 0, { @h[0] + 1 } ... *`) asks the list's laziness,
        // which locks the state, so the lock cannot be held across the call.
        let state_mutex = list.closure_seq.as_ref().unwrap();
        let mut state = state_mutex
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        let result = self.run_closure_sequence(
            &mut state,
            &list.cache,
            history,
            needed,
            generated_from,
            cached_len,
        );
        state_mutex
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .finished = state.finished;
        result
    }

    // Cost: O(1) amortized per new element, plus the generator call.
    fn run_closure_sequence(
        &mut self,
        state: &mut crate::value::ClosureSeqState,
        cache: &std::sync::Mutex<Option<Vec<Value>>>,
        history: &mut Vec<Value>,
        needed: usize,
        generated_from: usize,
        cached_len: Option<usize>,
    ) -> Result<(), RuntimeError> {
        if let Some(native) = state.native.clone() {
            // The history length at which the cache holds `needed` elements.
            let target = match cached_len {
                Some(c) => needed.saturating_sub(c).saturating_add(generated_from),
                None => needed,
            };
            return self.run_native_sequence(
                &native,
                state,
                cache,
                history,
                target,
                generated_from,
            );
        }
        let generator = state.generator.clone();
        let mut published = generated_from;

        // Elements the cache will hold once this call's output is appended.
        let have = |history: &Vec<Value>| match cached_len {
            Some(c) => c + (history.len() - generated_from),
            None => history.len(),
        };
        while have(history) < needed && !state.finished {
            match self.sequence_closure_step(&generator, history, state.generator_shape, false)? {
                // A generator that `slip`s multiple values (`{ slip $^a+1, $^b*2 }`)
                // contributes each as its own sequence element — flatten the Slip
                // into the history so the next step's `$^a`/`$^b` see the newest
                // elements (mirrors the eager `result.extend(items_to_add)` path).
                Some(v) => {
                    let items: Vec<Value> = match v.view() {
                        crate::value::ValueView::Slip(items) => items.iter().cloned().collect(),
                        _ => vec![v],
                    };
                    for item in items {
                        // A generator that answers a `Failure` (`fail` in a
                        // `&sub ... *` generator) throws it when the sequence
                        // reaches that element, as rakudo's sequence iterator
                        // does, instead of caching the Failure as an element
                        // that every later read trips over (#19344). The
                        // elements before it stay cached.
                        if let Err(e) = crate::vm::vm_var_ops::throw_if_failure(&item) {
                            publish_generated(cache, history, &mut published);
                            return Err(e);
                        }
                        // The end test is `~~`: an endpoint whose class
                        // overrides `WHICH` matches by value (#22966).
                        let which_reached = match state.endpoint.as_ref() {
                            Some(endpoint)
                                if matches!(
                                    endpoint.view(),
                                    crate::value::ValueView::Instance { .. }
                                ) =>
                            {
                                Some(self.object_endpoint_accepts(&item, endpoint)?)
                            }
                            Some(endpoint)
                                if matches!(
                                    endpoint.view(),
                                    crate::value::ValueView::Package(_)
                                ) =>
                            {
                                Some(self.type_endpoint_accepts(&item, endpoint)?)
                            }
                            Some(endpoint) if self.set_endpoint_accepts(&item, endpoint)? => {
                                Some(true)
                            }
                            _ => None,
                        };
                        let reached_endpoint = which_reached.unwrap_or_else(|| {
                            state
                                .endpoint
                                .as_ref()
                                .is_some_and(|endpoint| Self::seq_values_equal(&item, endpoint))
                        });
                        if reached_endpoint {
                            if !state.exclude_endpoint {
                                history.push(item);
                            }
                            history.extend(state.post_endpoint.iter().cloned());
                            state.finished = true;
                            break;
                        }
                        history.push(item);
                    }
                }
                None => {
                    state.finished = true;
                    break;
                }
            }
            publish_generated(cache, history, &mut published);
        }
        publish_generated(cache, history, &mut published);

        Ok(())
    }
}

/// Extend a sequence-spec lazy list's cache to at least `needed` elements,
/// generating them from the spec (arithmetic/geometric/succ) without any
/// interpreter context.
// Cost: O(1) amortized per new element.
pub(super) fn fill_sequence_cache(
    list: &LazyList,
    spec: &crate::value::SequenceSpec,
    needed: usize,
) {
    let cached_len = {
        let cache = list.cache.lock().unwrap();
        let cached_len = cache.as_ref().map_or(0, Vec::len);
        if cached_len >= needed {
            return;
        }
        cached_len
    };
    // Generate new elements from `generation_state` -- the sequence's OWN
    // trailing history -- not from `cache`. See the `generation_state`
    // field doc on `LazyList`.
    let mut gen_state = list.generation_state.lock().unwrap();
    let items = gen_state.get_or_insert_with(Vec::new);
    while items.len() < needed {
        let last = items.last().cloned().unwrap_or(Value::int(0));
        let next = match spec {
            crate::value::SequenceSpec::Arithmetic { step } => {
                let sum = match last.view() {
                    ValueView::Int(n) => n.checked_add(*step).map(Value::int),
                    _ => None,
                };
                // Past `i64` the terms go on as big integers.
                sum.or_else(|| {
                    crate::builtins::arith::arith_add(last.clone(), Value::int(*step)).ok()
                })
                .unwrap_or(last)
            }
            crate::value::SequenceSpec::GeometricRat { num, den } => {
                crate::runtime::Interpreter::seq_mul_rat(&last, *num, *den)
            }
            crate::value::SequenceSpec::Geometric { ratio } => {
                let n = last.to_f64();
                Value::num(n * ratio)
            }
            crate::value::SequenceSpec::Succ => {
                // `unbounded_range::first` only seeds a value that has a
                // successor, and `.succ` of one has one too.
                crate::builtins::value_succ(&last).unwrap_or(last)
            }
            crate::value::SequenceSpec::RollPool(pool) => {
                let idx = (crate::builtins::rng::builtin_rand() * pool.len() as f64) as usize
                    % pool.len();
                pool[idx].clone()
            }
        };
        items.push(next);
    }
    // Append only the freshly generated tail to `cache` -- positions it
    // already had (0..old cache len) may hold a user override and must
    // not be clobbered; `cache` and `generation_state` otherwise grow in
    // lockstep, so the tail beyond the current cache length is exactly
    // what generation just produced. Only that tail is copied: cloning
    // the whole history here made a one-element-per-pull consumer
    // quadratic (#10780).
    let tail = items
        .get(cached_len..)
        .map(<[Value]>::to_vec)
        .unwrap_or_default();
    drop(gen_state);
    let mut cache = list.cache.lock().unwrap();
    let cached = cache.get_or_insert_with(Vec::new);
    if cached.len() == cached_len {
        cached.extend(tail);
    }
}

/// Append the elements generated so far (`history[*published..]`) to the
/// list's cache, so the generator's next step -- and a generator that reads
/// its own list -- sees them. Positions the cache already had may hold a user
/// override and are not touched (see `fill_sequence_cache`).
// Cost: O(k), k = the newly generated elements.
pub(super) fn publish_generated(
    cache: &std::sync::Mutex<Option<Vec<Value>>>,
    history: &[Value],
    published: &mut usize,
) {
    if *published >= history.len() {
        return;
    }
    let mut cache = cache
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    match cache.as_mut() {
        Some(cached) => cached.extend_from_slice(&history[*published..]),
        None => *cache = Some(history.to_vec()),
    }
    *published = history.len();
}
