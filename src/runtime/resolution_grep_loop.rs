//! The inline `.grep` loop: a callback run over a list of source elements,
//! reporting the matches, the `$_`-written-back source elements and the
//! matched indices. A deferred `.grep` pulled a prefix at a time runs it over
//! a [`LoopFeed`] instead of a copied chunk, so one loop run serves a whole
//! pull however many source elements it has to skip (#11515).

use super::*;
use crate::runtime::map_grep_plan::{InlineLoopKind, MapGrepPlanSlot};
use crate::runtime::resolution_map_grep::{
    bind_loop_topic, check_rw_loop_param, unobservable_topic,
};
use crate::value::{PullOut, ValueView};
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;

/// What a grep over a list of items produced: the matched values, the source
/// items after any `$_` write-backs, and — when the grep consumed one element
/// per iteration — the source index each matched value came from.
///
/// See [`Interpreter::eval_grep_over_items_with_mutated`] for why the indices
/// are reported by the loop rather than re-derived by the caller.
pub(crate) type GrepOutcome = (Value, Vec<Value>, Option<Vec<usize>>);

/// Where a lazily fed `.map`/`.grep` loop reads its source elements:
/// `fetch(i)` is the `i`-th element from where the pull starts, read when the
/// loop reaches it, `None` past the end. A Live array's elements are
/// therefore read as they are when the loop gets there, as Rakudo's array
/// iterator reads them.
pub(crate) struct LoopFeed<'a> {
    fetch: &'a dyn Fn(usize) -> Option<Value>,
    /// The loop stops after this many matches (grep) or produced elements
    /// (map).
    pub(crate) limit: usize,
}

impl<'a> LoopFeed<'a> {
    // Cost: O(1).
    pub(crate) fn new(fetch: &'a dyn Fn(usize) -> Option<Value>, limit: usize) -> Self {
        Self { fetch, limit }
    }

    // Cost: O(1) plus `fetch`'s cost.
    pub(crate) fn fetch(&self, i: usize) -> Option<Value> {
        (self.fetch)(i)
    }

    /// The first `limit` elements: what a chunked pull greps when the
    /// callback cannot run over a feed (every match needs a source element,
    /// so the chunk never runs the callback over one the pull does not need).
    // Cost: O(limit).
    fn window(self, arity: usize) -> Vec<Value> {
        (0..self.limit * arity.max(1))
            .map_while(|i| self.fetch(i))
            .collect()
    }

    /// Extend `items`, the elements read so far, to [`Self::window`], and at
    /// least to the group of `arity` elements at `start`.
    // Cost: O(limit * arity) fetches at most.
    fn fill_window(self, items: &mut Vec<Value>, arity: usize, start: usize) {
        let len = (self.limit * arity.max(1)).max(start + arity);
        items.extend((items.len()..len).map_while(|i| self.fetch(i)));
    }
}

/// The source elements of a map loop: a list held up front, or a
/// [`LoopFeed`] read as the loop reaches each element. `buf` holds the
/// elements read so far.
pub(crate) struct LoopSource<'a> {
    pub(crate) buf: Vec<Value>,
    feed: Option<LoopFeed<'a>>,
    /// The elements held are only the part of a longer source the pull has
    /// read so far (a chained map's upstream is not yet exhausted), so
    /// running past them is not the end of the iteration.
    pub(crate) open_end: bool,
    /// Value consumers read each result before the callback runs again.
    pub(crate) reads_values: bool,
    seen: usize,
    at_proxy: bool,
}

impl<'a> LoopSource<'a> {
    // Cost: O(1).
    pub(crate) fn list(buf: Vec<Value>) -> Self {
        Self {
            buf,
            feed: None,
            open_end: false,
            reads_values: false,
            seen: 0,
            at_proxy: false,
        }
    }

    // Cost: O(1).
    pub(crate) fn fed(feed: LoopFeed<'a>) -> Self {
        Self {
            buf: Vec::new(),
            feed: Some(feed),
            open_end: false,
            reads_values: false,
            seen: 0,
            at_proxy: false,
        }
    }

    /// Whether the source has at least `n` elements, reading them from the
    /// feed as needed.
    // Cost: O(1) per element newly read, plus `fetch`'s cost.
    pub(crate) fn has(&mut self, n: usize) -> bool {
        while self.buf.len() < n {
            match self.feed.as_ref().and_then(|feed| feed.fetch(self.buf.len())) {
                Some(item) => self.buf.push(item),
                None => return false,
            }
        }
        true
    }

    /// How many elements the loop is expected to read: those held, or for a
    /// fed loop the count its pull asked for (its buffer starts empty).
    // Cost: O(1).
    pub(crate) fn expected_len(&self) -> usize {
        self.feed
            .as_ref()
            .map_or(self.buf.len(), |feed| feed.limit.max(self.buf.len()))
    }

    /// Whether a fed loop has what its pull asked for: `limit` elements
    /// produced since `produced_base`, or a lazy slip it cannot see the end
    /// of (the pull reads that before the callback runs again, #14295).
    // Cost: O(1) amortized over the elements produced.
    pub(crate) fn satisfied(&mut self, produced: &mut [Value], produced_base: usize) -> bool {
        if self.reads_values {
            // A later store may reuse the same cell (#23890). Snapshot ordinary
            // cells now and let the pull run Proxy FETCH before resuming.
            for item in &mut produced[self.seen.max(produced_base)..] {
                if item.is_container_ref() {
                    *item = item.deref_container();
                }
                self.at_proxy |= item.holds_proxy();
            }
            self.seen = produced.len();
        }
        self.at_proxy || self.feed.as_ref().is_some_and(|feed| {
            produced.len() - produced_base >= feed.limit
                || (produced.len() > produced_base
                    && produced.last().is_some_and(Value::is_lazy_tail_slip))
        })
    }

    /// Whether the loop that stopped with `at` elements read ran off the end
    /// of its source — not merely onto its limit, where the consumer has not
    /// yet seen the end (a `map`'s `LAST` waits for that pull).
    // Cost: O(1) beyond one source read.
    pub(crate) fn ran_out(&mut self, produced: &mut [Value], produced_base: usize, at: usize) -> bool {
        !self.open_end && !self.satisfied(produced, produced_base) && !self.has(at + 1)
    }
}

impl Interpreter {
    /// Run `func` over `list_items`, returning the matched values, the
    /// (possibly `$_`-mutated) source items, and — when the grep consumed one
    /// element per iteration — the source index each matched value came from.
    ///
    /// The indices are reported by the loop itself rather than re-derived by the
    /// caller. Recovering them afterwards by scanning the source for a value
    /// `===` to each result element is only correct when a matched element is
    /// still recognisable in the source: a `Proxy` element reaches the result as
    /// its FETCHed value while the source slot still holds the `Proxy`, so the
    /// scan skipped it — which silently *dropped* the element from the result
    /// (the caller rebuilds the result from the located slots) and shifted every
    /// `:k`/`:kv`/`:p` key after it.
    ///
    /// `None` means there is no one-to-one element/slot mapping to report: a
    /// multi-parameter block (`grep -> $a, $b { ... }`) consumes the source in
    /// chunks, so a matched value corresponds to a *range* of source slots.
    pub(super) fn eval_grep_over_items_with_mutated(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
    ) -> Result<GrepOutcome, RuntimeError> {
        self.eval_grep_over_items_planned(func, list_items, &mut MapGrepPlanSlot::default())
    }

    /// [`Self::eval_grep_over_items_with_mutated`] with the callback's loop
    /// plan kept in `slot` across calls (see `runtime/map_grep_plan.rs`).
    // Cost: one callback call per element (per `arity` elements for a
    // multi-parameter block).
    pub(crate) fn eval_grep_over_items_planned(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
        slot: &mut MapGrepPlanSlot,
    ) -> Result<GrepOutcome, RuntimeError> {
        let mut out = PullOut::default();
        let (items, matched) = self.eval_grep_loop(func, list_items, None, slot, &mut out, None)?;
        Ok((Value::array(out.produced), items, matched))
    }

    /// [`Self::eval_grep_over_items_planned`] into `out`: each match is
    /// pushed as it is found, and `out.consumed` counts the source elements
    /// taken, the one in flight included, so a deferred `.grep` keeps the
    /// matches and resumes after an element whose callback died (#12401).
    /// Returns the source items and the matched indices.
    // Cost: one callback call per element (per `arity` elements for a
    // multi-parameter block).
    pub(crate) fn eval_grep_over_items_into(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(Vec<Value>, Option<Vec<usize>>), RuntimeError> {
        self.eval_grep_loop(func, list_items, None, slot, out, None)
    }

    /// [`Self::eval_grep_over_items_into`] over the source elements `feed`
    /// reads, stopping at its `limit`-th match: one loop run (one env
    /// merge, one register reset) for a whole prefix pull, however many source
    /// elements it skips. The returned source items are the elements the loop
    /// consumed — the pull advances by their count.
    // Cost: one callback call per element consumed, up to the
    // `limit`-th match.
    pub(crate) fn eval_grep_over_feed_into(
        &mut self,
        func: Option<Value>,
        feed: LoopFeed<'_>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(Vec<Value>, Option<Vec<usize>>), RuntimeError> {
        self.eval_grep_loop(func, Vec::new(), Some(feed), slot, out, None)
    }

    /// The grep loop: over `list_items`, or — with `feed` — over the elements
    /// it reads, `list_items` collecting them as they are consumed. The
    /// matches go into `out.produced` and the elements taken are counted in
    /// `out.consumed`, both as the loop goes (#12401).
    // Cost: see the callers.
    pub(super) fn eval_grep_loop(
        &mut self,
        func: Option<Value>,
        mut list_items: Vec<Value>,
        mut feed: Option<LoopFeed<'_>>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
        elements: Option<(&Value, usize)>,
    ) -> Result<(Vec<Value>, Option<Vec<usize>>), RuntimeError> {
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        let PullOut {
            produced: result,
            consumed,
            ..
        } = out;
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        // Look through a role-mixed callable (`&foo but R1`) so the
        // compile-once fast path below (which requires a bare `Sub`) still
        // takes it, instead of silently falling through to smartmatch-style
        // filtering (which never truthily matches a Mixin, dropping every
        // element) -- see `todo/tickets/map-rejects-role-mixed-sub-as-callable.md`.
        let func = func.map(Self::unwrap_callable_mixin);
        if let Some(func_ref) = func.as_ref()
            && let ValueView::Sub(data) = func_ref.view()
        {
            let data = data.clone();
            // Source index of each matched element, recorded by the loop (see
            // the doc comment): only meaningful for a one-element-per-iteration
            // grep, so it is discarded below when `arity > 1`.
            let mut matched: Vec<usize> = Vec::new();
            // A destructuring sub-signature (`grep -> [ \a, \u, \v ] { u %% v }`) has to go
            // through the real binder. The fast path below inserts each parameter into the
            // env *by name*, which cannot take an element apart, so the inner names stayed
            // unbound. `map` already routes such signatures to `call_sub_value`.
            // A plan in `slot` means an earlier chunk of this same Seq already
            // classified the callback as inline-loop material (see the rw map).
            let cached_plan = self.cached_inline_loop_plan(&data, InlineLoopKind::Grep, slot);
            let needs_full_binding = cached_plan.is_none()
                && (data
                    .param_defs
                    .iter()
                    .any(|pd| {
                        pd.sub_signature.is_some()
                            || pd.outer_sub_signature.is_some()
                            // The binder checks the element.
                            || pd.type_constraint.is_some()
                            || pd.name.starts_with('&')
                            || pd.where_constraint.is_some()
                            // `\a` is the element's own container.
                            || pd.sigilless
                            // The binder makes the copy, as for `.map`.
                            || (data.params.len() == 1 && pd.traits.iter().any(|t| t == "copy"))
                    })
                    || !data.assumed_positional.is_empty()
                || !data.assumed_named.is_empty()
                // A body-less routine Sub (plan-derived, ADR-0019 C6e-3)
                // carries only bytecode — the compile-the-AST fast path below
                // would evaluate an empty predicate; run the real call path.
                    || (data.body.is_empty() && data.compiled_routine.is_some())
                    || super::resolution_map_grep::sub_reads_block_var(&data)
                    || super::resolution_map_grep::sub_declares_named_routines(&data)
                    || super::resolution_map_grep::sub_declares_return(&data)
                    // A `sub` callback's `return` ends that call (routine
                    // semantics); run inline, a `return False` escaped the
                    // enclosing routine (Test::Fuzz's type generator).
                    || super::resolution_map_grep::callback_is_routine(&data));
            let arity = self.sub_group(&data);
            if needs_full_binding {
                // The light call binds such a signature too, for less than
                // the call below costs around it.
                let mut start = 0usize;
                if arity == 1 && crate::vm::signature_block_runs_light(&data) {
                    let mut run = crate::vm::LightGrepRun {
                        items: &mut list_items,
                        feed: feed.as_ref(),
                        result: &mut *result,
                        matched: &mut matched,
                        consumed: &mut *consumed,
                    };
                    match self.light_grep_front(&data, slot, &mut run)? {
                        Some(at) => start = at,
                        None => return Ok((list_items, Some(matched))),
                    }
                }
                if let Some(feed) = feed.take() {
                    feed.fill_window(&mut list_items, arity, start);
                }
                // The body's `$_` is the element: what it leaves there is the
                // element's new value, as in the inline loop below.
                let topic_is_element =
                    arity == 1 && !super::resolution_map_grep::block_keeps_outer_topic(&data);
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                slot.take_first_phaser(!list_items.is_empty());
                for i in (start..list_items.len()).step_by(arity) {
                    let chunk = &list_items[i..(i + arity).min(list_items.len())];
                    *consumed = consumed_base + i + chunk.len();
                    if chunk.len() < arity {
                        return Err(RuntimeError::new(format!(
                            "Too few positionals passed; expected {arity} arguments but got {}",
                            chunk.len()
                        )));
                    }
                    let chunk = |items: &[Value]| items[i..i + arity].to_vec();
                    let called = loop {
                        let callable = Value::sub_value(data.clone());
                        let called = if !data.assumed_positional.is_empty()
                            || !data.assumed_named.is_empty()
                        {
                            self.vm_call_on_value(callable, chunk(&list_items), None)
                        } else if topic_is_element {
                            let (called, written) =
                                self.call_block_on_element(callable, list_items[i].clone());
                            if let Some(written) = written {
                                list_items[i] = written;
                            }
                            called
                        } else {
                            self.call_sub_value(callable, chunk(&list_items))
                        };
                        match called {
                            Err(e) if e.is_own_redo() => {}
                            called => break called,
                        }
                    };
                    // `next` skips the element, `last` stops the scan (as in the
                    // inline loop below), also in a destructuring block.
                    let pred = match called {
                        Ok(pred) => pred,
                        Err(e) if e.is_own_next() => continue,
                        Err(e) if e.is_own_last() => {
                            self.async_state.map_grep_last_depth =
                                Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                            break;
                        }
                        Err(e) => return Err(e),
                    };
                    let chunk = &list_items[i..i + arity];
                    let keep = match chunk {
                        [item] => self.grep_predicate_verdict(&pred, item)?,
                        _ => self.eval_predicate_truthy(&pred)?,
                    };
                    if keep {
                        result.push(match chunk {
                            [item] if arity == 1 => item.clone(),
                            _ => Value::array(chunk.to_vec()),
                        });
                        matched.push(i);
                    }
                }
                // A chunked grep has no one-to-one element/slot mapping.
                let matched = (arity == 1).then_some(matched);
                return Ok((list_items, matched));
            }
            // Only the inline loop below reads a feed lazily, and only one
            // element per call; anything else greps the window a chunked pull
            // used to copy.
            if cached_plan.is_none()
                && super::resolution_map_grep::sub_is_call_carrier(&data)
                && let Some(feed) = feed.take()
            {
                list_items = feed.window(arity);
            }
            // Carrier Subs (.assuming wrapper, composed callable, multi-candidate
            // dispatcher) — delegate to call_sub_value which resolves the markers.
            if cached_plan.is_none() && super::resolution_map_grep::sub_is_call_carrier(&data) {
                let mut i = 0usize;
                let mut matched = Vec::new();
                while i < list_items.len() {
                    if arity > 1 && i + arity > list_items.len() {
                        *consumed = consumed_base + list_items.len();
                        return Err(RuntimeError::too_few_elements(arity, list_items.len() - i));
                    }
                    let chunk: Vec<Value> = if arity == 1 {
                        vec![list_items[i].clone()]
                    } else {
                        list_items[i..i + arity].to_vec()
                    };
                    *consumed = consumed_base + i + arity;
                    let pred = self.call_until_no_redo(|vm| {
                        vm.call_sub_value(Value::sub_value(data.clone()), chunk.clone())
                    })?;
                    let keep = if arity == 1 {
                        self.grep_predicate_verdict(&pred, &chunk[0])?
                    } else {
                        self.eval_predicate_truthy(&pred)?
                    };
                    if keep {
                        if arity == 1 {
                            result.push(chunk[0].clone());
                        } else {
                            result.push(Value::array(chunk));
                        }
                        matched.push(i);
                    }
                    i += arity;
                }
                // A chunked grep has no one-to-one element/slot mapping.
                let matched = (arity == 1).then_some(matched);
                return Ok((list_items, matched));
            }

            let mut start = 0usize;
            if arity == 1 {
                let mut run = crate::vm::LightGrepRun {
                    items: &mut list_items,
                    feed: feed.as_ref(),
                    result: &mut *result,
                    matched: &mut matched,
                    consumed: &mut *consumed,
                };
                match self.light_grep_front(&data, slot, &mut run)? {
                    Some(at) => start = at,
                    None => return Ok((list_items, Some(matched))),
                }
            }

            // Compile once, reuse VM for every iteration (and reuse a cached
            // compile across repeated calls to this same closure literal —
            // see `compile_loop_block_cached`). `return` inside this block
            // should propagate up to the lexically enclosing routine (if
            // any); `compile_loop_block_cached` marks the compiler as
            // lexically nested in a routine whenever one is currently on the
            // dynamic call stack. The plan also holds the capture merge's
            // classification (`runtime/map_grep_plan.rs`).
            //
            // Same caller-priority merge `eval_map_over_items` makes, and for
            // the same reasons (`enter_inline_loop_env`). Grep used to
            // overwrite EVERY captured name unconditionally while saving only
            // the names the caller did not already have, so a name present in
            // both was clobbered with the capture-time value and never put
            // back. That became visible the moment ADR-0058 step 3b deferred
            // grep to its pull: `my $s = (1,2,3,4).grep({ $_ %% 2 }); $s.elems`
            // left `$s` as `Any`, because `s` was captured while the
            // `my $s = ...` statement was still evaluating its own RHS.
            let plan = match cached_plan {
                Some(plan) => plan,
                None => self.inline_loop_plan(&data, InlineLoopKind::Grep, slot),
            };
            let (code, compiled_fns) = (&plan.code, &plan.fns);
            let declares_routines =
                crate::compiler::Compiler::stmts_declare_routines(&data.body);
            let topic_source_key = crate::symbol::wk::grep_topic_source();
            let saved = self.enter_inline_loop_env(&data, &plan);

            let keeps_outer_topic = plan.keeps_outer_topic;
            let outer_topic = self.env.get_sym(crate::symbol::wk::topic()).cloned();
            // See `CompiledCode::immutable_topic` / `set_loop_topic_readonly`.
            let immutable_topic = plan.immutable_topic;
            let topic_per_element = plan.topic_per_element;
            let topic_unobservable = plan.topic_unobservable && arity == 1;
            // Whether the body's `$_` is the element, under `topic_source_key`:
            // only then is the element read back after the call. A pointy block
            // leaves `$_` alone, and the key is then an enclosing grep's.
            let topic_is_element = arity == 1 && !keeps_outer_topic && !topic_unobservable;
            let lean_readonly = topic_unobservable
                && crate::runtime::resolution_map_grep::implicit_topic_block(&data);
            let topic_slot = plan.topic_slot.filter(|_| topic_unobservable);
            let topic_env_free = topic_slot.is_some()
                && plan.topic_env_free
                && crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0;

            // CP-3 collapse: run the grep loop with fresh execution registers
            // (replaces the `mem::take(self)` + `VM::new` sub-VM). The closure
            // returns Ok(()) / Err on the loop; `with_nested_registers` restores
            // the outer registers and flags env_dirty. The `saved` env restore is
            // hoisted to after the call (ran on every old exit path).
            // Runtime transitive vouching: see `frame_authoritative_set`.
            let block_authoritative = &plan.block_authoritative;
            // ADR-0027: see the matching comment in `eval_map_over_items`
            // (`resolution_map_grep.rs`).
            let block_owned = &data.owned_captures;
            let loop_result: Result<(), RuntimeError> = self.with_nested_registers(|vm| {
                // Scope `state` variables to the closure instance (see
                // `eval_map_over_items`).
                vm.lexicals.state_scope_id.set(Some(vm.callable_state_scope(&data)));
                // A grep block's FIRST runs before the first test, once per
                // Seq; Rakudo runs no LAST for one.
                let has_first = !list_items.is_empty()
                    || feed.as_ref().is_some_and(|feed| feed.fetch(0).is_some());
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                vm.topic_state.topic_owner = slot.topic_owner.clone();
                let mut array_topic = crate::vm::vm_element_operand_name::ArrayTopic::default();
                slot.take_first_phaser(has_first);
                // A closed integer predicate runs natively for a plain `Int`
                // element (`vm_map_kernel`); anything else runs the body.
                let mut kernel = topic_slot.filter(|_| topic_env_free).and_then(|slot| {
                    // A fed loop counts the matches its pull asked for: it
                    // reads at least that many elements, and its held list
                    // starts empty (so a chained `.grep` would never compile).
                    let elements = feed.as_ref().map_or(list_items.len(), |f| f.limit);
                    crate::vm::vm_map_kernel::MapKernel::for_callback(code, slot, elements, true)
                });
                let mut light = topic_slot
                    .is_none()
                    .then(|| vm.light_item_block(&data, code, arity))
                    .flatten();
                let mut i = start;
                let mut stop = false;
                loop {
                    if let Some(feed) = &feed {
                        // `i` is the first element of this call: read the
                        // `arity` elements the callback takes.
                        if result.len() - produced_base >= feed.limit {
                            break;
                        }
                        while list_items.len() < i + arity {
                            match feed.fetch(list_items.len()) {
                                Some(item) => list_items.push(item),
                                None => break,
                            }
                        }
                        if list_items.len() <= i {
                            break;
                        }
                    } else if i >= list_items.len() {
                        break;
                    }
                    if arity > 1 && i + arity > list_items.len() {
                        *consumed = consumed_base + list_items.len();
                        return Err(RuntimeError::too_few_elements(arity, list_items.len() - i));
                    }
                    // The topic element, and (arity > 1 only) the whole chunk: an
                    // arity-1 callback takes no per-element `Vec` (#19323).
                    let first = list_items[i].clone();
                    array_topic.bind(vm, elements.map(|(a, start)| (a, start + i)), &first);
                    let chunk: Vec<Value> = if arity == 1 {
                        Vec::new()
                    } else {
                        list_items[i..i + arity].to_vec()
                    };
                    // The elements taken, this one included: if the callback
                    // dies, the Seq keeps the matches and resumes after it
                    // (#12048).
                    *consumed = consumed_base + i + arity;
                    if let Some(k) = kernel.as_mut()
                        && let Some(keep) = k.test(&unobservable_topic(&first))
                    {
                        if keep {
                            result.push(first);
                            matched.push(i);
                        }
                        i += arity;
                        continue;
                    }
                    if let Some(block) = light.as_mut()
                        && let Some(called) =
                            vm.light_grep_item(block, &list_items[i..i + arity])
                    {
                        let (pred, last) = called?;
                        let keep = match pred {
                            Some(pred) if arity == 1 => vm.grep_predicate_verdict(&pred, &first)?,
                            Some(pred) => vm.eval_predicate_truthy(&pred)?,
                            None => false,
                        };
                        if keep {
                            result.push(if arity == 1 { first } else { Value::array(chunk) });
                            matched.push(i);
                        }
                        if last {
                            break;
                        }
                        i += arity;
                        continue;
                    }
                    let params = data.param_defs.iter().skip(data.assumed_positional.len());
                    for (pd, item) in params.zip(&list_items[i..i + arity]) {
                        check_rw_loop_param(pd, item, false)?;
                    }
                    'body_redo: loop {
                        vm.frame_authoritative = block_authoritative.clone();
                        vm.frame_owned = block_owned.clone();
                        let mut seed_topic: Option<Value> = None;
                        {
                            let assumed_count = data.assumed_positional.len();
                            for (idx, val) in data.assumed_positional.iter().enumerate() {
                                if let Some(&p) = plan.param_syms.get(idx) {
                                    vm.env_mut().insert_sym_noting(p, val.clone());
                                }
                            }
                            if arity == 1 {
                                // An env-free body reads its topic -- which
                                // a `$_` parameter is -- from its slot.
                                if let Some(&p) = plan.param_syms.get(assumed_count)
                                    && !topic_env_free
                                {
                                    let bound =
                                        vm.loop_param_value(&data, assumed_count, first.clone());
                                    vm.env_mut().insert_sym_noting(p, bound);
                                }
                                if topic_unobservable {
                                    // Nothing can write the topic back: the
                                    // element's plain value, no source key.
                                    let topic = unobservable_topic(&first);
                                    if !topic_env_free {
                                        bind_loop_topic(
                                            vm.env_mut(),
                                            &topic,
                                            false,
                                            &outer_topic,
                                        );
                                    }
                                    // The body reads its topic slot, if it has one.
                                    seed_topic = topic_slot.map(|_| topic);
                                } else {
                                    bind_loop_topic(
                                        vm.env_mut(),
                                        &first,
                                        keeps_outer_topic,
                                        &outer_topic,
                                    );
                                    if !keeps_outer_topic {
                                        vm.env_mut().insert_sym(topic_source_key, first.clone());
                                    }
                                }
                            } else {
                                // The topic is the first element; a `$_` parameter among the
                                // block's own is bound after it and wins.
                                bind_loop_topic(
                                    vm.env_mut(),
                                    &first,
                                    keeps_outer_topic,
                                    &outer_topic,
                                );
                                for (idx, &p) in
                                    plan.param_syms.iter().skip(assumed_count).enumerate()
                                {
                                    if idx < chunk.len() {
                                        let val = vm.loop_param_value(
                                            &data,
                                            assumed_count + idx,
                                            chunk[idx].clone(),
                                        );
                                        vm.env_mut().insert_sym_noting(p, val);
                                    }
                                }
                            }
                        }
                        // `$_` holding the caller's topic is not an alias for the
                        // element, so it must not write back to it.
                        // Set per element (the body may have changed it), but
                        // without a fresh `String` when it already names the key.
                        if vm.topic_state.topic_source_var.as_deref()
                            != topic_is_element.then(|| topic_source_key.as_str())
                        {
                            vm.topic_state.set_topic_source_var(
                                topic_is_element.then(|| topic_source_key.as_str().to_string()),
                            );
                        }
                        let saved_when_matched = vm.topic_state.when_matched();
                        // Same per-iteration readonly scope the two map loops
                        // open: this loop also binds the block's params by a
                        // direct `env.insert` and runs the body through
                        // `run_reuse`, without `push_call_frame`, so a mark made
                        // inside it would otherwise skip the undo journal and
                        // leak permanently (see `mark_readonly_sym_with`).
                        //
                        // A body that cannot write its topic and binds no
                        // parameter marks nothing, so it opens no scope (#19323).
                        let _readonly_guard = (!lean_readonly).then(|| {
                            let guard =
                                crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(vm);
                            vm.lexicals.enter_loop_params(&data.params, &plan.param_syms);
                            super::resolution_map_grep::set_loop_topic_readonly(
                                vm,
                                immutable_topic,
                                topic_per_element,
                            );
                            guard
                        });
                        let seed = topic_slot.zip(seed_topic.clone());
                        let mut param_seeds = Vec::new();
                        vm.param_seeds_from_env(&plan, &mut param_seeds);
                        match vm.run_loop_body_seeded(
                            code,
                            compiled_fns,
                            declares_routines,
                            seed,
                            &mut param_seeds,
                        ) {
                            Ok(()) => {
                                let pred = vm
                                    .take_last_stack_value()
                                    .or_else(|| seed_topic.clone())
                                    .or_else(|| {
                                        vm.env().get_sym(crate::symbol::wk::topic()).cloned()
                                    })
                                    .unwrap_or(Value::NIL);
                                let updated_item = if topic_is_element {
                                    let topic = vm
                                        .env()
                                        .get_sym(topic_source_key)
                                        .cloned()
                                        .unwrap_or_else(|| first.clone());
                                    // The loop aliases a source item that has no
                                    // container (a literal list) through a
                                    // scratch cell: the result is its (possibly
                                    // updated) value, not that cell.
                                    if first.is_container_ref() {
                                        topic
                                    } else {
                                        topic.deref_container()
                                    }
                                } else {
                                    first.clone()
                                };
                                if topic_is_element {
                                    list_items[i] = updated_item.clone();
                                }
                                let keep = if arity == 1 {
                                    vm.grep_predicate_verdict(&pred, &updated_item)?
                                } else {
                                    vm.eval_predicate_truthy(&pred)?
                                };
                                if keep {
                                    if arity == 1 {
                                        result.push(updated_item);
                                    } else {
                                        result.push(Value::array(chunk));
                                    }
                                    matched.push(i);
                                }
                                break 'body_redo;
                            }
                            Err(e) if e.is_own_redo() => continue 'body_redo,
                            Err(e) if e.is_own_next() => break 'body_redo,
                            Err(e) if e.is_own_last() => {
                                vm.async_state.map_grep_last_depth =
                                    Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                                stop = true;
                                break 'body_redo;
                            }
                            // A matched `when`/`default` escapes as a succeed
                            // signal instead of returning normally — its value
                            // is the predicate result, same as the `Ok` arm.
                            Err(e) if e.is_succeed() => {
                                vm.topic_state.set_when_matched(saved_when_matched);
                                let pred = e.return_value.unwrap_or(Value::NIL);
                                let updated_item = if topic_is_element {
                                    let topic = vm
                                        .env()
                                        .get_sym(topic_source_key)
                                        .cloned()
                                        .unwrap_or_else(|| first.clone());
                                    // The loop aliases a source item that has no
                                    // container (a literal list) through a
                                    // scratch cell: the result is its (possibly
                                    // updated) value, not that cell.
                                    if first.is_container_ref() {
                                        topic
                                    } else {
                                        topic.deref_container()
                                    }
                                } else {
                                    first.clone()
                                };
                                if topic_is_element {
                                    list_items[i] = updated_item.clone();
                                }
                                let keep = if arity == 1 {
                                    vm.grep_predicate_verdict(&pred, &updated_item)?
                                } else {
                                    vm.eval_predicate_truthy(&pred)?
                                };
                                if keep {
                                    if arity == 1 {
                                        result.push(updated_item);
                                    } else {
                                        result.push(Value::array(chunk));
                                    }
                                    matched.push(i);
                                }
                                break 'body_redo;
                            }
                            Err(e) => return Err(e),
                        }
                    }
                    if stop {
                        break;
                    }
                    i += arity;
                }
                Ok(())
            });

            let written = loop_result.is_ok().then_some((&**code, &data.params[..]));
            self.leave_inline_loop_env(saved, written);
            loop_result?;
            // A chunked grep has no one-to-one element/slot mapping.
            let matched = (arity == 1).then_some(matched);
            return Ok((list_items, matched));
        }
        if let Some(pattern) = func {
            if matches!(pattern.view(), ValueView::Bool(_)) {
                return Err(RuntimeError::match_bool(".grep"));
            }
            // `.grep(&infix:<==>)` tests two elements at a time.
            let arity = self.routine_group(&pattern);
            if arity > 1 {
                let mut i = 0usize;
                loop {
                    if let Some(feed) = &feed {
                        if result.len() - produced_base >= feed.limit {
                            break;
                        }
                        while list_items.len() < i + arity {
                            match feed.fetch(list_items.len()) {
                                Some(item) => list_items.push(item),
                                None => break,
                            }
                        }
                    }
                    if i >= list_items.len() {
                        break;
                    }
                    let end = (i + arity).min(list_items.len());
                    let chunk = list_items[i..end].to_vec();
                    i = end;
                    *consumed = consumed_base + i;
                    if chunk.len() < arity {
                        return Err(RuntimeError::too_few_elements(arity, chunk.len()));
                    }
                    let verdict = self.call_until_no_redo(|vm| {
                        vm.vm_call_on_value(pattern.clone(), chunk.clone(), None)
                    })?;
                    if self.eval_predicate_truthy(&verdict)? {
                        result.push(Value::array(chunk));
                    }
                }
                return Ok((list_items, None));
            }
            let mut matched = Vec::new();
            if let Some(feed) = feed {
                self.match_elements(&pattern, |interp| {
                    while result.len() - produced_base < feed.limit
                        && let Some(item) = feed.fetch(list_items.len())
                    {
                        *consumed = consumed_base + list_items.len() + 1;
                        if interp.list_element_matches(&item, &pattern)? {
                            result.push(item.clone());
                            matched.push(list_items.len());
                        }
                        list_items.push(item);
                    }
                    Ok::<_, RuntimeError>(())
                })?;
                return Ok((list_items, Some(matched)));
            }
            self.match_elements(&pattern, |interp| {
                for (i, item) in list_items.iter().enumerate() {
                    *consumed = consumed_base + i + 1;
                    if interp.list_element_matches(item, &pattern)? {
                        result.push(item.clone());
                        matched.push(i);
                    }
                }
                Ok::<_, RuntimeError>(())
            })?;
            return Ok((list_items, Some(matched)));
        }
        if let Some(func) = func {
            let mut matched = Vec::new();
            for (i, item) in list_items.iter().enumerate() {
                *consumed = consumed_base + i + 1;
                let pred = self.call_until_no_redo(|vm| {
                    vm.call_sub_value(func.clone(), vec![item.clone()])
                })?;
                if self.grep_predicate_verdict(&pred, item)? {
                    result.push(item.clone());
                    matched.push(i);
                }
            }
            return Ok((list_items, Some(matched)));
        }
        if let Some(feed) = feed {
            list_items = feed.window(1);
        }
        *consumed = consumed_base + list_items.len();
        result.extend(list_items.iter().cloned());
        let all = (0..list_items.len()).collect();
        Ok((list_items, Some(all)))
    }
}
