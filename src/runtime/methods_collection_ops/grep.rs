use super::*;
use crate::ast::ControlFlowKind;
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};
use crate::value::ValueView;
use crate::core_ext::MapGrepPlanSlotSourceExt;

/// Whether `callback` declares a scalar parameter that binds the element's
/// container (`-> $a is rw`, `-> $a is raw`, `-> \a`).
// Cost: O(p), p = parameters.
fn binds_element_containers(callback: &Value) -> bool {
    let ValueView::Sub(data) = callback.view() else {
        return false;
    };
    data.param_defs.iter().any(|pd| {
        !pd.name.starts_with(['@', '%', '&'])
            && (pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
    })
}

/// What the grep loop is given for the matcher of a `.grep` with `:k`, `:kv` or
/// `:p`. The loop takes a regex for a plain `.grep(/x/)`, which searches the text
/// of an element; a numbered one asks `ACCEPTS`, which searches the elements of
/// a list, and so does a junction of the one regex.
// Cost: O(1).
fn matcher_of_numbered_grep(matcher: Value) -> Value {
    if Interpreter::is_regex_like_value(&matcher) {
        return Value::junction(crate::value::JunctionKind::Any, vec![matcher]);
    }
    matcher
}

/// Make the unread grep stage `pipe` answer the form `adverb` names (`:k`,
/// `:kv`, `:p`), with the positions of its source. False for a stage whose
/// matcher takes several elements at a time.
// Cost: O(1), one lock.
fn number_grep_stage(pipe: &Value, adverb: &GrepAdverb) -> bool {
    let ValueView::LazyList(list) = pipe.view() else {
        return false;
    };
    let Some(spec) = list.lazy_pipe.as_ref() else {
        return false;
    };
    let mut spec = spec.lock().unwrap_or_else(|e| e.into_inner());
    if spec.adaptor.is_some() {
        return false;
    }
    spec.index_transform = match adverb {
        GrepAdverb::V => None,
        GrepAdverb::K => Some(crate::value::IndexTransform::Keys),
        GrepAdverb::Kv => Some(crate::value::IndexTransform::Kv),
        GrepAdverb::P => Some(crate::value::IndexTransform::Pairs),
    };
    true
}

impl Interpreter {
    /// `.grep`. With `:k`, `:kv` or `:p` the matcher runs over the whole list
    /// when the answer is first read, as rakudo's does; not at the call.
    // Cost: O(1) where the answer is deferred, else as `grep_now`.
    pub(in crate::runtime) fn dispatch_grep(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() > 1
            && let Some(stream) = self.numbered_grep_stream(&target, args)
        {
            return Ok(stream);
        }
        if args.len() > 1
            && let Some(source) = Self::indexed_grep_source(&target, args)
        {
            return Ok(Value::seq_deferred(crate::value::SeqSource::HyperMapGrep(
                Box::new(crate::value::HyperStage {
                    source,
                    call: crate::value::HyperCall::Grep,
                    args: args.to_vec(),
                    fatal: self.module.fatal_mode,
                }),
            )));
        }
        self.grep_now(target, args)
    }

    /// `target.grep(|args)` with `:k`, `:kv` or `:p` as a Seq that matches an
    /// element as it is asked for the next answer, when a program can see
    /// when that is: the matcher, or a callback `target` is made with, has an
    /// effect. `None` for any other call, which matches in one loop.
    // Cost: O(a + b), a = arguments, b = bytecode of the callbacks.
    fn numbered_grep_stream(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let read = crate::runtime::element_adverbs::read_element_args("grep", "", args);
        let form = read.form.ok()?;
        let [matcher] = &read.positional[..] else {
            return None;
        };
        if matches!(form, GrepAdverb::V)
            || matcher.is_proxy_value()
            || matches!(matcher.view(), ValueView::Bool(_))
            || Self::is_lazy_pipe_source(target)
        {
            return None;
        }
        let group = self.routine_group(matcher);
        let stage_matcher = matcher_of_numbered_grep((*matcher).clone());
        let stage = |over: Value| {
            crate::runtime::methods_collection::make_lazy_pipe(over, stage_matcher.clone(), true, group)
                .filter(|pipe| number_grep_stage(pipe, &form))
        };
        let silent = self.matcher_is_silent(matcher);
        let mut whole_loop = !silent;
        // Asked first: taking the stream of a Seq spends it.
        let whole = stage(target.clone())?;
        let pipe = match target.view() {
            ValueView::Seq(body) => {
                if !body.has_map_grep_stream_source() || body.is_hyper_stage() || body.is_lazy() {
                    return None;
                }
                let stream = match self.unread_stream(target, &body) {
                    Some(stream) => {
                        whole_loop = silent;
                        stream
                    }
                    None if silent => return None,
                    None => Self::map_grep_pipe(&body)?,
                };
                stage(stream)?
            }
            _ if silent => return None,
            ValueView::Array(_, crate::value::ArrayKind::List) => whole,
            ValueView::Array(
                _,
                crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped,
            ) => return None,
            ValueView::Array(..) => stage(Self::array_cells_stream(target)?)?,
            _ if target.is_range() => whole,
            _ => return None,
        };
        if let ValueView::LazyList(list) = pipe.view() {
            let adverbs: Vec<Value> = args
                .iter()
                .filter(|arg| arg.is_any_pair_value())
                .cloned()
                .collect();
            crate::vm::vm_map_grep_silent::note_numbered_grep(&list, &adverbs, whole_loop);
        }
        Some(Value::seq_deferred(crate::value::SeqSource::Gather(pipe)))
    }

    /// The containers of `array`'s elements as a pipe that reads the array
    /// as it is pulled: a `.grep` that lets every element through.
    // Cost: O(1).
    fn array_cells_stream(array: &Value) -> Option<Value> {
        let every = Value::seq_deferred(crate::value::SeqSource::MapGrep {
            items: crate::value::MapGrepItems::Live(array.clone()),
            pos: 0,
            func: Some(Value::package(crate::sym!("Mu"))),
            fatal: false,
            mode: crate::value::MapGrepMode::GrepArray(array.clone()),
            plan: Default::default(),
        });
        match every.view() {
            ValueView::Seq(body) => Self::map_grep_pipe(&body),
            _ => None,
        }
    }

    /// What a `.grep` with `:k`, `:kv` or `:p` reads later: a list, a finite
    /// range, or a `.map`/`.grep` nothing has read (which this call spends).
    /// `None` for a call that runs, or fails, at once.
    // Cost: O(a), a = arguments of the call.
    fn indexed_grep_source(target: &Value, args: &[Value]) -> Option<Value> {
        let read = crate::runtime::element_adverbs::read_element_args(
            "grep",
            &crate::runtime::methods_signature_errors::invocant_type_name(target),
            args,
        );
        if matches!(read.form, Ok(GrepAdverb::V) | Err(_)) {
            return None;
        }
        let [matcher] = &read.positional[..] else {
            return None;
        };
        if matcher.is_proxy_value()
            || matches!(matcher.view(), ValueView::Bool(_))
            || Self::is_lazy_pipe_source(target)
        {
            return None;
        }
        match target.view() {
            ValueView::Array(..) => Some(target.clone()),
            ValueView::Seq(body)
                if body.has_map_grep_stream_source()
                    && !body.is_hyper_stage()
                    && !body.is_lazy() =>
            {
                Some(Value::seq_body(body.take_map_grep_as_seq()?))
            }
            _ if target.is_range() => Some(target.clone()),
            _ => None,
        }
    }

    /// Cost: O(e) matcher calls, e = elements of the invocant, eager on a finite
    /// source (a later `.head` does not stop it); `:k`/`:kv`/`:p` only change the
    /// shape of each O(1) result entry.
    pub(crate) fn grep_now(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let target = self.settle_regex_comb_seq(target)?;
        // A role mixin over a list-ish value greps the inner elements (see
        // mixin_iteration_target on the map dispatch).
        let target = crate::runtime::methods_dispatch_match2::mixin_iteration_target(target);
        // The matcher binds to grep's `Mu $test` parameter, which reads a
        // `Proxy` once: `@t.grep($obj.state)` with an `is rw` `state` returning
        // a Proxy (Tinky) greps by the value FETCH answers, not by the Proxy.
        let fetched_args;
        let args = match args.split_first() {
            Some((first, rest)) if first.is_proxy_value() => {
                fetched_args = std::iter::once(self.auto_fetch_proxy(first)?)
                    .chain(rest.iter().cloned())
                    .collect::<Vec<_>>();
                fetched_args.as_slice()
            }
            _ => args,
        };
        let read = crate::runtime::element_adverbs::read_element_args(
            "grep",
            &crate::runtime::methods_signature_errors::invocant_type_name(&target),
            args,
        );
        let grep_adverb = read.form?;
        let positional_args = read.positional;
        // Every `grep` candidate takes a matcher (`($: Bool:D $t, *%_)` and
        // `($: Mu $t, *%_)`), so a call without one resolves none of them
        // (#11630) -- adverbs or not.
        if positional_args.is_empty() {
            return Err(crate::runtime::methods_collection_ops::grep_no_matcher::grep_no_matcher_error(&target, args));
        }
        let args = &positional_args;

        // A not-yet-run `.map`/`.grep` receiver: chain onto its source so the
        // two callbacks interleave per element (#11176). The adverbed forms
        // need indices over the whole result, so they take it whole.
        // The `.values` Seq of a `Map` or a bare-valued hash holds values,
        // not containers: the matcher's topic is decided per element (#19839).
        let bare_values_source = matches!(target.view(), ValueView::Seq(body) if body.has_bare_values());
        let (chain, target) =
            self.map_grep_receiver_chain(target, matches!(grep_adverb, GrepAdverb::V))?;
        if let Some(items) = chain {
            return Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                items,
                pos: 0,
                func: args.first().cloned(),
                fatal: self.module.fatal_mode,
                mode: crate::value::MapGrepMode::Grep,
                plan: crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(
                    bare_values_source,
                ),
            }));
        }

        // Infinite/lazy source with the default (`:v`) adverb: return a truly
        // lazy `grep` pipeline stage instead of materializing the (possibly
        // infinite) source. Adverbed greps (`:k`/`:kv`/`:p`) need positional
        // indices over the whole result, so they keep the eager path.
        if matches!(grep_adverb, GrepAdverb::V)
            && Self::is_lazy_pipe_source(&target)
            && let Some(func) = args.first().cloned()
            && let group = self.routine_group(&func)
            && let Some(pipe) =
                crate::runtime::methods_collection::make_lazy_pipe(target.clone(), func, true, group)
        {
            return Ok(pipe);
        }

        // An adverbed grep of a source that may not end numbers the elements as
        // the stage pulls them; one that ends is read whole.
        if !matches!(grep_adverb, GrepAdverb::V)
            && let ValueView::LazyList(list) = target.view()
        {
            if (list.is_lazy_infinite() || list.draws_on_open_source())
                && let Some(func) = args.first().cloned()
                && let group = self.routine_group(&func)
                && let Some(pipe) = crate::runtime::methods_collection::make_lazy_pipe(
                    target.clone(),
                    func,
                    true,
                    group,
                )
                && number_grep_stage(&pipe, &grep_adverb)
            {
                return Ok(pipe);
            }
            let items = self.force_lazy_list_bridge(&list)?;
            return self.eval_grep_with_adverb(args.first().cloned(), items, &grep_adverb);
        }

        if !matches!(grep_adverb, GrepAdverb::V) {
            self.reify_map_grep_seq(&target)?;
        }

        match target.view() {
            ValueView::Package(class_name) if class_name == crate::sym!("Supply") => Err(RuntimeError::new(
                "Cannot call .grep on a Supply type object",
            )),
            ValueView::Instance { class_name, .. }
                if crate::value::supply_class::is_supply_class(class_name) =>
            {
                // The filtered supply taps its source, and runs the matcher,
                // per tap of its own (see `native_methods::supply_derive`).
                Ok(Self::make_on_demand_derived_supply(
                    target.clone(),
                    crate::runtime::native_methods::TransformMode::Grep,
                    args.first().cloned().unwrap_or(Value::NIL),
                ))
            }
            // A multi-dimensional shaped array is grepped over its leaves, as
            // `map`, `sort` and iteration see it -- not over its rows, and
            // without the promoting path below, which rebuilt the outer level
            // and so lost the shape of the array itself.
            ValueView::Array(items, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped)
                if items
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Array(..))) =>
            {
                let leaves = crate::runtime::utils::shaped_array_leaves(&target);
                self.eval_grep_with_adverb(args.first().cloned(), leaves, &grep_adverb)
            }
            ValueView::Array(items, arr_kind) => {
                // ADR-0058 step 3b: with the default `:v` adverb the callback
                // runs when the Seq is CONSUMED, not here. The adverbed forms
                // (`:k`/`:kv`/`:p`) need positional indices over the whole
                // result, so they keep the eager path -- the same exemption
                // they already take from `make_lazy_pipe`.
                if matches!(grep_adverb, GrepAdverb::V) {
                    return Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                        items: crate::value::MapGrepItems::Live(target.clone()),
                        pos: 0,
                        func: args.first().cloned(),
                        fatal: self.module.fatal_mode,
                        mode: crate::value::MapGrepMode::GrepArray(target.clone()),
                        // A `List` source decides the topic's writability per
                        // element, as `.map` does (#16949).
                        plan: crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(
                            matches!(arr_kind, crate::value::ArrayKind::List),
                        )
                        .over(&target),
                    }));
                }
                // A `List`'s value elements have no container to alias:
                // promoting one would make the immutable List writable. Its
                // container elements (`($a, $b)`) reach the result as they are.
                if matches!(arr_kind, crate::value::ArrayKind::List) {
                    return self.eval_grep_with_adverb(
                        args.first().cloned(),
                        items.to_vec(),
                        &grep_adverb,
                    );
                }
                self.grep_over_array_promoting(items.clone(), args.first().cloned(), &grep_adverb)
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..) => {
                // Route integer ranges through the unified pull iterator so an
                // open-ended range (`1..Inf` == `Range(1, i64::MAX)`) is
                // truncated at the cap instead of panicking with
                // `capacity overflow` (analysis-2026-09 §8.2). This matches the cap the
                // `GenericRange` arm already uses via `value_to_list`.
                let items = crate::runtime::value_iterator::materialize_capped(
                    &target,
                    crate::runtime::utils::MAX_RANGE_EXPAND as usize,
                );
                // ADR-0058 step 3b: a range receiver has no source slots to
                // promote, so it defers as a plain `Grep`. The adverbed forms
                // stay eager -- they need indices over the whole result.
                if matches!(grep_adverb, GrepAdverb::V) {
                    return Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                        items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(items)),
                        pos: 0,
                        func: args.first().cloned(),
                        fatal: self.module.fatal_mode,
                        mode: crate::value::MapGrepMode::Grep,
                        plan: Default::default(),
                    }));
                }
                self.eval_grep_with_adverb(args.first().cloned(), items, &grep_adverb)
            }
            ValueView::GenericRange { .. } => {
                if let ValueView::GenericRange {
                    start,
                    end,
                    excl_start,
                    ..
                } = target.view()
                {
                    let end_num = end.to_f64();
                    if end_num.is_infinite()
                        && end_num.is_sign_positive()
                        && let Some(func) = args.first().cloned()
                        && let ValueView::Sub(data) = func.view()
                        && body_contains_last(&data.body)
                    {
                        let mut current = start.to_f64() as i64;
                        if excl_start {
                            current += 1;
                        }
                        let mut result = Vec::new();
                        let mut result_indices = Vec::new();
                        let limit = 1_000_000usize;
                        let mut item_idx = 0usize;
                        while result.len() < limit {
                            let item = match start.as_ref().view() {
                                ValueView::Num(_) => Value::num(current as f64),
                                ValueView::Rat(_, den) => {
                                    crate::value::make_rat(current * den, den)
                                }
                                _ => Value::int(current),
                            };
                            'redo_item: loop {
                                match self.call_sub_value(func.clone(), vec![item.clone()]) {
                                    Ok(pred) => {
                                        if self.grep_predicate_verdict(&pred, &item)? {
                                            result.push(item.clone());
                                            result_indices.push(item_idx);
                                        }
                                        break 'redo_item;
                                    }
                                    Err(e) if e.is_own_redo() => continue 'redo_item,
                                    Err(e) if e.is_own_next() => break 'redo_item,
                                    Err(e) if e.is_own_last() => {
                                        return grep_adverb.transform_result(
                                            Value::array(result),
                                            &result_indices,
                                        );
                                    }
                                    Err(e) => return Err(e),
                                }
                            }
                            current += 1;
                            item_idx += 1;
                        }
                        return grep_adverb.transform_result(Value::array(result), &result_indices);
                    }
                    if end_num.is_infinite() && end_num.is_sign_positive() {
                        // Preserve laziness for open-ended ranges in grep.
                        return Ok(target);
                    }
                }
                let items = crate::runtime::utils::value_to_list(&target);
                self.eval_grep_with_adverb(args.first().cloned(), items, &grep_adverb)
            }
            // A `Str` is one item: the matcher decides whether it stays, as for
            // any other scalar (`"a".grep(Int)` is empty, `"a".grep(/a/)` is `a`).
            ValueView::Str(s) => self.grep_when_read(
                args.first().cloned(),
                vec![Value::str_arc(s.clone())],
                &grep_adverb,
            ),
            ValueView::Seq(items) => {
                // A materialized Seq receiver defers like a Range: the matcher
                // runs when the result is consumed, so a `return seq.grep: &f`
                // from a callee calls `&f` under the consumer's dynamic scope
                // (Red's `ResultSeq.grep` fallback, t/41-fallback). The
                // adverbed forms need indices over the whole result.
                if matches!(grep_adverb, GrepAdverb::V) {
                    return Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                        items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(
                            items.to_vec(),
                        )),
                        pos: 0,
                        func: args.first().cloned(),
                        fatal: self.module.fatal_mode,
                        mode: crate::value::MapGrepMode::Grep,
                        plan: crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(
                            items.has_bare_values(),
                        ),
                    }));
                }
                self.eval_grep_with_adverb(args.first().cloned(), items.to_vec(), &grep_adverb)
            }
            ValueView::Slip(items) => {
                self.grep_when_read(args.first().cloned(), items.to_vec(), &grep_adverb)
            }
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                let items = crate::runtime::utils::value_to_list(&target);
                self.grep_when_read(args.first().cloned(), items, &grep_adverb)
            }
            ValueView::Hash(..) => {
                // A Hash held in a scalar is itemized as an element, but a
                // Hash receiver still iterates its own key-value pairs.
                let items = crate::runtime::utils::value_to_list_for_receiver(&target);
                self.grep_when_read(args.first().cloned(), items, &grep_adverb)
            }
            ValueView::Instance { class_name, .. }
                if crate::value::types::is_stash_class_name(class_name.as_str()) =>
            {
                let items = crate::runtime::utils::value_to_list(&target);
                self.grep_when_read(args.first().cloned(), items, &grep_adverb)
            }
            ValueView::Uni(_) => {
                // A Uni/NFC/NFD/NFKC/NFKD receiver greps over its codepoints
                // (matches raku iteration; see `value_to_list_for_receiver`'s
                // doc comment).
                let items = crate::runtime::utils::value_to_list_for_receiver(&target);
                self.grep_when_read(args.first().cloned(), items, &grep_adverb)
            }
            _ => {
                // A Blob/Buf greps over its bytes (matches raku iteration).
                if let Some(bytes) = Self::buf_as_byte_items(&target) {
                    return self.grep_when_read(args.first().cloned(), bytes, &grep_adverb);
                }
                // One plain value: its topic is read-only, and the matcher
                // runs when the Seq is read, as over a List.
                let plan = crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(false)
                    .over(&target);
                if plan.one_value_source
                    && matches!(grep_adverb, GrepAdverb::V)
                    && self.async_state.gather_items_len() == 0
                {
                    return Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
                        items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(vec![
                            target,
                        ])),
                        pos: 0,
                        func: args.first().cloned(),
                        fatal: self.module.fatal_mode,
                        mode: crate::value::MapGrepMode::Grep,
                        plan,
                    }));
                }
                // Treat any other value as a single-element list for grep
                self.grep_when_read(args.first().cloned(), vec![target], &grep_adverb)
            }
        }
    }

    /// `.grep` over `items`, which the call has read from its invocant (the
    /// pairs of a hash or a set, one plain value). With the default `:v`
    /// adverb the matcher runs when the Seq is read (ADR-0058 step 3b); a call
    /// in a gather body runs at once, as `.map` does.
    // Cost: O(1) where the answer is deferred, else e matcher calls, e = items.
    fn grep_when_read(
        &mut self,
        func: Option<Value>,
        items: Vec<Value>,
        adverb: &GrepAdverb,
    ) -> Result<Value, RuntimeError> {
        if !matches!(adverb, GrepAdverb::V)
            || items.is_empty()
            || self.async_state.gather_items_len() > 0
        {
            return self.eval_grep_with_adverb(func, items, adverb);
        }
        Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
            items: crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(items)),
            pos: 0,
            func,
            fatal: self.module.fatal_mode,
            mode: crate::value::MapGrepMode::Grep,
            plan: Default::default(),
        }))
    }

    /// Helper: run grep over items, compute indices, and apply adverb transformation.
    fn eval_grep_with_adverb(
        &mut self,
        func: Option<Value>,
        items: Vec<Value>,
        adverb: &GrepAdverb,
    ) -> Result<Value, RuntimeError> {
        let original_items = items.clone();
        if matches!(adverb, GrepAdverb::V) {
            return self.eval_grep_over_items(func, items);
        }
        let (filtered, matched_indices) = self.eval_grep_one_by_one(func, items)?;
        // Prefer the indices the grep loop reported: re-deriving them by
        // scanning the source for a value `===` to each result element cannot
        // find a `Proxy` slot, which shifts every key after it. The scan remains
        // the fallback for a chunked grep, which has no one-to-one mapping.
        let indices = match matched_indices {
            Some(indices) => indices,
            None => compute_grep_indices(&original_items, &filtered),
        };
        adverb.transform_result(filtered, &indices)
    }

    /// The `.grep` over a concrete array: run the callback, promote every
    /// MATCHED source slot to a shared element cell (so a writeback loop
    /// mutates through into the source), and build the result out of the same
    /// cells.
    ///
    /// Split out of `dispatch_grep`'s `ValueView::Array` arm for ADR-0058 step
    /// 3b: with the default `:v` adverb the arm is now DEFERRED, so this body
    /// runs at the pull instead of at the `.grep` call. That is only sound
    /// because the promotion is published by mutating the source `ArrayData` in
    /// place rather than by re-binding its name in the current frame -- the
    /// pull happens wherever the Seq is consumed, long after that frame is gone
    /// (`news/2026-09/grep-promotion-is-published-in-place.md`).
    pub(crate) fn grep_over_array_promoting(
        &mut self,
        items: crate::gc::Gc<crate::value::ArrayData>,
        func: Option<Value>,
        grep_adverb: &GrepAdverb,
    ) -> Result<Value, RuntimeError> {
        let len = items.len();
        self.grep_over_array_promoting_range(
            items,
            func,
            grep_adverb,
            0..len,
            None,
            true,
            &mut crate::runtime::map_grep_plan::MapGrepPlanSlot::default(),
            &mut crate::value::PullOut::default(),
        )
        .map(|(result, _)| result)
    }

    /// [`Self::grep_over_array_promoting`] over the source slots `range`
    /// only: a deferred `.grep` pulled a prefix at a time (#9158,
    /// `pull_map_grep_prefix`) greps the source a chunk at a time. The
    /// indices the `:k`/`:kv`/`:p` adverbs see are absolute. `plan` carries
    /// what earlier chunks computed about the callback
    /// (`runtime/map_grep_plan.rs`).
    ///
    /// With `max_matches`, the grep reads the slots from `range.start` on as
    /// it reaches them and stops at that many matches instead of at
    /// `range.end` (a prefix pull, #11515). Returns the result and the end of
    /// the slots it consumed. When the callback dies, `partial` receives the
    /// matches so far (not yet promoted) and the slots consumed, so a deferred
    /// `.grep` resumes after the failing slot (#12401).
    // Cost: one callback call per slot consumed, plus O(m) promotions,
    // m = matched slots.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn grep_over_array_promoting_range(
        &mut self,
        items: crate::gc::Gc<crate::value::ArrayData>,
        func: Option<Value>,
        grep_adverb: &GrepAdverb,
        range: std::ops::Range<usize>,
        max_matches: Option<usize>,
        alias: bool,
        plan: &mut crate::runtime::map_grep_plan::MapGrepPlanSlot,
        partial: &mut crate::value::PullOut,
    ) -> Result<(Value, usize), RuntimeError> {
        let func = match grep_adverb {
            GrepAdverb::V => func,
            _ => func.map(matcher_of_numbered_grep),
        };
        // `items` is the LIVE Array's node even once a second mutator thread
        // exists (#12484, ADR-0068 §16.1): every read and the promotion below
        // take its container stripe, and the callback runs with nothing held.
        let lock = |node: &crate::gc::Gc<crate::value::ArrayData>| {
            crate::value::container_lock::ContainerStructGuard::acquire(
                crate::gc::Gc::as_ptr(node) as usize
            )
        };
        let source = Value::array_with_kind(items.clone(), crate::value::ArrayKind::Array);
        let live = crate::vm::LiveItems::new(&crate::value::MapGrepItems::Live(source.clone()));
        let start = {
            let _guard = lock(&items);
            range.start.min(items.len())
        };
        let mut matches = crate::value::PullOut::default();
        // A `-> $a is rw` callback writes through its parameter, so it takes
        // each slot's own container; every other callback reads the value.
        // So does one that writes the `$_` of a typed array.
        let cells = func.as_ref().is_some_and(|func| {
            binds_element_containers(func)
                || matches!(func.view(), ValueView::Sub(data)
                    if crate::runtime::callback_containers::closure_writes_topic(&data)
                        || data.compiled_code.as_ref().is_some_and(|code| code.changes_mapped_array))
                || crate::runtime::callback_containers::callback_writes_typed_elements(
                    &source, func,
                )
        });
        // A matcher that cannot store leaves every slot as it is, so nothing is
        // kept to compare the slots with, and only the matched ones are written
        // (#26176). Asking costs as much as comparing a few elements.
        let stores_nothing = !cells
            && range.len() > ASK_WHETHER_SILENT_FROM
            && func.as_ref().is_some_and(|func| self.matcher_is_silent(func));
        // The container of slot `i`. Past the end `array_slot_ref` answers a
        // token that names the slot: another thread may have shortened the array
        // since it was looked at, and a token stored in the array it names would
        // refer to itself.
        let slot_cell = |array: &Value, i: usize| {
            array
                .array_slot_ref(i, true)
                .filter(Value::is_container_ref)
        };
        let element = |i: usize| {
            if cells {
                let array = live.array_or(&source);
                if let ValueView::Array(node, _) = array.view()
                    && i < node.len()
                    && let Some(cell) = slot_cell(&array, i)
                {
                    return Some(cell);
                }
            }
            live.get(i)
        };
        // What the callback was given, to tell a write to its `$_`, which goes
        // back to the slot, from one to the array by its own name.
        let given = std::cell::RefCell::new(Vec::new());
        let grepped = match max_matches {
            Some(max_matches) => {
                let fetch = |i: usize| {
                    let item = element(start + i);
                    if !stores_nothing {
                        let mut given = given.borrow_mut();
                        if given.len() == i {
                            given.extend(item.clone());
                        }
                    }
                    item
                };
                let feed = crate::runtime::resolution_grep_loop::LoopFeed::new(&fetch, max_matches);
                self.eval_grep_loop(func, Vec::new(), Some(feed), plan, &mut matches, Some((&source, start)))
            }
            None => {
                let slice = if cells {
                    (start..range.end).map_while(element).collect()
                } else {
                    let _guard = lock(&items);
                    let end = range.end.min(items.len()).max(start);
                    items[start..end].to_vec()
                };
                if !stores_nothing {
                    given.borrow_mut().extend_from_slice(&slice);
                }
                self.eval_grep_loop(func, slice, None, plan, &mut matches, Some((&source, start)))
            }
        };
        let (mutated_items, matched_indices) = match grepped {
            Ok(grepped) => grepped,
            Err(e) => {
                partial.produced.extend(matches.produced);
                partial.consumed += matches.consumed;
                return Err(e);
            }
        };
        // The matcher may have assigned the array wholesale: the slots it was
        // called on are then the ones the array held before (#23222).
        let grepped_array = live.array_or(&source);
        let ValueView::Array(items, _) = grepped_array.view() else {
            return Ok((Value::array(matches.produced), start));
        };
        let filtered = Value::array(matches.produced);
        let end = start + mutated_items.len();
        // Which source positions matched, so those slots can be shared
        // with the result as first-class element containers. The grep
        // loop reports them; they used to be re-derived here by scanning
        // the source for a value `===` to each result element, which
        // could not find a `Proxy` slot (the result holds the FETCHed
        // value, the slot holds the Proxy). The miss then truncated the
        // result below, because it is rebuilt from the located slots.
        //
        // `None` is a chunked grep (`grep -> $a, $b {...}`): no
        // one-to-one element/slot mapping, so nothing is aliased.
        let indices: Vec<usize> = matched_indices
            .unwrap_or_default()
            .into_iter()
            .map(|i| i + start)
            .collect();
        // Promote each matched source slot to a shared `ContainerRef`
        // cell and reference the SAME cells from the grep result. A
        // writeback loop (`for @a.grep(...) { $_++ }` / `@a.grep(...)>>++`)
        // then mutates THROUGH the cell into @a's slot via the ordinary
        // element-cell write path — no GrepView side channel needed. A
        // later `=` assignment (`my @g = @a.grep(...)`) decontainerizes the
        // cells, so the named copy owns its values and never writes back.
        let mut promoted = mutated_items;
        let mut shared_cells: Vec<Value> = Vec::with_capacity(indices.len());
        // A `:delete`d (or never-assigned) slot gets a container that leaves it
        // empty until something is stored there. Which slots those are is read
        // under the stripe; `array_slot_ref` takes it itself.
        let holes: Vec<usize> = if alias {
            let _guard = lock(&items);
            indices
                .iter()
                .copied()
                .filter(|&i| items.hole_at(i))
                .collect()
        } else {
            Vec::new()
        };
        for i in holes {
            // The matcher stored there through its `$_`: that is an element now.
            let at = i - start;
            let untouched = given
                .borrow()
                .get(at)
                .is_none_or(|given| given.nanbox_bits() == promoted[at].nanbox_bits());
            if untouched && let Some(cell) = slot_cell(&grepped_array, i) {
                promoted[at] = cell;
            }
        }
        // Held from the hole check through the in-place store: no user code
        // runs in between, so §7.4's "never across user code" holds.
        let promotion_guard = lock(&items);
        // The callback may have stored into the array by name: what it left
        // alone through its `$_` is what the slot holds now.
        for ((i, item), given) in promoted.iter_mut().enumerate().zip(given.into_inner()) {
            if item.nanbox_bits() == given.nanbox_bits()
                && let Some(held) = items.get(start + i)
                && held.nanbox_bits() != item.nanbox_bits()
            {
                *item = held.clone();
            }
        }
        // Nothing was stored through `$_`: a matched slot is shared with what
        // it holds now, as above. The holes have their containers already.
        for &i in indices.iter().filter(|_| alias && stores_nothing) {
            if !promoted[i - start].is_container_ref()
                && let Some(held) = items.get(i)
                && held.nanbox_bits() != promoted[i - start].nanbox_bits()
            {
                promoted[i - start] = held.clone();
            }
        }
        // `alias` is false when the result's consumer copies the values and
        // nobody else can see the Seq (`MapGrepMode::GrepArrayValues`): no
        // cell is minted, and only the callback's own writes are published.
        for &i in indices.iter().filter(|_| alias) {
            // A slot an earlier grep promoted: its cell is shared as it is.
            if promoted[i - start].is_container_ref() {
                shared_cells.push(promoted[i - start].clone());
                continue;
            }
            let cell = Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                promoted[i - start].clone(),
            )));
            promoted[i - start] = cell.clone();
            shared_cells.push(cell);
        }
        // Publish the promotion by mutating the source `ArrayData` IN
        // PLACE rather than building a replacement and re-binding every
        // name that pointed at the old one. Both are visible to every
        // alias, but the old route reached them through
        // `overwrite_array_bindings_by_identity`, which walks the
        // CURRENT frame's `env` — so it only ever found the aliases
        // that happened to be lexically visible right here, and needed
        // a `pending_rw_writeback_sources` drain to keep the caller's
        // local slot from going stale behind it. Writing through the
        // `Gc` (ADR-0013 §7 made this sound at the primitive) reaches
        // every alias by construction, needs no drain, and does not
        // depend on which frame is running — which is what ADR-0058
        // step 3b needs, since a deferred grep promotes at PULL time,
        // in a frame where the source's names are long gone.
        {
            // SAFETY: no other borrow of the node's contents is live here (the
            // matched elements were cloned out before the callback ran), and
            // `promotion_guard` excludes another thread's structural write.
            let data = unsafe { crate::value::gc_contents_mut(&items) };
            // A promotion to a shared cell is a slot write, not a store.
            let len = data.len();
            let mut publish = |i: usize, v: Value| {
                // A slot that still holds this very value needs no store.
                if start + i < len && data[start + i].nanbox_bits() != v.nanbox_bits() {
                    data.replace_elem_raw(start + i, v);
                }
            };
            if stores_nothing {
                for &i in indices.iter().filter(|_| alias) {
                    publish(i - start, std::mem::replace(&mut promoted[i - start], Value::NIL));
                }
            } else {
                for (i, v) in promoted.into_iter().enumerate() {
                    publish(i, v);
                }
            }
        }
        drop(promotion_guard);
        // Build the result array from the shared cells (default `:v`
        // adverb). The `:k`/`:kv`/`:p` adverbs rebuild a fresh array in
        // `transform_result` from `indices`, which drops the aliasing (a
        // keys/pairs copy owns its values).
        //
        // The cells replace the result's items wholesale, so there must
        // be exactly one per matched element or the result would be
        // silently truncated -- which is what the old identity scan did
        // whenever it failed to locate a slot.
        let filtered = if alias
            && !indices.is_empty()
            && let ValueView::Array(filtered_items, fkind) = filtered.view()
        {
            debug_assert_eq!(
                shared_cells.len(),
                filtered_items.len(),
                "grep aliasing must cover every matched element"
            );
            if shared_cells.len() != filtered_items.len() {
                Value::array_with_kind(filtered_items.clone(), fkind)
            } else {
                let mut data = (**filtered_items).clone();
                data.replace_items_raw(shared_cells);
                Value::array_with_kind(crate::gc::Gc::new(data), fkind)
            }
        } else {
            filtered
        };
        grep_adverb
            .transform_result(filtered, &indices)
            .map(|result| (result, end))
    }
}

/// The number of slots from which on a `.grep` asks whether its matcher can
/// store anything.
const ASK_WHETHER_SILENT_FROM: usize = 16;

/// Whether a `last` appears anywhere in a grep matcher's body — in a nested
/// block or closure too, which the infinite-range path above treats as the
/// matcher's way of ending the search (ADR-0137 visitor).
// Cost: O(n), n = size of the AST of `body`; stops at the first `last`.
fn body_contains_last(body: &[Stmt]) -> bool {
    let mut scan = ContainsLast(false);
    walk_stmts(&mut scan, body);
    scan.0
}

struct ContainsLast(bool);

impl<'ast> Visit<'ast> for ContainsLast {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.0 {
            return;
        }
        if matches!(stmt, Stmt::Last(_)) {
            self.0 = true;
        } else {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.0 {
            return;
        }
        if matches!(
            expr,
            Expr::ControlFlow {
                kind: ControlFlowKind::Last,
                ..
            }
        ) {
            self.0 = true;
        } else {
            walk_expr(self, expr);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn contains_last(src: &str) -> bool {
        let stmts = crate::parse_dispatch::parse_source(src)
            .map(|(stmts, _)| stmts)
            .unwrap();
        body_contains_last(&stmts)
    }

    #[test]
    fn a_last_in_any_position_is_found() {
        assert!(contains_last("last if $_ > 3; True"));
        assert!(contains_last("my $s = \"{ last if $_ > 3 }\"; True"));
        assert!(contains_last("foo(:x($_ > 3 && last)); True"));
        assert!(!contains_last("next if $_ > 3; True"));
        assert!(!contains_last("say 'last'; True"));
    }
}
