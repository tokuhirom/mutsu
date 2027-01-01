//! `Supply.grep` / `Supply.map` over an on-demand source.
//!
//! Rakudo defines both as a new supply that taps its source:
//! `supply { whenever self -> \value { emit value if test.ACCEPTS(value) } }`.
//! The source's producer therefore runs once per tap of the *derived* supply,
//! and a value the producer emits long after the tap call returned (from a
//! `Supply.interval` tap, a `start` block, ...) still flows through the
//! transform.
//!
//! mutsu used to run the source's producer once, at `.grep`/`.map` time, and
//! turn whatever it emitted synchronously into a static snapshot. A producer
//! that only emits later (`Supply.on-demand(-> $p { Supply.interval(1).tap({
//! $p.emit(...) }) })`) produced an empty, already-finished supply, so a
//! `.grep(...).tap(...)` on it never saw a value (the Chronic `t/040-at.t`
//! hang, #9493).
//!
//! The derived supply is itself on-demand, with a native producer: an
//! `__SupplyDerive` shim that, when the derived supply is tapped, taps the
//! source with emit/done/quit forwarders bound to the derived supply's own
//! emitter. The forwarders apply the transform and re-emit, so the derived
//! supply follows the source exactly — synchronously for a finite source,
//! live for one that keeps emitting — and every consumer that already handles
//! an on-demand supply (tap, react `whenever`, `.list`, `.Promise`) handles it
//! with no special case.

use super::native_shim::native_method_shim;
use super::state_supplier::{TransformMode, register_supplier_close_callback};
use crate::runtime::*;
use crate::symbol::Symbol;
use crate::value::AttrMap;
use crate::value::ValueView;

const CLASS: &str = "__SupplyDerive";

impl Interpreter {
    /// Whether `attributes` is a `Proc::Async` output stream: it delivers
    /// nothing until the process is started and tapped, so a derived supply
    /// must tap it per tap of its own like an on-demand one, never snapshot
    /// its (empty) `values`.
    // Cost: O(1).
    pub(crate) fn is_proc_stream(attributes: &AttrMap) -> bool {
        !attributes.contains_key("supplier_id")
            && attributes.get("proc_output").is_some_and(Value::truthy)
    }

    /// Whether `attributes` is a [`Self::is_proc_stream`] or a Supply that owns
    /// an event channel.
    // Cost: O(1).
    pub(in crate::runtime) fn is_channel_backed_source(attributes: &AttrMap) -> bool {
        if attributes.contains_key("supplier_id") {
            return false;
        }
        attributes.get("proc_output").is_some_and(Value::truthy)
            // A Supply that owns an event channel itself (`Supply.interval`,
            // a socket's): it delivers nothing until tapped, so a transform
            // over it taps it per tap of its own like an on-demand one.
            || attributes
                .get("supply_id")
                .and_then(Value::as_int)
                .is_some_and(|id| id > 0 && crate::runtime::native_methods::has_supply_channel(id as u64))
    }

    /// Whether `attributes` is a [`Self::is_channel_backed_source`], or a view
    /// of one that reads its parent's channel (`.head(N)`, `.lines`).
    // Cost: O(1).
    pub(crate) fn reads_event_channel(attributes: &AttrMap) -> bool {
        Self::is_channel_backed_source(attributes)
            || !attributes.contains_key("supplier_id")
                && attributes
                    .get("parent_supply_id")
                    .and_then(Value::as_int)
                    .is_some_and(|id| {
                        id > 0 && crate::runtime::native_methods::has_supply_channel(id as u64)
                    })
    }

    /// A `whenever` over `map`/`grep`/`do`/`reduce` stages stacked on a
    /// `Proc::Async` output stream. The react drive loop reads the stream's
    /// channel itself, so the stages are folded into the subscription's
    /// callbacks and run on the react thread, in step with the sibling
    /// `whenever`s (tapping the stream from a native shim would deliver
    /// nothing, as no `await` of the process replays it). Returns the stream's
    /// attributes, the callback to deliver raw values to and the `LAST`
    /// callbacks, or `None` when the chain is not such a pipeline.
    // Cost: O(s), s = stages in the chain.
    pub(crate) fn wrap_proc_derived_stages(
        attrs: &AttrMap,
        callback: Value,
        last_callbacks: Vec<Value>,
    ) -> Option<(AttrMap, Value, Vec<Value>)> {
        let mut stages = Vec::new();
        let mut cur = attrs.clone();
        // The `.on-close` callbacks of every stage: closing the subscription
        // closes them all, the source first.
        let mut closers = Self::extract_supply_on_close_callbacks(&cur);
        while let Some(source) = cur.get("derive_source").cloned() {
            let mode = cur.get("derive_mode")?.to_string_value();
            if !matches!(mode.as_str(), "map" | "grep" | "do" | "reduce") {
                return None;
            }
            stages.push((mode, cur.get("derive_callable")?.clone()));
            let ValueView::Instance { attributes, .. } = source.view() else {
                return None;
            };
            cur = attributes.as_map().clone();
            closers.splice(0..0, Self::extract_supply_on_close_callbacks(&cur));
        }
        if !closers.is_empty() {
            cur.insert("on_close_callbacks".to_string(), Value::array(closers));
        }
        // The root is a stream the react drive loop reads itself: a
        // `Proc::Async` output, or a Supply owning an event channel
        // (`Supply.interval`, also behind a `.head(N)` stage reading its
        // parent's channel, #21808). Run as an on-demand body instead, the
        // stage tapped the stream and returned at once, which the react took
        // for the supply's end.
        if stages.is_empty() || !Self::reads_event_channel(&cur) {
            return None;
        }
        let mut next = callback;
        let mut lasts = last_callbacks;
        for (mode, callable) in stages {
            let mut stage_attrs = HashMap::new();
            stage_attrs.insert("callable".to_string(), callable);
            stage_attrs.insert("next".to_string(), next);
            let is_reduce = mode == "reduce";
            stage_attrs.insert("mode".to_string(), Value::str(mode));
            if is_reduce {
                stage_attrs.insert("reduce_id".to_string(), Value::int(reduce_register() as i64));
            }
            let stage = Value::make_instance(Symbol::intern(CLASS), stage_attrs);
            if is_reduce {
                lasts.insert(0, native_method_shim(stage.clone(), "__mutsu_stage_flush", false));
            }
            next = native_method_shim(stage, "__mutsu_stage_emit", true);
        }
        Some((cur, next, lasts))
    }

    /// The derived on-demand Supply for `source.grep(callable)` /
    /// `source.map(callable)`, where `source` is an on-demand supply.
    // Cost: O(1).
    pub(in crate::runtime) fn make_on_demand_derived_supply(
        source: Value,
        mode: TransformMode,
        callable: Value,
    ) -> Value {
        make_on_demand_derived_supply_named(source, mode_name(mode), callable)
    }

    /// The derived on-demand Supply for the stage `mode` with `params` over
    /// `source`, which is on-demand or backed by an event channel.
    // Cost: O(1).
    pub(in crate::runtime) fn make_on_demand_stage(source: Value, mode: &str, params: Value) -> Value {
        make_on_demand_derived_supply_named(source, mode, params)
    }

    /// The derived on-demand Supply for `source.head(count)`, where `source`
    /// is an on-demand supply: it taps the source per tap of its own, passes
    /// the first `count` values on, then signals done.
    // Cost: O(1).
    pub(in crate::runtime) fn make_on_demand_head_supply(source: Value, count: usize) -> Value {
        make_on_demand_derived_supply_named(source, "head", Value::int(count as i64))
    }

    /// The derived on-demand Supply for `source.reduce(callable)`: per tap of
    /// its own it taps the source, folds every value and emits the result
    /// (Nil for an empty source) when the source is done.
    // Cost: O(1).
    pub(in crate::runtime) fn make_on_demand_reduce_supply(source: Value, callable: Value) -> Value {
        make_on_demand_derived_supply_named(source, "reduce", callable)
    }

    /// The derived on-demand Supply for `source.lines(:chomp)`, where
    /// `source` is an on-demand supply (`supply { emit $text }`): per tap of
    /// its own it taps the source, buffers the emitted chunks and passes on
    /// each complete line, flushing a trailing partial line when the source
    /// is done. It used to read the source's (empty) materialized values and
    /// produced nothing (TAP's `parse-stream` over a file's contents).
    // Cost: O(1).
    pub(in crate::runtime) fn make_on_demand_lines_supply(source: Value, chomp: bool) -> Value {
        make_on_demand_derived_supply_named(source, "lines", Value::truth(chomp))
    }

    /// The attribute marking a derived Supply as a per-tap recipe over a live
    /// source (ADR-18443): it is on-demand like any derived stage, but what
    /// it ultimately taps is a live supplier.
    pub(crate) const LIVE_RECIPE_KEY: &'static str = "live_recipe";

    /// Whether a stage over `attributes` is built as a per-tap recipe
    /// (ADR-18443): the source is a recipe already, or a live supplier --
    /// a plain one, a `Supplier::Preserving` one (each tap of the stage taps
    /// it, so its first one replays the backlog) or a `schedule-on` one --
    /// but not a shared on-demand one or one carrying seeded values, which
    /// keep their eager stage for now. A supply that reads an event channel is
    /// such a source too: an output stream of a `Proc::Async`, what a socket
    /// receives, `Supply.interval`.
    // Cost: O(1).
    pub(in crate::runtime) fn stage_is_live_recipe(attributes: &AttrMap) -> bool {
        if attributes.contains_key(Self::LIVE_RECIPE_KEY) || Self::reads_event_channel(attributes) {
            return true;
        }
        let seeded = !attributes.get("live").is_some_and(Value::truthy)
            && matches!(attributes.get("values").map(Value::view),
                Some(ValueView::Array(values, ..)) if !values.is_empty());
        super::supplier_id_from_attrs(attributes).is_some()
            && !seeded
            && !attributes.contains_key("shared_on_demand")
    }

    /// Whether a stage over `attributes` must tap that source once per tap of
    /// its own: it is on-demand, or it reads an event channel (also through a
    /// `head(N)`, which keeps its limit in `head_limit` until it is tapped).
    // Cost: O(1).
    pub(in crate::runtime) fn source_is_tapped_per_tap(attributes: &AttrMap) -> bool {
        attributes.contains_key("on_demand_callback")
            || attributes.contains_key("head_limit")
            || Self::is_channel_backed_source(attributes)
    }

    /// `stage` without the live-recipe mark: its source is not live.
    // Cost: O(a), a = the Supply's attributes.
    pub(in crate::runtime) fn unmark_live_recipe(stage: Value) -> Value {
        let ValueView::Instance { attributes, .. } = stage.view() else {
            return stage;
        };
        let mut attrs = attributes.to_map();
        attrs.remove(Self::LIVE_RECIPE_KEY);
        Value::make_instance(crate::sym!("Supply"), attrs)
    }

    /// `derived` (a derived on-demand Supply) marked as a live recipe.
    // Cost: O(a), a = the Supply's attributes.
    pub(in crate::runtime) fn mark_live_recipe(derived: Value) -> Value {
        let ValueView::Instance { attributes, .. } = derived.view() else {
            return derived;
        };
        let mut attrs: HashMap<String, Value> = attributes
            .as_map()
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect();
        attrs.insert(Self::LIVE_RECIPE_KEY.to_string(), Value::TRUE);
        Value::make_instance(crate::sym!("Supply"), attrs)
    }


    /// Whether an `on_demand_callback` is a `supply { }` block body (which the
    /// parser lowers to `Supply.on-demand(-> $__mutsu_supply_emitter_N { … })`)
    /// rather than an explicit `Supply.on-demand(&producer)` producer. The two
    /// complete differently: the block when its body and `whenever`s finish,
    /// the producer only when it calls `done`.
    // Cost: O(p), p = the callback's parameter count.
    pub(crate) fn is_supply_block_producer(callback: &Value) -> bool {
        callback.as_sub().is_some_and(|data| {
            data.compiled_code
                .as_ref()
                .is_some_and(|cc| cc.is_supply_block_body)
                || data
                    .params
                    .iter()
                    .any(|p| p.starts_with(crate::parser::SUPPLY_EMITTER_PREFIX))
        })
    }

    /// `.Promise` of a derived on-demand supply, or of a `Proc::Async` stream: tap it and keep the promise
    /// with the last emitted value when it is done (break it on quit). The
    /// promise stays planned until then, like rakudo's.
    // Cost: O(1) plus the tap.
    pub(in crate::runtime) fn derived_supply_promise(
        &mut self,
        attributes: &AttrMap,
        promise: &crate::value::SharedPromise,
    ) -> Result<(), RuntimeError> {
        let mut fwd_attrs = HashMap::new();
        fwd_attrs.insert("promise".to_string(), Value::promise(promise.clone()));
        fwd_attrs.insert(
            "collect_id".to_string(),
            Value::int(next_collect_id() as i64),
        );
        let fwd = Value::make_instance(Symbol::intern(CLASS), fwd_attrs);
        let emit = native_method_shim(fwd.clone(), "__mutsu_promise_emit", true);
        let done = native_method_shim(fwd.clone(), "__mutsu_promise_done", false);
        let quit = native_method_shim(fwd, "__mutsu_promise_quit", true);
        let attrs_map: ValueMap = attributes.into();
        let supply = Value::make_instance(crate::sym!("Supply"), attrs_map);
        self.tap_to_the_end(&supply, emit, done, quit)
    }

    /// The callable of a stage died with `err`: quit the stage's supply and
    /// let go of its source, also when a tap throws the quit.
    // Cost: O(1) plus the downstream quit and the source's close.
    fn quit_derive_stage(
        &mut self,
        err: RuntimeError,
        emitter: &Value,
    ) -> Result<Value, RuntimeError> {
        let reason = self.supply_stage_quit_reason(err)?;
        let quit = self.call_method_with_values(emitter.clone(), "quit", vec![reason]);
        self.release_derive_source(emitter)?;
        quit.map(|_| Value::NIL)
    }

    /// The `quit` handler of a tap that was given none: it throws the reason,
    /// so the exception leaves the `quit` or `emit` that caused it (rakudo's
    /// `DEATH`).
    // Cost: O(1).
    pub(in crate::runtime) fn unhandled_quit_handler() -> Value {
        let forwarder = Value::make_instance(Symbol::intern(CLASS), HashMap::new());
        native_method_shim(forwarder, "__mutsu_unhandled_quit", true)
    }

    /// The callback of a tap that was given none.
    // Cost: O(1).
    pub(in crate::runtime) fn ignoring_tap_callback() -> Value {
        let forwarder = Value::make_instance(Symbol::intern(CLASS), HashMap::new());
        native_method_shim(forwarder, "__mutsu_ignore", true)
    }

    pub(in crate::runtime) fn native_supply_derive(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let arg = args.into_iter().next().unwrap_or(Value::NIL);
        match method {
            // Cost: O(1).
            "__mutsu_promise_emit" => {
                if let Some(id) = attributes.get("collect_id").and_then(|v| v.as_int())
                    && let Ok(mut map) = collected_last().lock()
                {
                    map.insert(id as u64, arg);
                }
                Ok(Value::NIL)
            }
            // Cost: O(1).
            "__mutsu_promise_done" => {
                let last = attributes
                    .get("collect_id")
                    .and_then(|v| v.as_int())
                    .and_then(|id| collected_last().lock().ok()?.remove(&(id as u64)))
                    .unwrap_or(Value::NIL);
                if let Some(ValueView::Promise(p)) = attributes.get("promise").map(Value::view) {
                    p.keep(last, String::new(), String::new());
                }
                Ok(Value::NIL)
            }
            // Cost: O(1).
            "__mutsu_promise_quit" => {
                if let Some(id) = attributes.get("collect_id").and_then(|v| v.as_int())
                    && let Ok(mut map) = collected_last().lock()
                {
                    map.remove(&(id as u64));
                }
                if let Some(ValueView::Promise(p)) = attributes.get("promise").map(Value::view) {
                    p.break_with(arg, String::new(), String::new());
                }
                Ok(Value::NIL)
            }
            // Cost: O(1).
            "__mutsu_ignore" => Ok(Value::NIL),
            // Cost: O(1).
            "__mutsu_unhandled_quit" => Err(Self::runtime_error_from_supply_reason(arg)),
            // Cost: O(1) plus one call of the stage callable.
            "__mutsu_stage_emit" => self.stage_emit(attributes, arg),
            // Cost: O(1) plus the downstream callback.
            "__mutsu_stage_flush" => {
                let next = attributes.get("next").cloned().unwrap_or(Value::NIL);
                if let Some(id) = reduce_id(attributes) {
                    let result = reduce_finish(id).unwrap_or(Value::NIL);
                    self.call_sub_value(next, vec![result])?;
                }
                Ok(Value::NIL)
            }
            // Cost: O(1) plus the source's own tap.
            "__mutsu_derive_start" => self.derive_start(attributes, arg.deref_container()),
            // Cost: O(1) plus the scheduler's `.cue`.
            "__mutsu_interval_start" => {
                self.start_scheduler_interval(attributes, arg.deref_container())
            }
            // Cost: O(1) plus one call of the transform callable.
            "__mutsu_derive_emit" => {
                let emitter = attributes.get("emitter").cloned().unwrap_or(Value::NIL);
                let callable = attributes.get("callable").cloned().unwrap_or(Value::NIL);
                if let Some(id) = super::supply_derive_buffer::buffer_id(attributes) {
                    // `batch` / `tail` / `produce` / `elems` / `words`.
                    if self.buffer_stage_emit(id, &callable, arg, &emitter)? {
                        self.release_derive_source(&emitter)?;
                    }
                    return Ok(Value::NIL);
                }
                if let Some(id) = lines_id(attributes) {
                    let chomp = attributes.get("callable").is_some_and(Value::truthy);
                    for line in lines_take(id, &arg.to_string_value(), chomp, false) {
                        self.call_method_with_values(emitter.clone(), "emit", vec![line])?;
                    }
                    return Ok(Value::NIL);
                }
                if let Some(id) = reduce_id(attributes) {
                    // `reduce`: fold into the tap's accumulator; nothing is
                    // emitted until the source is done.
                    let acc = reduce_take(id);
                    let next = match acc {
                        Some(acc) => self.with_catch_marker(|this| {
                            this.call_supply_callback(callable, vec![acc, arg])
                        }),
                        None => Ok(arg),
                    };
                    let next = match next {
                        Ok(next) => next,
                        Err(err) => return self.quit_derive_stage(err, &emitter),
                    };
                    reduce_put(id, next);
                    return Ok(Value::NIL);
                }
                if let Some(id) = super::supply_derive_dedup::dedup_id(attributes) {
                    // `unique` / `squish`: pass the value on unless it
                    // repeats a key; `repeated`: only if it does (see
                    // `supply_derive_dedup`).
                    let mode = attributes.get("mode").map(Value::to_string_value);
                    let squish = mode.as_deref() == Some("squish");
                    let repeated = mode.as_deref() == Some("repeated");
                    let admitted = self
                        .with_catch_marker(|this| this.dedup_admit(id, squish, &callable, &arg));
                    match admitted {
                        Ok(admitted) if admitted != repeated => {
                            self.call_method_with_values(emitter, "emit", vec![arg])?;
                        }
                        Ok(_) => {}
                        Err(err) => return self.quit_derive_stage(err, &emitter),
                    }
                    return Ok(Value::NIL);
                }
                if let Some(id) = head_id(attributes) {
                    // `head`: pass the value on while the counter lasts, and
                    // finish the derived supply with the last one.
                    let Some(last) = head_take(id) else {
                        return Ok(Value::NIL);
                    };
                    self.call_method_with_values(emitter.clone(), "emit", vec![arg])?;
                    if last {
                        self.call_method_with_values(emitter.clone(), "done", vec![])?;
                        // The stage is complete: release the source tap it
                        // made, as rakudo does (ADR-18443).
                        self.release_derive_source(&emitter)?;
                    }
                    return Ok(Value::NIL);
                }
                let mode = attributes.get("mode").map(Value::to_string_value);
                let applied = self.with_catch_marker(|this| match mode.as_deref() {
                    Some("map") => this.call_stage_callable(callable, vec![arg]).map(Some),
                    Some(super::supply_derive_eager::EAGER_STAGE_MODE) => Ok(Some(arg)),
                    Some("do") => this
                        .call_stage_callable(callable, vec![arg.clone()])
                        .map(|_| Some(arg)),
                    _ => this
                        .stage_admits(&arg, &callable)
                        .map(|keep| keep.then_some(arg)),
                });
                // A dying callable quits this stage's supply instead of
                // unwinding into whatever emitted the value (#18473), and the
                // stopped stage lets go of its source.
                let out = match applied {
                    Ok(out) => out,
                    Err(err) => return self.quit_derive_stage(err, &emitter),
                };
                if let Some(value) = out {
                    self.call_method_with_values(emitter, "emit", vec![value])?;
                }
                Ok(Value::NIL)
            }
            // Cost: O(1).
            "__mutsu_derive_done" => {
                let emitter = attributes.get("emitter").cloned().unwrap_or(Value::NIL);
                if let Some(id) = lines_id(attributes) {
                    // A trailing line with no terminator is still a line.
                    let chomp = attributes.get("callable").is_some_and(Value::truthy);
                    for line in lines_take(id, "", chomp, true) {
                        self.call_method_with_values(emitter.clone(), "emit", vec![line])?;
                    }
                }
                if let Some(id) = super::supply_derive_dedup::dedup_id(attributes) {
                    super::supply_derive_dedup::dedup_finish(id);
                }
                if let Some(id) = super::supply_derive_buffer::buffer_id(attributes) {
                    self.classify_finish(id, None)?;
                    let callable = attributes.get("callable").cloned().unwrap_or(Value::NIL);
                    let collected =
                        self.with_catch_marker(|this| this.collect_finish(id, &callable));
                    let collected = match collected {
                        Ok(values) => values,
                        Err(err) => return self.quit_derive_stage(err, &emitter),
                    };
                    for value in collected {
                        self.call_method_with_values(emitter.clone(), "emit", vec![value])?;
                    }
                    for value in super::supply_derive_buffer::buffer_finish(id) {
                        self.call_method_with_values(emitter.clone(), "emit", vec![value])?;
                    }
                }
                if let Some(id) = reduce_id(attributes) {
                    // An empty source reduces to Nil, like Rakudo.
                    let result = reduce_finish(id).unwrap_or(Value::NIL);
                    self.call_method_with_values(emitter.clone(), "emit", vec![result])?;
                }
                if let Some(id) = head_id(attributes)
                    && !head_finish(id)
                {
                    // The count already ran out and `done` was sent.
                    return Ok(Value::NIL);
                }
                self.call_method_with_values(emitter, "done", vec![])?;
                Ok(Value::NIL)
            }
            // Cost: O(1).
            "__mutsu_derive_quit" => {
                let emitter = attributes.get("emitter").cloned().unwrap_or(Value::NIL);
                if let Some(id) = lines_id(attributes) {
                    lines_take(id, "", false, true);
                }
                if let Some(id) = reduce_id(attributes) {
                    reduce_finish(id);
                }
                if let Some(id) = super::supply_derive_dedup::dedup_id(attributes) {
                    super::supply_derive_dedup::dedup_finish(id);
                }
                if let Some(id) = super::supply_derive_buffer::buffer_id(attributes) {
                    self.classify_finish(id, Some(&arg))?;
                    super::supply_derive_buffer::buffer_retire(id);
                }
                if let Some(id) = head_id(attributes)
                    && !head_finish(id)
                {
                    return Ok(Value::NIL);
                }
                self.call_method_with_values(emitter, "quit", vec![arg])?;
                Ok(Value::NIL)
            }
            // Cost: O(1) plus closing the source tap.
            "__mutsu_derive_close" => {
                if let Some(id) = super::supply_derive_buffer::buffer_id(attributes) {
                    super::supply_derive_buffer::buffer_retire(id);
                }
                if let Some(tap) = attributes.get("source_tap").cloned() {
                    self.call_method_with_values(tap, "close", vec![])?;
                }
                Ok(Value::NIL)
            }
            _ => Err(RuntimeError::new(format!(
                "No native method '{}' on '{}'",
                method, CLASS
            ))),
        }
    }

    /// Close the source tap a derived stage made, once the stage itself has
    /// finished on its own (a `head` that reached its count, a callable that
    /// died): run the close callbacks `derive_start` registered on the stage's
    /// emitter. A tap close of the derived supply runs the same callbacks;
    /// taking them makes it run-once.
    // Cost: O(c), c = close callbacks registered on the emitter.
    fn release_derive_source(&mut self, emitter: &Value) -> Result<(), RuntimeError> {
        self.async_state.stage_stopped = true;
        if let ValueView::Instance { attributes, .. } = emitter.view()
            && let Some(ValueView::Int(sid)) = attributes.as_map().get(crate::sym!("supplier_id")).map(Value::view)
        {
            // Seen by `derive_start` when the callbacks are not registered yet.
            super::state::supplier_mark_block_closed(sid as u64);
            for cb in super::state_supplier::take_supplier_close_callbacks(sid as u64) {
                self.call_sub_value(cb, vec![])?;
            }
        }
        Ok(())
    }

    /// [`Self::call_supply_callback`] for the callable of a stage: the
    /// unhandled `Failure` it answers is thrown, as in the `supply` block
    /// rakudo writes the stage as.
    // Cost: as the call.
    fn call_stage_callable(
        &mut self,
        callable: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let answer = self.call_supply_callback(callable, args)?;
        Self::unhandled_failure_error(&answer)?;
        Ok(answer)
    }

    /// Whether the matcher of a `grep` stage lets `value` through. A block is
    /// called with the value itself, so an unhandled `Failure` it answers is
    /// thrown ([`Self::call_stage_callable`]).
    // Cost: as the smartmatch.
    fn stage_admits(&mut self, value: &Value, matcher: &Value) -> Result<bool, RuntimeError> {
        if matcher.as_sub().is_some_and(|data| data.takes_topic()) {
            let answer = self.call_stage_callable(matcher.clone(), vec![value.clone()])?;
            return self.eval_truthy_result(&answer);
        }
        self.try_smart_match(value, matcher)
    }

    /// One value through a react-side stage: apply the transform and hand the
    /// result to the next callback (`reduce` only folds; its flush emits).
    fn stage_emit(&mut self, attributes: &AttrMap, arg: Value) -> Result<Value, RuntimeError> {
        let next = attributes.get("next").cloned().unwrap_or(Value::NIL);
        let callable = attributes.get("callable").cloned().unwrap_or(Value::NIL);
        if let Some(id) = reduce_id(attributes) {
            let next_acc = match reduce_take(id) {
                Some(acc) => self.call_supply_callback(callable, vec![acc, arg])?,
                None => arg,
            };
            reduce_put(id, next_acc);
            return Ok(Value::NIL);
        }
        let out = match attributes.get("mode").map(Value::to_string_value).as_deref() {
            Some("map") => Some(self.call_stage_callable(callable, vec![arg])?),
            Some("do") => {
                self.call_stage_callable(callable, vec![arg.clone()])?;
                Some(arg)
            }
            _ => self.stage_admits(&arg, &callable)?.then_some(arg),
        };
        if let Some(value) = out {
            self.call_sub_value(next, vec![value])?;
        }
        Ok(Value::NIL)
    }

    /// The derived supply was tapped: tap the source with forwarders bound to
    /// `emitter` (the derived supply's own emitter), and make closing the
    /// derived tap close the source tap too.
    fn derive_start(
        &mut self,
        attributes: &AttrMap,
        emitter: Value,
    ) -> Result<Value, RuntimeError> {
        let source = attributes.get("source").cloned().unwrap_or(Value::NIL);
        let mut fwd_attrs = HashMap::new();
        for key in ["mode", "callable"] {
            if let Some(v) = attributes.get(key) {
                fwd_attrs.insert(key.to_string(), v.clone());
            }
        }
        fwd_attrs.insert("emitter".to_string(), emitter.clone());
        let is_head = attributes
            .get("mode")
            .is_some_and(|m| m.to_string_value() == "head");
        if is_head {
            let count = attributes
                .get("callable")
                .and_then(|c| c.as_int())
                .unwrap_or(0)
                .max(0) as usize;
            if count == 0 {
                self.call_method_with_values(emitter, "done", vec![])?;
                return Ok(Value::NIL);
            }
            fwd_attrs.insert(
                "head_id".to_string(),
                Value::int(head_register(count) as i64),
            );
        }
        if attributes
            .get("mode")
            .is_some_and(|m| m.to_string_value() == "lines")
        {
            fwd_attrs.insert("lines_id".to_string(), Value::int(lines_register() as i64));
        }
        if attributes
            .get("mode")
            .is_some_and(|m| m.to_string_value() == "reduce")
        {
            fwd_attrs.insert("reduce_id".to_string(), Value::int(reduce_register() as i64));
        }
        if attributes
            .get("mode")
            .is_some_and(|m| matches!(m.to_string_value().as_str(), "unique" | "squish" | "repeated"))
        {
            fwd_attrs.insert(
                "dedup_id".to_string(),
                Value::int(super::supply_derive_dedup::dedup_register() as i64),
            );
        }
        let mode = attributes.get("mode").map(Value::to_string_value).unwrap_or_default();
        let buffer_id = attributes.get("callable").and_then(|params| {
            super::supply_derive_buffer::buffer_register(&mode, params)
        });
        if let Some(id) = buffer_id {
            fwd_attrs.insert("buffer_id".to_string(), Value::int(id as i64));
        }
        let forwarder = Value::make_instance(Symbol::intern(CLASS), fwd_attrs);
        let tap_args = vec![
            native_method_shim(forwarder.clone(), "__mutsu_derive_emit", true),
            Value::pair(
                "done".to_string(),
                native_method_shim(forwarder.clone(), "__mutsu_derive_done", false),
            ),
            Value::pair(
                "quit".to_string(),
                native_method_shim(forwarder, "__mutsu_derive_quit", true),
            ),
        ];
        // `stable` / `migrate`: this tap's own instance of the stage.
        let (source, mut closers, feed) = if mode == super::supply_derive_eager::EAGER_STAGE_MODE {
            let params = attributes.get("callable").cloned().unwrap_or(Value::NIL);
            self.eager_stage_for_tap(source, &params)?
        } else {
            (source, Vec::new(), None)
        };
        let source_tap = self.call_method_with_values(source, "tap", tap_args)?;
        if let Some(feed) = feed {
            closers.extend(self.feed_eager_stage(feed)?);
        }
        if matches!(source_tap.view(), ValueView::Instance { .. })
            && let ValueView::Instance { attributes, .. } = emitter.view()
            && let Some(ValueView::Int(sid)) =
                attributes.as_map().get(crate::sym!("supplier_id")).map(Value::view)
        {
            let mut close_attrs = HashMap::new();
            close_attrs.insert("source_tap".to_string(), source_tap);
            if let Some(id) = buffer_id {
                close_attrs.insert("buffer_id".to_string(), Value::int(id as i64));
            }
            let closer = native_method_shim(
                Value::make_instance(Symbol::intern(CLASS), close_attrs),
                "__mutsu_derive_close",
                false,
            );
            register_supplier_close_callback(sid as u64, closer);
            for closer in closers {
                register_supplier_close_callback(sid as u64, closer);
            }
            // The stage may have ended while its source was being tapped (a
            // `head` of a source that emits on another thread, or in the tap),
            // and found no close callback: release the source now.
            if super::state::supplier_block_is_closed(sid as u64) {
                self.release_derive_source(&emitter)?;
            }
        }
        Ok(Value::NIL)
    }
}

pub(in crate::runtime) fn make_on_demand_derived_supply_named(source: Value, mode: &str, callable: Value) -> Value {
    let mut producer_attrs = HashMap::new();
    producer_attrs.insert("source".to_string(), source.clone());
    producer_attrs.insert("mode".to_string(), Value::str(mode.to_string()));
    producer_attrs.insert("callable".to_string(), callable.clone());
    let producer = native_method_shim(
        Value::make_instance(Symbol::intern(CLASS), producer_attrs),
        "__mutsu_derive_start",
        true,
    );
    let mut attrs = HashMap::new();
    attrs.insert("values".to_string(), Value::array(Vec::new()));
    attrs.insert("taps".to_string(), Value::array(Vec::new()));
    attrs.insert("live".to_string(), Value::FALSE);
    attrs.insert("on_demand_callback".to_string(), producer);
    attrs.insert("derived_on_demand".to_string(), Value::TRUE);
    // Kept so the react drive loop can run a stage over a `Proc::Async`
    // channel on its own thread (see `wrap_proc_derived_stages`).
    attrs.insert("derive_source".to_string(), source);
    attrs.insert("derive_mode".to_string(), Value::str(mode.to_string()));
    attrs.insert("derive_callable".to_string(), callable);
    Value::make_instance(crate::sym!("Supply"), attrs)
}

fn mode_name(mode: TransformMode) -> &'static str {
    match mode {
        TransformMode::Map => "map",
        TransformMode::Grep => "grep",
        TransformMode::Do => "do",
    }
}

/// Remaining counts of the live `head` taps, keyed by a per-tap id: the
/// forwarder instances are rebuilt per delivery, so the count cannot live in
/// their attributes.
fn head_counters() -> &'static std::sync::Mutex<HashMap<u64, usize>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, usize>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

fn head_register(count: usize) -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(1);
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = head_counters().lock() {
        map.insert(id, count);
    }
    id
}

fn head_id(attributes: &AttrMap) -> Option<u64> {
    attributes
        .get("head_id")
        .and_then(|v| v.as_int())
        .map(|n| n as u64)
}

/// Take one slot of a `head` tap: `None` when its count already ran out,
/// otherwise whether this value is the last one.
fn head_take(id: u64) -> Option<bool> {
    let mut map = head_counters().lock().ok()?;
    let left = map.get_mut(&id)?;
    *left -= 1;
    if *left == 0 {
        map.remove(&id);
        Some(true)
    } else {
        Some(false)
    }
}

/// The source finished or quit: `true` when the derived supply must still be
/// finished (the count had not run out), and retires the counter.
fn head_finish(id: u64) -> bool {
    head_counters()
        .lock()
        .is_ok_and(|mut map| map.remove(&id).is_some())
}

/// The running accumulator of each live `reduce` tap, keyed by a per-tap id
/// (the forwarder instances are rebuilt per delivery, as for `head`). The
/// entry exists from registration; its value is `None` until the first emit.
fn reduce_accs() -> &'static std::sync::Mutex<HashMap<u64, Option<Value>>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, Option<Value>>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

fn reduce_register() -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(1);
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = reduce_accs().lock() {
        map.insert(id, None);
    }
    id
}

fn reduce_id(attributes: &AttrMap) -> Option<u64> {
    attributes
        .get("reduce_id")
        .and_then(|v| v.as_int())
        .map(|n| n as u64)
}

/// Take the accumulator out while the callable runs (no lock held across it).
fn reduce_take(id: u64) -> Option<Value> {
    reduce_accs().lock().ok()?.get_mut(&id)?.take()
}

fn reduce_put(id: u64, value: Value) {
    if let Ok(mut map) = reduce_accs().lock()
        && let Some(slot) = map.get_mut(&id)
    {
        *slot = Some(value);
    }
}

/// Retire the tap's accumulator and return its final value.
fn reduce_finish(id: u64) -> Option<Value> {
    reduce_accs().lock().ok()?.remove(&id)?
}

/// The last value each `.Promise` tap has seen, keyed by a per-call id.
fn collected_last() -> &'static std::sync::Mutex<HashMap<u64, Value>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, Value>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

fn next_collect_id() -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(1);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

/// The partial-line buffers of the live `lines` taps, keyed by a per-tap id
/// (the forwarder instances are rebuilt per delivery, as for `head`).
fn line_buffers() -> &'static std::sync::Mutex<HashMap<u64, String>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, String>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

fn lines_register() -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(1);
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    if let Ok(mut map) = line_buffers().lock() {
        map.insert(id, String::new());
    }
    id
}

fn lines_id(attributes: &AttrMap) -> Option<u64> {
    attributes
        .get("lines_id")
        .and_then(|v| v.as_int())
        .map(|n| n as u64)
}

/// Append `chunk` to the tap's buffer and take every complete line; with
/// `finish`, also the trailing partial line, and retire the buffer.
// Cost: O(c + b), c = chars of the chunk, b = chars buffered.
fn lines_take(id: u64, chunk: &str, chomp: bool, finish: bool) -> Vec<Value> {
    let Ok(mut map) = line_buffers().lock() else {
        return Vec::new();
    };
    let Some(buffer) = map.get_mut(&id) else {
        return Vec::new();
    };
    buffer.push_str(chunk);
    let lines = super::state::take_complete_lines_from_buffer(buffer, chomp, finish);
    if finish {
        map.remove(&id);
    }
    lines.into_iter().map(Value::str).collect()
}
