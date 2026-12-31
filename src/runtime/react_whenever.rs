use super::*;
use crate::runtime::native_methods::supply_channel::SupplyReceiver;

/// A subscription registered by a `whenever` block inside a `react` block.
pub(crate) struct ReactSubscription {
    pub whenever_id: Option<u64>,
    pub receiver: Option<SupplyReceiver>,
    pub supplier_id: Option<u64>,
    pub callback: Value,
    pub close_callbacks: Vec<Value>,
    pub last_callbacks: Vec<Value>,
    pub quit_callbacks: Vec<Value>,
    pub done: bool,
    /// When true, split incoming chunks into lines before calling the callback.
    pub is_lines: bool,
    /// Whether a line goes to the body without its line break.
    pub line_chomp: bool,
    /// Buffer for incomplete lines (when is_lines is true).
    pub line_buffer: String,
    /// Optional limit on number of emissions (from .head(N))
    pub head_limit: Option<usize>,
    /// Count of emissions so far (used with head_limit)
    pub emit_count: usize,
    /// Direct Channel source (for `whenever $channel { ... }`)
    pub channel: Option<crate::value::SharedChannel>,
    pub promise: Option<crate::value::SharedPromise>,
    /// When this subscription was flattened out of an on-demand `supply { ... }`
    /// body, a promise that resolves when the body's emitter is done. The inner
    /// `whenever`'s `done` is rewritten to `$emitter.done()`, which marks the
    /// emitter done (and resolves this promise) rather than raising the
    /// react-done signal — and the emitter's done state is reset immediately
    /// afterwards, so the loop cannot observe it by polling the supplier. The
    /// promise survives that reset, so the event loop watches it to complete
    /// the subscription once the emitter is done.
    pub on_demand_done: Option<crate::value::SharedPromise>,
    /// When this subscription's live source (`supplier_id`/`receiver`) was
    /// flattened directly out of an on-demand `supply { ... }` body (a
    /// `whenever <live-source> { ... }` statement inside that body), the
    /// body's own emitter supplier id. A `LAST`-phaser die while processing
    /// THIS subscription's terminal event is attributed to the *owning*
    /// on-demand supply's completion (`supplier_quit`) rather than crashing
    /// the whole drive loop raw, so an outer `whenever <that supply>`'s own
    /// `QUIT` phaser gets a chance to handle it — matching `raku`, where a
    /// nested on-demand supply's `LAST`-phaser die reaches the outer
    /// subscriber's `QUIT` (see
    /// `todo/deep/nested-on-demand-supply-last-phaser-die-does-not-reach-outer-quit.md`).
    pub emitter_supplier_id: Option<u64>,
    /// The emitter's id of the `supply { ... }` block this subscription
    /// stands for (see `vm_react_blocks`): it has no source of its own and
    /// carries the phasers of the `whenever` that reads the block.
    pub block: Option<u64>,
    /// Keeps what an on-demand producer emitted from another thread before
    /// this subscription's sink was registered (see
    /// `Interpreter::async_emitter_subscription`).
    pub _setup: Option<crate::runtime::native_methods::TapSetupHold>,
}

impl ReactSubscription {
    /// The supplier-backed ones of `subs[first..]`, as
    /// `supplier_sinks_register_batch` takes them.
    // Cost: O(n), n = `subs.len() - first`.
    pub(crate) fn supplier_regs(subs: &[Self], first: usize) -> Vec<(u64, usize, Option<u64>)> {
        subs[first..]
            .iter()
            .enumerate()
            .filter_map(|(i, sub)| sub.supplier_id.map(|sid| (sid, first + i, sub.whenever_id)))
            .collect()
    }

    /// A subscription with no source wired up and no phasers: every field at
    /// its inert default except `callback`. Callers fill in the source field
    /// (`receiver` / `supplier_id` / `channel` / `promise`) and any collected
    /// phaser callbacks via struct-update syntax (`..ReactSubscription::new(cb)`).
    pub(crate) fn new(callback: Value) -> Self {
        ReactSubscription {
            whenever_id: None,
            receiver: None,
            supplier_id: None,
            callback,
            close_callbacks: Vec::new(),
            last_callbacks: Vec::new(),
            quit_callbacks: Vec::new(),
            done: false,
            is_lines: false,
            line_chomp: true,
            line_buffer: String::new(),
            head_limit: None,
            emit_count: 0,
            channel: None,
            promise: None,
            on_demand_done: None,
            emitter_supplier_id: None,
            block: None,
            _setup: None,
        }
    }
}

/// A streaming consumer for an on-demand `supply { ... }` body driven by `react`.
/// While registered (keyed by the emitter's `supplier_id`), each `emit` in the
/// supply body delivers its value to `consumer_cb` synchronously rather than
/// buffering. This lets a synchronously infinite body be terminated when the
/// consumer signals `done`: the consumer's `done` marks the stream `done`, and
/// the next `emit` to a `done` consumer unwinds the body.
pub(crate) struct StreamConsumer {
    pub supplier_id: u64,
    pub consumer_cb: Value,
    /// The `LAST` phasers of the `whenever`, for a `last` in its body.
    pub last_callbacks: Vec<Value>,
    pub done: bool,
    /// The `whenever` ended itself with `last`: it takes no further value,
    /// and its phasers have run.
    pub ended: bool,
    /// The body of the `whenever` died.
    pub died: bool,
    /// How many supply blocks were running when the `whenever` subscribed:
    /// the ones its body is in. The source's own are not among them.
    pub emitters_base: usize,
}

/// Completion policy for the shared subscription drive loop
/// (`drive_react_subscriptions`).
///
/// The same poll loop backs both `react { ... }` and `await $supply` /
/// `$supply.Promise`; they differ only in how a `whenever` value is dispatched
/// and when the loop terminates:
/// - `React` runs every subscription to completion via `run_react_consumer`
///   (which maps `done`/`next`/`last`), then fires the CLOSE phasers.
/// - `Promise` drives the subscriptions only until the awaited promise resolves
///   — the supply body's inner `done` keeps it through the supplier registry.
pub(crate) enum SupplyDrivePolicy {
    React,
    Promise {
        promise: crate::value::SharedPromise,
        last_value: Value,
        /// The supplier the `supply { ... }` body's `emit` writes to. A supply
        /// is done once all of its `whenever`s have completed, and Raku keeps
        /// its promise with the final value it emitted -- which lives in this
        /// supplier's `emitted` list, not in the drive loop's own capture. The
        /// loop signals completion by `done`ing it, which resolves the promise
        /// through the registry with exactly that value.
        emitter_supplier_id: Option<u64>,
    },
}

impl SupplyDrivePolicy {
    /// The supply block behind the awaited promise is done: keep the promise,
    /// unless it is resolved, with the last value the block emitted, and end
    /// the block's own supplier. Nothing for a `react`.
    // Cost: O(1), plus what waits for the promise.
    pub(crate) fn keep_awaited(&self) {
        let SupplyDrivePolicy::Promise {
            promise,
            last_value,
            emitter_supplier_id,
            ..
        } = self
        else {
            return;
        };
        // A failure broke it, which `supplier_done` below must not undo.
        if promise.is_resolved() {
            return;
        }
        let emitted =
            emitter_supplier_id.and_then(crate::runtime::native_methods::supplier_last_emitted);
        let result = emitted.unwrap_or_else(|| last_value.clone());
        promise.keep(result, String::new(), String::new());
        if let Some(sid) = *emitter_supplier_id {
            crate::runtime::native_methods::supplier_done(sid);
        }
    }
}

impl Interpreter {
    /// If a streaming consumer is registered for `supplier_id`, deliver `value`
    /// to it synchronously and return `Some(result)`; otherwise return `None`
    /// so the caller falls back to the normal buffering path.
    ///
    /// - If the consumer is already `done`, this is an emit-to-dead-consumer:
    ///   return a benign react-done signal that unwinds the supply body.
    /// - Otherwise run the consumer callback. If it signals `done`, mark the
    ///   stream done and fire the body's CLOSE phasers synchronously (so e.g.
    ///   `until my $done { ... } CLOSE { $done = True }` terminates cleanly),
    ///   then return `Ok` so the current `emit` completes normally.
    pub(super) fn try_stream_emit(
        &mut self,
        supplier_id: u64,
        value: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        let idx = self
            .async_state
            .supply_stream_consumers
            .iter()
            .position(|c| c.supplier_id == supplier_id)?;
        if self.async_state.supply_stream_consumers[idx].done {
            return Some(Err(RuntimeError::supply_terminate_signal()));
        }
        if self.async_state.supply_stream_consumers[idx].ended {
            // The reader is gone: the next `emit` leaves the running body, and
            // the body of a `whenever` still being replayed gives up its value.
            let running = self
                .async_state
                .supply_emit_buffer
                .iter()
                .any(|f| f.owner == Some(supplier_id));
            return Some(Err(if running {
                RuntimeError::supply_terminate_signal()
            } else {
                RuntimeError::next_signal()
            }));
        }
        let cb = self.async_state.supply_stream_consumers[idx]
            .consumer_cb
            .clone();
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        // The `match` below handles `is_react_done()` raised anywhere in this
        // call's dynamic extent — see `runtime::react_done_handler_depth`.
        let _react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        // A consumer written in no `supply` block belongs to the react itself.
        let block = Self::block_of_callback(&cb);
        let of_react = Self::whenever_tap_emitter(&cb).0.is_none();
        // The body has a frame of its own: a `whenever` in it is not one of the
        // running source.
        self.async_state.supply_emit_buffer.push(EmitFrame::default());
        // A `whenever` in the body belongs to the block the body is written in,
        // not to the source that is emitting.
        let emitters = &mut self.async_state.active_supply_emitters;
        let base = self.async_state.supply_stream_consumers[idx]
            .emitters_base
            .min(emitters.len());
        let of_source = emitters.split_off(base);
        let cb_result = self.call_react_callback(&cb, vec![value.clone()]);
        self.async_state.active_supply_emitters.truncate(base);
        self.async_state.active_supply_emitters.extend(of_source);
        drop(_react_done_handler);
        self.hand_registrations_to_loop();
        match cb_result {
            // A routine's `done` ends the block this `whenever` is written in,
            // which closes its tap of the source.
            Err(e) if self.ends_block(&e, block) => {
                self.async_state.supply_stream_consumers[idx].ended = true;
                Some(self.run_supply_close_callbacks(supplier_id))
            }
            Err(e) if e.is_react_done() => {
                self.async_state.supply_stream_consumers[idx].done = true;
                for close_cb in
                    crate::runtime::native_methods::take_supplier_close_callbacks(supplier_id)
                {
                    if let Err(ce) = self.call_sub_value(close_cb, Vec::new()) {
                        return Some(Err(ce));
                    }
                }
                Some(Ok(()))
            }
            Err(e) if e.is_own_next() => Some(Ok(())),
            Err(e) if e.is_own_last() => {
                let ended = self.end_stream_consumer(idx, supplier_id, value, of_react);
                Some(ended.map_err(|e| self.consumer_failure(e, block)))
            }
            Err(e) => {
                self.async_state.supply_stream_consumers[idx].died = e.control.is_none();
                Some(Err(self.consumer_failure(e, block)))
            }
            Ok(_) => Some(Ok(())),
        }
    }

    /// `err` left the body or a phaser of the `whenever` that reads a supply,
    /// while the supply was emitting to it: it is a failure of `block`, the
    /// supply block that `whenever` is written in, and not of the source.
    // Cost: O(1).
    fn consumer_failure(&mut self, mut err: RuntimeError, block: Option<u64>) -> RuntimeError {
        if err.control.is_none() && !err.from_downstream_tap() {
            err.set_from_downstream_tap();
            self.async_state.failed_consumer_block = block;
        }
        err
    }

    /// The `whenever` that reads the supply `supplier_id` ran `last` for
    /// `value`: its tap closes. Its `LAST` phasers come before the supply's
    /// `CLOSE` ones in a `react`, and after them in a `supply` block.
    // Cost: O(l + c) plus the phasers.
    fn end_stream_consumer(
        &mut self,
        idx: usize,
        supplier_id: u64,
        value: &Value,
        of_react: bool,
    ) -> Result<(), RuntimeError> {
        let consumer = &mut self.async_state.supply_stream_consumers[idx];
        consumer.ended = true;
        let lasts = std::mem::take(&mut consumer.last_callbacks);
        if !of_react {
            self.run_supply_close_callbacks(supplier_id)?;
        }
        for phaser in lasts {
            self.call_react_callback(&phaser, vec![value.clone()])?;
        }
        if of_react {
            self.run_supply_close_callbacks(supplier_id)?;
        }
        Ok(())
    }
}

impl Interpreter {
    /// The `whenever` body that reads a source ran in the topmost frame, while
    /// that source was emitting: drop the frame. The `whenever`s it registered
    /// belong to the react or block the body is written in, not to the source,
    /// whose end must not end them: the drive loop adopts them.
    // Cost: O(m), m = values in the frame.
    fn hand_registrations_to_loop(&mut self) {
        let frame = self.async_state.supply_emit_buffer.pop().unwrap_or_default();
        // A value here was emitted on another supply's emitter, which has
        // delivered it.
        for marker in frame.values {
            if !Self::is_whenever_subscription_marker(&marker) {
                continue;
            }
            if let ValueView::Array(items, ..) = marker.view()
                && let (Some(source), Some(ValueView::Int(id))) = (items.first(), items.get(4).map(Value::view))
            {
                super::react_setup::hold_pending_subscription(
                    source,
                    id as u64,
                    self.async_state.current_react_waker.as_ref(),
                );
            }
            self.async_state.pending_react_subscriptions.push(marker);
        }
    }

    /// Run the body of a cold `supply { }` source now, keeping the result for
    /// `build_react_subscriptions` (see `PreRunOnDemand` in `async_state`). A source backed by
    /// a channel or a supplier is live already and is left alone.
    // Cost: O(b), b = the cost of running the supply body once.
    fn prerun_cold_supply_source(
        &mut self,
        source: &Value,
        whenever_id: u64,
        callback: &Value,
        last_callbacks: &[Value],
    ) {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = source.view()
        else {
            return;
        };
        if class_name != crate::sym!("Supply") {
            return;
        }
        let attrs = attributes.as_map();
        let Some(on_demand_cb) = attrs.get("on_demand_callback").cloned() else {
            return;
        };
        if ["supplier_id", "channel", "supply_id", "parent_supply_id"]
            .iter()
            .any(|k| attrs.contains_key(*k))
        {
            return;
        }
        // Stages over a stream the drive loop reads itself are not a body to
        // run: running it would tap the stream ahead of the loop (#21808).
        if Self::wrap_proc_derived_stages(&attrs, Value::NIL, Vec::new()).is_some() {
            return;
        }
        let emitter_supplier_id = crate::runtime::native_methods::next_supplier_id();
        let done_promise = crate::value::SharedPromise::new();
        crate::runtime::native_methods::supplier_register_promise(
            emitter_supplier_id,
            done_promise.clone(),
        );
        // The body's plain emits stream to the `whenever` callback as they
        // happen, so a synchronously infinite body ends when it signals `done`.
        let emitters_base = self.async_state.active_supply_emitters.len();
        self.async_state
            .supply_stream_consumers
            .push(StreamConsumer {
                supplier_id: emitter_supplier_id,
                consumer_cb: callback.clone(),
                last_callbacks: last_callbacks.to_vec(),
                done: false,
                ended: false,
                died: false,
                emitters_base,
            });
        let stream_idx = self.async_state.supply_stream_consumers.len() - 1;
        let setup = crate::runtime::native_methods::TapSetupHold::new(emitter_supplier_id);
        let (result, emitted, body_ran_done) =
            self.run_on_demand_body(on_demand_cb, Some(emitter_supplier_id));
        self.async_state.prerun_on_demand.insert(
            whenever_id,
            super::async_state::PreRunOnDemand {
                emitter_supplier_id,
                stream_idx,
                done_promise,
                result,
                emitted,
                body_ran_done,
                setup,
            },
        );
    }


    /// Run a `whenever` scope: subscribe `callback` (the body) with its
    /// `LAST` and `QUIT` phaser callbacks to `supply_val`.
    ///
    /// The callbacks are closures built at the `whenever` site
    /// (`exec_whenever_scope_op`); their captures already hold the lexicals
    /// the enclosing block owns. Here they are stamped with the compunit and
    /// the `supply` block they belong to, then registered.
    pub(crate) fn run_whenever_with_value(
        &mut self,
        supply_val: Value,
        yields_value: bool,
        callback: Value,
        last_callbacks: Vec<Value>,
        quit_callbacks: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let whenever_id = crate::runtime::native_methods::next_whenever_id();
        let stamp_tap = |tap: Value| stamp_whenever_tap(tap, whenever_id);
        let result_tap = |tap: Value| {
            if yields_value {
                stamp_tap(tap)
            } else {
                Value::NIL
            }
        };
        // `whenever` coerces an object source through `.Supply`. Special live
        // sources need their runtime-native conversion so their returned Supply
        // retains the producer linkage; every other instance, including a user
        // object with its own `Supply` method, goes through ordinary dispatch.
        // Keeping the conversion here means the subscription builder below only
        // has to handle the actual source kinds (Supply, Promise, and Channel).
        let supply_val = match supply_val.view() {
            // The type object of a source has nothing to tap.
            ValueView::Package(name) if crate::value::supply_class::is_supply_class(name) => {
                return Err(RuntimeError::attributes_of_type_object(name.as_str()));
            }
            ValueView::Package(name)
                if crate::runtime::types::strip_type_smiley(name.as_str()).0 == "Channel" =>
            {
                return Err(RuntimeError::new(format!(
                    "Invocant of method 'list' must be an object instance of type 'Channel',\n\
                     not a type object of type '{name}'. Did you forget a '.new'?"
                )));
            }
            ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("Supplier")
                    || class_name == crate::sym!("Supplier::Preserving")
                    || class_name == crate::sym!("Proc::Async") =>
            {
                self.try_compiled_method_or_interpret(supply_val, "Supply", vec![])?
            }
            ValueView::Instance { class_name, .. }
                if class_name != crate::sym!("Supply") && class_name != crate::sym!("IO::Socket::Async::Listener") =>
            {
                self.try_compiled_method_or_interpret(supply_val, "Supply", vec![])?
            }
            // A plain value or list (`whenever 1`, `whenever @a`) is a
            // source through `.Supply` too: one emit per element (#22991).
            ValueView::Promise(_) | ValueView::Channel(_) | ValueView::Instance { .. } => {
                supply_val
            }
            _ => self.try_compiled_method_or_interpret(supply_val, "Supply", vec![])?,
        };
        // `whenever $promise.Supply` is `whenever $promise`.
        let supply_val = Self::promise_supply_source(&supply_val).unwrap_or(supply_val);

        // A `Proc::Async` merge is a live stream, not a replayable output
        // buffer.  Registering `whenever` after `.start` loses a race with the
        // child, so match Rakudo's TapBeforeSpawn diagnosis at registration
        // time.  This path bypasses Supply.tap while setting up `react`.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = supply_val.view()
            && crate::value::supply_class::is_supply_class(class_name)
            && crate::runtime::native_methods::proc_async_merged_supply_started(
                &attributes.as_map(),
            )
        {
            return Err(crate::runtime::native_proc_async::proc_async_error(
                "X::Proc::Async::TapBeforeSpawn",
                &[("handle", Value::str_from("merge"))],
            ));
        }

        // A bare Channel source inside a `supply` block is coerced through
        // `.Supply`, as `whenever` does for any object: only a `react` frame's
        // drive loop understands a Channel directly.
        let in_react_frame = self
            .async_state
            .supply_emit_buffer
            .last()
            .is_some_and(|f| f.is_react);
        let supply_val = if matches!(supply_val.view(), ValueView::Channel(_))
            && !in_react_frame
            && self.async_state.react_active == 0
        {
            self.try_compiled_method_or_interpret(supply_val, "Supply", vec![])?
        } else {
            supply_val
        };

        // The `supply` block this `whenever` is written in — its body is what is
        // running right now, so this is unambiguous. Stamped onto every callback
        // below so dispatch can re-establish it as the innermost active emitter
        // (see `WHENEVER_EMITTER_ENV_KEY`).
        let own_emitter = self.async_state.active_supply_emitters.last().cloned();
        // The compunit these bodies are WRITTEN in. They are built here from
        // AST, so they carry no source file of their own, and they are
        // dispatched later from whatever scope emits -- see
        // `Interpreter::sub_with_source_file`.
        let decl_file = self.executing_source_file();
        let stamp = |cb: Value| {
            let cb = crate::runtime::native_supply_methods::sub_with_source_file(cb, decl_file.as_deref());
            match own_emitter {
                Some(ref e) => {
                    crate::runtime::native_supply_methods::sub_with_env_key(&cb, Self::WHENEVER_EMITTER_ENV_KEY, e.clone())
                }
                None => cb,
            }
        };
        let callback = stamp(callback);
        let last_callbacks: Vec<Value> = last_callbacks.into_iter().map(stamp).collect();
        let quit_callbacks: Vec<Value> = quit_callbacks.into_iter().map(stamp).collect();

        // Check if we're in a react block (supply_emit_buffer has an entry), or
        // inside a running react drive loop -- a `whenever` nested in another
        // `whenever`'s body registers while the loop is already driving, after
        // the body's own registration frame was popped.
        //
        // A capture frame is the exception: a `whenever` written in a
        // `whenever` body that is being replayed over a cold source taps its
        // source here and now, and its body runs when the block's sources are
        // all open (`supply_setup_queue`). Registering it would leave its marker among the
        // captured values, where the tap took it for an emitted value (#12985).
        //
        // So is the frame of a source that is emitting to the body: this
        // `whenever` is of the block the body is written in.
        let own_block = own_emitter
            .as_ref()
            .and_then(crate::runtime::supply_promise::emitter_supplier_id_of);
        let in_capture = self.async_state.supply_emit_buffer.last().is_some_and(|f| {
            f.capture_only || (f.owner.is_some() && own_block.is_some() && f.owner != own_block)
        });
        if !in_capture
            && (!self.async_state.supply_emit_buffer.is_empty()
                || self.async_state.react_active > 0)
        {
            if let ValueView::Instance { class_name, .. } = supply_val.view()
                && class_name == crate::sym!("IO::Socket::Async::Listener")
            {
                self.async_state.listening_whenever = true;
                let tap =
                    self.call_method_with_values(supply_val.clone(), "act", vec![callback]);
                self.async_state.listening_whenever = false;
                let tap = tap?;
                // Listener taps already carry their close identity
                // (`listener-id`), so preserve the object `.act` returned.
                return Ok(result_tap(tap));
            }
            // Proc::Async's legacy direct-tap path dispatches the callback
            // without entering the react drive loop. Mark this non-listener
            // callback so `Tap.close` can suppress it too. Do this only after
            // the listener return above: sub_with_env_key shares closure state,
            // and listener `.act` needs its original lexical `self`.
            let callback_with_id = crate::runtime::native_supply_methods::sub_with_env_key(
                &callback,
                "__mutsu_whenever_id",
                Value::int(whenever_id as i64),
            );
            // A `react` subscribes to a live per-tap recipe (ADR-18443) by
            // instantiating it for this `whenever`, the moment it runs; the
            // stages run where the source emits, the body on the react
            // thread, and the react's end closes the instance.
            let supply_val = match supply_val.view() {
                ValueView::Instance { .. }
                    if Self::is_live_recipe_for_react(&supply_val)
                        && self
                            .async_state
                            .supply_emit_buffer
                            .last()
                            .is_some_and(|f| {
                                f.is_react
                                    || crate::runtime::supply_live_recipe::recipe_reads_channel(&supply_val)
                            }) =>
                {
                    self.instantiate_live_recipe(&supply_val, true)?
                }
                _ => supply_val,
            };
            // In react mode: register the subscription for the event loop
            let sub = Value::array(vec![
                supply_val.clone(),
                callback_with_id.clone(),
                Value::array(last_callbacks.clone()),
                Value::array(quit_callbacks),
                Value::int(whenever_id as i64),
            ]);
            // Rakudo taps a `whenever`'s source the moment the `whenever` runs,
            // so a cold `supply { }` body starts before the react body goes on
            // (`IO::Socket::Async::SSL.listen` binds its listener here). Run it
            // now; the drive loop adopts the result (#15958).
            if self
                .async_state
                .supply_emit_buffer
                .last()
                .is_some_and(|f| f.is_react)
            {
                self.prerun_cold_supply_source(&supply_val, whenever_id, &callback_with_id, &last_callbacks);
            }
            // A supply block being tapped opens this `whenever`'s source only
            // after its body returns; collect what a live source emits until
            // then, as rakudo has subscribed already (#18524).
            if let Some(frame) = self.async_state.supply_emit_buffer.last()
                && !frame.is_react
                && !frame.capture_only
                && frame.owner.is_some()
                && let ValueView::Instance { attributes, .. } = supply_val.view()
                && !attributes.as_map().contains_key(crate::sym!("preserving"))
                && let Some(ValueView::Int(sid)) =
                    attributes.as_map().get(crate::sym!("supplier_id")).map(Value::view)
                && sid > 0
            {
                super::supply_whenever_prebuffer::start(whenever_id, sid as u64);
            }
            if let Some(last) = self.async_state.supply_emit_buffer.last_mut() {
                // A react body tapping a live supplier: its producers now wait
                // for this react to handle what they emit (#11268).
                if last.is_react
                    && let ValueView::Instance { attributes, .. } = supply_val.view()
                    && let Some(ValueView::Int(sid)) =
                        attributes.as_map().get(crate::sym!("supplier_id")).map(Value::view)
                    && sid > 0
                {
                    let preserving = attributes.as_map().contains_key(crate::sym!("preserving"));
                    super::react_setup::ReactSetup::hold(
                        &mut last.react_setup,
                        sid as u64,
                        whenever_id,
                        preserving,
                    );
                }
                last.push(sub);
            } else {
                // No registration frame: this `whenever` ran inside a
                // `whenever` body, so hand it to the drive loop, which adopts
                // it on its next round. Pin emissions until adoption.
                super::react_setup::hold_pending_subscription(
                    &supply_val,
                    whenever_id,
                    self.async_state.current_react_waker.as_ref(),
                );
                self.async_state.pending_react_subscriptions.push(sub);
            }

            // Also register taps on the supply for non-react backward compat
            if let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = supply_val.view()
                && crate::value::supply_class::is_supply_class(class_name)
            {
                let whenever_tap = |callback| crate::runtime::native_methods::SupplyTap {
                    of_whenever: true,
                    ..crate::runtime::native_methods::SupplyTap::new(callback)
                };
                if let Some(ValueView::Int(sid)) =
                    attributes.as_map().get(crate::sym!("supply_id")).map(Value::view)
                {
                    crate::runtime::native_methods::note_whenever_source_registered(sid as u64);
                    crate::runtime::native_methods::register_supply_tap(
                        sid as u64,
                        whenever_tap(callback_with_id.clone()),
                    );
                }
                // Also register on parent for lines supplies
                if let Some(ValueView::Int(pid)) =
                    attributes.as_map().get(crate::sym!("parent_supply_id")).map(Value::view)
                {
                    crate::runtime::native_methods::register_supply_tap(
                        pid as u64,
                        whenever_tap(callback_with_id),
                    );
                }
            }

            return Ok(result_tap(new_whenever_tap_in(whenever_id, own_block)));
        }

        // Not in react mode: original behavior.
        //
        //
        // When this whenever is registered at dispatch time from INSIDE another
        // whenever's body (the enclosing supply block's tap already sized its
        // done group from the static subscriptions), join that group: increment
        // it now and arrange a decrement when this nested source completes.
        // Without this the enclosing supply looked finished as soon as its
        // static sources were done and fired `done` while the nested pipeline
        // was still live (Cro::Connector.establish).
        // The enclosing block records the subscription as its child, so
        // closing (or completing) the block closes it too (#12864).
        let parent_emitter_id = own_emitter.as_ref().and_then(crate::runtime::supply_promise::emitter_supplier_id_of);
        let group_id = match parent_emitter_id {
            Some(emitter_id) => crate::runtime::native_methods::block_done_group(emitter_id),
            None => self
                .env
                .get(Self::WHENEVER_DONE_GROUP_ENV_KEY)
                .and_then(|v| v.as_int())
                .map(|gid| gid as u64),
        };
        let group_marker = group_id
            .filter(|gid| crate::runtime::native_methods::whenever_done_group_increment(*gid))
            .map(crate::runtime::native_supply_methods::make_whenever_done_group_marker);
        if let ValueView::Instance { class_name, .. } = supply_val.view()
            && crate::value::supply_class::is_supply_class(class_name)
        {
            let last_cbs = last_callbacks.first().cloned().into_iter().collect();
            let mut markers: Vec<Value> = group_marker.iter().cloned().collect();
            markers.extend(
                parent_emitter_id
                    .map(|sid| crate::runtime::native_methods::state_supply_child_taps::make_supply_child_tap_done_marker(sid, whenever_id)),
            );
            let (callback, end_marker) =
                super::whenever_end::stamp_whenever_end(&callback, whenever_id, last_cbs, markers);
            use super::supply_setup_queue::{SetupEventKind, queued_while_opening};
            let queued = |kind, callback| queued_while_opening(parent_emitter_id, kind, callback);
            let mut tap_args = vec![
                queued(SetupEventKind::Emit, callback),
                Value::pair("done".to_string(), queued(SetupEventKind::Done, end_marker.clone())),
            ];
            // A quit no phaser handles is the enclosing block's.
            let quit_cb = match parent_emitter_id {
                Some(sid) => queued(
                    SetupEventKind::Quit,
                    Self::build_supply_quit_forwarder(sid, quit_callbacks, end_marker.clone()),
                ),
                None => quit_callbacks.first().cloned().unwrap_or(Value::NIL),
            };
            tap_args.push(Value::pair("quit".to_string(), quit_cb));
            let updated = self.call_method_with_values(supply_val.clone(), "tap", tap_args)?;
            if let Some(sid) = parent_emitter_id {
                crate::runtime::native_methods::register_whenever_tap(sid, whenever_id, &updated);
                crate::runtime::native_methods::register_supply_child_tap(
                    sid,
                    whenever_id,
                    updated.clone(),
                );
            }
            return Ok(result_tap(updated));
        } else if let ValueView::Instance { class_name, .. } = supply_val.view()
            && class_name == crate::sym!("IO::Socket::Async::Listener")
        {
            let tap = self.call_method_with_values(supply_val.clone(), "act", vec![callback])?;
            if let Some(sid) = parent_emitter_id {
                crate::runtime::native_methods::register_supply_child_tap(
                    sid,
                    whenever_id,
                    tap.clone(),
                );
            }
            return Ok(result_tap(tap));
        } else if let ValueView::Promise(shared) = supply_val.view() {
            // A promise source is a one-shot supply: run the body once with the
            // kept result, then the LAST phasers; a broken promise runs the QUIT
            // phasers instead. This arm is what a `whenever <Promise>` nested
            // *inside another whenever's body* lands on — by then the supply
            // block's own run is over, so there is no emit buffer to register a
            // subscription marker into and the sibling `Supply` arm above is the
            // model to match. Without it the nested subscription was silently
            // dropped (`t/supply-nested-whenever-promise.t`).
            //
            // The body runs on whichever thread resolves the promise, so it
            // drives a thread clone — the same pair `promise_chain_method` uses
            // for `.then`. Its `emit` reaches the enclosing supply block through
            // the emitter it closed over, exactly as it does when called as a
            // supplier tap.
            let mut thread_interp = self.fork_for_callback();
            let last_cb = last_callbacks.first().cloned();
            let marker = group_marker;
            // ADR-0031 Decision A #3: run the body through `call_supply_tap`
            // (not the raw `call_sub_value`) so a `die` in this nested
            // `whenever <Promise>` body converts to `$emitter.quit($reason)`
            // exactly like every other whenever-source shape — `callback` is
            // already stamped with `own_emitter` above. When the conversion
            // fires, the enclosing supply is now terminated, so this
            // whenever's own LAST phaser must NOT also run — check that
            // explicitly rather than trusting `ran.is_ok()`, since a
            // converted die returns `Ok` too (the conversion absorbs it).
            let emitter_supplier_id = parent_emitter_id;
            // The enclosing supply block's emitter id is also its serialize
            // group, so handing it to `on_resolve` makes the thread that
            // resolves the promise reserve this body's place in the block
            // before the pooled worker that will run it is even woken. That is
            // what keeps N nested `whenever <Promise>` bodies -- one created
            // per value by an outer `whenever`, each on its own promise -- in
            // the order their promises were kept, instead of in whichever
            // order N pooled workers happened to wake up in (#7811). A promise
            // already kept by the time this runs reserves its place right
            // here, on this thread, so it queues behind the bodies created
            // before it instead of running inline ahead of them (#7831).
            self.subscribe_to_promise(
                &shared,
                Box::new(move |status, result, _output, _stderr| {
                    if status == "Kept" {
                        let ran = thread_interp.call_supply_tap(callback, vec![result]);
                        let quit_fired = emitter_supplier_id
                            .map(|sid| {
                                crate::runtime::native_methods::supplier_status(sid)
                                    .2
                                    .is_some()
                            })
                            .unwrap_or(false);
                        if ran.is_ok()
                            && !quit_fired
                            && !emitter_supplier_id.is_some_and(crate::runtime::whenever_end::block_is_over)
                            && let Some(last_cb) = last_cb
                        {
                            let _ = thread_interp.call_sub_value(last_cb, Vec::new());
                        }
                    } else if let Some(sid) = emitter_supplier_id {
                        // A quit no phaser handles is the enclosing block's;
                        // a handled one leaves the done group below.
                        let forwarder = Self::build_supply_quit_forwarder(sid, quit_callbacks, Value::NIL);
                        let _ = thread_interp.call_sub_value(forwarder, vec![result]);
                    } else if let Some(quit_cb) = quit_callbacks.into_iter().next() {
                        let _ = thread_interp.call_sub_value(quit_cb, vec![result]);
                    }
                    // One-shot source complete: leave the enclosing done group,
                    // which completes nothing once the block is closed.
                    if let Some(marker) = marker
                        && !emitter_supplier_id
                            .is_some_and(crate::runtime::native_methods::supplier_block_is_closed)
                    {
                        let _ = thread_interp.invoke_done_callback(marker);
                    }
                }),
                emitter_supplier_id,
            )?;
        } else if let Some(marker) = group_marker {
            // No subscription was registered for this source kind; undo the
            // group join so the enclosing supply's done is not held hostage.
            self.invoke_done_callback(marker)?;
        }
        Ok(result_tap(new_whenever_tap(whenever_id)))
    }


}

pub(crate) fn value_array_items(value: &Value) -> Option<Vec<Value>> {
    if let ValueView::Array(items, ..) = value.view() {
        Some(items.to_vec())
    } else {
        None
    }
}

// Cost: O(1).
fn new_whenever_tap(whenever_id: u64) -> Value {
    new_whenever_tap_in(whenever_id, None)
}

/// The Tap of a `whenever` of the supply block whose emitter is `emitter_id`:
/// closing it closes the source that block opened for it.
// Cost: O(1).
fn new_whenever_tap_in(whenever_id: u64, emitter_id: Option<u64>) -> Value {
    let mut attributes = HashMap::new();
    attributes.insert("whenever_id".to_string(), Value::int(whenever_id as i64));
    if let Some(emitter_id) = emitter_id {
        attributes.insert("whenever_emitter_id".to_string(), Value::int(emitter_id as i64));
    }
    Value::make_instance(crate::sym!("Tap"), attributes)
}

fn stamp_whenever_tap(tap: Value, whenever_id: u64) -> Value {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = tap.view()
    else {
        return new_whenever_tap(whenever_id);
    };
    let mut attributes = attributes.as_map().clone();
    attributes.insert("whenever_id".to_string(), Value::int(whenever_id as i64));
    Value::make_instance(class_name, attributes)
}

impl crate::runtime::async_state::AsyncState {
    /// Enter react mode: whenever blocks will register subscriptions
    /// instead of executing immediately.
    pub(crate) fn enter_react(&mut self) {
        self.supply_emit_buffer.push(EmitFrame::react()); // Use supply_emit_buffer as react subscription storage marker
    }
}
