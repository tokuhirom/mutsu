//! react/supply replay + inner-supply drive helpers,
//! split from `vm_react_loop` (§7-8 file split).
use super::*;
use crate::runtime::native_methods::next_supplier_id;
use crate::runtime::react_whenever::{ReactSubscription, StreamConsumer};
use crate::value::AttrMap;

impl Interpreter {
    pub(crate) fn extract_supply_on_close_callbacks(attributes: &AttrMap) -> Vec<Value> {
        if let Some(ValueView::Array(callbacks, ..)) =
            attributes.get("on_close_callbacks").map(Value::view)
        {
            callbacks.to_vec()
        } else {
            Vec::new()
        }
    }

    /// Run the close callbacks that have not run yet.
    // Cost: O(s + c) plus the callbacks, s = subscriptions, c = callbacks.
    pub(super) fn run_react_close_callbacks(&mut self, react_subs: &mut [ReactSubscription]) {
        for sub in react_subs {
            for callback in std::mem::take(&mut sub.close_callbacks) {
                let _ = self.call_react_callback(&callback, Vec::new());
            }
        }
    }

    /// Resolve the supply_id to use for channel lookup.
    /// For a "lines" supply, use the parent_supply_id.
    pub(super) fn resolve_supply_channel_id(&self, attributes: &AttrMap) -> Option<u64> {
        // If this is a "lines" supply, use the parent's supply_id
        if let Some(ValueView::Int(parent_id)) = attributes.get("parent_supply_id").map(Value::view)
        {
            return Some(parent_id as u64);
        }
        // Otherwise use this supply's own supply_id
        if let Some(ValueView::Int(id)) = attributes.get("supply_id").map(Value::view) {
            return Some(id as u64);
        }
        None
    }

    /// Wire a nested `supply { ... }` source — a transform *stage* — into the
    /// react subscription list, so a multi-stage pipeline streams.
    ///
    /// `sub_val` is a `whenever` registration `[Supply, callback, last?, quit?]`
    /// whose source is itself an on-demand supply. The stage gets its own
    /// emitter id and `StreamConsumer`, so an `emit` in its body reaches the
    /// `whenever` body that consumes it, and the `whenever` registrations its
    /// body produced become ReactSubscriptions in turn — recursing when one of
    /// *those* is another `supply { }` stage.
    ///
    /// Returns `None` when `sub_val` is not an on-demand registration (the
    /// caller falls back to `replay_inner_static_subscription`), or
    /// `Some(early_done)` once the stage is wired up.
    pub(crate) fn register_nested_on_demand_source(
        &mut self,
        sub_val: &Value,
        react_subs: &mut Vec<ReactSubscription>,
        depth: usize,
    ) -> Result<Option<bool>, RuntimeError> {
        // Same runaway-nesting guard as `drive_inner_supply_to_consumer`: a
        // transform sub reused twice in one pipeline shares an emitter binding.
        if depth > 32 {
            return Ok(None);
        }
        let ValueView::Array(items, ..) = sub_val.view() else {
            return Ok(None);
        };
        if items.len() < 2 {
            return Ok(None);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = items[0].view()
        else {
            return Ok(None);
        };
        if class_name != crate::sym!("Supply") {
            return Ok(None);
        }
        let attrs = attributes.as_map();
        // A source with a live channel or supplier is already handled by
        // `value_to_react_subscription`; only a pure `supply { }` body lands here.
        let Some(on_demand_cb) = attrs.get("on_demand_callback").cloned() else {
            return Ok(None);
        };
        let callback = items[1].clone();
        let mut last_callbacks = items
            .get(2)
            .and_then(crate::runtime::react_whenever::value_array_items)
            .unwrap_or_default();

        let emitter_supplier_id = next_supplier_id();
        let done_promise = crate::value::SharedPromise::new();
        crate::runtime::native_methods::supplier_register_promise(
            emitter_supplier_id,
            done_promise.clone(),
        );
        self.async_state
            .supply_stream_consumers
            .push(StreamConsumer {
                supplier_id: emitter_supplier_id,
                consumer_cb: callback.clone(),
                done: false,
            });
        let stream_idx = self.async_state.supply_stream_consumers.len() - 1;
        let setup = crate::runtime::native_methods::TapSetupHold::new(emitter_supplier_id);
        let (res, emitted, _) = loan_env!(
            self,
            run_on_demand_body(on_demand_cb.clone(), Some(emitter_supplier_id))
        );
        // Same rewrite as the top-level on-demand handling in
        // `vm_react_loop.rs`'s `build_react_subscriptions`: a nested `whenever
        // <Promise>` marker is not a `Supply`, so it must become a
        // supplier-backed stand-in before the marker walk below (which
        // recognizes only `Supply`-sourced registrations) can see it.
        let emitted = self.normalize_promise_whenever_markers(emitted);
        let streamed_done = self
            .async_state
            .supply_stream_consumers
            .get(stream_idx)
            .map(|c| c.done)
            .unwrap_or(false);
        if let Err(mut e) = res
            && !e.is_react_done()
        {
            self.async_state
                .supply_stream_consumers
                .truncate(stream_idx);
            // This nested stage's body failed: hand it to the subscribing
            // `whenever`'s QUIT phasers before dying the react (issue #8185),
            // the same way the top-level on-demand branch in `vm_react_loop.rs`
            // does.
            let quit_cbs = items
                .get(3)
                .and_then(crate::runtime::react_whenever::value_array_items)
                .unwrap_or_default();
            if self.deliver_supply_body_quit(&quit_cbs, &mut e)? {
                return Ok(Some(false));
            }
            // Unhandled, it quits the stage that subscribed to this one; the
            // top-level caller dies the react with it.
            return Err(e);
        }
        if streamed_done {
            self.async_state
                .supply_stream_consumers
                .truncate(stream_idx);
            return Ok(Some(true));
        }
        // The StreamConsumer stays registered for the life of the react (the
        // outer loop truncates it), so values arriving later on this stage's own
        // upstream still flow through it.
        let react_subs_before = react_subs.len();
        let pending_before = self.async_state.pending_react_subscriptions.len();
        for v in emitted {
            if crate::runtime::Interpreter::is_supply_subscription_registration(&v) {
                if let Some(mut rsub) = self.value_to_react_subscription(&v) {
                    rsub.on_demand_done = Some(done_promise.clone());
                    // This is the live subscription that carries this
                    // stage's own upstream: its normal completion (not just
                    // a die) IS this stage's own completion. Tag it so
                    // `SinkEvent::Done`'s `supplier_done(sid)` call resolves
                    // `done_promise`, letting the shadow subscription pushed
                    // below (which alone polls `on_demand_done`) fire this
                    // stage's LAST callbacks. Without this, `done_promise`
                    // never resolved and a `whenever <derived-supply> { ...;
                    // LAST {...} }` LAST phaser never fired (see
                    // todo/deep/last-phaser-loses-outer-var-mutations-when-whenever-source-is-a-nested-supply.md).
                    rsub.emitter_supplier_id = Some(emitter_supplier_id);
                    react_subs.push(rsub);
                } else {
                    // An inner stage's or a static inner `whenever`'s die that
                    // nothing there handled is this stage's quit, as its
                    // body's own die above is.
                    let outcome =
                        match self.register_nested_on_demand_source(&v, react_subs, depth + 1) {
                            Ok(Some(early)) => {
                                if let Some(sub) =
                                    react_subs[react_subs_before..].last_mut().filter(|s| {
                                        s.setup.is_some() && s.emitter_supplier_id.is_none()
                                    })
                                {
                                    sub.on_demand_done = Some(done_promise.clone());
                                    sub.emitter_supplier_id = Some(emitter_supplier_id);
                                }
                                Ok(early)
                            }
                            Ok(None) => self.replay_static_whenever_of_body(&v)?,
                            Err(e) if e.is_react_done() || e.is_return() => return Err(e),
                            Err(e) => Err(e),
                        };
                    match outcome {
                        Ok(true) => return Ok(Some(true)),
                        Ok(false) => {}
                        Err(mut quit) => {
                            react_subs.truncate(react_subs_before);
                            self.async_state
                                .supply_stream_consumers
                                .truncate(stream_idx);
                            let quit_cbs = items
                                .get(3)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            if self.deliver_supply_body_quit(&quit_cbs, &mut quit)? {
                                return Ok(Some(false));
                            }
                            return Err(quit);
                        }
                    }
                }
            } else {
                match self.call_react_callback(&callback.clone(), vec![v]) {
                    Err(e) if e.is_react_done() => return Ok(Some(true)),
                    other => {
                        other?;
                    }
                }
            }
        }
        // No live subscription was registered above (every emitted item was
        // either a plain value or fully replayed inline): this stage's body
        // already ran to completion synchronously, with nothing async left
        // to wait on. Resolve `done_promise` now, or a shadow subscription
        // pushed below (for a purely-synchronous nested source such as a
        // `supply { emit ...; emit ...; }` with no `whenever` of its own —
        // `t/supply-promise-ondemand-whenever.t`) would wait on it forever,
        // since nothing else would ever call `supplier_done` on this stage's
        // emitter.
        let close_cbs = Self::extract_supply_on_close_callbacks(&attrs);
        if react_subs.len() == react_subs_before {
            if let Some(sub) = Self::async_emitter_subscription(
                &on_demand_cb,
                emitter_supplier_id,
                setup,
                &callback,
            ) {
                react_subs.push(ReactSubscription {
                    close_callbacks: close_cbs,
                    last_callbacks,
                    quit_callbacks: items
                        .get(3)
                        .and_then(crate::runtime::react_whenever::value_array_items)
                        .unwrap_or_default(),
                    ..sub
                });
                return Ok(Some(false));
            }
            crate::runtime::native_methods::supplier_done(emitter_supplier_id);
            // The source is over, and with it this `whenever`: a LAST phaser
            // that dies quits the block it is in, so it runs while that block
            // can still hear of it.
            if self.async_state.pending_react_subscriptions.len() == pending_before {
                for phaser in std::mem::take(&mut last_callbacks) {
                    match self.call_react_callback(&phaser, Vec::new()) {
                        Err(e) if e.is_react_done() => return Ok(Some(true)),
                        other => {
                            other?;
                        }
                    }
                }
            }
        }
        if !close_cbs.is_empty() || !last_callbacks.is_empty() {
            react_subs.push(ReactSubscription {
                close_callbacks: close_cbs,
                last_callbacks,
                on_demand_done: Some(done_promise),
                ..ReactSubscription::new(callback)
            });
        }
        Ok(Some(false))
    }

    /// The subscription to an on-demand producer that goes on emitting from
    /// another thread after its body has returned (`-> $s { start { $s.emit(1);
    /// $s.done } }`). `None` when the body's end was the supply's end: a
    /// `supply { }` block, or a producer that ended it itself. What the
    /// producer emitted since the body started is replayed from `setup`'s hold.
    // Cost: O(1).
    pub(super) fn async_emitter_subscription(
        producer: &Value,
        emitter_supplier_id: u64,
        setup: crate::runtime::native_methods::TapSetupHold,
        callback: &Value,
    ) -> Option<ReactSubscription> {
        (!Self::is_supply_block_producer(producer)
            && crate::runtime::native_methods::supplier_awaits_delivery(emitter_supplier_id))
        .then(|| ReactSubscription {
            supplier_id: Some(emitter_supplier_id),
            setup: Some(setup),
            ..ReactSubscription::new(callback.clone())
        })
    }

    /// Replay static supply values (non-streaming supplies)
    /// Replay a static supply's values through a `whenever` callback, honouring
    /// the loop-control signals the body may raise: `done` ends the react
    /// (returns `Ok(true)`), `next` skips to the next value, `last` stops the
    /// whenever early. This whenever's LAST phasers are fired here — with the
    /// triggering value as topic when stopped via `last`, otherwise with no
    /// topic on natural completion. Returns `Ok(true)` iff `done` was signalled.
    /// Replay an inner `whenever` subscription registration
    /// `[Supply, callback, last?, quit?]` whose source has no live channel or
    /// supplier id (so `value_to_react_subscription` returned None) — a finite
    /// `Supply.from-list` source, or a chained `supply { ... }` transform.
    /// Returns `Some(true)` if a body signalled react `done`, `Some(false)` after
    /// a normal replay, or `None` if `v` is not such a Supply registration.
    /// [`Self::replay_inner_static_subscription`] for a registration a
    /// `supply { ... }` body made: a die in the replayed `whenever` body (or
    /// its source) is that supply's quit, so it comes back as the inner
    /// `Err` for the caller to hand to the subscribing `whenever`'s `QUIT`
    /// phasers, as the body's own die is. `Ok(true)` when a body signalled
    /// react `done`. A `done` or `return` signal still unwinds as the outer
    /// `Err`.
    // Cost: as `replay_inner_static_subscription`.
    pub(super) fn replay_static_whenever_of_body(
        &mut self,
        v: &Value,
    ) -> Result<Result<bool, RuntimeError>, RuntimeError> {
        match self.replay_inner_static_subscription(v) {
            Ok(done) => Ok(Ok(done == Some(true))),
            Err(e) if e.is_react_done() || e.is_return() => Err(e),
            Err(e) => Ok(Err(e)),
        }
    }

    pub(super) fn replay_inner_static_subscription(
        &mut self,
        v: &Value,
    ) -> Result<Option<bool>, RuntimeError> {
        let ValueView::Array(inner_items, ..) = v.view() else {
            return Ok(None);
        };
        let Some(source) = inner_items.first() else {
            return Ok(None);
        };
        let ValueView::Instance { class_name, .. } = source.view() else {
            return Ok(None);
        };
        if class_name != crate::sym!("Supply") {
            return Ok(None);
        }
        let source = source.clone();
        let inner_cb = inner_items.get(1).cloned().unwrap_or(Value::NIL);
        let inner_last = inner_items
            .get(2)
            .and_then(crate::runtime::react_whenever::value_array_items)
            .unwrap_or_default();
        self.drive_inner_supply_to_consumer(&source, &inner_cb, &inner_last)
            .map(Some)
    }

    /// Synchronously drive a finite `Supply` `source`, delivering each value to
    /// `consumer_cb`. Handles two shapes that the polling event loop cannot:
    /// a `values`-backed source (`Supply.from-list`) replayed directly, and a
    /// chained `supply { whenever <upstream> { emit ... } }` transform whose
    /// `whenever` source is itself an on-demand supply (recursed into). For the
    /// on-demand case a streaming consumer is registered so the body's `emit`s
    /// reach `consumer_cb` via `try_stream_emit`; inner registrations are driven
    /// recursively, which is what lets a multi-stage Cro pipeline pass values all
    /// the way through. Returns `true` if any body signalled react `done`.
    fn drive_inner_supply_to_consumer(
        &mut self,
        source: &Value,
        consumer_cb: &Value,
        last_callbacks: &[Value],
    ) -> Result<bool, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = source.view()
        else {
            return Ok(false);
        };
        if class_name != crate::sym!("Supply") {
            return Ok(false);
        }
        // Guard against runaway nesting. A pipeline that reuses the *same*
        // `supply { ... }` transform sub more than once shares one emitter
        // variable name (assigned per parse-site), which a deeper fix to lexical
        // emitter capture would remove; until then a same-sub-twice chain can
        // loop. Bail gracefully instead of overflowing the stack.
        if self.async_state.supply_stream_consumers.len() > 256 {
            return Err(RuntimeError::new(
                "supply pipeline nested too deeply (a transform sub reused in the \
                 same pipeline shares an emitter binding)",
            ));
        }
        let attrs = attributes.as_map();
        // A `supply { ... }` block carries both an (empty) `values` array and an
        // `on_demand_callback`; a `Supply.from-list` carries only `values`. Prefer
        // the on-demand body when present so a chained transform is driven, not
        // mistaken for an empty static source.
        let on_demand_cb = match attrs.get("on_demand_callback").cloned() {
            Some(cb) => cb,
            None => {
                if attrs.contains_key("values") {
                    return self.replay_static_supply(&attrs, consumer_cb, last_callbacks, &[]);
                }
                // A channel-backed or otherwise live source cannot be replayed here.
                return Ok(false);
            }
        };
        let sid = next_supplier_id();
        self.async_state
            .supply_stream_consumers
            .push(StreamConsumer {
                supplier_id: sid,
                consumer_cb: consumer_cb.clone(),
                done: false,
            });
        let idx = self.async_state.supply_stream_consumers.len() - 1;
        let (res, emitted, _) = loan_env!(self, run_on_demand_body(on_demand_cb, Some(sid)));
        let mut reached = self
            .async_state
            .supply_stream_consumers
            .get(idx)
            .map(|c| c.done)
            .unwrap_or(false);
        if let Err(e) = res
            && !e.is_react_done()
        {
            self.async_state.supply_stream_consumers.truncate(idx);
            return Err(self.wrap_react_died(e));
        }
        if !reached {
            for v in emitted {
                if crate::runtime::Interpreter::is_supply_subscription_registration(&v) {
                    if let ValueView::Array(inner, ..) = v.view()
                        && let Some(inner_src) = inner.first()
                        && matches!(inner_src.view(), ValueView::Instance { .. })
                    {
                        let inner_src = inner_src.clone();
                        let inner_cb = inner.get(1).cloned().unwrap_or(Value::NIL);
                        let inner_last = inner
                            .get(2)
                            .and_then(crate::runtime::react_whenever::value_array_items)
                            .unwrap_or_default();
                        if self.drive_inner_supply_to_consumer(
                            &inner_src,
                            &inner_cb,
                            &inner_last,
                        )? {
                            reached = true;
                            break;
                        }
                    }
                } else {
                    // A plain value buffered by the body (no active stream route):
                    // deliver it to the consumer directly.
                    match self.call_react_callback(&consumer_cb.clone(), vec![v]) {
                        Err(e) if e.is_react_done() => {
                            reached = true;
                            break;
                        }
                        other => {
                            other?;
                        }
                    }
                }
            }
        }
        self.async_state.supply_stream_consumers.truncate(idx);
        if !reached {
            for cb in last_callbacks {
                match self.call_react_callback(&cb.clone(), Vec::new()) {
                    Err(e) if e.is_react_done() => {
                        reached = true;
                        break;
                    }
                    other => {
                        other?;
                    }
                }
            }
        }
        Ok(reached)
    }

    /// Replay a materialized Supply's `values` into a `whenever` body, then end
    /// the subscription: its LAST phasers, or, when the supply ends in a quit
    /// (`quit_reason`: a `.map`/`.grep` stage over it died, #12986), its QUIT
    /// phasers, with the react dying of the reason when it has none.
    // Cost: O(v), v = values replayed.
    pub(super) fn replay_static_supply(
        &mut self,
        attributes: &AttrMap,
        callback: &Value,
        last_callbacks: &[Value],
        quit_callbacks: &[Value],
    ) -> Result<bool, RuntimeError> {
        // The bodies run as part of the react: a `whenever` one of them runs
        // into is queued for the drive loop, which keeps the react going until
        // that source is done too.
        self.async_state.react_active += 1;
        let result =
            self.replay_static_supply_values(attributes, callback, last_callbacks, quit_callbacks);
        self.async_state.react_active -= 1;
        // The replay is the whole life of this tap: whichever way it ended
        // (done, `done` in the body, a quit), the tap is closed now, so the
        // source's `.on-close` callbacks run (#21768). They run from the
        // react's drive loop, once the sibling `whenever`s are wired: a
        // callback that emits to one of them (FireFly's SSE stream ending on
        // its upstream's close) must reach it.
        let close_cbs = Self::extract_supply_on_close_callbacks(attributes);
        if !close_cbs.is_empty() {
            let closed = crate::value::SharedPromise::new();
            closed.keep(Value::TRUE, String::new(), String::new());
            self.async_state
                .pending_tap_closes
                .push((closed, close_cbs));
            if let Some(w) = &self.async_state.current_react_waker {
                w.notify();
            }
        }
        result
    }

    fn replay_static_supply_values(
        &mut self,
        attributes: &AttrMap,
        callback: &Value,
        last_callbacks: &[Value],
        quit_callbacks: &[Value],
    ) -> Result<bool, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let mut last_topic: Option<Value> = None;
        if let Some(ValueView::Array(values, ..)) = attributes.get("values").map(Value::view) {
            for v in values.iter() {
                match self.call_react_callback(&callback.clone(), vec![v.clone()]) {
                    Ok(_) => {}
                    Err(e) if e.is_react_done() => return Ok(true),
                    Err(e) if e.is_next() => continue,
                    Err(e) if e.is_last() => {
                        last_topic = Some(v.clone());
                        break;
                    }
                    Err(e) => return Err(e),
                }
            }
        }
        if last_topic.is_none()
            && let Some(reason) = attributes.get("quit_reason")
        {
            if quit_callbacks.is_empty() {
                return Err(RuntimeError::from_exception_value(reason.clone()));
            }
            for cb in quit_callbacks {
                match self.call_supply_quit_handler(cb.clone(), reason.clone()) {
                    Err(e) if e.is_react_done() => return Ok(true),
                    other => {
                        other?;
                    }
                }
            }
            return Ok(false);
        }
        for cb in last_callbacks {
            let args = match &last_topic {
                Some(v) => vec![v.clone()],
                None => Vec::new(),
            };
            match self.call_react_callback(&cb.clone(), args) {
                Err(e) if e.is_react_done() => return Ok(true),
                other => {
                    other?;
                }
            }
        }
        Ok(false)
    }
}

pub(super) fn extract_head_limit(attributes: &AttrMap) -> Option<usize> {
    if let Some(ValueView::Int(n)) = attributes.get("head_limit").map(Value::view) {
        Some(n as usize)
    } else {
        None
    }
}
