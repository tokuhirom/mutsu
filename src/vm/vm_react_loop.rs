//! Interpreter-side react/supply drive loop (Stage 2).
//!
//! These methods were moved from `impl Interpreter` (`runtime/subtest.rs`) onto
//! `impl Interpreter` (Stage 2 PR1) so the `whenever`-body callbacks can run **compiled
//! bytecode** instead of the tree-walking `call_sub_value`. The Interpreter owns the
//! `Interpreter` by value, so a `&mut Interpreter` method cannot construct a Interpreter
//! — the loop itself must live here.
//!
//! All `whenever`-body / `LAST` / `QUIT` / `CLOSE` callback dispatch goes through
//! [`Interpreter::call_react_callback`] (`vm_react_callback.rs`), which runs the
//! callback as an on-the-fly compiled block.
//! Loop-control signals (`done` / `next` / `last`) surface as `Err` just as the
//! old tree-walk path produced them, so the signal mapping is unchanged. Supply
//! `QUIT` handlers now dispatch natively too, via [`Interpreter::call_supply_quit_handler`]
//! (Stage 3 follow-up) — no drive-loop callback routes back through the
//! Interpreter's tree-walk `call_sub_value` anymore.
//!
//! The `await $supply` / `$supply.Promise` path reaches this loop through a thin
//! `Interpreter::drive_react_subscriptions` bridge (see `runtime/supply_promise.rs`)
//! that uses the established `mem::take` / `Interpreter::new` / `into_interpreter` dance.
//!
//! See PLAN.md Track C and the react-loop row of the Interpreter/interpreter ledger.

use super::*;
use crate::runtime::native_methods::{
    next_supplier_id, supplier_register_promise, take_supply_channel,
};
use crate::runtime::react_whenever::{ReactSubscription, StreamConsumer, SupplyDrivePolicy};
use crate::value::waker::ReactWaker;

impl Interpreter {
    /// Interpreter-native supply `QUIT` handler dispatch. Mirrors
    /// `Interpreter::call_supply_quit_handler` but runs the `QUIT` phaser body as
    /// **compiled bytecode** via [`Self::call_react_callback`] (with `reason`
    /// bound as `$_`) instead of the tree-walking `call_sub_value`. This is the
    /// last drive-loop callback that routed back through the Interpreter; with it
    /// gone the Interpreter react loop dispatches every `whenever`/`LAST`/`QUIT`/`CLOSE`
    /// callback natively. A `when`/`default`/`succeed` inside the body counts as
    /// handled; any other error propagates.
    pub(crate) fn call_supply_quit_handler(
        &mut self,
        quit_cb: Value,
        reason: Value,
    ) -> Result<(), RuntimeError> {
        let saved_when = self.topic_state.when_matched();
        loan_env!(self, topic_state.set_when_matched(false));
        match self.call_react_callback(&quit_cb, vec![reason]) {
            Ok(_) => {
                loan_env!(self, topic_state.set_when_matched(saved_when));
                Ok(())
            }
            Err(err) if err.is_succeed() => {
                loan_env!(self, topic_state.set_when_matched(saved_when));
                Ok(())
            }
            Err(err) => {
                loan_env!(self, topic_state.set_when_matched(saved_when));
                Err(err)
            }
        }
    }

    /// Deliver one value to a `whenever` subscription's callback, mapping the
    /// loop-control signals a `whenever` body may raise:
    /// - `done` (`is_react_done`) ends the whole react — returns `Ok(true)` so
    ///   the caller breaks the event loop.
    /// - `next` (`is_next`) skips the rest of the body for this value — the
    ///   callback already unwound, so just continue (`Ok(false)`).
    /// - `last` (`is_last`) stops only this `whenever`: fire its LAST phasers
    ///   (with the triggering value as topic) and mark the subscription done.
    ///   The react keeps driving any other subscriptions.
    ///
    /// Any other error propagates.
    pub(super) fn run_react_consumer(
        &mut self,
        sub: &mut ReactSubscription,
        value: Value,
    ) -> Result<bool, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        // Re-establish the supply whose `whenever` body is running. A callback
        // can call a subroutine containing a bare `emit`; that subroutine is
        // compiled independently and cannot rely on the lexical `supply`
        // rewrite. Keep this on the VM callback path rather than routing it
        // through the runtime tap path.
        let (emitter, _) = crate::runtime::Interpreter::whenever_tap_emitter(&sub.callback);
        if let Some(ref emitter) = emitter {
            self.async_state
                .active_supply_emitters
                .push(emitter.clone());
        }
        let callback_result = self.call_react_callback(&sub.callback.clone(), vec![value.clone()]);
        if emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        match callback_result {
            Ok(_) => Ok(false),
            Err(e) if e.is_react_done() => Ok(true),
            Err(e) if e.is_next() => Ok(false),
            Err(e) if e.is_last() => {
                for cb in sub.last_callbacks.clone() {
                    match self.call_react_callback(&cb, vec![value.clone()]) {
                        Err(le) if le.is_react_done() => {
                            sub.done = true;
                            return Ok(true);
                        }
                        other => {
                            other?;
                        }
                    }
                }
                sub.done = true;
                Ok(false)
            }
            // A die (or a Rust panic already converted to `X::AdHoc` at the VM
            // boundary) in a subscription that was flattened out of an
            // on-demand `supply { ... }` body is that supply's *quit*, not a
            // raw crash of this drive loop: `supplier_quit` its emitter so the
            // owning subscription's `QUIT` phasers get a chance to handle it,
            // matching `raku`. This is the body-side twin of the LAST-phaser
            // attribution in `vm_react_subscriptions.rs`'s `SinkEvent::Done`
            // arm (issue #8185); both hang off `emitter_supplier_id`.
            Err(e) => {
                let Some(sid) = sub.emitter_supplier_id else {
                    return Err(e);
                };
                let cause = e
                    .exception
                    .as_deref()
                    .cloned()
                    .unwrap_or_else(|| Value::str(e.message.to_string()));
                crate::runtime::native_methods::supplier_quit(sid, cause);
                sub.done = true;
                Ok(false)
            }
        }
    }

    /// The body of a `react` did not reach its end: drop what its `whenever`s
    /// asked for without running the event loop, closing the taps if `close`.
    // Cost: O(m) plus the callbacks, m = the body's `whenever`s.
    pub(crate) fn drop_react_subscriptions(&mut self, close: bool) -> Result<(), RuntimeError> {
        let frame = self
            .async_state
            .supply_emit_buffer
            .pop()
            .unwrap_or_default();
        if close {
            self.close_dropped_subscriptions(&frame.values)?;
        }
        Ok(())
    }

    pub(crate) fn run_react_event_loop(&mut self) -> Result<(), RuntimeError> {
        // Take the subscriptions collected during the react body
        let frame = self
            .async_state
            .supply_emit_buffer
            .pop()
            .unwrap_or_default();
        let subscriptions = frame.values;
        // Dropped on every exit: releases the producers the body's `whenever`s
        // held (see `runtime/react_setup.rs`).
        let mut setup = frame.react_setup;
        if subscriptions.is_empty() {
            return Ok(());
        }

        // Extract the subscriptions from the buffer
        // Each entry is a tuple of (receiver_key, callback) stored as Values
        // We need to reconstruct the actual receivers
        let mut react_subs: Vec<ReactSubscription> = Vec::new();
        // Lowest `supply_stream_consumers` index this react registered. The
        // consumers stay registered for the whole event loop: an inner
        // `whenever` of a `supply { }` source keeps firing after the body has
        // been run once, and its `emit` reaches the outer whenever's callback
        // only while that supply's StreamConsumer is still on the stack.
        let mut stream_base: Option<usize> = None;
        // A static source is replayed while the subscriptions are built, and a
        // `whenever` its body runs into waits for the drive loop to adopt it:
        // what such a source emits until then is held on the loop's waker.
        let waker = setup
            .as_ref()
            .map_or_else(ReactWaker::new, |setup| setup.waker());
        let prev_waker = self.async_state.current_react_waker.replace(waker.clone());
        let already_pending = self.async_state.pending_react_subscriptions.len();
        let built =
            self.build_react_subscriptions(&subscriptions, &mut react_subs, &mut stream_base);
        self.async_state.current_react_waker = prev_waker;
        if !matches!(built, Ok(false)) {
            // No drive loop will adopt what the replay registered.
            let dropped = self
                .async_state
                .pending_react_subscriptions
                .split_off(already_pending);
            crate::runtime::react_setup::release_pending_subscriptions(&dropped, &waker);
            if matches!(built, Ok(true)) {
                self.close_dropped_subscriptions(&dropped)?;
            }
        }
        if !matches!(built, Ok(false)) {
            self.run_react_close_callbacks(&mut react_subs);
            self.fire_ready_tap_closes()?;
        }
        let finished = built?;
        // Any `whenever <Promise>` nested inside a `supply { }` body was
        // rewritten into a stand-in supplier above. Arming happens inside the
        // drive loop, AFTER the stand-ins' sinks are registered on the loop's
        // waker — arming here let an already-resolved promise's arm closure
        // emit+done into the sink-less stand-in, whose `done` handler reset the
        // buffered value away before the sink replay could see it. Only the
        // already-finished path (no drive loop will run) arms here.
        if finished {
            self.arm_pending_promise_whenevers();
            if let Some(base) = stream_base {
                self.async_state.supply_stream_consumers.truncate(base);
            }
            return Ok(());
        }

        // Register the sinks on the waker the held producers wait on: the
        // registration replays what they emitted during the body into it, and
        // the drive loop's synchronous delivery then releases each producer
        // once its event is handled.
        if let Some(setup) = setup.as_mut() {
            setup.finish_body();
        }
        let regs = ReactSubscription::supplier_regs(&react_subs, 0);
        let sink_regs =
            crate::runtime::native_methods::supplier_sinks_register_batch(&regs, &waker);
        let result = self.drive_react_subscriptions_nested(
            react_subs,
            SupplyDrivePolicy::React,
            waker,
            sink_regs,
        );
        drop(setup);
        if let Some(base) = stream_base {
            self.async_state.supply_stream_consumers.truncate(base);
        }
        // The drive loop has dropped its subscriptions, so a `signal()` supply
        // that only this react tapped has lost its last tap: retire its
        // registration and hand the signal back to the disposition it
        // displaced, the way rakudo does when the last tap goes. A react loop
        // per iteration is exactly the shape `roast/S17-procasync/stress.t`
        // runs 1200 times.
        crate::runtime::signal_watcher::sweep_retired_registrations();
        result
    }

    /// Turn the `whenever` markers a react/supply body registered into
    /// [`ReactSubscription`]s. Returns `Ok(true)` when the react is already
    /// finished (a `done` fired while replaying a static source), in which case
    /// the caller must not drive the loop.
    ///
    /// Called once for the markers the body itself registered, and again from
    /// the drive loop for every marker a running `whenever` body adds — a
    /// `whenever` nested inside another `whenever`'s body is registered only
    /// when that body runs, which is long after the initial batch.
    pub(crate) fn build_react_subscriptions(
        &mut self,
        subscriptions: &[Value],
        react_subs: &mut Vec<ReactSubscription>,
        stream_base: &mut Option<usize>,
    ) -> Result<bool, RuntimeError> {
        for sub_val in subscriptions {
            if let ValueView::Array(items, ..) = sub_val.view()
                && items.len() >= 2
            {
                // A `react` subscribes to a live per-tap recipe through an
                // instance of its own (ADR-18443).
                let bridged;
                let source = match items[0].view() {
                    ValueView::Instance { attributes, .. }
                        if attributes
                            .as_map()
                            .contains_key(crate::runtime::Interpreter::LIVE_RECIPE_KEY) =>
                    {
                        bridged = self.instantiate_live_recipe(&items[0], true)?;
                        &bridged
                    }
                    _ => &items[0],
                };
                let callback = items[1].clone();
                let quit_callbacks = items
                    .get(3)
                    .and_then(crate::runtime::react_whenever::value_array_items)
                    .unwrap_or_default();
                let whenever_id = items.get(4).and_then(|value| match value.view() {
                    ValueView::Int(id) if id >= 0 => Some(id as u64),
                    _ => None,
                });

                match source.view() {
                    // Supply with a channel
                    ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } if crate::value::supply_class::is_supply_class(class_name) => {
                        // Find the supply channel
                        // A `signal()` Supply the watcher retired (its
                        // previous taps all gone) re-arms here, so a `whenever`
                        // on one held in a variable works a second time.
                        crate::runtime::builtins_system_async::rearm_signal_supply(
                            &(attributes).as_map(),
                        );
                        // `map`/`grep`/`reduce` over a `Proc::Async` stream run as
                        // stages of this subscription (see
                        // `wrap_proc_derived_stages`).
                        let mut stage_pipeline = None;
                        let mut stage_base = None;
                        if let Some((base, cb, lasts)) =
                            crate::runtime::Interpreter::wrap_proc_derived_stages(
                                &attributes.as_map(),
                                callback.clone(),
                                items
                                    .get(2)
                                    .and_then(crate::runtime::react_whenever::value_array_items)
                                    .unwrap_or_default(),
                            )
                        {
                            stage_pipeline = Some((cb, lasts));
                            stage_base = Some(base);
                        }
                        let supply_attrs =
                            stage_base.unwrap_or_else(|| (*attributes.as_map()).clone());
                        let supply_id = self.resolve_supply_channel_id(&supply_attrs);
                        let is_lines = matches!(
                            attributes
                                .as_map()
                                .get(crate::sym!("is_lines"))
                                .map(Value::view),
                            Some(ValueView::Bool(true))
                        );
                        // A `.head(N)` under `map`/`grep` stages limits the
                        // stream they read.
                        let head_limit = crate::vm::vm_react_supply_helpers::extract_head_limit(
                            &(attributes).as_map(),
                        )
                        .or_else(|| {
                            crate::vm::vm_react_supply_helpers::extract_head_limit(&supply_attrs)
                        });
                        if let Some(sid) = supply_id
                            && let Some(rx) = take_supply_channel(sid)
                        {
                            let mut last_callbacks = items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            let quit_callbacks = items
                                .get(3)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            let mut sub_callback = callback.clone();
                            if let Some((cb, lasts)) = stage_pipeline {
                                sub_callback = cb;
                                last_callbacks = lasts;
                            }
                            react_subs.push(ReactSubscription {
                                whenever_id,
                                receiver: Some(rx),
                                close_callbacks: Self::extract_supply_on_close_callbacks(
                                    &(attributes).as_map(),
                                ),
                                last_callbacks,
                                quit_callbacks,
                                is_lines,
                                head_limit,
                                ..ReactSubscription::new(sub_callback)
                            });
                            continue;
                        }
                        // A `Channel.Supply` carries the channel itself. Drain
                        // it here, as one more consumer of the queue, rather
                        // than tapping its on-demand producer
                        // (`native_methods::channel_supply`): rakudo's
                        // `Channel.Supply` is pumped, so values sent BEFORE the
                        // tap existed are still on the queue and must be
                        // delivered, and a value sent after the tap does not
                        // count as emitted until the loop actually runs.
                        if let Some(ValueView::Channel(ch)) = attributes
                            .as_map()
                            .get(crate::sym!("channel"))
                            .map(Value::view)
                        {
                            let last_callbacks = items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            let quit_callbacks = items
                                .get(3)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            react_subs.push(ReactSubscription {
                                whenever_id,
                                channel: Some(ch.clone()),
                                close_callbacks: Self::extract_supply_on_close_callbacks(
                                    &(attributes).as_map(),
                                ),
                                last_callbacks,
                                quit_callbacks,
                                is_lines,
                                head_limit,
                                ..ReactSubscription::new(callback)
                            });
                            continue;
                        }
                        if let Some(ValueView::Int(supplier_id)) = attributes
                            .as_map()
                            .get(crate::sym!("supplier_id"))
                            .map(Value::view)
                        {
                            let last_callbacks = items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            let quit_callbacks = items
                                .get(3)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            react_subs.push(ReactSubscription {
                                whenever_id,
                                supplier_id: Some(supplier_id as u64),
                                close_callbacks: Self::extract_supply_on_close_callbacks(
                                    &(attributes).as_map(),
                                ),
                                last_callbacks,
                                quit_callbacks,
                                is_lines,
                                head_limit,
                                ..ReactSubscription::new(callback)
                            });
                            continue;
                        }
                        // Handle on-demand supplies: execute the callback to produce values
                        // Set when this whenever's LAST phasers wait on a live
                        // inner subscription of its `supply { }` body instead of
                        // firing as soon as the body has run.
                        let defer_last;
                        if let Some(on_demand_cb) =
                            attributes.as_map().get(crate::sym!("on_demand_callback"))
                        {
                            // Execute the on-demand callback, which calls emit on the
                            // emitter. Use a tracked emitter supplier id so that `done`
                            // inside the supply block (rewritten to `$emitter.done()`)
                            // marks this emitter done instead of raising the react-done
                            // signal; the event loop below watches it to complete the
                            // flattened subscriptions. If the callback dies, propagate
                            // as X::React::Died.
                            // A react-mode `whenever` already ran this body when it
                            // was registered (#15958); adopt that result.
                            let prerun = whenever_id
                                .and_then(|id| self.async_state.prerun_on_demand.remove(&id));
                            let (emitter_supplier_id, done_promise, stream_idx) = match &prerun {
                                // Its streaming consumer was registered before
                                // the body ran, at the `whenever`.
                                Some(pre) => (
                                    pre.emitter_supplier_id,
                                    pre.done_promise.clone(),
                                    pre.stream_idx,
                                ),
                                None => {
                                    let id = next_supplier_id();
                                    let dp = crate::value::SharedPromise::new();
                                    supplier_register_promise(id, dp.clone());
                                    // Register a streaming consumer so that `emit`
                                    // inside the supply body delivers values to this
                                    // whenever's callback synchronously (so a
                                    // synchronously infinite body terminates when the
                                    // consumer signals `done`).
                                    self.async_state
                                        .supply_stream_consumers
                                        .push(StreamConsumer {
                                            supplier_id: id,
                                            consumer_cb: callback.clone(),
                                            done: false,
                                        });
                                    (id, dp, self.async_state.supply_stream_consumers.len() - 1)
                                }
                            };
                            let base = stream_base.map_or(stream_idx, |b| b.min(stream_idx));
                            *stream_base = Some(base);
                            let (od_res, emitted, body_ran_done, setup) = match prerun {
                                Some(pre) => {
                                    (pre.result, pre.emitted, pre.body_ran_done, pre.setup)
                                }
                                None => {
                                    let setup = crate::runtime::native_methods::TapSetupHold::new(
                                        emitter_supplier_id,
                                    );
                                    let (result, emitted, body_ran_done) = loan_env!(
                                        self,
                                        run_on_demand_body(
                                            on_demand_cb.clone(),
                                            Some(emitter_supplier_id),
                                        )
                                    );
                                    (result, emitted, body_ran_done, setup)
                                }
                            };
                            // A `whenever <Promise>` registered by the body is not
                            // itself a `Supply`, so the marker walk below (which
                            // only recognizes a `Supply`-sourced registration via
                            // `value_to_react_subscription` /
                            // `register_nested_on_demand_source`) would silently
                            // drop it — a broken/kept promise nested inside a
                            // `supply { }` body then never reached this react loop
                            // at all (Cro::TCP::Connector.establish's `supply {
                            // whenever self.connect(...) { ... } }`). Rewrite it
                            // into a supplier-backed stand-in `Supply` first, same
                            // as the `.tap()` path already does, so the ordinary
                            // `supplier_id` handling below drives it.
                            let emitted = self.normalize_promise_whenever_markers(emitted);
                            // Peek `done` (don't pop yet): the streaming consumer
                            // must stay registered while we replay any finite inner
                            // `whenever` sources below, so that `emit`s from those
                            // inner subscriptions route back to this consumer (the
                            // outer whenever's callback) via `try_stream_emit`.
                            let streamed_done = self
                                .async_state
                                .supply_stream_consumers
                                .get(stream_idx)
                                .map(|c| c.done)
                                .unwrap_or(false);
                            if let Err(mut od_err) = od_res
                                && !od_err.is_react_done()
                            {
                                // The body died (or a Rust panic in it was
                                // converted at the VM boundary): that is this
                                // supply's quit, so give this `whenever`'s QUIT
                                // phasers first refusal before the react dies
                                // (issue #8185). Only this stage's own stream
                                // consumer is retired when a phaser handles it —
                                // the react lives on, so an earlier `whenever`'s
                                // consumer must stay registered. Dying still
                                // unwinds every consumer this react pushed.
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_idx);
                                let quit_cbs = items
                                    .get(3)
                                    .and_then(crate::runtime::react_whenever::value_array_items)
                                    .unwrap_or_default();
                                if self.deliver_supply_body_quit(&quit_cbs, &mut od_err)? {
                                    continue;
                                }
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_base.unwrap_or(stream_idx));
                                return Err(self.wrap_react_died(od_err));
                            }
                            // If the streaming consumer signalled `done`, the
                            // whole react has been satisfied by this supply — fire
                            // its LAST callbacks and stop (don't set up the inner
                            // subscriptions or keep polling).
                            if streamed_done {
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_base.unwrap_or(stream_idx));
                                let last_cbs = items
                                    .get(2)
                                    .and_then(crate::runtime::react_whenever::value_array_items)
                                    .unwrap_or_default();
                                for last_cb in &last_cbs {
                                    match self.call_react_callback(&last_cb.clone(), Vec::new()) {
                                        Err(e) if e.is_react_done() => return Ok(true),
                                        _ => {}
                                    }
                                }
                                return Ok(true);
                            }
                            // The emitted items may include subscription registrations
                            // from `whenever` inside the supply body. Live sources
                            // (channel / supplier_id) become ReactSubscriptions polled
                            // by the event loop. A finite source (`Supply.from-list`)
                            // has neither, so `value_to_react_subscription` returns
                            // None — replay it inline now. The streaming consumer is
                            // still registered, so `emit`s from the inner whenever body
                            // (an `emit` re-routed to the supply's emitter) reach the
                            // outer whenever's callback via `try_stream_emit`. This is
                            // what makes a `supply { whenever $up { emit ... } }`
                            // transform actually pass values downstream (e.g. Cro
                            // pipelines).
                            let mut early_done = false;
                            let mut body_quit = None;
                            let outer_last_cbs = items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            let mut tagged_live = false;
                            let subs_before = react_subs.len();
                            let pending_before = self.async_state.pending_react_subscriptions.len();
                            // The block's CLOSE phasers run when its live
                            // `whenever`s end, which only an emitter-tagged
                            // subscription reports (#21825).
                            let block_has_close =
                                crate::runtime::native_methods::state_supply_child_taps::supply_has_close_callbacks(
                                    emitter_supplier_id,
                                );
                            for v in emitted {
                                if crate::runtime::Interpreter::is_supply_subscription_registration(
                                    &v,
                                ) {
                                    if let Some(mut rsub) = self.value_to_react_subscription(&v) {
                                        rsub.on_demand_done = Some(done_promise.clone());
                                        // Only tag this nested subscription as
                                        // emitter-owned when there is an outer
                                        // QUIT handler to route a die to, or
                                        // outer LAST phasers to fire on its
                                        // completion (both live on the shadow
                                        // subscription pushed below, which alone
                                        // polls `on_demand_done`) — otherwise
                                        // leave it None so a LAST-phaser die
                                        // keeps propagating raw exactly as
                                        // before, with no shadow entry to
                                        // observe it.
                                        if !quit_callbacks.is_empty()
                                            || !outer_last_cbs.is_empty()
                                            || block_has_close
                                        {
                                            rsub.emitter_supplier_id = Some(emitter_supplier_id);
                                            tagged_live = true;
                                        }
                                        react_subs.push(rsub);
                                    } else {
                                        // A chained `supply { }` stage is wired
                                        // up with its own emitter so the
                                        // pipeline streams rather than being
                                        // replayed once; a finite source is
                                        // replayed inline. A die either one
                                        // leaves unhandled is this supply's quit.
                                        let outcome = match self
                                            .register_nested_on_demand_source(&v, react_subs, 0)
                                        {
                                            Ok(Some(early)) => {
                                                // A producer that emits from
                                                // another thread ends this
                                                // block when it ends.
                                                if let Some(sub) = react_subs[subs_before..]
                                                    .last_mut()
                                                    .filter(|s| {
                                                        s.setup.is_some()
                                                            && s.emitter_supplier_id.is_none()
                                                    })
                                                {
                                                    sub.on_demand_done = Some(done_promise.clone());
                                                    if !quit_callbacks.is_empty()
                                                        || !outer_last_cbs.is_empty()
                                                        || block_has_close
                                                    {
                                                        sub.emitter_supplier_id =
                                                            Some(emitter_supplier_id);
                                                        tagged_live = true;
                                                    }
                                                }
                                                Ok(early)
                                            }
                                            Ok(None) => self.replay_static_whenever_of_body(&v)?,
                                            Err(e) if e.is_react_done() || e.is_return() => {
                                                return Err(e);
                                            }
                                            Err(e) => Err(e),
                                        };
                                        match outcome {
                                            Ok(true) => {
                                                early_done = true;
                                                break;
                                            }
                                            Ok(false) => {}
                                            Err(quit) => {
                                                body_quit = Some(quit);
                                                break;
                                            }
                                        }
                                    }
                                } else {
                                    let _ = self.call_react_callback(&callback.clone(), vec![v]);
                                }
                            }
                            // A static inner `whenever` of the body died: that is
                            // this supply's quit, handled as the body's own die
                            // above is. The body's live subscriptions go with it.
                            if let Some(mut quit) = body_quit {
                                react_subs.truncate(subs_before);
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_idx);
                                let quit_cbs = items
                                    .get(3)
                                    .and_then(crate::runtime::react_whenever::value_array_items)
                                    .unwrap_or_default();
                                if self.deliver_supply_body_quit(&quit_cbs, &mut quit)? {
                                    continue;
                                }
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_base.unwrap_or(stream_idx));
                                return Err(self.wrap_react_died(quit));
                            }
                            // NOTE: the StreamConsumer registered above is left in
                            // place — it is truncated after the event loop (see
                            // `stream_base`), so a value arriving later on an inner
                            // `whenever`'s live source can still be re-emitted to
                            // this whenever's callback.
                            if early_done {
                                self.async_state
                                    .supply_stream_consumers
                                    .truncate(stream_base.unwrap_or(stream_idx));
                                return Ok(true);
                            }
                            // The producer goes on emitting from another
                            // thread: subscribe to its emitter as to any live
                            // supplier.
                            if react_subs.len() == subs_before
                                && let Some(sub) = Self::async_emitter_subscription(
                                    on_demand_cb,
                                    emitter_supplier_id,
                                    setup,
                                    &callback,
                                )
                            {
                                react_subs.push(ReactSubscription {
                                    whenever_id,
                                    close_callbacks: Self::extract_supply_on_close_callbacks(
                                        &attributes.as_map(),
                                    ),
                                    last_callbacks: outer_last_cbs,
                                    quit_callbacks,
                                    ..sub
                                });
                                continue;
                            }
                            // The body opened no live subscription: the block
                            // has ended, so its CLOSE phasers run now (#12873)
                            // rather than never.
                            if react_subs.len() == subs_before {
                                self.run_supply_close_callbacks(emitter_supplier_id)?;
                                // Nothing else says so to the source-less
                                // subscription below.
                                if self.async_state.pending_react_subscriptions.len()
                                    == pending_before
                                {
                                    crate::runtime::native_methods::supplier_done(
                                        emitter_supplier_id,
                                    );
                                }
                            }
                            // Supply.on-demand(..., closing => { ... }): the
                            // `closing` callback runs when the supply is closed.
                            let mut close_cbs =
                                Self::extract_supply_on_close_callbacks(&attributes.as_map());
                            // The body opened a live subscription: the block
                            // ends when its live `whenever`s do (a head-limited
                            // interval running out, a `done` in a body), so its
                            // CLOSE phasers ride on the source-less subscription
                            // below, which fires them once the emitter's done
                            // promise resolves (#21825).
                            if react_subs.len() != subs_before {
                                close_cbs.extend(
                                    crate::runtime::native_methods::state_supply_child_taps::take_supply_close_callbacks(
                                        emitter_supplier_id,
                                    ),
                                );
                            }
                            // The body only registered a live inner `whenever`
                            // (`supply { whenever $supplier { emit ... } }`): the
                            // supply is done when that subscription is, not when
                            // the body returns. Hand this whenever's LAST phasers
                            // to the shadow subscription below, whose
                            // `on_demand_done` the inner one's `SinkEvent::Done`
                            // resolves — firing them here ran LAST before any
                            // value arrived.
                            defer_last =
                                tagged_live && !body_ran_done && !outer_last_cbs.is_empty();
                            if !close_cbs.is_empty() || !quit_callbacks.is_empty() || defer_last {
                                if body_ran_done {
                                    // Synchronous body that ran `done` — closed now.
                                    for close_cb in close_cbs {
                                        let _ = self.call_react_callback(&close_cb, Vec::new());
                                    }
                                } else {
                                    // Async body (e.g. `start { emit; done }`): the
                                    // supply closes later, or a live-source
                                    // `whenever` nested in the body may die and
                                    // `supplier_quit` this emitter (see
                                    // `ReactSubscription::emitter_supplier_id`).
                                    // Register a source-less subscription carrying
                                    // the close/quit callbacks and this emitter's
                                    // own done-signal promise, so
                                    // `run_react_close_callbacks`/the `on_demand_done`
                                    // poll in `vm_react_subscriptions.rs` can reach
                                    // them.
                                    react_subs.push(ReactSubscription {
                                        whenever_id,
                                        close_callbacks: close_cbs,
                                        quit_callbacks: quit_callbacks.clone(),
                                        last_callbacks: if defer_last {
                                            outer_last_cbs
                                        } else {
                                            Vec::new()
                                        },
                                        on_demand_done: Some(done_promise.clone()),
                                        ..ReactSubscription::new(callback.clone())
                                    });
                                }
                            }
                        } else {
                            // No channel, no on-demand - replay static values.
                            // replay_static_supply handles `last`/`next`/`done`
                            // in the whenever body and fires this whenever's LAST
                            // phasers itself, so skip the shared post-LAST below.
                            let last_cbs = items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default();
                            if self.replay_static_supply(
                                &(attributes).as_map(),
                                &callback,
                                &last_cbs,
                                &quit_callbacks,
                            )? {
                                return Ok(true);
                            }
                            continue;
                        }
                        // Fire LAST callbacks after the on-demand supply completes
                        let last_cbs = if defer_last {
                            Vec::new()
                        } else {
                            items
                                .get(2)
                                .and_then(crate::runtime::react_whenever::value_array_items)
                                .unwrap_or_default()
                        };
                        for last_cb in &last_cbs {
                            match self.call_react_callback(&last_cb.clone(), Vec::new()) {
                                Err(e) if e.is_react_done() => return Ok(true),
                                Err(e) if e.control.is_none() => {
                                    return Err(self.wrap_react_died(e));
                                }
                                _ => {}
                            }
                        }
                    }
                    // Promise source
                    ValueView::Promise(shared) => {
                        // A Kept promise emits its result and is done; a
                        // Broken one quits with its cause, which the
                        // whenever's QUIT phaser may handle.
                        let rx =
                            crate::runtime::native_methods::supply_channel::promise_source_events(
                                &shared,
                            );
                        let quit_callbacks = items
                            .get(3)
                            .and_then(crate::runtime::react_whenever::value_array_items)
                            .unwrap_or_default();
                        react_subs.push(ReactSubscription {
                            whenever_id,
                            receiver: Some(rx),
                            promise: Some(shared.clone()),
                            quit_callbacks,
                            ..ReactSubscription::new(callback)
                        });
                    }
                    // Channel source: poll values directly from the channel
                    ValueView::Channel(ch) => {
                        let last_callbacks = items
                            .get(2)
                            .and_then(crate::runtime::react_whenever::value_array_items)
                            .unwrap_or_default();
                        react_subs.push(ReactSubscription {
                            whenever_id,
                            last_callbacks,
                            channel: Some(ch.clone()),
                            ..ReactSubscription::new(callback)
                        });
                    }
                    _ => {}
                }
            }
        }
        Ok(false)
    }
}
