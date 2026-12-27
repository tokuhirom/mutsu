//! Split out of native_supply_methods.rs. See that file for the shared
//! helpers and the `QuitOutcome` enum.
use crate::value::HostValueExt;
use super::native_methods::*;
use super::supply_tap_stream::{TapStep, TapStream};
use super::*;
use crate::value::AttrMap;

impl Interpreter {
    pub(super) fn native_supply_mut_unpumped(
        &mut self,
        attrs: AttrMap,
        method: &str,
        args: Vec<Value>,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        if crate::runtime::supply_tap_hook::has_tap_hook(&attrs, method, &args) {
            return self.supply_tap_with_hook(attrs, method, &args, publish);
        }
        if self.tap_quits_on_exception(&attrs, method, &args) {
            return self.tap_quitting_on_exception(attrs, method, args, publish);
        }
        self.native_supply_mut_unhooked(attrs, method, args, publish)
    }

    /// [`Self::native_supply_mut_unpumped`] past the `:tap` / `Tappable`
    /// route (`supply_tap_hook`), which comes back here.
    pub(super) fn native_supply_mut_unhooked(
        &mut self,
        mut attrs: AttrMap,
        method: &str,
        args: Vec<Value>,
        _publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        match method {
            "emit" => {
                let value = args.first().cloned().unwrap_or(Value::NIL);
                let pushed = attrs
                    .get_mut("values")
                    .and_then(|v| {
                        v.with_array_mut(|items, _| {
                            crate::gc::Gc::make_mut(items).push(value.clone());
                        })
                    })
                    .is_some();
                if !pushed {
                    attrs.insert("values".to_string(), Value::array(vec![value.clone()]));
                }
                if let Some(ValueView::Array(taps, ..)) = attrs.get("taps").map(Value::view) {
                    for tap in taps.iter().cloned().collect::<Vec<_>>() {
                        if crate::runtime::native_supply_methods::supply_has_active_callback(&tap) {
                            let _ = self.call_sunk_supply_callback(tap, vec![value.clone()]);
                        }
                    }
                }
                Ok((Value::NIL, attrs))
            }
            "tap" | "act" => {
                // Unlike per-stream Proc::Async accessors, a merged Supply can
                // be fetched before `.start()`.  Its prohibition is therefore
                // at tap time: registering after start would silently miss
                // output the child already wrote.
                if crate::runtime::native_methods::proc_async_merged_supply_started(&attrs) {
                    return Err(crate::runtime::native_proc_async::proc_async_error(
                        "X::Proc::Async::TapBeforeSpawn",
                        &[("handle", Value::str_from("merge"))],
                    ));
                }
                let mut tap_cb = crate::runtime::call_helpers::positional_value(&args, 0)
                    .cloned()
                    .unwrap_or(Value::NIL);
                let mut done_cb = crate::runtime::call_helpers::named_value(&args, "done");
                // The interpreter's own taps say `quit => Nil` where something
                // else hears the quit. A tap given no handler throws it.
                let quit_arg = crate::runtime::call_helpers::named_value(&args, "quit");
                let throws_quit = quit_arg.is_none();
                let mut quit_cb = quit_arg.filter(|cb| !cb.is_nil());
                let mut delay_seconds = crate::runtime::native_methods::supply_delay_seconds(&attrs);
                let shared_on_demand = attrs.contains_key("shared_on_demand");
                // A shared on-demand supply runs its block on the first tap
                // only; claiming the start-up here (keyed on the shared
                // supplier, see `state_shared_supply`) decides which tap that is.
                let shared_started = shared_on_demand
                    && !supplier_id_from_attrs(&attrs).is_some_and(shared_supply_claim_start);
                let mut outer_tap_registered = false;
                // The backlog of a preserving supply was replayed already
                // (`tap_preserved_source`).
                let mut preserved_replayed = false;

                // ADR-0028 Slice 1: `Supply.schedule-on($scheduler)` genuinely
                // defers tap/done/quit delivery instead of letting it reach
                // the callback synchronously on the emitting thread. This is
                // the single chokepoint every registration flavor below
                // funnels through, so substituting the three callbacks here
                // (before any of them) covers all of them uniformly. The
                // `scheduler_interval` check excludes `Supply.interval`'s own
                // scheduler wiring (`cue_scheduler_interval` below), which
                // already delivers on the scheduler for a different reason
                // (it drives the ticks, not just delivery).
                let (new_tap_cb, new_done_cb, new_quit_cb, new_delay_seconds, scheduled_pump_id) =
                    self.wrap_scheduled_callbacks(&attrs, tap_cb, done_cb, quit_cb, delay_seconds);
                tap_cb = new_tap_cb;
                done_cb = new_done_cb;
                quit_cb = new_quit_cb;
                delay_seconds = new_delay_seconds;

                if let Some(ValueView::Int(supplier_id)) = attrs.get("supplier_id").map(Value::view)
                {
                    // `Supply.act` is `Supply.tap` plus one guarantee: "the given
                    // code is guaranteed to be executed by only one thread at a
                    // time" (S17 / Type/Supply.rakudoc). mutsu delivers a tap
                    // synchronously on whichever thread emitted, so two `start`
                    // blocks emitting into the same Supplier ran the act
                    // callbacks concurrently and nothing enforced the guarantee.
                    //
                    // Reuse the supply-block serialize group machinery, keyed on
                    // the supplier itself: every emit into this supplier then
                    // holds the group across its whole tap-dispatch loop. That
                    // is what `.act` is for, and it is what stops concurrent act
                    // callbacks from mutating one shared container at once --
                    // an unsynchronized aliased write that corrupted the heap.
                    // See news/2026-09/
                    // supply-act-serialization-and-the-concurrency-crash-cluster.md.
                    //
                    // Serializing the dispatch rather than the individual
                    // callback is deliberate: mutsu runs all of a supplier's
                    // taps in one loop, so the dispatch is the unit that can be
                    // locked, and doing so is strictly stronger than the spec
                    // asks. The lock is re-entrant per thread, so a callback
                    // that synchronously re-emits into its own supplier does
                    // not self-deadlock.
                    // A plain `.tap` gets the same guarantee: rakudo's
                    // `Supplier.Supply` is serial (`.serial` is True), so two
                    // threads emitting into one Supplier run its tap callbacks
                    // one at a time there too (Mux's demux tap, #22685).
                    if method == "act" || method == "tap" {
                        crate::runtime::native_methods::set_supplier_serialize_group_if_absent(
                            supplier_id as u64,
                            supplier_id as u64,
                        );
                    }
                    // `head`/`unique`/`lines`/`words`/`elems` each own a real
                    // derived supplier now, fed by a transform tap registered
                    // immediately at combinator-call time (issue #8474), so
                    // a Supply reaching here with a genuine `supplier_id`
                    // is — whichever of those combinators (if any) produced
                    // it — just an ordinary live supply by the time it is
                    // tapped: no marker attribute survives onto it to check
                    // here anymore. (A `head`/`lines`/`words` derived from a
                    // *channel*-backed source, which has no `supplier_id` at
                    // all, is the one case that still carries `head_limit`/
                    // `is_lines`/`is_words` -- handled entirely below, by the
                    // channel-tap branch that reads `attrs` directly.)
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                        && attrs.contains_key("preserving")
                        && !shared_on_demand
                    {
                        // Replay the backlog, then go live (see
                        // `tap_preserved_source`).
                        self.tap_preserved_source(
                            supplier_id as u64,
                            &tap_cb,
                            &attrs,
                            delay_seconds,
                        )?;
                        preserved_replayed = true;
                    } else if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                        && (!shared_on_demand || shared_started)
                    {
                        register_supplier_tap(supplier_id as u64, tap_cb.clone(), delay_seconds);
                    } else if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) && shared_on_demand {
                        register_supplier_tap(supplier_id as u64, tap_cb.clone(), delay_seconds);
                        outer_tap_registered = true;
                    }
                }

                // A scheduler-driven `Supply.interval` has no timer of its own:
                // hand the scheduler a tick block now that something is
                // listening, so `$scheduler.cue(&code, :every, :in)` drives the
                // emissions. Works for any Scheduler, including a user-written
                // one (roast's `FakeScheduler`), which is the point — mutsu used
                // to reach this only through its own native `tap-ok`.
                if attrs.contains_key("scheduler")
                    && let Some(interval) = attrs.get("scheduler_interval").map(Value::to_f64)
                    && let Some(ValueView::Int(sid)) = attrs.get("supplier_id").map(Value::view)
                {
                    let scheduler = attrs.get("scheduler").cloned().unwrap_or(Value::NIL);
                    let delay = attrs
                        .get("scheduler_delay")
                        .map(Value::to_f64)
                        .unwrap_or(0.0);
                    self.cue_scheduler_interval(scheduler, sid as u64, interval, delay)?;
                }

                // Build a Tap handle referencing the registered subscription so
                // `.close` can stop it later.
                let mut tap_handle_attrs = if let Some(ValueView::Int(supplier_id)) =
                    attrs.get("supplier_id").map(Value::view)
                {
                    let sid = supplier_id as u64;
                    let mut h = HashMap::new();
                    h.insert("supplier_id".to_string(), Value::int(sid as i64));
                    if let Some(tid) = last_supplier_tap_id(sid) {
                        h.insert("tap_id".to_string(), Value::int(tid as i64));
                    }
                    h
                } else {
                    HashMap::new()
                };
                // The on-demand emitter (created below) owns any CLOSE-phaser
                // callbacks; remember its id on the Tap so `.close` fires them.
                let mut close_supplier_id: Option<u64> = None;

                // A live (Supplier-backed) supply carries `.on-close(...)` /
                // `closing =>` callbacks in its attributes. Register them on
                // the source supplier and point the Tap handle at it so
                // `Tap.close` (and a supplier `done`) fires them; previously
                // they were never wired on this path.
                if !attrs.contains_key("on_demand_callback")
                    && let Some(ValueView::Int(sid)) = attrs.get("supplier_id").map(Value::view)
                    && let Some(ValueView::Array(cbs, ..)) =
                        attrs.get("on_close_callbacks").map(Value::view)
                    && !cbs.is_empty()
                {
                    for cb in cbs.iter() {
                        register_supplier_close_callback(sid as u64, cb.clone());
                    }
                    close_supplier_id = Some(sid as u64);
                }

                // If this Supply has a supply_id (belongs to Proc::Async),
                // register tap in the global registry so .start can find it
                // A `.lines` view of a Proc::Async output stream registers on the
                // process's own stream, which delivers the tap line by line.
                let proc_lines = attrs.contains_key("proc_output")
                    && matches!(attrs.get("is_lines").map(Value::view), Some(ValueView::Bool(true)));
                let tap_supply_id = match (proc_lines, attrs.get("parent_supply_id").map(Value::view)) {
                    (true, Some(ValueView::Int(parent))) => Some(Value::int(parent)),
                    _ => attrs.get("supply_id").cloned(),
                };
                if let Some(ValueView::Int(sid)) = tap_supply_id.as_ref().map(Value::view) {
                    let sid = sid as u64;
                    let of_proc = attrs.contains_key("proc_output");
                    let has_callback =
                        crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb);
                    if has_callback || of_proc {
                        let lines_chomp = proc_lines
                            .then(|| attrs.get("line_chomp").map(Value::truthy).unwrap_or(true));
                        let callback = if has_callback {
                            tap_cb.clone()
                        } else {
                            Self::ignoring_tap_callback()
                        };
                        // A Proc::Async output Supply is done when the stream
                        // ends, not when it is tapped, and quits when the
                        // process did not start or its bytes are malformed:
                        // both handlers go to what feeds the stream (live pump
                        // or replay).
                        register_supply_tap(
                            sid,
                            SupplyTap {
                                lines_chomp,
                                done: if of_proc { done_cb.take() } else { None },
                                quit: quit_cb.clone(),
                                ..SupplyTap::new(callback)
                            },
                        );
                        if of_proc
                            && let Some(quit) = quit_cb.clone()
                            && let Some(reason) =
                                crate::runtime::native_proc_async_taps::unstarted_stream_reason(sid)
                        {
                            self.call_supply_quit_handler(quit, reason)?;
                        }
                    }
                    // Remember the effective decode encoding (a per-tap
                    // `stdout(:enc(...))` overrides the constructor `:enc`), so the
                    // replay decodes the raw bytes correctly.
                    if let Some(enc) = attrs.get("enc").map(Value::to_string_value) {
                        set_supply_enc(sid, enc);
                    }
                }

                // A Proc::Async output supply (`proc_output` marker) whose tap is
                // registered AFTER `.start()` (channel already spawned — see
                // `native_proc_async.rs`'s pre-start live-tap loop for the normal,
                // tap-BEFORE-start case, which streams incrementally) is
                // deliberately left on the await/result-time `replay_proc_taps`
                // path, not given a live consumer here: `replay_proc_taps` runs
                // SYNCHRONOUSLY on whichever thread evaluates `await`/`.result`,
                // so it is the only delivery that is guaranteed complete by the
                // time that statement returns — a live consumer spawned here
                // would be a fire-and-forget worker thread with nothing joining
                // it before that same `await` proceeds, racing the very next
                // statement that reads the tap's accumulated value
                // (`roast/S17-procasync/basic.t`'s "Tapping stdout supply after
                // start of process does not lose data").
                let is_proc_output = attrs.contains_key("proc_output");

                // For live/async supplies (e.g., signal, Proc::Async stdout/stderr),
                // spawn a background thread to consume events from the channel and
                // call the callback.
                if !is_proc_output {
                    crate::runtime::builtins_system_async::rearm_signal_supply(&attrs);
                }
                if !is_proc_output
                    && let Some(sid) = resolve_tap_channel_supply_id(&attrs)
                    && let Some(rx) = take_supply_channel(sid)
                {
                    let thread_interp = self.fork_for_callback();
                    let cb = if tap_cb.is_nil() {
                        Self::ignoring_tap_callback()
                    } else {
                        tap_cb.clone()
                    };
                    let delay = delay_seconds;
                    let done = done_cb.clone();
                    let quit = quit_cb.clone();
                    let is_lines = matches!(
                        attrs.get("is_lines").map(Value::view),
                        Some(ValueView::Bool(true))
                    );
                    let line_chomp = attrs.get("line_chomp").map(Value::truthy).unwrap_or(true);
                    // `.head(N)` on this channel-backed Supply (see the "head"
                    // arm in native_supply_dispatch.rs) — bounds how many
                    // plain-value units the act loop dispatches before it
                    // fires `done` itself, since an infinite source like
                    // `Supply.interval` never signals one on its own.
                    let head_limit = match attrs.get("head_limit").map(Value::view) {
                        Some(ValueView::Int(n)) if n >= 0 => Some(n as usize),
                        _ => None,
                    };
                    // Record a close handle on the Tap so `.close` can stop
                    // this worker — without it the act loop (and an interval
                    // source feeding it) ran until process exit.
                    let close_flag = rx.close_flag();
                    let close_id = register_act_loop_close(close_flag.clone());
                    // Held while the declaration the callback captures from
                    // its own initializer is in flight (`decl_gate`).
                    // Event-driven (#12892): holds no worker while idle.
                    // Consumer-side tap callback: raku does not route its
                    // failure to its own quit handler, so no producer id.
                    crate::runtime::native_methods::ActLoop {
                        delay_seconds: delay,
                        done_cb: done,
                        quit_cb: quit,
                        close: Some((close_id, close_flag)),
                        is_lines,
                        line_chomp,
                        head_limit,
                        ..crate::runtime::native_methods::ActLoop::new(thread_interp, cb)
                    }
                    .start(rx, Some(&tap_cb));
                    let mut tap_handle_attrs = HashMap::new();
                    tap_handle_attrs.insert(
                        "act_loop_close_ids".to_string(),
                        Value::array(vec![Value::int(close_id as i64)]),
                    );
                    if let Some(callbacks) = attrs.get("on_close_callbacks") {
                        tap_handle_attrs.insert(
                            crate::runtime::native_ctor::TAP_ON_CLOSE.to_string(),
                            callbacks.clone(),
                        );
                    }
                    let tap_instance =
                        Value::make_instance(crate::sym!("Tap"), tap_handle_attrs);
                    return Ok((tap_instance, attrs));
                }
                if !is_proc_output
                    && let Some(sid) = resolve_tap_channel_supply_id(&attrs)
                    && let Some(collected) = get_supply_collected_output(sid)
                    && !collected.is_empty()
                {
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                        let is_lines = matches!(
                            attrs.get("is_lines").map(Value::view),
                            Some(ValueView::Bool(true))
                        );
                        if is_lines {
                            let chomp = attrs.get("line_chomp").map(Value::truthy).unwrap_or(true);
                            for line in
                                split_supply_chunks_into_lines(&[Value::str(collected)], chomp)
                            {
                                let _ = self.call_supply_callback(tap_cb.clone(), vec![line]);
                            }
                        } else {
                            let _ = self.call_supply_callback(
                                tap_cb.clone(),
                                vec![Value::str(collected)]);
                        }
                    }
                    let tap_instance = Value::make_instance(crate::sym!("Tap"), HashMap::new());
                    return Ok((tap_instance, attrs));
                }

                // For on-demand supplies, execute the callback to produce values
                let has_unique = matches!(
                    attrs.get("unique_filter").map(Value::view),
                    Some(ValueView::Bool(true))
                );
                let mut on_demand_quit: Option<Value> = None;
                // An `on-demand` producer ended the supply itself, so a
                // handler that dies does it inside the producer.
                let mut producer_says_done = false;
                let mut producer_says_quit = false;
                // The body's own error, kept whole: a `CATCH` that already ran
                // inline at the `die` stamped a verdict on it, and rebuilding the
                // error from the reason alone would drop that stamp, so the
                // region that owns the `CATCH` would run it a second time
                // (ADR-0072, #16030).
                let mut on_demand_quit_err: Option<RuntimeError> = None;
                // A `supply { }` block with no live `whenever` ends with its
                // body (#12873): falling off the end, an explicit `done` or a
                // `die`. Its CLOSE phasers then run once, here, rather than
                // only on a later explicit `Tap.close`. `Some(true)` when they
                // run before the downstream `done` (a `done` in the block or a
                // `whenever` of it), `Some(false)` after it (the plain end, or
                // that of its cold `whenever`s).
                let mut block_ended: Option<bool> = None;
                // Set when an explicit `Supply.on-demand` producer returned
                // without completing: `done` then waits on its emitter.
                let mut producer_done_supplier: Option<u64> = None;
                let mut done_group_marker: Option<Value> = None;
                // Leaves the group for the opening of a block whose cold
                // `whenever`s opened a live source, once the tap has what the
                // block emitted so far.
                let mut opened_marker: Option<Value> = None;
                // Every subscription this tap creates upstream, so closing the
                // returned Tap tears the whole chain down (raku: closing a tap
                // closes the supply block, which closes its `whenever`
                // subscriptions, cascading to the original source). Entries are
                // either a `[supplier_id, tap_id]` pair or a nested Tap handle
                // from a chained on-demand source; `native_tap`'s "close" walks
                // them recursively.
                let mut upstream_taps: Vec<Value> = Vec::new();
                // Close-registry ids for every channel-backed act-loop worker
                // this tap spawns (a supply block can hold several such
                // `whenever` sources); recorded on the Tap handle so `.close`
                // can stop the workers.
                let mut act_loop_close_ids: Vec<Value> = Vec::new();
                // Values the on-demand body already streamed to this tap, and
                // whether the tap callback stopped it (`done`/`last`).
                let mut streamed = 0usize;
                // Held until the tap has registered everything it owes.
                let mut _tap_setup = None;
                let mut tap_stopped = false;
                let values = if let Some(on_demand_cb) = attrs.get("on_demand_callback").cloned()
                    && (!shared_on_demand || !shared_started)
                {
                    // Give the emitter a supplier_id so that when a `whenever`
                    // body calls `$emitter.emit(val)`, the value can be dispatched
                    // to taps registered on this emitter. The outer tap_cb will
                    // be registered lazily below only when `whenever` subscriptions
                    // are found, to avoid double-delivery for plain `emit` calls.
                    let emitter_supplier_id = if shared_on_demand {
                        attrs
                            .get("supplier_id")
                            .and_then(Value::as_int)
                            .map(|id| id as u64)
                            .unwrap_or_else(next_supplier_id)
                    } else {
                        next_supplier_id()
                    };
                    close_supplier_id = Some(emitter_supplier_id);
                    if !shared_on_demand {
                        _tap_setup =
                            Some(crate::runtime::native_methods::TapSetupHold::new(emitter_supplier_id));
                    }
                    // ADR-0031 Decision A: this supply block's own emitter is
                    // what "quit" means for this block — register the tap's
                    // `quit =>` handler once, here, instead of per upstream
                    // source (the old b1/b2 registrations below are removed).
                    // `call_supply_tap` converts a stamped `whenever` body's
                    // `die` into `$emitter.quit($reason)` regardless of which
                    // of the four whenever-source branches below produced it,
                    // so one registration on `emitter_supplier_id` covers all
                    // of them — including the chained on-demand branch (b3),
                    // which previously registered nowhere at all.
                    if let Some(ref qf) = quit_cb {
                        register_supplier_quit_callback(emitter_supplier_id, qf.clone());
                    } else if throws_quit {
                        register_supplier_quit_callback(
                            emitter_supplier_id,
                            Self::unhandled_quit_handler(),
                        );
                    }
                    // When tapped by a nested `whenever` during a running react,
                    // register a done-signal promise BEFORE running the body so an
                    // async `start { emit; done }` body's later `done` (on a worker
                    // thread) is observable on the main thread — `supplier_done`
                    // resolves this promise, and the resolution survives the
                    // `supplier_reset` that clears the raw done flag afterward.
                    let close_done_promise = if self.async_state.react_active > 0 {
                        let p = crate::value::SharedPromise::new();
                        supplier_register_promise(emitter_supplier_id, p.clone());
                        Some(p)
                    } else {
                        None
                    };
                    let is_block_body = Self::is_supply_block_producer(&on_demand_cb);
                    let is_elements =
                        crate::runtime::native_methods::is_elements_producer(&on_demand_cb);
                    // A derived stage's consumer is wired before its producer
                    // starts the source (`supply_derived_prewire`, #19854).
                    let prewired = !is_block_body
                        && crate::runtime::supply_derived_prewire::derived_consumer_prewires(shared_on_demand, &tap_cb);
                    if prewired {
                        outer_tap_registered = true;
                        upstream_taps.extend(crate::runtime::supply_derived_prewire::prewire_derived_consumer(
                            &attrs,
                            emitter_supplier_id,
                            &tap_cb,
                            &mut done_cb,
                            delay_seconds,
                        ));
                    }
                    // Stream the body's plain emits to this tap as they happen
                    // (#11434). A shared block's first tap only starts it for
                    // every joined consumer, so it keeps collecting.
                    let do_cbs = supply_do_callbacks(&attrs);
                    let stream = (!shared_on_demand
                        && !prewired
                        && (crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) || !do_cbs.is_empty()))
                    .then(|| {
                        TapStream::new(
                            tap_cb.clone(),
                            do_cbs,
                            delay_seconds,
                            supply_throttle_limit(&attrs),
                        )
                    });
                    let crate::runtime::supply_tap_stream::BodyRun {
                        result: callback_result,
                        emitted,
                        ran_done: body_ran_done,
                        quit_delivered,
                        quit_deferred,
                        stream,
                    } = self
                        .run_on_demand_body_streaming(
                            on_demand_cb,
                            Some(emitter_supplier_id),
                            stream,
                        );
                    if let Some(stream) = stream {
                        // The tap callback died inside an `emit`: like Rakudo,
                        // that error leaves `.tap` itself rather than quitting
                        // the supply.
                        if stream.failed
                            && let Err(mut err) = callback_result
                        {
                            err.set_from_downstream_tap();
                            return Err(err);
                        }
                        streamed = stream.delivered;
                        tap_stopped = stream.stopped;
                    }
                    // Whatever a producer that is ordinary code dies of runs
                    // into a `CATCH` that quits its tap (`supply_tap_quit`).
                    // Once it said `done` or `quit` nobody hears that, and
                    // what a handler throws is thrown in the producer. A `last`
                    // of a callback leaves the producer, or the loop over the
                    // elements of a list, which is then done.
                    let is_producer = !is_block_body
                        && !shared_on_demand
                        && !attrs.contains_key("derived_on_demand");
                    producer_says_done = is_producer && body_ran_done;
                    producer_says_quit = is_producer
                        && (quit_deferred
                            || callback_result
                                .as_ref()
                                .is_err_and(RuntimeError::from_downstream_tap));
                    let left_by_last =
                        is_producer && callback_result.as_ref().is_err_and(RuntimeError::is_last);
                    if left_by_last && !is_elements {
                        done_cb = None;
                    }
                    // The `whenever` that reads this block ran `last`: how the
                    // block fails after that is nothing to its reader.
                    let reader_left = tap_stopped
                        && crate::runtime::whenever_end::whenever_end_marker_of(&tap_cb).is_some();
                    if let Err(err) = callback_result
                        && !left_by_last
                        && !(reader_left && err.control.is_none())
                        && !(is_producer
                            && (body_ran_done || quit_delivered)
                            && err.control.is_none())
                    {
                        on_demand_quit = Some(
                            err.exception
                                .as_deref()
                                .cloned()
                                .unwrap_or_else(|| Value::str(err.message.to_string())),
                        );
                        on_demand_quit_err = Some(err);
                    }

                    // Separate whenever subscription registrations from plain
                    // emitted values (same logic as immutable tap path).

                    // A `whenever <Promise>` source becomes a stand-in supplier
                    // first, so the supplier-backed handling below drives it
                    // (see `normalize_promise_whenever_markers`). The promises
                    // are armed only once those taps are registered.
                    // Tapping a source below may tap another `supply` block,
                    // which arms its own promises: keep this block's aside
                    // until their bodies are registered.
                    let arms_before = self.async_state.pending_promise_whenever_arms.len();
                    let emitted = self.normalize_promise_whenever_markers(emitted);
                    let mut promise_arms = self
                        .async_state
                        .pending_promise_whenever_arms
                        .split_off(arms_before);

                    // Pre-count whenever subscriptions that participate in the
                    // done group: supplier-backed sources (marker registered on
                    // the supplier's done), chained on-demand sources (marker
                    // passed as the inner tap's done), and channel-backed live
                    // sources (marker fired by the channel reader thread when the
                    // channel signals Done). Without counting the second, a supply
                    // whose only whenever wraps another on-demand supply looked
                    // finite and fired a spurious `done` at tap time
                    // (Cro::Connector.establish tore down its pipeline before any
                    // message flowed). Without counting the third, every supply
                    // block sitting on a socket's incoming byte supply did the
                    // same — which fired the LAST phasers of a whole Cro response
                    // pipeline at tap time (Cro::HTTP::Middleware::Conditional's
                    // `LAST $connection-state.early-responses.done` closed the
                    // early-response Supplier before the first request arrived).
                    let mut whenever_supplier_count = emitted
                        .iter()
                        .filter(|item| {
                            if let ValueView::Array(arr, ..) = item.view()
                                && arr.len() == 5
                                && let ValueView::Instance {
                                    class_name,
                                    attributes,
                                    ..
                                } = arr[0].view()
                                && crate::value::supply_class::is_supply_class(class_name)
                                && (attributes.contains_key("supplier_id")
                                    || (attributes.contains_key("on_demand_callback")
                                        && !attributes.contains_key("supply_id"))
                                    || resolve_tap_channel_supply_id(&attributes.as_map())
                                        .is_some_and(
                                            crate::runtime::native_methods::has_supply_channel,
                                        ))
                            {
                                true
                            } else {
                                false
                            }
                        })
                        .count();

                    // The `whenever`s of the block are all cold, but the body of
                    // one may open a live source (`whenever 1, 2 { whenever
                    // $promise { … } }`), and the block then ends with that
                    // source: its opening counts as a member of the group.
                    let mut opening_member = false;
                    if is_block_body && !shared_on_demand && whenever_supplier_count == 0 {
                        let had_whenever = emitted.iter().any(|item| {
                            matches!(item.view(), ValueView::Array(arr, ..)
                                if arr.len() == 5
                                    && matches!(arr[0].view(),
                                        ValueView::Instance { class_name, .. }
                                            if crate::value::supply_class::is_supply_class(class_name)))
                        });
                        block_ended = Some(body_ran_done);
                        opening_member = had_whenever && !body_ran_done;
                    }
                    // A counted source may finish while it is tapped, before a
                    // cold `whenever` beside it is read. The block goes on
                    // until every source is open, so the loop that opens them
                    // is a member of the group as well (#24975).
                    let setup_member = whenever_supplier_count > 0
                        && emitted
                            .iter()
                            .filter(|item| Self::is_supply_subscription_registration(item))
                            .count()
                            > whenever_supplier_count;
                    let mut done_group_id: Option<u64> = None;
                    if whenever_supplier_count > 0 || opening_member {
                        // A shared block always needs its done group: its
                        // completion is the shared supplier's `done`, which
                        // every joined consumer waits on — even when the tap
                        // that started it has no `done =>` of its own (a
                        // `whenever` or react consumer starts it with none).
                        let group_done = if shared_on_demand {
                            Some(crate::runtime::native_supply_methods::make_shared_supply_done_marker(
                                emitter_supplier_id,
                                done_cb.clone().unwrap_or(Value::NIL),
                            ))
                        } else {
                            done_cb.clone()
                        };
                        // The block ends when its whole group does -- every
                        // counted `whenever` finished -- and only then do its
                        // CLOSE phasers run, after the downstream `done`, as
                        // in rakudo (#12880). The group therefore exists even for a tap
                        // with no `done =>`.
                        let close_marker = crate::runtime::native_supply_methods::make_supply_close_marker(emitter_supplier_id);
                        let group_done = match group_done {
                            Some(done) if crate::runtime::native_methods::supplier_closes_first(emitter_supplier_id) => {
                                crate::runtime::native_supply_methods::make_supply_done_chain(vec![close_marker, done])
                            }
                            Some(done) => crate::runtime::native_supply_methods::make_supply_done_chain(vec![done, close_marker]),
                            None => close_marker,
                        };
                        let group_id =
                            create_whenever_done_group(
                                whenever_supplier_count.max(1) + usize::from(setup_member),
                                group_done,
                                emitter_supplier_id,
                            );
                        done_group_id = Some(group_id);
                        done_group_marker = Some(crate::runtime::native_supply_methods::make_whenever_done_group_marker(group_id));
                    }

                    let mut plain_values = Vec::new();
                    // `.on-close` callbacks of the static sources replayed
                    // below, run once the body's other `whenever`s are tapped.
                    let mut replayed_close_cbs: Vec<Value> = Vec::new();
                    // true when the block body itself ran `done`.
                    let body_done = body_ran_done;
                    // A `whenever` body ran `done` while its source was
                    // replayed: the block is complete, so its remaining
                    // subscriptions are never opened (a plain emitted value
                    // still is delivered).
                    let mut supply_completed = false;
                    // A `whenever` body can run `done` (`$emitter.done()`)
                    // while this loop opens its source -- a chained supply
                    // block that emits during its own setup delivers to the
                    // body synchronously. The completion marker below is only
                    // registered on the emitter after the loop, so that `done`
                    // would reach nothing: count it, and complete like a body
                    // `done` (#18472).
                    let emitter_done_calls_before = supplier_done_call_count(emitter_supplier_id);
                    // What a nested `whenever` receives waits until every source is open.
                    let setup_queue = crate::runtime::supply_setup_queue::SetupQueue::open(emitter_supplier_id);
                    for item in emitted {
                        if supply_completed
                            && matches!(item.view(), ValueView::Array(arr, ..)
                                if arr.len() == 5
                                    && matches!(arr[0].view(),
                                        ValueView::Instance { class_name, .. }
                                            if crate::value::supply_class::is_supply_class(class_name)))
                        {
                            continue;
                        }
                        if let ValueView::Array(arr, ..) = item.view()
                            && arr.len() == 5
                            && matches!(arr[0].view(), ValueView::Instance { class_name, .. } if crate::value::supply_class::is_supply_class(class_name))
                        {
                            let inner_supply = &arr[0];
                            let mut body_cb = arr[1].clone();
                            // Let the body know its enclosing done group: a
                            // nested `whenever` it registers at dispatch time
                            // joins the group (see `run_whenever_with_value`),
                            // keeping the supply open until the nested source
                            // also completes (Cro::Connector.establish's
                            // `whenever $connection { whenever ...transformer }`).
                            if let Some(gid) = done_group_id {
                                body_cb = crate::runtime::native_supply_methods::sub_with_env_key(
                                    &body_cb,
                                    Self::WHENEVER_DONE_GROUP_ENV_KEY,
                                    Value::int(gid as i64),
                                );
                            }

                            if let ValueView::Instance {
                                attributes: inner_attrs,
                                ..
                            } = inner_supply.view()
                                && let Some(ValueView::Int(sid)) =
                                    inner_attrs.as_map().get(crate::sym!("supplier_id")).map(Value::view)
                            {
                                let supplier_id = sid as u64;
                                // This whenever's LAST phasers and its place in
                                // the block's done group, run once: when the
                                // source is done or when the body runs `last`.
                                let end_cbs =
                                    crate::runtime::react_whenever::value_array_items(&arr[2])
                                        .unwrap_or_default();
                                let markers = done_group_marker.iter().cloned().collect();
                                let (stamped, end_marker) =
                                    crate::runtime::whenever_end::stamp_whenever_end(
                                        &body_cb,
                                        arr[4].as_int().unwrap_or_default() as u64,
                                        end_cbs,
                                        markers,
                                    );
                                body_cb = stamped;
                                // ADR-0028 Slice 2: this registration bypasses
                                // the `"tap"|"act"` chokepoint entirely (it
                                // calls `register_supplier_tap` directly), so
                                // a `whenever` on a `.schedule-on()`'d nested
                                // source needs its own scheduler-kind wrap
                                // here, keyed off the *source*'s own attrs.
                                let (wrapped_body_cb, _, _, _, whenever_pump_id) = self
                                    .wrap_scheduled_callbacks(
                                        &inner_attrs.as_map(),
                                        body_cb.clone(),
                                        None,
                                        None,
                                        0.0,
                                    );
                                // Raku serializes all `whenever` handlers of one
                                // supply block ("only in one whenever block at a
                                // time"). Tag this source trigger with the block's
                                // emitter id so a cross-thread emit into it holds
                                // the block's serialize lock while the handler runs.
                                crate::runtime::native_methods::set_supplier_serialize_group(
                                    supplier_id,
                                    emitter_supplier_id,
                                );
                                // Register the outer tap callback on the emitter
                                // so that `$emitter.emit(val)` inside the body
                                // forwards values to the outer tap subscriber.
                                // Only register once even with multiple whenevers.
                                // This comes before the source's tap: a value
                                // another thread emits as soon as the source is
                                // tapped runs the body at once, and what the body
                                // emits must find the outer tap (#23271).
                                let mut outer_tap_id = None;
                                if !outer_tap_registered
                                    && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                                {
                                    crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                        &attrs,
                                        emitter_supplier_id,
                                        &tap_cb,
                                        delay_seconds,
                                    );
                                    outer_tap_registered = true;
                                    outer_tap_id = last_supplier_tap_id(emitter_supplier_id);
                                }
                                let collected = if inner_attrs
                                    .as_map()
                                    .contains_key(crate::sym!("preserving"))
                                {
                                    // Supplier::Preserving source: replay the
                                    // backlog buffered before this whenever
                                    // subscribed, and tap the source only once it
                                    // is drained. An emission that found a tap
                                    // before the replay would count the whole
                                    // backlog as delivered (#23271).
                                    loop {
                                        for v in supplier_take_preserved_backlog(supplier_id) {
                                            self.call_supply_tap(body_cb.clone(), vec![v])?;
                                        }
                                        if register_supplier_tap_if_drained(supplier_id, || {
                                            register_supplier_tap(
                                                supplier_id,
                                                wrapped_body_cb.clone(),
                                                0.0,
                                            )
                                        }) {
                                            break;
                                        }
                                    }
                                    Vec::new()
                                } else {
                                    // Swap the collection this `whenever` started
                                    // when it ran for the real tap, with no
                                    // emission in between (#18524); its values
                                    // reach the body below.
                                    let _gate = emit_gate();
                                    let collected = arr
                                        .get(4)
                                        .and_then(Value::as_int)
                                        .map(|id| {
                                            crate::runtime::supply_whenever_prebuffer::take(
                                                id as u64,
                                            )
                                        })
                                        .unwrap_or_default();
                                    register_supplier_tap(supplier_id, wrapped_body_cb, 0.0);
                                    collected
                                };
                                if let Some(tid) = last_supplier_tap_id(supplier_id) {
                                    if let Some(pump_id) = whenever_pump_id {
                                        // Route the upstream-close cascade
                                        // through a nested Tap handle so
                                        // `close_upstream_taps` also drops
                                        // this pump (its `Instance{class_name
                                        // == "Tap"}` branch recurses into
                                        // `native_tap`'s "close", which
                                        // already knows how to release a
                                        // `pump_id`).
                                        let mut h = HashMap::new();
                                        h.insert(
                                            "supplier_id".to_string(),
                                            Value::int(supplier_id as i64),
                                        );
                                        h.insert("tap_id".to_string(), Value::int(tid as i64));
                                        h.insert("pump_id".to_string(), Value::int(pump_id as i64));
                                        upstream_taps
                                            .push(Value::make_instance(crate::sym!("Tap"), h));
                                    } else {
                                        upstream_taps.push(Value::array(vec![
                                            Value::int(supplier_id as i64),
                                            Value::int(tid as i64),
                                        ]));
                                    }
                                }
                                if let Some(tid) = outer_tap_id {
                                    upstream_taps.push(Value::array(vec![
                                        Value::int(emitter_supplier_id as i64),
                                        Value::int(tid as i64),
                                    ]));
                                }
                                // A scheduler-driven `Supply.interval` source is
                                // ticked by its Scheduler's `.cue`, which a plain
                                // `register_supplier_tap` never calls. A scheduler
                                // that refuses (`CurrentThreadScheduler` cannot
                                // honour `:every`) quits this supply, as Rakudo's
                                // does.
                                if let Some(interval) = inner_attrs
                                    .as_map()
                                    .get(crate::sym!("scheduler_interval"))
                                    .map(Value::to_f64)
                                    && let Some(scheduler) =
                                        inner_attrs.as_map().get(crate::sym!("scheduler")).cloned()
                                {
                                    let delay = inner_attrs
                                        .as_map()
                                        .get(crate::sym!("scheduler_delay"))
                                        .map(Value::to_f64)
                                        .unwrap_or(0.0);
                                    if let Err(err) = self.cue_scheduler_interval(
                                        scheduler, sid as u64, interval, delay,
                                    ) {
                                        let reason = err.exception_value();
                                        self.close_opening_block(emitter_supplier_id, &upstream_taps)?;
                                        if let Some(ref qf) = quit_cb {
                                            self.call_block_quit_handler(close_supplier_id, qf.clone(), reason)?;
                                        } else {
                                            return Err(Self::runtime_error_from_supply_reason(
                                                reason,
                                            ));
                                        }
                                        return Ok((
                                            Value::make_instance(
                                                crate::sym!("Tap"),
                                                HashMap::new(),
                                            ),
                                            attrs,
                                        ));
                                    }
                                }
                                for v in collected {
                                    self.call_supply_tap(body_cb.clone(), vec![v])?;
                                }
                                // A non-live source can carry values seeded next
                                // to its supplier (`Supply.merge` of a live and
                                // a cold source); nothing will emit them to the
                                // tap registered above, so deliver them now.
                                if !inner_attrs.as_map().contains_key(crate::sym!("preserving"))
                                    && !inner_attrs.as_map().get(crate::sym!("live")).is_some_and(Value::truthy)
                                    && let Some(ValueView::Array(seeded, ..)) =
                                        inner_attrs.as_map().get(crate::sym!("values")).map(Value::view)
                                {
                                    for v in seeded.iter() {
                                        self.call_supply_tap(body_cb.clone(), vec![v.clone()])?;
                                    }
                                }
                                // ADR-0031: the tap's `quit =>` is registered
                                // once on `emitter_supplier_id` above, not
                                // per-source here — this supplier_id is the
                                // whenever's own QUIT phaser home (below), a
                                // different concern.
                                // Register the whenever's own QUIT phaser
                                // callbacks (arr[3]) as whenever-quit handlers.
                                // On quit they run before the downstream quit
                                // handler; if one handles the exception the
                                // supply completes with done instead of quit.
                                if let ValueView::Array(quit_arr, ..) = arr[3].view() {
                                    for qcb in quit_arr.iter() {
                                        register_supplier_whenever_quit_callback(
                                            supplier_id,
                                            qcb.clone(),
                                        );
                                    }
                                }
                                // This source's `.on-close` callbacks run when
                                // this `whenever` ends, or when the block does:
                                // a tap close, a quit or a `done`. Each path
                                // takes them, so they run once (#10833).
                                if let Some(cid) = close_supplier_id
                                    && let Some(ValueView::Array(cbs, ..)) = inner_attrs
                                        .as_map()
                                        .get(crate::sym!("on_close_callbacks"))
                                        .map(Value::view)
                                {
                                    for cb in cbs.iter() {
                                        register_whenever_closer(
                                            cid,
                                            arr[4].as_int().unwrap_or_default() as u64,
                                            cb.clone(),
                                        );
                                    }
                                }
                                // The end marker runs the LAST phasers first
                                // (their `emit` routes to the supply block's
                                // emitter just like the body's), then the group
                                // marker, so the block's done only fires when ALL
                                // whenevers complete.
                                register_supplier_done_callback(supplier_id, end_marker);
                                // A Supplier::Preserving source that already
                                // finished hands its terminal event to this
                                // subscription along with the backlog above: no
                                // future `done` will ever run the callbacks just
                                // registered, so run them now.
                                if inner_attrs.as_map().contains_key(crate::sym!("preserving"))
                                    && supplier_snapshot(supplier_id).1
                                    && supplier_take_preserved_terminal(supplier_id)
                                {
                                    for done_cb in take_supplier_done_callbacks(supplier_id) {
                                        if self
                                            .invoke_done_callback_or_quit(done_cb, supplier_id)?
                                        {
                                            break;
                                        }
                                    }
                                }
                            } else if let ValueView::Instance {
                                attributes: inner_attrs,
                                ..
                            } = inner_supply.view()
                                && let Some(chan_sid) = {
                                    crate::runtime::builtins_system_async::rearm_signal_supply(
                                        &inner_attrs.as_map(),
                                    );
                                    resolve_tap_channel_supply_id(&inner_attrs.as_map())
                                }
                                && let Some(rx) = take_supply_channel(chan_sid)
                            {
                                // Live channel-backed whenever source (e.g.
                                // `whenever IO::Socket::Async.listen(...)` inside a
                                // supply block). The react event loop drains such
                                // channels itself; a bare `.tap` has no loop, so
                                // drive the whenever body from a worker thread. The
                                // body's `$emitter.emit(...)` dispatches through the
                                // emitter supplier's registered taps, which is how
                                // emitted values reach `tap_cb` from that thread.
                                if !outer_tap_registered
                                    && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                                {
                                    crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                        &attrs,
                                        emitter_supplier_id,
                                        &tap_cb,
                                        delay_seconds,
                                    );
                                    outer_tap_registered = true;
                                    if let Some(tid) = last_supplier_tap_id(emitter_supplier_id) {
                                        upstream_taps.push(Value::array(vec![
                                            Value::int(emitter_supplier_id as i64),
                                            Value::int(tid as i64),
                                        ]));
                                    }
                                }
                                // ADR-0031: `quit =>` is already registered
                                // once on `emitter_supplier_id` above; no
                                // per-branch registration needed here.
                                // Point the outer Tap at the OS listener so
                                // `$tap.close` stops listening (Raku closes the
                                // upstream source when the downstream tap closes).
                                if let Some(lid) = inner_attrs.as_map().get(crate::sym!("listener-id")) {
                                    tap_handle_attrs.insert("listener-id".to_string(), lid.clone());
                                }
                                // This source keeps the enclosing supply open
                                // until the channel signals Done (it is counted in
                                // `whenever_supplier_count`), so hand the reader
                                // thread this whenever's LAST phasers plus the
                                // done-group marker: when the channel closes they
                                // fire, exactly as the supplier-backed and chained
                                // on-demand sources do.
                                let end_cbs =
                                    crate::runtime::react_whenever::value_array_items(&arr[2])
                                        .unwrap_or_default();
                                let markers = done_group_marker.iter().cloned().collect();
                                let (body_cb, end_marker) =
                                    crate::runtime::whenever_end::stamp_whenever_end(
                                        &body_cb,
                                        arr[4].as_int().unwrap_or_default() as u64,
                                        end_cbs,
                                        markers,
                                    );
                                let driver = self.fork_for_callback();
                                let close_flag = rx.close_flag();
                                let close_id = register_act_loop_close(close_flag.clone());
                                act_loop_close_ids.push(Value::int(close_id as i64));
                                let inner_attrs_map = inner_attrs.as_map();
                                let is_lines = matches!(
                                    inner_attrs_map.get("is_lines").map(Value::view),
                                    Some(ValueView::Bool(true))
                                );
                                let line_chomp = inner_attrs_map
                                    .get("line_chomp")
                                    .map(Value::truthy)
                                    .unwrap_or(true);
                                let head_limit = inner_attrs_map
                                    .get("head_limit")
                                    .and_then(Value::as_int)
                                    .map(|limit| limit.max(0) as usize);
                                // Event-driven whenever-source reader (#12892):
                                // lives until the channel closes (or the Tap is
                                // closed via the flag). Held while a declaration
                                // the tap callback captures is in flight
                                // (`decl_gate`).
                                crate::runtime::native_methods::ActLoop {
                                    done_cb: Some(end_marker),
                                    close: Some((close_id, close_flag)),
                                    is_lines,
                                    line_chomp,
                                    head_limit,
                                    // `body_cb` is the enclosing `supply { }`
                                    // block's own `whenever` body: producer
                                    // code, so a failure in it quits this
                                    // supply through its emitter (#8185).
                                    producer_supplier_id: Some(emitter_supplier_id),
                                    ..crate::runtime::native_methods::ActLoop::new(driver, body_cb)
                                }
                                .start(rx, Some(&tap_cb));
                            } else if let ValueView::Instance {
                                attributes: inner_attrs,
                                ..
                            } = inner_supply.view()
                                && inner_attrs.as_map().contains_key(crate::sym!("on_demand_callback"))
                            {
                                // On-demand whenever source: chain a REAL tap so
                                // liveness propagates. Materializing the source
                                // into a snapshot (the old cold replay) treated a
                                // pipeline whose BOTTOM source is a live Supplier
                                // as finite — zero buffered values, so the body
                                // never ran and its LAST phaser fired immediately
                                // (Cro::ConnectionManager's per-connection
                                // pipeline emitted '(closed)' before any message
                                // could flow). A genuinely finite source replays
                                // synchronously through the chained tap and then
                                // fires the LAST phasers via its done callback.
                                // Register the outer tap on the emitter FIRST so
                                // the body's `$emitter.emit` dispatches live.
                                if !outer_tap_registered
                                    && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                                {
                                    crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                        &attrs,
                                        emitter_supplier_id,
                                        &tap_cb,
                                        delay_seconds,
                                    );
                                    outer_tap_registered = true;
                                    if let Some(tid) = last_supplier_tap_id(emitter_supplier_id) {
                                        upstream_taps.push(Value::array(vec![
                                            Value::int(emitter_supplier_id as i64),
                                            Value::int(tid as i64),
                                        ]));
                                    }
                                }
                                let last_cbs = crate::runtime::react_whenever::value_array_items(&arr[2]).unwrap_or_default();
                                let quit_cbs = crate::runtime::react_whenever::value_array_items(&arr[3]).unwrap_or_default();
                                // The inner tap's done fires this whenever's LAST
                                // phasers AND decrements the enclosing supply's
                                // done group (this source counts toward
                                // `whenever_supplier_count`), so the outer done
                                // only fires when every source completes — and a
                                // live chained pipeline keeps the supply open.
                                let end_cbs = last_cbs;
                                let markers = done_group_marker.iter().cloned().collect();
                                let (body_cb, end_marker) =
                                    crate::runtime::whenever_end::stamp_whenever_end(
                                        &body_cb,
                                        arr[4].as_int().unwrap_or_default() as u64,
                                        end_cbs,
                                        markers,
                                    );
                                let mut tap_args = vec![
                                    body_cb,
                                    Value::pair("done".to_string(), end_marker.clone()),
                                ];
                                // The inner tap's quit is registered
                                // UNCONDITIONALLY, exactly like `done_chain`
                                // above: an unhandled quit from a chained
                                // on-demand source terminates the enclosing
                                // supply block, whether or not this
                                // `whenever` declared a `QUIT` phaser of its
                                // own. Passing only `quit_cbs.first()` (the
                                // phaser, when there was one) left a block
                                // with no `QUIT` phaser with no quit route at
                                // all, so a quit two or more levels down was
                                // silently swallowed and the pipeline never
                                // completed at all. The forwarder carries the
                                // phasers and this block's emitter, so it can
                                // run the full `QuitOutcome` protocol before
                                // deciding between done and quit — see
                                // `native_methods::supply_quit_forwarder`.
                                tap_args.push(Value::pair(
                                    "quit".to_string(),
                                    Self::build_supply_quit_forwarder(
                                        emitter_supplier_id,
                                        quit_cbs,
                                        end_marker.clone(),
                                    ),
                                ));
                                // The inner Tap is threaded into the outer Tap
                                // handle (`upstream_taps`) so closing the outer
                                // tap tears down a still-live inner pipeline.
                                match self.call_method_with_values(
                                    inner_supply.clone(),
                                    "tap",
                                    tap_args,
                                ) {
                                    Ok(inner_tap) => {
                                        register_whenever_tap(
                                            emitter_supplier_id,
                                            arr[4].as_int().unwrap_or_default() as u64,
                                            &inner_tap,
                                        );
                                        if matches!(inner_tap.view(), ValueView::Instance { .. }) {
                                            upstream_taps.push(inner_tap);
                                        }
                                    }
                                    Err(err) => {
                                        let reason =
                                            err.exception.as_deref().cloned().unwrap_or_else(
                                                || Value::str(err.message.to_string()),
                                            );
                                        self.close_opening_block(emitter_supplier_id, &upstream_taps)?;
                                        if let Some(ref qf) = quit_cb {
                                            self.call_block_quit_handler(close_supplier_id, qf.clone(), reason)?;
                                        } else {
                                            return Err(Self::runtime_error_from_supply_reason(
                                                reason,
                                            ));
                                        }
                                        return Ok((
                                            Value::make_instance(
                                                crate::sym!("Tap"),
                                                HashMap::new(),
                                            ),
                                            attrs,
                                        ));
                                    }
                                }
                            } else {
                                // Cold (supplier-less, non-on-demand) whenever
                                // source: replay it synchronously, capturing the
                                // body's emissions so they reach the tap subscriber
                                // (and do_callbacks) via plain_values below, in
                                // source order. Before this the body's
                                // `$emitter.emit` had no registered tap and the
                                // values were silently dropped. When a preceding
                                // supplier-backed whenever already registered the
                                // outer tap on the emitter, the emissions were
                                // dispatched live during the replay, so the
                                // captured copies are discarded.
                                // The outer tap comes first, so what the body emits
                                // arrives before its LAST phasers run.
                                if !outer_tap_registered
                                    && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                                {
                                    crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                        &attrs,
                                        emitter_supplier_id,
                                        &tap_cb,
                                        delay_seconds,
                                    );
                                    outer_tap_registered = true;
                                    if let Some(tid) = last_supplier_tap_id(emitter_supplier_id) {
                                        upstream_taps.push(Value::array(vec![
                                            Value::int(emitter_supplier_id as i64),
                                            Value::int(tid as i64),
                                        ]));
                                    }
                                }
                                let last_cbs = crate::runtime::react_whenever::value_array_items(&arr[2]).unwrap_or_default();
                                let quit_cbs = crate::runtime::react_whenever::value_array_items(&arr[3]).unwrap_or_default();
                                // ADR-0031 Decision B (Slice 2): materialize
                                // this cold, static inner source via
                                // `supply_get_values` instead of the retired
                                // `replay_cold_whenever_capture`'s own pull.
                                // `inner_supply` is known non-on-demand here
                                // (the preceding branches already claimed a
                                // channel/supplier-backed/on-demand source),
                                // so `supply_get_values` takes its
                                // plain-values fast path — no tap-and-drain
                                // call, matching the old cost.
                                let (values, initial_quit) = match inner_supply.view() {
                                    ValueView::Instance { attributes, .. } => {
                                        let inner_map = attributes.as_map();
                                        match self.supply_get_values(&inner_map) {
                                            // A materialized supply that ends in a
                                            // quit replays its values, then quits
                                            // (the QUIT phaser sees the reason).
                                            Ok(items) => (items, inner_map.get("quit_reason").cloned()),
                                            Err(err) => (
                                                Vec::new(),
                                                Some(
                                                    err.exception
                                                        .as_deref()
                                                        .cloned()
                                                        .unwrap_or_else(|| {
                                                            Value::str(err.message.to_string())
                                                        }),
                                                ),
                                            ),
                                        }
                                    }
                                    _ => (Vec::new(), None),
                                };
                                let (mut captured, unhandled_quit, completed) = self
                                    .drive_whenever_body_over_values(
                                        values,
                                        initial_quit,
                                        &body_cb,
                                        &last_cbs,
                                        &quit_cbs,
                                    )?;
                                // The replay was this tap's whole life: it is
                                // closed now, so the source's `.on-close`
                                // callbacks run (#21768).
                                if let ValueView::Instance { attributes, .. } = inner_supply.view() {
                                    replayed_close_cbs.extend(
                                        Self::extract_supply_on_close_callbacks(
                                            &attributes.as_map(),
                                        ),
                                    );
                                }
                                if !outer_tap_registered {
                                    plain_values.append(&mut captured);
                                }
                                supply_completed |= completed;
                                // The body died (or its source quit) with no
                                // QUIT phaser handling it: the block quits.
                                // What it emitted before is delivered first,
                                // as in rakudo, so the quit is reported by the
                                // common end-of-tap path below, after the
                                // plain values (#20888). The block ends here:
                                // none of its later sources is subscribed.
                                if let Some(reason) = unhandled_quit {
                                    on_demand_quit = Some(reason);
                                    on_demand_quit_err = None;
                                    supply_completed = true;
                                }
                            }
                        } else if !prewired && !(shared_on_demand && outer_tap_registered) {
                            plain_values.push(item.clone());
                        }
                    }
                    if !supply_completed {
                        let nested = self.run_setup_queue(setup_queue)?;
                        if !outer_tap_registered {
                            plain_values.extend(nested);
                        }
                    }
                    // Every rewritten `whenever <Promise>` source now has its
                    // body registered as a tap on its stand-in supplier, so the
                    // promises can be armed without racing the registration.
                    promise_arms.append(
                        &mut self
                            .async_state
                            .pending_promise_whenever_arms
                            .split_off(arms_before),
                    );
                    self.arm_promise_whenevers(promise_arms);
                    // The replayed taps closed while the body ran; their
                    // `.on-close` callbacks run now that its sibling
                    // `whenever`s are tapped, so a callback that emits to one
                    // of them (FireFly's SSE end signal) is seen.
                    for cb in replayed_close_cbs {
                        self.call_supply_callback(cb, Vec::new())?;
                    }
                    let whenever_ran_done =
                        supplier_done_call_count(emitter_supplier_id) > emitter_done_calls_before;
                    let body_done = body_done || whenever_ran_done;
                    if setup_member
                        && !body_done
                        && !supply_completed
                        && let Some(marker) = done_group_marker.clone()
                    {
                        self.invoke_done_callback(marker)?;
                    }
                    if opening_member && let Some(gid) = done_group_id {
                        if body_done
                            || supply_completed
                            || crate::runtime::native_methods::whenever_done_group_is_at_last(gid)
                        {
                            // No live source was opened: the block ends here.
                            crate::runtime::native_methods::whenever_done_group_discard(gid);
                            done_group_marker = None;
                            // A tap that is a `whenever` of the outer block hears
                            // of the end once its block's turn comes.
                            block_ended = Some(
                                body_done
                                    || crate::runtime::native_methods::supplier_closes_first(emitter_supplier_id)
                                    || done_cb.as_ref().is_some_and(crate::runtime::whenever_end::is_whenever_end),
                            );
                        } else {
                            whenever_supplier_count = 1;
                            block_ended = None;
                            opened_marker = done_group_marker.clone();
                        }
                    }
                    // A `done` that terminates the whole supply (an explicit
                    // `done` in the block body, or a `done` inside a whenever
                    // body) fires the block's close callbacks (its CLOSE
                    // phasers and its whenever sources' on-close) plus the
                    // downstream done. If the body itself ran `done`, complete
                    // now; otherwise register the marker so a later `done`
                    // inside a whenever body (via the emitter's done) fires it.
                    // Only whenever-backed supplies need this completion path;
                    // a cold supply's done callback is handled below as usual.
                    if whenever_supplier_count > 0 {
                        let complete_marker = crate::runtime::native_supply_methods::make_on_demand_complete_marker(
                            done_cb.clone(),
                            emitter_supplier_id,
                            upstream_taps.clone(),
                        );
                        if body_done {
                            self.invoke_done_callback(complete_marker)?;
                        } else if !(shared_on_demand && done_group_marker.is_some()) {
                            register_supplier_done_callback(emitter_supplier_id, complete_marker);
                            // A body died while the sources were being tapped.
                            // The live sources beside it are closed.
                            if on_demand_quit.is_some()
                                || supplier_block_is_closed(emitter_supplier_id)
                            {
                                self.tear_down_quit_block(emitter_supplier_id)?;
                            }
                        }
                    }
                    // `Supply.on-demand(&producer)` completes only when the
                    // producer calls `done` (or quits), unlike a `supply { }`
                    // block, which is done once its body and its `whenever`s
                    // finish. A producer that returned without either emits
                    // later (from a timer tap, a `start` block, ...): subscribe
                    // this tap to its emitter and defer `done` to it.
                    // An emitter another thread has finished already takes the
                    // same road: its history is still owed to the tap, and its
                    // `done` runs as soon as it is registered.
                    let (_, _, emitter_quit) = supplier_snapshot(emitter_supplier_id);
                    if !is_block_body
                        && !shared_on_demand
                        && whenever_supplier_count == 0
                        && !body_done
                        && emitter_quit.is_none()
                        && on_demand_quit.is_none()
                    {
                        if !outer_tap_registered && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                            // The producer returned before emitting (a derive
                            // shim), so another thread may already have emitted
                            // while no tap listened. Deliver that history to the
                            // tap first, and register the tap only once the
                            // history is drained, the check and the registration
                            // being one step against every emit (`emit_gate`): a
                            // value lands either in the history delivered here
                            // or in the registered tap, never in neither, and
                            // never live before an older one (#17167).
                            let replay_do_cbs = supply_do_callbacks(&attrs);
                            let replay_throttle = supply_throttle_limit(&attrs);
                            let mut replayed = streamed;
                            let mut registered = false;
                            loop {
                                let missed: Vec<Value> = {
                                    let _gate = emit_gate();
                                    let (history, _, _) = supplier_snapshot(emitter_supplier_id);
                                    if history.len() <= replayed {
                                        crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                            &attrs,
                                            emitter_supplier_id,
                                            &tap_cb,
                                            delay_seconds,
                                        );
                                        registered = true;
                                        break;
                                    }
                                    history.into_iter().skip(replayed).collect()
                                };
                                let mut stop = false;
                                for (idx, v) in missed.iter().enumerate() {
                                    match self.deliver_tap_value(
                                        &tap_cb,
                                        &replay_do_cbs,
                                        delay_seconds,
                                        replay_throttle,
                                        replayed + idx,
                                        v,
                                    )? {
                                        TapStep::Continue => {}
                                        TapStep::Stop => {
                                            stop = true;
                                            break;
                                        }
                                    }
                                }
                                replayed += missed.len();
                                if stop {
                                    break;
                                }
                            }
                            outer_tap_registered = registered;
                            if registered
                                && let Some(tid) = last_supplier_tap_id(emitter_supplier_id)
                            {
                                upstream_taps.push(Value::array(vec![
                                    Value::int(emitter_supplier_id as i64),
                                    Value::int(tid as i64),
                                ]));
                            }
                        }
                        producer_done_supplier = Some(emitter_supplier_id);
                    }
                    // The tapped on-demand supply's own `closing => { ... }`
                    // callbacks (stored on the Supply as `on_close_callbacks`) fire
                    // when it closes. A synchronous body that already ran `done`
                    // fires them now; an async body (e.g. `start { emit; done }`)
                    // registers them to fire when the emitter later signals `done`,
                    // and — since a plain async body registers no inner whenever —
                    // the outer tap must also be registered on the emitter so the
                    // thread's `emit`s reach the tap subscriber.
                    let own_close_cbs: Vec<Value> =
                        match attrs.get("on_close_callbacks").map(Value::view) {
                            Some(ValueView::Array(cbs, ..)) => cbs.to_vec(),
                            _ => Vec::new(),
                        };
                    if !own_close_cbs.is_empty() {
                        let (_, emitter_done, _) = supplier_snapshot(emitter_supplier_id);
                        if self.async_state.react_active > 0 {
                            // Tapped by a nested `whenever` while a react drive
                            // loop is running (`whenever $outer { whenever $sod {} }`).
                            // Fire the `closing => { ... }` callbacks on the main
                            // react thread so a write to a captured react-block
                            // lexical is not lost on an async `start { emit; done }`
                            // body's worker thread.
                            if body_done {
                                // Synchronous body already closed: fire now.
                                for cb in &own_close_cbs {
                                    let _ = self.call_sub_value(cb.clone(), vec![]);
                                }
                            } else if let Some(p) = close_done_promise {
                                // Async body: the drive loop fires the callbacks
                                // once the emitter's done-signal promise resolves.
                                // Wake the loop when that happens so it doesn't
                                // wait out its idle cap to notice.
                                if let Some(w) = &self.async_state.current_react_waker {
                                    let w = w.clone();
                                    let _ = p.on_resolve(Box::new(move |_, _, _, _| w.notify()));
                                }
                                self.async_state.pending_tap_closes.push((p, own_close_cbs));
                                if !outer_tap_registered
                                    && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb)
                                {
                                    crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                        &attrs,
                                        emitter_supplier_id,
                                        &tap_cb,
                                        delay_seconds,
                                    );
                                }
                            }
                        } else if body_done || emitter_done {
                            for cb in &own_close_cbs {
                                self.call_sub_value(cb.clone(), vec![])?;
                            }
                        } else {
                            for cb in &own_close_cbs {
                                // Before the CLOSE phasers, as in rakudo.
                                register_whenever_closer(emitter_supplier_id, 0, cb.clone());
                            }
                            if !outer_tap_registered && crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                                crate::runtime::native_supply_methods::register_outer_tap_with_do_callbacks(
                                    &attrs,
                                    emitter_supplier_id,
                                    &tap_cb,
                                    delay_seconds,
                                );
                            }
                            self.register_or_run_done_callback(
                                emitter_supplier_id,
                                crate::runtime::native_supply_methods::make_supply_close_marker(emitter_supplier_id),
                            )?;
                        }
                    }
                    plain_values
                } else if shared_on_demand {
                    Vec::new()
                } else if has_unique {
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                        let pushed = attrs
                            .get_mut("taps")
                            .and_then(|v| {
                                v.with_array_mut(|items, _| {
                                    crate::gc::Gc::make_mut(items).push(tap_cb.clone());
                                })
                            })
                            .is_some();
                        if !pushed {
                            attrs.insert("taps".to_string(), Value::array(vec![tap_cb.clone()]));
                        }
                    }
                    // For unique supplier-backed supplies, replay already-emitted
                    // values through the unique filter at tap-time. This handles
                    // the case where emissions happen before the tap is registered
                    // (e.g., tap-ok's :after-tap evaluation order).
                    if let Some(ValueView::Int(supplier_id)) =
                        attrs.get("supplier_id").map(Value::view)
                    {
                        let (emitted, _done, _quit) = supplier_snapshot(supplier_id as u64);
                        let as_fn = attrs.get("unique_as").cloned();
                        let with_fn = attrs.get("unique_with").cloned();
                        let expires_secs = attrs.get("unique_expires").map(|v| v.to_f64());
                        let mut seen_keys: Vec<(Value, crate::thread_compat::Instant)> = Vec::new();
                        let mut unique_items: Vec<Value> = Vec::new();
                        let now = crate::thread_compat::Instant::now();
                        for item in emitted {
                            // Expire old seen values if :expires is set
                            if let Some(expire_secs) = expires_secs {
                                seen_keys.retain(|(_, ts)| {
                                    now.duration_since(*ts).as_secs_f64() < expire_secs
                                });
                            }
                            let key = if let Some(ref func) = as_fn {
                                self.call_supply_callback(func.clone(), vec![item.clone()])?
                            } else {
                                item.clone()
                            };
                            let mut duplicate = false;
                            for (seen, _) in &seen_keys {
                                let is_same = if let Some(ref func) = with_fn {
                                    self.call_supply_callback(
                                        func.clone(),
                                        vec![key.clone(), seen.clone()])?
                                    .truthy()
                                } else {
                                    values_identical(seen, &key)
                                };
                                if is_same {
                                    duplicate = true;
                                    break;
                                }
                            }
                            if !duplicate {
                                seen_keys.push((key.clone(), now));
                                unique_items.push(item);
                                // Also mark as seen in the global unique filter state
                                // so future real-time emissions know about these
                                let sid = supplier_id as u64;
                                let tap_count = supplier_tap_count(sid);
                                if tap_count > 0 {
                                    supplier_unique_mark_seen(sid, tap_count - 1, key);
                                }
                            }
                        }
                        unique_items
                    } else {
                        Vec::new()
                    }
                } else {
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                        let pushed = attrs
                            .get_mut("taps")
                            .and_then(|v| {
                                v.with_array_mut(|items, _| {
                                    crate::gc::Gc::make_mut(items).push(tap_cb.clone());
                                })
                            })
                            .is_some();
                        if !pushed {
                            attrs.insert("taps".to_string(), Value::array(vec![tap_cb.clone()]));
                        }
                    }
                    if let Some(ValueView::Int(supplier_id)) =
                        attrs.get("supplier_id").map(Value::view)
                    {
                        let is_live = matches!(
                            attrs.get("live").map(Value::view),
                            Some(ValueView::Bool(true))
                        );
                        // Supplier::Preserving: replay the backlog buffered while
                        // no tap listened, exactly once. This is checked before
                        // `live`, because a preserving supplier that is already
                        // `done` yields a non-live Supply whose backlog must
                        // still reach this tap — and only the *un-replayed* part
                        // of it, so a second tap gets nothing.
                        if attrs.contains_key("preserving") {
                            if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) && !preserved_replayed {
                                supplier_take_preserved_backlog(supplier_id as u64)
                            } else {
                                Vec::new()
                            }
                        } else if is_live {
                            Vec::new()
                        } else {
                            let (snap_values, _, _) = supplier_snapshot(supplier_id as u64);
                            if !snap_values.is_empty() {
                                snap_values
                            } else if let Some(ValueView::Array(values, ..)) =
                                attrs.get("values").map(Value::view)
                            {
                                values.to_vec()
                            } else {
                                Vec::new()
                            }
                        }
                    } else if let Some(ValueView::Array(values, ..)) =
                        attrs.get("values").map(Value::view)
                    {
                        values.to_vec()
                    } else {
                        Vec::new()
                    }
                };

                // Call do_callbacks and tap callback for each value
                if !tap_stopped {
                    let do_cbs = supply_do_callbacks(&attrs);
                    let throttle_limit = supply_throttle_limit(&attrs);
                    for (idx, v) in values.iter().enumerate() {
                        match self.deliver_tap_value(
                            &tap_cb,
                            &do_cbs,
                            delay_seconds,
                            throttle_limit,
                            streamed + idx,
                            v,
                        )? {
                            TapStep::Continue => {}
                            TapStep::Stop => break,
                        }
                    }
                }

                // The tap callback is an immediately-invoked closure run on this
                // thread, so escape analysis never boxes the outer lexicals it
                // captures-and-writes (`$min`/`$max`/`$before` in the throttle
                // timing tests). Record its captured-outer writes so the enclosing
                // `.tap` call site drains them back into the caller's locals
                // (mirrors the lazy-map / gather / cross-shortcircuit carriers) —
                // without this they are lost once the blanket reconcile is removed
                // (docs/captured-outer-cell-sharing.md §7.2).
                if let ValueView::Sub(data) = tap_cb.view()
                    && let Some(code) = data.compiled_code.clone()
                {
                    self.coherence.record_eager_block_free_var_writeback(&code, &data.params);
                }

                // Rakudo tears a block down before it reports a `done` the
                // body sent, or a `die`, but after its implicit end's `done`.
                if let Some(cid) = close_supplier_id
                    && (block_ended == Some(true) || on_demand_quit.is_some())
                {
                    self.run_supply_close_callbacks(cid)?;
                }
                // A block terminates once: a `whenever` source that quit it
                // already (`forward_quit_to_supply_emitter`) wins over a later
                // die of the body.
                let on_demand_quit = on_demand_quit.filter(|_| {
                    close_supplier_id.is_none_or(
                        crate::runtime::native_methods::supplier_mark_block_terminated,
                    )
                });
                if let Some(quit_reason) = on_demand_quit {
                    if let Some(quit_fn) = quit_cb {
                        match self.call_supply_quit_handler(quit_fn, quit_reason) {
                            Err(err) if !(producer_says_quit && err.control.is_none()) => {
                                return Err(err);
                            }
                            _ => {}
                        }
                        // Dispatching the quit callback clears
                        // `pending_rw_writeback_sources`
                        // (call_compiled_closure_with_topic), which drops the tap
                        // callback's captured-outer writes recorded above. Re-record
                        // them after the handler so the enclosing `.tap` call site
                        // still drains the tap block's scalar writes (e.g.
                        // `$emits-run++` in `supply { emit ...; die }`).
                        if let ValueView::Sub(data) = tap_cb.view()
                            && let Some(code) = data.compiled_code.clone()
                        {
                            self.coherence.record_eager_block_free_var_writeback(&code, &data.params);
                        }
                    } else if shared_on_demand && let Some(sid) = supplier_id_from_attrs(&attrs) {
                        // `.share` starting the block with no consumer yet:
                        // raku's share taps with `quit => { $sup.quit(...) }`,
                        // so the failure quits the shared supplier instead of
                        // throwing out of `.share`.
                        supplier_quit(sid, quit_reason);
                    } else if !producer_says_quit {
                        return Err(on_demand_quit_err
                            .unwrap_or_else(|| Self::runtime_error_from_supply_reason(quit_reason)));
                    }
                    let tap_instance = Value::make_instance(crate::sym!("Tap"), HashMap::new());
                    return Ok((tap_instance, attrs));
                }

                // Call done callback after all values emitted
                if let Some(done_fn) = done_cb {
                    if let Some(sid) = producer_done_supplier {
                        self.register_or_run_done_callback(sid, done_fn)?;
                    } else if let Some(ValueView::Int(supplier_id)) =
                        attrs.get("supplier_id").map(Value::view)
                    {
                        // Check both the attribute and the global supplier state
                        let supplier_is_done = attrs
                            .get("supplier_done")
                            .map(Value::truthy)
                            .unwrap_or(false)
                            || {
                                let (_, done, _) = supplier_snapshot(supplier_id as u64);
                                done
                            };
                        if supplier_is_done {
                            // A Supplier::Preserving that finished before anyone
                            // tapped it hands its terminal event to exactly one
                            // later tap, just like the buffered values; taps
                            // after that see nothing at all.
                            if !attrs.contains_key("preserving")
                                || supplier_take_preserved_terminal(supplier_id as u64)
                            {
                                // `done_fn` may be a marker/chain when this tap is
                                // the chained inner tap of an enclosing whenever.
                                self.invoke_done_callback(done_fn)?;
                            }
                        } else if !(shared_on_demand && done_group_marker.is_some()) {
                            tap_handle_attrs.insert("done_callback".to_string(), done_fn.clone());
                            register_supplier_done_callback(supplier_id as u64, done_fn);
                        }
                    } else if done_group_marker.is_none() {
                        // Only call done immediately when there are no
                        // whenever subscriptions tracking done via the group
                        // mechanism. Cold whenevers complete synchronously,
                        // so done can fire immediately in that case.
                        match self.invoke_done_callback(done_fn) {
                            Err(err) if !(producer_says_done && err.control.is_none()) => {
                                return Err(err);
                            }
                            _ => {}
                        }
                    }
                }
                if let Some(marker) = opened_marker {
                    self.invoke_done_callback(marker)?;
                }
                if let Some(cid) = close_supplier_id
                    && block_ended == Some(false)
                {
                    self.run_supply_close_callbacks(cid)?;
                }
                if let Some(quit_fn) = quit_cb {
                    if let Some(ValueView::Int(supplier_id)) =
                        attrs.get("supplier_id").map(Value::view)
                    {
                        let (_, _, quit_reason) = supplier_snapshot(supplier_id as u64);
                        if let Some(reason) = quit_reason {
                            self.call_supply_quit_handler(quit_fn, reason)?;
                        } else {
                            tap_handle_attrs.insert("quit_callback".to_string(), quit_fn.clone());
                            register_supplier_quit_callback(supplier_id as u64, quit_fn);
                        }
                    } else if let Some(reason) = attrs.get("quit_reason").cloned() {
                        self.call_supply_quit_handler(quit_fn, reason)?;
                    }
                } else if throws_quit
                    && let Some(supplier_id) = supplier_id_from_attrs(&attrs)
                {
                    if let Some(reason) = supplier_snapshot(supplier_id).2 {
                        // Only a preserving supplier still hands over a quit
                        // from before the tap, and to one tap.
                        if attrs.contains_key("preserving")
                            && supplier_take_preserved_terminal(supplier_id)
                        {
                            return Err(Self::runtime_error_from_supply_reason(reason));
                        }
                    } else {
                        let handler = Self::unhandled_quit_handler();
                        tap_handle_attrs.insert("quit_callback".to_string(), handler.clone());
                        register_supplier_quit_callback(supplier_id, handler);
                    }
                } else if throws_quit
                    && attrs.contains_key("quit_throws")
                    && let Some(reason) = attrs.get("quit_reason").cloned()
                {
                    return Err(Self::runtime_error_from_supply_reason(reason));
                }
                // A `.share`d block belongs to the share, not to whichever tap
                // happened to start it: raku's `Supply.share` taps its source
                // once and never closes that tap, so closing one consumer
                // (even the last) only drops that consumer's own subscription
                // on the shared supplier -- the block's `whenever`s, CLOSE
                // phasers and act-loop workers keep running for every other
                // tap (issue #10831). Handing the teardown to the starting
                // tap's handle let its `.close` silence all the others.
                if shared_on_demand {
                    close_supplier_id = None;
                    upstream_taps.clear();
                    act_loop_close_ids.clear();
                }
                if let Some(cid) = close_supplier_id {
                    tap_handle_attrs
                        .insert("close_supplier_id".to_string(), Value::int(cid as i64));
                }
                if !upstream_taps.is_empty() {
                    tap_handle_attrs
                        .insert("upstream_taps".to_string(), Value::array(upstream_taps));
                }
                if !act_loop_close_ids.is_empty() {
                    tap_handle_attrs.insert(
                        "act_loop_close_ids".to_string(),
                        Value::array(act_loop_close_ids),
                    );
                }
                if let Some(pump_id) = scheduled_pump_id {
                    tap_handle_attrs.insert("pump_id".to_string(), Value::int(pump_id as i64));
                }
                // The values of a static supply were all delivered above, and
                // nothing else is left to run its `.on-close` callbacks.
                if attrs.contains_key("values")
                    && !["supplier_id", "supply_id", "on_demand_callback"]
                        .iter()
                        .any(|key| attrs.contains_key(*key))
                    && let Some(callbacks) = attrs.get("on_close_callbacks")
                {
                    tap_handle_attrs.insert(
                        crate::runtime::native_ctor::TAP_ON_CLOSE.to_string(),
                        callbacks.clone(),
                    );
                }
                let tap_instance = Value::make_instance(crate::sym!("Tap"), tap_handle_attrs);
                Ok((tap_instance, attrs))
            }
            "on-close" => {
                let close_cb = args.first().cloned().unwrap_or(Value::NIL);
                let mut new_attrs = attrs.clone();
                let mut callbacks = if let Some(ValueView::Array(existing, ..)) =
                    attrs.get("on_close_callbacks").map(Value::view)
                {
                    existing.to_vec()
                } else {
                    Vec::new()
                };
                callbacks.push(close_cb);
                new_attrs.insert("on_close_callbacks".to_string(), Value::array(callbacks));
                Ok((
                    Value::make_instance(crate::sym!("Supply"), new_attrs),
                    attrs,
                ))
            }
            "repeated" => {
                let as_fn = crate::runtime::call_helpers::named_value(&args, "as");
                let with_fn = crate::runtime::call_helpers::named_value(&args, "with");
                let values = match attrs.get("values").map(Value::view) {
                    Some(ValueView::Array(items, ..)) => items.to_vec(),
                    _ => Vec::new(),
                };
                let mut seen_keys: Vec<Value> = Vec::new();
                let mut result = Vec::new();
                for val in &values {
                    let key = if let Some(ref f) = as_fn {
                        self.call_supply_callback(f.clone(), vec![val.clone()])?
                    } else {
                        val.clone()
                    };
                    let found = seen_keys.iter().any(|s| {
                        if let Some(ref f) = with_fn {
                            self.call_supply_callback(f.clone(), vec![s.clone(), key.clone()])
                                .map(|v| v.truthy())
                                .unwrap_or(false)
                        } else {
                            s == &key
                        }
                    });
                    if found {
                        result.push(val.clone());
                    } else {
                        seen_keys.push(key);
                    }
                }
                let mut new_attrs = HashMap::new();
                new_attrs.insert("values".to_string(), Value::array(result));
                new_attrs.insert("taps".to_string(), Value::array(Vec::new()));
                new_attrs.insert("live".to_string(), Value::FALSE);
                Ok((
                    Value::make_instance(crate::sym!("Supply"), new_attrs),
                    attrs,
                ))
            }
            "unique" => {
                let result = self.supply_unique(&attrs, &args, false)?;
                Ok((result, attrs))
            }
            _ => Err(RuntimeError::new(format!(
                "No native mutable method '{}' on Supply",
                method
            ))),
        }
    }


    /// ADR-0028 Slice 2: classify `attrs`'s `"scheduler"` (if any, and not a
    /// `"scheduler_interval"` tick wiring — see the chokepoint comment) and
    /// substitute the emit/done/quit callbacks so delivery genuinely defers,
    /// exactly like the `"tap"|"act"` chokepoint above. Shared by that
    /// chokepoint and by the registration paths Slice 1 left bypassing it: a
    /// `whenever` on a nested on-demand source registers its body tap
    /// directly via `register_supplier_tap` rather than going through
    /// `native_supply_mut`, so it must call this itself with the *source*
    /// Supply's attrs. Returns the (possibly substituted) callbacks, the
    /// delay override, and a pump id to track for cleanup (`None` unless a
    /// `ThreadPoolScheduler` pump was actually created).
    pub(super) fn wrap_scheduled_callbacks(
        &mut self,
        attrs: &AttrMap,
        mut tap_cb: Value,
        mut done_cb: Option<Value>,
        mut quit_cb: Option<Value>,
        mut delay_seconds: f64,
    ) -> (Value, Option<Value>, Option<Value>, f64, Option<u64>) {
        let mut scheduled_pump_id: Option<u64> = None;
        if attrs.contains_key("scheduler") && !attrs.contains_key("scheduler_interval") {
            let scheduler = attrs.get("scheduler").cloned().unwrap_or(Value::NIL);
            // A scheduler may be a concrete instance (`$*SCHEDULER`) or a bare
            // type object used directly (`CurrentThreadScheduler`, undefined
            // but a legal Scheduler.cue invocant — real Raku dispatches
            // `.cue` on it as a class method).
            let class_name = match scheduler.view() {
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                ValueView::Package(sym) => Some(sym.resolve()),
                _ => None,
            };
            match class_name.as_deref() {
                // Rakudo's CurrentThreadScheduler.cue runs its block inline,
                // so synchronous delivery is already correct — no wrapping.
                Some("CurrentThreadScheduler") => {}
                Some("ThreadPoolScheduler") => {
                    let (pump_id, rx) = register_scheduled_pump();
                    let real_tap = tap_cb.clone();
                    let tap_cb_gate = tap_cb.clone();
                    let real_done = done_cb.clone();
                    let real_quit = quit_cb.clone();
                    let real_delay = delay_seconds;
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                        tap_cb = build_scheduled_pump_shim(pump_id, "emit");
                    }
                    done_cb = Some(build_scheduled_pump_shim(pump_id, "done"));
                    quit_cb = Some(build_scheduled_pump_shim(pump_id, "quit"));
                    // The tap's own `:delay` moves into the drain loop, which
                    // is where a per-event sleep belongs now — sleeping on
                    // the emitting thread is exactly the deadlock class this
                    // defers away.
                    delay_seconds = 0.0;
                    let thread_interp = self.fork_for_callback();
                    // No close flag: `Tap.close` drops the pump's sender
                    // (`drop_scheduled_pump`), so the act loop observes the
                    // disconnect and retires.
                    //
                    // `is_lines: false` — values reaching the pump are
                    // whatever the substituted shim callback forwarded, which
                    // for a `.lines` tap is already the *split* per-line
                    // values (`register_supplier_lines_tap` splits before
                    // calling the shim); re-splitting here would be wrong.
                    // Held while a declaration the tap callback captures is
                    // in flight (`decl_gate`).
                    crate::runtime::native_methods::ActLoop {
                        delay_seconds: real_delay,
                        done_cb: real_done,
                        quit_cb: real_quit,
                        ..crate::runtime::native_methods::ActLoop::new(thread_interp, real_tap)
                    }
                    .start(rx, Some(&tap_cb_gate));
                    scheduled_pump_id = Some(pump_id);
                }
                // Any other Scheduler (FakeScheduler, a user-written one):
                // its own `.cue` is the contract, honored per-event rather
                // than bypassed with a hardcoded pool submit.
                _ => {
                    if crate::runtime::native_supply_methods::supply_has_active_callback(&tap_cb) {
                        tap_cb = build_scheduled_cue_shim(
                            scheduler.clone(),
                            tap_cb.clone(),
                            "emit",
                        );
                    }
                    if let Some(real_done) = done_cb.take() {
                        done_cb = Some(build_scheduled_cue_shim(
                            scheduler.clone(),
                            real_done,
                            "done",
                        ));
                    }
                    if let Some(real_quit) = quit_cb.take() {
                        quit_cb =
                            Some(build_scheduled_cue_shim(scheduler, real_quit, "quit"));
                    }
                }
            }
        }
        (tap_cb, done_cb, quit_cb, delay_seconds, scheduled_pump_id)
    }

    /// Cue a scheduler-driven `Supply.interval`'s ticks on its Scheduler.
    ///
    /// The block handed to `.cue` is synthesized rather than parsed: its body
    /// is a call to the internal `__mutsu_interval_tick` method on a Supplier
    /// literal, so the scheduler holds an ordinary first-class `Callable` it
    /// can store and invoke whenever its clock says to (the same idiom as
    /// `promise_keeper_block` in `methods_promise_class`).
    fn cue_scheduler_interval(
        &mut self,
        scheduler: Value,
        supplier_id: u64,
        interval: f64,
        delay: f64,
    ) -> Result<(), RuntimeError> {
        let mut supplier_attrs = HashMap::new();
        supplier_attrs.insert("supplier_id".to_string(), Value::int(supplier_id as i64));
        let supplier = Value::make_instance(crate::sym!("Supplier"), supplier_attrs);
        let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::MethodCall {
            target: Box::new(crate::ast::Expr::Host(crate::ast::HostValue::new(supplier))),
            name: crate::sym!("__mutsu_interval_tick"),
            args: Vec::new(),
            modifier: None,
            quoted: false, sugar: false,
        })];
        let tick = Value::sub_value(crate::gc::Gc::new(crate::value::SubData {
            fixtures: None,
            package: crate::sym!("GLOBAL"),
            name: crate::sym!(""),
            params: crate::value::empty_params(),
            param_defs: crate::value::empty_param_defs(),
            body: std::sync::Arc::new(body),
            is_rw: false,
            is_raw: false,
            env: crate::runtime::Env::new(),
            assumed_positional: Vec::new(),
            assumed_named: ValueMap::default(),
            id: crate::value::next_instance_id(),
            is_direct_code: false,
            is_rebuilt: false,
            loop_label: None,
            empty_sig: false,
            is_bare_block: true,
            compiled_code: None,
            compiled_fns: None,
            compiled_routine: None,
            is_decl_expr_thunk: false,
            source_line: None,
            source_file: None,
            owned_captures: Vec::new(),
            authoritative_captures: Vec::new(),
            own_cell_captures: Vec::new(),
            upvalues: Vec::new(),
            captured_fatal_mode: false,
            param_name_syms_cache: std::sync::OnceLock::new(),
            _state_scope_guard: None,
            captured_readonly: None,
            routine_cell: Default::default(),
            routine_ctx: Default::default(),
        }));
        let args = vec![
            tick,
            Value::pair("every".to_string(), Value::num(interval)),
            Value::pair("in".to_string(), Value::num(delay)),
        ];
        self.call_method_with_values(scheduler, "cue", args)?;
        Ok(())
    }






}

/// Resolve the `supply_id` whose channel should be drained for `attrs`.
/// A `.lines`/`.words`/etc. derived Supply (`native_supply_dispatch.rs`'s
/// `"lines"` arm) carries a fresh `supply_id` of its own but no channel —
/// its values still arrive on the *source* Supply's channel, referenced
/// via `parent_supply_id`. Channel lookups must follow that link or a
/// direct `.tap()` on a channel-backed `.lines` Supply silently drains
/// nothing (see
/// `todo/tickets/supply-lines-drops-channel-backed-supplies.md`).
///
/// Duplicates `vm::Interpreter::resolve_supply_channel_id` /
/// `react_died::resolve_supply_channel_id_for_react` (module-private, so
/// not reachable from here) rather than widening their visibility.
fn resolve_tap_channel_supply_id(attrs: &AttrMap) -> Option<u64> {
    if let Some(ValueView::Int(parent_id)) = attrs.get("parent_supply_id").map(Value::view) {
        return Some(parent_id as u64);
    }
    if let Some(ValueView::Int(id)) = attrs.get("supply_id").map(Value::view) {
        return Some(id as u64);
    }
    None
}

/// Build the `ThreadPoolScheduler` fork's emit/done/quit shim (ADR-0028
/// §2): a synthesized `SubData` that calls `__mutsu_scheduled_{emit,done,
/// quit}` on a literal `__ScheduledTapPump` instance carrying `pump_id`.
/// Substituted for the real callback at registration time; invoking it
/// just forwards into the pump channel and returns, so the emitting
/// thread is never blocked on the real callback's body.
pub(in crate::runtime) fn build_scheduled_pump_shim(pump_id: u64, kind: &str) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("pump_id".to_string(), Value::int(pump_id as i64));
    let instance = Value::make_instance(crate::sym!("__ScheduledTapPump"), attrs);
    build_scheduled_shim_sub(instance, scheduled_shim_method_name(kind))
}

/// Build the any-other-Scheduler fork's emit/done/quit shim (ADR-0028
/// §3): a synthesized `SubData` that calls `__mutsu_scheduled_{emit,done,
/// quit}` on a literal `__ScheduledTapPump` instance carrying the target
/// `scheduler` and the real callback. Invoking it stashes the call and
/// hands the scheduler a thunk for its own `.cue` to run whenever it
/// likes — delivery timing and ordering are then the scheduler's
/// contract, exactly like `Supply.interval`'s scheduler wiring.
pub(in crate::runtime) fn build_scheduled_cue_shim(scheduler: Value, real_cb: Value, kind: &str) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("scheduler".to_string(), scheduler);
    attrs.insert("real_cb".to_string(), real_cb);
    let instance = Value::make_instance(crate::sym!("__ScheduledTapPump"), attrs);
    build_scheduled_shim_sub(instance, scheduled_shim_method_name(kind))
}

fn scheduled_shim_method_name(kind: &str) -> &'static str {
    match kind {
        "emit" => "__mutsu_scheduled_emit",
        "done" => "__mutsu_scheduled_done",
        "quit" => "__mutsu_scheduled_quit",
        other => unreachable!("unknown scheduled-tap shim kind {other:?}"),
    }
}

/// A zero-or-one-param synthesized callable whose body is a single
/// `MethodCall` on `instance` — the same idiom as `cue_scheduler_interval`.
/// `"done"` shims take no parameter (Raku's `done()` is zero-arg); the
/// `"emit"`/`"quit"` shims take one (the emitted value / quit exception)
/// and forward it verbatim, so a single template covers both.
fn build_scheduled_shim_sub(instance: Value, method_name: &'static str) -> Value {
    crate::runtime::native_methods::native_method_shim(
        instance,
        method_name,
        method_name != "__mutsu_scheduled_done",
    )
}

/// A Supply's `.do` callbacks, run on each value before the tap.
// Cost: O(d), d = number of `do` callbacks.
pub(super) fn supply_do_callbacks(attrs: &AttrMap) -> Vec<Value> {
    match attrs.get("do_callbacks").map(Value::view) {
        Some(ValueView::Array(a, ..)) => a.to_vec(),
        _ => Vec::new(),
    }
}

/// A Supply's `.throttle` limit: values delivered per delay period.
// Cost: O(1).
pub(super) fn supply_throttle_limit(attrs: &AttrMap) -> Option<usize> {
    match attrs.get("throttle_limit").map(Value::view) {
        Some(ValueView::Int(n)) => Some(n as usize),
        _ => None,
    }
}
