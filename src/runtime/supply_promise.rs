//! Split out of native_supply_methods.rs. See that file for the shared
//! helpers and the `QuitOutcome` enum.
use super::native_methods::*;
use super::*;
use super::supply_setup_queue::{SetupEvent, SetupEventKind, wait_for_running_handler};
use super::supply_tap_stream::StreamBody;
use crate::value::AttrMap;
use crate::value::ValueMap;

impl Interpreter {
    /// Call a `whenever`/tap callback with the callback's own supply emitter
    /// made dynamically visible, so a bare `emit` inside a *sub* the callback
    /// calls reaches the right supply.
    ///
    /// A `whenever` callback carries its block's emitter explicitly, stamped on
    /// at creation time under [`Self::WHENEVER_EMITTER_ENV_KEY`]. Any other
    /// callback falls back to the `__mutsu_supply_emitter_<id>` lexical the
    /// parser binds as the on-demand body's parameter: a callback written inside
    /// a `supply` block captures it, an unrelated tap callback does not and
    /// pushes nothing. The fallback is only a guess when a callback captured
    /// more than one — the stamp is the authoritative answer.
    pub(crate) fn call_supply_tap(
        &mut self,
        tap: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A `__SupplyDoWrappedTap` marker (see `make_supply_do_wrapped_tap`)
        // bundles a `.do($cb)` source's `do_callbacks` with the real outer
        // subscriber. Run the do callbacks first — same as the synchronous
        // `plain_values` path already does — then unwrap to the real tap for
        // everything below (emitter-stamp detection needs the real Sub, not
        // this Instance marker).
        let tap = if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = tap.view()
            && class_name == crate::sym!("__SupplyDoWrappedTap")
        {
            let attrs = attributes.as_map();
            if let Some(ValueView::Array(cbs, ..)) = attrs.get("do_callbacks").map(Value::view) {
                for cb in cbs.iter().cloned().collect::<Vec<_>>() {
                    self.call_supply_callback(cb, args.clone())?;
                }
            }
            attrs.get("real_tap").cloned().unwrap_or(Value::NIL)
        } else {
            tap
        };
        if tap.as_sub().is_some_and(|data| {
            matches!(
                data.env.get("__mutsu_whenever_id").map(Value::view),
                Some(ValueView::Int(id)) if crate::runtime::native_methods::is_whenever_closed(id as u64)
            )
        }) {
            return Ok(Value::NIL);
        }
        // `(emitter, is_stamped)`: only a stamped emitter is authoritative.
        let (emitter, stamped) = Self::whenever_tap_emitter(&tap);
        if stamped
            && emitter
                .as_ref()
                .and_then(emitter_supplier_id_of)
                .is_some_and(crate::runtime::whenever_end::block_is_over)
        {
            return Ok(Value::NIL);
        }
        // Raku runs one `whenever` body of a supply block at a time, and the
        // block's `emit`s reach its tap inside that body. The emit dispatch
        // already holds the block's serialize group for a `whenever` registered
        // when the block was tapped (the group is keyed on its source supplier),
        // but a `whenever` registered later from inside a body — or one whose
        // source is another supply block's emitter — has no such entry, so its
        // body ran beside a sibling's on another thread (#11307). A stamped
        // callback names its own block, so hold that block's group (the
        // emitter's supplier id, the same group id) for the whole call.
        // Re-entrant on this thread, so the existing per-source hold nests.
        let _serialize_guard = if stamped {
            emitter
                .as_ref()
                .and_then(emitter_supplier_id_of)
                .map(crate::runtime::native_methods::acquire_supply_serialize)
        } else {
            None
        };
        let block = emitter.as_ref().filter(|_| stamped).and_then(emitter_supplier_id_of);
        let (tap, args) = match Self::wait_for_block(block, tap, args) {
            Some(call) => call,
            None => return Ok(Value::NIL),
        };
        self.run_block_handler(block, |interp| interp.call_ready_supply_tap(tap, args, emitter, stamped))
    }

    /// Queue the call of `tap`, a `whenever` body of `block`, when another
    /// handler of that block is running on this thread; the call is handed
    /// back when it can be made now.
    // Cost: O(h), h = handlers running on this thread.
    fn wait_for_block(block: Option<u64>, tap: Value, args: Vec<Value>) -> Option<(Value, Vec<Value>)> {
        let Some(emitter_id) = block else {
            return Some((tap, args));
        };
        let event = SetupEvent::Call {
            kind: SetupEventKind::Emit,
            callback: tap,
            args,
        };
        match wait_for_running_handler(emitter_id, event) {
            Err(SetupEvent::Call { callback, args, .. }) => Some((callback, args)),
            _ => None,
        }
    }

    /// The call itself of [`Self::call_supply_tap`], with the block's lock held
    /// and none of its other handlers running.
    // Cost: O(1) plus the callback.
    fn call_ready_supply_tap(
        &mut self,
        tap: Value,
        args: Vec<Value>,
        emitter: Option<Value>,
        stamped: bool,
    ) -> Result<Value, RuntimeError> {
        if let Some(ref e) = emitter {
            self.async_state.active_supply_emitters.push(e.clone());
        }
        // This function's own `match` below handles a `done`/`is_react_done()`
        // signal raised anywhere in the tap body's dynamic extent (directly or
        // via a nested sub call) — see `runtime::react_done_handler_depth`.
        let _react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        let end_marker = stamped
            .then(|| crate::runtime::whenever_end::whenever_end_marker_of(&tap))
            .flatten();
        // `next` and `last` in the body are handled below.
        let loop_handler =
            stamped.then(crate::runtime::loop_handler_depth::LoopHandlerGuard::new);
        // A `die` in the body is the supply's failure: no `CATCH` around the
        // code that emitted or tapped sees it (as in the block body below).
        let hidden_catch_handlers =
            stamped.then(|| std::mem::take(&mut self.control.catch_handlers));
        // What a `last` in the body hands to its LAST phasers.
        let topic = args.first().cloned().unwrap_or(Value::NIL);
        let res = self.call_supply_callback(tap, args);
        if let Some(handlers) = hidden_catch_handlers {
            self.control.catch_handlers = handlers;
        }
        let res = res.and_then(|value| {
            // Tap callbacks are invoked for their side effects; their return
            // value is discarded by the supply machinery.  Sink a deferred
            // map/grep Seq here so a callback such as
            // `Buf.map({ ... })` runs its body before the callback returns.
            // This is observable in streaming decoders, where the callback's
            // map drives the parser but nobody consumes the returned Seq.
            self.sink_callback_value(&value)?;
            Ok(value)
        });
        drop(loop_handler);
        if emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        // A bare `done` written inside a *sub* the body called is not rewritten
        // to `$emitter.done()` by the parser, so it unwinds to here as a raw
        // react-done signal. Rakudo's `done` unwinds to the enclosing `supply`
        // block and completes *that* supply, so consume it here instead of
        // letting it escape into whoever emitted the value — an outer supply's
        // `whenever` body, which it would wrongly terminate. Only a stamped
        // `whenever` callback (one written in a `supply` block) claims it; a
        // react block's `done` still travels to the react loop.
        match (res, stamped, emitter) {
            // The desugar's own terminator (`ast::Stmt::SupplyBodyDone`) —
            // its preceding `$emitter.done()` statement already ran, so just
            // absorb the signal; nothing further to call.
            (Err(err), ..) if err.is_supply_body_done() => Ok(Value::NIL),
            // `next` leaves the body, `last` ends this `whenever` (#23401).
            (Err(err), true, _) if err.is_next() && err.label.is_none() => Ok(Value::NIL),
            (Err(err), true, _)
                if err.is_last() && err.label.is_none() && end_marker.is_some() =>
            {
                if let Some(marker) = end_marker {
                    self.end_whenever_by_last(&marker, &topic)?;
                }
                Ok(Value::NIL)
            }
            (Err(err), true, Some(e)) if err.is_react_done() => {
                self.call_method_with_values(e, "done", vec![])?;
                Ok(Value::NIL)
            }
            // ADR-0031 Decision A: the dual of the `done` absorption above. A
            // `die` (or any other non-control error) raised in a *stamped*
            // `whenever` body belongs to the enclosing `supply` block, not to
            // whichever upstream source happened to dispatch this callback —
            // convert it to `$emitter.quit($reason)` via the canonical
            // `Supplier."quit"` so the block's own quit-handling protocol
            // (`QuitOutcome`, downstream `quit =>`) runs exactly once, on the
            // right object. The control-signal exclusion list is copied
            // verbatim from the emit-dispatch fallback this replaces
            // (`native_supplier_methods.rs`) so `next`/`last`/`return`/`done`
            // keep unwinding as control flow instead of tearing the supply
            // down. When the stamped emitter carries no `supplier_id` (the
            // replay path's `run_on_demand_body(cb, None)` shape) there is
            // nothing to quit — fall through and return the error as-is.
            (Err(err), true, Some(e))
                if !(self.leaves_running_routine(&err)
                    || (err.return_value.is_some() && !err.is_return())
                    || err.is_react_done()
                    || err.is_last()
                    || err.is_supply_body_done()
                    || err.is_next()
                    || err.is_redo()
                    // A consumer's error (a downstream tap that died during
                    // this body's `emit`) is not the block's own (#16083).
                    || err.from_downstream_tap())
                    && emitter_supplier_id_of(&e).is_some() =>
            {
                let reason = err
                    .exception
                    .as_deref()
                    .cloned()
                    .unwrap_or_else(|| Value::str(err.message.into_owned()));
                if let Some(sid) = emitter_supplier_id_of(&e) {
                    self.tear_down_quit_block(sid)?;
                }
                self.call_method_with_values(e, "quit", vec![reason])?;
                Ok(Value::NIL)
            }
            (res, ..) => res,
        }
    }

    /// Extract the supply-block emitter a `whenever`/tap/phaser callback
    /// carries: `(emitter, is_stamped)`. A stamped emitter (installed under
    /// [`Self::WHENEVER_EMITTER_ENV_KEY`] at `whenever` registration) is
    /// authoritative; the `__mutsu_supply_emitter_<id>` lexical the on-demand
    /// body's parameter binds is only a fallback guess.
    pub(crate) fn whenever_tap_emitter(tap: &Value) -> (Option<Value>, bool) {
        tap.as_sub()
            .map(|data| match data.env.get(Self::WHENEVER_EMITTER_ENV_KEY) {
                // Written in a `react`, whatever `supply` is around that.
                Some(own) if own.is_nil() => (None, false),
                Some(own) => (Some(own.clone()), true),
                None => (
                    data.env
                        .keys()
                        .find(|k| k.with_str(|s| s.starts_with("__mutsu_supply_emitter_")))
                        .and_then(|k| data.env.get_sym(*k).cloned()),
                    false,
                ),
            })
            .unwrap_or((None, false))
    }

    /// Run `tap` on `args` with the emitter of the `supply` block it was written
    /// in as the innermost active one, so an `emit` the parser did not rewrite
    /// (one written in a `sub` the block calls, which never captured the
    /// emitter) reaches that block's supply. The act loop of a native source
    /// (`Supply.interval`, `IO::Path.watch`) dispatches its callbacks this way;
    /// `call_supply_tap` does the same for the supplier-driven path.
    // Cost: O(1) plus the callback.
    pub(crate) fn call_sub_value_with_stamped_emitter(
        &mut self,
        tap: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (emitter, stamped) = Self::whenever_tap_emitter(&tap);
        let emitter = emitter.filter(|_| stamped);
        let block = emitter.as_ref().and_then(emitter_supplier_id_of);
        let (tap, args) = match Self::wait_for_block(block, tap, args) {
            Some(call) => call,
            None => return Ok(Value::NIL),
        };
        self.run_block_handler(block, |interp| interp.call_ready_stamped_sub(tap, args, emitter, stamped))
    }

    /// The call itself of [`Self::call_sub_value_with_stamped_emitter`].
    // Cost: O(1) plus the callback.
    fn call_ready_stamped_sub(
        &mut self,
        tap: Value,
        args: Vec<Value>,
        emitter: Option<Value>,
        stamped: bool,
    ) -> Result<Value, RuntimeError> {
        if let Some(ref e) = emitter {
            self.async_state.active_supply_emitters.push(e.clone());
        }
        // `next` leaves a `whenever` body and `last` ends that `whenever`
        // (#23401). The act loop still sees the `last`, and retires.
        let end_marker = stamped
            .then(|| crate::runtime::whenever_end::whenever_end_marker_of(&tap))
            .flatten();
        let loop_handler = stamped.then(crate::runtime::loop_handler_depth::LoopHandlerGuard::new);
        // A bare `done` in a routine the body calls completes the block too.
        let done_handler =
            stamped.then(crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new);
        let topic = args.first().cloned().unwrap_or(Value::NIL);
        let res = self
            .call_sub_value(tap, args)
            .and_then(|value| self.sink_callback_value(&value).map(|()| value));
        drop(loop_handler);
        drop(done_handler);
        if emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        match res {
            Err(err) if stamped && err.is_next() && err.label.is_none() => Ok(Value::NIL),
            Err(err) if err.is_last() && err.label.is_none() => {
                if let Some(marker) = end_marker {
                    self.end_whenever_by_last(&marker, &topic)?;
                }
                Err(err)
            }
            // The act loop sees this one as well.
            Err(err) if stamped && err.is_react_done() => {
                if let Some(emitter) = emitter {
                    self.call_method_with_values(emitter, "done", vec![])?;
                }
                Err(err)
            }
            res => res,
        }
    }


    /// Phase A of the on-demand supply runtime, shared by `tap`/`act`, the react
    /// event loop, `await`/`.Promise`, and `supply_get_values`. Builds an emitter
    /// `Supplier` (with a `supplier_id` when `emitter_supplier_id` is `Some`), runs
    /// the on-demand body inside a fresh `supply_emit_buffer` frame, and returns
    /// the callback result, the emitted items, and whether the body itself ran
    /// `done` (tracked via the global supplier-done counter).
    pub(crate) fn run_on_demand_body(
        &mut self,
        on_demand_cb: Value,
        emitter_supplier_id: Option<u64>,
    ) -> (Result<Value, RuntimeError>, Vec<Value>, bool) {
        let run = self.run_on_demand_body_streaming(on_demand_cb, emitter_supplier_id, None);
        (run.result, run.emitted, run.ran_done)
    }

    /// [`Self::run_on_demand_body`], with the body's plain emits on its own
    /// emitter streamed to `stream`'s tap as they happen instead of collected
    /// (see `supply_tap_stream`). Streaming needs the emitter's id, so it is
    /// ignored without one.
    pub(crate) fn run_on_demand_body_streaming(
        &mut self,
        on_demand_cb: Value,
        emitter_supplier_id: Option<u64>,
        stream: Option<super::supply_tap_stream::TapStream>,
    ) -> super::supply_tap_stream::BodyRun {
        let emitter = Value::make_instance(crate::sym!("Supplier"), {
            let mut a = HashMap::new();
            a.insert("done".to_string(), Value::FALSE);
            if let Some(sid) = emitter_supplier_id {
                a.insert("supplier_id".to_string(), Value::int(sid as i64));
            }
            a
        });
        let mut frame = match emitter_supplier_id {
            Some(sid) => EmitFrame::owned_by(sid),
            None => EmitFrame::default(),
        };
        if emitter_supplier_id.is_some()
            && let Some(mut stream) = stream
        {
            stream.emitters_base = self.async_state.active_supply_emitters.len();
            stream.body = if Self::is_supply_block_producer(&on_demand_cb) {
                StreamBody::SupplyBlock
            } else if crate::runtime::native_methods::is_native_method_shim(&on_demand_cb, "__mutsu_derive_start") {
                StreamBody::DerivedStage
            } else {
                StreamBody::Producer
            };
            frame.tap_stream = Some(Box::new(stream));
        }
        self.async_state.supply_emit_buffer.push(frame);
        // "Did the body complete *this* supply?" must be asked of this emitter,
        // not of the process. With an id, count `done`s on the emitter itself;
        // without one (`done` cannot reach a supplier), fall back to this
        // thread's total — the body runs synchronously here, so a `done` on
        // another thread's pipeline is never this body's.
        let done_before = match emitter_supplier_id {
            Some(sid) => supplier_done_call_count(sid),
            None => thread_supplier_done_count(),
        };
        // A bare `emit` reached from a *sub* called by the body is not rewritten
        // to `$emitter.emit(...)`, so it needs the emitter dynamically.
        self.async_state
            .active_supply_emitters
            .push(emitter.clone());
        // The body is user code re-entered on this thread: a Rust panic it
        // raises (overflow, index out of range) must reach the consumer's QUIT
        // as the catchable error the VM boundary produces, not unwind the
        // process (#8185).
        // The body is its own execution: a `die` in it is the supply's failure,
        // delivered to the consumer as a quit, and no `CATCH` of the code that
        // merely tapped, collected or awaited the supply sees it at the throw
        // site (ADR-0072; the nested VM runs hide the outer handlers for the
        // same reason). Left registered, a `CATCH` around `.Promise` ran inline
        // at the `die` and again when the failed promise was awaited (#16054).
        let saved_catch_handlers = std::mem::take(&mut self.control.catch_handlers);
        // A bare `done` in a sub the body calls is not the body's own
        // `SupplyBodyDone`: it raises the react-level signal, which completes
        // the innermost supply, this one, as rakudo's `done` does (#20277).
        // The guard tells the `ReactDone` opcode that a consumer is active.
        let react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        let mut result =
            self.run_guarded_against_panic(|me| {
                let value = me.call_sub_value(on_demand_cb, vec![emitter.clone()])?;
                me.sink_callback_value(&value).map(|()| value)
            });
        drop(react_done_handler);
        self.control.catch_handlers = saved_catch_handlers;
        self.async_state.active_supply_emitters.pop();
        if let Err(ref e) = result
            && e.is_react_done()
            && e.exception.is_none()
        {
            // The emitter's native Supplier `done`, as the stamped `whenever`
            // callback path above completes its emitter.
            result = self
                .call_method_with_values(emitter, "done", vec![])
                .map(|_| Value::NIL);
        }
        // The body's own bare `done` (`ast::Stmt::SupplyBodyDone`) always ends
        // just this synchronous call — absorb it here rather than relying on
        // callers to special-case it (they already treat a stray
        // `is_react_done()` this way, but that signal means something
        // different: an *actual* react-level `done`, not this one).
        if let Err(ref e) = result
            && e.is_supply_body_done()
        {
            result = Ok(Value::NIL);
        }
        let done_after = match emitter_supplier_id {
            Some(sid) => supplier_done_call_count(sid),
            None => thread_supplier_done_count(),
        };
        let body_ran_done = done_after > done_before;
        let frame = self
            .async_state
            .supply_emit_buffer
            .pop()
            .unwrap_or_default();
        let quit_deferred = frame.quit.is_some();
        // A `quit` on the emitter during the body ends it like a `die` would.
        if let Some(reason) = frame.quit {
            result = Err(Self::runtime_error_from_supply_reason(reason));
        }
        super::supply_tap_stream::BodyRun {
            result,
            emitted: frame.values,
            ran_done: body_ran_done,
            quit_delivered: frame.quit_seen && !quit_deferred,
            quit_deferred,
            stream: frame.tap_stream.map(|s| *s),
        }
    }

    /// Rewrite every `whenever <Promise>` subscription marker the body just
    /// registered into the supplier-backed `whenever <Supply>` form.
    ///
    /// `run_whenever_with_value` records a subscription as a 4-element marker
    /// `[source, body, [LAST…], [QUIT…]]`, and every consumer downstream of
    /// here recognises one only by its source being a `Supply` — a `Promise`
    /// source fell through as an ordinary emitted value and was handed to the
    /// tap as the raw marker array. Raku's `whenever $promise` is exactly a
    /// one-shot supply ("emit the result once, then done"), so minting a
    /// supplier for it here lets the existing tap / serialize-group / done-group
    /// machinery drive it unchanged.
    ///
    /// The promise is NOT armed here: a supplier keeps no backlog
    /// (`register_supplier_tap` does not replay), so an already-resolved
    /// promise would emit into a tapless supplier and lose the value. Each arm
    /// is parked on `pending_promise_whenever_arms` and fired by
    /// [`Self::arm_pending_promise_whenevers`] once the consumer has registered
    /// its taps.
    pub(crate) fn normalize_promise_whenever_markers(&mut self, emitted: Vec<Value>) -> Vec<Value> {
        if !emitted.iter().any(is_promise_whenever_marker) {
            return emitted;
        }
        emitted
            .into_iter()
            .map(|item| {
                if !is_promise_whenever_marker(&item) {
                    return item;
                }
                let ValueView::Array(arr, ..) = item.view() else {
                    return item;
                };
                let ValueView::Promise(promise) = arr[0].view() else {
                    return item;
                };
                let supplier_id = next_supplier_id();
                let supplier = Value::make_instance(crate::sym!("Supplier"), {
                    let mut a = HashMap::new();
                    a.insert("done".to_string(), Value::FALSE);
                    a.insert("supplier_id".to_string(), Value::int(supplier_id as i64));
                    a
                });
                let supply = Value::make_instance(crate::sym!("Supply"), {
                    let mut a = HashMap::new();
                    a.insert("values".to_string(), Value::array(Vec::new()));
                    a.insert("taps".to_string(), Value::array(Vec::new()));
                    a.insert("live".to_string(), Value::TRUE);
                    a.insert("supplier_id".to_string(), Value::int(supplier_id as i64));
                    a.insert("supplier_done".to_string(), Value::FALSE);
                    a
                });
                self.async_state
                    .pending_promise_whenever_arms
                    .push((promise.clone(), supplier));
                Value::array(vec![
                    supply,
                    arr[1].clone(),
                    arr[2].clone(),
                    arr[3].clone(),
                    arr[4].clone(),
                ])
            })
            .collect()
    }


    /// Arm every promise parked by [`Self::normalize_promise_whenever_markers`]:
    /// when the promise resolves, push its result into the supplier that now
    /// stands in for it and immediately signal `done` (a promise fires once).
    /// A broken promise `quit`s the stand-in, so the `whenever`'s QUIT phaser
    /// and the tap's `quit` handler see it.
    ///
    /// Callers must run this only after registering the taps for the rewritten
    /// markers. The waiter runs on a pooled worker — woken by whichever thread
    /// resolves the promise, or, when it is already resolved, reserving its
    /// place in the group here and running just as asynchronously (#7831) — so
    /// it drives a thread clone of this interpreter, the same pair
    /// `promise_chain_method` uses for `.then`.
    pub(crate) fn arm_pending_promise_whenevers(&mut self) {
        let arms = std::mem::take(&mut self.async_state.pending_promise_whenever_arms);
        self.arm_promise_whenevers(arms);
    }

    /// [`Self::arm_pending_promise_whenevers`] for the given promises only.
    // Cost: O(n) in the promises.
    pub(crate) fn arm_promise_whenevers(
        &mut self,
        arms: Vec<(crate::value::SharedPromise, Value)>,
    ) {
        for (promise, supplier) in arms {
            // The stand-in's serialize group was recorded when the rewritten
            // `whenever <Supply>` marker was subscribed, just above this call.
            // Handing it to `on_resolve` makes the resolving thread reserve
            // this reaction's place in the supply block before the pooled
            // worker that runs it is even woken, so N promises resolved in a
            // row reach the block in resolution order (#7811). An already
            // resolved promise reserves its place here instead, so it queues
            // behind the reactions created before it rather than running
            // inline ahead of them (#7831).
            let group = match supplier.view() {
                ValueView::Instance { attributes, .. } => {
                    supplier_id_from_attrs(&attributes.as_map())
                        .and_then(crate::runtime::native_methods::supplier_serialize_group)
                }
                _ => None,
            };
            let mut thread_interp = self.fork_for_callback();
            let stand_in = supplier.clone();
            let subscribed = self.subscribe_to_promise(
                &promise,
                Box::new(move |status, result, _output, _stderr| {
                    let method = if status == "Kept" { "emit" } else { "quit" };
                    let _ = thread_interp.call_method_with_values(
                        supplier.clone(),
                        method,
                        vec![result],
                    );
                    if status == "Kept" {
                        let _ = thread_interp.call_method_with_values(supplier, "done", vec![]);
                    }
                }),
                group,
            );
            // A scheduler that refuses the cue quits the `whenever`, as a
            // source whose tap dies does.
            if let Err(err) = subscribed {
                let reason = err.exception_value();
                let _ = self.call_method_with_values(stand_in, "quit", vec![reason]);
            }
        }
    }

    /// Extract source values from a Supply's attributes.
    ///
    /// ADR-0031 Decision B (Slice 2): for an on-demand `supply { ... }`
    /// block, this is a thin wrapper around [`Self::supply_collect_values`]
    /// — rebuild the `Supply` value from its attributes and tap-and-drain
    /// it, instead of the synchronous replay this function used to do
    /// inline (walking `run_on_demand_body`'s raw emitted markers by hand,
    /// recursing into `replay_cold_whenever_capture` for a cold nested
    /// `whenever` source and silently dropping a live one). Tapping the
    /// *outer* supply directly routes every nested `whenever` through the
    /// same `"tap"|"act"` dispatch that already drives all four
    /// whenever-source branches correctly (including a live one, since
    /// Slice 1), so the manual marker-walk this used to need is gone
    /// entirely: by the time a value reaches the collector shim, any nested
    /// whenever it came through has already been fully driven.
    ///
    /// A plain, non-on-demand Supply (a static `values` array, or a live
    /// Supplier-/channel-backed one — neither of which can ever contain a
    /// *nested* `whenever` marker, since only an on-demand body's own
    /// `run_on_demand_body` call can register one) keeps the old direct
    /// attribute read instead of also going through `.tap()`. Two reasons,
    /// not just one: (1) Defect B never applied to this shape — there is no
    /// marker to lose — so tap-and-drain would only add the drain's cost for
    /// no correctness gain, and could even *block* on a genuinely infinite
    /// live source a caller never meant to materialize (e.g.
    /// `Supply.interval(...).head(3)` reading `source_values` only for its
    /// static branch); (2) a value delivered through `.tap()`'s
    /// callback-parameter binding is itemized (Raku's own "binding a List
    /// value to a `$`-sigil parameter containerizes it" rule — confirmed
    /// against `raku` directly, not a mutsu quirk), which would silently
    /// break a combinator like `.flat` that specifically needs the source's
    /// *un-itemized* stored shape (`roast/S17-supply/flat.t` "On demand
    /// publish with flat" pinned this during Slice 2 development).
    pub(super) fn supply_get_values(
        &mut self,
        attributes: &AttrMap,
    ) -> Result<Vec<Value>, RuntimeError> {
        if attributes.contains_key("on_demand_callback") {
            let attrs_map: ValueMap = attributes.into();
            let supply = Value::make_instance(crate::sym!("Supply"), attrs_map);
            return self.supply_collect_values(&supply, Some(std::time::Duration::from_secs(30)));
        }
        Ok(match attributes.get("values").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.to_vec(),
            _ => Vec::new(),
        })
    }

    /// ADR-0031 Decision B (Slice 2): tap `supply` and drain the resulting
    /// event stream into a plain `Vec<Value>`, instead of the old
    /// synchronous replay (`replay_cold_whenever_capture` /
    /// `replay_static_whenever_promise`, both retired). `.tap()` already
    /// drives every whenever-source flavour correctly (ADR-0028's four
    /// branches, and — since Slice 1 — quit ownership too), so tapping the
    /// caller's own supply and collecting through the same `"tap"|"act"`
    /// chokepoint observes a value emitted *after* the synchronous portion
    /// of the tap call returns (a live inner subscription), which the old
    /// pull-based replay silently dropped
    /// (`todo/deep/cold-supply-whenever-source-replayed-not-tapped.md`,
    /// probe5 case E).
    ///
    /// The `__SupplyCollector` shim (`native_methods::supply_collector`) is
    /// an empty-env synthesized callable whose body is one `MethodCall` on a
    /// literal internal instance — the same idiom ADR-0028 §2's
    /// `__ScheduledTapPump` established — so it is trivially safe for the
    /// supply's own emitting thread(s) to invoke cross-thread; invoking it
    /// just pushes the event into the [`crate::value::waker::ReactWaker`]
    /// this function drains (the same ADR-0008 waker primitive
    /// `supply_list_values`'s direct-supplier fast path already uses).
    ///
    /// Blocks until the tapped supply signals done/quit. With a `limit`, what
    /// was collected by then is returned: a combinator that reads its source
    /// ahead would otherwise never answer over one that does not end. A
    /// source that completed synchronously (the
    /// common case: a finite/static source, or a cold whenever chain that
    /// fully replays inside the `.tap()` call itself) is already queued
    /// before the first drain, so this returns immediately without ever
    /// touching the waker's blocking wait.
    pub(crate) fn supply_collect_values(
        &mut self,
        supply: &Value,
        limit: Option<std::time::Duration>,
    ) -> Result<Vec<Value>, RuntimeError> {
        use crate::value::waker::{ReactWaker, SinkEvent};
        use std::time::Duration;

        let waker = ReactWaker::new();
        let collector_id = crate::runtime::native_methods::register_supply_collector(waker.clone());
        let emit_shim = Self::build_supply_collector_shim(collector_id, "emit");
        let done_shim = Self::build_supply_collector_shim(collector_id, "done");
        let quit_shim = Self::build_supply_collector_shim(collector_id, "quit");

        let tap_handle = match self.call_method_with_values(
            supply.clone(),
            "tap",
            vec![
                emit_shim,
                Value::pair("done".to_string(), done_shim),
                Value::pair("quit".to_string(), quit_shim),
            ],
        ) {
            Ok(tap) => tap,
            Err(err) => {
                crate::runtime::native_methods::unregister_supply_collector(collector_id);
                return Err(err);
            }
        };

        let mut out = Vec::new();
        let mut quit_reason: Option<Value> = None;
        let deadline = limit.map(|limit| crate::thread_compat::Instant::now() + limit);
        'drain: loop {
            for (_, event, _) in waker.drain() {
                match event {
                    SinkEvent::Emit(v) => out.push(v),
                    SinkEvent::Done => break 'drain,
                    SinkEvent::Quit(reason) => {
                        quit_reason = Some(reason);
                        break 'drain;
                    }
                }
            }
            if deadline.is_some_and(|at| crate::thread_compat::Instant::now() >= at) {
                break;
            }
            waker.wait_activity(Duration::from_millis(100));
        }
        crate::runtime::native_methods::unregister_supply_collector(collector_id);
        let _ = self.call_method_with_values(tap_handle, "close", vec![]);

        if let Some(reason) = quit_reason {
            return Err(Self::runtime_error_from_supply_reason(reason));
        }
        Ok(out)
    }

    /// Implement Supply.Promise for on-demand supplies (supply { ... } blocks).
    /// Runs the supply body through a custom event loop so that async
    /// `whenever` subscriptions (e.g. Supply.interval) are properly handled.
    /// Keeps the promise with the last emitted value when done.
    // Cost: that of the part of the body that runs at once; a worker runs the
    // rest.
    pub(super) fn supply_promise_on_demand(
        &mut self,
        attributes: &AttrMap,
        promise: &crate::value::SharedPromise,
    ) -> Result<(), RuntimeError> {
        // The end of the block is a promise of its own: the CLOSE phasers run
        // between it and the one the caller awaits.
        let block_end = crate::value::SharedPromise::new();
        let emitter_supplier_id = next_supplier_id();
        self.drive_block_to_promise(attributes, &block_end, emitter_supplier_id, promise)?;
        if block_end.is_resolved() {
            self.close_and_resolve(emitter_supplier_id, &block_end, promise);
        }
        Ok(())
    }

    /// Run the CLOSE phasers of the `supply` block with this emitter, which
    /// ended as `block_end` says, and resolve `promise` the same way.
    // Cost: O(1) plus the phasers.
    fn close_and_resolve(
        &mut self,
        emitter_supplier_id: u64,
        block_end: &crate::value::SharedPromise,
        promise: &crate::value::SharedPromise,
    ) {
        let closed = self.run_supply_close_callbacks(emitter_supplier_id);
        let result = block_end.result_blocking();
        match closed {
            _ if block_end.status() == "Broken" => {
                promise.break_with(result, String::new(), String::new());
            }
            Err(err) if err.control.is_none() => {
                promise.break_with(quit_reason_of(&err), String::new(), String::new());
            }
            _ => promise.keep(result, String::new(), String::new()),
        }
    }

    /// Drop what opening the sources of an awaited block registered beyond
    /// `bases` (stream consumers, promise arms, nested subscriptions): nothing
    /// will drive it.
    // Cost: O(r), r = registrations dropped.
    fn drop_drive_registrations(&mut self, bases: (usize, usize, usize)) {
        let state = &mut self.async_state;
        state.supply_stream_consumers.truncate(bases.0);
        state.pending_promise_whenever_arms.truncate(bases.1);
        state.pending_react_subscriptions.truncate(bases.2);
    }

    /// Run the block behind [`Self::supply_promise_on_demand`] until `promise`
    /// is resolved. Once only live sources are left, a worker does that and
    /// then resolves `awaited`.
    // Cost: as `supply_promise_on_demand`.
    fn drive_block_to_promise(
        &mut self,
        attributes: &AttrMap,
        promise: &crate::value::SharedPromise,
        emitter_supplier_id: u64,
        awaited: &crate::value::SharedPromise,
    ) -> Result<(), RuntimeError> {
        use crate::runtime::native_methods::take_supply_channel;

        let on_demand_cb = match attributes.get("on_demand_callback") {
            Some(cb) => cb.clone(),
            None => {
                promise.keep(Value::NIL, String::new(), String::new());
                return Ok(());
            }
        };

        // Register the promise on the emitter supplier. When supplier_done()
        // fires, it will keep all pending promises before supplier_reset()
        // clears the state.
        supplier_register_promise(emitter_supplier_id, promise.clone());

        // Enter react-like context to collect whenever registrations. Keep
        // `on_demand_cb` around (cheap `Value` clone) — the trailing
        // background drive below needs it to build a correctly-scoped
        // thread-clone via `fork_for_callback`.
        let (cb_result, emitted, _) =
            self.run_on_demand_body(on_demand_cb.clone(), Some(emitter_supplier_id));

        if let Err(err) = cb_result
            && !err.is_react_done()
        {
            if self.leaves_running_routine(&err) {
                return Err(err);
            }
            promise.break_with(quit_reason_of(&err), String::new(), String::new());
            return Ok(());
        }

        // Check if promise was already resolved (synchronous supply that called done)
        if promise.is_resolved() {
            return Ok(());
        }

        // Separate subscription registrations from plain emitted values
        let mut subscriptions = Vec::new();
        let mut plain_values = Vec::new();
        for item in emitted {
            let is_supply_sub = if let ValueView::Array(arr, ..) = item.view() {
                arr.len() == 5
                    && matches!(arr[0].view(), ValueView::Instance { class_name, .. } if crate::value::supply_class::is_supply_class(class_name))
            } else {
                false
            };
            // A `whenever <Promise>` source is a subscription too; the loop
            // below drives it through a one-shot channel, exactly as the react
            // loop does for a promise source.
            if is_supply_sub || is_promise_whenever_marker(&item) {
                subscriptions.push(item);
            } else {
                plain_values.push(item);
            }
        }

        if subscriptions.is_empty() {
            // No async subscriptions, just use plain emitted values
            let result = plain_values.last().cloned().unwrap_or(Value::NIL);
            promise.keep(result, String::new(), String::new());
            return Ok(());
        }

        // Build channel receivers for async subscriptions. Static (finite,
        // channel-less) sources such as `Supply.from-list(...)` have no live
        // channel; replay them synchronously here, running the body then the
        // LAST phaser (or the QUIT phaser if forcing/iterating the source
        // dies) and capturing emitted values. This makes
        // `await (supply { whenever Supply.from-list(...) { ... } })` resolve
        // with the last emitted value even when the whenever never iterates.
        let mut react_subs: Vec<crate::runtime::react_whenever::ReactSubscription> = Vec::new();
        let mut static_last_value: Option<Value> = None;
        // `register_nested_on_demand_source` below may register entries in
        // `self.async_state.supply_stream_consumers` (so a nested stage's `emit` streams
        // live into its consuming `whenever`'s callback instead of being
        // buffered). Those entries must move to `thread_interp` before the
        // background drive spawns — see the `stream_consumers_base` split
        // below — because the drive loop that actually observes the async
        // events runs on a *cloned* interpreter with its own (freshly empty)
        // `supply_stream_consumers`, not on `self`.
        let stream_consumers_base = self.async_state.supply_stream_consumers.len();
        // Likewise for the `whenever <Promise>` stand-ins a nested stage's
        // body parks for arming (`normalize_promise_whenever_markers`): only
        // the drive loop that registers their sinks may arm them.
        let promise_arms_base = self.async_state.pending_promise_whenever_arms.len();
        // `whenever`s a static source's callback registers (a `whenever` nested
        // in a `whenever` body) queue here during the replay below; the drive
        // loop adopts them.
        let nested_subs_base = self.async_state.pending_react_subscriptions.len();
        let drive_bases = (stream_consumers_base, promise_arms_base, nested_subs_base);
        for sub_val in &subscriptions {
            if let ValueView::Array(items, ..) = sub_val.view()
                && items.len() >= 2
            {
                // A live per-tap recipe gets an instance of its own, as in a
                // `react` (`build_react_subscriptions`): the end of the drive
                // closes it, and with it its source.
                // The awaiter's `CATCH` does not see what opening it dies of:
                // that is the block's failure.
                let source = if Self::is_live_recipe_for_react(&items[0]) {
                    let hidden = std::mem::take(&mut self.control.catch_handlers);
                    let instance = self.instantiate_live_recipe(&items[0], true);
                    self.control.catch_handlers = hidden;
                    match instance {
                        Ok(instance) => instance,
                        Err(err) if err.control.is_none() => {
                            self.drop_drive_registrations(drive_bases);
                            promise.break_with(quit_reason_of(&err), String::new(), String::new());
                            return Ok(());
                        }
                        Err(err) => return Err(err),
                    }
                } else {
                    items[0].clone()
                };
                let callback = items[1].clone();
                let last_cbs = items
                    .get(2)
                    .and_then(crate::runtime::react_whenever::value_array_items)
                    .unwrap_or_default();
                let quit_cbs = items
                    .get(3)
                    .and_then(crate::runtime::react_whenever::value_array_items)
                    .unwrap_or_default();
                // A promise source fires once, through the same one-shot
                // stream the react loop builds for `react { whenever $promise
                // { … } }`: a Broken promise quits the block (or reaches the
                // whenever's QUIT phaser) instead of emitting its cause as a
                // value (#12789).
                if let ValueView::Promise(shared) = source.view() {
                    let hidden = std::mem::take(&mut self.control.catch_handlers);
                    let events =
                        crate::runtime::native_methods::supply_channel::promise_source_events(
                            self, &shared,
                        );
                    self.control.catch_handlers = hidden;
                    let rx = match events {
                        Ok(rx) => rx,
                        Err(err) if err.control.is_none() => {
                            self.drop_drive_registrations(drive_bases);
                            promise.break_with(quit_reason_of(&err), String::new(), String::new());
                            return Ok(());
                        }
                        Err(err) => return Err(err),
                    };
                    react_subs.push(crate::runtime::react_whenever::ReactSubscription {
                        receiver: Some(rx),
                        promise: Some(shared.clone()),
                        last_callbacks: last_cbs,
                        quit_callbacks: quit_cbs,
                        ..crate::runtime::react_whenever::ReactSubscription::new(callback)
                    });
                    continue;
                }
                if let ValueView::Instance {
                    attributes: inner_attrs,
                    ..
                } = source.view()
                {
                    // Try to get channel via supply_id (or parent_supply_id for lines)
                    let inner_map = inner_attrs.as_map();
                    let supply_id = inner_map
                        .get("parent_supply_id")
                        .or_else(|| inner_map.get("supply_id"))
                        .and_then(|v| {
                            if let ValueView::Int(id) = v.view() {
                                Some(id as u64)
                            } else {
                                None
                            }
                        });
                    if let Some(sid) = supply_id
                        && let Some(rx) = take_supply_channel(sid)
                    {
                        react_subs.push(crate::runtime::react_whenever::ReactSubscription {
                            receiver: Some(rx),
                            head_limit: crate::runtime::react_died::extract_supply_head_limit(
                                &inner_map,
                            ),
                            last_callbacks: last_cbs,
                            quit_callbacks: quit_cbs,
                            ..crate::runtime::react_whenever::ReactSubscription::new(callback)
                        });
                        continue;
                    }
                    // A `Channel.Supply` carries the channel itself: drain it
                    // from the drive loop as one more consumer of the queue,
                    // exactly as the react loop does. Without this the source
                    // fell into the nested on-demand wiring below, whose
                    // producer emits nothing yet, so the body looked complete
                    // and the promise was kept before any later `send`.
                    if let Some(ValueView::Channel(ch)) =
                        inner_map.get("channel").map(Value::view)
                    {
                        react_subs.push(crate::runtime::react_whenever::ReactSubscription {
                            channel: Some(ch.clone()),
                            close_callbacks: Self::extract_supply_on_close_callbacks(&inner_map),
                            last_callbacks: last_cbs,
                            quit_callbacks: quit_cbs,
                            ..crate::runtime::react_whenever::ReactSubscription::new(callback)
                        });
                        continue;
                    }
                    // A live `Supplier`-backed source has no channel of its own:
                    // it pushes through the supplier registry's sinks, exactly as
                    // `react { whenever $supplier.Supply { … } }` does. Replaying
                    // it as a static source instead (what this used to do) read
                    // whatever it had emitted *so far* and then ran the LAST
                    // phaser, so `Promise(supply { whenever $live { … } })`
                    // resolved before the producer had emitted anything —
                    // a Cro response body parsed on the socket thread arrived
                    // after the promise was already kept with an empty Buf.
                    if let Some(ValueView::Int(supplier_id)) =
                        inner_map.get("supplier_id").map(Value::view)
                        && matches!(
                            inner_map.get("live").map(Value::view),
                            Some(ValueView::Bool(true))
                        )
                    {
                        react_subs.push(crate::runtime::react_whenever::ReactSubscription {
                            supplier_id: Some(supplier_id as u64),
                            close_callbacks: Self::extract_supply_on_close_callbacks(&inner_map),
                            last_callbacks: last_cbs,
                            quit_callbacks: quit_cbs,
                            ..crate::runtime::react_whenever::ReactSubscription::new(callback)
                        });
                        continue;
                    }
                    // A nested `supply { ... }` source (an on-demand supply
                    // that is not itself directly backed by a channel or a
                    // live `Supplier`): wire it as a live streaming stage the
                    // same way the react loop's `build_react_subscriptions`
                    // does via `register_nested_on_demand_source`, instead of
                    // falling through to the static/finite replay below.
                    // `replay_static_whenever_promise` materializes the
                    // source through `supply_get_values`, which intentionally
                    // *drops* a still-live nested subscription rather than
                    // replaying it — so a `whenever <derived-supply>` inside
                    // this `Promise(supply {...})` body would silently lose
                    // every value the derived supply emits asynchronously
                    // after this point (see
                    // todo/deep/last-phaser-loses-outer-var-mutations-when-whenever-source-is-a-nested-supply.md).
                    // A failure of the source, or of a phaser, is the block's:
                    // hide the awaiter's `CATCH`.
                    let hidden = std::mem::take(&mut self.control.catch_handlers);
                    let nested =
                        self.register_nested_on_demand_source(sub_val, &mut react_subs, 0);
                    self.control.catch_handlers = hidden;
                    let nested = match nested {
                            Err(err) if err.control.is_none() => {
                                self.drop_drive_registrations(drive_bases);
                                promise.break_with(quit_reason_of(&err), String::new(), String::new());
                                return Ok(());
                            }
                            other => other?,
                        };
                    if let Some(early_done) = nested {
                        if early_done {
                            // No background drive will run: nothing will ever
                            // consume the stream consumer(s) this call (or
                            // its own recursion) may have left registered.
                            self.async_state
                                .supply_stream_consumers
                                .truncate(stream_consumers_base);
                            self.async_state
                                .pending_promise_whenever_arms
                                .truncate(promise_arms_base);
                            return Ok(());
                        }
                        continue;
                    }
                    // No live channel: a static/finite source. ADR-0031
                    // Decision B (Slice 2): materialize it via
                    // `supply_get_values` (fixing `await` on a supply whose
                    // `whenever` source is a cold on-demand supply, which
                    // used to return `Nil` — probe4) instead of the retired
                    // `replay_static_whenever_promise`'s own pull. This
                    // branch's `source` never itself carries
                    // `on_demand_callback` (that shape is claimed above by
                    // `register_nested_on_demand_source`), so
                    // `supply_get_values` takes its plain-values fast path
                    // here — same cost as before, no new tap-and-drain call.
                    let mut lv = static_last_value.take().unwrap_or(Value::NIL);
                    let (values, initial_quit) = match self.supply_get_values(&inner_map) {
                        // A materialized supply that ends in a quit (a stage
                        // over it died, or a `from-list` gather source did)
                        // replays its values, then quits.
                        Ok(items) => (items, inner_map.get("quit_reason").cloned()),
                        Err(err) => (
                            Vec::new(),
                            Some(
                                err.exception
                                    .as_deref()
                                    .cloned()
                                    .unwrap_or_else(|| Value::str(err.message.to_string())),
                            ),
                        ),
                    };
                    if let Some(reason) = self.drive_whenever_promise_over_values(
                        values,
                        initial_quit,
                        &callback,
                        &last_cbs,
                        &quit_cbs,
                        &mut lv,
                    )? {
                        self.drop_drive_registrations(drive_bases);
                        promise.break_with(reason, String::new(), String::new());
                        return Ok(());
                    }
                    static_last_value = Some(lv);
                    if promise.is_resolved() {
                        return Ok(());
                    }
                }
            }
        }

        if react_subs.is_empty()
            && self.async_state.pending_react_subscriptions.len() == nested_subs_base
        {
            // No live channels: resolve with the last value emitted by the
            // static sources (or any plain synchronously-emitted value).
            self.async_state
                .supply_stream_consumers
                .truncate(stream_consumers_base);
            self.async_state
                .pending_promise_whenever_arms
                .truncate(promise_arms_base);
            // A `done` in a body replayed above kept it, with the last value.
            if promise.is_resolved() {
                return Ok(());
            }
            // A `whenever` body replayed synchronously above (a nested
            // `supply { }` source streams into it) emits through the block's
            // own emitter after the body's emit frame is gone, so its values
            // are recorded on that supplier, and they are the latest ones.
            let result = crate::runtime::native_methods::supplier_last_emitted(
                emitter_supplier_id,
            )
            .or(static_last_value)
            .or_else(|| plain_values.last().cloned())
            .unwrap_or(Value::NIL);
            promise.keep(result, String::new(), String::new());
            return Ok(());
        }

        // Drive the channel-backed subscriptions through the shared react loop
        // under the Promise policy: it polls until the supply block's `done`
        // keeps this promise (via the Supplier.done handler / supplier registry)
        // with the last emitted value. Seed that value from anything emitted synchronously before the
        // subscriptions.
        //
        // This drive runs on a `$*SCHEDULER` pool worker, not the calling
        // thread, as rakudo taps the supply there: the caller must get back a
        // Planned promise immediately (`Promise(supply {...})` never blocks),
        // and the calling thread is sometimes the very thread whose
        // completion the supply is waiting on (e.g. a Cro response body's
        // `Promise(supply { whenever self.body-byte-stream {...} })` resolved
        // from inside `.body-text`, which the producer thread blocks on before
        // it can send `done` -- driving inline here deadlocks that cycle).
        // Everything above this point (running the body to collect
        // subscriptions, the synchronous resolution branches) stays on the
        // calling thread; only the long-lived poll moves off it. The worker
        // runs the whenever bodies as real VM bytecode, on the pool's large
        // user-code stack, and the drive's blocking wait lets the pool grow
        // (ADR-0123).
        let seed = static_last_value
            .or_else(|| plain_values.last().cloned())
            .unwrap_or(Value::NIL);
        let policy = crate::runtime::react_whenever::SupplyDrivePolicy::Promise {
            promise: promise.clone(),
            last_value: seed,
            emitter_supplier_id: Some(emitter_supplier_id),
        };
        // Register the supplier sinks NOW, on the calling thread, before this
        // coercion returns its Planned promise. Rakudo's `Supply.Promise` taps
        // the supply synchronously — only event *processing* is asynchronous —
        // so a producer may run `emit`/`done` the moment the coercion returns.
        // Deferring the registration to the spawned drive thread raced it: the
        // producer's `Supplier."done"` dispatch ends in `supplier_reset`, which
        // wipes the buffered values AND the done flag, so a sink registered
        // after that replays an empty, not-done state and the loop waits out
        // its whole deadline (t/promise-supply-coercion-async-drive.t test 3,
        // 5/20 failures under 16x CPU oversubscription; 0/20 with this).
        // Registered sinks survive `supplier_reset`, and the waker queue
        // buffers every event pushed before the drive loop starts draining.
        let waker = crate::value::waker::ReactWaker::new();
        let end_waker = waker.clone();
        let _ = promise.on_resolve(Box::new(move |_, _, _, _| end_waker.notify()));
        let sink_regs = {
            let regs = crate::runtime::react_whenever::ReactSubscription::supplier_regs(&react_subs, 0);
            crate::runtime::native_methods::supplier_sinks_register_batch(&regs, &waker)
        };
        // What the body registered on `self`, the calling thread, belongs to
        // the drive loop's interpreter, which observes the async events:
        // - the nested `whenever`s the static replay registered, which it
        //   adopts on its first round;
        // - the stream consumers `register_nested_on_demand_source` registered,
        //   whose live forwarding would otherwise vanish (the fork starts with
        //   none, and a nested stage's `emit`s would never reach the consuming
        //   `whenever`'s callback);
        // - the pending `whenever $promise` arms, which it arms right after
        //   registering its sinks; left on `self`, such a `whenever` never
        //   fired and the promise waited out the drive's deadline (#12789).
        let nested_subs = self
            .async_state
            .pending_react_subscriptions
            .split_off(nested_subs_base);
        let stream_consumers = self
            .async_state
            .supply_stream_consumers
            .split_off(stream_consumers_base);
        let promise_arms = self
            .async_state
            .pending_promise_whenever_arms
            .split_off(promise_arms_base);
        // A refused thread (ADR-0123) breaks the promise with a catchable
        // X::AdHoc, not a panic.
        let reject_promise = awaited.clone();
        let awaited = awaited.clone();
        let drive_promise = promise.clone();
        self.cue_on_worker_or_reject(
            move |mut thread_interp| {
                thread_interp.async_state.pending_react_subscriptions.extend(nested_subs);
                thread_interp.async_state.supply_stream_consumers.extend(stream_consumers);
                thread_interp.async_state.pending_promise_whenever_arms.extend(promise_arms);
                // The drive loop keeps/breaks `promise` directly as it runs (see
                // `drive_react_subscriptions_inner`'s `SupplyDrivePolicy::Promise`
                // handling). An error that leaves it, such as a LAST phaser's,
                // quits the block; the caller has already returned.
                let driven = thread_interp
                    .drive_react_subscriptions_prewired(react_subs, policy, waker, sink_regs);
                if let Err(err) = driven
                    && err.control.is_none()
                    && !drive_promise.is_resolved()
                {
                    drive_promise.break_with(quit_reason_of(&err), String::new(), String::new());
                }
                if drive_promise.is_resolved() {
                    thread_interp.close_and_resolve(emitter_supplier_id, &drive_promise, &awaited);
                }
            },
            move |err| {
                let error_val = err
                    .to_runtime_error()
                    .exception
                    .map(|ex| *ex)
                    .unwrap_or_else(|| Value::str(err.message()));
                reject_promise.break_with(error_val, String::new(), String::new());
            },
        );
        Ok(())
    }

    /// Bridge to the relocated VM-side drive loop for the one caller that only
    /// holds `&mut Interpreter` (the `await $supply` / `$supply.Promise`
    /// path's spawned drive thread). The drive loop lives on the VM side (see
    /// `vm/vm_react_subscriptions.rs`) so `whenever`-body dispatch can run
    /// compiled bytecode; `with_nested_registers` runs it with fresh execution
    /// registers in place (CP-3 collapse of the old `mem::take` / `VM::new`
    /// dance). State (`supply_emit_buffer`, the supplier registries are
    /// process-global) is preserved across the round trip.
    ///
    /// The supplier sinks (`waker`, `sink_regs`) were already registered on
    /// the spawning thread (see `supply_promise_on_demand`): the loop reuses
    /// them instead of registering its own — late, after a producer may
    /// already have `done`-and-reset the supplier state.
    pub(crate) fn drive_react_subscriptions_prewired(
        &mut self,
        react_subs: Vec<crate::runtime::react_whenever::ReactSubscription>,
        policy: crate::runtime::react_whenever::SupplyDrivePolicy,
        waker: crate::value::waker::ReactWaker,
        sink_regs: Vec<(u64, u64)>,
    ) -> Result<(), RuntimeError> {
        self.with_nested_registers(|vm| {
            vm.drive_react_subscriptions_nested(react_subs, policy, waker, sink_regs)
        })
    }

    /// Drive a `whenever` body over an already-materialized list of source
    /// values, capturing every value the body and its phasers emit, in
    /// order. This is the tail of the old `replay_cold_whenever_capture`
    /// (ADR-0031 Decision B / Slice 2 retired the pull-based replay itself —
    /// see [`Self::supply_collect_values`] — but the "run this whenever's
    /// body over each already-known value" logic is still needed by the one
    /// caller left that cannot go through `.tap()` directly: a nested cold
    /// whenever source inside the `"tap"|"act"` dispatch's own on-demand
    /// branch, which has already established the value list is static
    /// before reaching here). Lazy source elements are forced; a `done`/
    /// `last` from the body stops the drive; `next`/`redo` skip to the next
    /// value; a quit of the source (forcing an element, or the caller's own
    /// `initial_quit`, e.g. an error materializing `values` in the first
    /// place) runs the whenever's QUIT phasers. Unhandled, its reason is the
    /// second tuple element, for the caller to deliver (quit callback or hard
    /// error), and so is what the body or a phaser died of. LAST phasers run on normal completion, unless a body
    /// `done` completed the enclosing supply, which the third element reports
    /// so the caller subscribes none of the block's remaining sources. A `return` from
    /// the body is not a quit: it is the `Err`, unwinding to the routine that
    /// encloses the `whenever`.
    pub(crate) fn drive_whenever_body_over_values(
        &mut self,
        values: Vec<Value>,
        initial_quit: Option<Value>,
        callback: &Value,
        last_cbs: &[Value],
        quit_cbs: &[Value],
    ) -> Result<(Vec<Value>, Option<Value>, bool), RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let mut quit_reason = initial_quit;

        // Runs `cb` once and reports whether it completed the enclosing
        // `supply` block: a `done` in the body is rewritten to
        // `$emitter.done` plus a `SupplyBodyDone` that ends only the body's own
        // closure (`vm_closure_dispatch`), so the signal never reaches this
        // loop and the emitter's done count is the record that it ran.
        fn run_capture(
            this: &mut Interpreter,
            cb: &Value,
            run: impl FnOnce(&mut Interpreter) -> Result<(), RuntimeError>,
            captured: &mut Vec<Value>,
        ) -> Result<bool, RuntimeError> {
            let (emitter, stamped) = Interpreter::whenever_tap_emitter(cb);
            let emitter_sid = emitter
                .as_ref()
                .filter(|_| stamped)
                .and_then(emitter_supplier_id_of);
            let done_before = emitter_sid.map(supplier_done_call_count);
            this.async_state
                .supply_emit_buffer
                .push(EmitFrame::capture());
            // The caller below handles `is_react_done()`/`is_last()` from this
            // body's dynamic extent (directly or via a nested sub call) — see
            // `runtime::react_done_handler_depth`.
            let _react_done_handler =
                crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
            // The react loop's `whenever` dispatch: the body is a block, so a
            // `return` in it unwinds to the enclosing routine instead of being
            // caught at the callback boundary.
            // The body's failure is the block's: hide the tapper's `CATCH`.
            let hidden = std::mem::take(&mut this.control.catch_handlers);
            let res = this.run_block_handler(emitter_sid, run);
            this.control.catch_handlers = hidden;
            drop(_react_done_handler);
            let mut emitted = this
                .async_state
                .supply_emit_buffer
                .pop()
                .unwrap_or_default()
                .values;
            captured.append(&mut emitted);
            let completed = match (emitter_sid, done_before) {
                (Some(sid), Some(before)) => supplier_done_call_count(sid) > before,
                _ => false,
            };
            // A phaser that ran `done` ended the block, whatever became of the
            // quit it was given.
            match res {
                Err(err) if completed && err.control.is_none() => Ok(true),
                res => res.map(|_| completed),
            }
        }

        let mut captured: Vec<Value> = Vec::new();
        // A body `done` completed the enclosing supply: the rest of the source
        // is not replayed and this whenever's LAST phasers do not run (the
        // block closes its subscriptions, it does not see them finish).
        let mut supply_completed = false;
        let mut by_last = false;
        // What the body died of. It quits the block, and the phasers of this
        // `whenever` do not see it: they are for its source.
        let mut died: Option<Value> = None;
        'replay: for v in values {
            let lazy = if let ValueView::LazyList(ll) = v.view() {
                Some(ll.clone())
            } else {
                None
            };
            let items: Vec<Value> = match lazy {
                Some(ll) => match self.force_lazy_list(&ll) {
                    Ok(items) => items,
                    Err(err) if self.leaves_running_routine(&err) => return Err(err),
                    Err(err) => {
                        quit_reason = Some(quit_reason_of(&err));
                        break 'replay;
                    }
                },
                None => vec![v],
            };
            for item in items {
                let ran = run_capture(
                    self,
                    callback,
                    |vm| vm.call_react_callback(callback, vec![item]).map(|_| ()),
                    &mut captured,
                );
                match ran {
                    Ok(true) => {
                        supply_completed = true;
                        break 'replay;
                    }
                    Ok(false) => {}
                    Err(err) => {
                        if err.is_react_done() || err.is_last() || err.is_supply_body_done() {
                            by_last = err.is_last();
                            break 'replay;
                        }
                        // A `return` leaves the routine enclosing the `whenever`
                        // (which tapped this supply), not the supply: unwind.
                        if self.leaves_running_routine(&err) {
                            return Err(err);
                        }
                        if err.is_next() || err.is_redo() {
                            continue;
                        }
                        died = Some(quit_reason_of(&err));
                        break 'replay;
                    }
                }
            }
        }

        if let Some(emitter_id) = Self::whenever_tap_emitter(callback).0.as_ref().and_then(emitter_supplier_id_of) {
            crate::runtime::native_methods::supplier_note_whenever_end(emitter_id, by_last);
        }
        if died.is_none() && !supply_completed {
            let quits = quit_reason.is_some();
            died = quit_reason.clone().filter(|_| quit_cbs.is_empty());
            for phaser in if quits { quit_cbs } else { last_cbs } {
                let reason = quit_reason.clone();
                let ran = run_capture(
                    self,
                    phaser,
                    |vm| match reason {
                        Some(reason) => vm.call_whenever_quit_phaser(phaser.clone(), reason),
                        None => vm.call_react_callback(phaser, Vec::new()).map(|_| ()),
                    },
                    &mut captured,
                );
                match ran {
                    Ok(completed) => supply_completed |= completed,
                    Err(err) if err.control.is_none() => {
                        died = Some(quit_reason_of(&err));
                        break;
                    }
                    Err(err) if self.leaves_running_routine(&err) => return Err(err),
                    Err(_) => {}
                }
            }
        }
        if died.is_some() {
            return Ok((captured, died, false));
        }
        Ok((captured, None, supply_completed))
    }

    /// Drive a `whenever` body over an already-materialized list of source
    /// values, on the `await`/`.Promise` path: run the body callback for each
    /// value, then the LAST phaser callbacks. This is the tail of the old
    /// `replay_static_whenever_promise` (ADR-0031 Decision B / Slice 2
    /// retired the pull-based replay itself — the caller now materializes
    /// `values` via [`Self::supply_get_values`], which tap-and-drains an
    /// on-demand source instead of reading a static snapshot, fixing `await
    /// (supply { whenever <cold on-demand supply source> { ... } })`
    /// returning `Nil` — probe4). A lazy source element (e.g. `gather { ...
    /// }`) is forced here; if forcing dies, the QUIT phaser callbacks run
    /// instead (with the exception bound to `$_`). `Some(reason)`: the source
    /// quit unhandled, or the body or a phaser died. Any value
    /// emitted by the body or the phasers is captured into `last_value`,
    /// which becomes the awaited supply's result.
    pub(super) fn drive_whenever_promise_over_values(
        &mut self,
        values: Vec<Value>,
        initial_quit: Option<Value>,
        callback: &Value,
        last_cbs: &[Value],
        quit_cbs: &[Value],
        last_value: &mut Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();

        // Capture whatever the given callback `emit`s into `last_value`.
        fn run_capture(
            this: &mut Interpreter,
            run: impl FnOnce(&mut Interpreter) -> Result<(), RuntimeError>,
            last_value: &mut Value,
        ) -> Result<(), RuntimeError> {
            this.async_state
                .supply_emit_buffer
                .push(EmitFrame::default());
            // The caller below handles `is_react_done()`/`is_last()` from this
            // body's dynamic extent — see `runtime::react_done_handler_depth`.
            let _react_done_handler =
                crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
            // The body's failure is the block's: hide the awaiter's `CATCH`.
            let hidden = std::mem::take(&mut this.control.catch_handlers);
            let res = run(this);
            this.control.catch_handlers = hidden;
            drop(_react_done_handler);
            let emitted = this
                .async_state
                .supply_emit_buffer
                .pop()
                .unwrap_or_default()
                .values;
            for item in emitted {
                // A `whenever` nested in this body registered its subscription
                // marker into the same frame. It is not a value the supply
                // emitted: hand it to the adoption queue for the drive loop.
                if Interpreter::is_whenever_subscription_marker(&item) {
                    this.async_state.pending_react_subscriptions.push(item);
                } else {
                    *last_value = item;
                }
            }
            res
        }

        // Run the body for each source value; force lazy elements so a dying
        // gather surfaces as a quit.
        let mut quit_reason: Option<Value> = initial_quit;
        // A `done` in the body ends the block, and no LAST phaser runs.
        let block = Self::whenever_tap_emitter(callback).0.as_ref().and_then(emitter_supplier_id_of);
        let dones_before = block.map(supplier_done_call_count);
        // The value a `last` stopped at: the topic of the LAST phasers.
        let mut last_topic: Vec<Value> = Vec::new();
        'replay: for v in values {
            let lazy = if let ValueView::LazyList(ll) = v.view() {
                Some(ll.clone())
            } else {
                None
            };
            let items: Vec<Value> = match lazy {
                Some(ll) => match self.force_lazy_list(&ll) {
                    Ok(items) => items,
                    Err(err) if self.leaves_running_routine(&err) => return Err(err),
                    Err(err) => {
                        quit_reason = Some(quit_reason_of(&err));
                        break 'replay;
                    }
                },
                None => vec![v],
            };
            for item in items {
                let ran = run_capture(
                    self,
                    |vm| vm.call_sunk_supply_callback(callback.clone(), vec![item.clone()]),
                    last_value,
                );
                if block.map(supplier_done_call_count) != dones_before {
                    return Ok(None);
                }
                if let Err(err) = ran {
                    if err.is_last() {
                        last_topic.push(item);
                        break 'replay;
                    }
                    if err.is_react_done() || err.is_supply_body_done() {
                        if let Some(block) = block {
                            crate::runtime::native_methods::supplier_done(block);
                        }
                        return Ok(None);
                    }
                    if err.is_next() || err.is_redo() {
                        continue;
                    }
                    if self.leaves_running_routine(&err) {
                        return Err(err);
                    }
                    // A `die` of the body quits the block: the phasers of
                    // this `whenever` are for its source.
                    return Ok(Some(quit_reason_of(&err)));
                }
            }
        }

        if quit_reason.is_some() && quit_cbs.is_empty() {
            return Ok(quit_reason);
        }
        let phasers = if quit_reason.is_some() { quit_cbs } else { last_cbs };
        for phaser in phasers {
            let reason = quit_reason.clone();
            let ran = run_capture(
                self,
                |vm| match reason {
                    Some(reason) => vm.call_whenever_quit_phaser(phaser.clone(), reason),
                    None => vm.call_sunk_supply_callback(phaser.clone(), last_topic.clone()),
                },
                last_value,
            );
            if let Err(err) = ran {
                if self.leaves_running_routine(&err) {
                    return Err(err);
                }
                if err.control.is_none() {
                    return Ok(Some(quit_reason_of(&err)));
                }
            }
        }
        Ok(None)
    }
}

/// The exception a supply quits with when its code failed with `err`.
///
/// A `return` gets here when the routine it leaves has ended.
// Cost: O(1).
pub(crate) fn quit_reason_of(err: &RuntimeError) -> Value {
    if err.is_return() {
        return RuntimeError::controlflow_return(true).exception_value();
    }
    err.exception_value()
}

/// `Some(supplier_id)` when `emitter` is a `Supplier` instance carrying a
/// `supplier_id` attribute (i.e. it stands for a live `supply` block's
/// emitter, as opposed to the id-less emitter `run_on_demand_body` mints
/// for the replay path, which has nothing registered against it to quit).
pub(crate) fn emitter_supplier_id_of(emitter: &Value) -> Option<u64> {
    match emitter.view() {
        ValueView::Instance { attributes, .. } => supplier_id_from_attrs(&attributes.as_map()),
        _ => None,
    }
}

/// True for a `whenever` subscription marker whose source is a `Promise`.
pub(crate) fn is_promise_whenever_marker(item: &Value) -> bool {
    matches!(item.view(), ValueView::Array(arr, ..)
        if arr.len() == 5 && matches!(arr[0].view(), ValueView::Promise(_)))
}
