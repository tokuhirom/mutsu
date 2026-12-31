use super::native_methods::*;
use super::*;
use crate::value::AttrMap;
use crate::value::ValueView;

/// How a `whenever` QUIT phaser handled (or did not handle) an exception.
pub(super) enum QuitOutcome {
    /// Nothing matched, or it threw: the quit propagates downstream with this
    /// exception.
    Unhandled(Value),
    /// Matched, but did not call `done`; the caller completes the supply.
    Handled,
    /// Called `done`, which already completed the supply via the emitter.
    HandledViaDone,
}

impl Interpreter {

    /// Invoke a done callback. If the callback is a WheneverDoneGroup marker,
    /// decrement the group counter and only call the real done callback when
    /// all whenevers are done. Otherwise, call the callback directly.
    ///
    /// Returns `true` when the callback completed the enclosing supply block
    /// itself via `done` (a `LAST done;` phaser body, whose desugared
    /// `$emitter.done()` already delivered the downstream done and tore the
    /// block down) — the caller's done-callback batch for the triggering
    /// source must stop then, or the group marker still queued behind the
    /// phaser would deliver the downstream done a second time.
    pub(super) fn invoke_done_callback(&mut self, done_cb: Value) -> Result<bool, RuntimeError> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = done_cb.view()
            && class_name == crate::sym!("__WheneverDoneGroup")
            && let Some(ValueView::Int(group_id)) =
                attributes.as_map().get(crate::sym!("group_id")).map(|v| v.view())
        {
            if let Some(real_done_cb) = whenever_done_group_decrement(group_id as u64) {
                // The group's stored callback may itself be a marker (a chained
                // on-demand whenever passes the outer group's marker as the
                // inner tap's done), so dispatch recursively.
                return self.invoke_done_callback(real_done_cb);
            }
            return Ok(false);
        }
        if crate::runtime::native_methods::state_supply_child_taps::forget_supply_child_tap_on_done(&done_cb) {
            return Ok(false);
        }
        // A `whenever`'s end marker runs its callbacks unless `last` in the
        // body did so already.
        if crate::runtime::whenever_end::is_whenever_end(&done_cb) {
            return self.end_whenever_by_done(&done_cb);
        }
        // A done chain bundles several done callbacks (e.g. a whenever's LAST
        // phaser plus the enclosing supply's done-group marker) into the single
        // `done => ...` slot of a chained inner tap. Fire each in order; a
        // member that completed the supply itself short-circuits the rest
        // (see the doc comment above).
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = done_cb.view()
            && class_name == crate::sym!("__SupplyDoneChain")
        {
            if let Some(ValueView::Array(cbs, ..)) =
                attributes.as_map().get(crate::sym!("callbacks")).map(|v| v.view())
            {
                for cb in cbs.iter().cloned().collect::<Vec<_>>() {
                    if self.invoke_done_callback(cb)? {
                        return Ok(true);
                    }
                }
            }
            return Ok(false);
        }
        // A close marker fires the supply's CLOSE-phaser callbacks (registered
        // on the emitter) when the supply terminates normally. Taking them
        // gives run-once across normal termination and an explicit tap close.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = done_cb.view()
            && class_name == crate::sym!("__SupplyCloseMarker")
            && let Some(ValueView::Int(cid)) = attributes
                .as_map()
                .get(crate::sym!("close_supplier_id"))
                .map(|v| v.view())
        {
            // The block's done group fires this once every counted `whenever`
            // has finished (#12880). Its nested `whenever` taps are not closed
            // here (#12864): a nested one is a member of the same group, so
            // it has finished too or is not counted.
            for cb in take_supplier_close_callbacks(cid as u64) {
                self.call_sub_value(cb, vec![])?;
            }
            return Ok(false);
        }
        // When an on-demand supply with `whenever`s completes via `done` (an
        // explicit `done` in the block or a `done` inside a whenever body), the
        // whole supply finishes: its close callbacks (CLOSE phasers and each
        // whenever source's on-close) run once and the downstream `done`
        // handler fires.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = done_cb.view()
            && class_name == crate::sym!("__SupplyOnDemandComplete")
        {
            let attrs = attributes.as_map();
            if let Some(ValueView::Int(cid)) = attrs.get("close_supplier_id").map(|v| v.view()) {
                self.close_supply_child_taps(cid as u64)?;
                for cb in take_supplier_close_callbacks(cid as u64) {
                    self.call_sub_value(cb, vec![])?;
                }
            }
            // `done` inside a `whenever` body ends the enclosing supply the
            // same way an explicit `Supplier.done` does: tear down the
            // `whenever`s' upstream subscriptions so the source stops
            // reaching this (now-complete) block's body for later emits.
            if let Some(upstream_taps) = attrs.get("upstream_taps") {
                self.close_upstream_taps(upstream_taps)?;
            }
            // The downstream done can itself be a marker: a supply block
            // tapped by another block's `whenever` gets that whenever's LAST
            // phasers and its block's done-group marker as one done chain,
            // which only `invoke_done_callback` knows how to run (#18472).
            if let Some(down) = attrs.get("done_cb")
                && supply_has_active_callback(down)
            {
                if down.as_sub().is_some() {
                    let _ = self.call_sub_value(down.clone(), vec![]);
                } else {
                    self.invoke_done_callback(down.clone())?;
                }
            }
            return Ok(false);
        }
        // A shared on-demand Supply completes its output when the source's
        // whenever done-group reaches zero. Mark that output done before
        // invoking the first subscriber's callback so every current
        // subscriber is notified through the same completion edge, then drop
        // the terminal state: the shared output is a plain Supplier in raku,
        // so a tap made after completion sees nothing, not a replayed `done`
        // (#10866).
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = done_cb.view()
            && class_name == crate::sym!("__SupplySharedDone")
        {
            let attrs = attributes.as_map();
            let Some(ValueView::Int(supplier_id)) = attrs.get("supplier_id").map(Value::view)
            else {
                return Ok(false);
            };
            let supplier_id = supplier_id as u64;
            supplier_done(supplier_id);
            for subscriber_done in take_supplier_done_callbacks(supplier_id) {
                if self.invoke_done_callback(subscriber_done)? {
                    break;
                }
            }
            if let Some(done_cb) = attrs.get("done_cb")
                && supply_has_active_callback(done_cb)
            {
                self.call_sub_value(done_cb.clone(), vec![])?;
            }
            supplier_reset(supplier_id);
            return Ok(false);
        }
        self.call_end_phaser(done_cb, Vec::new())
    }

    /// Call a `whenever`'s LAST phaser, or a downstream `done => ...` handler,
    /// with `args`. `true` when it completed the enclosing supply block.
    // Cost: O(1) plus the callback.
    pub(crate) fn call_end_phaser(
        &mut self,
        done_cb: Value,
        args: Vec<Value>,
    ) -> Result<bool, RuntimeError> {
        // A plain callback here is typically a `whenever`'s LAST phaser (or a
        // downstream `done => ...` handler). A LAST body may itself contain
        // `done` — the `LAST done;` idiom Cro::HTTP2::GeneralParser uses to
        // complete the enclosing supply block once its input source finishes.
        // The supply-body desugar rewrites that `done` to `$emitter.done()`
        // followed by a `SupplyBodyDone` control signal, and a bare `done`
        // reached via a nested sub call raises a raw react-done signal.
        // Dispatching via bare `call_sub_value` let both escape this call:
        // `invoke_done_callback_or_quit` re-propagated them and the producer's
        // own `.done()` call site aborted with an empty runtime error. Handle
        // them here exactly the way `call_supply_tap` handles the whenever
        // body's own `done`.
        let (emitter, stamped) = Self::whenever_tap_emitter(&done_cb);
        let emitter_sid = emitter.as_ref().and_then(crate::runtime::supply_promise::emitter_supplier_id_of);
        let done_before = emitter_sid.map(supplier_done_call_count);
        if let Some(ref e) = emitter {
            self.async_state.active_supply_emitters.push(e.clone());
        }
        // Only a stamped callback (one written inside a `supply` block) has a
        // consumer for a react-done signal; hold the guard for it so a bare
        // `done` in a nested sub raises the consumable signal form. An
        // unstamped callback keeps today's behavior (`done` becomes
        // X::ControlFlow, routed by `invoke_done_callback_or_quit`).
        let react_done_handler =
            stamped.then(crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new);
        let res = self
            .call_sub_value(done_cb, args)
            .and_then(|value| self.sink_callback_value(&value));
        drop(react_done_handler);
        if emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        match (res, stamped, emitter) {
            // The desugar's own terminator — its preceding `$emitter.done()`
            // already completed the supply; just absorb the signal and stop
            // the rest of this source's done-callback batch.
            (Err(err), ..) if err.is_supply_body_done() => Ok(true),
            // A raw `done` signal from a stamped callback completes the
            // enclosing supply block, same as in a whenever body.
            (Err(err), true, Some(e)) if err.is_react_done() => {
                self.call_method_with_values(e, "done", vec![])?;
                Ok(true)
            }
            // The callback may have completed the supply through the emitter
            // without a signal escaping; the emitter's done-call count is the
            // authoritative record (same discriminator `run_on_demand_body`
            // uses for "did the body complete *this* supply?").
            (res, ..) => res.map(|_| match (emitter_sid, done_before) {
                (Some(sid), Some(before)) => supplier_done_call_count(sid) > before,
                _ => false,
            }),
        }
    }

    /// Like `invoke_done_callback`, but a die escaping the callback (the
    /// established shape: a `whenever`'s `LAST` phaser body throwing, e.g.
    /// `Cro::HTTP::RawBodyParser::ContentLength`'s "connection closed too
    /// soon" check) routes to `supplier_id`'s own quit callbacks instead of
    /// propagating out of the `.done()`/emit-completion call that triggered
    /// it. Mirrors the established whenever-body-emit die-to-quit
    /// conversion in the `"emit"` arm of `native_supplier_methods.rs`
    /// (`SupplierEmitAction::Call`) byte-for-byte, including its silent-drop
    /// behavior when nothing registered a `quit =>` handler — real Raku
    /// terminates the supply via quit either way, but mutsu's existing
    /// contract (already exercised by that sibling site) is that an
    /// unobserved quit is simply not delivered anywhere, not resurfaced as
    /// an error from the unrelated call that happened to trigger done.
    ///
    /// Returns `true` when the callback died and was converted to a quit, or
    /// completed the enclosing supply itself via `done` (see
    /// [`Self::invoke_done_callback`]) — the caller's
    /// `take_supplier_done_callbacks(supplier_id)` loop must stop delivering
    /// the rest of that batch then (e.g. the enclosing whenever-done-group
    /// marker that would otherwise still fire the downstream `done =>`
    /// handler right after): a supply terminates via either `done` or
    /// `quit`, never both, and only once.
    pub(super) fn invoke_done_callback_or_quit(
        &mut self,
        done_cb: Value,
        supplier_id: u64,
    ) -> Result<bool, RuntimeError> {
        match self.invoke_done_callback(done_cb) {
            Ok(completed_supply) => Ok(completed_supply),
            Err(err) => {
                // A `return` inside the callback targets its lexically
                // enclosing routine: propagate unchanged, not a supply failure.
                if self.leaves_running_routine(&err)
                    || (err.return_value.is_some() && !err.is_return())
                {
                    return Err(err);
                }
                // `last` inside a whenever body ends the enclosing supply;
                // propagate the control signal unchanged so the supply
                // machinery consumes it. (`done` and the desugared
                // `SupplyBodyDone` no longer reach here — `invoke_done_callback`
                // consumes them against the callback's own stamped emitter.)
                if err.is_react_done() || err.is_last() || err.is_supply_body_done() {
                    return Err(err);
                }
                // `next` skips the rest of this body run — not a supply failure.
                if err.is_next() {
                    return Ok(false);
                }
                let reason = err
                    .exception
                    .as_deref()
                    .cloned()
                    .unwrap_or_else(|| Value::str(err.message.to_string()));
                // ADR-0031: the downstream tap's quit => handler for a
                // whenever-subscribed source lives on the enclosing supply
                // block's emitter (Decision A), not on this source's own
                // `supplier_id` — reach it via the serialize-group link, same
                // as the `Supplier."quit"` unhandled-QUIT-phaser arm.
                let (own, of_block) = take_supplier_quit_callbacks_via_group(supplier_id);
                for qcb in own.into_iter().chain(of_block) {
                    self.call_supply_quit_handler(qcb, reason.clone())?;
                }
                Ok(true)
            }
        }
    }




    /// Env key through which a whenever body learns the done group of its
    /// enclosing supply block, so a nested `whenever` registered at dispatch
    /// time (inside the body) can join the group and keep the supply open.
    pub(super) const WHENEVER_DONE_GROUP_ENV_KEY: &'static str = "__mutsu_whenever_done_group";

    /// Env key naming the emitter of the `supply` block a callback was written
    /// in, so [`Interpreter::call_supply_tap`] can make that emitter the
    /// innermost dynamically active one while the callback runs.
    ///
    /// The captured env alone cannot answer this. A callback captures the whole
    /// live env, so when an inner `supply` block's body runs *inside* an outer
    /// supply's `whenever` body, the inner block's callbacks capture both
    /// blocks' `__mutsu_supply_emitter_N` bindings — and picking one by scanning
    /// for the prefix is a `HashMap`-order lottery. Recorded here at callback
    /// creation time, where `active_supply_emitters.last()` is unambiguously the
    /// enclosing block.
    pub(crate) const WHENEVER_EMITTER_ENV_KEY: &'static str = "__mutsu_whenever_emitter";








    pub(crate) fn runtime_error_from_supply_reason(reason: Value) -> RuntimeError {
        let message = reason.to_string_value();
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(reason));
        err
    }


    /// Run a single `whenever` QUIT phaser body with `reason` bound as `$_`,
    /// reporting how it handled the exception:
    /// - `Unhandled`: nothing matched, or the phaser threw: the quit goes on
    ///   with the exception it carries.
    /// - `Handled`: a `when`/`default` matched (or `succeed`) but it did not
    ///   call `done`, so the caller still completes the supply with done.
    /// - `Err`: it leaves the routine around the block with `return` or `fail`.
    /// - `HandledViaDone`: it called `done`, which rewrites to
    ///   `$emitter.done()` + return — the emitter completion already fired the
    ///   downstream done, so the caller must NOT fire it again.
    pub(super) fn run_whenever_quit_phaser(
        &mut self,
        quit_cb: Value,
        reason: Value,
    ) -> Result<QuitOutcome, RuntimeError> {
        let saved_when = self.topic_state.when_matched();
        self.topic_state.set_when_matched(false);
        // Per-thread, not per-process: the phaser body runs synchronously here,
        // so only a `done` raised on this thread can be its doing.
        let done_before = thread_supplier_done_count();
        let (emitter, stamped) = Self::whenever_tap_emitter(&quit_cb);
        let emitter = emitter.filter(|_| stamped);
        // A bare `done` in a routine the phaser calls completes the block too.
        let done_handler = emitter
            .as_ref()
            .map(|_| crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new());
        let result = self.call_sub_value(quit_cb, vec![reason.clone()]);
        drop(done_handler);
        let matched = self.topic_state.when_matched();
        self.topic_state.set_when_matched(saved_when);
        // If the phaser called `done` (it ran `$emitter.done()`), the supply
        // was already completed via the emitter — don't let the caller fire the
        // downstream done a second time. The `done` rewrite returns from the
        // phaser sub normally, so this is the reliable signal.
        if thread_supplier_done_count() > done_before {
            return Ok(QuitOutcome::HandledViaDone);
        }
        if let Some(emitter) = emitter
            && matches!(&result, Err(err) if err.is_react_done())
        {
            self.call_method_with_values(emitter, "done", vec![])?;
            return Ok(QuitOutcome::HandledViaDone);
        }
        Ok(match result {
            Ok(_) if matched => QuitOutcome::Handled,
            Ok(_) => QuitOutcome::Unhandled(reason),
            Err(err) if err.is_react_done() || err.is_succeed() => QuitOutcome::Handled,
            Err(err) if self.leaves_running_routine(&err) => return Err(err),
            Err(err) => QuitOutcome::Unhandled(super::supply_promise::quit_reason_of(&err)),
        })
    }
}

pub(super) fn supply_has_active_callback(callback: &Value) -> bool {
    !callback.is_nil()
}

/// Deliver a failure raised by *producer* code running on a detached
/// act loop (`native_methods::act_loop`) to the enclosing supply's `quit =>`
/// handlers (issue #8185).
///
/// `err` is a `die` from a `supply { }` block's `whenever` body, or a Rust
/// panic the act loop's `guard_worker_panic` boundary has already converted
/// into a catchable `X::AdHoc` ("Internal error: ..."). Either way raku
/// treats it as that supply quitting, so it belongs on the downstream tap's
/// quit handler rather than on the process-killing unhandled-exception
/// path the act loop otherwise takes.
///
/// `supplier_id` is the enclosing supply block's emitter; the handlers are
/// reached through the serialize-group link for the same reason
/// `invoke_supply_done_callback_for_supplier` does it
/// (ADR-0031 Decision A) — a whenever-subscribed source's downstream
/// handler lives on that emitter, not on the source's own supplier.
///
/// Returns `Ok(false)` when no handler is registered, leaving the caller to
/// report the failure loudly exactly as before, and `Err` when a handler
/// itself failed — that error takes the same loud path, so a broken quit
/// handler cannot make a supply failure disappear either. A control signal
/// from a handler (`done`/`last`, which a quit handler commonly ends with)
/// counts as delivered. On success the emitter is also marked quit so the
/// supply's other sinks and pending promises see the terminal state instead
/// of waiting on a producer that is gone.
pub(in crate::runtime) fn deliver_act_loop_producer_quit(
    interp: &mut Interpreter,
    supplier_id: u64,
    err: &RuntimeError,
) -> Result<bool, RuntimeError> {
    let (mut quit_cbs, of_block) = take_supplier_quit_callbacks_via_group(supplier_id);
    quit_cbs.extend(of_block);
    if quit_cbs.is_empty() {
        return Ok(false);
    }
    let reason = err
        .exception
        .as_deref()
        .cloned()
        .unwrap_or_else(|| Value::str(err.message.to_string()));
    let mut handler_err = None;
    for qcb in quit_cbs {
        match interp.call_supply_quit_handler(qcb, reason.clone()) {
            Ok(()) => {}
            Err(e)
                if e.is_react_done()
                    || e.is_last()
                    || e.is_supply_body_done()
                    || e.is_next() => {}
            Err(e) => {
                handler_err.get_or_insert(e);
            }
        }
    }
    crate::runtime::native_methods::supplier_quit(supplier_id, reason);
    match handler_err {
        Some(e) => Err(e),
        None => Ok(true),
    }
}

/// Marker registered on the emitter's done so that a supply terminating via
/// `done` fires every whenever source's on-close callbacks plus the
/// downstream done handler.
pub(super) fn make_on_demand_complete_marker(
    done_cb: Option<Value>,
    close_supplier_id: u64,
    upstream_taps: Vec<Value>,
) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert(
        "close_supplier_id".to_string(),
        Value::int(close_supplier_id as i64),
    );
    if let Some(cb) = done_cb {
        attrs.insert("done_cb".to_string(), cb);
    }
    if !upstream_taps.is_empty() {
        attrs.insert("upstream_taps".to_string(), Value::array(upstream_taps));
    }
    Value::make_instance(crate::sym!("__SupplyOnDemandComplete"), attrs)
}

pub(super) fn make_shared_supply_done_marker(supplier_id: u64, done_cb: Value) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("supplier_id".to_string(), Value::int(supplier_id as i64));
    attrs.insert("done_cb".to_string(), done_cb);
    Value::make_instance(crate::sym!("__SupplySharedDone"), attrs)
}

/// Return a copy of `sub` whose captured env additionally binds `key` to
/// `val` (CoW — the original sub and its env are untouched). Non-Sub values
/// pass through unchanged.
pub(super) fn sub_with_env_key(sub: &Value, key: &str, val: Value) -> Value {
    if let Some(data) = sub.as_sub() {
        let mut new_data = data.clone();
        new_data.env.insert(key.to_string(), val);
        Value::from_sub_data(new_data)
    } else {
        sub.clone()
    }
}

/// A copy of `sub` whose `source_file` records the file its body was
/// WRITTEN in, when it does not already carry one.
///
/// A code object built at runtime from an AST body (`Value::make_sub*`)
/// records no source file, so compunit-scoped resolution
/// (`Interpreter::executing_unit_sym`, and through it
/// `unit_private_routine` and `prelude_visible_here`) could not tell which
/// compunit it belongs to and fell back to whoever dispatched it. For a
/// `whenever` callback that is the emitting scope, which is arbitrary and
/// usually the main script — so a `supply`/`whenever` body written in a
/// module could not reach the module's own private routines. The bodies in
/// question are lexically inside the code that is running when they are
/// built, so `executing_source_file()` at that moment is the answer.
pub(crate) fn sub_with_source_file(sub: Value, file: Option<&str>) -> Value {
    let Some(file) = file else { return sub };
    match sub.as_sub() {
        Some(data) if data.source_file.is_none() => {
            let mut new_data = data.clone();
            new_data.source_file = Some(crate::symbol::Symbol::intern(file));
            Value::from_sub_data(new_data)
        }
        _ => sub,
    }
}

/// Bundle several done callbacks into one value for the single `done =>`
/// slot of a chained inner tap. `invoke_done_callback` fires each in order.
pub(super) fn make_supply_done_chain(callbacks: Vec<Value>) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("callbacks".to_string(), Value::array(callbacks));
    Value::make_instance(crate::sym!("__SupplyDoneChain"), attrs)
}

/// Wrap the real outer tap callback with a Supply's `do_callbacks` chain,
/// so a `.do($cb)` derived from an on-demand source still runs `$cb` for
/// values delivered *asynchronously* through a nested `whenever` — not
/// just ones the body `emit`s synchronously (those already go through the
/// `do_cbs` loop directly). `call_supply_tap` unwraps this marker before
/// invoking the callback.
pub(super) fn make_supply_do_wrapped_tap(do_callbacks: Vec<Value>, real_tap: Value) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("do_callbacks".to_string(), Value::array(do_callbacks));
    attrs.insert("real_tap".to_string(), real_tap);
    Value::make_instance(crate::sym!("__SupplyDoWrappedTap"), attrs)
}

/// Register `tap_cb` as `emitter_supplier_id`'s outer subscriber, wrapping
/// it with `attrs`'s `do_callbacks` first when present (see
/// `make_supply_do_wrapped_tap`).
pub(super) fn register_outer_tap_with_do_callbacks(
    attrs: &AttrMap,
    emitter_supplier_id: u64,
    tap_cb: &Value,
    delay_seconds: f64,
) {
    let registered = match attrs.get("do_callbacks").map(Value::view) {
        Some(ValueView::Array(cbs, ..)) if !cbs.is_empty() => {
            make_supply_do_wrapped_tap(cbs.to_vec(), tap_cb.clone())
        }
        _ => tap_cb.clone(),
    };
    register_supplier_tap(emitter_supplier_id, registered, delay_seconds);
}

/// Marker registered as a done callback so the emitter's CLOSE-phaser
/// callbacks fire when the supply terminates normally.
pub(super) fn make_supply_close_marker(close_supplier_id: u64) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert(
        "close_supplier_id".to_string(),
        Value::int(close_supplier_id as i64),
    );
    Value::make_instance(crate::sym!("__SupplyCloseMarker"), attrs)
}

/// Create a WheneverDoneGroup marker Value for registering as a done
/// callback on inner suppliers.
pub(super) fn make_whenever_done_group_marker(group_id: u64) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("group_id".to_string(), Value::int(group_id as i64));
    Value::make_instance(crate::sym!("__WheneverDoneGroup"), attrs)
}

pub(super) fn supply_is_terminated(attributes: &AttrMap) -> bool {
    supplier_id_from_attrs(attributes)
        .map(|supplier_id| {
            let (_, done, quit_reason) = supplier_status(supplier_id);
            done || quit_reason.is_some()
        })
        .unwrap_or_else(|| {
            attributes.get("done").map(Value::truthy).unwrap_or(false)
                || attributes.contains_key("quit_reason")
        })
}
