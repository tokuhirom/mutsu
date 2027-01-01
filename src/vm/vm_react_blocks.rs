//! The life of a `supply { ... }` block that a react flattened into its drive
//! loop: wiring the block's own `whenever`s, and ending the block.
//!
//! A `whenever` whose source is a `supply { ... }` block has no source of its
//! own to listen to: the block's `whenever`s become subscriptions of the drive
//! loop, tagged with the block's emitter (`emitter_supplier_id`), and a
//! source-less subscription (`block`) stands for the block itself. It carries
//! the phasers of the `whenever` that reads the block, and is itself tagged
//! with the block that `whenever` is written in, so blocks nest.
//!
//! A block ends when its body or one of its `whenever`s calls `done`, when it
//! quits, when its reader is finished with it, or when nothing it opened is
//! left running. [`Interpreter::settle_blocks`] is the one place that decides
//! this and runs the phasers.
use super::*;
use crate::runtime::native_methods::{
    supplier_closes_first, supplier_done, supplier_note_whenever_end, supplier_quit,
};
use crate::runtime::react_whenever::{ReactSubscription, SupplyDrivePolicy, value_array_items};
use crate::runtime::supply_promise::{emitter_supplier_id_of, quit_reason_of};
use crate::value::SharedPromise;

/// A supply block whose body has run, about to be settled or kept open.
pub(super) struct StartedBlock {
    /// The supplier behind the block's emitter.
    pub(super) sid: u64,
    pub(super) done_promise: SharedPromise,
    /// The `whenever` that reads the block.
    pub(super) callback: Value,
    pub(super) whenever_id: Option<u64>,
    pub(super) last_callbacks: Vec<Value>,
    pub(super) quit_callbacks: Vec<Value>,
    /// The `.on-close` callbacks of the supply itself.
    pub(super) on_close: Vec<Value>,
    pub(super) ran_done: bool,
}

/// The id of the `whenever` that registered `marker`.
// Cost: O(1).
pub(super) fn marker_whenever_id(marker: &Value) -> Option<u64> {
    let ValueView::Array(items, ..) = marker.view() else {
        return None;
    };
    match items.get(4).map(Value::view) {
        Some(ValueView::Int(id)) if id >= 0 => Some(id as u64),
        _ => None,
    }
}

/// The supply block the `whenever` behind `marker` is written in.
// Cost: O(1) for a stamped callback, else O(e), e = names it captured.
fn marker_block(marker: &Value) -> Option<u64> {
    let ValueView::Array(items, ..) = marker.view() else {
        return None;
    };
    crate::runtime::Interpreter::whenever_tap_emitter(items.get(1)?)
        .0
        .as_ref()
        .and_then(emitter_supplier_id_of)
}

/// Is the source of `marker` one that only `build_react_subscriptions` reads:
/// a bare `Channel`, or a live per-tap recipe?
// Cost: O(1).
fn needs_full_builder(marker: &Value) -> bool {
    let ValueView::Array(items, ..) = marker.view() else {
        return false;
    };
    match items.first().map(Value::view) {
        Some(ValueView::Channel(_)) => true,
        Some(ValueView::Instance { attributes, .. }) => attributes
            .as_map()
            .contains_key(crate::runtime::Interpreter::LIVE_RECIPE_KEY),
        _ => false,
    }
}

impl Interpreter {
    /// Subscribe the drive loop to the `whenever`s in `emitted`, which belong
    /// to the supply block `sid`, and hand plain values to `callback`.
    ///
    /// The inner result is `Ok(true)` when a body ended the react, and `Err`
    /// when the block died of one of its sources: its quit. A signal that
    /// leaves the react comes back as the outer `Err`.
    // Cost: O(m) plus the bodies it runs, m = values in `emitted`.
    pub(super) fn wire_block_whenevers(
        &mut self,
        emitted: Vec<Value>,
        callback: &Value,
        sid: u64,
        done_promise: &SharedPromise,
        react_subs: &mut Vec<ReactSubscription>,
        depth: usize,
    ) -> Result<Result<bool, RuntimeError>, RuntimeError> {
        for v in emitted {
            // Nobody reads the block any more: the rest of it opens nothing.
            if self.reader_of_callback_ended(callback) {
                break;
            }
            if !crate::runtime::Interpreter::is_supply_subscription_registration(&v) {
                match self.call_react_callback(callback, vec![v]) {
                    Err(e) if e.is_react_done() => return Ok(Ok(true)),
                    Err(e) if e.is_next() => {}
                    Err(e) if e.is_return() => return Err(e),
                    Err(e) => return Ok(Err(e)),
                    Ok(_) => {}
                }
                continue;
            }
            let before = react_subs.len();
            let outcome = if needs_full_builder(&v) {
                self.build_react_subscriptions(&[v], react_subs, &mut None)
            } else if let Some(mut sub) = self.value_to_react_subscription(&v) {
                sub.whenever_id = marker_whenever_id(&v);
                react_subs.push(sub);
                Ok(false)
            } else {
                match self.register_nested_on_demand_source(&v, react_subs, depth) {
                    Ok(Some(early)) => Ok(early),
                    Ok(None) => self.replay_static_whenever_of_body(&v)?,
                    Err(e) => Err(e),
                }
            };
            for sub in &mut react_subs[before..] {
                if sub.emitter_supplier_id.is_none() {
                    sub.emitter_supplier_id = Some(sid);
                    // One that stands for a block of its own ends with that.
                    if sub.block.is_none() {
                        sub.on_demand_done = Some(done_promise.clone());
                    }
                }
            }
            match outcome {
                Ok(false) => {}
                Err(e) if e.is_react_done() || e.is_return() => return Err(e),
                ended => return Ok(ended),
            }
        }
        Ok(Ok(false))
    }

    /// The body of `block` has run and its `whenever`s are wired, from
    /// `first` on in `react_subs`: end the block when it opened nothing that
    /// is still running, else leave a subscription that stands for it.
    /// `Ok(true)` when a phaser ended the react.
    // Cost: O(s + p) plus the phasers, s = new subscriptions, p = markers
    // waiting to be adopted.
    pub(super) fn finish_block_start(
        &mut self,
        block: StartedBlock,
        react_subs: &mut Vec<ReactSubscription>,
        first: usize,
    ) -> Result<bool, RuntimeError> {
        let sid = block.sid;
        let open = react_subs[first..]
            .iter()
            .any(|s| !s.done && s.emitter_supplier_id == Some(sid))
            || self.block_has_pending_whenever(sid);
        if open {
            react_subs.push(ReactSubscription {
                whenever_id: block.whenever_id,
                close_callbacks: block.on_close,
                quit_callbacks: block.quit_callbacks,
                last_callbacks: block.last_callbacks,
                on_demand_done: Some(block.done_promise),
                block: Some(sid),
                ..ReactSubscription::new(block.callback)
            });
            return Ok(false);
        }
        let reader_ended = self.block_reader_ended(sid);
        let closes_first = block.ran_done || supplier_closes_first(sid);
        supplier_done(sid);
        let lasts = if reader_ended {
            Vec::new()
        } else {
            block.last_callbacks
        };
        self.run_block_end_phasers(sid, &lasts, block.on_close, closes_first)
    }

    /// The body of the block `sid`, whose reader is the streaming consumer at
    /// `stream_idx`, or a `whenever` replayed in it died with `quit` before the
    /// block was wired: close the block, then hand its quit to the reader's
    /// `QUIT` phasers. `Ok(true)` when nothing is left of it, which includes a
    /// reader that is gone after a `last`.
    // Cost: O(c + q) plus the phasers, c = streaming consumers and close
    // callbacks, q = `quit_cbs`.
    pub(super) fn quit_block_start(
        &mut self,
        sid: u64,
        stream_idx: usize,
        quit_cbs: &[Value],
        quit: &mut RuntimeError,
        on_close: Vec<Value>,
    ) -> Result<bool, RuntimeError> {
        let (reader_ended, reader_died) = self
            .async_state
            .supply_stream_consumers
            .get(stream_idx)
            .map_or((false, false), |c| (c.ended || c.done, c.died));
        // The reader ran `done`, which ended the block it is written in.
        let block_done = self
            .async_state
            .supply_stream_consumers
            .get(stream_idx)
            .and_then(|c| Self::whenever_tap_emitter(&c.consumer_cb).0)
            .as_ref()
            .and_then(emitter_supplier_id_of)
            .is_some_and(crate::runtime::whenever_end::block_is_over);
        self.async_state
            .supply_stream_consumers
            .truncate(stream_idx);
        if reader_died && !quit.from_downstream_tap() {
            // A stage between the two made a quit of its own of it.
            quit.set_from_downstream_tap();
        }
        self.release_pending_whenevers(sid);
        self.close_block(sid, on_close)?;
        if (reader_ended || block_done) && !quit.from_downstream_tap() {
            return Ok(true);
        }
        self.deliver_supply_body_quit(quit_cbs, quit)
    }

    /// Run what ends a supply block that did not quit: the `LAST` phasers of
    /// its reader and the block's `CLOSE` phasers, which come first when
    /// `closes_first`. `Ok(true)` when a phaser ended the react.
    // Cost: O(l + c) plus the phasers.
    fn run_block_end_phasers(
        &mut self,
        sid: u64,
        lasts: &[Value],
        on_close: Vec<Value>,
        closes_first: bool,
    ) -> Result<bool, RuntimeError> {
        let mut on_close = Some(on_close);
        let mut ended = false;
        if closes_first {
            ended |= self.close_block(sid, on_close.take().unwrap_or_default())?;
        }
        let mut failure = None;
        for phaser in lasts {
            // A `done` ended what the phaser is written in: it does not see
            // the end of the source.
            if self.reader_of_callback_ended(phaser) || self.block_reader_is_done(sid) {
                break;
            }
            match self.call_react_callback(phaser, Vec::new()) {
                Ok(_) => {}
                Err(e) if e.is_react_done() => {
                    ended = true;
                    break;
                }
                Err(e) => {
                    failure = Some(e);
                    break;
                }
            }
        }
        if let Some(on_close) = on_close {
            ended |= self.close_block(sid, on_close)?;
        }
        match failure {
            Some(e) => Err(e),
            None => Ok(ended),
        }
    }

    /// Run the `CLOSE` phasers of the block `sid`, then the `.on-close`
    /// callbacks of the supply it makes. `Ok(true)` when one ended the react.
    // Cost: O(c) plus the callbacks.
    fn close_block(&mut self, sid: u64, on_close: Vec<Value>) -> Result<bool, RuntimeError> {
        self.run_supply_close_callbacks(sid)?;
        for cb in on_close {
            match self.call_react_callback(&cb, Vec::new()) {
                Err(e) if e.is_react_done() => return Ok(true),
                other => {
                    other?;
                }
            }
        }
        Ok(false)
    }

    /// The block `sid` has ended: the `whenever`s its bodies ran into and the
    /// loop has not adopted yet open nothing.
    // Cost: O(p), p = markers waiting to be adopted.
    fn release_pending_whenevers(&mut self, sid: u64) {
        let pending = std::mem::take(&mut self.async_state.pending_react_subscriptions);
        let (own, others): (Vec<Value>, Vec<Value>) = pending
            .into_iter()
            .partition(|marker| marker_block(marker) == Some(sid));
        self.async_state.pending_react_subscriptions = others;
        if let Some(waker) = self.async_state.current_react_waker.as_ref() {
            crate::runtime::react_setup::release_pending_subscriptions(&own, waker);
        }
    }

    /// Does a `whenever` of the block `sid` wait to be adopted by the loop?
    // Cost: O(p), p = markers waiting to be adopted.
    fn block_has_pending_whenever(&self, sid: u64) -> bool {
        self.async_state
            .pending_react_subscriptions
            .iter()
            .any(|marker| marker_block(marker) == Some(sid))
    }

    /// Did the `whenever` that reads the block `sid` end itself with `last`?
    // Cost: O(c), c = streaming consumers.
    fn block_reader_ended(&self, sid: u64) -> bool {
        self.async_state
            .supply_stream_consumers
            .iter()
            .any(|c| c.supplier_id == sid && c.ended)
    }

    /// Did a `done` end what the `whenever` that reads the block `sid` is
    /// written in?
    // Cost: O(c), c = streaming consumers.
    fn block_reader_is_done(&self, sid: u64) -> bool {
        self.async_state
            .supply_stream_consumers
            .iter()
            .any(|c| c.supplier_id == sid && c.done)
    }

    /// Did the `whenever` that reads the block `callback` is written in end
    /// itself with `last`, or did a `done` end the block? The block is closed then, and runs no more phasers.
    // Cost: O(c), c = streaming consumers.
    pub(super) fn reader_of_callback_ended(&self, callback: &Value) -> bool {
        Self::block_of_callback(callback).is_some_and(|sid| {
            crate::runtime::whenever_end::block_is_over(sid) || self.block_reader_ended(sid)
        })
    }

    /// The supply block the `whenever` with the body `callback` is written in.
    // Cost: O(1) for a stamped callback, else O(e), e = names it captured.
    pub(crate) fn block_of_callback(callback: &Value) -> Option<u64> {
        Self::whenever_tap_emitter(callback)
            .0
            .as_ref()
            .and_then(emitter_supplier_id_of)
    }

    /// The subscription of the running loop that stands for the block the
    /// `whenever` behind `marker` is written in, open or ended.
    // Cost: O(s), s = subscriptions.
    pub(super) fn block_of_marker(
        marker: &Value,
        react_subs: &[ReactSubscription],
    ) -> Option<usize> {
        let sid = marker_block(marker)?;
        react_subs.iter().position(|s| s.block == Some(sid))
    }

    /// Whose failure `err` is: that of the block `own` whose subscription
    /// raised it, or, when a value it emitted met a `whenever` that died, of
    /// the block that `whenever` is written in. `None` is the react itself.
    // Cost: O(1).
    pub(super) fn failing_block(
        &mut self,
        err: &mut RuntimeError,
        own: Option<u64>,
    ) -> Option<u64> {
        if err.control.is_some() {
            None
        } else if err.take_from_downstream_tap() {
            self.async_state.failed_consumer_block.take()
        } else {
            own
        }
    }

    /// Is `err` the `done` that a routine called in a body or phaser of the
    /// block `own` raised? It ends that block, and nothing around it (#25913).
    /// With no `own` it is the `done` of the react, or of the awaited block.
    /// Nor is it the signal an `emit` of that block raises once the reader of
    /// the block is over: the `done` was the reader's, which ends more than the
    /// block.
    // Cost: O(c), c = streaming consumers, plus what waits for the end of the block.
    pub(crate) fn ends_block(&self, err: &RuntimeError, own: Option<u64>) -> bool {
        match own {
            Some(sid)
                if err.is_react_done()
                    && err.exception.is_none()
                    && !self.block_reader_is_done(sid) =>
            {
                supplier_done(sid);
                true
            }
            _ => false,
        }
    }

    /// `err` left a body or phaser of a subscription of the block `own`: quit
    /// the block it belongs to, or return it when that is the react.
    // Cost: O(1).
    pub(super) fn fail_block(
        &mut self,
        mut err: RuntimeError,
        own: Option<u64>,
    ) -> Result<(), RuntimeError> {
        if self.ends_block(&err, own) {
            return Ok(());
        }
        match self.failing_block(&mut err, own) {
            Some(sid) => {
                supplier_quit(sid, quit_reason_of(&err));
                Ok(())
            }
            None => Err(err),
        }
    }

    /// Close everything the block `sid` still has running, the blocks its
    /// `whenever`s read included.
    // Cost: O(b * s) plus the callbacks, b = nested blocks, s = subscriptions.
    pub(super) fn retire_block(&mut self, sid: u64, react_subs: &mut [ReactSubscription]) {
        for i in 0..react_subs.len() {
            if react_subs[i].done || react_subs[i].emitter_supplier_id != Some(sid) {
                continue;
            }
            react_subs[i].done = true;
            let on_close = std::mem::take(&mut react_subs[i].close_callbacks);
            if let Some(inner) = react_subs[i].block {
                self.retire_block(inner, react_subs);
                supplier_done(inner);
                let _ = self.close_block(inner, on_close);
            } else {
                for cb in on_close {
                    let _ = self.call_react_callback(&cb, Vec::new());
                }
            }
        }
    }

    /// End every supply block that has nothing left to do, innermost first:
    /// run the phasers of the `whenever` that reads it and tell the block that
    /// `whenever` is written in. `Ok(true)` when that ended the react.
    // Cost: O(b * (s + p)) plus the phasers, b = blocks that end, s =
    // subscriptions, p = markers waiting to be adopted.
    pub(super) fn settle_blocks(
        &mut self,
        react_subs: &mut [ReactSubscription],
        policy: &SupplyDrivePolicy,
    ) -> Result<bool, RuntimeError> {
        while let Some(si) = self.next_ended_block(react_subs) {
            if self.end_block(react_subs, si, policy)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// The first open block that `done`, a quit, its reader, or the end of all
    /// it opened has ended.
    // Cost: O(s + p), s = subscriptions, p = markers waiting to be adopted.
    fn next_ended_block(&self, react_subs: &[ReactSubscription]) -> Option<usize> {
        if !react_subs.iter().any(|s| !s.done && s.block.is_some()) {
            return None;
        }
        let running: std::collections::HashSet<u64> = react_subs
            .iter()
            .filter(|s| !s.done)
            .filter_map(|s| s.emitter_supplier_id)
            .chain(
                self.async_state
                    .pending_react_subscriptions
                    .iter()
                    .filter_map(marker_block),
            )
            .collect();
        react_subs.iter().position(|s| {
            !s.done
                && s.block.is_some_and(|sid| {
                    !running.contains(&sid)
                        || s.on_demand_done.as_ref().is_some_and(|p| p.is_resolved())
                        || self.block_reader_ended(sid)
                })
        })
    }

    /// End the block that `react_subs[si]` stands for.
    // Cost: O(s) plus the phasers, s = subscriptions.
    fn end_block(
        &mut self,
        react_subs: &mut [ReactSubscription],
        si: usize,
        policy: &SupplyDrivePolicy,
    ) -> Result<bool, RuntimeError> {
        react_subs[si].done = true;
        let Some(sid) = react_subs[si].block else {
            return Ok(false);
        };
        let owner = react_subs[si].emitter_supplier_id;
        let on_close = std::mem::take(&mut react_subs[si].close_callbacks);
        let resolved = react_subs[si]
            .on_demand_done
            .clone()
            .filter(|p| p.is_resolved());
        self.retire_block(sid, react_subs);
        if let Some(quit) = resolved.as_ref().filter(|p| p.status() == "Broken") {
            let reason = quit.result_blocking();
            // The tap closes before its reader hears of the quit.
            let _ = self.close_block(sid, on_close);
            let quit_cbs = std::mem::take(&mut react_subs[si].quit_callbacks);
            return self.deliver_block_quit(&quit_cbs, reason, owner, policy);
        }
        let reader_ended = self.block_reader_ended(sid);
        if let Some(owner) = owner {
            supplier_note_whenever_end(owner, reader_ended);
        }
        let closes_first = resolved.is_some() || supplier_closes_first(sid);
        supplier_done(sid);
        let lasts = std::mem::take(&mut react_subs[si].last_callbacks);
        let lasts: &[Value] = if reader_ended { &[] } else { &lasts };
        match self.run_block_end_phasers(sid, lasts, on_close, closes_first) {
            Err(e) if e.control.is_none() => {
                self.fail_block(e, owner)?;
                Ok(false)
            }
            other => other,
        }
    }

    /// A source of a `whenever` quit with `reason`: run its `QUIT` phasers, or
    /// pass the quit on to `owner`, the block the `whenever` is written in, or
    /// to the react. `Ok(true)` when the loop has nothing left to do.
    // Cost: O(q) plus the phasers, q = `quit_cbs`.
    pub(super) fn deliver_block_quit(
        &mut self,
        quit_cbs: &[Value],
        reason: Value,
        owner: Option<u64>,
        policy: &SupplyDrivePolicy,
    ) -> Result<bool, RuntimeError> {
        for quit_cb in quit_cbs {
            if let Err(mut err) = self.call_whenever_quit_phaser(quit_cb.clone(), reason.clone()) {
                if self.ends_block(&err, owner) {
                    return Ok(false);
                }
                if let Some(block) = self.failing_block(&mut err, owner) {
                    supplier_quit(block, quit_reason_of(&err));
                    return Ok(false);
                }
                self.whenever_quit_failed(err, policy)?;
                return Ok(true);
            }
        }
        if !quit_cbs.is_empty() {
            return Ok(false);
        }
        if let Some(block) = owner {
            supplier_quit(block, reason);
            return Ok(false);
        }
        // The loop that drives a supply for its promise runs detached: no
        // `react` could die of the quit, so it breaks the promise.
        if let SupplyDrivePolicy::Promise { promise, .. } = policy {
            promise.break_with(reason, String::new(), String::new());
            return Ok(true);
        }
        let err = crate::runtime::Interpreter::runtime_error_from_supply_reason(reason);
        Err(self.wrap_react_died(err))
    }

    /// The phasers at `index` of a `whenever` marker (2: `LAST`, 3: `QUIT`).
    // Cost: O(p), p = phasers.
    pub(super) fn marker_phasers(items: &[Value], index: usize) -> Vec<Value> {
        items
            .get(index)
            .and_then(value_array_items)
            .unwrap_or_default()
    }
}
