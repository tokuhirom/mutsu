//! Streaming a tapped `supply { }` block's plain `emit`s to the tap (#11434).
//!
//! `run_on_demand_body` runs the block inside an emit-buffer frame. Before
//! this, a plain `.tap` saw every value only once the body had returned, when
//! the frame was replayed — so `supply { emit 'a'; sleep 0.3; emit 'b' }`
//! delivered `a` 0.3 s late. Rakudo runs the tap callback inside each `emit`.
//!
//! A tap now installs a [`TapStream`] on the body's frame. An `emit` on the
//! frame's own emitter hands the value straight to the tap (its `do`
//! callbacks, delay and throttle included) instead of buffering it. The
//! `whenever` subscription markers the body registers still go to the buffer
//! and are wired up after the body returns, which is also Rakudo's order: a
//! `whenever` in a supply block starts only once the block's setup finished,
//! so `supply { whenever $cold { emit $_ }; emit 3 }` delivers `3` first.
use super::*;

/// What kind of on-demand body a stream takes its values from: how that body
/// learns that nobody listens any more.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum StreamBody {
    /// A `supply { }` block: its next `emit` leaves the block.
    SupplyBlock,
    /// The native producer of a derived stage (`map`, `head`, ...), which
    /// taps its own source inside this body: a stopped stage closes that tap,
    /// so the source's stream stops too.
    DerivedStage,
    /// An explicit `Supply.on-demand(&producer)`: it runs to its end, and
    /// what it emits to a closed tap is dropped.
    #[default]
    Producer,
}

/// How a run of an on-demand body ended.
pub(crate) struct BodyRun {
    /// The body's own result; an `Err` as well when it quit its emitter and
    /// nobody was there to hear it yet (`quit_deferred`).
    pub(crate) result: Result<Value, RuntimeError>,
    /// The values nobody took while it ran.
    pub(crate) emitted: Vec<Value>,
    /// The body said `done` on its own emitter.
    pub(crate) ran_done: bool,
    /// The body quit its emitter, and the tap has been told.
    pub(crate) quit_delivered: bool,
    /// The body quit its emitter, and the caller has to tell the tap.
    pub(crate) quit_deferred: bool,
    /// The stream the caller passed: whether the tap stopped or failed.
    pub(crate) stream: Option<TapStream>,
}

/// What a tap does with the values its on-demand body emits while it runs.
#[derive(Debug)]
pub(crate) struct TapStream {
    pub(crate) tap_cb: Value,
    pub(crate) do_cbs: Vec<Value>,
    pub(crate) delay_seconds: f64,
    pub(crate) throttle_limit: Option<usize>,
    /// Values delivered so far (paces `throttle_limit`).
    pub(crate) delivered: usize,
    /// The tap callback ran `done`/`last`: later values are dropped.
    pub(crate) stopped: bool,
    /// The tap callback died; the error unwinds the body and leaves `.tap`.
    pub(crate) failed: bool,
    /// `active_supply_emitters.len()` before the body's emitter was pushed.
    pub(crate) emitters_base: usize,
    /// The body the values come from.
    pub(crate) body: StreamBody,
}

/// How delivering one value to a tap ended.
pub(crate) enum TapStep {
    Continue,
    /// The tap callback ran `done`/`last`: stop delivering.
    Stop,
}

impl TapStream {
    // Cost: O(d), d = number of `do` callbacks.
    pub(crate) fn new(
        tap_cb: Value,
        do_cbs: Vec<Value>,
        delay_seconds: f64,
        throttle_limit: Option<usize>,
    ) -> Self {
        Self {
            tap_cb,
            do_cbs,
            delay_seconds,
            throttle_limit,
            delivered: 0,
            stopped: false,
            failed: false,
            emitters_base: 0,
            body: StreamBody::default(),
        }
    }
}

impl Interpreter {
    /// Deliver the `idx`-th value of a tap: pace it (`delay_seconds`, or one
    /// pause per `throttle_limit` values), run the `do` callbacks, then the tap
    /// callback. Shared by the post-body replay and the streaming `emit`.
    // Cost: O(d + t), d = `do` callbacks, t = cost of the tap callback.
    pub(crate) fn deliver_tap_value(
        &mut self,
        tap_cb: &Value,
        do_cbs: &[Value],
        delay_seconds: f64,
        throttle_limit: Option<usize>,
        idx: usize,
        v: &Value,
    ) -> Result<TapStep, RuntimeError> {
        if let Some(limit) = throttle_limit {
            if limit > 0 && idx.is_multiple_of(limit) {
                crate::runtime::native_methods::sleep_for_supply_delay(delay_seconds);
            }
        } else {
            crate::runtime::native_methods::sleep_for_supply_delay(delay_seconds);
        }
        for cb in do_cbs {
            let answer = self.call_supply_callback(cb.clone(), vec![v.clone()])?;
            Self::unhandled_failure_error(&answer)?;
        }
        if !crate::runtime::native_supply_methods::supply_has_active_callback(tap_cb) {
            return Ok(TapStep::Continue);
        }
        // A `done`/`last` inside the tap callback completes the tap cleanly:
        // stop emitting and fall through to the done callback. It must not
        // surface as a runtime error (this is how
        // `(1..Inf).Supply.tap({ ...; done if ... })` terminates). The `match`
        // below handles `is_react_done()`/`is_last()` raised anywhere in this
        // call's dynamic extent — see `runtime::react_done_handler_depth`.
        let react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        let loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        // A `whenever` body driven by a chained on-demand source is a stamped
        // callback: make its own supply block's emitter the innermost active
        // one while it runs, as `call_supply_tap` does, so a bare `emit` in a
        // sub the body calls reaches that block (TAP's `parse-stream` emits
        // from a nested `sub emit-reset`).
        let (own_emitter, stamped) = Self::whenever_tap_emitter(tap_cb);
        let own_emitter = own_emitter.filter(|_| stamped);
        // `done` in the body ended the block, and with it this tap.
        let block = own_emitter.as_ref().and_then(super::supply_promise::emitter_supplier_id_of);
        if block.is_some_and(crate::runtime::whenever_end::block_is_over) {
            return Ok(TapStep::Stop);
        }
        if let Some(ref e) = own_emitter {
            self.async_state.active_supply_emitters.push(e.clone());
        }
        let tap_result = self.call_sunk_supply_callback(tap_cb.clone(), vec![v.clone()]);
        if own_emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        drop(loop_handler);
        drop(react_done_handler);
        match tap_result {
            Ok(_) => Ok(TapStep::Continue),
            Err(err) if err.is_react_done() || err.is_last() || err.is_supply_body_done() => {
                // `last` ends the `whenever` here and now, whatever its source
                // does next.
                if err.is_own_last()
                    && let Some(marker) = crate::runtime::whenever_end::whenever_end_marker_of(tap_cb)
                {
                    self.end_whenever_by_last(&marker, v)?;
                }
                Ok(TapStep::Stop)
            }
            // `next` inside a whenever body (this tap callback is the body when
            // a chained on-demand supply drives it) skips the rest of the body
            // for THIS value only.
            Err(err) if err.is_next() => Ok(TapStep::Continue),
            Err(err) => Err(err),
        }
    }

    /// Collect an emission on the supplier `sid` into the innermost emit
    /// frame it belongs to — or, when that frame streams to a tap, deliver it
    /// to the tap right away. A no-op when no frame takes the emission.
    // Cost: O(1) when buffering; the tap delivery when streaming.
    pub(super) fn supply_emit_collect(
        &mut self,
        sid: Option<u64>,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let streams = match self.async_state.supply_emit_buffer.last() {
            Some(frame) => {
                frame.tap_stream.is_some() && frame.owner.is_some() && frame.owner == sid
            }
            None => false,
        };
        if !streams {
            if let Some(buf) = self.async_state.supply_emit_frame_for(sid) {
                buf.push(value.clone());
            }
            return Ok(());
        }
        self.stream_to_tap(value)
    }

    /// Whether the tap of the innermost running on-demand body wants no more
    /// values: a native producer of an endless source ends on it.
    // Cost: O(1).
    pub(super) fn tap_of_body_stopped(&self) -> bool {
        self.async_state
            .supply_emit_buffer
            .last()
            .and_then(|frame| frame.tap_stream.as_ref())
            .is_some_and(|stream| stream.stopped)
    }

    /// Hand `value` to the tap streaming from the innermost emit frame.
    ///
    /// The tap callback runs exactly as it did when the frame was replayed
    /// after the body: with the body's frame and its emitters set aside, so
    /// an `emit` it makes (a stamped `whenever` body re-emitting into its own
    /// supply block) reaches that block rather than this body's buffer.
    // Cost: O(d + t), see `deliver_tap_value`.
    fn stream_to_tap(&mut self, value: &Value) -> Result<(), RuntimeError> {
        let Some(mut frame) = self.async_state.supply_emit_buffer.pop() else {
            return Ok(());
        };
        let Some(mut stream) = frame.tap_stream.take() else {
            self.async_state.supply_emit_buffer.push(frame);
            return Ok(());
        };
        if stream.stopped {
            let leaves_block = stream.body == StreamBody::SupplyBlock;
            frame.tap_stream = Some(stream);
            self.async_state.supply_emit_buffer.push(frame);
            // An `emit` in a supply block whose tap is closed ends the block,
            // as rakudo's does (#23525).
            return if leaves_block {
                Err(RuntimeError::supply_body_done_signal())
            } else {
                Ok(())
            };
        }
        let base = stream
            .emitters_base
            .min(self.async_state.active_supply_emitters.len());
        let body_emitters = self.async_state.active_supply_emitters.split_off(base);
        let idx = stream.delivered;
        stream.delivered += 1;
        self.async_state.stage_stopped = false;
        let step = self.deliver_tap_value(
            &stream.tap_cb,
            &stream.do_cbs,
            stream.delay_seconds,
            stream.throttle_limit,
            idx,
            value,
        );
        self.async_state
            .active_supply_emitters
            .extend(body_emitters);
        // The stage this value went to finished on its own (a `head` that has
        // its count) and closed its source tap: this stream.
        let stage_stopped = std::mem::take(&mut self.async_state.stage_stopped);
        if stage_stopped {
            stream.stopped = true;
            self.async_state.stage_stopped = stream.body == StreamBody::DerivedStage;
        }
        let result = match step {
            Ok(TapStep::Continue) => Ok(()),
            Ok(TapStep::Stop) => {
                stream.stopped = true;
                Ok(())
            }
            Err(err) => {
                stream.stopped = true;
                stream.failed = true;
                Err(err)
            }
        };
        frame.tap_stream = Some(stream);
        self.async_state.supply_emit_buffer.push(frame);
        result
    }
}
