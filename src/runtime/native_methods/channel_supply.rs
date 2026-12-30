//! `Channel.Supply`: an on-demand Supply whose every tap is one more consumer
//! of the channel queue.
//!
//! rakudo defines it as
//!
//! ```raku
//! method Supply(Channel:D:) {
//!     supply {
//!         whenever $!async-notify.unsanitized-supply.schedule-on($*SCHEDULER) {
//!             my \got = self.poll;
//!             if nqp::eqaddr(got, Nil) { done/die once closed }
//!             else { emit got }
//!         }
//!         loop { my \got = self.poll; last if nqp::eqaddr(got, Nil); emit got }
//!     }
//! }
//! ```
//!
//! so each tap drains the backlog when it starts, then polls the queue once per
//! send. Values are never broadcast and never emitted at send time behind the
//! queue's back: a value leaves the queue for exactly one consumer -- a tap, a
//! `receive`/`poll`, or a react `whenever` draining the channel -- and a value
//! sent before any tap existed stays queued for the first one (issue #9900).
//!
//! The Supply here is the same: an on-demand Supply with a native producer
//! (`__ChannelSupply`). Each tap runs the producer with its own emitter; the
//! producer emits the backlog (at most the values queued when the tap started,
//! rakudo's `$initial-items`) and attaches the emitter to the channel
//! (`SharedChannel::attach_tap`) with a notifier for the scheduler in effect
//! (ADR-21863). From then on [`Interpreter::notify_channel_taps`] -- run after
//! every `send`, `close` and `fail` -- makes every ready tap poll the queue
//! once: inline under a `CurrentThreadScheduler`, on the tap's own serialized
//! drain worker under the default `ThreadPoolScheduler`, through `.cue` under
//! any other scheduler. A poll on a closed and drained channel completes the
//! tap. Closing the `Tap` detaches the emitter and retires its worker. Because
//! the Supply is an ordinary on-demand one, `map`/`grep`/`head`, `.list`,
//! `await`, `.Promise` and a `whenever` inside a `supply { }` all tap it per
//! use, with no channel-specific code of their own. A react `whenever` on it
//! reads the `channel` attribute and drains the queue from its drive loop
//! instead (`vm_react_loop`), which is the same competing consumption.

use super::native_shim::native_method_shim;
use super::state::{supplier_has_sinks, supplier_id_from_attrs};
use super::state_supplier::{register_supplier_close_callback, supplier_live_tap_indices};
use crate::runtime::*;
use crate::symbol::Symbol;
use crate::value::{AttrMap, ChannelEnd, SharedChannel, TapPoll, ValueView};

const CLASS: &str = "__ChannelSupply";

impl Interpreter {
    /// `$channel.Supply`.
    // Cost: O(1).
    pub(crate) fn make_channel_supply(ch: &SharedChannel) -> Value {
        let mut producer_attrs = HashMap::new();
        producer_attrs.insert("channel".to_string(), Value::channel(ch.clone()));
        let producer = native_method_shim(
            Value::make_instance(Symbol::intern(CLASS), producer_attrs),
            "__mutsu_channel_supply_start",
            true,
        );
        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("live".to_string(), Value::FALSE);
        attrs.insert("on_demand_callback".to_string(), producer);
        // A react `whenever` drains the channel directly (see the module doc).
        attrs.insert("channel".to_string(), Value::channel(ch.clone()));
        Value::make_instance(crate::sym!("Supply"), attrs)
    }

    pub(in crate::runtime) fn native_channel_supply(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let Some(ch) = channel_of(attributes) else {
            return Err(RuntimeError::new(format!("{CLASS} has no channel")));
        };
        let tap_id = attributes.get("tap_id").and_then(Value::as_int).map(|id| id as u64);
        let pump_id = attributes.get("pump_id").and_then(Value::as_int).map(|id| id as u64);
        match method {
            // Cost: O(b), b = values queued before the tap.
            "__mutsu_channel_supply_start" => {
                let emitter = args.into_iter().next().unwrap_or(Value::NIL);
                self.channel_supply_start(&ch, emitter)?;
                Ok(Value::NIL)
            }
            // One notification's poll for one tap (ADR-21863 §2.3).
            // Cost: O(t) plus the emit, t = the channel's attached taps.
            "__mutsu_channel_supply_poll" => {
                let (Some(id), Some(emitter)) = (tap_id, attributes.get("emitter").cloned())
                else {
                    return Ok(Value::NIL);
                };
                self.channel_tap_poll_once(&ch, id, emitter, pump_id)?;
                Ok(Value::NIL)
            }
            // Cost: O(t), t = the channel's attached taps.
            "__mutsu_channel_supply_close" => {
                if let Some(id) = tap_id {
                    ch.detach_tap(id);
                }
                if let Some(pump) = pump_id {
                    super::state_scheduled_pump::drop_scheduled_pump(pump);
                }
                Ok(Value::NIL)
            }
            _ => Err(RuntimeError::new(format!(
                "No native method '{method}' on '{CLASS}'"
            ))),
        }
    }

    /// A tap of the channel's Supply started: emit the backlog -- at most as
    /// many values as the queue holds now, rakudo's `$initial-items`, so a
    /// value the callback sends meanwhile arrives through its notification --
    /// then attach `emitter` as a consumer of the queue with the notifier of
    /// the scheduler in effect, or, on a channel that already ended, complete
    /// it.
    // Cost: O(b), b = values queued before the tap.
    fn channel_supply_start(
        &mut self,
        ch: &SharedChannel,
        emitter: Value,
    ) -> Result<(), RuntimeError> {
        // The body of an on-demand supply: these emits are collected and
        // replayed to the tap that is being set up.
        for _ in 0..ch.len() {
            match ch.poll_result() {
                Ok(Some(value)) => {
                    self.call_method_with_values(emitter.clone(), "emit", vec![value])?;
                }
                _ => break,
            }
        }
        match ch.end_state() {
            Some(ChannelEnd::Done) => {
                self.call_method_with_values(emitter, "done", vec![])?;
                return Ok(());
            }
            // rakudo's block throws `X::AdHoc.new(payload => $cause)`, which
            // quits the supply after the backlog it already emitted.
            Some(ChannelEnd::Quit(reason)) => {
                let wrapped = self.channel_quit_reason(reason);
                return Err(Self::runtime_error_from_supply_reason(wrapped));
            }
            None => {}
        }
        let tap_id = ch.attach_tap(emitter.clone());
        let delivery = self.channel_tap_delivery();
        let pump = match delivery {
            ChannelTapDelivery::Pool => Some(super::state_scheduled_pump::register_scheduled_pump()),
            _ => None,
        };
        let pump_id = pump.as_ref().map(|(id, _)| *id);
        let poll = native_method_shim(
            channel_shim_instance(ch, tap_id, Some(&emitter), pump_id),
            "__mutsu_channel_supply_poll",
            true,
        );
        let notifier = match (delivery, pump) {
            (ChannelTapDelivery::Cue(scheduler), _) => {
                crate::runtime::native_supply_mut_methods::build_scheduled_cue_shim(scheduler, poll, "emit")
            }
            (ChannelTapDelivery::Pool, Some((id, rx))) => {
                // The tap's serialized drain worker (ADR-0028's `ActLoop`):
                // one poll per notification, on a forked interpreter, so the
                // callback and every stage before it run off the sender.
                super::ActLoop::new(self.fork_for_callback(), poll).start(rx, None);
                crate::runtime::native_supply_mut_methods::build_scheduled_pump_shim(id, "emit")
            }
            // `CurrentThreadScheduler`: polled inline by the notifying thread.
            _ => poll,
        };
        ch.set_tap_notifier(tap_id, notifier);
        if let ValueView::Instance { attributes, .. } = emitter.view()
            && let Some(sid) = supplier_id_from_attrs(&attributes.as_map())
        {
            let closer = native_method_shim(
                channel_shim_instance(ch, tap_id, None, pump_id),
                "__mutsu_channel_supply_close",
                false,
            );
            register_supplier_close_callback(sid, closer);
        }
        Ok(())
    }

    /// Which way a tap starting now receives later sends: rakudo's body reads
    /// `$*SCHEDULER` once, when the tap starts. Unset, it is the default
    /// `ThreadPoolScheduler`.
    // Cost: O(1) plus the dynamic lookup.
    fn channel_tap_delivery(&mut self) -> ChannelTapDelivery {
        if self.current_thread_scheduler().is_some() {
            return ChannelTapDelivery::Inline;
        }
        match self.user_scheduler() {
            Some(scheduler) => ChannelTapDelivery::Cue(scheduler),
            None => ChannelTapDelivery::Pool,
        }
    }

    /// One notification's poll for tap `id`: emit the value it takes, or
    /// complete the tap once the channel is closed and drained (retiring its
    /// drain worker). A detached tap takes nothing.
    // Cost: O(t) plus the emit, t = the channel's attached taps.
    fn channel_tap_poll_once(
        &mut self,
        ch: &SharedChannel,
        id: u64,
        emitter: Value,
        pump_id: Option<u64>,
    ) -> Result<(), RuntimeError> {
        match ch.poll_for_tap(id) {
            TapPoll::Detached | TapPoll::Empty => Ok(()),
            TapPoll::Value(value) => {
                self.call_method_with_values(emitter, "emit", vec![value])?;
                Ok(())
            }
            TapPoll::Ended(end) => {
                let result = self.complete_channel_tap(emitter, &end);
                if let Some(pump) = pump_id {
                    super::state_scheduled_pump::drop_scheduled_pump(pump);
                }
                result
            }
        }
    }

    /// Notify every ready tap of a send, close or fail: each polls the queue
    /// once, on its own scheduler (ADR-21863 §2.3). A tap is ready once its
    /// `.tap` call has registered it (or, for a consumer that runs the
    /// producer some other way, once something listens on its emitter):
    /// before that it is owed the notification and gets it when it becomes
    /// ready (`native_supply_mut`).
    // Cost: O(t) plus each inline poll, t = the channel's attached taps.
    pub(in crate::runtime) fn notify_channel_taps(&mut self, ch: &SharedChannel) {
        for (emitter, notifier, ready) in ch.tap_notifiers() {
            if ready || emitter_has_listener(&emitter) {
                // A callback that dies on an inline poll does not fail the
                // `send` that fed it; on a worker it ends the program, as
                // rakudo's scheduler does.
                let _ = self.call_sub_value(notifier, vec![Value::TRUE]);
            }
        }
    }

    fn complete_channel_tap(
        &mut self,
        emitter: Value,
        end: &ChannelEnd,
    ) -> Result<(), RuntimeError> {
        match end {
            ChannelEnd::Done => self.call_method_with_values(emitter, "done", vec![])?,
            ChannelEnd::Quit(reason) => {
                let wrapped = self.channel_quit_reason(reason.clone());
                self.call_method_with_values(emitter, "quit", vec![wrapped])?
            }
        };
        Ok(())
    }

    /// The exception a failed channel's taps quit with: rakudo throws
    /// `X::AdHoc.new(payload => $cause)` whatever the cause is. A string cause
    /// was already made an `X::AdHoc` by `Channel.fail`.
    // Cost: O(1) plus the cause's `message`.
    pub(crate) fn channel_quit_reason(&mut self, reason: Value) -> Value {
        if let ValueView::Instance { class_name, .. } = reason.view()
            && class_name == crate::sym!("X::AdHoc")
        {
            return reason;
        }
        let message = self
            .call_method_with_values(reason.clone(), "message", vec![])
            .map(|m| m.to_string_value())
            .unwrap_or_else(|_| reason.to_string_value());
        let mut attrs = HashMap::new();
        attrs.insert("payload".to_string(), reason);
        attrs.insert("message".to_string(), Value::str(message));
        Value::make_instance(crate::sym!("X::AdHoc"), attrs)
    }

    /// `Supply.tap`/`.act`, then -- on a `Channel.Supply` -- mark the taps
    /// this call attached ready and pump: values sent while it was being set
    /// up (from another thread) are still queued, and a close in that window
    /// still has to complete it. (A derived supply such as `.map` taps the
    /// channel's Supply through this same method, so its tap is covered too.)
    // Cost: O(1) plus the tap, plus the owed notifications for a channel's Supply.
    pub(in crate::runtime) fn native_supply_mut(
        &mut self,
        attrs: AttrMap,
        method: &str,
        args: Vec<Value>,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let channel = if matches!(method, "tap" | "act") {
            channel_of(&attrs)
        } else {
            None
        };
        let Some(ch) = channel else {
            return self.native_supply_mut_unpumped(attrs, method, args, publish);
        };
        let first_id = ch.next_tap_id();
        let out = self.native_supply_mut_unpumped(attrs, method, args, publish)?;
        // The notifications the new taps missed while they were set up.
        for (notifier, owed) in ch.mark_taps_ready_since(first_id) {
            for _ in 0..owed {
                let _ = self.call_sub_value(notifier.clone(), vec![Value::TRUE]);
            }
        }
        Ok(out)
    }
}

/// Which way a tap receives the values sent after it started.
enum ChannelTapDelivery {
    /// `CurrentThreadScheduler`: polled inline by the notifying thread.
    Inline,
    /// `ThreadPoolScheduler`: polled by the tap's own drain worker.
    Pool,
    /// Any other scheduler: a poll handed to its `.cue`.
    Cue(Value),
}

/// The `__ChannelSupply` instance a poll or close shim calls into.
// Cost: O(1).
fn channel_shim_instance(
    ch: &SharedChannel,
    tap_id: u64,
    emitter: Option<&Value>,
    pump_id: Option<u64>,
) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("channel".to_string(), Value::channel(ch.clone()));
    attrs.insert("tap_id".to_string(), Value::int(tap_id as i64));
    if let Some(emitter) = emitter {
        attrs.insert("emitter".to_string(), emitter.clone());
    }
    if let Some(pump) = pump_id {
        attrs.insert("pump_id".to_string(), Value::int(pump as i64));
    }
    Value::make_instance(Symbol::intern(CLASS), attrs)
}

fn channel_of(attrs: &AttrMap) -> Option<SharedChannel> {
    match attrs.get("channel").map(Value::view) {
        Some(ValueView::Channel(ch)) => Some(ch.clone()),
        _ => None,
    }
}

/// Whether a tap or a react sink listens on an on-demand emitter.
// Cost: O(k), k = taps on the emitter.
fn emitter_has_listener(emitter: &Value) -> bool {
    let ValueView::Instance { attributes, .. } = emitter.view() else {
        return false;
    };
    let Some(sid) = supplier_id_from_attrs(&attributes.as_map()) else {
        return false;
    };
    !supplier_live_tap_indices(sid).is_empty() || supplier_has_sinks(sid)
}
