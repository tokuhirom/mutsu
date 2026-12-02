//! A tap of a derived on-demand stage is wired before its source starts
//! (#19854).
//!
//! `.map`/`.grep`/`.head`/... over an on-demand or channel-backed source is a
//! derived on-demand supply whose producer (`derive_start`) taps the source.
//! A channel-backed source (`Supply.interval`) then delivers from a worker
//! thread, which can emit -- and finish with `done` -- before the producer even
//! returns. The consumer's tap used to be registered on the stage's emitter
//! only after the producer returned, so under load every value fell into that
//! window: nothing listened, the values were dropped, and the `done` reached
//! the consumer with nothing before it (`head(3).map(...).list` answered `()`);
//! or the `done` fired before the consumer's done callback was registered, and
//! the consumer waited forever.
//!
//! Rakudo connects the consumer first: tapping the derived supply runs its
//! `supply { whenever source { emit ... } }` with the emitter already wired to
//! the tap. So the consumer's tap and done callback go onto the emitter before
//! the producer runs. A value the producer emits synchronously on this thread
//! then reaches the consumer through that tap alone: the tap path neither
//! streams it nor replays it as a collected plain value.

use super::*;
use crate::runtime::native_methods::{last_supplier_tap_id, register_supplier_done_callback};

impl Interpreter {
    /// Whether a tap of an on-demand supply whose producer is not a
    /// `supply { }` block (a derived stage's `derive_start`, or an explicit
    /// `Supply.on-demand(&producer)`) wires its consumer onto the producer's
    /// emitter before the producer runs: when not shared, and tapped with a
    /// callback.
    // Cost: O(1).
    pub(super) fn derived_consumer_prewires(shared_on_demand: bool, tap_cb: &Value) -> bool {
        !shared_on_demand && Self::supply_has_active_callback(tap_cb)
    }

    /// Register `tap_cb` and the done callback (taken out of `done_cb`, so the
    /// tap path does not register it a second time) on `emitter_supplier_id`.
    /// Answers the `[supplier_id, tap_id]` entry the returned Tap closes.
    // Cost: O(1) plus the do-callback wrap.
    pub(super) fn prewire_derived_consumer(
        attrs: &AttrMap,
        emitter_supplier_id: u64,
        tap_cb: &Value,
        done_cb: &mut Option<Value>,
        delay_seconds: f64,
    ) -> Option<Value> {
        Self::register_outer_tap_with_do_callbacks(
            attrs,
            emitter_supplier_id,
            tap_cb,
            delay_seconds,
        );
        if let Some(done) = done_cb.take() {
            register_supplier_done_callback(emitter_supplier_id, done);
        }
        last_supplier_tap_id(emitter_supplier_id).map(|tid| {
            Value::array(vec![
                Value::int(emitter_supplier_id as i64),
                Value::int(tid as i64),
            ])
        })
    }
}
