//! The end of one `whenever` of a `supply` block (#23401, #23406).
//!
//! A `whenever` ends when its source is done, when its body runs `last`, or
//! when a QUIT phaser handles the source's quit. The first two run its LAST
//! phasers; all three run the source's `.on-close` callbacks and tell the block
//! that one of its sources has completed, and they do so once. A block that
//! ends by itself (`done`, a close, a quit) closes its `whenever`s without any
//! of that.
//!
//! The callbacks to run are bundled in one `__WheneverEnd` marker. The source
//! holds it as its done callback, and the body carries it in its captured
//! environment, where [`Interpreter::call_supply_tap`] finds it when the body
//! unwinds with `last`.

use crate::runtime::native_methods::state::close_whenever;
use crate::runtime::native_methods::{
    is_whenever_closed, supplier_has_one_whenever, supplier_block_is_closed, supplier_done_call_count, supplier_mark_block_closed, supplier_note_whenever_end,
    take_supplier_done_callbacks, take_whenever_closers, whenever_done_group_is_at_last,
};
use crate::runtime::supply_promise::emitter_supplier_id_of;
use crate::runtime::supply_setup_queue::{SetupEvent, SetupEventKind, wait_for_running_handler};
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::{Value, ValueView};
use std::collections::HashMap;

/// Env key under which a `whenever` body carries its end marker.
const WHENEVER_END_ENV_KEY: &str = "__mutsu_whenever_end";

/// Bundle the LAST phasers `last_cbs` and `markers`, the done markers of the
/// enclosing block, as the end of the `whenever` `whenever_id`. Returns the
/// body stamped with the end marker and the marker itself, to be registered as
/// the source's done callback.
// Cost: O(c + e), c = callbacks and markers, e = the body's captured names (CoW copy).
pub(crate) fn stamp_whenever_end(
    body: &Value,
    whenever_id: u64,
    last_cbs: Vec<Value>,
    markers: Vec<Value>,
) -> (Value, Value) {
    use crate::runtime::native_supply_methods::sub_with_env_key;
    // A `whenever` a LAST phaser runs joins the block's done group, as one in
    // the body does.
    let group_id = markers
        .iter()
        .find(|marker| matches!(marker.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("__WheneverDoneGroup")))
        .and_then(|marker| instance_attr(marker, "group_id"));
    let last_cbs = match group_id {
        Some(id) => last_cbs
            .iter()
            .map(|cb| sub_with_env_key(cb, Interpreter::WHENEVER_DONE_GROUP_ENV_KEY, id.clone()))
            .collect(),
        None => last_cbs,
    };
    let mut attrs = HashMap::new();
    attrs.insert("whenever_id".to_string(), Value::int(whenever_id as i64));
    attrs.insert("last_cbs".to_string(), Value::array(last_cbs));
    attrs.insert("markers".to_string(), Value::array(markers));
    if let Some(emitter_id) = Interpreter::whenever_tap_emitter(body)
        .0
        .as_ref()
        .and_then(emitter_supplier_id_of)
    {
        attrs.insert("emitter_id".to_string(), Value::int(emitter_id as i64));
    }
    let marker = Value::make_instance(crate::sym!("__WheneverEnd"), attrs);
    let body = sub_with_env_key(body, "__mutsu_whenever_id", Value::int(whenever_id as i64));
    (sub_with_env_key(&body, WHENEVER_END_ENV_KEY, marker.clone()), marker)
}

/// The end marker the `whenever` body `body` carries, if any.
// Cost: O(1) expected.
pub(crate) fn whenever_end_marker_of(body: &Value) -> Option<Value> {
    body.as_sub()
        .and_then(|data| data.env.get(WHENEVER_END_ENV_KEY).cloned())
}

/// The attribute `name` of an instance.
// Cost: O(1).
fn instance_attr(value: &Value, name: &str) -> Option<Value> {
    match value.view() {
        ValueView::Instance { attributes, .. } => attributes.as_map().get(name).cloned(),
        _ => None,
    }
}

/// What an end marker holds.
struct WheneverEnd {
    id: u64,
    /// The supplier of the enclosing block's emitter.
    emitter_id: Option<u64>,
    last_cbs: Vec<Value>,
    markers: Vec<Value>,
}

impl WheneverEnd {
    /// The contents of an end marker; `None` for any other value.
    // Cost: O(c), c = callbacks and markers.
    fn of(marker: &Value) -> Option<Self> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = marker.view()
        else {
            return None;
        };
        if class_name != crate::sym!("__WheneverEnd") {
            return None;
        }
        let attrs = attributes.as_map();
        let list = |name: &str| {
            attrs
                .get(name)
                .and_then(crate::runtime::react_whenever::value_array_items)
                .unwrap_or_default()
        };
        Some(Self {
            id: attrs.get("whenever_id").and_then(Value::as_int)? as u64,
            emitter_id: attrs
                .get("emitter_id")
                .and_then(Value::as_int)
                .map(|id| id as u64),
            last_cbs: list("last_cbs"),
            markers: list("markers"),
        })
    }

    /// Is there nothing left to end? The body ran `last`, or the enclosing
    /// block ran `done`, was closed or has quit: each closes every `whenever`
    /// of the block without running its LAST phasers.
    // Cost: O(1).
    fn is_over(&self) -> bool {
        is_whenever_closed(self.id)
            || self.emitter_id.is_some_and(block_is_over)
    }

    /// The `.on-close` callbacks of the source, taken.
    // Cost: O(c), c = `.on-close` callbacks of the block's sources.
    fn take_closers(&self) -> Vec<Value> {
        self.emitter_id
            .map(|id| take_whenever_closers(id, self.id))
            .unwrap_or_default()
    }

    /// Is this the last `whenever` its block waits for?
    // Cost: O(m), m = markers.
    fn ends_the_block(&self) -> bool {
        self.markers.iter().any(|marker| {
            instance_attr(marker, "group_id")
                .and_then(|id| id.as_int())
                .is_some_and(|id| whenever_done_group_is_at_last(id as u64))
        })
    }
}

/// The tap a `whenever` of a tapped block has on a source an act loop reads
/// (`Supply.interval`, a listening socket): closing it stops the loop
/// registered as `act_loop_close_id`, and the listener if there is one.
// Cost: O(1).
pub(crate) fn act_loop_tap(act_loop_close_id: u64, listener_id: Option<Value>) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert(
        "act_loop_close_ids".to_string(),
        Value::array(vec![Value::int(act_loop_close_id as i64)]),
    );
    if let Some(id) = listener_id {
        attrs.insert("listener-id".to_string(), id);
    }
    Value::make_instance(crate::sym!("Tap"), attrs)
}

/// Is `done_cb` the end marker of a `whenever`?
// Cost: O(1).
pub(crate) fn is_whenever_end(done_cb: &Value) -> bool {
    matches!(done_cb.view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("__WheneverEnd"))
}

/// Has the supply block with this emitter run `done`, quit or been closed?
// Cost: O(1).
pub(crate) fn block_is_over(emitter_id: u64) -> bool {
    supplier_done_call_count(emitter_id) > 0 || supplier_block_is_closed(emitter_id)
}

/// Has the `whenever` that `marker` ends closed its source with `last`?
// Cost: O(1).
pub(crate) fn ended_by_last(marker: &Value) -> bool {
    instance_attr(marker, "whenever_id")
        .and_then(|id| id.as_int())
        .is_some_and(|id| is_whenever_closed(id as u64))
}

/// Is `done_cb` the completion marker of a supply block?
// Cost: O(1).
pub(crate) fn completes_a_block(done_cb: &Value) -> bool {
    instance_attr(done_cb, "upstream_taps").is_some()
}


impl Interpreter {
    /// The source is done: run the LAST phasers, close the source, and give up
    /// the place in the enclosing block. `Ok(true)` when that ended a supply,
    /// as `invoke_done_callback` reports it.
    // Cost: O(c) plus the callbacks, c = callbacks.
    pub(crate) fn end_whenever_by_done(&mut self, marker: &Value) -> Result<bool, RuntimeError> {
        let Some(end) = WheneverEnd::of(marker).filter(|end| !end.is_over()) else {
            return Ok(false);
        };
        if let Some(emitter_id) = end.emitter_id {
            let event = SetupEvent::Call {
                kind: SetupEventKind::Done,
                callback: marker.clone(),
                args: Vec::new(),
            };
            if wait_for_running_handler(emitter_id, event).is_ok() {
                return Ok(false);
            }
        }
        if let Some(id) = end.emitter_id {
            supplier_note_whenever_end(id, false);
        }
        self.run_block_handler(end.emitter_id, |interp| {
            for cb in &end.last_cbs {
                if interp.invoke_done_callback(cb.clone())? {
                    return Ok(true);
                }
            }
            interp.finish_whenever(&end)
        })
    }

    /// The body ran `last` for `topic`: stop delivering to it, close the source, run its
    /// LAST phasers and give up its place in the enclosing block. A block
    /// this ends runs its CLOSE phasers before its `done`, as rakudo's does.
    // Cost: O(c) plus the callbacks, c = callbacks.
    pub(crate) fn end_whenever_by_last(&mut self, marker: &Value, topic: &Value) -> Result<(), RuntimeError> {
        let Some(end) = WheneverEnd::of(marker).filter(|end| !end.is_over()) else {
            return Ok(());
        };
        close_whenever(end.id);
        if let Some(id) = end.emitter_id {
            supplier_note_whenever_end(id, true);
        }
        // Rakudo closes the source first, except in a block that ends with its
        // only `whenever`.
        let last_first = end.emitter_id.is_some_and(supplier_has_one_whenever);
        if !last_first {
            self.close_whenever_source(&end)?;
        }
        for cb in &end.last_cbs {
            if self.call_end_phaser(cb.clone(), vec![topic.clone()])? {
                return Ok(());
            }
        }
        self.close_whenever_source(&end)?;
        if let Some(id) = end.emitter_id.filter(|_| end.ends_the_block()) {
            self.run_supply_close_callbacks(id)?;
        }
        self.finish_whenever(&end).map(|_| ())
    }

    /// A QUIT phaser handled the source's quit: the `whenever` ends without
    /// running its LAST phasers.
    // Cost: O(c) plus the callbacks, c = callbacks.
    pub(crate) fn end_whenever_by_quit(&mut self, marker: &Value) -> Result<(), RuntimeError> {
        match WheneverEnd::of(marker).filter(|end| !end.is_over()) {
            Some(end) => self.finish_whenever(&end).map(|_| ()),
            None => Ok(()),
        }
    }

    /// Close the tap on the source and run its `.on-close` callbacks.
    // Cost: O(c) plus the callbacks, c = callbacks.
    fn close_whenever_source(&mut self, end: &WheneverEnd) -> Result<(), RuntimeError> {
        match end.emitter_id {
            Some(id) => self.close_source_of_whenever(id, end.id),
            None => Ok(()),
        }
    }

    /// Close the tap the `whenever` `whenever_id` of the block whose emitter is
    /// `emitter_id` has on its source, and run the source's `.on-close`
    /// callbacks. They run once, whichever way the `whenever` ends.
    // Cost: O(c) plus the callbacks, c = `.on-close` callbacks of the block's sources.
    pub(crate) fn close_source_of_whenever(
        &mut self,
        emitter_id: u64,
        whenever_id: u64,
    ) -> Result<(), RuntimeError> {
        for closer in take_whenever_closers(emitter_id, whenever_id) {
            match closer.view() {
                ValueView::Instance { attributes, .. } => {
                    let attrs = attributes.as_map().clone();
                    self.tap_close(&attrs)?;
                }
                _ => {
                    self.call_sub_value(closer, vec![])?;
                }
            }
        }
        Ok(())
    }

    /// Close the source and fire the enclosing block's done markers.
    // Cost: O(c) plus the callbacks, c = callbacks.
    fn finish_whenever(&mut self, end: &WheneverEnd) -> Result<bool, RuntimeError> {
        self.close_whenever_source(end)?;
        for marker in &end.markers {
            if self.invoke_done_callback(marker.clone())? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// The source of the `whenever` that `done_cb` ends has quit, and the block
    /// around it quits with it: tear that block down. The source that quit has
    /// no tap to close; a block that ends with its only `whenever` runs the
    /// `.on-close` callbacks of the source all the same, as rakudo's does.
    /// `Ok(false)` when `done_cb` ends no `whenever` of a supply block.
    // Cost: as `tear_down_quit_block`.
    pub(crate) fn quit_block_of_whenever(&mut self, done_cb: &Value) -> Result<bool, RuntimeError> {
        let Some(end) = WheneverEnd::of(done_cb) else {
            return Ok(false);
        };
        let Some(block) = end.emitter_id else {
            return Ok(false);
        };
        // It ended with `last` before: the block goes on.
        if is_whenever_closed(end.id) {
            return Ok(true);
        }
        if supplier_has_one_whenever(block) {
            self.close_whenever_source(&end)?;
        } else {
            end.take_closers();
        }
        self.tear_down_quit_block(block)?;
        Ok(true)
    }

    /// The supply block whose emitter is `emitter_supplier_id` quits: close its
    /// sources and run its CLOSE phasers.
    // Cost: O(u + c) plus the callbacks, u = upstream taps, c = callbacks.
    pub(crate) fn tear_down_quit_block(
        &mut self,
        emitter_supplier_id: u64,
    ) -> Result<(), RuntimeError> {
        supplier_mark_block_closed(emitter_supplier_id);
        // The block's completion marker knows its upstream taps, and no `done`
        // comes any more.
        for marker in take_supplier_done_callbacks(emitter_supplier_id) {
            self.close_block_upstream(&marker)?;
        }
        self.run_supply_close_callbacks(emitter_supplier_id)
    }

    /// A supply block dies while it opens its sources: close `upstream_taps`,
    /// the ones open so far, and run its CLOSE phasers.
    // Cost: as `tear_down_quit_block`.
    pub(crate) fn close_opening_block(
        &mut self,
        emitter_supplier_id: u64,
        upstream_taps: &[Value],
    ) -> Result<(), RuntimeError> {
        self.close_upstream_taps(&Value::array(upstream_taps.to_vec()))?;
        self.tear_down_quit_block(emitter_supplier_id)
    }

    /// Close the upstream taps a block's completion marker lists.
    // Cost: O(u), u = upstream taps.
    pub(crate) fn close_block_upstream(&mut self, marker: &Value) -> Result<(), RuntimeError> {
        match instance_attr(marker, "upstream_taps") {
            Some(upstream) => self.close_upstream_taps(&upstream),
            None => Ok(()),
        }
    }
}
