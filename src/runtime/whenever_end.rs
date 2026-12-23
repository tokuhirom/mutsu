//! `last` in a `whenever` body ends that `whenever` alone (#23401).
//!
//! A `whenever` finishes in one of two ways: its source is done, or its body
//! runs `last`. Both run the LAST phasers and tell the enclosing `supply`
//! block that one of its sources has completed, and they do so once: rakudo's
//! `last` handler closes the tap and then takes the same path as the source's
//! `done`.
//!
//! The callbacks to run are bundled in one `__WheneverEnd` marker. The source
//! holds it as its done callback, and the body carries it in its captured
//! environment, where [`Interpreter::call_supply_tap`] finds it when the body
//! unwinds with `last`.

use crate::runtime::native_methods::state::close_whenever;
use crate::runtime::native_methods::{is_whenever_closed, supplier_done_call_count};
use crate::runtime::supply_promise::emitter_supplier_id_of;
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::{Value, ValueView};
use std::collections::HashMap;

/// Env key under which a `whenever` body carries its end marker.
const WHENEVER_END_ENV_KEY: &str = "__mutsu_whenever_end";

/// Bundle `callbacks` as the end of the `whenever` `whenever_id`. Returns the
/// body stamped with the marker and the marker itself, to be registered as the
/// source's done callback.
// Cost: O(c + e), c = callbacks, e = the body's captured names (CoW copy).
pub(crate) fn stamp_whenever_end(
    body: &Value,
    whenever_id: u64,
    callbacks: Vec<Value>,
) -> (Value, Value) {
    use crate::runtime::native_supply_methods::sub_with_env_key;
    let mut attrs = HashMap::new();
    attrs.insert("whenever_id".to_string(), Value::int(whenever_id as i64));
    attrs.insert("callbacks".to_string(), Value::array(callbacks));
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

/// What an end marker holds.
struct WheneverEnd {
    id: u64,
    /// The supplier of the enclosing block's emitter.
    emitter_id: Option<u64>,
    callbacks: Vec<Value>,
}

impl WheneverEnd {
    /// Has the enclosing block run `done`?
    // Cost: O(1).
    fn block_is_done(&self) -> bool {
        self.emitter_id
            .is_some_and(|id| supplier_done_call_count(id) > 0)
    }
}

/// The contents of an end marker; `None` for any other value.
// Cost: O(c), c = callbacks.
fn whenever_end_parts(marker: &Value) -> Option<WheneverEnd> {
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
    let id = attrs.get("whenever_id").and_then(Value::as_int)? as u64;
    let callbacks = attrs
        .get("callbacks")
        .and_then(crate::runtime::react_whenever::value_array_items)
        .unwrap_or_default();
    let emitter_id = attrs
        .get("emitter_id")
        .and_then(Value::as_int)
        .map(|id| id as u64);
    Some(WheneverEnd {
        id,
        emitter_id,
        callbacks,
    })
}

/// The callbacks to run now that the source is done: the marker's, or none
/// when a `last` has run them already or the enclosing block is complete (a
/// `done` in a body closes every `whenever` without running its LAST phasers).
/// `None` when `done_cb` is no end marker.
// Cost: O(c), c = callbacks.
pub(crate) fn whenever_end_on_done(done_cb: &Value) -> Option<Vec<Value>> {
    let end = whenever_end_parts(done_cb)?;
    Some(if is_whenever_closed(end.id) || end.block_is_done() {
        Vec::new()
    } else {
        end.callbacks
    })
}

impl Interpreter {
    /// The body ran `last`: stop delivering to it, then run its LAST phasers
    /// and complete its place in the enclosing block.
    // Cost: O(c) plus the callbacks, c = callbacks.
    pub(crate) fn end_whenever_by_last(&mut self, marker: &Value) -> Result<(), RuntimeError> {
        let Some(end) = whenever_end_parts(marker) else {
            return Ok(());
        };
        if is_whenever_closed(end.id) {
            return Ok(());
        }
        close_whenever(end.id);
        for cb in end.callbacks {
            if self.invoke_done_callback(cb)? {
                break;
            }
        }
        Ok(())
    }
}
