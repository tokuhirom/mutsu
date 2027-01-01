//! Dispatch of `whenever` bodies and their `LAST` / `QUIT` / `CLOSE` phaser
//! callbacks from the react/supply drive loop (`vm_react_loop.rs`).

use super::*;
use crate::runtime::supply_promise::emitter_supplier_id_of;

impl Interpreter {
    /// Dispatch a `whenever` body or one of its `LAST` / `QUIT` / `CLOSE` phaser
    /// callbacks as **compiled bytecode** (Stage 2). The first argument, when
    /// present, is the triggering value.
    ///
    /// A `whenever` body and its phasers are closures compiled at the
    /// `whenever` site (#12872). They use the same closure entry as other
    /// callbacks.
    ///
    /// How the value reaches the body depends on the signature:
    ///
    /// * No declared signature (a bare block, or the `QUIT` phaser's implicit
    ///   `$_`): the value is the block's topic `$_`, bound through the
    ///   explicit-topic path so an emitted `Pair` is still the topic rather
    ///   than a named argument.
    /// * A declared signature (`-> $x`, `-> ($_, $n?)`, or a placeholder
    ///   `$^v`): the value binds **only** through that signature, and `$_`
    ///   stays the enclosing lexical topic, exactly like the same block passed
    ///   to `.tap`. An emitted `Pair` is handed over in its positional flavour
    ///   (the conversion `OpCode::ContainerizePair` performs for `f((a => 1))`),
    ///   so the binder does not mistake it for a named argument.
    ///
    /// Loop-control signals (`done` / `next` / `last`) surface as `Err`, so the
    /// drive loop's signal mapping (`run_react_consumer` etc.) is unchanged.
    ///
    /// A callback written in a `supply` block carries that block's emitter
    /// (stamped at `whenever` registration, `WHENEVER_EMITTER_ENV_KEY`); it is
    /// the innermost active emitter while the callback runs, so an `emit` in a
    /// sub or method the body calls reaches that supply on every dispatch
    /// path, a react's replay of a static inner source included (#21449).
    ///
    /// Nobody takes what the callback of a value answers, so it is sunk; a
    /// phaser sinks its last statement itself.
    // Cost: O(1) plus the callback and the sink of its value.
    pub(crate) fn call_react_callback(
        &mut self,
        cb: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (emitter, stamped) = Self::whenever_tap_emitter(cb);
        let emitter = emitter.filter(|_| stamped);
        let is_body = !args.is_empty();
        // A `done` ended the block: its `whenever`s get no more values.
        let block = emitter.as_ref().and_then(emitter_supplier_id_of);
        if is_body && block.is_some_and(crate::runtime::whenever_end::block_is_over) {
            return Ok(Value::NIL);
        }
        if let Some(ref e) = emitter {
            self.async_state.active_supply_emitters.push(e.clone());
        }
        let mut result = self.call_react_callback_inner(cb, args);
        if is_body && let Ok(value) = &result {
            let sunk = self.sink_callback_value(value);
            if let Err(err) = sunk {
                result = Err(err);
            }
        }
        if emitter.is_some() {
            self.async_state.active_supply_emitters.pop();
        }
        result
    }

    fn call_react_callback_inner(
        &mut self,
        cb: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // Every `whenever`/`LAST`/`QUIT`/`CLOSE` callback body dispatches
        // through here, on whichever thread actually runs it, so a `done`
        // raised anywhere in its dynamic extent (directly or via a nested
        // sub call) has a react/supply drive loop to terminate — see
        // `runtime::react_done_handler_depth`.
        let _react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        let ValueView::Sub(data) = cb.view() else {
            let topic = args.first().cloned();
            return self.vm_call_map_block(cb, args, topic, false);
        };
        let has_signature = !data.params.is_empty() && data.params.as_slice() != ["_"];
        let (args, topic) = if has_signature {
            let args: Vec<Value> = args.into_iter().map(Self::containerize_pair_item).collect();
            (args, None)
        } else {
            let topic = args.first().cloned();
            (args, topic)
        };
        self.vm_call_map_block(cb, args, topic, false)
    }
}
