//! An exception out of a tap of a supply whose producer runs with a `CATCH`
//! (#24769).
//!
//! Rakudo runs the producer of `Supply.from-list` and of `Supply.on-demand` as
//! a scheduled piece of code whose exceptions quit the tap. As the callbacks of
//! the tap run inside the producer's `emit`, a `die` in one of them reaches the
//! `quit` handler too, and a tap without a handler says nothing. The code of a
//! `supply { }` block has no such `CATCH`: there the exception leaves `.tap`.

use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// Whether a tap of the supply `attrs` with `args` turns an exception into
    /// a quit. Not for a stage derived from another supply, whose source
    /// decides; not in a `react`, which reports the exception itself, nor for a
    /// tap of the interpreter's own that says who else hears it (`quit => Nil`).
    // Cost: O(a), a = args.len().
    pub(super) fn tap_quits_on_exception(
        &self,
        attrs: &AttrMap,
        method: &str,
        args: &[Value],
    ) -> bool {
        let runs_producer = match attrs.get("on_demand_callback") {
            Some(producer) => {
                !attrs.contains_key("derived_on_demand")
                    && !attrs.contains_key("shared_on_demand")
                    && !Self::is_supply_block_producer(producer)
            }
            None => {
                attrs.contains_key("values")
                    && !attrs.contains_key("supplier_id")
                    && !attrs.contains_key("supply_id")
            }
        };
        matches!(method, "tap" | "act")
            && runs_producer
            && self.async_state.react_active == 0
            && !crate::runtime::call_helpers::named_value(args, "quit")
                .is_some_and(|handler| handler.is_nil())
    }

    /// Tap a supply [`Self::tap_quits_on_exception`] holds for.
    // Cost: the tap, plus the `quit` handler.
    pub(super) fn tap_quitting_on_exception(
        &mut self,
        attrs: AttrMap,
        method: &str,
        args: Vec<Value>,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let quit = crate::runtime::call_helpers::named_value(&args, "quit");
        let untapped = attrs.clone();
        // No `CATCH` around the tap sees the exception.
        let hidden = std::mem::take(&mut self.control.catch_handlers);
        let tapped = self.native_supply_mut_unhooked(attrs, method, args, publish);
        self.control.catch_handlers = hidden;
        let err = match tapped {
            Err(err) if err.control.is_none() && !err.is_leave => err,
            tapped => return tapped,
        };
        if untapped.contains_key("on_demand_callback") && !err.from_downstream_tap() {
            // The producer died itself: its tap has quit already, and what
            // the `quit` handler threw leaves `.tap`. Without a handler that is
            // the reason itself.
            return Err(err);
        }
        if let Some(quit) = quit {
            let reason = err
                .exception
                .as_deref()
                .cloned()
                .unwrap_or_else(|| Value::str(err.message.to_string()));
            // What the handler throws ends in the same `CATCH`.
            if let Err(err) = self.call_supply_quit_handler(quit, reason)
                && err.control.is_some()
            {
                return Err(err);
            }
        }
        let tap = Value::make_instance(crate::sym!("Tap"), HashMap::new());
        Ok((tap, untapped))
    }
}
