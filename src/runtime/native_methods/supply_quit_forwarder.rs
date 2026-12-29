//! Native dispatch for the internal `__SupplyQuitForwarder` class — the
//! `quit =>` callback the `"tap" | "act"` dispatch's b3 branch ("chain a REAL
//! tap" for a `whenever` whose source is itself an on-demand `supply { ... }`
//! block) hands to the inner tap.
//!
//! ADR-0031 Decision A fixed quit ownership on the enclosing supply block's
//! own emitter, and Slice 1 made that true for a `whenever` *body* die
//! (`call_supply_tap`) and for a supplier-backed source's own `.quit()`
//! (`take_supplier_quit_callbacks_via_group`). A source that is itself an
//! on-demand supply block had no such route: b3 registered a `quit =>` on the
//! inner tap only when the `whenever` declared its own `QUIT` phaser, so a
//! quit arriving two or more levels down was silently swallowed and the
//! pipeline never terminated at all.
//!
//! This forwarder is registered unconditionally instead, exactly the way b3
//! already registers `done` (`done_chain` always carries the done-group
//! marker whether or not a `LAST` phaser was declared). It re-derives its
//! destination from first principles — the enclosing block's
//! `emitter_supplier_id` — rather than relying on a serialize-group hop that
//! only exists for supplier-backed sources, and because the enclosing block's
//! own tap installed the same kind of forwarder one level further out,
//! propagation is transitive to any nesting depth.
//!
//! It is a real synthesized callable (the `__ScheduledTapPump` /
//! `__SupplyCollector` idiom: an empty-env `SubData` whose body is one
//! `MethodCall` on a literal internal instance), not a marker value, so every
//! quit-delivery path dispatches it uniformly through `call_sub_value` —
//! including the channel-backed act loop, which invokes a tap's quit callback
//! directly rather than through `Interpreter::call_supply_quit_handler`.

use super::state::supplier_status;
use crate::runtime::native_supply_methods::QuitOutcome;
use crate::runtime::*;
use crate::value::AttrMap;
use crate::value::ValueView;

impl Interpreter {
    pub(in crate::runtime) fn native_supply_quit_forwarder(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if method != "__mutsu_supply_forward_quit" {
            return Err(RuntimeError::new(format!(
                "No native method '{}' on '__SupplyQuitForwarder'",
                method
            )));
        }
        let reason = args.into_iter().next().unwrap_or(Value::NIL);
        self.forward_quit_to_supply_emitter(attributes, reason)?;
        Ok(Value::NIL)
    }

    /// Deliver a source quit that arrived on a chained inner tap to the
    /// enclosing supply block. Mirrors the `Supplier."quit"` protocol exactly:
    /// run this `whenever`'s own `QUIT` phasers first; if one handles the
    /// exception the block completes with `done` instead of `quit` (unless the
    /// phaser already called `done` itself), otherwise the block's emitter is
    /// quit — which is what runs its downstream `quit =>` handlers, and what
    /// makes the next level up see a quit in turn.
    fn forward_quit_to_supply_emitter(
        &mut self,
        attributes: &AttrMap,
        reason: Value,
    ) -> Result<(), RuntimeError> {
        let Some(ValueView::Int(sid)) = attributes.get("emitter_supplier_id").map(Value::view)
        else {
            return Ok(());
        };
        // The block is over, or the `whenever` ended with `last`: nobody
        // listens to the source any more.
        if crate::runtime::whenever_end::block_is_over(sid as u64) {
            return Ok(());
        }
        if attributes
            .get("end_marker")
            .is_some_and(crate::runtime::whenever_end::ended_by_last)
        {
            return Ok(());
        }
        let phasers: Vec<Value> = match attributes.get("quit_phasers").map(Value::view) {
            Some(ValueView::Array(cbs, ..)) => cbs.iter().cloned().collect(),
            _ => Vec::new(),
        };
        let mut handled = false;
        let mut via_done = false;
        let mut passed_on = reason.clone();
        for qcb in phasers {
            match self.run_whenever_quit_phaser(qcb, reason.clone())? {
                QuitOutcome::HandledViaDone => {
                    handled = true;
                    via_done = true;
                }
                QuitOutcome::Handled => handled = true,
                QuitOutcome::Unhandled(thrown) => passed_on = thrown,
            }
        }
        // A supply terminates exactly once. When a block has several chained
        // sources and more than one of them quits, only the first delivery
        // tears the block down; `Supplier."quit"`'s own callback drain already
        // gives run-once for the downstream handler, but the `done` branch
        // below has no such drain of its own.
        let (_, already_done, already_quit) = supplier_status(sid as u64);
        if already_done || already_quit.is_some() {
            return Ok(());
        }
        // A handled quit ends this `whenever`; the block's others go on.
        if handled
            && !via_done
            && let Some(marker) = attributes.get("end_marker")
        {
            return self.end_whenever_by_quit(marker);
        }
        // `Supplier.quit` resets the emitter after delivering, so the status
        // above does not see an earlier quit; the block's own flag does.
        if !super::state::supplier_mark_block_terminated(sid as u64) {
            return Ok(());
        }
        let emitter = Value::make_instance(crate::sym!("Supplier"), {
            let mut a = HashMap::new();
            a.insert("done".to_string(), Value::FALSE);
            a.insert("supplier_id".to_string(), Value::int(sid));
            a
        });
        if handled {
            if !via_done {
                self.call_method_with_values(emitter, "done", vec![])?;
            }
        } else {
            super::state::supplier_mark_block_closed(sid as u64);
            use crate::runtime::supply_quit_drive::QuitInProgress;
            let _quit = QuitInProgress::enter();
            let result = self.call_method_with_values(emitter, "quit", vec![passed_on]);
            QuitInProgress::leave_whenever(result.map(|_| ()))?;
        }
        Ok(())
    }

    /// Deliver the quit of the supply block whose emitter is
    /// `emitter_supplier_id` (when it has one) to its tap's `quit` handler,
    /// unless the block already terminated: a block quits exactly once, and
    /// the first of its `whenever`s to fail -- a source that quits, a source
    /// whose tap fails, the body dying -- is the one rakudo reports.
    // Cost: O(1) plus the handler.
    pub(in crate::runtime) fn call_block_quit_handler(
        &mut self,
        emitter_supplier_id: Option<u64>,
        handler: Value,
        reason: Value,
    ) -> Result<(), RuntimeError> {
        if emitter_supplier_id.is_some_and(|sid| !super::state::supplier_mark_block_terminated(sid)) {
            return Ok(());
        }
        self.call_supply_quit_handler(handler, reason)
    }

    /// A one-param synthesized callable whose body is a single `MethodCall` on
    /// a literal `__SupplyQuitForwarder` instance carrying the enclosing supply
    /// block's `emitter_supplier_id` plus this `whenever`'s own `QUIT` phaser
    /// callbacks — the same synthesized-callable idiom
    /// `build_supply_collector_shim` uses.
    pub(in crate::runtime) fn build_supply_quit_forwarder(
        emitter_supplier_id: u64,
        quit_phasers: Vec<Value>,
        end_marker: Value,
    ) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("end_marker".to_string(), end_marker);
        attrs.insert(
            "emitter_supplier_id".to_string(),
            Value::int(emitter_supplier_id as i64),
        );
        attrs.insert("quit_phasers".to_string(), Value::array(quit_phasers));
        let instance = Value::make_instance(crate::sym!("__SupplyQuitForwarder"), attrs);
        super::native_shim::native_method_shim(instance, "__mutsu_supply_forward_quit", true)
    }
}
