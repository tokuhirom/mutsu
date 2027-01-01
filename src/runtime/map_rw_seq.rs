//! `.map` on a named array: the deferred map that writes a callback's `$_`
//! mutation back into the source array (ADR-0058 §9.4), shared by the
//! interpreter's mutable dispatch and the VM's `vm_map_rw_lane`.

use super::*;
use crate::core_ext::MapGrepPlanSlotSourceExt;

impl Interpreter {
    /// Iteration of a named Hash exposes pairs backed by the original element
    /// containers. An immutable Map and a bare-value Hash use ordinary
    /// iteration.
    // Cost: O(e), e = pairs materialized from the hash.
    pub(crate) fn named_hash_iteration_source(
        target_name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        if !matches!(method, "map" | "grep" | "first") || !target_name.starts_with('%') || args.is_empty()
        {
            return None;
        }
        let ValueView::Hash(data) = target.view() else {
            return None;
        };
        if data.declared_type.as_deref() == Some("Map") || data.bare_values {
            return None;
        }
        crate::builtins::method_table::hash_element_pairs(target).map(Value::seq_element_containers)
    }

    /// `.map` on a named array (`@a.map(...)`, `@!attr.map(...)`): the
    /// deferred map whose pull writes a callback's `$_` mutation back into the
    /// source array in place (`MapGrepMode::MapRw`). The one implementation
    /// behind `call_method_mut_with_values`'s map-rw arm and the VM's
    /// `vm_map_rw_lane`, which reaches it without the dispatch chain.
    // Cost: O(1) on a non-shaped Array (`MapGrepItems::Live`), O(e) on any
    // other receiver, e = elements; the callback runs at consumption.
    pub(crate) fn map_rw_writeback_seq(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.validate_map_callable(args, target)?;
        crate::vm::vm_stats::record_dispatch_entry_intercept(
            "callmethodmutwithvalues",
            "map-rw-writeback",
        );
        let items = crate::value::MapGrepItems::of(target, || {
            if crate::runtime::utils::is_shaped_array(target) {
                crate::runtime::utils::shaped_array_leaves(target)
            } else {
                Self::value_to_list(target)
            }
        });
        // With no elements there is neither a callback invocation nor an
        // rw writeback to defer. Avoid creating a MapGrep source merely to
        // reify it immediately as empty; this is the mutable-array route
        // used by attribute TWEAKs such as `@!resources.map(*.flat)`.
        if items.is_empty() {
            return Ok(Value::seq(Vec::new()));
        }
        // ADR-0058 §9.4: this used to run the map loop RIGHT HERE, which
        // made `@a.map({ ... })` -- the commonest `.map` spelling there
        // is -- the one receiver step 2 never reached, because a `.map`
        // on a named array variable compiles to `OpCode::CallMethodMut`
        // and lands in this rw dispatch instead of `dispatch_map_method`.
        // It now defers exactly like every other `.map`: the callback
        // runs at first consumption, through `SeqSource::MapGrep`.
        //
        // The rw write-back is what made deferring this one awkward, and
        // it is carried by `rw_source`: the pull runs
        // `eval_map_over_items_rw_into` and publishes any mutation by writing
        // the source `ArrayData` IN PLACE, so it needs no frame and no
        // name (`publish_rw_map_writeback`). That matters because the
        // pull happens wherever the Seq is consumed -- rakudo writes back
        // at consumption too (`my @a=1,2,3; @a.map({$_++})` leaves
        // `[2 3 4]` only because a sunk statement consumes the Seq).
        let func = self.loop_callback(args.iter().take(1).cloned().collect()).pop();
        // `my @l := (1, 2)`: a List has no elements to write.
        let list = matches!(target.view(), ValueView::Array(_, kind) if kind.is_immutable_list());
        Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
            items,
            pos: 0,
            func,
            fatal: self.module.fatal_mode,
            mode: if list {
                crate::value::MapGrepMode::Map
            } else {
                crate::value::MapGrepMode::MapRw(target.clone())
            },
            plan: crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(list)
                .over(target),
        }))
    }
}
