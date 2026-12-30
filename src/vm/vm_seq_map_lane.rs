//! `.map(&f)` on a `Seq` an expression produced (`@point.kv.map(-> $i, $p
//! { ... })`, Math::NIntegrate's trapezoidal rule) goes straight to its
//! deferred map.
//!
//! The receiver is not a variable, so the call compiles to a plain
//! `CallMethod` and walked the whole probe chain: the receiver probes, the
//! consumption step (`reify_or_consume_seq_target`, which asks the method
//! table's touch, laziness and consumption rows by name), the method-table
//! row, and `dispatch_map_method`, which copies the elements twice more on
//! the way to the deferred `MapGrep` Seq. About 12k instructions for an
//! answer that depends only on the elements and the callback.
//!
//! # Why the lane answers what the chain would
//!
//! It takes only a call every step of that chain hands on unchanged:
//!
//! * `.map` with one positional argument that is a code object (`Sub`): no
//!   modifier, no quoted name, no named or spread argument, so no adverb,
//!   Pair handling or coercion applies;
//! * a receiver that is a `Seq` (not its `List` view), not lazy, not asked to
//!   cache (`needs_touch`), which either already holds all its elements or
//!   still has its unread pure cursor (`@a.kv`, `List.values`: a finite walk
//!   over values that cannot re-enter the VM). None of the consumption
//!   step's touches (gather and iterator streams, `IO::Handle.lines` pipes,
//!   regex `comb`) applies, and its consuming read settles the cursor, takes
//!   the elements and leaves the body consumed, which the lane does with the
//!   same call ([`SeqBody::take`](crate::value::seq_body::SeqBody::take));
//!   the unread elements of an Array are not taken but chained onto, as the
//!   full path does (`map_grep_receiver_chain`): the callback may add some;
//! * nothing that can replace the builtin: no user override of `map`
//!   (`native_lever_a_user_override_sym`), no wrap chain reaching the
//!   receiver, no user `^find_method`, no pending accessor-ref request;
//! * not inside a gather body that is being pulled, where `.map` runs eagerly.
//!
//! The Seq it builds is `dispatch_map_method`'s for that receiver: the
//! elements as a snapshot, the plain `Map` mode, and a plan that knows
//! whether the elements are bare values (#19839). The callback runs at
//! consumption exactly as it does from the full path.

use super::*;
use crate::core_ext::MapGrepPlanSlotSourceExt;

impl Interpreter {
    /// Answer `<expr>.map(&f)` on a settled `Seq` at a `CallMethod` site,
    /// popping the receiver and the callback. `None`: the call keeps the
    /// probe chain, and nothing was changed.
    // Cost: O(1) to decline or to chain onto an Array's unread elements; O(n)
    // to move the n elements otherwise.
    pub(super) fn try_seq_map_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if name.raw != "map"
            || arity != 1
            || modifier_idx.is_some()
            || quoted
            || arg_sources_idx.is_some()
            || self.accessor_ref().get()
            || self.async_state.gather_items_len() != 0
            || self.types.pending_proxy_subclass_attr.is_some()
        {
            return None;
        }
        let len = self.stack.len();
        let target = self.stack.get(len.checked_sub(2)?)?.clone();
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        if !matches!(body.view(), crate::value::SeqView::Seq)
            || !(body.holds_eager_elements() || body.has_unread_pure_source() && !body.is_lazy())
            || !body.needs_touch()
            || !matches!(self.stack.last()?.view(), ValueView::Sub(_))
            || self.types.wrap_chains_may_reach(&target)
            || self.native_lever_a_user_override_sym(&target, name.sym)
        {
            return None;
        }
        let func = self.stack.last()?.clone();
        if let Err(err) = self.validate_map_callable(std::slice::from_ref(&func), &target) {
            return Some(Err(err));
        }
        let bare_values = body.has_bare_values();
        let items = if let Some(source) = body.take_array_values_source() {
            crate::value::MapGrepItems::Chain(crate::value::MapGrepChain::new(Vec::new(), source))
        } else {
            // Settled and not cached: the read takes the elements and leaves
            // the body consumed, as the consumption step's does.
            match body.take(|_, _| Ok(())) {
                Ok((items, crate::value::SeqTaken::Taken)) => {
                    crate::value::MapGrepItems::Snapshot(std::sync::Arc::new(items))
                }
                Ok(_) => return None,
                Err(err) => return Some(Err(err)),
            }
        };
        self.stack.truncate(len - 2);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "seq-map-lane");
        if matches!(&items, crate::value::MapGrepItems::Snapshot(items) if items.is_empty()) {
            return Some(Ok(Value::seq(Vec::new())));
        }
        Some(Ok(Value::seq_deferred(crate::value::SeqSource::MapGrep {
            items,
            pos: 0,
            func: Some(func),
            fatal: self.module.fatal_mode,
            mode: crate::value::MapGrepMode::Map,
            plan: crate::runtime::map_grep_plan::MapGrepPlanSlot::for_source(bare_values),
        })))
    }
}
