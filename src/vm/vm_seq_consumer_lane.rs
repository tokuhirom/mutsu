//! `<seq>.join` / `<seq>.sum` with no arguments on a plain `Seq` (#22833).
//!
//! A small `.map` hands back a deferred `Seq`, and the consumer that follows
//! (`@a.map(*.WHICH).join`) walked the whole `CallMethod` probe chain before it
//! reached the `Seq`'s consumption and the native row: ~15 probes for
//! receivers this one cannot be (shaped arrays, lazy slips, `does Sequence`
//! classes, hash and baggy subclasses, proxies, frame rows, accessor reads),
//! about 3.5k instructions per call. This lane goes straight to the two steps
//! that matter for a plain built-in `Seq`: consume it the way the full path
//! does (`consume_seq_for_call`), then run the native row.
//!
//! It declines (leaving the stack untouched) when anything could make the full
//! path answer differently: a modifier, a quoted or spread call, an accessor
//! request, a user `^find_method`, any wrapped method, a user override of the
//! row, a row a user declaration skips, or a receiver that is not a plain
//! `Seq` (an instance of a subclass is an `Instance`, a lazy list a
//! `LazyList`). After consumption the row always runs on the consumed value; a
//! row that declines hands that value to the full path, which would have
//! consumed the `Seq` to the same value first.

use super::*;

impl Interpreter {
    /// Answer an argument-less `join` or `sum` on a plain `Seq` at a
    /// `CallMethod` site, popping the receiver. `None`: the call keeps the
    /// probe chain and nothing was changed.
    // Cost: O(1) to decline; otherwise the Seq's consumption plus the row.
    pub(super) fn try_seq_consumer_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(name.raw, "join" | "sum")
            || self.accessor_ref().get()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.types.has_any_wrap_chains()
            || self.types.pending_proxy_subclass_attr.is_some()
        {
            return None;
        }
        let target = self.stack.last()?;
        if !matches!(target.view(), ValueView::Seq(_)) {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override_sym(&target, name.sym) {
            return None;
        }
        match self.call_skips_rows(&target, name.sym, &[]) {
            Ok(false) => {}
            Ok(true) | Err(_) => return None,
        }
        self.stack.pop();
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        let consumed = match self.consume_seq_for_call(target, name.raw, &mut [], false) {
            Ok(consumed) => consumed,
            Err(e) => return Some(Err(e)),
        };
        match self.try_native_method(&consumed, name.sym, &[]) {
            Some(result) => {
                self.dispatch.method_dispatch_pure = true;
                crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "seq-consumer");
                Some(result)
            }
            None => {
                // The full path runs on the consumed value, as it would have
                // after its own consumption step.
                self.stack.push(consumed);
                None
            }
        }
    }
}
