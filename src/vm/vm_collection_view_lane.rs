//! `.values` / `.kv` / `.pairs` on a plain `Hash` or `Array` an expression
//! produced (`for $node.children.kv -> $k, $v { ... }`, #22596).
//!
//! The view hands out the receiver's element containers, as `%h.values` and
//! `@a.kv` do on a variable (ADR-0045): the receiver is the very container,
//! so `for $o.h.values { $_++ }` writes the attribute's values, as in Rakudo.
//! The full `CallMethod` path reaches the same producer
//! (`try_element_container_producer`) only after its whole probe chain; for
//! the calls this lane admits every step of that chain declines, for the
//! reasons `vm_collection_append_lane` gives (no argument, no modifier, a
//! plain eager unshaped receiver, the same program-state checks). Between the
//! chain and the producer the full path also tries the method table's
//! mutating rows, which name none of these views.

use super::*;

impl Interpreter {
    /// The element view `name` of the receiver on the stack top, or `None`
    /// to run the full path. Takes the receiver off the stack only when it
    /// answers. The caller has refused a modifier, a quoted name and argument
    /// sources.
    // Cost: O(1) to decide; the producer's O(n), n = elements.
    pub(super) fn try_collection_view_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !super::vm_element_producers::views_elements(name.raw)
            || crate::runtime::find_method_intercept::any_user_find_method()
        {
            return None;
        }
        let target = self.stack.last()?;
        if !matches!(
            target.dispatch_shape(),
            Some(crate::value::DispatchShape::Hash | crate::value::DispatchShape::Array)
        ) || crate::runtime::boot_collection::is_boot_collection_invocant(target)
            || self.types.wrap_chains_may_reach(target)
            || Self::aggregate_current_view(target).is_some()
        {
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
        let produced = match self.try_element_container_producer(&target, name.raw, &[]) {
            Ok(Some(produced)) => Ok(produced),
            Ok(None) => return None,
            Err(e) => Err(e),
        };
        self.stack.pop();
        // The full path consumes an accessor-ref request (a `for` source asks
        // every call for its container); a collection has none to give.
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "view-lane");
        Some(produced)
    }
}
