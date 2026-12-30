//! `.values` / `.kv` / `.pairs` on a plain `Hash` or `Array`, and `.Seq` and
//! `.List` on a plain `Array`, a variable's or one an expression produced
//! (`for $node.children.kv -> $k, $v { ... }`, #22596).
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
//!
//! `.List` is a copy of the elements' values, which the method table's pure
//! row makes.

use super::*;

impl Interpreter {
    /// `OpCode::MarkValuesReadContext`: the `.values` call that follows is
    /// only read. The request is made for a plain Hash alone, whose call
    /// always reaches the lane below, so it cannot outlive that call.
    // Cost: O(1).
    pub(super) fn mark_values_read(&mut self) {
        let hash = self.stack.last().is_some_and(|target| {
            target.dispatch_shape() == Some(crate::value::DispatchShape::Hash)
        });
        self.values_read().set(hash);
    }

    /// The element view `name` of the receiver on the stack top, or `None`
    /// to run the full path. Takes the receiver off the stack only when it
    /// answers. The caller has refused a modifier, a quoted name and argument
    /// sources.
    // Cost: O(1) to decide; the producer's O(n), n = elements.
    pub(super) fn try_collection_view_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        let values_only = self.values_read().take();
        let array_only = crate::sym_in!(name.sym, "Seq" | "List");
        if !array_only && !super::vm_element_producers::views_elements(name.raw) {
            return None;
        }
        let target = self.stack.last()?;
        // A hash's `.Seq` is the Seq of its pairs, and an array with a lazy
        // tail answers through its lazy view, a shaped one through its leaves.
        if array_only
            && (target.dispatch_shape() != Some(crate::value::DispatchShape::Array)
                || target
                    .with_array_inplace(|data, _| data.is_lazy())
                    .unwrap_or(true)
                || crate::runtime::utils::is_shaped_array(target))
        {
            return None;
        }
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
        // A loop that only reads the values takes the pure row's answer: the
        // hash keeps its elements unpromoted (#22888).
        let read = if values_only {
            crate::builtins::method_table::invoke_owner_pure(&["Map"], &target, name.sym)
        } else if crate::sym_in!(name.sym, "List") {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
            crate::builtins::method_table::invoke_owner_pure(&["Array"], &target, name.sym)
        } else {
            None
        };
        let outcome = if read.is_some() {
            "view-lane-read"
        } else {
            "view-lane"
        };
        let produced = match read {
            Some(read) => read,
            None => match self.try_element_container_producer(&target, name.raw, &[]) {
                Ok(Some(produced)) => Ok(produced),
                Ok(None) => return None,
                Err(e) => Err(e),
            },
        };
        self.stack.pop();
        // The full path consumes an accessor-ref request (a `for` source asks
        // every call for its container); a collection has none to give.
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", outcome);
        Some(produced)
    }
}
