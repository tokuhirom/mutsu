//! `.push` / `.append` / `.unshift` / `.prepend` on a plain `Hash` or `Array`
//! an expression produced (`$node.children.push: $k => $v`, #22596).
//!
//! The plain `CallMethod` reached the method table's mutating row for such a
//! call only after its whole probe chain (~5k instructions): the accessor,
//! attribute, `take` and meta-method lanes, the argument spread, the Seq,
//! Slip and gather steps, the receiver classification, the dispatch protocol
//! steps and the subclass delegations. For the receivers and arguments this
//! lane admits, every one of those steps declines:
//!
//! - the steps keyed on a method name are keyed on other names (`take`,
//!   `^name`, `VAR`, `new`, renderers, frame-bound rows, `AT-KEY`, ...), or,
//!   for this family, on a receiver this lane refuses: the vivifying ones
//!   (`@x[0].push`, an autovivified type object) want a container location
//!   or a type object;
//! - the steps keyed on the receiver's kind want an instance, a type object,
//!   a `Pair`, a `Proxy`, a container, a `Seq`, a lazy, shaped, composed or
//!   raw (`VMArray`/`VMHash`) aggregate, a `Failure` or `Nil`; a plain `Hash`
//!   or an eager, unshaped `Array` (`DispatchShape::Hash`/`Array`) is none;
//! - the steps keyed on an argument want a `|` spread or a named argument
//!   (an argument-source descriptor, refused here), a `Junction`, a `Seq`,
//!   or a value bound in a BOOT box; the arguments admitted here are scalars,
//!   `Pair`s and class instances, and `hllize_call_args` still runs on them;
//! - the steps keyed on program state: a user `^find_method`, a `.wrap`
//!   chain that can reach the receiver, a user declaration that takes the
//!   call from the row (`call_skips_rows`, lever A) and a pending Proxy
//!   subclass attribute are checked here as the full path checks them.
//!
//! The answer is then the full path's own: `invoke_mut` on the receiver
//! detached from no location, writing through its shared node.

use super::*;

impl Interpreter {
    /// The collection lanes in front of the plain `CallMethod`'s probe chain:
    /// this module's for the append family, `vm_collection_view_lane`'s for
    /// the element views and `vm_seq_map_lane`'s for `.map` on a settled Seq.
    // Cost: O(1) to pick the lane; the lane's own cost.
    pub(super) fn try_collection_call_lane(
        &mut self,
        code: &CompiledCode,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity == 0 {
            if modifier_idx.is_some() || quoted || arg_sources_idx.is_some() {
                return None;
            }
            return self
                .try_collection_view_lane(name)
                .or_else(|| self.try_seq_consumer_lane(name));
        }
        if name.raw == "map" {
            return self.try_seq_map_lane(name, arity, modifier_idx, quoted, arg_sources_idx);
        }
        if name.raw == "flat" {
            if arity != 1
                || modifier_idx.is_some()
                || quoted
                || self.arg_sources_spread(code, arg_sources_idx)
            {
                return None;
            }
            return self.try_seq_hammer_lane(name);
        }
        self.try_collection_append_lane(name, arity, modifier_idx, quoted, arg_sources_idx)
    }

    /// The answer to the `CallMethod` of `name` with `arity` arguments on
    /// the stack (receiver below them), or `None` to run the full path: a
    /// modified, quoted or named/spread call, or one under an accessor-ref
    /// request, keeps it.
    /// Takes the receiver and arguments off the stack only when it answers.
    // Cost: O(a) to decide, a = arguments; then the row's own cost.
    fn try_collection_append_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (method_sym, arity) = (name.sym, arity as usize);
        if !matches!(name.raw, "push" | "append" | "unshift" | "prepend")
            || arity == 0
            || modifier_idx.is_some()
            || quoted
            || arg_sources_idx.is_some()
            || self.accessor_ref().get()
            || self.types.pending_proxy_subclass_attr.is_some()
            || self.types.has_any_wrap_chains()
        {
            return None;
        }
        let base = self.stack.len().checked_sub(arity + 1)?;
        let target = &self.stack[base];
        if !matches!(
            target.dispatch_shape(),
            Some(crate::value::DispatchShape::Hash | crate::value::DispatchShape::Array)
        ) || crate::runtime::boot_collection::is_boot_collection_invocant(target)
            || !self.stack[base + 1..].iter().all(append_lane_arg)
            || self.types.wrap_chains_may_reach(target)
            || Self::aggregate_current_view(target).is_some()
            || crate::builtins::method_table::mut_owners_of(target).is_none()
        {
            return None;
        }
        let mut target = target.clone();
        if self.native_lever_a_user_override_sym(&target, method_sym) {
            return None;
        }
        // The row stores values: an argument handed over in its container
        // (`.push(@a.tail)`) is read out of it here.
        let values = self.stack[base + 1..].iter().map(|arg| {
            if arg.is_container_ref() {
                arg.deref_container()
            } else {
                arg.clone()
            }
        });
        let args = crate::vm::vm_call_helpers::hllize_call_args(values.collect());
        match self.call_skips_rows(&target, method_sym, &args) {
            Ok(false) => {}
            Ok(true) | Err(_) => return None,
        }
        let mut place = crate::builtins::method_table::ReceiverPlace::detached(&mut target);
        let result =
            crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)?;
        self.stack.truncate(base);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = false;
        crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "append-lane");
        Some(result)
    }
}

/// Whether the append lane takes `arg` as it stands: a scalar, a `Pair` or a
/// class instance, which no step of the full path rewrites (no `Seq` to
/// read, no `Slip` to flatten, no `Junction` to autothread). So is a container
/// that holds one.
// Cost: O(1), a tag probe, plus one through a container.
fn append_lane_arg(arg: &Value) -> bool {
    if arg.is_container_ref() {
        return append_lane_value(&arg.deref_container());
    }
    append_lane_value(arg)
}

/// [`append_lane_arg`] for a value out of its container.
// Cost: O(1), a tag probe.
fn append_lane_value(arg: &Value) -> bool {
    matches!(
        arg.view(),
        ValueView::Int(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Instance { .. }
    )
}
