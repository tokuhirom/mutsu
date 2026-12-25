//! `.map` on a named plain Array goes straight to its deferred map
//! (#19399, bench-ctor's `@!resources = @!resources.map(*.flat)`).
//!
//! `@a.map(&f)` compiles to `CallMethodMut` (the receiver is a variable), so
//! it walked the whole mutable dispatch chain: ~30 receiver probes, the
//! native-method skip for `map`/`grep`/`first` on an `@` target (a callback
//! may write `$_` back into the array), and the interpreter's
//! `call_method_mut_with_values`, whose map-rw arm finally builds the
//! deferred `MapGrep` Seq. About 8k instructions of chain for an answer that
//! depends only on the receiver and the callback.
//!
//! This lane builds that Seq with the same routine
//! ([`Interpreter::map_rw_writeback_seq`]) in front of the chain.
//!
//! # Why the lane answers what the chain would
//!
//! It takes only a call the chain hands to the map-rw arm unchanged:
//!
//! * `.map` with one positional argument, no modifier, unquoted, on a
//!   variable spelled with `@`;
//! * a receiver that is a plain `Array` value: not an instance (a user class
//!   with its own `map`, a `CArray`), not a mixin, not a Proxy, not a live
//!   lazy list, which are exactly the shapes the arm or the probes before it
//!   treat specially;
//! * a callback that is a code object (`Sub`), so no named-argument filter,
//!   Pair handling or coercion applies to it;
//! * nothing that can replace the builtin: no user override of `map` on
//!   `Array` (`native_lever_a_user_override`), no wrap chain, no user
//!   `^find_method`, no pending accessor-ref request.
//!
//! The Seq is deferred, so the callback runs at consumption exactly as it
//! does from the arm.

use super::*;

impl Interpreter {
    /// Resolve a native callback on a named receiver after the compiled
    /// dispatcher has looked for user methods. The array retains its live
    /// source and the hash exposes its element containers through Pairs.
    // Cost: O(1) for unrelated calls. A named callback costs O(a) to inspect a
    // arguments, plus the array callback row or preparation of e Hash pairs.
    pub(super) fn try_compiled_named_callback(
        &mut self,
        target_name: &str,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let name = method.as_str();
        if !super::vm_row_skip::writes_back_through_callback(name)
            || args.is_empty()
            || !matches!(target_name.as_bytes().first(), Some(b'@' | b'%'))
            || self.accessor_ref().get()
            || self.types.method_wrapped_for(target, method)
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.native_lever_a_user_override_sym(target, method)
        {
            return None;
        }
        if target_name.starts_with('@') {
            if !matches!(args, [arg] if matches!(arg.view(), ValueView::Sub(_)))
                || !matches!(target.view(), ValueView::Array(_, kind) if !kind.is_lazy())
            {
                return None;
            }
            if name == "map" {
                return Some(self.map_rw_writeback_seq(target, args));
            }
            // The grep and first rows already read the live Array contents.
            return crate::builtins::method_table::invoke_owner(self, &["Any"], name, args, || {
                target.clone()
            });
        }
        if args.iter().any(Value::is_junction_value) {
            return None;
        }
        let source = Self::named_hash_iteration_source(target_name, target, name, args)?;
        Some(self.try_compiled_method_or_interpret_sym(source, method, args.to_vec()))
    }

    /// Answer `@a.map(&f)` at a `CallMethodMut` site from its deferred map,
    /// popping the receiver and the callback. `None`: the call keeps the
    /// dispatch chain, and nothing was changed.
    // Cost: O(1) to decline; O(1) on a non-shaped Array otherwise
    // (`map_rw_writeback_seq`).
    pub(super) fn try_map_rw_lane(
        &mut self,
        code: &CompiledCode,
        method: &str,
        arity: u32,
        target_name_idx: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "map"
            || arity != 1
            || modifier_idx.is_some()
            || quoted
            || !crate::vm::vm_value_helpers::const_str(code, target_name_idx).starts_with('@')
            || self.accessor_ref().get()
            || self.types.registry().method_name_ever_wrapped(method)
            || crate::runtime::find_method_intercept::any_user_find_method()
        {
            return None;
        }
        let len = self.stack.len();
        let target = self.stack.get(len.checked_sub(2)?)?;
        // A lazy array (ADR-19760) maps through its lazy view instead.
        if !matches!(target.view(), ValueView::Array(_, kind) if !kind.is_lazy())
            || !matches!(self.stack.last()?.view(), ValueView::Sub(_))
        {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override(&target, method) {
            return None;
        }
        let func = self.stack.pop()?;
        self.stack.pop();
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "map-rw-lane");
        Some(self.map_rw_writeback_seq(&target, std::slice::from_ref(&func)))
    }
}
