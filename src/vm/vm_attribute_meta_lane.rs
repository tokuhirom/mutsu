//! The reading metamethods of a plain `Attribute` metaobject (`.name`,
//! `.package`, `.type`, `.get_value($obj)`, ...), answered at the top of the
//! method-call opcodes.
//!
//! `try_attribute_meta_row` (`vm_attribute_meta_row.rs`) already answers these
//! from `Attribute`'s rows, but from inside the compiled dispatch, after the
//! opcode's receiver probes and argument handling: ~20k instructions of a
//! `$attr.package` call. EEL's state copier calls four of them per attribute
//! of every event it copies (#17530). For a receiver that is an `Attribute`
//! instance (no subclass, no `augment` of `Attribute` declaring the method),
//! or one with roles mixed in that have neither a method nor an attribute of
//! that name (AttrX::Mooish, #15688), none of those probes claims the call:
//! they key on a container or `Proxy` receiver, a user class, a mixin, a
//! wrapped method, a `^find_method`, or a lazy or `|`-spread argument, which the
//! guard below refuses. The lane answers with the same rows, before them.
//!
//! `.set_value($obj, $value)` binds its value, so the lane first turns a
//! variable argument into its container, with the full path's own step
//! (`prepare_attribute_set_value_arg`). `set_rw`, `set_build` and the rest keep
//! the full path.

use super::*;

/// The `Attribute` methods the lane answers: pure reads of the metaobject
/// or, for `get_value`, of the object it is asked about; and `set_value`.
// Cost: O(1).
fn lane_method(method: &str) -> bool {
    matches!(
        method,
        "name"
            | "package"
            | "type"
            | "has_accessor"
            | "rw"
            | "readonly"
            | "required"
            | "get_value"
            | "set_value"
    )
}

impl Interpreter {
    /// Whether the receiver of a lane method is an `Attribute` nothing overrides
    /// the method on: a plain one, or one a `does` reblessed whose roles have no
    /// method and no attribute accessor of that name.
    // Cost: O(1) for a plain `Attribute`; O(m), m = MRO length, for one with
    // roles mixed in, plus a memoized method probe.
    fn is_lane_attribute(&mut self, target: &Value, method_sym: crate::symbol::Symbol) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        class_name == crate::sym!("Attribute")
            || crate::value::attribute_class::is_attribute_class(class_name)
                && self.attribute_meta_row_will_handle(target, method_sym)
    }

    /// Answer a lane method of an `Attribute`, replacing the
    /// receiver and arguments on the stack with the result. `None` leaves the
    /// stack untouched and the call to the generic path.
    // Cost: O(1) for the guard (a name compare, a tag test, a memoized
    // `has_user_method` probe, an argument scan); a hit costs the row.
    pub(super) fn try_attribute_meta_lane(
        &mut self,
        code: &CompiledCode,
        method: &str,
        method_sym: crate::symbol::Symbol,
        arity: u32,
        plain_call: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        // `plain_call`: no `.^`/`.?`/`.!` modifier and no quoted name.
        if !lane_method(method)
            || !plain_call
            || self.types.registry().method_sym_ever_wrapped(method_sym)
            || self.types.find_method_on(crate::sym!("Attribute"))
        {
            return None;
        }
        let arity = arity as usize;
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let stores = method == "set_value";
        if stores && (arity != 2 || self.accessor_ref().get()) {
            return None;
        }
        // A tag test ahead of the clone: the lane is asked for any `.name`.
        if !matches!(self.stack[target_idx].view(), ValueView::Instance { .. }) {
            return None;
        }
        let target = self.stack[target_idx].clone();
        if !self.is_lane_attribute(&target, method_sym) {
            return None;
        }
        // Arguments the generic path would rewrite before binding: a `|`
        // spread, a container, a `Proxy`, a lazy or deferred list.
        if crate::vm::vm_call_helpers::decode_arg_slip_positions(code, arg_sources_idx).is_some()
            || self.stack[target_idx + 1..].iter().any(|a| {
                let a = if stores { a.unwrap_varref() } else { a };
                a.is_proxy_value()
                    || a.is_container_ref()
                    || matches!(
                        a.view(),
                        ValueView::LazyList(_) | ValueView::Seq(_) | ValueView::Slip(_)
                    )
            })
        {
            return None;
        }
        if !crate::builtins::method_table::owner_declares("Attribute", method_sym)
            || self.has_user_method_sym("Attribute", method_sym)
        {
            return None;
        }
        let mut args =
            crate::vm::vm_call_helpers::hllize_call_args(self.stack[target_idx + 1..].to_vec());
        if stores {
            args[0] = args[0].unwrap_varref().clone();
            let sources = self.decode_arg_sources_shared(code, arg_sources_idx);
            self.dispatch
                .set_pending_call_arg_sources_shared(sources.map(|(names, _)| names));
            self.prepare_attribute_set_value_arg(code, &target, method_sym, &mut args);
        }
        let answer = crate::builtins::method_table::invoke_owner(
            self,
            &["Attribute"],
            method,
            &args,
            || target,
        )?;
        self.stack.truncate(target_idx);
        // A bind asks for the container, and `get_value` answers with it
        // anyway (`my $slot := $attr.get_value($o)`).
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "attribute-lane");
        Some(answer)
    }
}
