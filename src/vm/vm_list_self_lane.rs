//! `.list` on a plain `List` / `Array` or a lazy `Match` goes straight to the
//! answer (#18416).
//!
//! A grammar action's `for @$0 { ... }` asks `$0` for its list: a quantified
//! capture's `List` of matches, or one lazy `Match` whose positional captures
//! are its list. The `CallMethodMut` walked the mutating dispatch chain's
//! receiver probes (sequence, lazy-stream, shaped, hash-storage, baggy and
//! accessor probes, the proto and wrap checks) before the native `list` row
//! answered the receiver itself: ~10k instructions for an identity.
//!
//! # Why the lane answers what the chain would
//!
//! It takes only a call no probe in front of the native row would have
//! answered differently, the gate the other front lanes use
//! (`vm_pair_accessor_lane`, `vm_str_coercion_lane`):
//!
//! * `.list`, no arguments, no modifier, unquoted;
//! * the receiver on the stack is the value itself, not a container, and is
//!   either a plain `List` / `Array` (not itemized, shaped or lazy, no
//!   element or declared type, so no native array, and no role composed onto
//!   it with `does`, and no `IterationBuffer`), or a lazy `Match` (asked on
//!   its tag, so the test does not materialize it);
//! * nothing replaces the built-in answer: no `augment` or wrap of the
//!   built-in row (`native_lever_a_user_override_sym`), no wrap chain, no
//!   user `^find_method`, the binding is not one several threads share, and
//!   for a `Match` the cursor's class (a grammar) declares no `list`
//!   (`self_list_overridden`'s probe) and no `iterator` (a grammar that
//!   `does Sequence` lists its iterator's elements).
//!
//! A pending accessor-ref request (`@$0` marks one, as `@$.attr` needs its
//! accessor's container) only matters to an instance's accessor or a wrapped
//! one; neither receiver is one, so the chain only consumes it, and so does
//! the lane.
//!
//! The answers are the chain's: the native `list` row's (a plain `List` /
//! `Array` is its own list) and the receiver step's for a `Match` (its
//! positional captures as a `List`, `match_positional_list`, whose own
//! `list` is itself).

use super::*;

impl Interpreter {
    /// The lane for `EXPR.list` (`CallMethod`), above all the `self.x.list`
    /// that `@.x` compiles to: in front of the call site's other layers.
    // Cost: as `try_list_self_lane` for an Array; O(1) to decline.
    pub(super) fn try_list_self_site_front(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } = code.ops[ip]
        else {
            return false;
        };
        if code.const_sym(name_idx) != crate::sym!("list")
            || !self
                .stack
                .last()
                .is_some_and(|target| target.is_array_view_value())
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return false;
        }
        let name = code.const_sym(name_idx);
        let Some(value) = self.try_list_self_lane(name, 0, None, false, "") else {
            return false;
        };
        self.stack.push(value);
        true
    }

    /// Answer `.list` on a plain `List` / `Array` or a lazy `Match` on the
    /// stack top, popping the receiver. `target_name` is the `CallMethodMut`
    /// site's variable. `None`: the call keeps the dispatch chain, and nothing
    /// was changed.
    // Cost: O(1) for a List / Array; O(p) for a Match, p = positional captures
    // (copied once); plus one or two memoized method probes.
    pub(super) fn try_list_self_lane(
        &mut self,
        name: Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        target_name: &str,
    ) -> Option<Value> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || name != crate::sym!("list")
            || self.types.registry().method_sym_ever_wrapped(name)
            || self
                .stack
                .last()
                .is_some_and(|target| self.types.find_method_for(target))
        {
            return None;
        }
        let target = self.stack.last()?;
        let is_match = target.is_lazy_match_value();
        if !is_match && !is_plain_list_self_receiver(target) {
            return None;
        }
        let target = target.clone();
        if self.shared_array_lane_applies(target_name, &target)
            || (is_match && self.match_class_owns_list(&target, name))
            || self.native_lever_a_user_override_sym(&target, name)
        {
            return None;
        }
        let value = if is_match {
            target.match_positional_list(false)
        } else {
            target
        };
        self.stack.pop();
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "list-self-lane");
        Some(value)
    }

    /// Whether the lazy `Match` `target`'s cursor class (a grammar) answers
    /// `list` itself: it declares `list`, or its own `iterator` (a grammar
    /// that `does Sequence` lists its iterator's elements).
    // Cost: two memoized method probes.
    fn match_class_owns_list(&mut self, target: &Value, name: Symbol) -> bool {
        let class = target.match_dispatch_class_sym();
        self.rule_shadows_core_method(target, name)
            || self.has_user_method_of(class, name)
            || self.has_user_method_of(class, crate::sym!("iterator"))
    }
}

/// Whether `target` is a `List` / `Array` whose `.list` is itself: not
/// itemized, shaped or lazy, with no type metadata and no composed role.
// Cost: O(1).
fn is_plain_list_self_receiver(target: &Value) -> bool {
    let ValueView::Array(items, kind) = target.view() else {
        return false;
    };
    matches!(
        kind,
        crate::value::ArrayKind::List | crate::value::ArrayKind::Array
    ) && !items.is_lazy()
        && !items.has_type_meta()
        && !items.composition.is_composed()
        // (An `IterationBuffer` is one item to `.list`.)
        && !target.is_iteration_buffer_view()
        && !crate::runtime::utils::is_shaped_array(target)
}
