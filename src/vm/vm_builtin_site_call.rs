//! A zero-argument built-in method call on a plain `@`/`%` local
//! (`@a.elems`, `%h.keys`), answered straight from the slot by the row the
//! method-site lane remembered for it (#8888).
//!
//! `GetLocal(s); CallMethodMut { arity: 0, target_slot: Some(s), .. }` is a
//! borrowable call shape (ADR-19599 D1, `vm_borrowed_call`). For an instance
//! receiver the borrowed call runs the user method on the borrowed slot. For
//! an `Array`/`Hash` node the shape used to fall back to the `GetLocal`, so
//! the call paid the whole method-site protocol: the receiver read, every
//! layer of `exec_call_method_mut_site` in front of the lane, the lane's
//! guards and receiver classification, the row's dispatch, and the result's
//! drain. A `$t = @a.elems` loop spent ~2,500 instructions per call on that,
//! where the row answers in ~45.
//!
//! # Why this answers what the full path would
//!
//! It runs only where the full path's answer is the lane's, for a row the
//! lane resolved before:
//!
//! * the receiver read is the `GetLocal` aggregate fast path's
//!   (`exec_get_local_op_inner`, #19286): its conditions are asked as they
//!   are there, and a cell in the slot declines;
//! * the receiver is an `Array`/`Hash` node, which none of the layers in
//!   front of the lane answers: the Pair accessor and inert-scalar row fronts
//!   take other kinds, an arity-0 call has no named arguments, the
//!   method-site IC and the ctor front answer user classes and type objects,
//!   and `.VAR` is refused here by name;
//! * the lane's own per-call guards are asked as the lane asks them
//!   (`site_lane_answer`): the static site admission, no pending writeback,
//!   no user `^find_method`, no accessor-ref request, no wrap chain reaching
//!   the receiver, no composed role view, and no nested Proxy for a row that
//!   renders the elements;
//! * the row is the lane's own memo entry for this receiver shape under the
//!   current registry generation, and only a pure row is taken;
//! * the answer leaves as `finish_method_site_lane` lets an `Ok` answer
//!   leave (`method_site_lane_entry_bookkeeping`, the caller-var writeback
//!   claim), then HLL-izes as every method call site does.
//!
//! A row that declines, or answers with an error, leaves everything as it
//! was: the receiver is only read until the commit, so the caller runs the
//! `GetLocal` and the call as before.

use super::*;
use crate::builtins::method_table::{self, Receiver};

impl Interpreter {
    /// The zero-argument call on the `@`/`%` local `idx` whose `GetLocal` is
    /// at `code.ops[ip]`, answered by the remembered row. `Some(next)`: the
    /// result is on the stack and execution continues at `next`, past the
    /// `CallMethodMut`. `None`: nothing changed.
    // Cost: O(1) plus the row.
    pub(super) fn builtin_site_call(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        idx: u32,
    ) -> Option<usize> {
        let call_ip = ip + 1;
        let OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(slot),
            modifier_idx: None,
            quoted: false,
            ..
        } = code.ops.get(call_ip)?
        else {
            return None;
        };
        if *slot != idx || !crate::vm::vm_method_site_static::method_site_static_ok(code, call_ip) {
            return None;
        }
        let idx = idx as usize;
        // The aggregate `GetLocal` fast path's conditions (see the module
        // doc), less the cell, which it reads through and this declines.
        if self.rw_return_context
            || (code.slot_frame_body && super::vm_method_slot_frame::slot_attr_read(code, idx))
        {
            return None;
        }
        let unspoiled = crate::vm::vm_jit::local_read_unspoiled();
        if !(unspoiled || crate::vm::vm_jit::local_read_unspoiled_by_any_name())
            || !code.local_read_plain_aggregate(idx)
            || crate::runtime::shared_store::atomic_lane_entries_exist()
            || self.io.is_thread_clone()
            || !(unspoiled
                || code
                    .locals
                    .get(idx)
                    .is_none_or(|name| !crate::runtime::atomic_names::atomic_name_possible(name)))
        {
            return None;
        }
        // The lane's per-call guards (`site_lane_answer`).
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.accessor_ref().get()
            || self.dispatch.native_base_bypass.is_some()
        {
            return None;
        }
        let target = self.locals.get(idx)?;
        // One view answers both the kind and the composed-role question
        // (`aggregate_current_view` has a view only for a composed node, and
        // a composed one declines here either way).
        let composed = match target.view() {
            ValueView::Array(node, _) => node.composition.is_composed(),
            ValueView::Hash(node) => node.composition.is_composed(),
            _ => return None,
        };
        if composed || target.hash_is_itemized() || self.types.wrap_chains_may_reach(target) {
            return None;
        }
        let receiver = Receiver::of(target)?;
        if receiver.type_object {
            return None;
        }
        let payload = code.method_sites.cached(
            code.constants.len(),
            *name_idx as usize,
            self.types.registry_write_generation(),
        )?;
        if !super::vm_method_site_lane::payload_matches(payload, receiver, 0) {
            return None;
        }
        let row = super::vm_method_site_lane::payload_row(payload)?;
        let entry = method_table::row(row);
        if !entry.handler.is_pure() || entry.flags.contains(method_table::RowFlags::EFFECTS) {
            return None;
        }
        // The row is one of the method's own (`method_table::resolve` keys
        // rows by name), so its name facts are the method's: `.VAR` and the
        // element renderers are asked without reading the name (#14633).
        let facts = entry.name_facts();
        if facts & method_table::name_fact::VAR != 0
            || (facts & method_table::name_fact::RENDERS_ELEMENTS != 0
                && Self::holds_nested_proxy(target))
        {
            return None;
        }
        // An `Array`/`Hash` receiver is no inert scalar: the row's own
        // dispatch answers it (`invoke_on_inert_scalar` would decline).
        let value = match method_table::invoke(row, target, &[])? {
            Ok(value) => value,
            // A warning or an error: the full path settles it.
            Err(_) => return None,
        };
        // -- committed: the lane's exit for an `Ok` answer
        // (`finish_method_site_lane`), with the result going straight onto
        // the stack where the receiver would have been, HLL-ized as every
        // method call site's result is --
        self.method_site_lane_entry_bookkeeping(row);
        self.stack.push(Self::hllize_value(value));
        self.apply_pending_caller_var_writeback(code);
        Some(call_ip + 1)
    }
}
