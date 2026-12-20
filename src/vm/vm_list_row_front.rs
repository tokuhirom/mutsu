//! The method-table front for a 0-argument call on a `List`/`Array` value
//! held in a scalar (`$l.tail`, `$^a.elems`; ADR-22739, the Grid priority
//! closure `{ $^a.tail <=> $^b.tail }`).
//!
//! `vm_builtin_site_call` answers such a call on an `@`/`%` local from the
//! site's memoized row, fused with the `GetLocal`; `vm_scalar_row_front`
//! answers it on an inert scalar. A list held in a `$` variable or parameter
//! took the whole `CallMethodMut` preamble before the lane's row instead.
//! For a call with no arguments on such a receiver the preamble's steps all
//! decline, as they do for an inert scalar (`vm_scalar_row_front`'s module
//! doc): there are no arguments, the IC and the ctor front answer only
//! instances and type objects, and `.VAR` is excluded by the site's static
//! verdict.
//!
//! The front answers only from the site's existing memo under the current
//! registry write generation, and only a `Handler::Pure` row without
//! effects, on a receiver `vm_builtin_site_call` would take: not composed
//! with a role, no wrap chain reaching it, no nested Proxy for a row that
//! renders the elements. The same check, made before a call, is what lets the
//! light closure call admit such a call on one of its parameters
//! (`LightClosureShape::param_method_sites`): the call then never reaches
//! the general path, which reads and writes the receiver's variable by name.

use super::vm_method_site_lane::{payload_matches, payload_row};
use super::vm_scalar_row_front::scalar_row_front_name;
use super::*;
use crate::builtins::method_table::{self, Receiver};

impl Interpreter {
    /// The pure row the site at `code.ops[ip]` remembers for the list
    /// `target`, when the front may answer the call with it.
    // Cost: O(1), plus the nested-Proxy scan (O(n) elements) for a row that
    // renders the elements.
    pub(super) fn list_row_front_row(
        &self,
        code: &CompiledCode,
        ip: usize,
        target: &Value,
    ) -> Option<method_table::RowId> {
        let name_idx = scalar_row_front_name(code.ops.get(ip)?)?;
        let composed = match target.view() {
            ValueView::Array(node, _) => node.composition.is_composed(),
            _ => return None,
        };
        if composed
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.accessor_ref().get()
            || self.dispatch.native_base_bypass.is_some()
            || !crate::vm::vm_method_site_static::method_site_static_ok(code, ip)
            || self.types.wrap_chains_may_reach(target)
        {
            return None;
        }
        let receiver = Receiver::of(target)?;
        if receiver.type_object {
            return None;
        }
        let payload = code.method_sites.cached(
            code.constants.len(),
            name_idx as usize,
            self.types.registry_write_generation(),
        )?;
        if !payload_matches(payload, receiver, 0) {
            return None;
        }
        let row = payload_row(payload)?;
        let entry = method_table::row(row);
        if !entry.handler.is_pure() || entry.flags.contains(method_table::RowFlags::EFFECTS) {
            return None;
        }
        let facts = entry.name_facts();
        if facts & method_table::name_fact::VAR != 0
            || (facts & method_table::name_fact::RENDERS_ELEMENTS != 0
                && Self::holds_nested_proxy(target))
        {
            return None;
        }
        Some(row)
    }

    /// Answer the 0-argument call at `code.ops[ip]` on the list on top of the
    /// stack from its remembered row, written in place of the receiver;
    /// `None` with the stack untouched otherwise.
    // Cost: O(1) plus the row's handler.
    pub(super) fn try_list_row_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let target = self.stack.last()?;
        if !target.is_array_view_value() {
            return None;
        }
        let row = self.list_row_front_row(code, ip, target)?;
        let target = self.stack.last()?;
        let value = match method_table::invoke(row, target, &[])? {
            // A native array's `sort`/`tail`/... answers its own type, as the
            // full path's `retype_receiver` makes it.
            Ok(value) => method_table::native_array_result::retype(
                target,
                crate::vm::vm_value_helpers::const_str(code, scalar_row_front_name(&code.ops[ip])?),
                value,
            ),
            // A warning settles, and an error reports, on the lane's path;
            // the row is pure, so running it again there changes nothing.
            Err(_) => return None,
        };
        self.finish_scalar_row_front(code, Self::hllize_value(value));
        Some(Ok(()))
    }
}
