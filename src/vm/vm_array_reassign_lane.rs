//! The `@x = <list>` lane: a plain re-assignment of an untyped `@` lexical
//! (`my @x`, an `@x is copy` parameter) that already holds its Array.
//!
//! Raku's `Array.STORE` refills the container the variable holds. The
//! general store (`exec_set_local_op_store`) gets there through the tie and
//! mixin probes, the typed-container coercion, the circular-reference fixup
//! and the env mirror under the main-alias spelling, ~3.5k instructions for
//! a one-element list. The refill keeps the Array's node, so every place
//! that names the variable (the slot, a capture cell in it, the frame env's
//! mirror) already holds the result and none of them is written here.
//!
//! The lane declines, with nothing consumed, for anything but a plain Array
//! in the slot (typed, shaped, lazy, with a default, a composed role, a tied
//! instance, a bound slice), a slot whose env mirror names another
//! container, any pending store mark, and the right-hand sides
//! `list_assign_contents` / `list_assign_plain` leave to the general store.

use super::vm_list_assign_contents::list_assign_plain;
use super::*;
use crate::binding_desc::DeclaredConstraint;
use crate::value::container_lane::LaneGuard;
use crate::value::{ArrayData, ArrayKind};

/// The node of a plain untyped Array: no element type, default, shape,
/// lazy tail or composed role.
// Cost: O(1).
pub(super) fn plain_array_node(v: &Value) -> Option<crate::gc::Gc<ArrayData>> {
    match v.view() {
        ValueView::Array(gc, ArrayKind::Array)
            if gc.value_type.is_none()
                && gc.declared_type.is_none()
                && gc.default.is_none()
                && gc.shape.is_none()
                && !gc.is_lazy()
                && !gc.composition.is_composed() =>
        {
            Some((*gc).clone())
        }
        _ => None,
    }
}

impl Interpreter {
    /// Try the lane for the `SetLocal` of slot `idx`; `Ok(true)` when the
    /// store was done (the value popped), `Ok(false)` with the stack as
    /// found. An error is the right-hand side's own (reifying its Seq).
    // Cost: O(n), n = elements of the right-hand side, plus O(1) of flag,
    // slot and env probes.
    pub(super) fn exec_set_local_array_reassign_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<bool, RuntimeError> {
        let idx = idx as usize;
        let Some(desc) = code.binding_descs.get(idx) else {
            return Ok(false);
        };
        if !desc.flags.simple_array_local()
            || !self.mark_ctx.store_flags_clear()
            || (code.declared_constraint(idx) != DeclaredConstraint::Untyped
                && super::vm_var_assign_set_local::slot_type_constraint_possible(code, idx))
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
        {
            return Ok(false);
        }
        let old_gc = match self.locals[idx].view() {
            // A variable a closure captured: the cell holds the Array.
            ValueView::ContainerRef(cell) => {
                if cell.readonly_kind().is_some()
                    || crate::value::lookup_cell_constraint_unless_trivial(&cell).is_some()
                {
                    return Ok(false);
                }
                LaneGuard::load_cell(&cell).and_then(|(held, _guard)| plain_array_node(&held))
            }
            _ => crate::value::container_lock::container_node_addr(&self.locals[idx])
                .and_then(LaneGuard::node)
                .and_then(|_guard| plain_array_node(&self.locals[idx])),
        };
        let Some(old_gc) = old_gc else {
            return Ok(false);
        };
        // The name's env entry, when there is one, has to be this Array: the
        // general store re-points a mirror that went stale.
        let (Some(name), Some(sym)) = (code.locals.get(idx), code.locals_sym.get(idx).copied())
        else {
            return Ok(false);
        };
        let mirrored = match self.env().get_for(name, Some(sym)) {
            Some(v) => plain_array_node(&v.deref_container())
                .is_some_and(|gc| crate::gc::Gc::ptr_eq(&gc, &old_gc)),
            None => !code.needs_env_sync.get(idx).copied().unwrap_or(true),
        };
        if !mirrored {
            return Ok(false);
        }
        let Some(contents) = self.list_assign_contents()? else {
            return Ok(false);
        };
        let ValueView::Array(new_gc, _) = contents.view() else {
            return Ok(false);
        };
        // `@x = @x`: the contents already are the container's.
        if !crate::gc::Gc::ptr_eq(&new_gc, &old_gc) {
            if !list_assign_plain(&new_gc, Some(&old_gc)) {
                return Ok(false);
            }
            drop(crate::vm::vm_var_assign_ops::array_inplace_reassign(
                &old_gc,
                &new_gc,
                ArrayKind::Array,
            ));
        }
        self.stack.pop();
        Ok(true)
    }
}
