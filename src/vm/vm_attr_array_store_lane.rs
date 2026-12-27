//! The `@!x = <list>` store lane: a whole-container assignment to a private
//! array attribute of the running method's `self`, untyped or with a nominal
//! element type (`has Str @!x`) that every new element is exactly of.
//!
//! The general store (`exec_set_local_op_inner`) runs the full container
//! cascade for it: the Seq/LazyList itemization rules, the typed-container
//! coercion and the registry's element type, the `is default` regraft, the
//! circular-reference fixups, the frame-env writes under both twigil spellings
//! and the mirror into `self`'s attribute cell. For an attribute the class
//! layout knows to be untyped ([`AttrStoreKind::PlainArray`]: no element type,
//! `where`, smiley, `is Type`, shape or `is default`) and a list value with no
//! `Nil` element, all of that reduces to what Raku's `Array.STORE` does: the
//! new contents land in the container the attribute holds. That container is
//! the store of record; the frame's slot is a reference to it (ADR-18356 D2),
//! so nothing else has to be written.
//!
//! The contents are copied into the attribute's own node by
//! [`crate::vm::vm_var_assign_ops::array_inplace_reassign`], the same routine the general path
//! uses for an `@` reassignment, so both keep the container's identity: a
//! holder of the attribute's Array (`my $y = @!x`, an accessor's result)
//! observes the store.
//!
//! Everything else takes the general path, which also fills the site cache
//! this lane reads: a typed or traited attribute, a cold site, a role method,
//! a promoted or tied slot, an itemized right-hand side, a `Nil` element, a
//! user iterator, and any pending bind/declaration marker.
//!
//! [`AttrStoreKind::PlainArray`]: crate::value::AttrStoreKind::PlainArray

use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;
use crate::value::{ArrayKind, AttrStoreKind};

impl Interpreter {
    /// Try the lane for the `SetLocal` of slot `idx`; `Ok(true)` when the
    /// store was done (the value is popped), `Ok(false)` with the stack
    /// untouched. An error is the right-hand side's own (reifying its Seq).
    // Cost: O(n), n = elements of the right-hand side (the copy into the
    // attribute's container), plus O(1) of flag, tag and site-cache probes;
    // independent of frame size, env size and class depth.
    pub(super) fn exec_set_local_attr_array_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<bool, RuntimeError> {
        let idx = idx as usize;
        let Some((_, true, '@')) = code.local_attr_key(idx) else {
            return Ok(false);
        };
        if !self.mark_ctx.store_flags_clear() {
            return Ok(false);
        }
        let Some(desc) = code.binding_descs.get(idx) else {
            return Ok(false);
        };
        if !self.set_local_scalar_metadata_lanes_clear(code, idx, desc) {
            return Ok(false);
        }
        let Some((layout_id, slot)) = code.attr_sites.cached(code.attr_site_words(), idx) else {
            return Ok(false);
        };
        if self.types.method_class_top_is_role() {
            return Ok(false);
        }
        let Some(self_val) = self.attr_access_self(code) else {
            return Ok(false);
        };
        let Some(attributes) = Self::self_instance_attrs(&self_val) else {
            return Ok(false);
        };
        let Some(stored) = self.refill_plain_array_attr(&attributes, layout_id, slot)? else {
            return Ok(false);
        };
        self.locals[idx] = stored;
        Ok(true)
    }

    /// [`Self::exec_set_local_attr_array_fast`] for the by-name `SetGlobal`
    /// of constant `name_idx`: a method that only assigns `@!x` has no local
    /// slot for it. The store's own cache word (`vm_attr_global_site`) names
    /// the slot; the frame has no reference of its own to update. `keep`
    /// leaves the attribute's Array on the stack, as the value of an
    /// assignment expression (`AssignExpr`).
    // Cost: O(n), n = elements of the right-hand side, plus O(1) of flag and
    // site-cache probes.
    pub(super) fn exec_set_global_attr_array_fast(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        keep: bool,
    ) -> Result<bool, RuntimeError> {
        let Some((layout_id, slot)) = code
            .attr_sites
            .cached(code.attr_site_words(), code.global_attr_site(name_idx))
        else {
            return Ok(false);
        };
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !name.starts_with("@!")
            || !self.mark_ctx.store_flags_clear()
            || crate::runtime::atomic_names::atomic_name_possible(name)
            || self.types.method_class_top_is_role()
        {
            return Ok(false);
        }
        let Some(self_val) = self.attr_access_self(code) else {
            return Ok(false);
        };
        let Some(attributes) = Self::self_instance_attrs(&self_val) else {
            return Ok(false);
        };
        let Some(stored) = self.refill_plain_array_attr(&attributes, layout_id, slot)? else {
            return Ok(false);
        };
        if keep {
            self.stack.push(stored);
        }
        Ok(true)
    }

    /// Fill the site cache [`Self::exec_set_global_attr_array_fast`] reads
    /// after an `AssignExpr` of `@!x` went the general way, which resolves the
    /// attribute without it.
    // Cost: O(1) once the site is filled, else as `read_self_attr_cell_at`.
    pub(super) fn note_attr_array_expr_site(&mut self, code: &CompiledCode, name_idx: u32) {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let site = code.global_attr_site(name_idx);
        if name.starts_with("@!")
            && code
                .attr_sites
                .cached(code.attr_site_words(), site)
                .is_none()
        {
            let _ = self.read_self_attr_cell_at(code, site, name);
        }
    }

    /// Refill the Array attribute at `slot` of `attributes` with the
    /// list on top of the stack and pop it; the attribute's Array. `None`,
    /// with the stack as found, when the general store has to decide.
    // Cost: O(n), n = elements of the list.
    pub(super) fn refill_plain_array_attr(
        &mut self,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        layout_id: u32,
        slot: usize,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some((key, old_gc)) = plain_array_attr_slot(attributes, layout_id, slot) else {
            return Ok(None);
        };
        let Some(contents) = self.list_assign_contents()? else {
            return Ok(None);
        };
        let ValueView::Array(new_gc, _) = contents.view() else {
            return Ok(None);
        };
        let stored = if crate::gc::Gc::ptr_eq(&new_gc, &old_gc) {
            // `@!x = @!x`: the contents already are the container's.
            Value::array_with_kind(old_gc, ArrayKind::Array)
        } else if super::vm_list_assign_contents::list_assign_plain(&new_gc, Some(&old_gc))
            && old_gc
                .value_type
                .as_deref()
                .is_none_or(|ty| self.elements_exactly(ty, &new_gc))
        {
            crate::vm::vm_var_assign_ops::array_inplace_reassign(&old_gc, &new_gc, ArrayKind::Array)
        } else {
            return Ok(None);
        };
        self.stack.pop();
        // The container was refilled in place, not stored into the slot: the
        // slot counts as initialized all the same (`AttrMap::is_inited`).
        let _ = attributes.as_map().slot_vivify(slot);
        self.types.record_build_attr_write(attributes, key);
        Ok(Some(stored))
    }
}

impl Interpreter {
    /// Whether every element of `items` is exactly of the built-in value type
    /// `ty`, so that an `Array[ty]` keeps it as it is. No elements suit any
    /// type; otherwise a type other than `Int`, `Str`, `Num` and `Bool` is the
    /// general check's, as is a subclass, a type object or a program with a
    /// subset under one of those names.
    // Cost: O(n), n = elements.
    fn elements_exactly(&self, ty: &str, items: &crate::value::ArrayData) -> bool {
        items.is_empty()
            || (matches!(ty, "Int" | "Str" | "Num" | "Bool")
                && self.types.subsets_keep_core_names()
                && items
                    .iter()
                    .all(|v| super::vm_var_assign_set_local::builtin_value_type_exact_named(ty, v)))
    }
}

/// Whether [`Interpreter::refill_plain_array_attr`] can store into `slot`
/// now, so that only the right-hand side is left to decide.
// Cost: as `plain_array_attr_slot`.
pub(super) fn plain_array_attr_ready(
    attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
    layout_id: u32,
    slot: usize,
) -> bool {
    plain_array_attr_slot(attributes, layout_id, slot).is_some()
}

/// The storage key and the container of a [`AttrStoreKind::PlainArray`] or
/// [`AttrStoreKind::TypedArray`] slot `slot` of layout `layout_id`, when it
/// holds a plain real `Array` with no default of its own (not a promoted
/// cell, a tied instance, a lazy or shaped array), whose element type is
/// recorded on it exactly when the attribute declares one.
// Cost: O(1): a read lock, a layout id compare, a slot load, and the array's
// stripe once a second mutator thread exists.
fn plain_array_attr_slot(
    attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
    layout_id: u32,
    slot: usize,
) -> Option<(
    crate::symbol::Symbol,
    crate::gc::Gc<crate::value::ArrayData>,
)> {
    let (key, held, typed) = {
        let map = attributes.as_map();
        let layout = map.layout()?;
        if layout.id() != layout_id || map.has_undeclared() || map.any_detach_on_store() {
            return None;
        }
        let typed = match layout.store_kind(slot) {
            AttrStoreKind::PlainArray => false,
            AttrStoreKind::TypedArray => true,
            _ => return None,
        };
        (layout.key_at(slot), map.slot(slot)?.clone(), typed)
    };
    let _guard = LaneGuard::node(container_node_addr(&held)?)?;
    match held.view() {
        ValueView::Array(gc, ArrayKind::Array)
            if gc.value_type.is_some() == typed
                && gc.declared_type.is_none()
                && gc.default.is_none()
                && gc.shape.is_none() =>
        {
            Some((key, (*gc).clone()))
        }
        _ => None,
    }
}
