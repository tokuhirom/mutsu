//! The `@!x = <list>` store lane: a whole-container assignment to an untyped
//! private array attribute of the running method's `self`.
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
//! [`Interpreter::array_inplace_reassign`], the same routine the general path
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
        let Some((key, old_gc)) = Self::plain_array_attr_slot(&attributes, layout_id, slot) else {
            return Ok(false);
        };
        let Some(rhs) = self.stack.last() else {
            return Ok(false);
        };
        let contents = match rhs.view() {
            ValueView::Array(_, ArrayKind::Array | ArrayKind::List) => {
                crate::value::array_coerce::coerce_finite_to_array(rhs.clone())
            }
            ValueView::Seq(body)
                if !matches!(
                    body.view(),
                    crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
                ) =>
            {
                // A Seq still to be pulled is reified first, as the general
                // path does -- except over a user iterator, which may make
                // the target a lazy array (`lazy_array_from_seq`).
                if body.needs_touch() {
                    if body.unpulled_iterator().is_some() {
                        return Ok(false);
                    }
                    let body = std::sync::Arc::clone(&body);
                    self.reify_seq_body(&body)?;
                }
                let Some(rhs) = self.stack.last() else {
                    return Ok(false);
                };
                crate::value::array_coerce::coerce_finite_to_array(rhs.clone())
            }
            _ => return Ok(false),
        };
        let ValueView::Array(new_gc, ArrayKind::Array) = contents.view() else {
            return Ok(false);
        };
        // A `Nil` element becomes the container's element default in the
        // general path (`is_hole`); an element holding the attribute's own
        // node is a circular store, whose fixup the general path owns.
        if new_gc.iter().any(|v| {
            v.is_nil()
                || matches!(v.view(), ValueView::Array(g, _) if crate::gc::Gc::ptr_eq(&g, &old_gc))
        }) {
            return Ok(false);
        }
        let stored = if crate::gc::Gc::ptr_eq(&new_gc, &old_gc) {
            // `@!x = @!x`: the contents already are the container's.
            Value::array_with_kind(old_gc, ArrayKind::Array)
        } else {
            Self::array_inplace_reassign(&old_gc, &new_gc, ArrayKind::Array)
        };
        self.stack.pop();
        self.types.record_build_attr_write(&attributes, key);
        self.locals[idx] = stored;
        Ok(true)
    }

    /// The storage key and the container of a [`AttrStoreKind::PlainArray`]
    /// slot `slot` of layout `layout_id`, when it holds a plain real `Array`
    /// with no element type and no default of its own (not a promoted cell, a
    /// tied instance, a lazy or shaped array).
    // Cost: O(1): a read lock, a layout id compare and a slot load.
    fn plain_array_attr_slot(
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        layout_id: u32,
        slot: usize,
    ) -> Option<(
        crate::symbol::Symbol,
        crate::gc::Gc<crate::value::ArrayData>,
    )> {
        let map = attributes.as_map();
        let layout = map.layout()?;
        if layout.id() != layout_id
            || map.has_undeclared()
            || layout.store_kind(slot) != AttrStoreKind::PlainArray
        {
            return None;
        }
        let key = layout.key_at(slot);
        match map.slot(slot)?.view() {
            ValueView::Array(gc, ArrayKind::Array)
                if gc.value_type.is_none()
                    && gc.declared_type.is_none()
                    && gc.default.is_none()
                    && gc.shape.is_none() =>
            {
                Some((key, (*gc).clone()))
            }
            _ => None,
        }
    }
}
