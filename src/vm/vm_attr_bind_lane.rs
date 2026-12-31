//! The `$!x := <source>` lane: a private scalar attribute of the running
//! method's `self` bound to a value or to the container of an element.
//!
//! The general store (`exec_set_local_op_store`) binds an attribute as it does
//! a lexical: it looks through every name visible to the frame for an alias of
//! `!x`, records an alias of `!x` to the source by name, turns the source into
//! a cell, mirrors the binding under two names in the env, and then seats it in
//! the object. Only the last step says anything about an attribute, whose
//! reads and stores go to the object (#15688: AttrX::Mooish binds two
//! attributes of every object it makes).
//!
//! The lane answers the sources whose binding needs nothing of the source's
//! variable:
//! - a read-only parameter (`method m($v) { $!x := $v }`) and an unnamed value
//!   (`$!x := 5`): the attribute has no container and refuses assignment, in
//!   this method by the mark of the name, elsewhere by the read-only cell and
//!   the object's [`BoundAttr`] marker;
//! - an element (`$!x := %a<k>`): the attribute shares the element's cell.
//!
//! A writable variable, a list-like value, a `Proxy` and a declaration that
//! only the general store can check take the general path.
//!
//! [`BoundAttr`]: crate::meta_ns::MetaNs::BoundAttr

use super::*;
use crate::ast::ReadonlyKind;
use crate::value::AttrStoreKind;

/// What the attribute gets.
enum Bound {
    /// A value without a container.
    Value(Value, ReadonlyKind),
    /// The cell of an element.
    Cell(Value),
}

impl Interpreter {
    /// What a bind to the operand on the stack top gives an attribute, for the
    /// sources the lane answers.
    // Cost: O(1).
    fn attr_bind_operand(&self) -> Option<Bound> {
        let top = self.stack.last()?;
        let ValueView::VarRef { name, value, .. } = top.view() else {
            let kind = Self::rebound_value_kind(top)?;
            return Some(Bound::Value(top.clone(), kind));
        };
        if name.as_str().starts_with("__mutsu_bind_index_ref_") {
            let ValueView::ContainerRef(cell) = value.view() else {
                return None;
            };
            let held = cell.load();
            let plain = !value.container_ref_is_itemized()
                && !cell.is_readonly()
                && !held.is_container_ref()
                && !held.is_proxy_value()
                && !held.is_hash_entry_ref_value();
            return plain.then(|| Bound::Cell(Value::clone(value)));
        }
        let is_plain_name = name.as_str().starts_with(|c: char| c.is_alphabetic());
        if !is_plain_name || !self.name_is_readonly_binding_for(name.as_str(), Some(name)) {
            return None;
        }
        let kind = self.lexicals.readonly_kind_sym(name)?;
        Some(Bound::Value(Value::clone(value), kind))
    }

    /// Whether the attribute behind local slot `idx`, declared as `kind`, may
    /// be bound to `bound` without the general store's checks.
    // Cost: O(1); as `attr_store_admits` for a typed attribute.
    fn attr_bind_admits(
        &mut self,
        code: &CompiledCode,
        self_val: &Value,
        idx: u32,
        at: (u32, usize),
        kind: AttrStoreKind,
        bound: &Bound,
    ) -> bool {
        let value = match bound {
            Bound::Cell(_) => return matches!(kind, AttrStoreKind::Untyped),
            Bound::Value(value, _) => value,
        };
        // A list binds as itself, which a cell would make an item; `Nil` and a
        // thunk have rules of their own.
        if value.is_nil()
            || value.is_lazy_thunk_value()
            || !crate::vm::vm_value_binding::binding_cell_keeps_value_semantics(value)
            || self.instance_decomposes_on_array_assign(value)
        {
            return false;
        }
        match kind {
            AttrStoreKind::Untyped => true,
            AttrStoreKind::CoreInt
            | AttrStoreKind::CoreStr
            | AttrStoreKind::CoreNum
            | AttrStoreKind::CoreBool
                if kind.accepts(value) =>
            {
                self.types.subsets_keep_core_names()
            }
            _ => self.attr_store_admits(code, self_val, idx, at, value),
        }
    }

    /// Try the lane for the `SetLocal` of slot `idx`; `true` when the attribute
    /// was bound (the operand is popped), `false` with nothing touched.
    // Cost: O(1): a handful of flag and tag probes, one site-cache load, one
    // attribute write and the type check of a typed attribute.
    pub(super) fn exec_set_local_attr_bind_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let slot_idx = idx as usize;
        let Some((bare, true, '$')) = code.local_attr_key(slot_idx) else {
            return false;
        };
        if !self.mark_ctx.only_scalar_rebind_marks()
            || self.array_share_source_pending()
            || !self.local_bind_pairs.is_empty()
            || !self.rw_param_rebinds.is_empty()
            || self.types.method_class_top_is_role()
        {
            return false;
        }
        let Some(sym) = code.locals_sym.get(slot_idx).copied() else {
            return false;
        };
        let Some(desc) = code.binding_descs.get(slot_idx) else {
            return false;
        };
        if !self.set_local_scalar_metadata_lanes_clear(code, slot_idx, desc) {
            return false;
        }
        let Some(at) = code.attr_sites.cached(code.attr_site_words(), slot_idx) else {
            return false;
        };
        let Some(bound) = self.attr_bind_operand() else {
            return false;
        };
        let Some(self_val) = self.attr_access_self(code) else {
            return false;
        };
        let Some(attributes) = Self::self_instance_attrs(&self_val) else {
            return false;
        };
        let Some(kind) = attributes.slot_store_kind(at.0, at.1) else {
            return false;
        };
        // The slot mirrors a container only when the attribute holds that very
        // one: the bind replaces it in both.
        let mirror = &self.locals[slot_idx];
        if !mirror.is_plain_scalar_store_slot()
            && !(mirror.is_container_ref()
                && attributes
                    .as_map()
                    .slot(at.1)
                    .is_some_and(|held| held.same_binding(mirror)))
        {
            return false;
        }
        if !self.attr_bind_admits(code, &self_val, idx, at, kind, &bound) {
            return false;
        }
        let marker = crate::meta_ns::MetaNs::BoundAttr.key(bare);
        let (seated, local, readonly) = match bound {
            Bound::Value(value, kind) => {
                crate::vm::vm_rw_attr_container::note_attr_bound_to_value();
                let cell = crate::value::ContainerCell::new_readonly_binding(value.clone(), kind);
                let cell = Value::container_ref(crate::gc::Gc::new(cell));
                (cell, value, Some(kind))
            }
            Bound::Cell(cell) => {
                crate::vm::vm_attr_bound_cell::note_attr_bound_to_container();
                (cell.clone(), cell, None)
            }
        };
        let Some((key, replaced)) =
            attributes.bind_slot(at.0, at.1, seated.clone(), marker, readonly.is_some())
        else {
            return false;
        };
        // -- committed --
        self.cstruct_store_through(&attributes, key, &seated);
        self.types.record_build_attr_write(&attributes, key);
        self.mark_ctx.consume_for_store();
        self.stack.pop();
        match readonly {
            Some(kind) => self.lexicals.mark_readonly_sym_with(sym, kind),
            None if !self.lexicals.no_readonly_vars() => self.lexicals.unmark_readonly_sym(sym),
            None => {}
        }
        self.locals[slot_idx] = local;
        drop(replaced);
        true
    }
}
