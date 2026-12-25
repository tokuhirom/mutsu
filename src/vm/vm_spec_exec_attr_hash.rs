//! `%!h = e` from a compiled body (ADR-22739): the whole assignment of a
//! Hash to the receiver's `%` attribute, as ML::TriesWithFrequencies'
//! `setChildren` makes it.
//!
//! The frame's `SetGlobal` store (`vm_exec_dispatch`) copies the source
//! (`coerce_hash_var_value`), checks and tags the element type of the
//! attribute's declared constraint (`apply_attr_container_element_type_with`),
//! keeps a class default (`keep_attr_container_default`) and refills the
//! attribute's own node (`container_rebuild_in_place`), so every holder of
//! that node sees the new contents. Here the same refill is made for the
//! shape that needs none of the frame's other arms: an un-itemized Hash of
//! plain, non-Nil values with no key type, declared type or default, into
//! an attribute whose node is a Hash of the same kind, of a class that
//! declares no default for it, on an object with no detach mark. A value
//! that fails the type check leaves the op to the frame, which raises the
//! error.

use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::multi_mutator_threads_live;

/// Constant `name_idx` of `body`, when it names a private `%` attribute
/// (`%!x`): a by-name store with no local slot.
// Cost: O(n), n = the name's length.
pub(super) fn attr_hash_name(body: &CompiledCode, name_idx: u32) -> Option<u32> {
    let name = crate::vm::vm_value_helpers::const_str(body, name_idx);
    let rest = name.strip_prefix("%!")?;
    if !rest.starts_with(|c: char| c.is_alphabetic() || c == '_')
        || body.locals.iter().any(|l| l == name)
        || crate::runtime::atomic_names::atomic_name_possible(name)
    {
        return None;
    }
    Some(name_idx)
}

/// Whether a Hash carries none of the metadata the frame's coercion acts
/// on beyond its element type.
// Cost: O(1).
fn plain_hash_meta(h: &crate::value::HashData) -> bool {
    h.key_type.is_none()
        && h.declared_type.is_none()
        && h.default.is_none()
        && h.original_keys.is_none()
        && !h.has_typed_keys()
}

impl Interpreter {
    /// Run `AttrHashAssign(k)`: refill the receiver's `%` attribute that
    /// constant `k` of the body names with the top value's entries, then pop it. `None`, with
    /// nothing changed, when a check fails. An effect: buffered stores are
    /// committed first.
    // Cost: O(e + d), e = the source's entries (the type check and the
    // copy), d = the receiver class's MRO depth (the default probe).
    pub(super) fn spec_attr_hash_assign(
        &mut self,
        run: &SpecRun<'_>,
        k: u32,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<()> {
        if self.attr_container_may_be_shared() || !self.topic_state.quanthash_bind_params.is_empty()
        {
            return None;
        }
        let body = run.body;
        let name = crate::vm::vm_value_helpers::const_str(body, k);
        let name_sym = body.const_sym(k);
        let class = run.receiver.plain_instance_class()?;
        // The attribute's cell through the store's cache word, which the
        // frame's own runs of this store fill (`prefetch_global_attr_site`).
        let (layout_id, slot) = body
            .attr_sites
            .cached(body.attr_site_words(), body.global_attr_site(k))?;
        let current = match run.receiver.view() {
            ValueView::Instance { attributes, .. } => {
                let map = attributes.as_map();
                if map.any_detach_on_store()
                    || map.has_undeclared()
                    || map.layout()?.id() != layout_id
                {
                    return None;
                }
                map.slot_vivify(slot).map(Value::deref_container)?
            }
            _ => return None,
        };
        // The declared constraint's value side; an object hash's key side
        // has its own keying, left to the frame.
        let value_type = match self.self_attr_type_constraint_of(run.receiver, name, name_sym) {
            None => None,
            Some(tc) => match crate::runtime::types::split_object_hash_constraint(&tc) {
                (_, Some(_)) => return None,
                ("Mu" | "Any", None) => None,
                // The elements are converted.
                (vt, None) if crate::runtime::types::is_coercion_constraint(vt) => return None,
                (vt, None) => Some(vt.to_string()),
            },
        };
        let (bare, _) = crate::value::attr_twigil_base(name)?;
        for cn in self.types.class_mro(class.as_str()).iter() {
            if self
                .types
                .class_attribute_default(cn.as_str(), bare)
                .is_some()
            {
                return None;
            }
        }
        let ValueView::Hash(old) = current.view() else {
            return None;
        };
        let old_plain = {
            let _guard = LaneGuard::node(crate::gc::Gc::as_ptr(&old) as usize)?;
            plain_hash_meta(&old)
        };
        if !old_plain {
            return None;
        }
        let src = stack.peek(0)?;
        if src.hash_is_itemized() {
            return None;
        }
        let ValueView::Hash(h) = src.view() else {
            return None;
        };
        if crate::gc::Gc::ptr_eq(&old, &h) {
            return None;
        }
        // Once threads exist, a copy made under the source's stripe.
        let h = if multi_mutator_threads_live() {
            let _guard = LaneGuard::node(crate::gc::Gc::as_ptr(&h) as usize)?;
            crate::gc::Gc::new((**h).clone())
        } else {
            h.clone()
        };
        if !plain_hash_meta(&h) {
            return None;
        }
        // The frame's copy snapshots a `:=`-bound cell (`resolve_hash_for_iteration`),
        // so the checks below look at the loaded value.
        let load = |v: &Value| match v.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            _ => v.clone(),
        };
        let mut has_cells = false;
        for v in h.values() {
            has_cells |= v.is_container_ref();
            let v = load(v);
            if v.is_nil() || v.is_container_ref() {
                return None;
            }
            if !(v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) {
                return None;
            }
        }
        if let Some(vt) = value_type.as_deref() {
            let mut memo = crate::runtime::elem_type_memo::ElemTypeMemo::default();
            for v in h.values() {
                if !self
                    .attr_elem_type_matches(Some(class), bare, vt, &load(v), &mut memo)
                    .ok()?
                {
                    return None;
                }
            }
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let mut data = (*h).clone();
        data.value_type = value_type;
        if has_cells {
            let bare = data.bare_values;
            for v in data.map.values_mut() {
                if let ValueView::ContainerRef(cell) = v.view() {
                    let loaded = cell.load();
                    *v = if bare {
                        loaded
                    } else {
                        loaded.itemize_for_hash_element()
                    };
                }
            }
        }
        let fresh = Value::hash(data);
        let ValueView::Hash(fresh_gc) = fresh.view() else {
            return None;
        };
        // The refill lands in `old`, the node the attribute already holds.
        drop(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
            &old, &fresh_gc,
        ));
        stack.pop()?;
        Some(())
    }
}
