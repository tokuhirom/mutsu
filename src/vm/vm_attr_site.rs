//! ADR-0121 D3: the per-site inline cache of a `$!x` / `$.x` access in a
//! method body.
//!
//! The general resolution (`with_self_attr` in `vm_var_assign_computed_attr`)
//! finds the running method's owner, decides whether it is a role, picks the
//! storage key among the owner-qualified, bare and sigil-prefixed candidates,
//! and probes the attribute map for each. For an instance laid out by a
//! [`crate::value::ClassLayout`] the outcome is a fixed slot of that layout,
//! so the site remembers `(layout id, slot)` and the next access on an
//! instance of the same layout reads or writes the slot directly.
//!
//! The cache is only ever an answer the general resolution would give:
//!
//! - it is filled only from that resolution, and only when the choice of key
//!   cannot vary for other accesses on the same layout
//!   ([`crate::value::ClassLayout::site_cacheable_slot`]);
//! - a hit requires the same layout, no undeclared attribute in the instance
//!   (one could outrank the slot's key), a present slot, and a non-role owner
//!   (a role method on a mixin resolves against the role's own cell first).
//!
//! Anything else falls back to the general resolution, which refills the
//! cache.

use super::*;

impl Interpreter {
    /// The value of the attribute accessed at local slot `idx` of `code`, read
    /// through the site's cache, or `None` on a miss.
    // Cost: O(m), m = mixin layers of `self_val` (bounded by 8); O(1) for a
    // plain instance: one atomic load and one slot read under the read guard.
    pub(super) fn read_attr_site_cached(
        &self,
        code: &CompiledCode,
        idx: usize,
        self_val: &Value,
    ) -> Option<Value> {
        let (layout_id, slot) = code.attr_sites.cached(code.attr_site_words(), idx)?;
        if self.types.method_class_top_is_role() {
            return None;
        }
        let attributes = Self::self_instance_attrs(self_val)?;
        let map = attributes.as_map();
        if map.layout()?.id() != layout_id || map.has_undeclared() {
            return None;
        }
        map.slot_vivify(slot).map(Value::deref_container)
    }

    /// Store `val` into the attribute accessed at local slot `idx` of `code`
    /// through the site's cache. Hands `val` back on a miss.
    // Cost: O(m), m = mixin layers of `self_val` (bounded by 8); O(1) for a
    // plain instance: one atomic load and one slot store under the write lock.
    pub(super) fn write_attr_site_cached(
        &self,
        code: &CompiledCode,
        idx: usize,
        self_val: &Value,
        val: Value,
    ) -> Result<(), Value> {
        let Some((layout_id, slot)) = code.attr_sites.cached(code.attr_site_words(), idx) else {
            return Err(val);
        };
        if self.types.method_class_top_is_role() {
            return Err(val);
        }
        let Some(attributes) = Self::self_instance_attrs(self_val) else {
            return Err(val);
        };
        let key = attributes.store_slot_through(layout_id, slot, val)?;
        self.types.record_build_attr_write(&attributes, key);
        Ok(())
    }
}

/// Remember, for the access at local slot `idx` of `code`, that the general
/// resolution picked storage key `key` in `map` -- when `map` is laid out
/// and that choice is one the cache may replay.
// Cost: O(1).
pub(super) fn fill_attr_site(
    code: &CompiledCode,
    idx: usize,
    map: &crate::value::AttrMap,
    key: crate::symbol::Symbol,
    bare: crate::symbol::Symbol,
    is_private: bool,
) {
    if map.has_undeclared() {
        return;
    }
    let Some(layout) = map.layout() else {
        return;
    };
    if let Some(slot) = layout.site_cacheable_slot(key, bare, is_private) {
        code.attr_sites
            .fill(code.attr_site_words(), idx, layout.id(), slot);
    }
}

/// Fill the site of local slot `idx` of `body`, a scalar attribute of the
/// method `def` of `owner` (compiled as `cc`), from the receiver's attributes
/// `map`: for a body whose own frame, which fills its sites as it reads, has
/// not run on this layout. `None`: `idx` is no such attribute of `map`.
// Cost: O(1).
pub(super) fn warm_attr_site(
    (def, cc, owner): (
        &crate::runtime::MethodDef,
        &CompiledCode,
        crate::symbol::Symbol,
    ),
    body: &CompiledCode,
    idx: usize,
    map: &crate::value::AttrMap,
) -> Option<()> {
    use crate::vm::vm_method_frame_plan::LocalInit;
    let (bare, is_private, _) = body.local_attr_key(idx)?;
    let plan = def.frame_plan(owner, cc);
    let keys = match plan.locals.get(idx)? {
        LocalInit::AttrPrivate { qualified, bare } => [*qualified, *bare],
        // An aggregate stored under another key (its sigil's, or its
        // owner's) shares its bare name, which `fill_attr_site` refuses.
        LocalInit::AttrPublic { bare } | LocalInit::AttrAggregate { bare, .. } => [*bare, *bare],
        _ => return None,
    };
    let key = keys.into_iter().find(|k| map.get(*k).is_some())?;
    fill_attr_site(body, idx, map, key, bare, is_private);
    Some(())
}

/// Fill the attribute sites `kernel` reads of `body`, `plan`'s kernel
/// body, that hold another layout than `receiver`'s or none. Whether any
/// was filled.
// Cost: O(n), n = kernel ops.
pub(super) fn warm_kernel_sites(
    plan: &super::vm_method_call_plan::MethodCallPlan,
    kernel: &super::vm_method_kernel::MethodKernel,
    body: &CompiledCode,
    receiver: &Value,
) -> bool {
    let ValueView::Instance { attributes, .. } = receiver.view() else {
        return false;
    };
    let map = attributes.as_map();
    let (Some(layout), Some(cc)) = (map.layout().map(|l| l.id()), &plan.def.compiled_code) else {
        return false;
    };
    let held = |idx| {
        body.attr_sites
            .cached(body.attr_site_words(), idx)
            .is_some_and(|(id, _)| id == layout)
    };
    let mut filled = false;
    for op in kernel.ops.iter() {
        if let super::vm_method_kernel::KOp::Attr(idx)
        | super::vm_method_kernel::KOp::AttrAccessor(idx, ..) = *op
            && !held(idx as usize)
        {
            let method = (&*plan.def, &**cc, plan.owner);
            warm_attr_site(method, body, idx as usize, &map);
            filled |= held(idx as usize);
        }
    }
    filled
}
