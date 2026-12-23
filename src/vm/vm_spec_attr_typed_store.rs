//! A specialized body's store of a plain object into a scalar attribute
//! declared with a class type (`has HeapNode $.root; $!root = $node`), which
//! the per-layout store kind cannot settle by itself
//! ([`crate::value::AttrStoreKind::Nominal`]) (ADR-22739).

use super::*;

impl Interpreter {
    /// Store `value` into the receiver's attribute behind local slot `idx`
    /// of `body` (the cached `(layout_id, slot)`), when the declaration is a
    /// nominal type with no smiley or `where` (not a `subset`) and `value` is
    /// a plain object that matches it, as the frame's typed store would
    /// accept it unchanged.
    /// Hands `value` back otherwise, with nothing written.
    // Cost: O(1) memoized constraint lookup plus one type match.
    pub(super) fn spec_store_typed_object(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        idx: u32,
        (layout_id, slot): (u32, usize),
        value: Value,
    ) -> Result<(), Value> {
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return Err(value);
        };
        let declined = attributes.as_map().layout().is_some_and(|l| {
            l.id() == layout_id && l.store_kind(slot) == crate::value::AttrStoreKind::Nominal
        });
        if !declined || !value.is_inert_instance_store_payload() {
            return Err(value);
        }
        let (Some(name), Some(name_sym)) =
            (body.locals.get(idx as usize), body.local_sym(idx as usize))
        else {
            return Err(value);
        };
        let Some(tc) = self.self_attr_type_constraint_of(receiver, name, name_sym) else {
            return Err(value);
        };
        if self.types.registry().subsets.contains_key(tc.as_str())
            || !self.declared_type_matches(&tc, &value)
        {
            return Err(value);
        }
        let key = attributes.store_slot_through(layout_id, slot, value)?;
        self.types.record_build_attr_write(&attributes, key);
        Ok(())
    }
}
