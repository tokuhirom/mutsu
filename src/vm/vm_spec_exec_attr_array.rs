//! `@!a = e` from a compiled body (ADR-22739): a whole-container assignment
//! to an untyped `@` attribute of the receiver, or one with a nominal element
//! type every new element is exactly of, as the `copy` methods of
//! Math::NIntegrate make one per attribute.
//!
//! The store is the frame's own lane's (`vm_attr_array_store_lane`), which
//! refills the Array the attribute already holds, so every holder of that
//! Array sees the new contents. A traited or shared attribute, an element of
//! another type, a role method, an itemized or lazy right-hand side and a
//! `Nil` element are the frame's.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

/// Constant `name_idx` of `body`, when it names a private `@` attribute
/// (`@!x`).
// Cost: O(n), n = the name's length.
pub(super) fn attr_array_name(body: &CompiledCode, name_idx: u32) -> Option<u32> {
    let name = crate::vm::vm_value_helpers::const_str(body, name_idx);
    let rest = name.strip_prefix("@!")?;
    (rest.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !crate::runtime::atomic_names::atomic_name_possible(name))
    .then_some(name_idx)
}

impl Interpreter {
    /// Run `AttrArrayAssign(k)`: refill the receiver's `@` attribute that
    /// constant `k` of the body names with the elements of the top value,
    /// then pop it. `None`, with the value back in place, when the frame has
    /// to decide. An effect: buffered stores are committed first, and an
    /// error is the right-hand side's own (reifying its Seq).
    // Cost: O(n), n = elements of the right-hand side.
    pub(super) fn spec_attr_array_assign(
        &mut self,
        run: &SpecRun<'_>,
        k: u32,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        if self.attr_container_may_be_shared() || !self.mark_ctx.store_flags_clear() {
            return None;
        }
        let body = run.body;
        // The attribute's slot through the store's cache word, which the
        // frame's own runs of this store fill.
        let (layout_id, slot) = body
            .attr_sites
            .cached(body.attr_site_words(), body.global_attr_site(k))?;
        let attributes = Self::self_instance_attrs(run.receiver)?;
        if !super::vm_attr_array_store_lane::plain_array_attr_ready(&attributes, layout_id, slot) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let rhs = stack.pop()?;
        self.stack.push(rhs);
        match self.refill_plain_array_attr(&attributes, layout_id, slot) {
            Ok(Some(_)) => Some(Step::Next),
            Ok(None) => {
                let rhs = self.stack.pop()?;
                stack.push(rhs)?;
                None
            }
            Err(e) => {
                self.stack.pop();
                Some(Step::Err(e))
            }
        }
    }
}
