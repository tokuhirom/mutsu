//! The one check every whole assignment to an `@`/`%` attribute makes before
//! refilling the attribute's container in place (#19617).
//!
//! A whole assignment (`@!a = ...`, `$obj.a = ...` through an `@`/`%`
//! accessor) normally keeps the attribute's container and replaces its
//! contents, which is rakudo's `Array.STORE`/`Hash.STORE`, so every holder of
//! the container sees the store. After a twiddled `clone` the slot shares its
//! container with the other object. rakudo gives the assigned object a buffer
//! of its own there (see `crate::value::attr_detach`), so the store must put a
//! fresh container into the slot instead. Each such store site asks
//! [`Interpreter::attr_store_detaches`] (or a sibling below) first, and skips
//! the in-place refill when it answers true.

use super::*;

impl Interpreter {
    /// Whether the next whole assignment to `bare` on the instance `target`
    /// must store a fresh container: the slot still shares its container
    /// after a twiddled `clone`. Answering true clears the mark, so the fresh
    /// container is the slot's own from then on.
    // Cost: O(1) (one keyed slot probe under the read lock); O(m) through
    // mixin layers, m = layers.
    pub(crate) fn attr_store_detaches(target: &Value, bare: &str) -> bool {
        match target.deref_container().view() {
            ValueView::Instance { attributes, .. } => {
                attributes.peek(|map| map.take_detach_on_store(bare))
            }
            ValueView::Mixin(inner, _) => Self::attr_store_detaches(&inner, bare),
            _ => false,
        }
    }

    /// [`Self::attr_store_detaches`] for `self`'s attribute named by its
    /// twigil spelling (`@!a`, `%.h`), as a by-name store reaches it.
    // Cost: as `with_self_attr`, O(m), m = mixin layers of `self`.
    pub(crate) fn self_attr_store_detaches(&self, name: &str) -> bool {
        let Some((bare, is_private)) = Self::attr_twigil_base(name) else {
            return false;
        };
        let Some(self_val) = self.get_env_self() else {
            return false;
        };
        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
        self.with_self_attr(
            &self_val,
            None,
            crate::symbol::Symbol::intern(bare),
            is_private,
            sigil,
            |_, map, key| map.take_detach_on_store(key),
        )
        .unwrap_or(false)
    }

    /// [`Self::attr_store_detaches`] for the private aggregate attribute a
    /// method frame's local slot `idx` stands for.
    // Cost: as `with_self_attr`, O(m), m = mixin layers of `self`.
    pub(super) fn self_attr_slot_store_detaches(&self, code: &CompiledCode, idx: usize) -> bool {
        let Some((bare, is_private, sigil)) = code.local_attr_key(idx) else {
            return false;
        };
        let Some(self_val) = self.attr_access_self(code) else {
            return false;
        };
        self.with_self_attr(
            &self_val,
            Some((code, idx)),
            bare,
            is_private,
            sigil,
            |_, map, key| map.take_detach_on_store(key),
        )
        .unwrap_or(false)
    }
}
