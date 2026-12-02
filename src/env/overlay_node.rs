//! Finding the caller-chain tier whose own overlay binds a key, for a lookup
//! that wants to come back to that tier without walking to it again (the
//! static link of a routine-nested sub's frame, `vm/vm_lexsub_link.rs`).

use super::Env;
use crate::symbol::Symbol;
use std::sync::Arc;

impl Env {
    /// The tier of this env's caller chain whose own overlay binds `key`: the
    /// plain part of [`Env::get_sym`]'s walk, from the parent down. `None`
    /// when the walk would stop first, at a tombstone for `key`, or reach the
    /// chain's tail without an overlay holding it.
    ///
    /// The frame rules the walk applies at the lookup's own frame root (a
    /// static capture, a closure's outer) are not asked: a caller compares
    /// what it reads here with [`Env::get_sym`] in debug builds.
    // Cost: O(d), d = tiers walked.
    pub(crate) fn caller_tier_holding(&self, key: Symbol) -> Option<&Arc<Env>> {
        let mut cur = self.parent.as_ref()?;
        loop {
            if cur.inner.get(&key).is_some() {
                return Some(cur);
            }
            if cur.is_tombstoned(key) {
                return None;
            }
            cur = cur.parent.as_ref()?;
        }
    }
}
