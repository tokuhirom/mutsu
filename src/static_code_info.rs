//! A compiled chunk's static (compile-time) outer, as a descriptor chain
//! (ADR-21159).
//!
//! Every `CompiledCode` carries the descriptor of the code it is: its name and
//! an identity, linked to the descriptor of the code it was declared in.
//! `nqp::p6staticouter` walks that link, and `nqp::forceouterctx` compares
//! identities through it. The links point only from child to parent, so a
//! descriptor never keeps a child alive and there is no cycle; a chunk clone
//! shares its descriptor, so the identity survives `Arc::make_mut` and the
//! compiler's post-passes.

use std::hash::{BuildHasher, Hasher};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, OnceLock};

use crate::symbol::Symbol;

/// One code's static descriptor.
#[derive(Debug)]
pub(crate) struct StaticCodeInfo {
    /// Unique to this code across processes: a precompiled chunk keeps the id
    /// it was compiled with, so it is drawn from a per-process random base,
    /// not a counter every process restarts at the same value.
    pub(crate) id: u64,
    /// `nqp::getcodename` of the code: the routine's name, `""` for a block,
    /// `<unit>` for a unit's mainline.
    pub(crate) name: Symbol,
    /// The descriptor of the code this one was declared in; `None` above a
    /// unit's mainline.
    pub(crate) outer: Option<Arc<StaticCodeInfo>>,
}

/// A fresh identity: a per-process random base (std's `RandomState` is seeded
/// from the OS) mixed with a counter.
// Cost: O(1).
fn mint_id() -> u64 {
    static BASE: OnceLock<std::collections::hash_map::RandomState> = OnceLock::new();
    static NEXT: AtomicU64 = AtomicU64::new(0);
    let mut hasher = BASE
        .get_or_init(std::collections::hash_map::RandomState::new)
        .build_hasher();
    hasher.write_u64(NEXT.fetch_add(1, Ordering::Relaxed));
    hasher.finish()
}

impl StaticCodeInfo {
    /// A unit's mainline: `<unit>`, with no outer.
    // Cost: O(1).
    pub(crate) fn unit() -> Arc<Self> {
        Arc::new(Self {
            id: mint_id(),
            name: crate::sym!("<unit>"),
            outer: None,
        })
    }

    /// The descriptor of a code named `name` declared inside `outer`.
    // Cost: O(1).
    pub(crate) fn nested(outer: Option<&Arc<Self>>, name: Symbol) -> Arc<Self> {
        Arc::new(Self {
            id: mint_id(),
            name,
            outer: outer.cloned(),
        })
    }

    /// The chain from this descriptor outwards, `(id, name)` per link,
    /// innermost first: the precompilation codec's form.
    // Cost: O(d), d = the chain's length.
    pub(crate) fn chain(self: &Arc<Self>) -> Vec<(u64, Symbol)> {
        let mut out = Vec::new();
        let mut cur = Some(self);
        while let Some(info) = cur {
            out.push((info.id, info.name));
            cur = info.outer.as_ref();
        }
        out
    }

    /// Rebuild a descriptor from [`Self::chain`]'s form; `None` for an empty
    /// chain.
    // Cost: O(d), d = the chain's length.
    pub(crate) fn from_chain(chain: &[(u64, Symbol)]) -> Option<Arc<Self>> {
        chain.iter().rev().fold(None, |outer, &(id, name)| {
            Some(Arc::new(Self { id, name, outer }))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chain_round_trips_names_and_ids() {
        let unit = StaticCodeInfo::unit();
        let outer = StaticCodeInfo::nested(Some(&unit), Symbol::intern("outer"));
        let inner = StaticCodeInfo::nested(Some(&outer), Symbol::intern("inner"));
        let back = StaticCodeInfo::from_chain(&inner.chain()).expect("non-empty");
        assert_eq!(back.id, inner.id);
        assert_eq!(back.name, inner.name);
        let o = back.outer.as_ref().expect("outer");
        assert_eq!((o.id, o.name), (outer.id, outer.name));
        let u = o.outer.as_ref().expect("unit");
        assert_eq!((u.id, u.name.as_str()), (unit.id, "<unit>"));
        assert!(u.outer.is_none());
        assert!(StaticCodeInfo::from_chain(&[]).is_none());
    }

    #[test]
    fn ids_are_distinct() {
        let a = StaticCodeInfo::unit();
        let b = StaticCodeInfo::unit();
        assert_ne!(a.id, b.id);
    }
}
