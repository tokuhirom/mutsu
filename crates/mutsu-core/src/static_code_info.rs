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

use std::sync::Arc;

use crate::symbol::Symbol;

/// One code's static descriptor.
#[derive(Debug)]
pub struct StaticCodeInfo {
    /// Unique to this code: minted per compile session, and kept by the
    /// precompilation codec.
    pub id: u64,
    /// `nqp::getcodename` of the code: the routine's name, `""` for a block,
    /// `<unit>` for a unit's mainline.
    pub name: Symbol,
    /// The descriptor of the code this one was declared in; `None` above a
    /// unit's mainline.
    pub outer: Option<Arc<StaticCodeInfo>>,
    /// What the inline blocks of `outer` around this code declare (`$y` for
    /// `f` in `{ my $y; sub f { } }`), sorted. The rest of what `outer`'s
    /// blocks declare (`BindingFlags::block_scoped`) this code does not see.
    pub outer_block_names: Box<[Symbol]>,
}

/// One link of [`StaticCodeInfo::chain`]: the id, the name and the
/// `outer_block_names`.
pub type StaticCodeLink = (u64, Symbol, Vec<Symbol>);

/// A fresh identity, minted like every other compile-unique value
/// (`compile_session::mint`): unique within the process, and the same for the
/// same code when a cacheable module compile runs under its content-addressed
/// session, so a cached chunk verifies against a fresh compile of it.
// Cost: O(1).
fn mint_id() -> u64 {
    crate::compile_session::mint()
}

impl StaticCodeInfo {
    /// A unit's mainline: `<unit>`, with no outer.
    // Cost: O(1).
    pub fn unit() -> Arc<Self> {
        Arc::new(Self {
            id: mint_id(),
            name: crate::sym!("<unit>"),
            outer: None,
            outer_block_names: Box::default(),
        })
    }

    /// The descriptor of a code named `name` declared inside `outer`, within
    /// inline blocks that declare `outer_block_names`.
    // Cost: O(1).
    pub fn nested(
        outer: Option<&Arc<Self>>,
        name: Symbol,
        outer_block_names: Vec<Symbol>,
    ) -> Arc<Self> {
        Arc::new(Self {
            id: mint_id(),
            name,
            outer: outer.cloned(),
            outer_block_names: outer_block_names.into(),
        })
    }

    /// The chain from this descriptor outwards, one
    /// [`StaticCodeLink`] each, innermost first: the precompilation codec's
    /// form.
    // Cost: O(d + n), d = the chain's length, n = the block names in it.
    pub fn chain(self: &Arc<Self>) -> Vec<StaticCodeLink> {
        let mut out = Vec::new();
        let mut cur = Some(self);
        while let Some(info) = cur {
            out.push((info.id, info.name, info.outer_block_names.to_vec()));
            cur = info.outer.as_ref();
        }
        out
    }

    /// Rebuild a descriptor from [`Self::chain`]'s form; `None` for an empty
    /// chain.
    // Cost: O(d + n), d = the chain's length, n = the block names in it.
    pub fn from_chain(chain: &[StaticCodeLink]) -> Option<Arc<Self>> {
        chain.iter().rev().fold(None, |outer, (id, name, blocks)| {
            Some(Arc::new(Self {
                id: *id,
                name: *name,
                outer,
                outer_block_names: blocks.clone().into(),
            }))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chain_round_trips_names_and_ids() {
        let unit = StaticCodeInfo::unit();
        let outer = StaticCodeInfo::nested(Some(&unit), crate::sym!("outer"), Vec::new());
        let blocks = vec![crate::sym!("y")];
        let inner = StaticCodeInfo::nested(Some(&outer), crate::sym!("inner"), blocks.clone());
        let back = StaticCodeInfo::from_chain(&inner.chain()).expect("non-empty");
        assert_eq!(back.id, inner.id);
        assert_eq!(back.name, inner.name);
        assert_eq!(back.outer_block_names.to_vec(), blocks);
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
