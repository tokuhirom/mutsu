//! The candidates behind a method, settled once per class (#23784).
//!
//! A `callsame` or a relative builds its call's deferral frame
//! (`materialize_pending_method_dispatch`): the ordered expansion, a match of
//! each candidate, and a dozen questions about native bases behind the
//! user's methods. For an ordinary override chain, `only` methods all the
//! way up on an instance of a user class, none of the answers reads the call:
//! an `only` candidate joins the chain whatever the arguments are. Such a
//! chain is remembered per class, method and winner, and later frames copy it.
//!
//! A chain is remembered only from a frame that was built in full and turned
//! out to be of that kind ([`Interpreter::note_settled_chain`]); debug builds
//! keep building every frame and compare.
use super::method_dispatch_lazy::{MethodDispatchWinner, invocant_carries_native_storage};
use super::*;
use crate::symbol::Symbol;

/// The receiver's class, the method, and the winner's owner and fingerprint.
pub(crate) type DeferralChainKey = (Symbol, Symbol, Symbol, u64);

/// A remembered chain, shared with the frames copied from it.
pub(crate) type DeferralChain = std::sync::Arc<[DeferralEntry]>;

/// The key of a call whose chain may be remembered: a resolved winner on an
/// instance of the very class the call was dispatched for. What a frame build
/// asks about the instance itself keeps a call out: a backing container, and
/// the number a `Numeric` / `Int` override may have behind it.
// Cost: O(1).
pub(super) fn deferral_chain_key(
    class: Symbol,
    method: Symbol,
    invocant: &Value,
    winner: Option<&MethodDispatchWinner>,
) -> Option<DeferralChainKey> {
    let winner = winner?;
    (invocant.as_instance()?.class_name == class
        && !matches!(method.as_str(), "Numeric" | "Int")
        && !invocant_carries_native_storage(invocant))
    .then_some((class, method, winner.owner, winner.fingerprint))
}

impl Interpreter {
    /// The remembered chain of `key`, while the registry it was read from
    /// stands.
    // Cost: O(1); the first call after a registry write drops the memo.
    pub(super) fn settled_chain(&mut self, key: &DeferralChainKey) -> Option<DeferralChain> {
        self.refresh_method_caches_for_generation();
        let stamp = self.types.registry().type_stamp();
        if self.caches.deferral_chains_stamp != stamp {
            self.caches.deferral_chains.clear();
            self.caches.deferral_chains_stamp = stamp;
            return None;
        }
        self.caches.deferral_chains.get(key).cloned()
    }

    /// Remember the chain of `frame`, just built in full for `key`, when no
    /// argument had a say in it: every method of the expansion is an `only`
    /// one of a class of its own, and nothing but those methods is behind the
    /// winner.
    // Cost: O(c^2), c = candidates of the expansion, once per key.
    pub(super) fn note_settled_chain(
        &mut self,
        key: DeferralChainKey,
        frame: &MethodDispatchFrame,
    ) {
        let expansion = self.deferral_expansion_shared(key.0.as_str(), key.1.as_str());
        let only_methods = expansion.iter().enumerate().all(|(at, (owner, def))| {
            !def.is_multi && !expansion[..at].iter().any(|(other, _)| other == owner)
        });
        let plain_chain = frame.remaining.iter().all(|entry| {
            matches!(
                entry,
                DeferralEntry::Candidate {
                    wraps_spliced: false,
                    unmatched: false,
                    ..
                }
            )
        });
        if only_methods
            && plain_chain
            && self.caches.deferral_chains_stamp == self.types.registry().type_stamp()
        {
            self.caches
                .deferral_chains
                .insert(key, frame.remaining.as_slice().into());
        }
    }
}

/// Whether two chains hold the same candidates in the same order.
// Cost: O(c), c = candidates.
pub(super) fn same_chain(one: &[DeferralEntry], other: &[DeferralEntry]) -> bool {
    one.len() == other.len()
        && one.iter().zip(other).all(|pair| match pair {
            (
                DeferralEntry::Candidate { owner, def, .. },
                DeferralEntry::Candidate {
                    owner: other_owner,
                    def: other_def,
                    ..
                },
            ) => owner == other_owner && std::sync::Arc::ptr_eq(def, other_def),
            _ => false,
        })
}
