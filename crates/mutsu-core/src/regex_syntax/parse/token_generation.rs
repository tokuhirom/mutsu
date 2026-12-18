//! The token-definition generation every grammar cache is keyed by
//! (ADR-22695).
//!
//! `TOKEN_DEFS_GEN` is the process-wide counter: a change to the token
//! tables bumps it, and a cache entry made under an older value is stale. The
//! functions here are the only way to read and bump it:
//!
//! - [`token_generation_any`] is the generation of the whole token table. It
//!   moves on every change, local ones included.
//! - [`token_generation`] is the generation as seen from one package: it
//!   moves with the global counter and the package's own local count.
//!
//! A change is local only while a [`FreshPackageScope`] for its package is
//! open: the composition of a mixin type that did not exist before, whose
//! tokens no other package can see yet (ADR-22695 §1). Every other change is
//! global. `MUTSU_TOKEN_GEN_LOCAL=off` makes every change global.
//!
//! The local counts are per thread, like the caches keyed by them; another
//! thread learns of the new type's tokens by replaying the world tokens,
//! which bumps its global counter.

use super::regex_parse::TOKEN_DEFS_GEN;
use crate::symbol::Symbol;
use std::cell::{Cell, RefCell};
use std::sync::atomic::Ordering;

thread_local! {
    /// Local change counts, indexed by package symbol id.
    static LOCAL: RefCell<Vec<u64>> = const { RefCell::new(Vec::new()) };
    /// The sum of [`LOCAL`]: added to the global counter by
    /// [`token_generation_any`].
    static LOCAL_SUM: Cell<u64> = const { Cell::new(0) };
    /// The package whose changes are local right now.
    static FRESH: Cell<Option<Symbol>> = const { Cell::new(None) };
}

/// Whether a change may be local (`MUTSU_TOKEN_GEN_LOCAL=off` says no).
// Cost: O(1).
fn local_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_TOKEN_GEN_LOCAL").as_deref() != Ok("off"))
}

/// The generation of the whole token table: a cache whose answer is not a
/// function of one package's view keys on it.
// Cost: O(1).
#[inline]
pub fn token_generation_any() -> u64 {
    pack(
        TOKEN_DEFS_GEN.load(Ordering::Relaxed),
        LOCAL_SUM.with(Cell::get),
    )
}

/// One cache key from the global counter and a local count. The two stay
/// apart (a sum could let one thread's local count stand in for another
/// thread's global changes on a cache two threads share): the global counter
/// in the high bits, the local count in the low [`LOCAL_BITS`]. A local
/// count wraps after 2^24 changes of one package, and the global counter
/// overflows after 2^40 changes; neither is reachable.
// Cost: O(1).
#[inline]
fn pack(global: u64, local: u64) -> u64 {
    (global << LOCAL_BITS) | (local & ((1 << LOCAL_BITS) - 1))
}

const LOCAL_BITS: u32 = 24;

/// The generation of the token table as seen from `pkg`: a cache whose
/// entries are keyed by `pkg`, and whose answer depends only on what a lookup
/// from `pkg` can see, keys on it.
// Cost: O(1).
#[inline]
pub fn token_generation(pkg: Symbol) -> u64 {
    let local = LOCAL.with(|local| local.borrow().get(pkg.id() as usize).copied().unwrap_or(0));
    pack(TOKEN_DEFS_GEN.load(Ordering::Relaxed), local)
}

/// Record a change to the token tables that any package may see: every
/// generation moves.
// Cost: O(1).
#[inline]
pub fn bump_token_generation() {
    TOKEN_DEFS_GEN.fetch_add(1, Ordering::Relaxed);
}

/// Record a change to `pkg`'s own token keys: local to `pkg` while its
/// [`FreshPackageScope`] is open, global otherwise.
// Cost: O(1) amortized (the local table grows to the largest package id seen).
pub fn bump_token_generation_in(pkg: Symbol) {
    if FRESH.with(Cell::get) != Some(pkg) || !local_enabled() {
        bump_token_generation();
        return;
    }
    LOCAL.with(|local| {
        let mut local = local.borrow_mut();
        let at = pkg.id() as usize;
        if local.len() <= at {
            local.resize(at + 1, 0);
        }
        local[at] += 1;
    });
    LOCAL_SUM.with(|sum| sum.set(sum.get() + 1));
}

/// A type `name` is being declared with `parents`: when one of them is the
/// package whose changes are local, `name` can see its tokens, so its
/// changes are global from now on.
// Cost: O(p), p = parents.
pub fn note_derived_type(name: Symbol, mut parents: impl Iterator<Item = Symbol>) {
    let Some(fresh) = FRESH.with(Cell::get) else {
        return;
    };
    if name != fresh && parents.any(|parent| parent == fresh) {
        FRESH.with(|f| f.set(None));
    }
}

/// While alive, changes to `pkg`'s own token keys are local to `pkg`. Open it
/// only around the composition of a type that did not exist before and is
/// not reachable from user code until the composition ends (ADR-22695 D2).
pub struct FreshPackageScope {
    previous: Option<Symbol>,
}

impl FreshPackageScope {
    // Cost: O(1).
    pub fn enter(pkg: Symbol) -> Self {
        FreshPackageScope {
            previous: FRESH.with(|fresh| fresh.replace(Some(pkg))),
        }
    }
}

impl Drop for FreshPackageScope {
    // Cost: O(1).
    fn drop(&mut self) {
        FRESH.with(|fresh| fresh.set(self.previous));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_global_bump_moves_every_generation() {
        let pkg = Symbol::intern("TokenGenerationTest::G");
        let (any, own) = (token_generation_any(), token_generation(pkg));
        bump_token_generation();
        assert!(token_generation_any() > any);
        assert!(token_generation(pkg) > own);
    }

    fn local_of(pkg: Symbol) -> u64 {
        LOCAL.with(|local| local.borrow().get(pkg.id() as usize).copied().unwrap_or(0))
    }

    #[test]
    fn a_fresh_package_bump_moves_only_its_own_generation() {
        if !local_enabled() {
            return;
        }
        // Local counts and their sum are per thread, so other tests running
        // beside this one cannot move them; the global counter they can.
        let fresh = Symbol::intern("TokenGenerationTest::G+{R}");
        let other = Symbol::intern("TokenGenerationTest::H");
        let sum = LOCAL_SUM.with(Cell::get);
        {
            let _scope = FreshPackageScope::enter(fresh);
            bump_token_generation_in(fresh);
            bump_token_generation_in(other);
        }
        assert_eq!(local_of(fresh), 1);
        assert_eq!(local_of(other), 0);
        assert_eq!(LOCAL_SUM.with(Cell::get), sum + 1);
        // Outside the scope the same package's changes are global again.
        bump_token_generation_in(fresh);
        assert_eq!(local_of(fresh), 1);
    }
}
