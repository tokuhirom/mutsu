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
//! tokens no other package can see yet (ADR-22695 §1), and the first
//! composition of a role into such a type ([`FreshPackageScope::enter_role`]).
//! A local change moves the generation of every package in the open scopes,
//! since the mixin sees its roles' tokens. Every other change is global.
//! `MUTSU_TOKEN_GEN_LOCAL=off` makes every change global.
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
    /// The packages whose changes are local right now: the fresh mixin
    /// being composed, then the roles composed into it for the first time.
    static FRESH: RefCell<Vec<Symbol>> = const { RefCell::new(Vec::new()) };
    /// Roles that have been composed into some type: their tokens are visible
    /// from that type, so their changes are global (ADR-22695 D2).
    static COMPOSED_ROLES: RefCell<rustc_hash::FxHashSet<Symbol>> =
        RefCell::new(rustc_hash::FxHashSet::default());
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
    let local = local_enabled() && FRESH.with(|fresh| fresh.borrow().contains(&pkg));
    if !local {
        bump_token_generation();
        return;
    }
    FRESH.with(|fresh| {
        LOCAL.with(|local| {
            let mut local = local.borrow_mut();
            for pkg in fresh.borrow().iter() {
                let at = pkg.id() as usize;
                if local.len() <= at {
                    local.resize(at + 1, 0);
                }
                local[at] += 1;
            }
        });
    });
    LOCAL_SUM.with(|sum| sum.set(sum.get() + 1));
}

/// Make every change global until the open scopes close.
// Cost: O(1).
fn end_local_changes() {
    FRESH.with(|fresh| fresh.borrow_mut().clear());
}

/// A type `name` is being declared with `parents`: when one of them is the
/// package whose changes are local, `name` can see its tokens, so its
/// changes are global from now on.
// Cost: O(p), p = parents.
pub fn note_derived_type(name: Symbol, mut parents: impl Iterator<Item = Symbol>) {
    let derives = FRESH.with(|fresh| {
        let fresh = fresh.borrow();
        !fresh.is_empty() && !fresh.contains(&name) && parents.any(|parent| fresh.contains(&parent))
    });
    if derives {
        end_local_changes();
    }
}

/// While alive, changes to `pkg`'s own token keys are local to `pkg`. Open it
/// only around the composition of a type that did not exist before and is
/// not reachable from user code until the composition ends (ADR-22695 D2).
pub struct FreshPackageScope {
    /// The previous set, restored on drop.
    previous: Vec<Symbol>,
}

impl FreshPackageScope {
    // Cost: O(f), f = packages in the open scopes.
    pub fn enter(pkg: Symbol) -> Self {
        let previous = FRESH.with(|fresh| std::mem::replace(&mut *fresh.borrow_mut(), vec![pkg]));
        FreshPackageScope { previous }
    }

    /// Role `role` is being composed into `composer`. Its token changes are
    /// local when `composer` is a fresh package and no type has composed
    /// `role` before: until this composition ends only `composer` can see the
    /// role's tokens. Composing a role whose changes are local into any other
    /// type ends local changes, since that type sees them too.
    // Cost: O(f), f = packages in the open scopes.
    pub fn enter_role(role: Symbol, composer: Symbol) -> Option<Self> {
        let first = COMPOSED_ROLES.with(|roles| roles.borrow_mut().insert(role));
        let (composer_fresh, role_fresh) = FRESH.with(|fresh| {
            let fresh = fresh.borrow();
            (fresh.contains(&composer), fresh.contains(&role))
        });
        if !composer_fresh {
            if role_fresh {
                end_local_changes();
            }
            return None;
        }
        if !first {
            return None;
        }
        let previous = FRESH.with(|fresh| {
            let mut fresh = fresh.borrow_mut();
            let previous = fresh.clone();
            fresh.push(role);
            previous
        });
        Some(FreshPackageScope { previous })
    }
}

impl Drop for FreshPackageScope {
    // Cost: O(f), f = packages in the open scopes.
    fn drop(&mut self) {
        FRESH.with(|fresh| {
            let mut fresh = fresh.borrow_mut();
            // A scope that ended local changes keeps them ended for the
            // enclosing scopes too.
            if fresh.is_empty() {
                return;
            }
            *fresh = std::mem::take(&mut self.previous);
        });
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

    #[test]
    fn a_role_first_composed_into_a_fresh_package_changes_locally() {
        if !local_enabled() {
            return;
        }
        let mixin = Symbol::intern("TokenGenerationTest::M+{R}");
        let role = Symbol::intern("TokenGenerationTest::R");
        let other = Symbol::intern("TokenGenerationTest::C");
        {
            let _scope = FreshPackageScope::enter(mixin);
            {
                let _role = FreshPackageScope::enter_role(role, mixin);
                assert!(_role.is_some());
                bump_token_generation_in(role);
            }
            // The role's change moved the mixin's generation too.
            assert_eq!(local_of(role), 1);
            assert_eq!(local_of(mixin), 1);
        }
        // A second composition, into any type, is global.
        let _scope = FreshPackageScope::enter(other);
        assert!(FreshPackageScope::enter_role(role, other).is_none());
    }

    #[test]
    fn composing_a_local_role_into_another_type_ends_local_changes() {
        let mixin = Symbol::intern("TokenGenerationTest::N+{S}");
        let role = Symbol::intern("TokenGenerationTest::S");
        let other = Symbol::intern("TokenGenerationTest::D");
        let _scope = FreshPackageScope::enter(mixin);
        let _role = FreshPackageScope::enter_role(role, mixin);
        assert!(FreshPackageScope::enter_role(role, other).is_none());
        assert!(FRESH.with(|fresh| fresh.borrow().is_empty()));
    }
}
