//! Which scopes' rule definitions changed since a given token generation
//! (ADR-22723 D4).
//!
//! `TOKEN_DEFS_GEN` moves on every rule registration anywhere, so a memo keyed
//! by it is dropped when an unrelated package gains a rule. Composing a
//! grammar mixin registers rules only in the mixin's own scopes, yet would
//! drop everything memoized about its base grammar. This module records, per
//! scope, the generation of the last registration under that scope's key
//! prefix, plus one stamp for changes that do not name a scope (a block-scoped
//! import's write or undo, a whole-table rewrite, rules merged in from another
//! thread). A value read from scopes `S` stays right while
//! [`stamp_of_scopes`]`(S)` is unchanged.
//!
//! Every write to `token_defs` moves `TOKEN_DEFS_GEN` and calls one of the two
//! notes below, at the same site.

use std::cell::{Cell, RefCell};
use std::sync::atomic::Ordering;

use crate::symbol::Symbol;

thread_local! {
    static SCOPES: RefCell<rustc_hash::FxHashMap<Symbol, u64>> =
        RefCell::new(rustc_hash::FxHashMap::default());
    static UNSCOPED: Cell<u64> = const { Cell::new(0) };
}

fn current_generation() -> u64 {
    crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(Ordering::Relaxed)
}

/// A rule under `scope`'s key prefix was added or replaced; call after the
/// generation moved.
// Cost: O(1) expected.
pub(crate) fn note_scope_changed(scope: Symbol) {
    let generation = current_generation();
    SCOPES.with(|s| {
        s.borrow_mut().insert(scope, generation);
    });
}

/// `token_defs` changed in a way that names no single scope; call after the
/// generation moved.
// Cost: O(1).
pub(crate) fn note_unscoped_change() {
    UNSCOPED.with(|u| u.set(current_generation()));
}

/// The latest generation at which a rule of any of `scopes` changed (or an
/// unscoped change happened).
// Cost: O(s) expected, s = scopes.len().
pub(crate) fn stamp_of_scopes(scopes: &[Symbol]) -> u64 {
    let unscoped = UNSCOPED.with(Cell::get);
    SCOPES.with(|s| {
        let s = s.borrow();
        scopes
            .iter()
            .filter_map(|scope| s.get(scope).copied())
            .fold(unscoped, u64::max)
    })
}
