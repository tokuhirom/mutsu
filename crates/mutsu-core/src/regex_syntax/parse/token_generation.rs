//! The token-definition generation every grammar cache is keyed by
//! (ADR-22695).
//!
//! `TOKEN_DEFS_GEN` is the process-wide counter: a change to the token
//! tables bumps it, and a cache entry made under an older value is stale. The
//! functions here are the only way to read and bump it, so that ADR-22695's
//! per-package generations can be added in one place:
//!
//! - [`token_generation_any`] is the generation of the whole token table. It
//!   moves on every change, as `TOKEN_DEFS_GEN` alone does today.
//! - [`token_generation`] is the generation as seen from one package. Until a
//!   change can be local to a package it equals [`token_generation_any`].

use super::regex_parse::TOKEN_DEFS_GEN;
use crate::symbol::Symbol;
use std::sync::atomic::Ordering;

/// The generation of the whole token table: a cache whose answer is not a
/// function of one package's view keys on it.
// Cost: O(1).
#[inline]
pub fn token_generation_any() -> u64 {
    TOKEN_DEFS_GEN.load(Ordering::Relaxed)
}

/// The generation of the token table as seen from `pkg`: a cache whose
/// entries are keyed by `pkg` and whose answer depends only on what a lookup
/// from `pkg` can see keys on it.
// Cost: O(1).
#[inline]
pub fn token_generation(pkg: Symbol) -> u64 {
    let _ = pkg;
    token_generation_any()
}

/// Record a change to the token tables: every generation moves.
// Cost: O(1).
#[inline]
pub fn bump_token_generation() {
    TOKEN_DEFS_GEN.fetch_add(1, Ordering::Relaxed);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_bump_moves_every_generation() {
        let pkg = Symbol::intern("TokenGenerationTest::G");
        let (any, own) = (token_generation_any(), token_generation(pkg));
        bump_token_generation();
        assert!(token_generation_any() > any);
        assert!(token_generation(pkg) > own);
    }
}
