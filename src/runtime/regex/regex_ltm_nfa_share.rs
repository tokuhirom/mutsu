//! LTM NFAs shared between the packages a pattern is measured in
//! (ADR-22704 D3).
//!
//! A pattern's NFA is kept with the parsed pattern (`LtmNfaSlots`), per
//! package. Mixins of one grammar (`G but R1`, `G but R2`) parse the same
//! rule body once each, into separate patterns, so their slots never meet.
//! This table keys NFAs by the pattern's syntax instead, and keeps with each
//! one the package it was built for and what its build asked
//! (`regex_ltm_nfa_deps`). A package that misses its own slot takes an NFA
//! from here when every recorded question gets the same answer for it.

use super::super::*;
use super::regex_ltm_nfa::LtmNfa;
use super::regex_ltm_nfa_deps::NfaDep;
use crate::symbol::Symbol;
use std::cell::RefCell;
use std::sync::Arc;

/// NFAs kept for one syntax: at most this many packages' builds.
const MAX_PER_SYNTAX: usize = 4;

/// Syntaxes kept before the table starts over.
const MAX_SYNTAXES: usize = 4096;

/// One shared NFA and what its build asked.
struct SharedNfa {
    nfa: Arc<LtmNfa>,
    deps: Arc<Vec<NfaDep>>,
}

/// The pattern's syntax, as bytes, and the inherited `:i`.
type SyntaxKey = (Box<[u8]>, bool);

thread_local! {
    static SHARED: RefCell<rustc_hash::FxHashMap<SyntaxKey, Vec<SharedNfa>>> =
        RefCell::new(rustc_hash::FxHashMap::default());
}

/// Whether NFAs are shared (`MUTSU_LTM_SHARE=off` says no; ADR-22704 D5).
// Cost: O(1).
pub(super) fn share_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_LTM_SHARE").as_deref() != Ok("off"))
}

/// The key `pattern` is shared under, `None` when its syntax does not
/// serialize (it is then not shared).
// Cost: O(s), s = the size of the pattern's syntax tree.
pub(super) fn syntax_key(pattern: &RegexPattern, ignore_case: bool) -> Option<SyntaxKey> {
    let bytes =
        bincode::serde::encode_to_vec(&pattern.syntax, bincode::config::standard()).ok()?;
    Some((bytes.into_boxed_slice(), ignore_case))
}

/// Keep `nfa`, built with `deps`, for other packages.
// Cost: O(1) amortized.
pub(super) fn share(key: SyntaxKey, nfa: &Arc<LtmNfa>, deps: Vec<NfaDep>) {
    SHARED.with(|shared| {
        let mut shared = shared.borrow_mut();
        if shared.len() >= MAX_SYNTAXES && !shared.contains_key(&key) {
            shared.clear();
        }
        let entries = shared.entry(key).or_default();
        if entries.len() >= MAX_PER_SYNTAX {
            entries.remove(0);
        }
        entries.push(SharedNfa {
            nfa: Arc::clone(nfa),
            deps: Arc::new(deps),
        });
    });
}

impl Interpreter {
    /// An NFA kept under `key` whose build questions get the same answers
    /// for `pkg`, if there is one.
    // Cost: O(e * d), e = NFAs kept for the syntax (at most
    // `MAX_PER_SYNTAX`), d = the questions each build asked.
    pub(super) fn shared_ltm_nfa(
        &mut self,
        key: &SyntaxKey,
        pkg: Symbol,
        pattern: &RegexPattern,
    ) -> Option<Arc<LtmNfa>> {
        // Copied out first: answering a question can resolve candidates,
        // which can build (and share) other NFAs.
        let entries: Vec<(Arc<LtmNfa>, Arc<Vec<NfaDep>>)> = SHARED.with(|shared| {
            shared.borrow().get(key).map_or_else(Vec::new, |entries| {
                entries
                    .iter()
                    .map(|e| (Arc::clone(&e.nfa), Arc::clone(&e.deps)))
                    .collect()
            })
        });
        for (nfa, deps) in entries {
            if self.nfa_deps_hold(&deps, nfa.root_pkg, pkg) {
                #[cfg(debug_assertions)]
                {
                    let fresh = super::regex_ltm_nfa_build::NfaBuilder::new(self, 0)
                        .build(pattern, pkg, key.1);
                    debug_assert!(
                        nfa.same_shape(&fresh),
                        "ADR-22704 D4: an LTM NFA shared from {} to {pkg} differs from a build for {pkg}",
                        nfa.root_pkg
                    );
                }
                let _ = pattern;
                return Some(nfa);
            }
        }
        None
    }
}
