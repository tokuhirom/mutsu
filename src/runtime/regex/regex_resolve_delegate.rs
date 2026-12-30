//! A grammar mixin's (or subclass's) static rule resolution reuses its base
//! grammar's (ADR-22723 D1, D2, D4).
//!
//! `resolve_unqualified_token_patterns_in_pkg` walks the queried package's
//! whole MRO, and every scope after the package's own ones contributes the
//! same entries for every package that inherits them: the definitions of that
//! scope, deduplicated by candidate identity against earlier scopes, with the
//! dispatch package rewritten to the queried package. For `M = G but R`, whose
//! MRO is `M`'s own scopes followed by `G`'s MRO, the walk over `G`'s part is
//! the same for all of `G`'s mixins. That part is memoized here per
//! `(G, name)` and kept while no scope of `G`'s MRO gained or lost a rule
//! (`token_scope_stamps`), so a new mixin walks only its own scopes.

use std::cell::RefCell;
use std::sync::Arc;

use super::super::*;

/// One resolved entry: pattern text, dispatch package, declaration package,
/// candidate identity (`None` for the plain rule, `Some(sym)` for a variant).
pub(super) type TokenEntry = (String, Symbol, Symbol, Option<String>);

/// The walk over one package's MRO as an ancestor of the queried package.
struct AncestorPart {
    /// `token_scope_stamps::stamp_of_scopes(mro)` when walked.
    stamp: u64,
    entries: Arc<Vec<TokenEntry>>,
}

/// The scopes a part walks, and the rule name.
type PartKey = (Box<[Symbol]>, Symbol);

/// The walk over a package's own scopes, with the identities it kept.
struct OwnPart {
    entries: Vec<TokenEntry>,
    identities: std::collections::HashSet<Option<String>>,
}

/// Parts kept before the memo is cleared; one per (grammar, rule name).
const MAX_PARTS: usize = 16 * 1024;

thread_local! {
    /// Keyed by the scopes walked and the rule name.
    static PARTS: RefCell<rustc_hash::FxHashMap<PartKey, AncestorPart>> =
        RefCell::new(rustc_hash::FxHashMap::default());
}

/// `mro` with every scope's later occurrences removed.
// Cost: O(m^2), m = mro.len().
fn dedup_scopes(mro: &[Symbol]) -> Vec<Symbol> {
    let mut out: Vec<Symbol> = Vec::with_capacity(mro.len());
    for &scope in mro {
        if !out.contains(&scope) {
            out.push(scope);
        }
    }
    out
}

/// Whether delegation is on (`MUTSU_MIXIN_DELEGATE=off` says no; D5).
// Cost: O(1).
pub(super) fn delegate_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_MIXIN_DELEGATE").as_deref() != Ok("off"))
}

impl Interpreter {
    /// `pkg`'s MRO without repeated scopes, split after its own scopes:
    /// `(scopes, n)` where `scopes[..n]` is `pkg` and the roles right after it
    /// (a mixin's), and `scopes[n..]` the rest, which every sibling mixin of
    /// the same grammar shares. A scope's second occurrence in a walk adds
    /// nothing (every identity it holds was seen at the first), so the walk
    /// over the deduplicated list gives the same entries; a mixin's MRO lists
    /// its role again at the end. `None` when `pkg` has no recorded MRO or
    /// nothing after its own scopes.
    // Cost: O(m^2), m = the MRO's length (about ten for a grammar).
    pub(super) fn mro_with_base(&self, pkg: Symbol) -> Option<(Arc<[Symbol]>, usize)> {
        let registry = self.types.registry();
        let scopes = dedup_scopes(&registry.classes.get(pkg.as_str())?.mro);
        if scopes.first() != Some(&pkg) {
            return None;
        }
        let base = 1 + scopes[1..]
            .iter()
            .take_while(|scope| registry.roles.contains_key(scope.as_str()))
            .count();
        (base < scopes.len()).then(|| (Arc::from(scopes), base))
    }

    /// The entries the scopes `mro[base..]` contribute to a walk from a
    /// package that inherits them, before identity filtering against the
    /// inheriting package's own scopes and with the declaration package as the
    /// dispatch package. Memoized per `(mro[base..], name)`.
    // Cost: O(s) expected for a kept part, s = the MRO's length (its stamp);
    // otherwise the scope walk, O(s * k), k = the definitions per scope.
    pub(super) fn ancestor_token_part(
        &self,
        mro: &Arc<[Symbol]>,
        base: usize,
        name: &str,
        name_sym: Symbol,
    ) -> Arc<Vec<TokenEntry>> {
        let scopes = &mro[base..];
        let key = (Box::<[Symbol]>::from(scopes), name_sym);
        let stamp = crate::runtime::token_scope_stamps::stamp_of_scopes(scopes);
        if let Some(hit) = PARTS.with(|p| {
            p.borrow().get(&key).and_then(|part| {
                (part.stamp == stamp).then(|| Arc::clone(&part.entries))
            })
        }) {
            return hit;
        }
        let mut entries = Vec::new();
        let mut seen: std::collections::HashSet<Option<String>> = std::collections::HashSet::new();
        for scope in scopes {
            self.collect_token_patterns_for_scope_dedup(scope.as_str(), name, &mut entries, &mut seen);
        }
        let entries = Arc::new(entries);
        PARTS.with(|p| {
            let mut p = p.borrow_mut();
            if p.len() >= MAX_PARTS {
                p.clear();
            }
            p.insert(
                key,
                AncestorPart {
                    stamp,
                    entries: Arc::clone(&entries),
                },
            );
        });
        entries
    }

    /// The walk over `pkg`'s own scopes (`own_scopes[0] == pkg`), as the
    /// full walk does it: `pkg`'s body-lexical rule first, then each scope's
    /// definitions, dispatched through `pkg` after `pkg`'s own scope. Not
    /// memoized: a composed role's rules are registered under the role that
    /// composed them, so each mixin's own scopes are its own, and in practice
    /// each `(mixin, name)` is resolved once.
    // Cost: O(o * k), o = own scopes, k = the definitions per scope.
    fn own_token_part(&self, own_scopes: &[Symbol], pkg: Symbol, name: &str) -> OwnPart {
        let mut entries = Vec::new();
        let mut identities = std::collections::HashSet::new();
        let mut own = None;
        for scope in own_scopes {
            if *scope != pkg && own.is_none() {
                own = Some(entries.len());
            }
            if *scope == pkg
                && crate::runtime::lexical_tokens::lexical_is_packages_own(scope.as_str(), name)
            {
                self.collect_lexical_token_patterns(scope.as_str(), name, &mut entries, &mut identities);
            }
            self.collect_token_patterns_for_scope_dedup(scope.as_str(), name, &mut entries, &mut identities);
        }
        let own = own.unwrap_or(entries.len());
        for entry in entries.iter_mut().skip(own) {
            entry.1 = pkg;
        }
        OwnPart { entries, identities }
    }

    /// The MRO walk of `resolve_unqualified_token_patterns_in_pkg` for a
    /// package with a base: its own scopes walked as before, then the base's
    /// memoized part, filtered by the identities the own scopes gave and
    /// dispatched through `pkg`. `None` when `pkg` has no base.
    // Cost: O(o * k + e), o = own scopes, k = definitions per scope, e = the
    // base part's entries; plus `ancestor_token_part`.
    pub(super) fn delegated_mro_walk(&self, name: &str, pkg: Symbol) -> Option<Vec<TokenEntry>> {
        if !delegate_enabled() {
            return None;
        }
        let (mro, base) = self.mro_with_base(pkg)?;
        let name_sym = Symbol::intern(name);
        // A method of the name ends the walk where it stands (#25591).
        if mro
            .iter()
            .any(|&scope| self.types.scope_has_public_method(scope, name_sym))
        {
            return None;
        }
        let OwnPart {
            entries: mut out,
            identities: seen,
        } = self.own_token_part(&mro[..base], pkg, name);
        let part = self.ancestor_token_part(&mro, base, name, name_sym);
        out.extend(
            part.iter()
                .filter(|entry| !seen.contains(&entry.3))
                .map(|(pattern, _, decl, identity)| (pattern.clone(), pkg, *decl, identity.clone())),
        );
        Some(out)
    }

    /// The MRO walk of [`Self::resolve_unqualified_token_patterns_in_pkg`]:
    /// every scope of `pkg`'s MRO, merging proto candidates from every class
    /// (a derived grammar adding `rule statement:sym<repeat>` keeps the base
    /// grammar's candidates, advent2009-day24).
    // Cost: O(s * k), s = the MRO's length, k = the definitions per scope.
    pub(super) fn full_mro_token_walk(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let mut out = Vec::new();
        let mut seen: std::collections::HashSet<Option<String>> = std::collections::HashSet::new();
        let mut own = None;
        let name_sym = Symbol::intern(name);
        for scope in self.types.mro_readonly(pkg.as_str()) {
            let before = out.len();
            if scope.as_str() != pkg.as_str() && own.is_none() {
                own = Some(out.len());
            }
            // The package's own body-lexical rule comes before its rules
            // of that name (`crate::runtime::lexical_tokens`). A composed
            // role's or a parent's lexical is not in scope of the other
            // rules: their `<name>` reaches it through the bound reference
            // (`bind_lexical_subrule_refs`), and only the fallback below.
            if scope.as_str() == pkg.as_str()
                && crate::runtime::lexical_tokens::lexical_is_packages_own(&scope, name)
            {
                self.collect_lexical_token_patterns(&scope, name, &mut out, &mut seen);
            }
            self.collect_token_patterns_for_scope_dedup(&scope, name, &mut out, &mut seen);
            // A method overrides the rules of the scopes behind it (#25591).
            if out.len() == before
                && self
                    .types
                    .scope_has_public_method(Symbol::intern(&scope), name_sym)
            {
                break;
            }
        }
        // Ancestors dispatch virtually; their declaration package stays put.
        let own = own.unwrap_or(out.len());
        for entry in out.iter_mut().skip(own) {
            entry.1 = pkg;
        }
        out
    }
}
