//! Which declaration of a rule a grammar inherits (#25603).
//!
//! A `token a` is a method: the nearest one in the MRO is called, and what it
//! is decides which other declarations of the name take part.
//!
//! - A plain `token a` hides everything of its name in the ancestors: another
//!   `token a`, and a `proto token a` with its candidates. The candidates
//!   `token a:sym<x>` of a class ahead of it have no proto to be found by.
//! - A `proto token a` calls the candidates `a:sym<…>` of the whole MRO, and
//!   hides a plain `token a` of an ancestor.
//! - `multi token a` declarations are one family across the MRO. Below a
//!   `proto token a` they are no candidates of it, and are never called.
//!
//! A `my token a` is no method, so it hides nothing: the rules of its own body
//! call it by a name of its own (`crate::runtime::lexical_tokens`), and the
//! walks keep it beside what the grammar inherits.
//!
//! The walks that collect a name's declarations merge the candidates of every
//! class and keep the nearest `a`. [`TypeState::settle_rule_defs`] and
//! [`Interpreter::settle_rule_patterns`] leave what the nearest one calls.

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use super::*;
use crate::runtime::type_state::TypeState;

/// Set when the first `multi token` whose name is no candidate of a proto is
/// registered, so that other programs do not look for the rest of its family.
static ANY_MULTI_RULE: AtomicBool = AtomicBool::new(false);

/// Note a rule registered as `name`.
// Cost: O(n), n = the name's length, for a multi; else O(1).
pub(crate) fn note_rule(name: &str, multi: bool) {
    if multi && crate::regex_sym::extract_sym_adverb(name).is_none() {
        ANY_MULTI_RULE.store(true, Ordering::Relaxed);
    }
}

/// What the nearest declaration of a rule is.
enum RuleHome {
    /// A `proto`.
    Proto,
    /// A rule of the plain name, and no `proto` beside it.
    Plain,
    /// A `multi` of the plain name: the declarations of the family, each with
    /// the class it is in.
    Multi(Vec<(Symbol, Arc<FunctionDef>)>),
    /// Candidates only, a `proto` and a plain rule in one class, or a
    /// `my token` beside them.
    Mixed,
}

impl TypeState {
    fn declares_proto_rule(&self, scope: &str, name: &str) -> bool {
        crate::runtime::dispatch_key::with_qualified(scope, name, |key| {
            self.routines().proto_tokens.contains(key)
        })
    }

    fn plain_rules_in(&self, scope: &str, name: &str) -> Option<Vec<Arc<FunctionDef>>> {
        let key = crate::qualified::qualified_text(scope, name);
        self.routines().token_defs.get(&Symbol::intern(key.as_str())).cloned()
    }

    /// Whether the nearest declaration of `name` in `mro`, not counting `multi`
    /// ones ahead of it, is a `proto`; `None` when no class of it declares the
    /// plain name.
    // Cost: O(m), m = the classes ahead of the declaration (two probes each).
    pub(crate) fn nearest_rule_is_proto(&self, mro: &[String], name: &str) -> Option<bool> {
        let mut multi = None;
        for scope in mro {
            if self.declares_proto_rule(scope, name) {
                return Some(true);
            }
            if let Some(defs) = self.plain_rules_in(scope, name) {
                if !defs.iter().all(|def| def.is_multi_rule) {
                    return multi.or(Some(false));
                }
                multi = Some(false);
            }
        }
        multi
    }

    /// Whether `package`'s own body declares a `my token` of this name.
    // Cost: O(1), one relaxed load, in a program without one.
    fn has_own_lexical_rule(&self, package: &str, name: &str) -> bool {
        if !crate::runtime::lexical_tokens::lexical_tokens_exist()
            || !crate::runtime::lexical_tokens::lexical_is_packages_own(package, name)
        {
            return false;
        }
        let mut lexical = Vec::new();
        self.collect_lexical_token_defs(package, name, &mut lexical, &mut Default::default());
        !lexical.is_empty()
    }

    // Cost: as `nearest_rule_is_proto`; for a multi, the whole MRO.
    fn rule_home(&self, mro: &[String], name: &str) -> RuleHome {
        let settled = |home| match mro.first() {
            Some(own) if self.has_own_lexical_rule(own, name) => RuleHome::Mixed,
            _ => home,
        };
        for (at, scope) in mro.iter().enumerate() {
            let plain = self.plain_rules_in(scope, name);
            match (self.declares_proto_rule(scope, name), plain) {
                (false, None) => {}
                (true, None) => return settled(RuleHome::Proto),
                (true, Some(defs)) => {
                    let only_multis = defs.iter().all(|def| def.is_multi_rule);
                    return if only_multis { settled(RuleHome::Proto) } else { RuleHome::Mixed };
                }
                (false, Some(defs)) if !defs.iter().any(|def| def.is_multi_rule) => {
                    return RuleHome::Plain;
                }
                (false, Some(_)) if self.nearest_rule_is_proto(&mro[at..], name) == Some(true) => {
                    return settled(RuleHome::Proto);
                }
                (false, Some(_)) => {
                    let family = mro[at..].iter().flat_map(|scope| {
                        let class = Symbol::intern(scope);
                        self.plain_rules_in(scope, name)
                            .unwrap_or_default()
                            .into_iter()
                            .filter(|def| def.is_multi_rule)
                            .map(move |def| (class, def))
                    });
                    return settled(RuleHome::Multi(family.collect()));
                }
            }
        }
        RuleHome::Mixed
    }

    /// Leave in `defs`, the merged declarations of `name` in `mro`, what the
    /// nearest one calls.
    // Cost: O(d), d = the declarations; as `rule_home` when there are both a
    // plain rule and candidates, or the program has a multi rule.
    pub(crate) fn settle_rule_defs(
        &self,
        mro: &[String],
        name: &str,
        defs: &mut Vec<Arc<FunctionDef>>,
    ) {
        let is_plain = |def: &Arc<FunctionDef>| {
            crate::runtime::resolution::token_def_identity(def.name.as_str(), name) == name
        };
        let plain = defs.iter().filter(|def| is_plain(def)).count();
        let candidates = defs.len() - plain;
        if plain == 0 || candidates == 0 && !ANY_MULTI_RULE.load(Ordering::Relaxed) {
            return;
        }
        match self.rule_home(mro, name) {
            RuleHome::Proto if candidates > 0 => defs.retain(|def| !is_plain(def)),
            RuleHome::Plain => defs.retain(is_plain),
            RuleHome::Multi(family) => {
                *defs = family.into_iter().map(|(_, def)| def).collect();
            }
            RuleHome::Proto | RuleHome::Mixed => {}
        }
    }
}

impl Interpreter {
    /// [`TypeState::settle_rule_defs`] for the patterns of the declarations,
    /// as (pattern, dispatch package, declaration package, candidate). What
    /// `pkg` inherits is dispatched through `pkg`.
    // Cost: as `settle_rule_defs`.
    pub(super) fn settle_rule_patterns(
        &self,
        pkg: Symbol,
        name: &str,
        patterns: &mut Vec<(String, Symbol, Symbol, Option<String>)>,
    ) {
        let candidates = patterns.iter().filter(|entry| entry.3.is_some()).count();
        if patterns.len() == candidates
            || candidates == 0 && !ANY_MULTI_RULE.load(Ordering::Relaxed)
        {
            return;
        }
        match self.types.rule_home(&self.types.mro_readonly(pkg.as_str()), name) {
            RuleHome::Proto if candidates > 0 => patterns.retain(|entry| entry.3.is_some()),
            RuleHome::Plain => patterns.retain(|entry| entry.3.is_none()),
            RuleHome::Multi(family) => {
                *patterns = family
                    .into_iter()
                    .filter_map(|(class, def)| {
                        let pattern = Self::token_pattern_from_def(&def)?;
                        let dispatched = if class == pkg { def.package } else { pkg };
                        Some((pattern, dispatched, self.types.rule_code_package(&def), None))
                    })
                    .collect();
            }
            RuleHome::Proto | RuleHome::Mixed => {}
        }
    }
}
