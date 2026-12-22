//! A memo for [`Interpreter::nominal_type_conforms`] between two core types.
//!
//! The conformance memo of [`super::type_conformance`] answers only for plain
//! registered classes and roles, inside a ranking scope; a built-in type keeps
//! the general walk (`type_hierarchy_distance`, ~6k instructions), because its
//! narrowness comes from the catalog rather than the registry. A multi whose
//! candidates are typed with core types asks the same few pairs on every call:
//! JSON::Unmarshal's `_unmarshal` (Test::META's `t/020-internals.t`) asked
//! `Str`/`Positional`, `Bool`/`Str`, `Rat`/`Positional`, ... 680k times, a
//! fifth of the run, from the narrowest-first scan of `bind_ranked_candidates`.
//!
//! Between two core type names that nothing in the program redefines, the
//! general walk reads only the catalog and the registry. "Nothing redefines"
//! is checked on every ask, so the memo never answers for a name a user class,
//! role, enum, subset, package alias or lexical type binding has taken over:
//!
//! - the name is a known core type constraint, unparameterised and without a
//!   smiley;
//! - the registry has no class, role, enum or subset of that name;
//! - the env binds the name to nothing, or to that very type object;
//! - no package aliases it.
//!
//! The table is dropped whenever the registry's type stamp changes, so a later
//! declaration cannot meet an answer computed before it. Debug builds recompute
//! every answer the general way and assert the two agree.

use super::*;
use crate::symbol::Symbol;
use std::cell::{Cell, RefCell};

/// Remembered answers, keyed by the raw ids of `(sub, sup)`.
#[derive(Default)]
pub(crate) struct BuiltinConformanceMemo {
    /// The registry type stamp `pairs` and `core_names` were filled under.
    stamp: Cell<u64>,
    pairs: RefCell<rustc_hash::FxHashMap<(u32, u32), bool>>,
    /// Per name id: a plain core type the registry does not redefine (the
    /// part of [`Interpreter::is_unredefined_core_type`] that reads only the
    /// catalog and the registry).
    core_names: RefCell<rustc_hash::FxHashMap<u32, bool>>,
}

impl BuiltinConformanceMemo {
    /// Drop every remembered answer when the registry changed since they
    /// were computed.
    // Cost: O(1) unless the stamp moved, then O(n), n = remembered entries.
    fn sync_stamp(&self, stamp: u64) {
        if self.stamp.get() != stamp {
            self.pairs.borrow_mut().clear();
            self.core_names.borrow_mut().clear();
            self.stamp.set(stamp);
        }
    }
}

/// Most remembered pairs before the table is dropped: the core types are a
/// few hundred names, so a real program stays far below it.
const PAIRS_CAP: usize = 1 << 16;

impl Interpreter {
    /// [`Self::nominal_type_conforms_general`]'s answer for two core type
    /// names nothing in the program redefines, from the memo; `None` for any
    /// other pair.
    // Cost: O(1) expected: a few registry and env probes per name, one hash
    // probe; the general walk once per pair and registry stamp.
    pub(super) fn builtin_type_conforms(&self, sub: Symbol, sup: Symbol) -> Option<bool> {
        let memo = &self.caches.type_conformance.builtin;
        memo.sync_stamp(self.types.registry().type_stamp());
        if !self.is_unredefined_core_type(sub) || !self.is_unredefined_core_type(sup) {
            return None;
        }
        let key = (sub.raw(), sup.raw());
        {
            let pairs = memo.pairs.borrow();
            if let Some(&answer) = pairs.get(&key) {
                debug_assert_eq!(
                    answer,
                    self.nominal_type_conforms_general(sub, sup),
                    "builtin conformance memo disagrees for {sub:?} / {sup:?}"
                );
                return Some(answer);
            }
        }
        // The walk runs with the table released: it reads the registry and
        // the env, never this memo.
        let answer = self.nominal_type_conforms_general(sub, sup);
        let mut pairs = memo.pairs.borrow_mut();
        if pairs.len() >= PAIRS_CAP {
            pairs.clear();
        }
        pairs.insert(key, answer);
        Some(answer)
    }

    /// Whether `name` is a plain core type that the program has not taken
    /// over: see the module documentation. The memo's stamp is current.
    // Cost: O(1) expected: one hash probe and two env probes (four registry
    // probes the first time a name is seen under a registry stamp).
    fn is_unredefined_core_type(&self, name: Symbol) -> bool {
        let memo = &self.caches.type_conformance.builtin;
        let cached = memo.core_names.borrow().get(&name.raw()).copied();
        let plain_core = cached.unwrap_or_else(|| {
            let answer = self.types.is_core_type_unregistered(name);
            memo.core_names.borrow_mut().insert(name.raw(), answer);
            answer
        });
        if !plain_core {
            return false;
        }
        let env_ok = match self.env.get_sym(name).map(Value::view) {
            None => true,
            Some(ValueView::Package(bound)) => bound == name,
            Some(_) => false,
        };
        env_ok && name.with_str(|s| self.package_type_alias(s).is_none())
    }

}

impl crate::runtime::type_state::TypeState {
    /// Whether `name` is a known core type constraint, unparameterised and
    /// without a smiley, that no registered class, role, enum or subset
    /// redefines.
    // Cost: O(1) expected, four registry probes.
    fn is_core_type_unregistered(&self, name: Symbol) -> bool {
        name.with_str(|s| {
            !s.contains(['[', ':', '(', '+'])
                && crate::runtime::utils::is_known_type_constraint(s)
                && {
                    let registry = self.registry();
                    !registry.classes.contains_key(s)
                        && !registry.roles.contains_key(s)
                        && !registry.enum_types.contains_key(s)
                        && !registry.subsets.contains_key(s)
                }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `Type: every core type it conforms to`, one line per type, as rakudo
    /// 2026.11 answers `nqp::istype` over the listed names.
    const RAKUDO: &str = include_str!("builtin_conformance_rakudo.txt");

    /// Multi dispatch ties two candidates whose declared types are unrelated
    /// (#23098), so a relation missing here is a false "Ambiguous call".
    #[test]
    fn core_types_conform_as_in_rakudo() {
        let interpreter = Interpreter::new();
        let rows: Vec<(&str, Vec<&str>)> = RAKUDO
            .lines()
            .filter_map(|line| line.split_once(": "))
            .map(|(name, sups)| (name, sups.split(' ').collect()))
            .collect();
        let mut wrong = Vec::new();
        for (sub, sups) in &rows {
            for (sup, _) in &rows {
                // mutsu registers the role `X::Syntax` as an exception class.
                if (*sub, *sup) == ("X::Syntax", "Exception") {
                    continue;
                }
                let expected = sups.contains(sup);
                let answer = interpreter
                    .nominal_type_conforms(Symbol::intern(sub), Symbol::intern(sup));
                if answer != expected {
                    wrong.push(format!("{sub} ~~ {sup}: {answer}"));
                }
            }
        }
        assert!(wrong.is_empty(), "{} differ:\n{}", wrong.len(), wrong.join("\n"));
    }
}
