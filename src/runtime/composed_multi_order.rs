//! The order of the `multi` candidates a class took from its roles.

use super::registry::Registry;
use crate::symbol::Symbol;
use rustc_hash::FxHashMap;

impl Registry {
    /// Put the `multi` candidates of each of `class`'s methods in the order in
    /// which equally narrow ones are tried: the class's own, then those of its
    /// roles, the last composed first, each before the roles it does itself.
    // Cost: O(m) for m methods without candidates of two origins; else also
    // O(r) for the r roles composed and O(c log c) per such method, c = its
    // candidates.
    pub(crate) fn order_composed_multis(&mut self, class: &str) {
        let owner = Symbol::intern(class);
        let mixed: Vec<Symbol> = self
            .owner_method_names(class)
            .iter()
            .copied()
            .filter(|name| {
                self.user_method_overloads(class, name.as_str())
                    .is_some_and(|defs| {
                        defs.len() > 1
                            && defs.iter().all(|def| def.is_multi)
                            && defs.iter().any(|def| origin(def) != origin(&defs[0]))
                    })
            })
            .collect();
        if mixed.is_empty() {
            return;
        }
        let mut ranks = FxHashMap::default();
        // Lists the last composed role first.
        let direct = self.class_direct_composed_roles.get(class).cloned().unwrap_or_default();
        for role in &direct {
            self.rank_role(role, &mut ranks);
        }
        let rank = |def: &super::MethodDef| match origin(def) {
            None => 0,
            Some(role) => ranks.get(role).copied().unwrap_or(usize::MAX),
        };
        for name in mixed {
            let Some(defs) = self.user_method_overloads(class, name.as_str()) else {
                continue;
            };
            if defs.iter().map(rank).is_sorted() {
                continue;
            }
            let mut defs: Vec<_> = defs.iter().cloned().collect();
            defs.sort_by_key(rank);
            self.set_user_methods(owner, name, defs);
        }
    }

    /// Rank `role` and then the roles it does, those not ranked yet, from 1.
    // Cost: O(r) expected, r = the roles reached.
    // Recursion: as deep as roles do roles; a role cannot do itself.
    fn rank_role(&self, role: &str, ranks: &mut FxHashMap<String, usize>) {
        let base = role.split_once('[').map_or(role, |(base, _)| base);
        if ranks.contains_key(base) {
            return;
        }
        ranks.insert(base.to_string(), ranks.len() + 1);
        for parent in self.role_parents.get(base).into_iter().flatten() {
            self.rank_role(parent, ranks);
        }
    }
}

/// The role `def` was written in; `None` for a method of the class itself.
// Cost: O(1).
fn origin(def: &super::MethodDef) -> Option<&str> {
    def.original_role.as_deref().or(def.role_origin.as_deref())
}
