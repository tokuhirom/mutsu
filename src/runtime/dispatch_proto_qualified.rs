//! The winner of a qualified multi call (`Mod::f(...)`), remembered per
//! argument types. Every such call re-gathered the family's candidates by
//! name and ranked them (~26k Ir for a two-candidate family, #21074
//! Find-clusters' `Math::DistanceFunctions::Native::euclidean-distance`).

use super::*;
use crate::runtime::call_site::CallSite;

impl Interpreter {
    /// The winner of a qualified multi call (`Mod::f(...)`), remembered per
    /// argument types while the functions map and the protos stay as they
    /// were. A qualified name picks its candidates by name alone (not by the
    /// calling package, scope or unit), so the key is the name and the
    /// argument types. A family whose winner depends on argument VALUES
    /// (`where`, subsets) resolves fresh, as do errors.
    // Cost: O(a) on a hit, a = arguments (the type keys); a resolution plus
    // an O(c) value-dependence scan on a miss, c = candidates.
    pub(super) fn resolve_qualified_proto_winner_memoized(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        let own = self.lexical_key_over_global(name);
        let name = own.map_or(name, |own| own.as_str());
        let name_sym = Symbol::intern(name);
        let generation = (
            self.caches.fn_resolve_gen,
            self.types.routines().proto_generation(),
        );
        if self.caches.proto_winner_memo_gen != generation {
            self.caches.proto_winner_memo.clear();
            self.caches.proto_winner_memo_gen = generation;
        }
        let arg_keys = self.multi_arg_type_keys_with_named_at(arg_values, site);
        // A bare-name entry never has a qualified name, so the name alone
        // in the package slot keeps the two kinds of entry apart.
        let key = arg_keys.map(|keys| (name_sym, name_sym, None, None, keys));
        if let Some(key) = &key
            && let Some(hit) = self.caches.proto_winner_memo.get(key)
        {
            return Ok(Some(hit.clone()));
        }
        let candidates = self.qualified_multi_candidates(name);
        let value_dependent = candidates
            .iter()
            .any(|(_, def)| self.def_has_value_dependent_param(def));
        let resolved = self.choose_best_matching_candidate(name, arg_values, candidates, site)?;
        if let (Some(key), Some(def)) = (key, &resolved)
            && !value_dependent
            && (self.caches.fn_resolve_gen, self.types.routines().proto_generation()) == generation
        {
            self.caches.proto_winner_memo.insert(key, def.clone());
        }
        Ok(resolved)
    }
}
