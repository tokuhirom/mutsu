//! The sole writer of a multi candidate's routine-registry keys.
//!
//! Both ordinary declaration selection and a guarded precompiled effect
//! construct a fresh `FunctionDef`, then install it through this method. The
//! key strategy, CHECK replacement, global MAIN scoping and cache eviction
//! therefore cannot drift between those paths.

use super::*;

impl Interpreter {
    /// Install one multi candidate and return precisely the keys it wrote.
    // Cost: O(p + k), p = signature parameters, k = candidate keys.
    pub(crate) fn install_multi_candidate(&mut self, name: &str, def: &FunctionDef) -> Vec<Symbol> {
        let shape = super::registration_multi_key::multi_candidate_key_shape(&def.params, &def.param_defs);
        let arity = shape.arity;
        let type_sig = shape.types;
        let has_types = shape.has_types;
        // An operator synonym extends the same family through both names.
        let mut targets = vec![name.to_string()];
        if let Some(canonical) = self.operator_alias_target(name) {
            targets.push(canonical);
        }
        let mut installed = Vec::new();
        for reg_name in targets {
            if has_types {
                let typed_fq = format!(
                    "{}::{}/{}:{}",
                    self.current_package(),
                    reg_name,
                    arity,
                    type_sig.join(",")
                );
                installed.extend(self.insert_multi_overload(&typed_fq, def.clone()));
            }
            let fq = format!("{}::{}/{}", self.current_package(), reg_name, arity);
            if !has_types || reg_name == "trait_mod:<is>" {
                installed.extend(self.insert_multi_overload(&fq, def.clone()));
            } else {
                let fq_sym = Symbol::intern(&fq);
                let mut redeclared = self.dispatch.rewritten_unit_candidates.take();
                match self.routines_mut().functions_mut().entry(fq_sym) {
                    std::collections::hash_map::Entry::Vacant(entry) => {
                        entry.insert(Arc::new(def.clone()));
                        installed.push(fq_sym);
                        if let Some(keys) = redeclared.as_mut() {
                            keys.insert(fq_sym);
                        }
                    }
                    // A CHECK-rewritten copy replaces this unit's candidate.
                    std::collections::hash_map::Entry::Occupied(mut existing)
                        if existing.get().package == def.package
                            && redeclared.as_mut().is_some_and(|keys| keys.insert(fq_sym)) =>
                    {
                        existing.insert(Arc::new(def.clone()));
                        installed.push(fq_sym);
                    }
                    std::collections::hash_map::Entry::Occupied(_) => {}
                }
                self.dispatch.rewritten_unit_candidates = redeclared;
                self.invalidate_fn_resolution_for_keys([Symbol::intern(&fq)]);
            }
        }
        if crate::qualified::is_global_package(self.current_package_sym()) {
            self.scope_main_family_if_contested(name, def.source_file.as_deref());
        }
        installed
    }
}
