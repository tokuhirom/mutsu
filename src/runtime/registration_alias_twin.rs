//! Retire a multi candidate's hoisted, alias-spelled twin.
//!
//! A compiled mainline registers each `multi` declaration twice: in its hoist
//! prologue and again in source order. The hoist pass runs before a
//! `constant` alias in the signature is assigned, so it keys the candidate by
//! the written spelling (`postcircumfix:<[ ]>/2:CArray:D,Any` under upstream
//! NativeCall's `my constant CArray = NativeCall::Types::CArray`). The
//! in-sequence pass resolves the alias (`signature_type_canon`) and installs
//! the candidate under the aliased type's key. Both keys differ, so the
//! hoisted twin stayed registered next to the resolved candidate: the family
//! listed the declaration twice (`&f.candidates` had one candidate too many)
//! and dispatch kept choosing the alias-spelled twin, whose every bind
//! resolved the alias again through the term and env walk, in whatever scope
//! the call happened to bind in.

use super::*;

impl Interpreter {
    /// Remove every registry key of `name` that holds the hoisted twin of the
    /// candidate just installed under `installed` with alias-resolved
    /// parameter types: the same declaration (package, name, source file and
    /// body), whose parameter spellings each resolve to the installed ones.
    /// The keys include the export aliases, which share the base name.
    /// `hoisted_body` is the hoisted twin's body fingerprint when the compiler
    /// resolved the alias (#21926): that fingerprint hashes the unresolved
    /// parameter types, so it differs from the installed candidate's.
    // Cost: O(k * p), k = registry keys sharing `name`'s base name, p = the
    // candidate's parameters.
    pub(crate) fn retire_alias_spelled_multi_twin(
        &mut self,
        name: &str,
        installed: &[Symbol],
        hoisted_body: Option<u64>,
    ) {
        let Some(first) = installed.first() else {
            return;
        };
        let Some(new_def) = self.types.routines().functions.get(first).cloned() else {
            return;
        };
        let keys = self.fn_keys_for_base(name);
        let stale: Vec<Symbol> = {
            let routines = self.types.routines();
            keys.iter()
                .filter(|key| !installed.contains(key))
                .filter(|key| {
                    routines
                        .functions
                        .get(key)
                        .is_some_and(|def| self.is_alias_spelled_twin(def, &new_def, hoisted_body))
                })
                .copied()
                .collect()
        };
        if stale.is_empty() {
            return;
        }
        {
            let mut routines = self.types.routines_mut();
            let functions = routines.functions_mut();
            for key in &stale {
                functions.remove(key);
            }
        }
        // Every removed key reduces to `name`'s base name (see
        // `install_export_aliases`), so this one key evicts them all.
        self.invalidate_fn_resolution_for_keys([Symbol::intern(name)]);
    }

    /// Whether `old` is `new`'s declaration as the hoist pass registered it:
    /// identical but for parameter types the in-sequence pass resolved
    /// through a `constant` alias.
    // Cost: O(p), p = parameters, each one alias resolution when it differs.
    fn is_alias_spelled_twin(
        &self,
        old: &FunctionDef,
        new: &FunctionDef,
        hoisted_body: Option<u64>,
    ) -> bool {
        let old_body = old.body_fingerprint();
        if old.package != new.package
            || old.name != new.name
            || old.source_file != new.source_file
            || old.param_defs.len() != new.param_defs.len()
            || (old_body != new.body_fingerprint() && Some(old_body) != hoisted_body)
        {
            return false;
        }
        let mut renamed = false;
        for (o, n) in old.param_defs.iter().zip(new.param_defs.iter()) {
            if o.name != n.name || o.named != n.named || o.slurpy != n.slurpy {
                return false;
            }
            match (o.type_constraint.as_deref(), n.type_constraint.as_deref()) {
                (a, b) if a == b => {}
                (Some(a), Some(b)) => {
                    let Some(target) = self.declared_type_alias_target(a) else {
                        return false;
                    };
                    // The compiler names a compound-named class the package
                    // declares by its registered key (`P::In::K` for
                    // `my constant T = In::K` in `package P`, #21818), where
                    // the alias itself resolves to the spelling `In::K`.
                    if target != b
                        && crate::qualified::qualified_text(new.package.as_str(), &target).as_str()
                            != b
                    {
                        return false;
                    }
                    renamed = true;
                }
                _ => return false,
            }
        }
        renamed
    }
}
