//! Whether the callee of a named call is a setting routine, asked for each
//! `abs(@a[0])`-shaped argument: a setting routine takes values, so the element
//! needs no container, and building the routine's code object to read a
//! signature it does not have cost more than the call.

use super::*;

/// The names whose code object carries a signature of its own
/// (`Interpreter::native_callable_sub`).
// Cost: O(|name|).
fn has_native_signature(name: &str) -> bool {
    matches!(
        name,
        "sleep" | "sleep-timer" | "sleep-until" | "now" | "time"
    )
}

impl Interpreter {
    /// Whether `&name` is the setting's own routine here: the tiers
    /// `resolve_code_var` asks before that answer, each by a probe that builds
    /// nothing. `false` means "not known"; the full resolution then answers.
    ///
    /// The caller has found no registered routine under `name`.
    // Cost: O(|name| + d + u), d = the environment's depth, u = the import
    // sets of the loaded units.
    pub(super) fn names_setting_routine(&mut self, name: &str, name_sym: Symbol) -> bool {
        if !crate::builtin_functions::is_builtin_function(name)
            || name.contains(':')
            || has_native_signature(name)
        {
            return false;
        }
        let shadowed = self.lexicals.our_table().core_routine_bound(name_sym)
            || self.any_import_binds(name_sym)
            || self.has_declared_function_cached_sym(name, name_sym)
            || self.has_proto_cached_sym(name, name_sym)
            || self.has_multi_candidates_cached_sym(name_sym)
            || self
                .env()
                .get_sym(crate::runtime::dispatch_key::amp_sym(name_sym))
                .is_some()
            || crate::runtime::dispatch_key::block_lexical_sub_lookup(name)
                .is_some_and(|key| self.env().get_block_sub_sym(key).is_some());
        #[cfg(debug_assertions)]
        if !shadowed {
            let resolved = loan_env!(self, resolve_code_var(name));
            assert!(
                !matches!(resolved.view(), ValueView::Sub(_)),
                "`&{name}` is a routine of the program, not the setting's"
            );
        }
        !shadowed
    }

    /// Whether some `use` of the program binds a routine `name`, in this scope
    /// or in another.
    // Cost: O(u), u = the import sets of the loaded units.
    fn any_import_binds(&self, name: Symbol) -> bool {
        let imports = self.module.lexical_imports.read();
        imports.sets.values().any(|set| set.contains_key(&name))
    }
}
