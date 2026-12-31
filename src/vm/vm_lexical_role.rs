//! Declaration-site identity for `my role` (ADR-0047 P1, #9894).
//!
//! A lexical role is stored in the registry under a mangled storage name,
//! `Name\u{0}<decl_id>`, exactly like a `my class` or a `my subset`. Two
//! same-named lexical roles in sibling scopes therefore never share a registry
//! entry, so a later declaration cannot replace an earlier one's methods for
//! type objects and mixins that escaped its block. The bare name is bound to
//! the storage name in the declaring scope's env and restored at scope exit.
use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Bind the source-facing names of a lexical role (`R`, and `Owner::R`
    /// inside a package) to its storage name for the rest of the declaring
    /// scope. `register_lexical_class` enrolls each binding in the block-exit
    /// restore, like a `my` variable.
    // Cost: O(n), n = name length.
    pub(super) fn bind_lexical_role_names(&mut self, storage: &str, qualified: &str, name: &str) {
        let short = crate::qualified::unqualified_part(Symbol::intern(qualified))
            .as_str()
            .to_string();
        let value = Value::package(Symbol::intern(storage));
        self.bind_lexical_type_keys(storage, &[qualified, name, short.as_str()]);
        // `MM::R` stays the role of `module MM` that a block's `my role R`
        // hides (#25414).
        let hides_package_type = qualified != short && self.has_type_direct(qualified);
        for bound in [qualified, name, short.as_str()] {
            if hides_package_type && bound == qualified {
                continue;
            }
            // Hand an enclosing same-named binding back when a branch/loop body
            // that declared this role exits (#10594).
            self.save_lexical_type_binding_for_scope_exit(bound);
            self.env_mut().insert(bound.to_string(), value.clone());
        }
        self.register_lexical_class(short.clone());
        if qualified != short {
            self.register_lexical_class(qualified.to_string());
        }
        if name != short && name != qualified {
            self.register_lexical_class(name.to_string());
        }
        self.types.mark_my_scoped_package_item(storage.to_string());
        self.bind_lexical_namespace(name);
    }

    /// `my class A::B` makes `A` a package of the declaring scope, where no
    /// `A` is in scope already.
    // Cost: O(d + n), d = packages the name spells, n = their total bytes.
    pub(super) fn bind_lexical_namespace(&mut self, name: &str) {
        let name = Symbol::intern(name);
        for parent in crate::qualified::package_ancestors(name).skip(1) {
            if crate::qualified::is_global_package(parent)
                || self.env().contains_key_sym(parent)
                || self.types.is_known_package(parent.as_str())
                || self.has_type(parent.as_str())
                || Self::is_builtin_type(parent.as_str())
                || crate::core_type_names::contains(parent.as_str())
            {
                continue;
            }
            self.save_lexical_type_binding_for_scope_exit(parent.as_str());
            if let Some(set) = self.lexicals.block_declared_vars.last_mut() {
                set.insert(parent);
            }
            self.env_mut().insert_sym(parent, Value::package(parent));
        }
    }

    /// Bind the lexical type stored as `storage` under each of `names` in the
    /// type-only key space (`lexical_type_key`), scoped like the bare binding.
    // Cost: O(k), k = names.
    pub(super) fn bind_lexical_type_keys(&mut self, storage: &str, names: &[&str]) {
        let value = Value::package(Symbol::intern(storage));
        for name in names {
            // A package-qualified key would pass for a package symbol and
            // escape the declaring block (`Sto::Client` outside `module Sto`),
            // so only unqualified spellings get a type-only key.
            if crate::qualified::is_qualified_str(name) {
                continue;
            }
            let key = crate::term_names::lexical_type_key(name);
            self.save_lexical_type_binding_for_scope_exit(&key);
            if let Some(set) = self.lexicals.block_declared_vars.last_mut() {
                set.insert(Symbol::intern(&key));
            }
            self.env_mut().insert(key, value.clone());
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// The registry key a role declaration registers under, and whether it is
    /// a mangled lexical storage name.
    ///
    /// A later declaration of the same name in the SAME scope is a further
    /// candidate of the same role group (`my role R[$x] { }; my role R[$x, $y]
    /// { }`) or the completion of a stub (`my role R { ... }`), so it reuses
    /// that declaration's storage name instead of minting its own.
    /// `lexical_decl_id` is the declaration's id, 0 for one that is not `my`.
    /// `bound` is the storage name the declared name reads as where the
    /// declaration runs: a `do` block opens no declaration frame, so the
    /// record of a role whose block ended is told by its restored binding
    /// (#23723). It is `None` for the first role of the name that a block or a
    /// routine declares, which never joins an outer one.
    ///
    /// A compound name the source wrote (`my role Entry::Handler`) is left
    /// unmangled: it is also reached by its package-qualified spelling
    /// (`TAP::Entry::Handler`), which a mangled key cannot answer. `name` may
    /// arrive pre-qualified by the compiler (`role R1` in `unit module M` is
    /// `M::R1`), so only `has_source_compound_name` or a `::` outside the
    /// current package's prefix counts as written.
    // Cost: O(s + n), s = declarations recorded in the innermost scope frame,
    // n = name length.
    pub(super) fn lexical_role_storage_name(
        &mut self,
        name: &str,
        qualified: &str,
        current_package: &str,
        has_source_compound_name: bool,
        lexical_decl_id: u64,
        bound: Option<Symbol>,
    ) -> (String, bool) {
        if let Some(storage) = self
            .lexical_role_continuation(qualified)
            .filter(|storage| bound.is_some_and(|bound| bound.as_str() == storage))
        {
            return (storage, true);
        }
        // A `my role R { }` completes a package-scoped stub `role R { ... }`
        // of the same package, as a `my class` completes a class stub
        // (Build::Graph's `role Plugin { ... }` / `my role Plugin`, #21778).
        if lexical_decl_id != 0
            && self
                .registry()
                .roles
                .get(qualified)
                .is_some_and(|existing| existing.is_stub_role)
        {
            return (qualified.to_string(), false);
        }
        let written_compound = has_source_compound_name
            || (crate::qualified::is_qualified(Symbol::intern(name))
                && !crate::qualified::is_inside_package(
                    Symbol::intern(name),
                    Symbol::intern(current_package),
                ));
        if lexical_decl_id == 0 || written_compound {
            return (qualified.to_string(), false);
        }
        let storage = format!("{qualified}\u{0}{lexical_decl_id}");
        self.record_lexical_class_pending(qualified.to_string(), storage.clone());
        (storage, true)
    }
}
