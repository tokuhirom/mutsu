//! A method's effective `--> T` return spec: the declared spec with a role
//! pun's pseudo-types filled in, a type capture resolved and the name resolved
//! against the owner's package chain.
//!
//! Only the capture step reads the call's env. Every other step reads the
//! type registry and the package type aliases, so its result is remembered per
//! `(owner, spec)` and re-derived when either changes (#17331: Monad's type
//! hooks are `method maybe-type(--> Mu)`, and resolving that `Mu` cost ~3.3K
//! instructions on each call).

use super::*;

/// One `(owner, spec)` entry of
/// [`ResolutionCaches::method_return_spec_memo`]: the resolved spec and the
/// state it was resolved under. The alias table is held, not just compared by
/// address, so a later write to it copies the table and moves the address.
///
/// [`ResolutionCaches::method_return_spec_memo`]:
///     crate::runtime::resolution_caches::ResolutionCaches::method_return_spec_memo
pub(crate) struct MethodReturnSpecMemo {
    type_stamp: u64,
    aliases: std::sync::Arc<crate::runtime::PackageKeyed<String>>,
    resolved: String,
}

impl Interpreter {
    /// The package-qualified spelling (`Traced::Variable::Type::ASSIGN`) of a
    /// bare return spec that names a value of an enum declared in `owner`'s
    /// package or an enclosing one (#21484). A definite return is written
    /// where the routine is declared, so its bare enum value means the
    /// declaring package's, not one the caller sees: resolving it by the bare
    /// key reached the caller's enum, or nothing when several loaded modules
    /// declare the key (Trait::Traced's `Traced::Variable`, `Traced::Stash`
    /// and `Traced::Attribute` each have an `ASSIGN`), and the routine
    /// answered its body's `Nil`. `None` for any other spec.
    // Cost: O(1) unless `spec` is a bare uppercase word that names no type;
    // then O(d * e), d = the owner's package depth, e = declared enums.
    pub(crate) fn package_enum_value_spec(&self, owner: &str, spec: &str) -> Option<String> {
        if !spec.starts_with(|c: char| c.is_ascii_uppercase())
            || !spec
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
            || crate::runtime::utils::is_known_type_constraint(spec)
            || self.types.registry().enum_types.is_empty()
            || self.has_type(spec)
        {
            return None;
        }
        let owner = Symbol::intern(owner);
        for pkg in crate::qualified::package_ancestors(owner) {
            if crate::qualified::is_global_package(pkg) {
                break;
            }
            let found = self
                .types
                .registry()
                .enum_types
                .iter()
                .find(|(name, variants)| {
                    crate::qualified::package_parent(Symbol::intern(name)) == Some(pkg)
                        && variants.iter().any(|(k, _)| k == spec)
                })
                .map(|(name, _)| name.clone());
            if let Some(name) = found {
                return Some(
                    crate::qualified::qualified(Symbol::intern(&name), Symbol::intern(spec))
                        .resolve()
                        .to_string(),
                );
            }
        }
        None
    }

    /// [`Self::method_effective_return_spec`] for the method compiled to
    /// `cc`, through its per-routine cache when its spec can name nothing an
    /// activation binds (ADR-21102 §2.1-§2.3, the method half). A fill also
    /// reads, in the method's own scope, the instance memo's type key for
    /// the resolved spec and whether it is a definite return, which
    /// [`Self::finalize_method_result`] then takes from the entry instead of
    /// re-reading the scope on every call.
    // Cost: O(|spec|) and one lock on a hit in the same generation and
    // owner; else as `method_effective_return_spec` plus the key's scope
    // reads.
    pub(super) fn method_effective_return_spec_in(
        &mut self,
        cc: &CompiledCode,
        owner_sym: Symbol,
        spec: &str,
    ) -> String {
        if !cc.return_spec_capture_free {
            return self.written_method_return_spec(cc, owner_sym, spec);
        }
        let generation = self.types.registry_write_generation();
        if let Some(entry) = cc.return_spec_cache.get(generation, owner_sym, spec) {
            // A resolution rule the cache does not know about shows up here
            // in a debug build instead of silently diverging.
            debug_assert_eq!(
                &*entry.resolved,
                self.written_method_return_spec(cc, owner_sym, spec)
                    .as_str(),
                "ADR-21102: cached return type of a capture-free method diverged"
            );
            return entry.resolved.to_string();
        }
        let resolved = self.written_method_return_spec(cc, owner_sym, spec);
        let memo_type = self.declared_type_memo_key(&resolved);
        let definite = self.is_definite_return_spec(&resolved);
        // Resolution or the key's admission may have written the registry:
        // the entry is only good for the generation it was computed in.
        if self.types.registry_write_generation() == generation {
            cc.return_spec_cache.set(crate::opcode::ReturnSpecEntry {
                generation,
                def_package: owner_sym,
                spec: spec.into(),
                resolved: resolved.as_str().into(),
                memo_type,
                definite,
            });
        }
        resolved
    }

    /// [`Self::method_effective_return_spec`], after the type the spec names
    /// where the method is declared (`CompiledCode::return_written_type`).
    // Cost: as `method_effective_return_spec`.
    fn written_method_return_spec(
        &mut self,
        cc: &CompiledCode,
        owner_sym: Symbol,
        spec: &str,
    ) -> String {
        cc.return_written_type
            .as_deref()
            .and_then(|written| self.written_type_spelling(written, spec))
            .unwrap_or_else(|| self.method_effective_return_spec(owner_sym.as_str(), spec))
    }

    /// The spec a method's return value is checked against (see the module
    /// docs). Must run while the callee env is still live: a `--> T` names a
    /// capture this call bound (#7984).
    // Cost: O(1) expected on a memo hit plus the capture probe; a miss is the
    // full resolution, O(d) in the owner's package depth d.
    pub(super) fn method_effective_return_spec(&mut self, owner_class: &str, spec: &str) -> String {
        // A definite return names a value, and both arms below hand such a
        // spec back unchanged; the literal spellings `is_definite_return_spec`
        // accepts before any registry probe (`--> Nil` above all) need neither
        // the capture probe nor the memo's key interning.
        if matches!(
            spec,
            "Nil" | "True" | "False" | "Empty" | "pi" | "IterationEnd"
        ) {
            return spec.to_string();
        }
        let punned = pun_pseudo_type(spec, owner_class);
        // The env-dependent step decides whether the memo applies at all: a
        // spec, or the base of a smileyed spec, that a capture of this call
        // may name takes the full resolution every time.
        let base = [":D", ":U", ":_"]
            .iter()
            .find_map(|smiley| punned.strip_suffix(smiley))
            .unwrap_or(&punned);
        let capture_free = !self.has_type_capture_binding(&punned)
            && !self.has_type_capture_binding(base)
            && self.try_resolved_type_capture_name(&punned).is_none();
        if !capture_free {
            // A definite return (`--> Empty`, `--> Nil`, `--> 42`) names a
            // value, never a type: resolving it first would turn the CORE
            // term `Empty` into any loaded `Foo::Empty` class (#9530).
            if self.is_definite_return_spec(spec) {
                return spec.to_string();
            }
            let captured = self.resolved_type_capture_name(&punned);
            return self.resolve_method_type_name(owner_class, &captured);
        }
        let key = (Symbol::intern(owner_class), Symbol::intern(spec));
        let type_stamp = self.types.registry().type_stamp();
        if let Some(memo) = self.caches.method_return_spec_memo.get(&key)
            && memo.type_stamp == type_stamp
            && std::sync::Arc::ptr_eq(&memo.aliases, &self.types.package_type_aliases)
        {
            return memo.resolved.clone();
        }
        // An enum value of the method's own package (`--> ASSIGN` for the
        // package's `enum Type <ASSIGN STORE>`) is that value, whatever enums
        // of the same key other loaded modules declare (#21484).
        if let Some(qualified) = self.package_enum_value_spec(owner_class, spec) {
            let memo = MethodReturnSpecMemo {
                type_stamp,
                aliases: std::sync::Arc::clone(&self.types.package_type_aliases),
                resolved: qualified.clone(),
            };
            self.caches.method_return_spec_memo.insert(key, memo);
            return qualified;
        }
        let resolved = if self.is_definite_return_spec(spec) {
            spec.to_string()
        } else {
            self.resolve_method_type_name(owner_class, &punned)
        };
        let memo = MethodReturnSpecMemo {
            type_stamp,
            aliases: std::sync::Arc::clone(&self.types.package_type_aliases),
            resolved: resolved.clone(),
        };
        self.caches.method_return_spec_memo.insert(key, memo);
        resolved
    }
}

/// A role method run on its own role (a pun) keeps `::?CLASS` / `::?ROLE` in
/// its return type, since only a consuming class resolves them at composition;
/// the pun is the role itself.
// Cost: O(len), len = the return spec's length.
fn pun_pseudo_type<'a>(spec: &'a str, owner: &str) -> std::borrow::Cow<'a, str> {
    if spec.contains("::?") {
        std::borrow::Cow::Owned(spec.replace("::?CLASS", owner).replace("::?ROLE", owner))
    } else {
        std::borrow::Cow::Borrowed(spec)
    }
}
