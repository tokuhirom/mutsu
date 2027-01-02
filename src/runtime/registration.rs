use crate::value::LiteralValueExt;
use super::*;
use super::builtin_role_multis::role_supplies_multi;
use crate::symbol::Symbol;

impl Interpreter {












    fn inherited_matching_method_count(
        &mut self,
        class_name: &str,
        method_name: &str,
        required: &MethodDef,
    ) -> usize {
        let mut count = 0usize;
        let mro = self.types.class_mro(class_name);
        for parent in mro.iter().skip(1) {
            // No user-code re-entry in this loop body (only static helpers), so a
            // let-bound guard is safe.
            let registry = self.types.registry();
            let Some(defs) = registry.user_method_overloads(parent.as_str(), method_name) else {
                continue;
            };
            for def in &defs {
                if is_stub_method_def(def) {
                    continue;
                }
                if method_signatures_match(required, def) {
                    count += 1;
                }
            }
        }
        count
    }

    /// True when any class in the MRO above `class_name` provides a concrete
    /// (non-stub) method of this name, regardless of signature — rakudo's
    /// name-based satisfaction of role requirements, applied to inheritance.
    fn inherited_any_concrete_method(&mut self, class_name: &str, method_name: &str) -> bool {
        let mro = self.types.class_mro(class_name);
        for parent in mro.iter().skip(1) {
            let registry = self.types.registry();
            // A role is no parent class, though a core one is listed here.
            if registry.roles.contains_key(parent.as_str())
                && !registry.classes.contains_key(parent.as_str())
            {
                continue;
            }
            // A core parent that does the role implements what the role asks
            // for (`class C is Promise does Awaitable`).
            let core_roles = crate::builtin_types::catalog::builtin_type_info(parent.as_str())
                .map_or(&[][..], |info| info.roles);
            if core_roles.iter().any(|role| {
                registry
                    .roles
                    .get(*role)
                    .is_some_and(|role| role.methods.contains_key(method_name))
            }) {
                return true;
            }
            // A built-in parent (the `Attribute` an `$attr does R` mixin type
            // inherits from) implements the method with a native row.
            if !registry.classes.contains_key(parent.as_str())
                && !crate::sym_in!(*parent, "Any" | "Mu")
                && crate::builtins::method_introspection::native_method_row_exists(
                    parent.as_str(),
                    method_name,
                )
            {
                return true;
            }
            let Some(defs) = registry.user_method_overloads(parent.as_str(), method_name) else {
                continue;
            };
            // A stub the parent class itself declares (`method m {...}`, not one
            // composed in from a role) also satisfies the requirement by name:
            // rakudo composes `class C is P does R` when `P` stubs `R`'s method
            // (W3C::DOM's t/basic.t).
            if defs
                .iter()
                .filter(|def| !def.is_private)
                .any(|def| !is_stub_method_def(def) || def.role_origin.is_none())
            {
                return true;
            }
        }
        false
    }

    /// Whether `class_name` declares or inherits a `token`/`regex`/`rule`
    /// (or a proto one), or a `proto method`, named `method_name`.
    // Cost: O(m), m = the class's MRO length.
    fn class_has_regex_or_proto_method(&mut self, class_name: &str, method_name: &str) -> bool {
        let key =
            crate::qualified::qualified(Symbol::intern(class_name), Symbol::intern(method_name))
                .resolve();
        self.resolve_token_defs(&key).is_some()
            || self.has_proto_token(&key)
            || self.lookup_proto_method(class_name, method_name).is_some()
    }

    fn accessor_matches_stub(
        &mut self,
        class_name: &str,
        method_name: &str,
        required: &MethodDef,
    ) -> bool {
        // A non-multi stub is satisfied by name, like the other by-name
        // branches in `resolve_class_stub_requirements` -- its positional
        // signature is advisory, not enforced (#9758). Only a multi stub
        // still requires the accessor to be nullary, matching rakudo's
        // per-candidate signature enforcement for stubbed multis.
        if required.is_multi && !stub_is_nullary(required) {
            return false;
        }
        self.types.collect_class_attributes(class_name)
            .iter()
            .any(|a| a.is_public && a.name == method_name)
    }

    /// Take the `only` methods that `class_name`'s `proto method` hides out of
    /// its candidates: a type's own `proto` is a method of that name, so a
    /// role the type composes does not supply its own (#23362). A proto that
    /// came from a role hides those of the roles that role composes; one of an
    /// unrelated role stays, and is refused as a conflict.
    // Cost: O(c + a), c = candidates of the method, a = roles composed by the
    // proto's role; O(1) without a proto.
    fn drop_only_methods_under_proto(&mut self, class_name: &str, method_name: &str) {
        let Some(proto) = self.types.registry().method_entry_proto(class_name, method_name) else {
            return;
        };
        let declarer = proto.package.as_str();
        let hidden = (declarer != class_name).then(|| self.types.role_ancestor_names(declarer));
        self.types.registry_mut().retain_user_methods(
            Symbol::intern(class_name),
            Symbol::intern(method_name),
            |def| {
                let origin = def.original_role.as_deref().or(def.role_origin.as_deref());
                let hides = origin.is_some_and(|origin| {
                    let base = origin.split_once('[').map_or(origin, |(base, _)| base);
                    hidden
                        .as_ref()
                        .is_none_or(|roles| roles.iter().any(|role| role == base))
                });
                def.is_multi || def.is_private || !hides
            },
        );
    }

    pub(super) fn resolve_class_stub_requirements(
        &mut self,
        class_name: &str,
    ) -> Result<(), RuntimeError> {
        // ADR-0019 F4c-9b: the registry's `method_entries` table is the sole
        // store now, so this function reads/writes it directly instead of an
        // in-flight `ClassDef` parameter.
        let mut method_names: Vec<String> = self
            .types.registry()
            .owner_method_names(class_name)
            .iter()
            .map(Symbol::resolve)
            .collect();
        // Which of several missing methods is reported: a role's own before
        // those of the roles it composes.
        method_names.sort_by_cached_key(|name| {
            self.types
                .registry()
                .user_method_overloads(class_name, name)
                .is_some_and(|defs| {
                    defs.iter()
                        .any(|def| def.original_role.is_some() && def.original_role != def.role_origin)
                })
        });
        let composed = self.types.class_composed_roles(class_name).unwrap_or_default();
        for method_name in method_names {
            self.drop_only_methods_under_proto(class_name, &method_name);
            let Some(all_defs) = self
                .types.registry()
                .user_method_overloads(class_name, &method_name)
            else {
                continue;
            };
            let mut stubs = Vec::new();
            let mut concrete = Vec::new();
            for def in all_defs {
                // Only a stub that came FROM A COMPOSED ROLE is a required method
                // the class must implement. A stub declared directly in the class
                // body (`class A { method foo {...} }`, role_origin == None) is an
                // abstract method: the class definition succeeds and the stub stays
                // a callable method that dies ("Stub code executed") only if invoked
                // — it must NOT raise X::Role::Composition::Unimplemented. So keep
                // class-direct stubs as concrete; only role-origin stubs are
                // requirements.
                //
                // A PRIVATE stub (`method !foo { ... }`) is also never a
                // requirement, for a different reason: private methods are not
                // virtual in Raku — `self!foo` always resolves to the *role's
                // own* `!foo`, never to a composing class's method of the same
                // name, so there is no such thing as a class "implementing" a
                // role's private stub. Rakudo raises no composition error for
                // one (verified against `raku`); it only dies with "Stub code
                // executed" if the role's own body ever calls it. Math::Matrix
                // (real ecosystem dist backing #8806) relies on this: its
                // `Math::Matrix::Util` role stubs a `!clone-rows` that the
                // class never implements and the role body never calls.
                if is_stub_method_def(&def) && def.role_origin.is_some() && !def.is_private {
                    stubs.push(def);
                } else {
                    concrete.push(def);
                }
            }
            // A method can reach the class through multiple composition paths (a
            // diamond: `class does Selector` where `Selector does DBIConn`, and
            // DBIConn's method is also pulled in directly). The *same* underlying
            // definition then appears several times, each tagged with a different
            // intermediate `role_origin`. `dedup_method_candidates` collapses those
            // by the shared body `Arc` pointer + positional signature, so a
            // diamond-shared method counts once -- while genuinely distinct
            // same-named methods from different roles still collide.
            dedup_method_candidates(&mut stubs);
            dedup_method_candidates(&mut concrete);
            let mixes_only_and_multi = |is_private: bool| {
                let mut family = concrete
                    .iter()
                    .filter(|def| def.is_private == is_private && def.delegation.is_none());
                let first = family.next().map(|def| def.is_multi);
                family.any(|def| Some(def.is_multi) != first)
            };
            if concrete.iter().any(|def| def.role_origin.is_some())
                && (mixes_only_and_multi(false) || mixes_only_and_multi(true))
            {
                return Err(RuntimeError::typed_msg(
                    "X::Comp::AdHoc",
                    crate::runtime::types::only_and_multi_message(&method_name, class_name),
                ));
            }
            // Nor beside the candidates a built-in role supplies.
            if concrete.iter().any(|def| {
                !def.is_multi && !def.is_private && !def.is_submethod && def.delegation.is_none()
            }) && composed
                .iter()
                .any(|role| role_supplies_multi(role, &method_name))
            {
                return Err(RuntimeError::typed_msg(
                    "X::Comp::AdHoc",
                    crate::runtime::types::only_and_multi_message(&method_name, class_name),
                ));
            }
            if !stubs.is_empty() {
                for required in &stubs {
                    let matching: Vec<&MethodDef> = concrete
                        .iter()
                        .filter(|candidate| {
                            // `!a` is another method than the required `a`.
                            !candidate.is_private
                                // A required `multi` wants a `multi`.
                                && (!required.is_multi || candidate.is_multi)
                                && method_signatures_match(required, candidate)
                        })
                        .collect();
                    let local_matches = matching.len();
                    // More than one implementation is judged as any other
                    // conflict (`detect_unresolved_role_method_conflicts`).
                    if local_matches == 0 {
                        // rakudo satisfies a role's required NON-MULTI method by
                        // NAME — the stub's signature is advisory, not enforced
                        // (`method f()` satisfies a stub `f(Int $x, Str $y -->
                        // Str)`). So any concrete same-named method in this class
                        // satisfies the requirement even when no candidate matches
                        // the stub's positional signature. Cro::HTTP::BodySerializers
                        // relies on this: the class implements the Cro::Core stub
                        // `serialize(Cro::Message, $body)` with a proto/multi set
                        // typed at the narrower Cro::HTTP::Message. A stubbed
                        // *multi* keeps per-candidate signature enforcement —
                        // `multi method a(Int) { ... }` is NOT satisfied by
                        // `multi method a(Str)` (S14-roles/stubs.t "Interface
                        // contract enforced on stubbed multi"). The exact-signature
                        // `matching` above still drives the multiple-candidates
                        // conflict check, unchanged.
                        if !required.is_multi && concrete.iter().any(|def| !def.is_private) {
                            continue;
                        }
                        // A required `multi` is not satisfied by an inherited
                        // method or an accessor.
                        if required.is_multi {
                            return Err(crate::runtime::types::unimplemented_multi_error(
                                &method_name,
                                class_name,
                                required,
                            ));
                        }
                        let inherited_matches = self.inherited_matching_method_count(
                            class_name,
                            &method_name,
                            required,
                        );
                        let accessor_match = usize::from(self.accessor_matches_stub(
                            class_name,
                            &method_name,
                            required,
                        ));
                        // An explicit method of the accessor's name (own or inherited)
                        // replaces the generated accessor, so it is one candidate,
                        // not two (PDF::Content::Font::Enc::Type1 has both
                        // `has %.charset` and `multi method charset`).
                        let total = if inherited_matches > 0 {
                            inherited_matches
                        } else {
                            accessor_match
                        };
                        if total == 0 && is_universal_object_method(&method_name) {
                            // A role requirement is satisfied by NAME, and every
                            // object inherits a set of methods from `Mu`/`Any`
                            // (`new`, `bless`, `clone`, `gist`, `defined`, ...).
                            // rakudo composes fine when a role stub `method new
                            // {...}` is "implemented" only by the inherited
                            // `Mu.new`; the class need not redefine it. (Real
                            // dist: Tree::Binary::PrettyTree provides only
                            // `submethod BUILD`, relying on `Mu.new` to satisfy
                            // `Renderer`'s `method new {...}` requirement.)
                            continue;
                        }
                        if total == 0 {
                            // Same name-based rule for inherited methods: a parent
                            // class's concrete method of this name satisfies a
                            // NON-MULTI stub even when its signature differs.
                            if !required.is_multi
                                && self.inherited_any_concrete_method(class_name, &method_name)
                            {
                                continue;
                            }
                            // A grammar's `token`/`regex`/`rule` and a `proto
                            // method` are methods too, but live outside the
                            // candidate table (`token_defs`, `MethodEntry.proto`):
                            // an own or inherited one satisfies the stub by name
                            // exactly like a concrete method. CSS::Module's
                            // grammars and actions implement their
                            // `Gen::External` role's `method number (|) {...}`
                            // with a `token number` / `proto method length {*}`.
                            if !required.is_multi
                                && self.class_has_regex_or_proto_method(class_name, &method_name)
                            {
                                continue;
                            }
                            // rakudo: "Method 'o' must be implemented by A
                            // because it is required by roles: C1, R1." — an
                            // X::Comp-flavored compile error naming every role
                            // that requires the method.
                            let mut role_names: Vec<String> = self
                                .types.registry()
                                .user_method_overloads(class_name, &method_name)
                                .map(|defs| {
                                    defs.iter()
                                        .filter(|d| {
                                            is_stub_method_def(d) && d.role_origin.is_some()
                                        })
                                        .filter_map(|d| d.role_origin.clone())
                                        .collect()
                                })
                                .unwrap_or_default();
                            role_names.sort();
                            role_names.dedup();
                            // Names as the program sees them, without the
                            // declaration-site key of a lexical class or role.
                            let class_display =
                                crate::value::user_facing_type_name(class_name).into_owned();
                            let role_names: Vec<String> = role_names
                                .iter()
                                .map(|r| crate::value::user_facing_type_name(r).into_owned())
                                .collect();
                            return Err(RuntimeError::typed_msg(
                                "X::Comp::AdHoc",
                                format!(
                                    "Method '{}' must be implemented by {} because it is required by roles: {}.",
                                    method_name,
                                    class_display,
                                    role_names.join(", ")
                                ),
                            ));
                        }
                        // An inherited multi family (several candidates under one
                        // name) satisfies a NON-MULTI stub by name, as one inherited
                        // method does: rakudo only asks that `find_method` locates
                        // something (PDF::Native's `COSType` stub `method delegate
                        // {...}` against `_Node`'s `:D:`/`:U:` multi pair).
                        if total > 1 && !required.is_multi {
                            continue;
                        }
                        if total > 1 {
                            return Err(RuntimeError::new(format!(
                                "X::Role::Composition::Conflict: multiple inherited candidates for required method '{}'",
                                method_name
                            )));
                        }
                    }
                }
            }
            // When a class provides a multi candidate matching a role candidate,
            // the class version takes priority — remove the role duplicate.
            let class_methods: Vec<MethodDef> = concrete
                .iter()
                .filter(|m| m.role_origin.is_none())
                .cloned()
                .collect();
            if !class_methods.is_empty() {
                concrete.retain(|m| {
                    if m.role_origin.is_none() {
                        return true; // keep class methods
                    }
                    // Keep role method only if no class method has matching
                    // signature -- including the invocant's own type, so a
                    // role's `:U:`-invocant candidate is not mistaken for a
                    // duplicate of the class's `:D:`-invocant one (#8119).
                    !class_methods
                        .iter()
                        .any(|cm| method_signatures_match_with_invocant(m, cm))
                });
            }
            // A child role's same-signature multi replaces the inherited
            // candidate from its role parent. Remove that shadowed copy before
            // dispatch, not only from conflict detection, so the child method
            // wins at runtime as it does in Rakudo.
            let role_candidates = concrete.clone();
            concrete.retain(|candidate| {
                !candidate.is_multi
                    || candidate.role_origin.is_none()
                    || !self.role_method_is_shadowed(class_name, candidate, &role_candidates)
            });
            // ADR-0019 F4c-3: dual-write, see class_body_method_decl's own
            // comment in registration_class_body_method.rs. Safe even though
            // this loop can still return `Err` on a later `method_name`
            // (ADR-0019 F4c-9b: the registry is now the sole store, so there
            // is no `class_def` straggler to worry about): `finalize_class_
            // registration`'s only caller rolls back via `ClassRegSnapshot::
            // restore`, which always restores the full pre-attempt row set
            // for this owner via `restore_user_method_rows` -- self-
            // sufficient repair of any partial state a failed attempt left
            // behind, needing no `class_def`-derived re-sync.
            let owner = Symbol::intern(class_name);
            if concrete.is_empty() {
                if stubs.is_empty() {
                    continue; // nothing changed, skip update
                }
                self.types.registry_mut()
                    .remove_user_methods(owner, Symbol::intern(&method_name));
            } else {
                self.types.registry_mut()
                    .set_user_methods(owner, Symbol::intern(&method_name), concrete);
            }
        }
        Ok(())
    }

    /// Resolve a (possibly short) class name written in source — the owner of
    /// a qualified private call (`$o!Owner::meth`), or a `trusts` target — to
    /// its canonical registered form. Walks `context_class`'s enclosing
    /// package chain first (mirroring ordinary bareword type resolution: a
    /// name written inside `module Outer::Inner { class Renderer {...} }`
    /// resolves relative to `Outer::Inner`), then falls back to a direct
    /// global lookup for an already-qualified or genuine top-level name.
    /// Returns `short` unchanged when nothing resolves — an unresolvable
    /// name should still fail the caller's check rather than be silently
    /// accepted.
    pub(super) fn resolve_private_class_name(&self, context_class: &str, short: &str) -> String {
        // A lexical class (`my class Jar::Cookie { ... }`) registers under a
        // mangled storage name (ADR-0047 P1: `Foo\u{0}<decl-id>`) while `env`
        // binds the name written in source to it -- the same alias ordinary
        // bareword/qualified-method resolution follows. Without this, a
        // qualified private call whose owner is a lexical class (`trusts` /
        // `$o!Owner::meth`) canonicalizes to the dead bare name, which is
        // never a key in `class_trusts`, so the owner's `trusts` never
        // matches and every such call is wrongly denied.
        let remapped = self.lexical_env_remap_name(short);
        if remapped != short {
            return remapped;
        }
        let via_chain = self.resolve_type_name_for_owner(context_class, short.to_string());
        if via_chain != short {
            return via_chain;
        }
        if self.has_type_direct(short) {
            return short.to_string();
        }
        // Last resort: a type alias (`constant CUS = Outer; ... $o!CUS::meth`)
        // binds the written name to the aliased type object in the lexical
        // env; follow it when it names a registered type.
        // An `our constant` in a class body lives under the class-scoped key,
        // so look under the calling package and under the lexical `self`'s
        // class (the calling package can be an enclosing class).
        let self_value = self.frame_invocant();
        let self_class = match self_value.as_ref().map(Value::view) {
            Some(ValueView::Instance { class_name, .. }) => Some(class_name.resolve()),
            _ => None,
        };
        let scoped: Vec<_> = std::iter::once(context_class)
            .chain(self_class.as_deref())
            .map(|ctx| crate::qualified::qualified_text(ctx, short))
            .collect();
        let aliased_type = |value: Option<Value>| match value.as_ref().map(Value::view) {
            Some(ValueView::Package(p)) => {
                let aliased = p.resolve();
                (aliased != short && self.has_type_direct(&aliased)).then_some(aliased)
            }
            _ => None,
        };
        for key in std::iter::once(short).chain(scoped.iter().map(|k| k.as_str())) {
            if let Some(aliased) = aliased_type(self.env().get(key).cloned())
                .or_else(|| aliased_type(self.get_our_var(key)))
            {
                return aliased;
            }
        }
        // A class body's sigil-less constant is that class's static, stored
        // under its term key: in the live env while the body runs, then in
        // the class's `package_lexicals` (#21956), which a method of a class
        // nested in a module reads once the body has ended.
        let term_key = crate::term_names::term_key(short);
        if let Some(aliased) = aliased_type(self.env().get(&term_key).cloned()) {
            return aliased;
        }
        let package_lexicals = self.lexicals.package_lexicals.read();
        for ctx in std::iter::once(context_class).chain(self_class.as_deref()) {
            if let Some(aliased) = aliased_type(
                package_lexicals
                    .get(ctx)
                    .and_then(|lexicals| lexicals.get(term_key.as_str()))
                    .cloned(),
            ) {
                return aliased;
            }
        }
        via_chain
    }

    /// Whether `caller_class` may access a private method whose owner is
    /// already the *canonical* registered class name `canonical_owner`
    /// (e.g. the owner resolved from a matched method, or a name already run
    /// through `resolve_private_class_name`): either they are the same
    /// class, or `canonical_owner` declared `trusts` on `caller_class`. Each
    /// `trusts` entry is itself canonicalized against `canonical_owner`'s
    /// package chain before comparing, so `trusts B;` written inside a
    /// `module` matches the module-qualified `B`, not just the literal
    /// source text `"B"`.
    pub(super) fn private_owner_trusts_caller(
        &self,
        caller_class: Option<&str>,
        canonical_owner: &str,
    ) -> bool {
        let Some(caller_class) = caller_class else {
            return false;
        };
        // The code of a role runs as the role and as its pun
        // (`R\0pun<id>`), which is the same type.
        if canonical_owner == caller_class
            || super::role_plain_pun::plain_role_pun_source(canonical_owner) == Some(caller_class)
        {
            return true;
        }
        let registry = self.types.registry();
        let trusts_caller = |owner: &str, trusted: &Vec<String>| {
            trusted.iter().any(|t| t == caller_class)
                || trusted
                    .iter()
                    .any(|t| self.resolve_private_class_name(owner, t) == caller_class)
        };
        if let Some(trusted) = registry.class_trusts.get(canonical_owner) {
            return trusts_caller(canonical_owner, trusted);
        }
        // A `my class` of a module file is also visible under its plain
        // qualified name, which is what the call site resolves; its `trusts`
        // list is keyed by the mangled storage name (`Foo\u{0}<decl-id>`).
        registry.class_trusts.iter().any(|(owner, trusted)| {
            owner.contains('\u{0}')
                && crate::value::user_facing_type_name(owner) == canonical_owner
                && trusts_caller(owner, trusted)
        })
    }

    /// Resolve a qualified private call's source-written owner
    /// (`$o!Owner::meth`) to its canonical registered class relative to
    /// `caller_class`'s package chain, then check whether that owner trusts
    /// the caller. Returns `(canonical_owner, trusted)` — callers should
    /// report the canonical name in a permission-denied error, not the raw
    /// short name that was written in source.
    pub(super) fn resolve_and_check_private_owner(
        &self,
        caller_class: Option<&str>,
        owner_class: &str,
    ) -> (String, bool) {
        self.resolve_and_check_private_owner_on(caller_class, owner_class, None)
    }

    /// [`Self::resolve_and_check_private_owner`] with the invocant's own class
    /// available as a second resolution source.
    ///
    /// The lexical resolution above is right for a top-level or `our`-scoped
    /// class, but blind to a `my class` declared inside ANOTHER class's body:
    ///
    /// ```raku
    /// class A {
    ///     my class B { trusts A; method !p() { ... } }
    ///     method go { B.new()!B::p() }
    /// }
    /// ```
    ///
    /// `B` registers under the mangled lexical storage name
    /// `A::B\u{0}<decl-id>` (ADR-0047 P1), and by the time `A.go` runs the bare
    /// name `B` is no longer bound in the env `resolve_private_class_name`
    /// consults, so the owner canonicalized to the dead bare name `B` — never a
    /// key in `class_trusts`, so `B`'s own `trusts A` never matched and every
    /// such call was wrongly denied.
    ///
    /// The invocant settles it: `Owner` has to name a type in the invocant's
    /// own MRO for `$o!Owner::meth` to resolve at all. So when the lexically
    /// resolved name is absent from that MRO, match the name as written
    /// against each MRO entry's user-facing spelling (mangling stripped),
    /// accepting a full-name match or a trailing `::Owner` segment.
    pub(super) fn resolve_and_check_private_owner_on(
        &self,
        caller_class: Option<&str>,
        owner_class: &str,
        invocant_class: Option<&str>,
    ) -> (String, bool) {
        let mut canonical_owner = match caller_class {
            Some(c) => self.resolve_private_class_name(c, owner_class),
            None => owner_class.to_string(),
        };
        if let Some(invocant_class) = invocant_class
            && let Some(mro) = self.types.registry().class_mro_cached(invocant_class)
        {
            let mro: Vec<String> = mro.iter().map(crate::symbol::Symbol::resolve).collect();
            if !mro.contains(&canonical_owner) {
                let suffix = format!("::{owner_class}");
                if let Some(found) = mro.iter().find(|entry| {
                    let shown = crate::value::user_facing_type_name(entry);
                    shown == owner_class || shown.ends_with(&suffix)
                }) {
                    canonical_owner = found.clone();
                }
            }
        }
        let trusted = self.private_owner_trusts_caller(caller_class, &canonical_owner);
        (canonical_owner, trusted)
    }

    /// Whether `package` itself declares a plain `sub name`.
    // Cost: O(1) hash probes.
    pub(crate) fn package_declares_sub(&self, package: Symbol, name: &str) -> bool {
        let key = crate::qualified::qualified(package, Symbol::intern(name));
        self.types
            .routines()
            .functions
            .contains_key_or_pending(key)
    }

    pub(crate) fn has_function(&self, name: &str) -> bool {
        self.has_declared_function(name)
    }

    pub(crate) fn has_declared_function(&self, name: &str) -> bool {
        // The prelude-visibility gate (see `prelude_visible_here`) has to agree
        // with `resolve_function`, or a hidden helper is reported as declared
        // and then fails to resolve. It is skipped entirely — no key built, no
        // allocation — for the overwhelmingly common case of a program that
        // spliced no prelude at all.
        let gate = !self.module.world.prelude_registered_functions.read().is_empty()
            || !self
                .module
                .world.module_visibility.read()
                .module_routine_providers
                .is_empty();
        // A package-less module's own `my sub uc` left the registry when the
        // module was loaded; it still hides the builtin inside its unit.
        if self.unit_private_routine(name).is_some() {
            return true;
        }
        self.bare_name_packages_syms().iter().any(|pkg| {
            self.types.routines().has_declared_function(pkg.as_str(), name)
                && (!gate || {
                    let key = dispatch_key::qualified_intern(pkg.as_str(), name);
                    self.prelude_visible_here(key) && self.module_routine_visible_here(key)
                })
        })
    }

    pub(crate) fn is_implicit_zero_arg_builtin(name: &str) -> bool {
        matches!(name, "dir" | "lines" | "hash")
    }

    /// Check if a multi-dispatched function with the given name exists (any arity).
    ///
    /// `&mut self` for the same reason as [`Self::has_multi_candidates`]: the
    /// probe is narrowed to the lazily-filled base-name key index.
    pub(crate) fn has_multi_function(&mut self, name: &str) -> bool {
        // The registry half of the answer (is there a candidate key of `name`
        // in the bare-name packages?) does not depend on the running compunit,
        // so it is memoised under the same generation and key as
        // `has_multi_function_cached_sym` (which stores exactly this half for
        // an unscoped name). Only the visibility half is per call: a name an
        // import scoped (Red's operators) walks every key of its family here
        // otherwise, ~1,400 keys for each of ~20 names per `Red` model create.
        let sym = Symbol::intern(name);
        let generation = self.caches.fn_resolve_gen;
        let key = self.bare_name_ctx_key(sym);
        let cached = self.caches.multi_fn_cache.get(generation, &key).copied();
        let mut base_keys = None;
        let in_registry = match cached {
            Some(known) => known,
            None => {
                let keys = self.fn_keys_for_base(name);
                let packages = self.bare_name_packages_syms();
                let found = self
                    .types.routines()
                    .has_multi_function(Some(&keys), &packages, name);
                self.caches.multi_fn_cache.insert(generation, key, found);
                base_keys = Some(keys);
                found
            }
        };
        in_registry
            && (!self.module.operator_has_import_scope(name)
                || self.scoped_family_visible(name, base_keys, true))
    }

    /// [`Self::has_multi_function`] for a `&self` caller, which cannot fill the
    /// lazy base-name index: it reads the index when an earlier `&mut` probe
    /// filled it for `name`'s base (the entry is evicted when a key of that
    /// base changes), and pays the full functions-map scan otherwise.
    // Cost: O(k) with the base-name index already filled for `name`, k = keys
    // sharing its base name, when `peek_fn_keys_for_base` answers; else O(n),
    // n = registered routines.
    pub(crate) fn has_multi_function_unindexed(&self, name: &str) -> bool {
        let packages = self.bare_name_packages_syms();
        // Read the index the `&mut` probes filled, as the sibling
        // `has_multi_candidates_unindexed` does: without it every call walked
        // the whole functions map (Red's `wrapped_sub_is_the_callee`, ~50 per
        // `^create`, ~1.5k keys each). `Symbol::lookup`: a base never
        // interned has no keys.
        let base_keys = self.peek_fn_keys_for_base(name);
        let base_keys = base_keys.as_deref();
        self.types.routines().has_multi_function(base_keys, &packages, name)
            && (!self.module.operator_has_import_scope(name)
                || self.any_visible_candidate_of(base_keys, &packages, name))
    }

    /// Check if a user-defined function with the given name can accept the
    /// given args (arity + type check). Used to decide whether a user-defined
    /// sub should shadow a same-named builtin.
    pub(crate) fn user_function_matches_call(
        &mut self,
        name: &str,
        args: &[Value],
        site: &CallSite,
    ) -> Result<bool, RuntimeError> {
        let name_sym = Symbol::intern(name);
        let has_fn = self.has_declared_function_cached_sym(name, name_sym);
        let has_multi = self.has_multi_function_cached_sym(name, name_sym);
        if !has_fn && !has_multi {
            return Ok(false);
        }
        // Two user candidates that tie make the call ambiguous; it does not go
        // to the builtin of the name instead.
        let Some(def) = self.resolve_function_with_types_at(name, args, site)? else {
            return Ok(false);
        };
        // The memoised probe, not `has_multi_function`: this is the same
        // question `has_multi` asked above (a hit unless resolving ran user
        // code that re-registered the family), and the uncached probe walks
        // every key of the name's family -- ~1,400 per call for Red's
        // operators -- on each call of a user sub that shadows a builtin.
        if self.has_multi_function_cached_sym(name, name_sym) {
            self.args_match_multi_candidate_in_scope(args, &def, site)
        } else if !self.has_proto_cached_sym(name, name_sym) {
            // An `only` sub hides the builtin whatever the arguments are (see
            // `user_only_sub_hides_builtin`), so there is nothing to choose:
            // the call binds, or fails to bind, against this signature.
            // Matching here as well would run its `where` clauses and defaults
            // once more than the program wrote (#23873).
            Ok(true)
        } else {
            // An `only` sub hides a builtin of its name whatever the arguments
            // are ([`Self::user_only_sub_hides_builtin`]): the bind checks
            // them. Matching here would run a `where` clause the bind runs
            // again (#23873).
            Ok(true)
        }
    }

    /// Whether a user-declared **`only`** sub with this name hides a same-named
    /// builtin for the code running right now, even though the call's arguments
    /// do not fit its signature.
    ///
    /// [`Self::user_function_matches_call`] answers "does the user sub accept
    /// THESE arguments", and every dispatch chain treats a `false` there as
    /// "use the builtin". For a `multi` that is right — rakudo merges the
    /// setting's candidates into the same candidate list, so a call no user
    /// candidate accepts legitimately reaches the builtin one. For an `only`
    /// sub it is not: a lexical/package `sub pick` hides `&CORE::pick`
    /// *entirely*, so `sub pick(Int $x, Int $y) {...}; pick(1, "two")` is a
    /// binding failure in rakudo, never a call to the setting's `pick`.
    /// Falling back turned that failure into a silent success (GH #8064: a
    /// `dies-ok` around such a call reported the block as having lived).
    ///
    /// Only ever consulted for a name that IS a builtin, and only after the
    /// matching test above has already failed, so the extra resolution is off
    /// every hot path.
    pub(crate) fn user_only_sub_hides_builtin(&mut self, name: &str, args: &[Value]) -> bool {
        // Two cached lookups first: this runs on the dispatch chain, and for a
        // program that declared no sub under this name at all it must cost
        // nothing more than they do. (`is_builtin_function` is deliberately NOT
        // the gate: the native function tables are much wider than
        // `BUILTIN_FUNCTION_NAMES` -- `pick`, the name in #8064, is dispatched
        // by `builtins::native_function` without appearing there at all.)
        let name_sym = Symbol::intern(name);
        if !self.has_declared_function_cached_sym(name, name_sym)
            || self.has_multi_function_cached_sym(name, name_sym)
        {
            return false;
        }
        // Resolution, not mere registration: the registry is flat, so this is
        // what decides whether the declaration is reachable from the running
        // package at all.
        self.resolve_function_with_types(name, args)
            .ok()
            .flatten()
            .is_some()
    }

}

pub(super) fn validate_callable_param_return_redeclaration(
    param_defs: &[ParamDef],
) -> Result<(), RuntimeError> {
    for pd in param_defs {
        // Only the Signature-LITERAL spelling `&b:(--> Bool)` declares a
        // return type that can clash with the parameter's own constraint
        // (`Int &b:(--> Bool)`, pinned by S06-signature/closure-parameters.t).
        // The whitespace-separated `Callable &cb (Int --> Int)` is a
        // sub-signature that raku accepts, and the parser records a
        // `sub_signature` alongside the `code_signature` precisely so the
        // two spellings stay distinguishable here.
        if pd.type_constraint.is_some()
            && pd.sub_signature.is_none()
            && pd
                .code_signature
                .as_ref()
                .is_some_and(|(_, ret)| ret.is_some())
        {
            return Err(RuntimeError::new(
                "X::Redeclaration: only one way of specifying sub-signature return type allowed",
            ));
        }
    }
    Ok(())
}

pub(super) fn is_stub_routine_body(body: &[Stmt]) -> bool {
    crate::ast::stub::is_stub_body(body)
}

pub(super) fn is_stub_method_def(def: &MethodDef) -> bool {
    is_stub_routine_body(&def.body)
}

/// Methods every object inherits from `Mu`/`Any` and therefore always
/// responds to, so a role requirement of this name is satisfied even when
/// the composing class does not define it (rakudo satisfies a `method new
/// {...}` role stub with the inherited `Mu.new`). Mirrors the universal-set
/// in `value_can_method`; kept to the object-protocol / coercion defaults
/// that a bare class genuinely provides.
fn is_universal_object_method(method_name: &str) -> bool {
    matches!(
        method_name,
        "new"
            | "bless"
            | "CREATE"
            | "clone"
            | "defined"
            | "Bool"
            | "so"
            | "not"
            | "gist"
            | "raku"
            | "perl"
            | "Str"
            | "item"
            | "self"
            | "sink"
            | "WHAT"
            | "WHICH"
            | "WHERE"
            | "HOW"
            | "WHY"
            | "VAR"
            | "DEFINITE"
            | "isa"
            | "does"
            | "can"
            | "ACCEPTS"
    )
}

/// Remove duplicate method candidates that are the *same* underlying
/// definition reaching a class through multiple composition paths (a role
/// diamond). Identity is the method body's `Arc` pointer plus its positional
/// signature (see the body comment for why), keeping the first occurrence.
/// Genuinely-distinct definitions own separate allocations and are preserved,
/// so a same-name-different-role conflict is still detected.
fn dedup_method_candidates(defs: &mut Vec<MethodDef>) {
    // A method reaching the class through multiple composition paths (a role
    // diamond) is the *same* `MethodDef` cloned once per path, so all its
    // clones share the same `body` Arc allocation. Deduplicate by that
    // pointer identity, paired with the positional signature: two
    // genuinely-distinct definitions own separate allocations and survive
    // (`multi method f(Int)` twice, or `::?ROLE:U:` vs `:D:` differing only by
    // invocant), and the same parametric role composed at two different type
    // arguments (`does R[Str] does R[Int]`) shares the body Arc but keeps a
    // distinct signature, so it survives too -- only a true diamond duplicate
    // (same body *and* same signature) is collapsed.
    // So does a method whose own role was composed with other arguments
    // (`role R[$n] { method m { $n } }` as `R[1]` and `R[2]`): two methods.
    let mut kept: Vec<MethodDef> = Vec::with_capacity(defs.len());
    for def in std::mem::take(defs) {
        let duplicate = kept.iter().any(|other| {
            std::sync::Arc::ptr_eq(&other.body, &def.body)
                && method_positional_signature(other) == method_positional_signature(&def)
                && super::registration_role_arguments::same_role_arguments(
                    &other.role_param_bindings,
                    &def.role_param_bindings,
                )
        });
        if !duplicate {
            kept.push(def);
        }
    }
    *defs = kept;
}

pub(super) fn method_positional_signature(def: &MethodDef) -> Vec<String> {
    def.param_defs
        .iter()
        // The invocant is implicit and not part of the positional signature
        // for role/stub conformance: a method whose only difference from a
        // stub is a typed invocant marker (`method !foo(A:D:)` vs the stub
        // `method !foo`) still satisfies it.
        .filter(|pd| !pd.is_invocant)
        .filter(|pd| !(pd.named || (pd.slurpy && pd.name.starts_with('%'))))
        .map(|pd| {
            if pd.slurpy {
                format!("*{}", pd.type_constraint.as_deref().unwrap_or("Any"))
            } else {
                // `@value` / `%value` select on Positional / Associative:
                // they are not the same candidate as an untyped `$value`.
                let container = match pd.name.chars().next() {
                    Some(sigil @ ('@' | '%')) => sigil.to_string(),
                    _ => String::new(),
                };
                format!(
                    "{container}{}",
                    pd.type_constraint.as_deref().unwrap_or("Any")
                )
            }
        })
        .collect()
}

/// The `where` clause of a parameter as a hash of its AST, to compare the
/// signatures of candidates by.
// Cost: O(e), e = size of the clause.
fn where_clause_hash(pd: &ParamDef) -> Option<u64> {
    use std::hash::{Hash, Hasher};
    pd.where_constraint.as_ref().map(|expr| {
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        expr.hash(&mut hasher);
        hasher.finish()
    })
}

/// How each parameter of `def` takes its argument: `is rw`, `is copy`, and raw
/// (`is raw`, `\x`). The named ones come by their names.
// Cost: O(p log p), p = parameters.
fn passing_modes(def: &MethodDef) -> Vec<(&str, [bool; 3])> {
    let mut modes: Vec<_> = def
        .param_defs
        .iter()
        .filter(|pd| !pd.is_invocant && !pd.slurpy)
        .map(|pd| {
            let has = |name: &str| pd.traits.iter().any(|t| t == name);
            let name = if pd.named { pd.name.as_str() } else { "" };
            (name, [has("rw"), has("copy"), has("raw") || pd.sigilless])
        })
        .collect();
    modes.sort_by_key(|(name, _)| *name);
    modes
}

pub(super) fn method_signatures_match(required: &MethodDef, candidate: &MethodDef) -> bool {
    // Delegation methods can satisfy any stub requirement since they
    // transparently forward all arguments to the delegate.
    if candidate.delegation.is_some() {
        return required.is_private == candidate.is_private;
    }
    if method_positional_signature(required)
        != method_positional_signature(candidate)
        || required.is_private != candidate.is_private
    {
        return false;
    }
    // A literal positional parameter is part of a multi candidate's
    // dispatch signature. `multi method f(Str) { ... }` is not satisfied
    // by `multi method f("") { ... }`, and the latter must not be counted
    // as a second implementation of the former's role requirement. The
    // positional type signature above deliberately omits literals for
    // diagnostics and role ancestry, so compare them here where candidate
    // applicability matters.
    if required.is_multi && candidate.is_multi {
        let positionals = |def: &MethodDef| -> Vec<Option<Value>> {
            def.param_defs
                .iter()
                .filter(|pd| !(pd.named || (pd.slurpy && pd.name.starts_with('%'))))
                .map(|pd| pd.literal_value.as_ref().map(|lit| lit.to_value()))
                .collect()
        };
        if positionals(required) != positionals(candidate)
            || !crate::value::same_destructuring(&required.param_defs, &candidate.param_defs)
        {
            return false;
        }
        // A `where` clause is part of the dispatch signature as well:
        // `multi method f(Str $s where 'A')` and a composing class's
        // `multi method f(Str $s where 'B')` are distinct candidates, so
        // the class's one must not replace the role's (every
        // `choose-transition(Str $stateID where $_ ~~ '...')` state of
        // DSL::FiniteStateMachines' roles was dropped that way). The
        // clauses are compared by their AST's hash.
        let where_clauses = |def: &MethodDef| -> Vec<Option<u64>> {
            def.param_defs
                .iter()
                .filter(|pd| !(pd.named || (pd.slurpy && pd.name.starts_with('%'))))
                .map(where_clause_hash)
                .collect()
        };
        if where_clauses(required) != where_clauses(candidate) {
            return false;
        }
        // An optional parameter takes calls that a required one does not:
        // `multi method m(Int $x)` of a class leaves the role's
        // `multi method m(Int $x = 1)`.
        let optionals = |def: &MethodDef| -> Vec<bool> {
            def.param_defs
                .iter()
                .filter(|pd| !(pd.named || pd.slurpy || pd.is_invocant))
                .map(|pd| pd.optional_marker || pd.default.is_some())
                .collect()
        };
        if optionals(required) != optionals(candidate) {
            return false;
        }
        // So is `is item`, which tells the arguments apart.
        let item_traits = |def: &MethodDef| -> Vec<bool> {
            def.param_defs
                .iter()
                .filter(|pd| !(pd.named || (pd.slurpy && pd.name.starts_with('%'))))
                .map(|pd| pd.prefers_item())
                .collect()
        };
        if item_traits(required) != item_traits(candidate) {
            return false;
        }
        // So are the way a parameter takes its argument (`is rw` beside
        // `is copy`, PDF::COS) and the declared return type: Rakudo compares
        // the candidates' signatures with `eqv`.
        if passing_modes(required) != passing_modes(candidate) {
            return false;
        }
        let returns = |def: &MethodDef| def.return_type.clone().filter(|spec| spec != "Mu");
        if returns(required) != returns(candidate) {
            return false;
        }
        // Named parameters are part of a multi's dispatch signature too:
        // a composing class's `multi method set(:$b!)` must not replace
        // the role's `multi method set(:$ip!)` (IP::Addr's handler role).
        // Rakudo compares the first name alone (`w` of `:a(:$w)`). A `where`
        // clause counts too (`:%when! where { .elems == 1 }`, Red's CASE).
        let named_signature = |def: &MethodDef| -> Vec<_> {
            let mut named: Vec<_> = def
                .param_defs
                .iter()
                .filter(|pd| pd.named)
                .map(|pd| {
                    (
                        pd.name.chars().next().filter(|c| "@%&".contains(*c)),
                        crate::runtime::main_capture::param_all_names(pd).into_iter().next(),
                        pd.type_constraint.clone(),
                        pd.required,
                        pd.prefers_item(),
                        where_clause_hash(pd),
                    )
                })
                .collect();
            named.sort();
            named
        };
        if named_signature(required) != named_signature(candidate) {
            return false;
        }
    }
    true
}

/// The invocant parameter's type constraint (`::?CLASS:U`, `Foo:D`, ...),
/// already resolved to a concrete class name by composition time. `None`
/// when the method declares no explicit invocant type (the common case).
fn invocant_type_constraint(def: &MethodDef) -> Option<&str> {
    def.param_defs
        .iter()
        .find(|pd| pd.is_invocant)
        .and_then(|pd| pd.type_constraint.as_deref())
}

/// [`method_signatures_match`], but ALSO requires the invocant's own
/// type constraint to match. Used only to decide whether a class's own
/// multi candidate genuinely re-declares (and so should replace) a
/// same-named multi candidate composed from a role — unlike stub
/// satisfaction, where an invocant type marker is deliberately ignored,
/// two multi candidates that differ only in an invocant definedness
/// smiley (`::?CLASS:U:` vs `::?CLASS:D:`) are distinct dispatch
/// candidates, not the same one under a different spelling (#8119): a
/// role's `:U:`-invocant candidate and a composing class's own
/// `:D:`-invocant candidate must both survive composition.
fn method_signatures_match_with_invocant(required: &MethodDef, candidate: &MethodDef) -> bool {
    method_signatures_match(required, candidate)
        && (!required.is_multi
            || !candidate.is_multi
            || invocant_type_constraint(required)
                == invocant_type_constraint(candidate))
}

/// The definedness smiley on a method's invocant (`::?ROLE:U:` -> `U`),
/// or `None` when it carries none.
///
/// This is the part of an invocant constraint that is comparable ACROSS
/// owners. The type-name part is not: composition rewrites `::?CLASS` /
/// `::?ROLE` to whichever type is composing, so a parent role's candidate
/// and a child's always disagree on it even when one genuinely replaces
/// the other. Only the smiley says "these two select on different
/// invocants and are therefore distinct candidates".
pub(super) fn invocant_definedness(def: &MethodDef) -> Option<char> {
    let constraint = invocant_type_constraint(def)?;
    match constraint.rsplit_once(':') {
        Some((_, "U")) => Some('U'),
        Some((_, "D")) => Some('D'),
        _ => None,
    }
}

/// [`method_signatures_match`], but ALSO requires the two candidates
/// to select on the same invocant definedness — see
/// [`invocant_definedness`] for why only the smiley is compared.
/// A child role that overrides one half of a `:U:`/`:D:` pair leaves the
/// other half alone.
pub(super) fn method_signatures_match_with_invocant_definedness(
    required: &MethodDef,
    candidate: &MethodDef,
) -> bool {
    method_signatures_match(required, candidate)
        && (!required.is_multi
            || !candidate.is_multi
            || invocant_definedness(required) == invocant_definedness(candidate))
}

/// Whether a stub takes no positional arguments, so an attribute's
/// accessor can satisfy it. An explicit invocant (`method r(::?ROLE:D:)`)
/// is not a positional argument (#9727).
fn stub_is_nullary(def: &MethodDef) -> bool {
    def.param_defs.iter().all(|pd| {
        pd.named || pd.slurpy || pd.is_invocant
    })
}

/// A routine whose signature already pins the return value (`--> Nil`,
/// `--> 42`, `--> "foo"`) may not also `return` an argument. Raku rejects
/// this at compile time with an X::Comp::AdHoc carrying the offending value
/// in its `payload`. `spec` is the verbatim return-type source (e.g. `Nil`,
/// `42`, `"foo"`).
pub(super) fn malformed_return_value_compile_error(spec: &str) -> RuntimeError {
    let message = format!(
        "No return arguments allowed when return value {} is already specified in the signature",
        spec.trim()
    );
    let mut err = RuntimeError::new(message.to_string());
    err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    attrs.insert("payload".to_string(), Value::str(message.to_string()));
    // X::Comp::AdHoc does both X::Comp and X::AdHoc in rakudo, so this
    // satisfies both `~~ X::Comp` (misc2.t:326-329) and `~~ X::AdHoc`
    // (S06-signature/definite-return.t "even a Failure").
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Comp::AdHoc"),
        attrs,
    )));
    err
}

pub(super) fn body_contains_non_nil_return(stmts: &[Stmt]) -> bool {
    crate::opcode::body_contains_non_nil_return(stmts)
}
