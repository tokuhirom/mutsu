//! Type-declaration registration ops: enum / class / augment / role / subset.
use super::*;
use crate::core_ext::CompiledClassDeclPlanRegistrationClassSiteExt;
use crate::meta_ns::MetaNs;
use crate::runtime::registration_class_site::ClassBodyRun;
use crate::runtime::registration_sub::EnumSite;
use crate::symbol::Symbol;

/// Whether two spellings of a trait with its bracket (`rec[1, 2]`) are the same
/// one: a resolved type name has lost the blanks the source wrote.
// Cost: O(n), n = length of the spellings.
fn same_trait_spelling(written: &str, resolved: &str) -> bool {
    let glyphs = |text: &str| -> String { text.split_whitespace().collect() };
    written == resolved || glyphs(written) == glyphs(resolved)
}

/// The source spelling of a parent the compiler package-qualified (`foo` for
/// `M::foo` inside `unit module M`), recorded in `parent_spellings`.
// Cost: O(p), p = the declaration's package-qualified parents.
fn parent_spelling<'a>(spellings: &'a [(String, String)], qualified: &str) -> Option<&'a str> {
    spellings
        .iter()
        .find(|(q, _)| q == qualified)
        .map(|(_, written)| written.as_str())
}

/// The first trait of a class or role declaration that only a
/// `trait_mod:<is>` candidate of the program can apply. With no candidate,
/// rakudo takes `is NAME(ARG)` for an unknown parent. Rakudo's own candidates
/// for `hidden`, `rw` and `implementation-detail` accept an argument.
// Cost: O(t), t = traits on the declaration.
fn user_type_trait(traits: &crate::opcode::DeclTraits) -> Option<&str> {
    traits.iter().map(|(name, _)| name.as_str()).find(|name| {
        !name.starts_with("__")
            && !matches!(*name, "hidden" | "implementation-detail" | "rw")
            && !crate::runtime::native_decl::is_native_type_trait(name)
            && !crate::runtime::array_type_trait::is_array_type_trait(name)
    })
}

/// Whether the declaration runs ahead of its scope
/// ([`crate::ast::DECLARED_EARLY_MARKER`]).
// Cost: O(t), t = traits.
fn declared_early(traits: &crate::opcode::DeclTraits) -> bool {
    traits
        .iter()
        .any(|(name, _)| name == crate::ast::DECLARED_EARLY_MARKER)
}

impl Interpreter {
    // Cost: O(n + h), n = declarations and metadata in the selected plan, h = user-defined hooks
    // run during registration.
    pub(super) fn exec_register_decl_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let hidden = self.bind_captured_variables(code);
        let registered = self.register_decl(code, idx, compiled_fns);
        self.restore_hidden_types(hidden);
        registered
    }

    /// [`Self::exec_register_decl_op`] with the captures of the running
    /// routine bound under their names.
    // Cost: O(d), d = the size of the declaration.
    fn register_decl(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match code.decl_plans.get(idx as usize).copied() {
            Some(crate::opcode::CompiledDeclPlanRef::Sub(plan_idx)) => {
                self.exec_register_sub_op(code, plan_idx, compiled_fns)
            }
            Some(crate::opcode::CompiledDeclPlanRef::Class(plan_idx)) => {
                // The whole registration -- the site-reuse check, the method
                // table -- is one step against the world registry for this
                // declaration site (`runtime::world_decl_lock`).
                let _decl = crate::runtime::world_decl_lock::enter(
                    &code.class_decl_plans[plan_idx as usize] as *const _ as usize,
                );
                // Copy-on-write snapshot: the classes this declaration adds are
                // the keys missing from it if the declaration dies.
                let classes_before = self.types.registry().classes.clone();
                let hidden =
                    self.bind_outer_types(&code.class_decl_plans[plan_idx as usize].outer_types);
                let registered = self.exec_register_class_op(code, plan_idx, compiled_fns);
                self.restore_hidden_types(hidden);
                match registered {
                    Ok(()) => {
                        // A lexical (`my`) class is not in GLOBAL: no session
                        // could see it anyway (#17642).
                        let plan = &code.class_decl_plans[plan_idx as usize];
                        if plan.name_chunk.is_none() && !plan.is_lexical {
                            self.note_main_unit_type(plan.name);
                        }
                        Ok(())
                    }
                    Err(_) if code.class_decl_plans[plan_idx as usize].pass.hoisted => Ok(()),
                    Err(error) => {
                        self.note_failed_eval_class_decl(&classes_before);
                        Err(error)
                    }
                }
            }
            Some(crate::opcode::CompiledDeclPlanRef::Role(plan_idx)) => {
                let _decl = crate::runtime::world_decl_lock::enter(
                    &code.role_decl_plans[plan_idx as usize] as *const _ as usize,
                );
                let hidden =
                    self.bind_outer_types(&code.role_decl_plans[plan_idx as usize].outer_types);
                let registered = self.exec_register_role_op(code, plan_idx, compiled_fns);
                self.restore_hidden_types(hidden);
                match registered {
                    Ok(()) => {
                        let plan = &code.role_decl_plans[plan_idx as usize];
                        if !plan.is_lexical {
                            self.note_main_unit_type(plan.name);
                        }
                        Ok(())
                    }
                    Err(_) if code.role_decl_plans[plan_idx as usize].pass.hoisted => Ok(()),
                    Err(error) => Err(error),
                }
            }
            Some(crate::opcode::CompiledDeclPlanRef::Proto(plan_idx)) => {
                self.exec_register_proto_sub_op(code, plan_idx, compiled_fns)
            }
            Some(crate::opcode::CompiledDeclPlanRef::ProtoToken(plan_idx)) => {
                let (name, param_defs) = &code.proto_token_plans[plan_idx as usize];
                self.register_proto_token_decl(name.as_str(), param_defs);
                Ok(())
            }
            Some(crate::opcode::CompiledDeclPlanRef::Token(plan_idx)) => {
                self.exec_register_token_decl_op(code, plan_idx)
            }
            None => Err(RuntimeError::new("RegisterDecl plan index out of bounds")),
        }
    }

    /// Install the `our` enum `idx`, declared inside code, in the package
    /// `package_idx` names. A declaration that fails here is left to the code
    /// that holds it.
    // Cost: O(k), k = enum values registered.
    pub(super) fn exec_register_enum_shell_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        package_idx: u32,
    ) {
        let Some(Stmt::EnumDecl {
            name,
            variants,
            is_export,
            export_tags,
            base_type,
            roles,
            language_version,
            decl_id,
            ..
        }) = code.stmt_pool.get(idx as usize)
        else {
            return;
        };
        let saved = self.current_package();
        self.set_current_package(code.constants[package_idx as usize].to_string_value());
        let registered = loan_env!(
            self,
            with_catch_marker(|this| this.register_enum_decl(
                name.as_str(),
                variants,
                (*is_export).then_some(export_tags.as_slice()),
                base_type.as_deref(),
                roles,
                EnumSite::Shell(*decl_id),
            ))
        );
        if registered.is_ok_and(|map| !map.is_nil()) {
            let key = self.enum_registry_key(name.as_str());
            self.types
                .store_language_revision_from_version(&key, language_version);
        }
        self.set_current_package(saved);
    }

    pub(super) fn exec_register_enum_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        let stmt = &code.stmt_pool[idx as usize];
        if let Stmt::EnumDecl {
            name,
            variants,
            is_export,
            export_tags,
            is_my,
            base_type,
            roles,
            language_version,
            decl_id,
            ..
        } = stmt
        {
            if !*is_my {
                self.note_main_unit_type(*name);
            }
            // A branch or loop body gives an outer same-named type its binding
            // back on exit; a bare block does so for the names recorded below.
            if *is_my && !name.as_str().is_empty() {
                self.save_lexical_type_binding_for_scope_exit(name.as_str());
            }
            let shell_package = (!*is_my)
                .then(|| self.types.enum_shell_values.get(decl_id))
                .flatten()
                .map(|shell| shell.package.clone());
            let saved_package = shell_package.map(|package| {
                let saved = self.current_package();
                self.set_current_package(package);
                saved
            });
            let registered = loan_env!(
                self,
                register_enum_decl(
                    name.as_str(),
                    variants,
                    (*is_export).then_some(export_tags.as_slice()),
                    base_type.as_deref(),
                    roles,
                    if *is_my {
                        EnumSite::My(*decl_id)
                    } else {
                        EnumSite::Package(*decl_id)
                    },
                )
            );
            // The type's key is the one the shell gave it too.
            let type_key = self.types.enum_storage_key(
                self.enum_registry_key(name.as_str()),
                *is_my,
                *decl_id,
            );
            if let Some(saved) = saved_package {
                self.set_current_package(saved);
            }
            let result = registered?;
            // A `my enum` is lexical: its type name and every variant name die
            // with the enclosing block, so record them the way `DeclareVar`
            // records a `my $x`. Block exit otherwise propagated the variant
            // bindings outwards and a same-named outer symbol stayed clobbered
            // for the rest of the program (`{ my enum E <Zed> }; Zed` answered
            // the enum value rather than the file-scope `class Zed`).
            if *is_my && let Some(set) = self.lexicals.block_declared_vars.last_mut() {
                if !name.as_str().is_empty() {
                    set.insert(*name);
                }
                // A variant is bound under its enum key, not its bare name:
                // the bare name is a sigil-stripped scalar's env key (`$o`
                // is `o`), which block exit would then tear down (#20757).
                for (variant, _) in variants {
                    set.insert(crate::symbol::Symbol::intern(
                        &crate::runtime::enum_bare_names::enum_bare_key(variant),
                    ));
                }
            }
            // Store language revision metadata from the version captured at parse time
            if !name.as_str().is_empty() {
                self.types
                    .store_language_revision_from_version(&type_key, language_version);
                // The spelling's type-only key, as for a `my class`: a closure
                // of the scope reads the type by it.
                if *is_my {
                    self.bind_lexical_type_keys(&type_key, &[name.as_str()]);
                }
            }
            // Push the enum's Map value. In expression position — `my $e = enum Foo
            // <a b c>` or a bare `enum <a b c>` — this Map is the declaration's value;
            // in statement position it is a harmless sink absorbed at the frame's stack
            // base (the anonymous form has always pushed unconditionally this way, so
            // the named form is symmetric).
            self.stack.push(result);
            Ok(())
        } else {
            Err(RuntimeError::new("RegisterEnum expects EnumDecl"))
        }
    }

    /// The `constant` aliases heading a parameterized attribute type of a class
    /// declared in `code` (`has CA2[uint16] $.k` with `constant CA2 = CArray`),
    /// read from the declaring frame's own locals: the registry resolves names
    /// through the env, which does not hold a pad term.
    // Cost: O(a), a = attributes of the class.
    fn attr_type_aliases_of(
        &self,
        code: &CompiledCode,
        attr_decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
    ) -> Vec<(String, String)> {
        let mut aliases: Vec<(String, String)> = Vec::new();
        for (_, decl) in attr_decls {
            let Some((base, rest)) = decl
                .type_constraint
                .as_deref()
                .and_then(|tc| tc.split_once('['))
            else {
                continue;
            };
            if !rest.ends_with(']') || aliases.iter().any(|(alias, _)| alias == base) {
                continue;
            }
            if let Some(value) = self
                .locals_get_by_name(code, &crate::runtime::term_names::term_key(base))
                .or_else(|| self.locals_get_by_name(code, base))
                && let ValueView::Package(target) = value.deref_container().view()
            {
                aliases.push((base.to_string(), target.resolve()));
            }
        }
        aliases
    }

    pub(super) fn exec_register_class_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Registering a class can shadow a same-named earlier class (`my class A`
        // in a fresh lexical scope) with different method bodies/candidates, so a
        // cached resolution from the old class must not be reused for the new one.
        // (The multi-resolution cache made this observable: S12-methods/multi.t
        // reuses `my class A`/`B` with multi submethods.) This USED to be enforced
        // by a preemptive `invalidate_method_dispatch_caches()` call right here,
        // before `register_class_decl` ran. ADR-0019 Phase F box F5 cutover: that
        // eager clear is redundant and removed. Every live path through
        // `register_class_decl` that actually changes the class calls
        // `sync_user_method_entries` unconditionally, which bumps
        // `Registry::method_generation`; every cache the eager clear used to clear
        // (`method_resolve_cache`/`fast_method_cache`/`native_ctor_plan_cache`/
        // `multi_resolve_cache`/`multi_type_cacheable`/`resolved_seq_cache`/
        // `dispatch_multi_candidate`/the private-zeroarg cache) already
        // self-refreshes at its own read site keyed on that same generation
        // (`refresh_method_caches_for_generation`), so by the time any of them is
        // read again the new class's generation has already superseded the old
        // one. The one path that does NOT bump the generation is a true no-op (a
        // stub re-declaring an already-non-stub class of the same name, which
        // leaves the class completely unchanged) and needs no invalidation either.
        // Verified via the `MUTSU_VM_STATS`-gated shadow check below across the
        // full `t/` suite (1296 checks, 1 mismatch) and a class/role/multi-heavy
        // roast whitelist subset (5 mismatches): every mismatch was exactly that
        // no-op shape. See the box's progress notes in
        // `docs/adr/0019-compiled-declarations-and-unified-method-dispatch.md`.
        let f5_gen_before = self.types.registry().method_generation;
        if let Some(crate::opcode::CompiledClassDeclPlan {
            outer_types: _,
            name,
            name_is_prequalified,
            name_chunk,
            parents,
            class_is_rw,
            is_hidden,
            is_lexical,
            hidden_parents,
            does_parents,
            body_parents,
            repr,
            is_native,
            is_grammar,
            implicit_grammar_parent,
            in_nested_scope: _,
            export_tags,
            declarator,
            source_compound_name,
            parent_spellings,
            language_version,
            custom_traits,
            pass,
            decl_id,
            is_stub,
            trusts,
            own_attribute_names,
            attr_decls,
            method_name_chunks,
            method_decls,
            method_outer_lexical_slots,
            inline_lexicals,
            body_bind_source_slots,
            declared_static_names,
            body_names,
            nested_decl_names,
            parent_arg_chunks,
            body_plan,
        }) = code.class_decl_plans.get(idx as usize)
        {
            let resolved_name = if let Some(chunk) = name_chunk {
                self.run_decl_expr(chunk)?.to_string_value()
            } else {
                name.resolve()
            };
            let current_package_sym = self.current_package_sym();
            let current_package = current_package_sym.as_str();
            let resolved_sym = Symbol::intern(&resolved_name);
            let qualified_name = if let Some(stripped) = resolved_name.strip_prefix("GLOBAL::") {
                // `class GLOBAL::Foo` declares Foo in the global namespace
                stripped.to_string()
            } else if current_package_sym == crate::symbol::wk::global_package()
                || *name_is_prequalified
                // `require "Foo.rakumod"` runs the file with the package set to
                // `Foo` before `class Foo` is declared; only a class that is
                // already registered (we are inside its body) makes a same-named
                // declaration a nested `Foo::Foo`, as does a declared
                // `module`/`package` of that name (`module Dn { class Dn {} }`
                // declares `Dn::Dn`, #22311).
                || (resolved_name == current_package && !self.types.is_known_package(current_package))
            {
                resolved_name.clone()
            } else {
                // A *nested* declared name is qualified by the enclosing package
                // like any other: `module M { class A::B { } }` declares
                // `M::A::B`, and `A::B` is not visible on its own. Registering it
                // under the bare `A::B` both leaked it into GLOBAL and left
                // `M::A::B.new` unable to find its own ClassDef (`.^name` already
                // reported the qualified name).
                crate::qualified::qualified(current_package_sym, resolved_sym)
                    .as_str()
                    .to_string()
            };
            let qualified_sym = Symbol::intern(&qualified_name);
            // A package the program's parse composed when it closed it
            // (ADR-19959 slice 2) is that package: the unit declares it no
            // second time (its hoisted registration and the one in place).
            let global_parse_composed = !*is_lexical
                && !self.dispatch.parse_composed_packages.is_empty()
                && self
                    .dispatch
                    .parse_composed_packages
                    .contains(&qualified_sym)
                && self.types.has_class(&qualified_name);
            // A body with a run-time part (`my $count = 10`, whose static half
            // the compose declared) keeps the type and runs that part where
            // the declaration stands, as a re-entered site does (#18070). A
            // stub (`class C { ... }`) runs nothing: the completion is the
            // package the parse composed.
            let body_runs = global_parse_composed
                && !*is_stub
                && !pass.hoisted
                && !pass.hoisted_nested
                && code.class_decl_plans[idx as usize].body_runs_per_entry();
            if global_parse_composed && !body_runs {
                // Its body's run-time part still runs (ADR-19959 §2.2): its
                // methods take the bodies the unit compiled in this scope,
                // and they (and a grammar's rules) close over this frame,
                // where the lexicals the parse-time compose could not see
                // live (a block's `sub infix:«>»`, #20165).
                let adopted =
                    self.adopt_unit_compiled_methods(&qualified_name, method_decls, compiled_fns);
                let around = self.slots_around_class_body(
                    &qualified_name,
                    method_outer_lexical_slots,
                    inline_lexicals,
                );
                if self.capture_declared_method_envs(code, &qualified_name, &around) || adopted {
                    self.types.registry_mut().bump_method_generation();
                }
                self.capture_declared_token_envs(code, &qualified_name, &around);
                self.capture_declared_class_subs(code, &qualified_name, &body_names.subs, &around);
                self.types.last_registered_class_key = Some(qualified_name);
                return Ok(());
            }
            let resolved_is_qualified = crate::qualified::is_qualified(resolved_sym);
            let nested_compound =
                !*is_lexical && resolved_is_qualified && qualified_name != resolved_name;
            // A nested stub of a name that already denotes a type declares
            // nothing: it must not take that name over either (#20524).
            if *is_stub
                && nested_compound
                && self.nested_compound_stub_is_forward_decl(&resolved_name)
            {
                self.types.last_registered_class_key = Some(resolved_name);
                return Ok(());
            }
            // A source prelude's stand-in for a type rakudo keeps in its
            // setting (`Hash::Ordered`) yields to a role of that name a
            // loaded module already declared: in rakudo the module's role
            // sits in GLOBAL, the setting's class below it, and they never
            // clash (TOP, #22455).
            if custom_traits
                .iter()
                .any(|(t, _)| t == crate::runtime::PRELUDE_SUB_TRAIT)
                && self.types.prelude_stand_in_is_shadowed(&qualified_name)
            {
                self.types.last_registered_class_key = Some(qualified_name);
                return Ok(());
            }
            // `unit class Foo::Bar; class Foo::Bar { }`: the written name
            // already denotes a class, and the nested one takes it over.
            if !*is_lexical
                && resolved_is_qualified
                && qualified_name != resolved_name
                && self.types.has_class(&resolved_name)
            {
                self.types
                    .registry_mut()
                    .compound_name_overrides
                    .insert(resolved_name.clone(), qualified_name.clone());
            }
            let qualified_parent = crate::qualified::package_parent(qualified_sym);
            // A lexical (`my`) class is stored in the registry under a *storage
            // name* distinct from its source `qualified_name` (ADR-0047 D1/P1):
            // every `my`-scoped declaration site with a nonzero `decl_id` mangles
            // unconditionally to `Foo\u{0}<site-id>`. The site id is the
            // parse-time-assigned `decl_id`, stable across re-executions of the
            // same site (a loop body keeps one identity), but distinct between
            // sites. `decl_id == 0` (a synthesized node) opts out
            // and uses the bare qualified name.
            //
            // Two distinct declaration sites therefore NEVER share a registry
            // key, by construction, so a later sibling `my class Foo` cannot
            // retarget an earlier one's already-existing instances (ADR-0047 S2)
            // and scope exit never has to arbitrate a claim/release dance over a
            // bare name (that used to live in `lexical_class_sites` /
            // `lexical_class_owner_scopes`, deleted with this change). The env
            // binding for the bare name (`Foo` -> this storage name) is instead
            // scoped and restored by the ordinary block-exit machinery via
            // `register_lexical_class`/`block_declared_vars` (ADR-0047 D2/P2).
            //
            // EXCEPTION: a stub (`my class C { ... }`) and its own later full
            // definition (`my class C { method m {} }`) are two SEPARATE
            // `Stmt::ClassDecl` nodes with two different `decl_id`s, even
            // though they are one logical class. If the current scope has an
            // still-incomplete stub pending under this qualified name, this
            // declaration completes THAT stub, so it reuses its exact storage
            // name instead of mangling a new one (see
            // `lexical_class_pending_stub`'s doc comment for why this is
            // scoped to only currently-open scopes).
            //
            // The pending-stub lookup runs REGARDLESS of whether THIS
            // declaration itself is lexical: real Raku allows completing a
            // `my class A::B { ... }` stub with a plain, package-scoped
            // `class A::B { }` in the same scope (`roast/S10-packages/
            // joined-namespaces.t`, "can stub lexical classes with joined
            // namespaces") — gating the lookup on `*is_lexical` here meant the
            // non-`my` completion always mangled to bare `qualified_name`
            // (since a plain `class` never mangles), leaving the stub's
            // `Foo\u{0}<decl-id>` entry permanently registered as a stub —
            // "packages were stubbed but not defined" at program exit.
            let storage_name = match self.types.lexical_class_pending_stub(&qualified_name) {
                Some(pending_storage) => pending_storage,
                // A `my class F { }` completes a package-scoped stub
                // `class F { ... }` of the same package: rakudo finds the stub
                // in the lexical scope (an `our` class is installed there
                // too) and the definition is that type (Build::Graph, #21778).
                None if *is_lexical
                    && !*is_stub
                    && self.types.registry().class_stubs.contains(&qualified_name) =>
                {
                    qualified_name.clone()
                }
                None if *is_lexical && *decl_id != 0 => {
                    let mangled = format!("{qualified_name}\u{0}{decl_id}");
                    self.types
                        .record_lexical_class_pending(qualified_name.clone(), mangled.clone());
                    mangled
                }
                None => qualified_name.clone(),
            };
            self.types
                .note_lexical_package_member(Symbol::intern(&storage_name));
            // A stub awaits its definition until the next same-named
            // declaration of this scope runs; the definition ends the wait.
            if *is_stub {
                if self.types.lexical_class_pending.get(&qualified_name) == Some(&storage_name) {
                    self.types
                        .lexical_class_awaiting
                        .insert(storage_name.clone());
                }
            } else {
                self.types.lexical_class_awaiting.remove(&storage_name);
            }
            // A `my class` binds its source-facing names in the declaring scope's
            // env below. Record what an enclosing same-named binding held first,
            // so an `if`/loop body that declared it hands that binding back on
            // exit (#10594); a bare block and an `EVAL` restore their own env.
            if *is_lexical {
                let qualified_sym = Symbol::intern(&qualified_name);
                let short = crate::qualified::is_qualified(qualified_sym)
                    .then(|| crate::qualified::unqualified_part(qualified_sym).as_str());
                let alias = source_compound_name.clone();
                for bound in [
                    Some(qualified_name.as_str()),
                    Some(resolved_name.as_str()),
                    short,
                    alias.as_deref(),
                ]
                .into_iter()
                .flatten()
                {
                    self.save_lexical_type_binding_for_scope_exit(bound);
                }
                self.bind_lexical_namespace(resolved_name.as_str());
            }
            // If the name was previously suppressed (e.g. by a `my class` in an
            // earlier block), clear the suppression before running the class body
            // so that references to the class name inside the body can resolve.
            self.types.unsuppress_name(&resolved_name);
            // Parent class references (`is Foo`) are stored by bare name, but a
            // lexical parent may live in the registry under a mangled storage
            // name (see `storage_name` above). Resolve each parent through the
            // current lexical env so `is C0` binds to the C0 visible in *this*
            // scope, not a same-named class from an unrelated earlier scope.
            // Look up each parent's precompiled bracket-argument chunks
            // (ADR-0019 D4-3) by its ORIGINAL, pre-remap plan string — the
            // same key `parent_arg_chunks` was built from — before any of
            // the lexical/sibling remapping below can change it. Zipped
            // alongside the remap chain (rather than looked up again after)
            // so the same filter that can drop the auto-added `Grammar`
            // self-parent keeps both lists index-aligned.
            // A `does` role is remapped the same way: a `my role` registers
            // under its declaration-site storage name too (#9894), and the
            // remapped `parents` below are matched against this list by name.
            //
            // A class cannot compose itself: `class Iterator does Iterator`
            // names the core role, although the class's own name is bound to it
            // already when the class is a lexical one.
            let remap_role = |this: &Self, p: &str| -> String {
                let mapped = this.lexical_env_remap_name(p);
                // (In a block the name is bound to the class of an earlier step
                // of the declaration, so any class of that name counts.)
                let own_name = || {
                    mapped
                        .strip_prefix(p)
                        .is_some_and(|rest| rest.starts_with('\u{0}'))
                        && crate::qualified::unqualified_part(Symbol::intern(&qualified_name))
                            .as_str()
                            == p
                        && !this.types.registry().roles.contains_key(&mapped)
                };
                if crate::runtime::types::is_builtin_role_name(p) && own_name() {
                    return p.to_string();
                }
                // The plain name of a role behind a `my role` of its spelling
                // would read as the lexical one again when it is composed.
                if !crate::qualified::is_qualified_str(&mapped)
                    && mapped != p
                    && this.package_type_behind_lexical(p).is_some()
                {
                    return format!("GLOBAL::{mapped}");
                }
                mapped
            };
            let written_roles = does_parents;
            let does_parents: Vec<String> =
                does_parents.iter().map(|p| remap_role(self, p)).collect();
            // ... and qualified the way `parents` is below, so a sibling role
            // written `does R` inside `module M` is `M::R` in both lists. The
            // two are matched by name: left unqualified, the composition read
            // as an `is R` pun and the role stayed in the class's MRO (#11072).
            let does_parents: Vec<String> = does_parents
                .iter()
                .map(|p| self.qualify_class_header_parent_name(&qualified_name, p, &does_parents))
                .collect();
            // An enum composes as a role of its own (`enum_role.rs`).
            let mut enum_roles: Vec<(String, String)> = Vec::new();
            let mut role_parents = Vec::with_capacity(does_parents.len());
            for p in does_parents {
                let role = self.does_name_through_enum(p.clone())?;
                if role != p {
                    enum_roles.push((p, role.clone()));
                }
                role_parents.push(role);
            }
            let does_parents = &role_parents;
            // A declarator whose HOW is a grammar metaclass declares a grammar
            // (#9926): without a parent of its own it inherits from `Grammar`.
            let is_grammar = *is_grammar
                || match declarator {
                    Some(keyword) => self.declarator_declares_grammar(keyword),
                    None => false,
                };
            let (mapped_parents, parent_pre_args): (
                Vec<String>,
                Vec<Option<&[crate::opcode::DeclTraitArg]>>,
            ) = parents
                .iter()
                .map(|p| {
                    let pre_args = parent_arg_chunks
                        .iter()
                        .find(|(key, _)| key == p)
                        .map(|(_, args)| args.as_slice());
                    let core_default = *implicit_grammar_parent && p == "Grammar";
                    let mapped = if core_default {
                        p.clone()
                    } else if written_roles.contains(p) {
                        remap_role(self, p)
                    } else {
                        self.lexical_env_remap_name(p)
                    };
                    (mapped, pre_args, core_default)
                })
                // Qualify a bare parent that names a sibling class in the current
                // package but collides with a built-in namespace (`class X::Decode
                // is X` inside `module M`, where `X` is both `M::X` and the built-in
                // `X::` exception namespace). Must run here, where `current_package`
                // is the enclosing module — the child class name reaches
                // `register_class_decl` without its module prefix.
                .map(|(p, pre_args, core_default)| {
                    // No declaration or import of the name replaces it.
                    if core_default {
                        return (p, pre_args);
                    }
                    let p =
                        self.qualify_class_header_parent_name(&qualified_name, &p, does_parents);
                    let p = enum_roles
                        .iter()
                        .find(|(spelled, _)| *spelled == p)
                        .map_or(p, |(_, role)| role.clone());
                    // While a class is declared its own name is not yet
                    // visible to its traits, so a top-level `class Exception
                    // is Exception` (or `is ::Exception`) inherits the core
                    // type it shadows (#11072). Spelled `CORE::` so it does
                    // not resolve back to the class; a name with no core type
                    // (`class Foo is Foo`) stays a self-inheritance error.
                    let written = crate::qualified::type_capture_name(&p).unwrap_or(&p);
                    // A `my class DateTime is DateTime` already resolves its
                    // parent to the outer type through its mangled storage
                    // name (`lexical_class_shadows_package_type`).
                    if !*is_lexical
                        && written == qualified_name
                        && !does_parents.contains(&p)
                        && crate::builtin_types::catalog::builtin_type_info(written).is_some()
                    {
                        return (format!("CORE::{written}"), pre_args);
                    }
                    // A `does` role keeps its spelling: `does_parents` is
                    // matched against these names by equality.
                    let p = if does_parents.contains(&p) {
                        p
                    } else {
                        let mut canonical = self.canonical_class_parent_name(&p);
                        // `also is Outer::Inner` names a type the body itself
                        // declares and has not registered yet; the bare tail
                        // `canonical` falls back to would be an unrelated
                        // outer `Inner` (possibly package-qualified). Keep the spelling so registration
                        // resolves it once the body has run.
                        if body_parents.contains(&p)
                            && crate::qualified::is_qualified_str(&p)
                            && canonical != p
                            && !self.has_type_direct(&p)
                        {
                            canonical = p.clone();
                        }
                        // `use A::Base; unit class A::Kid is Base`: the parent is
                        // the compunit's imported short name for `A::Base`.
                        self.child_package_type_alias(&qualified_name, &canonical)
                            .unwrap_or(canonical)
                    };
                    (p, pre_args)
                })
                // Drop the auto-added `Grammar` default parent from a genuine
                // top-level `grammar Grammar` (qualified name exactly `Grammar`,
                // which would otherwise list itself as its own parent and loop the
                // MRO walk). A module-local `grammar Grammar` qualifies to
                // `Mod::Grammar`, so its `Grammar` parent (the built-in) is NOT
                // itself and is kept — that is how the parser can unconditionally
                // add the `Grammar` default parent. An EXPLICIT `class Foo is Foo`
                // is left intact so it still raises the self-inheritance error.
                .filter(|(p, _)| !(p == "Grammar" && qualified_name == "Grammar"))
                .unzip();
            let mapped_hidden_parents: Vec<String> = hidden_parents
                .iter()
                .map(|p| self.lexical_env_remap_name(p))
                .collect();
            // `body_parents` marks entries of `parents` by name, so it has to
            // go through exactly the same remap chain to keep matching after
            // the mapping above. A parent that is still unresolvable at this
            // point -- the whole reason the marker exists -- passes both steps
            // unchanged, since each only rewrites a name that already names a
            // registered class or role.
            let mapped_body_parents: Vec<String> = body_parents
                .iter()
                .map(|p| self.lexical_env_remap_name(p))
                .map(|p| self.qualify_sibling_parent_name(&p))
                .collect();
            // Register CUnion / CStruct / CPointer repr *before* running the
            // class body: a `unit class Foo is repr('CStruct'); has ...; say
            // Foo.REPR;` folds every trailing statement (including that
            // `say`) into the class body (`parser::stmt::stmtlist`'s
            // mainline-capture), which `register_class_decl` below executes
            // as part of registration itself — so a self-referential
            // `Foo.REPR` read during the body observes whatever was
            // registered so far. Doing this only *after* `register_class_decl`
            // returns (as it used to) left it permanently P6opaque for the
            // `unit class` form, since by the time control returned here the
            // body (and its `.REPR` read) had already run. The block form
            // (`class Foo is repr(...) { ... }; say Foo.REPR;`) is unaffected
            // either way, since its `say` is a separate mainline statement
            // that only runs after this whole op completes.
            // `is repr(Opaque)` with `constant Opaque = 'CPointer'`: the parser keeps the
            // bare identifier as written, so a name that is not itself a representation
            // is resolved as a constant holding the representation's name.
            let resolved_repr: Option<String> = repr.as_ref().map(|r| {
                if crate::ast::repr_name::known_repr(r).is_some()
                    || !r
                        .chars()
                        .next()
                        .is_some_and(|c| c.is_alphabetic() || c == '_')
                {
                    return r.clone();
                }
                match self
                    .term_binding(r)
                    .or_else(|| self.get_env_with_main_alias(r))
                {
                    Some(v) if matches!(v.view(), crate::value::ValueView::Str(_)) => {
                        v.to_string_value()
                    }
                    _ => r.clone(),
                }
            });
            let repr = &resolved_repr;
            if let Some(repr_name) = repr.as_deref() {
                if repr_name == "CUnion" {
                    self.register_cunion_class(&storage_name);
                } else if repr_name == "CStruct" {
                    self.types.register_cstruct_class(&storage_name);
                } else if repr_name == "CPPStruct" {
                    self.types.register_cppstruct_class(&storage_name);
                } else if repr_name == "CPointer" {
                    self.types.register_cpointer_class(&storage_name);
                } else if repr_name == "CArray" {
                    self.types.register_carray_class(&storage_name);
                } else if repr_name == "Uninstantiable" {
                    self.types
                        .registry_mut()
                        .uninstantiable_classes
                        .insert(storage_name.to_string());
                } else if repr_name == "NativeCall" {
                    self.types.register_nativecall_class(&storage_name);
                } else if repr_name == "CStr" {
                    self.types
                        .registry_mut()
                        .cstr_classes
                        .insert(storage_name.to_string());
                } else {
                    if repr_name == "VMArray" || repr_name == "VMHash" {
                        self.types
                            .register_vm_storage_class(&storage_name, repr_name == "VMHash");
                    }
                    if let Some(repr) = crate::ast::repr_name::known_repr(repr_name)
                        && repr != "P6opaque"
                    {
                        self.types
                            .registry_mut()
                            .named_repr_classes
                            .insert(storage_name.to_string(), repr);
                    }
                }
            }
            // TODO: Detect redeclaration of package-scoped classes across
            // EVAL boundaries (X::Redeclaration). Currently deferred because
            // distinguishing EVAL re-definitions from normal re-execution
            // (e.g., anonymous classes in loops, augment) requires tracking
            // compilation unit boundaries.
            let hoisted_shell = if pass.hoisted_nested {
                crate::runtime::HoistedShell::Nested
            } else if pass.hoisted {
                crate::runtime::HoistedShell::Forward
            } else {
                crate::runtime::HoistedShell::No
            };
            let is_hoisted_shell = hoisted_shell.is_shell();
            // A nested declaration's shell already ran its traits at compile
            // time, once (#12708); the in-place registration, repeated on every
            // entry of the enclosing code, must not repeat them. Neither does a
            // block's forward pass between the two, which must keep what they
            // mixed into the HOW.
            let traits_ran_in_shell = hoisted_shell != crate::runtime::HoistedShell::Nested
                && *decl_id != 0
                && self
                    .types
                    .registry()
                    .nested_shell_traits_applied
                    .contains(decl_id);
            // A DECLARE'd class can use its HOW while the class body is being
            // registered.  Red's `is relationship` attribute trait is one
            // such case: its trait handler calls `.^add-relationship` on the
            // class before the body has finished.  Install the HOW instance
            // before entering `register_class_decl`, but defer the protocol
            // (`new_type`/`add_method`) until after the body has registered its
            // own attributes and methods, as before.
            let declare_how_keyword = declarator.clone();
            let declare_how_keyword_text = declare_how_keyword.clone();
            // A package the parse composed whose body still runs here
            // (`body_runs`) keeps the HOW instance its parse-time compose
            // built and filled: a fresh one would replace it on the type
            // without being composed, so state its `compose` stored on the HOW
            // was lost (Qwiratry's `transformer` declarator, whose molds live
            // on the HOW).
            let (declare_how_installed, declare_how_has_compose) =
                if let Some(keyword) = declare_how_keyword.filter(|_| !body_runs) {
                    let how_type = self.declarator_how_type(&keyword);
                    if let Some(how_type) = how_type {
                        (
                            true,
                            self.install_custom_class_how(
                                &storage_name,
                                how_type,
                                traits_ran_in_shell,
                            )?,
                        )
                    } else {
                        (false, false)
                    }
                } else {
                    (false, false)
                };
            // A body `my $w := $z` aliases the declaring frame's `$z`, but the
            // body runs as separate chunks that reach `$z` by name only. Box
            // each such source into a shared cell (slot and env alike) first,
            // so the bind adopts that cell and the frame's later writes, the
            // body static and the methods that capture it stay one container
            // (#10682; ADR-0018's shared-cell rule for captured lexicals).
            if !is_hoisted_shell {
                for slot in body_bind_source_slots {
                    self.box_decl_local_cell(code, *slot as usize);
                }
            }
            // Whether the class's HOW carried a `compose` hook before its body
            // ran: a method trait in the body (`is also<x>`) can mix one in,
            // and that hook runs when the class composes, below.
            let how_hook_before = self.class_how_compose_hook(&storage_name);
            self.bind_attr_default_lexsubs(code, attr_decls);
            let attr_type_aliases = self.attr_type_aliases_of(code, attr_decls);
            // A `my class` names itself inside its own body (traits, BEGIN
            // blocks, attribute defaults): rakudo installs the lexical at the
            // start of the declaration. The parents above were resolved
            // first, so `my class C is C` still reaches the outer `C`
            // (#17547: without it a body's bare name fell through to the
            // package lookup, which an `EVAL` run from a method does not
            // anchor to the method's class).
            if *is_lexical && storage_name.contains('\u{0}') {
                self.bind_lexical_type_keys(
                    &storage_name,
                    &[qualified_name.as_str(), resolved_name.as_str()],
                );
                // The env aliases of the bare and the qualified spelling, which
                // the registration below writes again: a body read resolves
                // `{package}::Name` through them, and one left by an earlier
                // run of the same `EVAL` would otherwise answer with that
                // run's type (#23047).
                // Only a binding to another lexical declaration of this same
                // qualified name is replaced; an outer type of the same
                // spelling stays visible outside the body.
                let stale_prefix = format!("{qualified_name}\u{0}");
                let bare_alias = (!resolved_is_qualified && resolved_name != qualified_name)
                    .then_some(resolved_name.as_str());
                for alias in [bare_alias, Some(qualified_name.as_str())]
                    .into_iter()
                    .flatten()
                {
                    // An absent package-qualified alias is written now too:
                    // without it a body read falls to the registry scan for
                    // `{package}::Name\0*`, which
                    // also holds the types earlier runs of the same `EVAL`
                    // registered and answers whichever it meets first.
                    let stale = match self.env().get(alias).map(Value::view) {
                        None => bare_alias.is_some() && alias == qualified_name.as_str(),
                        Some(ValueView::Package(p)) => {
                            p.as_str().starts_with(&stale_prefix) && p.as_str() != storage_name
                        }
                        Some(_) => false,
                    };
                    if stale {
                        self.save_lexical_type_binding_for_scope_exit(alias);
                        self.env_mut().insert(
                            alias.to_string(),
                            Value::package(Symbol::intern(&storage_name)),
                        );
                    }
                }
            }
            // A static declaration this same site already registered keeps
            // its class: only the frame-dependent method captures below are
            // per entry (#16978, `runtime::registration_class_site`).
            let site_stamp = self.class_site_stamp(
                &code.class_decl_plans[idx as usize],
                &mapped_parents,
                &mapped_hidden_parents,
            );
            // A lexical class the program's parse composed under this site
            // key (ADR-20414; ADR-0047 D1) is that class: it is kept like a
            // re-entered site, and its first real entry gives its methods the
            // bodies the unit compiled in place, which close over this frame
            // (ADR-19959 §2.2).
            let made_early = !is_hoisted_shell
                && self
                    .types
                    .registry()
                    .classes_declared_early
                    .contains(decl_id);
            let parse_composed = (*is_lexical || made_early)
                && !self.dispatch.parse_composed_packages.is_empty()
                && self
                    .dispatch
                    .parse_composed_packages
                    .contains(&Symbol::intern(&storage_name))
                && self.types.has_class(&storage_name);
            if parse_composed && !is_hoisted_shell {
                self.dispatch
                    .parse_composed_packages
                    .remove(&Symbol::intern(&storage_name));
                if self.adopt_unit_compiled_methods(&storage_name, method_decls, compiled_fns) {
                    self.types.registry_mut().bump_method_generation();
                }
            }
            let reuse_site = parse_composed
                || made_early
                || body_runs
                || site_stamp
                    .as_ref()
                    .is_some_and(|stamp| self.types.class_site_is_registered(&storage_name, stamp));
            // A compound name that puts the class under a package it is not
            // declared inside keeps that package's body statics out of its
            // methods (#22972).
            self.types
                .note_declaring_package(&storage_name, qualified_sym, current_package_sym);
            let modifiers = crate::runtime::ClassDeclModifiers {
                class_is_rw: *class_is_rw,
                is_hidden: *is_hidden,
                is_lexical: *is_lexical,
                hidden_parents: &mapped_hidden_parents,
                does_parents,
                body_parents: &mapped_body_parents,
                language_version,
                is_stub: *is_stub,
                trusts,
                own_attribute_names,
                attr_decls,
                attr_type_aliases: &attr_type_aliases,
                method_name_chunks,
                method_decls,
                declared_static_names,
                body_names,
                nested_decl_names,
                parent_pre_args: &parent_pre_args,
                compiled_fns,
                body_plan,
                is_hoisted_shell: hoisted_shell,
                traits_ran_in_shell,
                is_grammar,
            };
            let deferred_traits = if reuse_site {
                // A kept type whose body has per-entry statements runs them
                // (#18070); a purely declarative body has nothing to run.
                if body_runs || !code.class_decl_plans[idx as usize].reentry_is_static() {
                    // A package the parse composed takes the bodies the unit
                    // compiled for it, as one with no run-time part does
                    // above: the prologue edited them (a lifted tail
                    // `BEGIN` reads its value slot, #20022).
                    if body_runs
                        && self.adopt_unit_compiled_methods(
                            &storage_name,
                            method_decls,
                            compiled_fns,
                        )
                    {
                        self.types.registry_mut().bump_method_generation();
                    }
                    let body_run = if body_runs {
                        ClassBodyRun::ComposedAtParse
                    } else {
                        ClassBodyRun::Reentered
                    };
                    self.reenter_class_decl(&storage_name, modifiers, body_run)?;
                }
                Vec::new()
            } else {
                // The registration rebuilds the method table; what the traits
                // added to it in the shell stays the type's.
                let class_sym = Symbol::intern(&storage_name);
                let shell_methods = if traits_ran_in_shell {
                    self.types.registry().user_method_rows_for_owner(class_sym)
                } else {
                    Vec::new()
                };
                let deferred = self
                    .register_class_decl(&storage_name, &mapped_parents, modifiers)
                    .inspect_err(|_| {
                        if declare_how_installed {
                            self.types
                                .registry_mut()
                                .class_how_values
                                .remove(&storage_name);
                        }
                    })
                    .map_err(|err| self.composition_error_at_compile_time(err, &storage_name))?;
                if !shell_methods.is_empty() {
                    self.types
                        .registry_mut()
                        .restore_missing_methods(class_sym, shell_methods);
                }
                if !is_hoisted_shell {
                    self.repeat_open_class_changes(&storage_name)?;
                }
                deferred
            };
            // The real declaration composes the class here, in source order. An
            // `augment` that ran earlier only saw its hoisted shell and froze the
            // shell's dispatchers, but a class declared AFTER the augment sees the
            // augmented candidates (#16314).
            if !is_hoisted_shell && !reuse_site {
                let class_sym = crate::symbol::Symbol::intern(&storage_name);
                let mut reg = self.types.registry_mut();
                if !reg.frozen_dispatchers.is_empty() {
                    reg.frozen_dispatchers
                        .retain(|(class, _), _| *class != class_sym);
                }
            }
            // Take the rollback snapshot `register_class_decl` leaves behind
            // for a deferred `is` trait IMMEDIATELY, into a local: a nested
            // declaration in this class's own body runs its own
            // `RegisterClass` op before the dispatch below and would otherwise
            // overwrite the field with its own snapshot. See
            // `Interpreter::deferred_trait_class_rollback`.
            let deferred_trait_rollback = self.types.deferred_trait_class_rollback.take();
            // ADR-0019 Phase F box F5 shadow check: confirm this successful
            // registration bumped `Registry::method_generation` (see
            // `record_class_reg_gen_shadow_check`'s doc comment). Shadow-only
            // -- does not affect the eager `invalidate_method_dispatch_caches()`
            // call above.
            if !reuse_site {
                let f5_gen_after = self.types.registry().method_generation;
                crate::vm::vm_stats::record_class_reg_gen_shadow_check(
                    f5_gen_after != f5_gen_before,
                    || format!("class={qualified_name} is_stub={is_stub}"),
                );
            }
            // Check for assignment to native read-only params before
            // compiling (X::Assignment::RO::Comp).
            if let Some(err) = self
                .types
                .check_class_native_readonly_param_errors(&storage_name)
            {
                return Err(err);
            }
            // Compile method bodies to bytecode for the fast path.
            //
            // A hoisted forward-reference shell (`hoist_type_decl_shells`)
            // is skipped: its `CompiledMethodDecl`s all carry
            // `compiled_routine_key: None` (`add_class_decl_plan` computes
            // `package_name: None` for a shell), so this pass would compile
            // every method body from scratch through
            // `compile_method_def_in_place_with_dist` — and the whole
            // `MethodDef` set it fills in is discarded wholesale moments later,
            // when the real, source-position declaration re-registers the class
            // from its own (properly keyed) plan. The compiled code was never
            // read in between, making the compile 100% wasted work. If a
            // forward reference does call a method on the shell-registered type
            // before the real declaration runs, `populate_uncompiled_method`
            // compiles that one body on demand. A stub (`class C { ... }`)
            // declares no method: what it finds under its name is that shell's.
            if !is_hoisted_shell {
                if !reuse_site && !*is_stub {
                    self.compile_class_methods(&storage_name);
                }
                // The class body's statements (`BEGIN { $x = 5 }`, `$x = 11`)
                // ran as separate chunks that wrote the outer lexical into env
                // by name and queued it for a caller-var writeback. Claim that
                // writeback into this frame's slots now: the capture pass boxes
                // each captured slot into a shared cell, and a cell boxed over
                // the stale pre-body value is never reached by the later drain
                // (#10751).
                self.apply_pending_caller_var_writeback(code);
                let recaptured = self.capture_declared_method_envs(
                    code,
                    &storage_name,
                    method_outer_lexical_slots,
                );
                // A grammar's rules close over this frame too (#17872).
                self.capture_declared_token_envs(code, &storage_name, method_outer_lexical_slots);
                self.capture_declared_class_subs(
                    code,
                    &storage_name,
                    &body_names.subs,
                    method_outer_lexical_slots,
                );
                if reuse_site {
                    // A kept class's methods now close over this entry's frame;
                    // a cached resolution still holds the previous entry's
                    // capture, which a full registration would have dropped
                    // with its generation bump.
                    if recaptured {
                        self.types.registry_mut().bump_method_generation();
                    }
                } else if let Some(stamp) = site_stamp {
                    self.types.stamp_class_site(&storage_name, stamp);
                }
            }
            // Register the class name in the lexical env so that
            // ::("ClassName") indirect lookups can find it in the current scope.
            // The bare name resolves to the (possibly mangled) storage name so
            // that `Foo.new` inside this scope produces instances tagged with
            // this declaration's identity, not an earlier same-named class's.
            let source_alias = source_compound_name
                .clone()
                .filter(|alias| !self.has_type_direct(alias));
            let skip_identity_binding =
                self.qualified_identity_binding_is_redundant(&qualified_name, &storage_name);
            if !*is_lexical {
                self.record_compound_type_binding(qualified_sym, resolved_sym);
            }
            // NB: registering a type must NOT touch `$_`. A `class`/`role`
            // declaration is not an expression whose value becomes the topic,
            // and writing the type object there clobbered the enclosing
            // topic — `for ^3 { class C { }; say $_ }` printed the type object
            // three times instead of 0, 1, 2.
            // Always insert the class type object so that class names take
            // precedence over same-named `$`-sigiled variables (whose stripped
            // name may already be in the env). A module mainline's qualified
            // name whose storage name differs (`X::Imported::Boom` declared
            // in `unit module M`, stored as `M::X::Imported::Boom`) is a
            // package symbol of the program, not a frame binding (ADR-0084
            // §2 group 2, #7817).
            if !skip_identity_binding {
                let value = Value::package(Symbol::intern(&storage_name));
                if self.at_module_toplevel()
                    && crate::qualified::is_qualified(qualified_sym)
                    && !self.env().contains_key(&qualified_name)
                {
                    self.bind_package_symbol(qualified_name.clone(), value);
                } else {
                    self.env_mut().insert(qualified_name.clone(), value);
                }
            }
            // A *nested* declared name stays reachable under the name as written,
            // too. Rakudo installs `class X::Imported::Boom` inside
            // `unit module M` into the already-existing outer `X::` package while
            // recording `M::X::Imported::Boom` as its `.^name`, so a consumer of
            // `M` refers to it as plain `X::Imported::Boom`
            // (`t/imported-exception-when.t`, the shape Zef uses). Register the
            // written name as an alias for the qualified declaration rather than
            // modelling that installation rule, and never over an existing entry.
            // A module mainline's alias is a package symbol of the program,
            // kept off the frame env (ADR-0084 §2 group 2, #7817).
            if resolved_name != qualified_name && resolved_is_qualified {
                let storage = storage_name.clone();
                if self.at_module_toplevel() {
                    self.bind_package_symbol_if_absent(
                        resolved_name.clone(),
                        Value::package(Symbol::intern(&storage)),
                    );
                } else {
                    self.env_mut()
                        .entry_or_insert_with(resolved_name.clone(), || {
                            Value::package(Symbol::intern(&storage))
                        });
                }
            }
            // The name as written in the source, when the compiler qualified
            // it: a package symbol of the program too for a module mainline's
            // qualified spelling (#7817).
            if let Some(alias) = source_alias {
                let value = Value::package(Symbol::intern(&storage_name));
                if self.at_module_toplevel()
                    && crate::qualified::is_qualified(Symbol::intern(&alias))
                    && !self.env().contains_key(&alias)
                {
                    self.bind_package_symbol(alias, value);
                } else {
                    self.env_mut().insert(alias, value);
                }
            }
            // A lexical (`my class REQUIRE::Actions`) declaration publishes
            // nothing.
            match source_compound_name.as_deref() {
                _ if *is_lexical => {}
                Some(written) => self.publish_compound_name_head(written),
                None if resolved_is_qualified => self.publish_compound_name_head(&resolved_name),
                None => {}
            }
            // When a nested class is registered inside another class (e.g. class B inside class A
            // becomes A::B), suppress the short name (B) so it cannot be used outside.
            // Only suppress when the parent package is itself a class, not a module.
            // Also register the short name in the lexical env so it is available
            // within the enclosing class body and its methods.
            // A type declared while a method of the parent runs (in the
            // method's body, or in an `EVAL` it runs) is lexical to that code,
            // not a type of the class body: no other method may see it (#17750).
            // Its short name is still bound in that code's own scope.
            let in_parent_method =
                qualified_parent.is_some_and(|parent| self.running_method_of(parent));
            let parent_is_class = qualified_parent
                .is_some_and(|parent| self.types.has_class(parent.as_str()) && !in_parent_method);
            if qualified_name != resolved_name && !resolved_is_qualified && in_parent_method {
                self.env_mut().insert(
                    resolved_name.clone(),
                    Value::package(Symbol::intern(&storage_name)),
                );
            }
            // A type declared in a module or package block (`module M { class
            // G { } }`, or `my class G`) is a lexical of that block under its
            // short name, as rakudo installs it: there it shadows a same-named
            // outer type (`class G { }; module M { class G { }; G }` is
            // `M::G`). The block's own env tier drops the binding when the
            // block ends, so the outer `G` is untouched (#18481). A role body
            // runs deferred, with no tier of its own, and lends its types
            // through `::?ROLE` instead (`resolve_suppressed_type`).
            if qualified_name != resolved_name
                && !resolved_is_qualified
                && !parent_is_class
                && !in_parent_method
                && qualified_parent == Some(current_package_sym)
                && !self.types.is_role(current_package_sym.as_str())
            {
                self.env_mut().insert(
                    resolved_name.clone(),
                    Value::package(Symbol::intern(&storage_name)),
                );
                // A routine of the block reads it after the block ended,
                // through the package it runs in.
                self.types
                    .register_package_block_type(qualified_sym, Symbol::intern(&storage_name));
            }
            if qualified_name != resolved_name && !resolved_is_qualified && parent_is_class {
                // Its methods name the type's own routines (`In::f()`) through
                // the class they run for.
                if qualified_name != storage_name {
                    self.types
                        .register_package_block_type(qualified_sym, Symbol::intern(&storage_name));
                }
                self.types.suppress_name(&resolved_name);
                // ... and remember the short name permanently, so a later
                // same-named type in an unrelated module (which clears the
                // suppression) cannot steal bareword resolution from this
                // class's own methods.
                self.types.register_class_scoped_short_name(&resolved_name);
                // Register the short name in the lexical env so it resolves
                // within the enclosing class scope (e.g. `Frog` inside `Forest`).
                let env = self.env_mut();
                env.insert(
                    resolved_name.clone(),
                    Value::package(Symbol::intern(&storage_name)),
                );
            }
            // A lexical type declared in a ROLE body (`role R { my class Foo {} }`)
            // is private to the role, and the role's own methods must keep seeing
            // it after they are composed into an arbitrary class — even when an
            // unrelated same-named type exists at file scope or in another
            // package. Recording the short name enables the owner-package probe
            // in `resolve_suppressed_type`, which walks the composed roles of the
            // running method's class. Unlike the class case the name is NOT
            // suppressed: a role body is not a package boundary that hides an
            // outer same-named type from the rest of the file.
            let parent_is_role =
                qualified_parent.is_some_and(|parent| self.types.is_role(parent.as_str()));
            if qualified_name != resolved_name && !resolved_is_qualified && parent_is_role {
                self.types.register_class_scoped_short_name(&resolved_name);
            }
            // When a class is declared with an already-qualified name
            // (e.g. the compiler pre-qualified `class C1` inside
            // `unit module M` to `M::C1`), also register the short name
            // `C1` so that subsequent code declared in (or dispatched
            // through) the same package can refer to it bare. Skip this
            // when the parent package is a class (where suppress_name
            // semantics apply).
            // Package-scoped, not global: a file-scope `class Cro::Hdr { }`
            // makes bare `Hdr` resolve only from within package `Cro`
            // (`current_package`/`method_class_stack` walking the package
            // chain via `package_type_alias`), matching raku's "Undeclared
            // name" outside it and never shadowing an unrelated same-short-name
            // declaration in another scope (see
            // todo/tickets/package-short-name-alias-is-global.md).
            // `class URI::Path` declared at file scope still resolves bare
            // `Path` inside `unit class URI`'s own methods and attribute
            // defaults: `push_method_class`/`eval_attr_default_expr` already
            // anchor the lookup to the owning class unconditionally.
            // `my class` keeps the OLD env-based alias instead: it is
            // lexically scoped to its own declaring block, and the env write
            // is what `register_lexical_class`'s scope-exit restoration
            // (below) resets between re-executions of the enclosing block —
            // `package_type_aliases` has no such per-scope lifetime, so two
            // sibling subs each declaring `my class Shape` in the same module
            // would have the second call's alias silently lost to the first
            // (`entry().or_insert_with()` never overwrites), leaving the
            // second sub's `Shape.new` resolving to the first sub's class
            // (`t/module-sub-otf-interpreter-constructs.t` "same-named nested
            // class (b)").
            //
            // This alone only covers code running *inside* the declaring
            // package's own ancestor chain (including its own methods, since
            // method dispatch anchors `current_package` to the class's own
            // qualified name). A *different* package that `use`s this one and
            // references the bare name from a sibling package (a common
            // NativeCall idiom — `unit module Foo::Native; class Handle
            // is repr('CPointer') {}`, then `unit class Foo::Driver; use
            // Foo::Native; method f() { Handle.new }`) is handled separately,
            // by `load_module_inner`/`import_module` copying this same alias
            // into the *importer's* own package_type_aliases entry at `use`
            // time (see `package_type_aliases` doc comment).
            if let Some((parent, short)) = crate::qualified::split_qualified(qualified_sym)
                && !parent_is_class
            {
                let (parent, short) = (parent.as_str().to_string(), short.as_str().to_string());
                // Do not shadow built-in types (e.g. `my class X::Roast::Channel`
                // must not make the bare name `Channel` resolve to the user class).
                if !short.is_empty() && short != qualified_name && !Self::is_builtin_type(&short) {
                    if *is_lexical {
                        self.env_mut().entry_or_insert_with(short, || {
                            Value::package(Symbol::intern(&storage_name))
                        });
                    } else {
                        crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
                            .entry(parent)
                            .or_default()
                            .entry(short)
                            .insert_entry(storage_name.clone());
                    }
                }
            }
            // When `my class` is used, register the class name as lexically scoped
            // so it gets suppressed when the enclosing block scope exits.
            if *is_lexical {
                if storage_name.contains('\u{0}') {
                    self.types.adopt_lexical_type_metadata(&storage_name);
                    self.bind_lexical_type_keys(
                        &storage_name,
                        &[qualified_name.as_str(), resolved_name.as_str()],
                    );
                }
                self.register_lexical_class(resolved_name.clone());
                // Also mark as my-scoped so it's excluded from the parent package stash
                self.types.mark_my_scoped_package_item(storage_name.clone());
                if crate::qualified::is_qualified(Symbol::intern(&resolved_name)) {
                    self.types
                        .mark_namespaced_lexical_type(qualified_name.clone());
                }
            }
            // Store language revision metadata from the version captured at parse time
            self.types
                .store_language_revision_from_version(&storage_name, language_version);

            // The HOW instance was installed before the class body so body
            // traits could dispatch through it.  Drive the user protocol only
            // after the body has registered its own declarations.
            if declare_how_installed {
                self.declare_drive_how_protocol(&storage_name, *class_is_rw)?;
                // The declarator's `<kw>-attr` entry is the metaclass of the
                // class's `has` attributes (ValueClass's `value-class-attr`).
                if let Some(keyword) = &declare_how_keyword_text
                    && let Some(attr_class) = self.declarator_how_type(&format!("{keyword}-attr"))
                {
                    self.compose_declare_attribute_metaclass(&storage_name, &attr_class)?;
                }
                // A hoisted shell's compose would run on the metaobject the
                // in-place pass keeps (it re-registers the class and composes it
                // again), so a HOW accumulating state in `compose` would see the
                // class composed twice (#15022).
                // A stub (`model Child { ... }`) only announces the name: rakudo
                // composes the type once, at its definition (#24730).
                if declare_how_has_compose && !is_hoisted_shell && !*is_stub {
                    self.types
                        .registry_mut()
                        .pending_class_compose
                        .push(storage_name.clone());
                }
            }

            // A kept class already ran its traits and composed when it was
            // registered; the type object, and what they did to it, persists
            // (#16978).
            if !reuse_site {
                // `is ctype` / `is nativesize` / `is unsigned` are core traits
                // that set NativeHOW metadata; they never reach a user
                // `trait_mod:<is>` (see `runtime::native_decl`).
                self.apply_native_type_traits(
                    &storage_name,
                    repr.as_deref(),
                    *is_native,
                    custom_traits,
                )?;
                // `is array_type(T)` is core too (`runtime::array_type_trait`).
                self.apply_class_array_type_trait(&storage_name, custom_traits)?;
                self.apply_implementation_detail_argument(&storage_name, custom_traits)?;
                // Dispatch custom `is` traits via trait_mod:<is> if defined.
                // Merge explicitly parsed custom_traits with deferred_traits
                // (unknown lowercase parents deferred from register_class_decl).
                //
                // A nested declaration's shell (`HoistedShell::Nested`) already ran
                // them at compile time, once (#12708); the in-place registration,
                // repeated on every entry of the enclosing code, must not.
                let has_trait_mod = !traits_ran_in_shell
                    && (self.has_registry_or_lexical_trait_mod("trait_mod:<is>")
                        || self.has_any_trait_mod_is());
                if !has_trait_mod
                    && !traits_ran_in_shell
                    && let Some(unknown) = user_type_trait(custom_traits)
                {
                    self.rollback_deferred_trait_class_decl(deferred_trait_rollback);
                    return Err(self.types.unknown_parent_error(&storage_name, unknown));
                }
                if has_trait_mod && (!custom_traits.is_empty() || !deferred_traits.is_empty()) {
                    let type_obj = Value::package(Symbol::intern(&storage_name));
                    // Dispatch explicitly parsed custom traits (with args)
                    for (trait_name, trait_arg) in custom_traits {
                        // Internal markers (hoisted, ...)
                        // are not user traits; never dispatch them to trait_mod:<is>.
                        if trait_name.starts_with("__")
                            || crate::runtime::native_decl::is_native_type_trait(trait_name)
                            || crate::runtime::array_type_trait::is_array_type_trait(trait_name)
                            || trait_name == crate::runtime::implementation_detail_types::TRAIT_NAME
                        {
                            continue;
                        }
                        let trait_value = match trait_arg {
                            Some(arg) => self.eval_decl_trait_arg(arg)?,
                            None => Value::TRUE,
                        };
                        let named_arg = Value::pair(trait_name.clone(), trait_value);
                        // As in rakudo, an `is foo(...)` no candidate accepts is
                        // an unknown parent, whichever candidates exist.
                        match self.vm_call_trait_mod_is(vec![type_obj.clone(), named_arg]) {
                            Ok(_) => {}
                            Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                                self.rollback_deferred_trait_class_decl(deferred_trait_rollback);
                                return Err(self
                                    .types
                                    .unknown_parent_error(&storage_name, trait_name));
                            }
                            Err(err) => return Err(err),
                        }
                    }
                    // Dispatch deferred unknown parents as custom traits (no
                    // args). `validate_class_parents` optimistically deferred
                    // these lowercase names on seeing *any* `trait_mod:<is>`
                    // proto/multi at all -- if none of its candidates actually
                    // match this shape, that guess was wrong and it really was
                    // an unknown parent all along (mirrors the sibling
                    // variable-/attribute-trait no-candidate fallback).
                    // A hoisted shell carries the header's parents but not its
                    // traits; the real declaration dispatches them, once.
                    let deferred_traits: &[String] =
                        if hoisted_shell == crate::runtime::HoistedShell::Forward {
                            &[]
                        } else {
                            &deferred_traits
                        };
                    for trait_name in deferred_traits {
                        let spelling =
                            parent_spelling(parent_spellings, trait_name).unwrap_or(trait_name);
                        let args = parent_arg_chunks
                            .iter()
                            .find(|(key, _)| same_trait_spelling(key, trait_name))
                            .map(|(_, args)| args.as_slice());
                        let named_arg = self.deferred_trait_argument(spelling, args)?;
                        match self.vm_call_trait_mod_is(vec![type_obj.clone(), named_arg]) {
                            Ok(_) => {}
                            Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                                self.rollback_deferred_trait_class_decl(deferred_trait_rollback);
                                return Err(self
                                    .types
                                    .unknown_parent_error(&storage_name, trait_name));
                            }
                            Err(err) => return Err(err),
                        }
                    }
                }
                // Raku desugars `is Parent` to `trait_mod:<is>($type, Parent)`; when a
                // KNOWN-class parent matches a *typed* user candidate
                // (`multi trait_mod:<is>(Mu:U, SomeType:U)`, more specific than the
                // default add-parent), also dispatch it so the trait runs — e.g. the
                // AOP module's `add_aspect` on `class Example is LoggingAspect` where
                // `LoggingAspect` does `MethodBoundaryAspect` (`advent2011-day14`).
                // Plain inheritance already happened in `register_class_decl`; this
                // only ADDS the trait's side effect. Runs OUTSIDE the block above (a
                // class with only known-class parents has empty custom/deferred trait
                // lists). Gated on a matching typed candidate, so a parent with no
                // such candidate (ordinary inheritance) is untouched.
                if has_trait_mod {
                    let type_obj = Value::package(Symbol::intern(&storage_name));
                    for parent in &mapped_parents {
                        let parent_obj = Value::package(Symbol::intern(parent));
                        let call_args = vec![type_obj.clone(), parent_obj];
                        // A block-imported candidate (ADR-8751) applies when it
                        // accepts the parent; none accepting is no trait.
                        if let Some(result) =
                            self.try_lexical_trait_mod("trait_mod:<is>", &call_args)
                        {
                            result?;
                        } else if self.typed_is_trait_candidate_matches(&call_args) {
                            self.at_trait_time(|vm| {
                                vm.vm_call_function("trait_mod:<is>", call_args)
                            })?;
                        }
                    }
                }

                if hoisted_shell == crate::runtime::HoistedShell::Nested && *decl_id != 0 {
                    self.types
                        .registry_mut()
                        .nested_shell_traits_applied
                        .insert(*decl_id);
                }

                if declared_early(custom_traits) {
                    let mut registry = self.types.registry_mut();
                    registry.nested_shell_traits_applied.insert(*decl_id);
                    registry.classes_declared_early.insert(*decl_id);
                    drop(registry);
                    // The first entry gives it the bodies compiled in place.
                    self.dispatch
                        .parse_composed_packages
                        .insert(Symbol::intern(&storage_name));
                }

                // A class trait that mixed a role with a `compose` method into the
                // class's HOW (`$class.HOW does MetamodelX::StaticHOW`, Staticish)
                // gets that hook run when the class composes, as in Rakudo -- once,
                // at the real declaration, not for a throwaway hoisted shell.
                if !is_hoisted_shell {
                    // A class HOW `compose` override runs first; the roles
                    // specialize inside its `nextsame` (`mop_compose`), as in
                    // rakudo, where `ClassHOW.compose` applies the roles
                    // (#18145).
                    if !self.class_how_compose_hook(&storage_name) {
                        self.drive_role_how_specialize(&storage_name)?;
                    }
                    self.queue_trait_how_compose(&storage_name, how_hook_before);
                }

                // A class installed under a custom EXPORTHOW `class` metaclass whose
                // HOW defines `compose`: run it NOW — after the custom `is` traits
                // above (which populate the HOW's state, e.g. `@!aspects`) — so the
                // user `compose` sees that state and wraps the class's methods
                // (`advent2011-day14` AOP). `compose` receives the class type object.
                let pending: Vec<String> =
                    std::mem::take(&mut self.types.registry_mut().pending_class_compose);
                for cname in pending {
                    let how_val = self.types.registry().class_how_values.get(&cname).cloned();
                    if let Some(how_val) = how_val {
                        let type_obj = Value::package(Symbol::intern(&cname));
                        // While this hook runs, `cname`'s own auto-generated
                        // accessors are not yet in `.^method_table` — see
                        // `classes_composing_accessors`'s doc comment (#8836).
                        self.types.classes_composing_accessors.insert(cname.clone());
                        let result = self.try_compiled_method_or_interpret(
                            how_val,
                            "compose",
                            vec![type_obj],
                        );
                        self.types.classes_composing_accessors.remove(&cname);
                        result?;
                    }
                }
                // Ordinary classes also cross the native compose boundary. A
                // custom HOW's `callsame` reaches this same handler; when no hook
                // exists, drive the native step here so subsequent class-body
                // runtime statements observe the composed MOP view.
                if !self.class_how_compose_hook(&storage_name)
                    && !self
                        .types
                        .registry()
                        .composed_classes
                        .contains(&storage_name)
                {
                    self.mop_compose(vec![Value::package(Symbol::intern(&storage_name))])?;
                }
                // A HOW mixin overriding `create_BUILDPLAN` / `publish_method_cache`
                // (AttrX::Mooish) has them called as the class composes (ADR-14162).
                self.run_how_compose_overrides(&storage_name)?;
            }

            // Slice F: write the deferred body's outer-lexical mutations through
            // to this caller frame's local slots (`register_class_decl` ran the
            // body via `run_block_raw`, which recorded them); keeps e.g.
            // `$tracker` coherent without the reverse pull. This op holds the
            // outer `code`.
            self.apply_pending_rw_writeback(code);

            // A lexical `my class C is export` cannot carry the runtime
            // `__MUTSU_EXPORT_TYPE__` call (see `class_decl`), only its
            // `export_tags`. Publish it here, the way an exported role is, so
            // `import M` of an inline `module M` finds it (#10557); a module
            // file's scan records the same entry.
            if *is_lexical
                && !self.module.suppress_exports
                && let Some(tags) = export_tags
            {
                let tags = tags.clone();
                let qualified_sym = Symbol::intern(&qualified_name);
                let (export_pkg, export_short) =
                    match crate::qualified::package_parent(qualified_sym) {
                        Some(pkg) => (
                            pkg.resolve(),
                            crate::qualified::unqualified_part(qualified_sym).resolve(),
                        ),
                        None => (self.current_package(), qualified_name.clone()),
                    };
                self.register_exported_var(export_pkg, export_short, tags);
            }

            // Record the actual registry key this declaration ended up
            // stored under (the qualified/lexical-mangled `storage_name`,
            // NOT the source-level bare `name`) for `PushLastRegisteredClass`
            // to consume — see `Interpreter::last_registered_class_key`.
            // The name as written, when the enclosing package qualified it
            // (by the compiler, `source_compound_name`, or here).
            let written = source_compound_name
                .as_deref()
                .or(nested_compound.then_some(resolved_name.as_str()));
            if !*is_lexical && let Some(written) = written {
                self.install_into_outer_package(written, &qualified_name);
            }
            self.record_module_owned_type(&storage_name);
            self.types.last_registered_class_key = Some(storage_name.clone());

            Ok(())
        } else {
            Err(RuntimeError::new("RegisterClass expects ClassDecl"))
        }
    }

    /// Push the type object of the class most recently registered by
    /// `exec_register_class_op` (`Interpreter::last_registered_class_key`).
    /// The compiler only ever emits this directly after `RegisterClass` for
    /// a NAMED `class` declaration used in expression position, so the field
    /// is always fresh here — see its doc comment. Falls back to `Nil` if
    /// somehow nothing was registered (defensive; should not happen given
    /// the emission discipline above).
    pub(super) fn exec_push_last_registered_class_op(&mut self) {
        let val = match self.types.last_registered_class_key.take() {
            Some(key) => Value::package(crate::symbol::Symbol::intern(&key)),
            None => Value::NIL,
        };
        self.stack.push(val);
    }

    /// The HOW a declaration written with the declarator `keyword` is built
    /// with: the module's `EXPORTHOW::DECLARE` entry, the `EXPORTHOW::SUPERSEDE`
    /// entry that replaces a built-in declarator's HOW, or a slang's own record.
    // Cost: O(1), a bounded number of env and registry probes.
    pub(crate) fn declarator_how_type(&mut self, keyword: &str) -> Option<Value> {
        let probe = |this: &mut Self, package: &str| {
            let name =
                crate::qualified::qualified(Symbol::intern(package), Symbol::intern(keyword));
            // The HOW can be either a constant in the env or a class
            // registered at this name in the type registry.
            this.get_env_with_main_alias_sym(name.as_str(), name)
                .or_else(|| {
                    // An entry bound into the stash at run time (an `EXPORT`
                    // hook's `LEXICAL::<EXPORTHOW> := ...`) keeps the `$` of
                    // its scalar binding in the key.
                    let sigiled = crate::qualified::qualified_text(package, format!("${keyword}"));
                    this.get_env_with_main_alias_sym(
                        sigiled.as_str(),
                        crate::symbol::Symbol::intern(sigiled.as_str()),
                    )
                })
                .or_else(|| {
                    this.types
                        .registry()
                        .classes
                        .contains_key(name.as_str())
                        .then(|| Value::package(name))
                })
        };
        probe(self, "EXPORTHOW::DECLARE")
            .or_else(|| probe(self, "EXPORTHOW::SUPERSEDE"))
            .or_else(|| self.exporthow_stash_entry("DECLARE", keyword))
            .or_else(|| self.exporthow_stash_entry("SUPERSEDE", keyword))
            .or_else(|| self.regex_state.slang_declarator_how(keyword))
    }

    /// Whether the HOW of the package declarator `keyword` is a
    /// `Metamodel::GrammarHOW`.
    // Cost: one HOW lookup plus O(d), d = the HOW class's MRO depth.
    fn declarator_declares_grammar(&mut self, keyword: &str) -> bool {
        let Some(how) = self.declarator_how_type(keyword) else {
            return false;
        };
        let crate::value::ValueView::Package(how_class) = how.view() else {
            return false;
        };
        self.types
            .class_mro(how_class.as_str())
            .iter()
            .any(|class| class.as_str() == "Metamodel::GrammarHOW")
    }

    /// Push the role group most recently installed by `RegisterRole`.
    /// `RoleGroupToCandidate` immediately converts it to the individual role
    /// declaration that expression position must yield.
    pub(super) fn exec_push_last_registered_role_op(&mut self) {
        let val = match self.types.last_registered_role_key.take() {
            Some(key) => Value::package(crate::symbol::Symbol::intern(&key)),
            None => Value::NIL,
        };
        self.stack.push(val);
    }

    /// Undo the class declaration `register_class_decl` published before this
    /// op dispatched its deferred `is` traits, for when that dispatch reports
    /// that no candidate claims the trait after all — the name really was an
    /// unknown parent, so the declaration failed and must leave no trace.
    /// Without this a failed `class B is NoSuchParent { }` (in any scope that
    /// declares a `trait_mod:<is>` at all, which merely importing `Test` does)
    /// left `B` half-registered, and the next genuine `class B` died as a
    /// redeclaration instead. `rollback` is the snapshot the caller took off
    /// `Interpreter::deferred_trait_class_rollback` right after registering,
    /// not a fresh read of that field — see the take site for why.
    fn rollback_deferred_trait_class_decl(
        &mut self,
        rollback: Option<(
            String,
            crate::runtime::registration_class_validate::ClassRegSnapshot,
        )>,
    ) {
        let Some((name, snapshot)) = rollback else {
            return;
        };
        snapshot.restore(self, &name);
        // `restore` is shared with the body-failure path and deliberately only
        // rewinds the registry columns that path owns. A declaration that
        // created the class from nothing also wrote the two "this name is a
        // user-declared type" markers, and leaving those behind is what still
        // made `B.^name` answer `B` instead of falling through to the bareword
        // path after the failed declaration.
        if !snapshot.had_previous_class() {
            crate::runtime::cow_table_mut(&mut self.types.user_declared_classes).remove(&name);
            self.types
                .registry_mut()
                .compound_declared_types
                .remove(&name);
        }
    }

    /// Whether a *typed* user `trait_mod:<is>` candidate matches `call_args`
    /// (`[class_type, parent_type]`): a candidate whose SECOND positional
    /// parameter carries a non-universal type constraint that the parent
    /// satisfies. Used to route `is KnownParent` through the trait (Raku's
    /// `is X` desugaring) only when a user overrode it for that parent type —
    /// an unconstrained `(Mu, Mu)`-style candidate (which would match every
    /// parent) is deliberately NOT counted, so ordinary inheritance is
    /// untouched. See `advent2011-day14` AOP.
    fn typed_is_trait_candidate_matches(&mut self, call_args: &[Value]) -> bool {
        // A probe: a candidate whose `where` dies is not an override.
        let matches = self
            .resolve_all_matching_candidates("trait_mod:<is>", call_args)
            .unwrap_or_default();
        matches.iter().any(|def| {
            def.param_defs
                .iter()
                .filter(|p| !p.named && !p.is_invocant)
                .nth(1)
                .and_then(|p| p.type_constraint.as_deref())
                .is_some_and(|tc| {
                    let base = tc.trim_end_matches(":U").trim_end_matches(":D");
                    !matches!(base, "Mu" | "Any" | "Cool" | "")
                })
        })
    }

    pub(super) fn exec_augment_class_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        site_id: u64,
        lexical_import_chain: &[crate::symbol::Symbol],
    ) -> Result<(), RuntimeError> {
        let stmt = &code.stmt_pool[idx as usize];
        if let Stmt::AugmentClass {
            name,
            body,
            does_roles,
            is_role,
        } = stmt
        {
            let name_str = name.resolve();
            // Check MONKEY-TYPING pragma: we check if `use MONKEY-TYPING` or `use MONKEY`
            // was issued. Since the compiler simply ignores these `use` statements,
            // we track them at the interpreter level.
            if !self.module.monkey_typing_enabled() {
                return Err(RuntimeError::typed_msg(
                    "X::Syntax::Augment::WithoutMonkeyTyping",
                    "augment not allowed without 'use MONKEY-TYPING'",
                ));
            }
            if *is_role {
                return Err(self.augment_role_error(&name_str));
            }
            // Real Raku elaborates `augment` at compile time of the enclosing
            // code, once, however many times that code is later invoked. A
            // `sub EXPORT { augment class Any {...} }` re-runs the whole sub
            // body on every `use` of the module (mutsu deliberately re-runs
            // EXPORT per import, see `apply_module_export`'s doc comment),
            // but the augmentation itself must not repeat -- Logic::Ternary's
            // `augment class Any { method Ternary(...) {...} }` else dies
            // with `X::Redeclaration` on the second `use` (every `t/04`
            // assertion after the first). Claim this textual site in the
            // `once` store (see `OpCode::BeginOnceExpr`, the same recipe) and
            // skip re-applying an already-claimed one instead of running
            // `augment_class` again.
            let cache_key = crate::runtime::once_store::OnceKey::Augment(site_id);
            let store = std::sync::Arc::clone(self.control.once_store());
            match store.claim(cache_key) {
                crate::runtime::once_store::OnceClaim::Cached(_) => return Ok(()),
                crate::runtime::once_store::OnceClaim::Claimed => {}
            }
            let does_role_names: Vec<String> = does_roles.iter().map(|s| s.resolve()).collect();
            let result = loan_env!(
                self,
                augment_class(&name_str, body, &does_role_names, lexical_import_chain)
            );
            if let Err(e) = result {
                store.abandon(cache_key);
                return Err(e);
            }
            store.fulfill(cache_key, Value::NIL);
            // Recompile augmented class methods for the fast path
            self.compile_class_methods(&name_str);
            // Augment can add methods/attributes — drop cached construction plans.
            self.caches.native_ctor_plan_cache.clear();
            self.caches.native_ctor_plan_builtin.clear();
            Ok(())
        } else {
            Err(RuntimeError::new("AugmentClass expects AugmentClass stmt"))
        }
    }

    /// Replace a role *group* type object on the stack with the individual
    /// parametric role it currently holds — the candidate the `role`
    /// declaration that just ran registered. See
    /// `runtime/types/role_candidate.rs` for why the two need distinct type
    /// objects and how the candidate site key is demangled for display.
    ///
    /// A no-op for anything that is not a registered role (an anonymous role
    /// whose registration was skipped, a stub, or a name that never made it
    /// into the registry), so the declaration expression keeps its old value
    /// rather than becoming an unusable name.
    pub(super) fn exec_role_group_to_candidate_op(&mut self) {
        let Some(top) = self.stack.last() else {
            return;
        };
        let crate::value::ValueView::Package(name) = top.view() else {
            return;
        };
        let group = name.resolve();
        let Some(role_id) = self.types.registry().roles.get(&group).map(|r| r.role_id) else {
            return;
        };
        if role_id == 0 {
            return;
        }
        let candidate = crate::runtime::types::role_candidate_type_name(&group, role_id);
        if let Some(slot) = self.stack.last_mut() {
            *slot = Value::package(crate::symbol::Symbol::intern(&candidate));
        }
    }

    pub(super) fn exec_register_role_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if let Some(crate::opcode::CompiledRoleDeclPlan {
            outer_types: _,
            name,
            name_is_prequalified,
            type_params,
            type_param_defs,
            is_export,
            export_tags,
            is_rw,
            is_lexical,
            language_version,
            declarator,
            source_compound_name,
            custom_traits,
            pass,
            own_attribute_names,
            body_used_modules,
            body_declared_types,
            attr_decls,
            method_name_chunks,
            method_decls,
            method_outer_lexical_slots,
            is_stub,
            our_scope_violation,
            parent_ops,
            body_plan,
            deferred_body_ops,
            body_bind_source_slots,
            role_id,
            decl_id,
        }) = code.role_decl_plans.get(idx as usize)
        {
            self.bind_attr_default_lexsubs(code, attr_decls);
            let name_str = name.resolve();
            let name_sym = *name;
            let name_is_qualified = crate::qualified::is_qualified(name_sym);
            let current_package = self.current_package();
            let current_package_sym = self.current_package_sym();
            let qualified_name = if let Some(stripped) = name_str.strip_prefix("GLOBAL::") {
                stripped.to_string()
            } else if current_package_sym == crate::symbol::wk::global_package()
                // A same-named declared package around it makes the role a
                // nested `R::R`, as for a class (#22311).
                || (name_str == current_package && !self.types.is_known_package(&current_package))
                || *name_is_prequalified
            {
                name_str.clone()
            } else {
                // A *nested* declared name is qualified by the enclosing package
                // like any other, exactly as `exec_register_class_op` does it:
                // `module M { my role A::B { } }` declares `M::A::B`, so
                // `M::A::B` (and the relative `A::B`) both resolve. Leaving a
                // compound name bare registered `TAP.rakumod`'s `my role
                // Entry::Handler` as a global `Entry::Handler`, so its own
                // `my class State does TAP::Entry::Handler` found no such role.
                crate::qualified::qualified(current_package_sym, name_sym)
                    .as_str()
                    .to_string()
            };
            // A `my role` is stored under its declaration-site storage name
            // (ADR-0047 P1, #9894); see `lexical_role_storage_name`.
            let source_qualified_name = qualified_name;
            let bound =
                self.env()
                    .get(&source_qualified_name)
                    .and_then(|bound| match bound.view() {
                        ValueView::Package(storage) => Some(storage),
                        _ => None,
                    });
            let (qualified_name, is_mangled) = self.types.lexical_role_storage_name(
                &name_str,
                &source_qualified_name,
                &current_package,
                source_compound_name.is_some(),
                if *is_lexical { *decl_id } else { 0 },
                bound,
            );
            self.types
                .note_lexical_package_member(Symbol::intern(&qualified_name));
            // The program's parse already registered a declarative role so
            // that a following BEGIN could inspect or compose it. Preserve
            // that identity and install bodies compiled in the unit's scope.
            let plain_parse_composed = !*is_lexical
                && type_params.is_empty()
                && type_param_defs.is_empty()
                && self
                    .dispatch
                    .parse_composed_role_decls
                    .contains_key(decl_id)
                && self.types.is_role(&qualified_name);
            // A role its declarator's HOW already built keeps what the HOW
            // did to it: rakudo builds a declaration's role once, however
            // often the block around it is entered (#9926).
            let how_built = self.types.how_built_role(*decl_id, &qualified_name);
            if plain_parse_composed || how_built.is_some() {
                if pass.hoisted {
                    return Ok(());
                }
                let (role_id, role_index) = self
                    .dispatch
                    .parse_composed_role_decls
                    .remove(decl_id)
                    .or(how_built)
                    .expect("the role site has an identity");
                let adopted = self.types.adopt_unit_compiled_role_methods(
                    &qualified_name,
                    role_id,
                    role_index,
                    method_decls,
                    compiled_fns,
                );
                // Its body runs where a class composes it at run time (a
                // mixin, a pun, a class the parse did not compose) as the
                // unit compiled it, over this frame's variables (#20911).
                if !deferred_body_ops.is_empty() {
                    for slot in body_bind_source_slots {
                        self.box_decl_local_cell(code, *slot as usize);
                    }
                    self.redeclare_parse_composed_role_multis(&qualified_name, deferred_body_ops)?;
                    self.adopt_unit_compiled_role_body(&qualified_name, role_id, deferred_body_ops);
                    self.record_role_body_bind_cells(code, &qualified_name, body_bind_source_slots);
                }
                self.capture_declared_role_method_envs(
                    code,
                    &qualified_name,
                    method_outer_lexical_slots,
                    type_param_defs,
                    Some(role_id),
                );
                self.capture_declared_role_subs(
                    code,
                    &qualified_name,
                    type_param_defs,
                    method_outer_lexical_slots,
                );
                if adopted {
                    self.types.registry_mut().bump_method_generation();
                }
                self.types
                    .give_role_captures_to_composed_classes(&qualified_name, role_id);
                if is_mangled {
                    self.bind_lexical_role_names(
                        &qualified_name,
                        &source_qualified_name,
                        &name_str,
                    );
                }
                // The declaration's value is the role, as for one it registers.
                self.types.last_registered_role_key = Some(qualified_name.clone());
                return Ok(());
            }
            // If the short name was suppressed by an earlier lexical type with
            // the same name, re-enable it before registering the new role.
            self.types.unsuppress_name(&name_str);
            self.note_amp_param_shadowed_names(type_param_defs);
            let is_hoisted_shell = pass.hoisted;
            // A body `my $w := $z` aliases the declaring frame's `$z`, but the
            // body is deferred to composition, which runs it as a separate
            // chunk -- possibly in another frame -- that reaches `$z` by name
            // only. Box each such source into a shared cell (slot and env
            // alike) now, while this frame owns it, so the composition-time
            // bind adopts that cell and the frame's later writes and the
            // composed methods that capture `$w` stay on one container
            // (#11087; ADR-0018's shared-cell rule for captured lexicals).
            if !is_hoisted_shell {
                for slot in body_bind_source_slots {
                    self.box_decl_local_cell(code, *slot as usize);
                }
            }
            // `use` is BEGIN-time: the body's imports are in scope for the
            // declaration itself (its parents, attribute traits, nested types).
            self.run_role_body_uses_at_declaration(&qualified_name, deferred_body_ops)?;
            self.register_role_body_parent_types(
                &qualified_name,
                deferred_body_ops,
                type_params,
                parent_ops,
            )?;
            if !is_hoisted_shell {
                self.drop_superseded_role_multis(&qualified_name, deferred_body_ops);
            }
            loan_env!(
                self,
                register_role_decl(
                    &qualified_name,
                    type_params,
                    type_param_defs,
                    body_plan,
                    *is_rw,
                    language_version,
                    own_attribute_names,
                    body_used_modules,
                    body_declared_types,
                    attr_decls,
                    method_name_chunks,
                    method_decls,
                    *is_stub,
                    our_scope_violation.as_deref(),
                    parent_ops,
                    deferred_body_ops,
                    compiled_fns,
                    *role_id,
                    is_hoisted_shell,
                )
            )?;
            // A `my role` declared by the EVAL string itself is EVAL-local and
            // gets torn down with it (`system_eval_string`). One declared while
            // a MODULE is loading is not: the module's compunit outlives the
            // EVAL that happened to trigger the load, and re-`use`ing it later
            // re-runs only its `sub EXPORT`, never its mainline — so a role the
            // mainline declared has to still be there. Dropping it made the
            // second `EVAL 'use if'` in a process die with "Slang activation:
            // 'Actions' is not a known role" (the pragma's own test suite does
            // exactly this five times).
            // A role under a storage name of its own stays, as a `my class` does:
            // no other name reaches it, and a class, mixin or closure the unit
            // returned still composes it (#23570).
            if self.env().contains_key("__mutsu_in_eval")
                && !self.module.module_load_active()
                && !name_is_qualified
                && !is_mangled
                && *is_lexical
            {
                self.env_mut().insert(
                    MetaNs::EvalRole.owned_key_for_str(&qualified_name),
                    Value::TRUE,
                );
            }
            // Link `is Parent` references on this role to the lexical class visible
            // in this scope (which may be stored under a mangled name), matching
            // the class-parent remapping in `exec_register_class_op`.
            self.remap_role_parents_via_env(&qualified_name);
            // An `is export`ed `subset` declared directly in the role body is
            // a COMPILE-TIME declaration in rakudo, not a composition-time side
            // effect: `role PDF::COS { my subset IndRef of Pair is export(:IndRef)
            // … }` makes `IndRef` importable the moment `PDF::COS` is loaded,
            // long before any class composes the role. Register it here as well
            // as at composition — see `register_role_body_exported_subsets`.
            self.register_role_body_exported_subsets(
                &qualified_name,
                deferred_body_ops,
                type_params,
            );
            // A hoisted forward-reference registration runs before the unit's
            // lexicals exist: a body `my constant` waits for the real
            // declaration, which initialises it once (#16255).
            self.register_role_body_lexical_types(
                &qualified_name,
                deferred_body_ops,
                type_params,
                !pass.hoisted,
            )?;
            self.resolve_role_signature_types(&qualified_name, *role_id)?;
            self.register_role_body_exported_subs(
                &qualified_name,
                deferred_body_ops,
                pass.hoisted,
            )?;
            // The body's `BEGIN`s run once, as the role is declared (#21001).
            if !pass.hoisted {
                self.run_role_body_begins(&qualified_name, *role_id, deferred_body_ops)?;
                // They wrote the declaring scope's lexicals into env by name
                // and queued a caller-var writeback: claim it into this
                // frame's slots now, as a class body's statements do. In a
                // `package`/`module` body nothing else would, since the
                // body's exit restores only the slots the body names
                // itself (#21008).
                self.apply_pending_caller_var_writeback(code);
            }
            // A role declared in a CLASS body (`unit class UA; role Connection
            // { … }`) is scoped to that class, like a nested `my class`. Record
            // the short name so `resolve_suppressed_type` resolves it through the
            // owner package chain from the class's own methods — the bare env
            // alias does not outlive the class body.
            if !name_is_qualified && self.types.has_class(&current_package) {
                self.types.register_class_scoped_short_name(&name_str);
            } else if !name_is_qualified
                && current_package_sym != crate::symbol::wk::global_package()
                && source_qualified_name != name_str
                && !self.types.is_role(&current_package)
            {
                // A role a module or package block declared (#18481).
                self.types.register_package_block_type(
                    Symbol::intern(&source_qualified_name),
                    Symbol::intern(&qualified_name),
                );
            }
            if *is_export && !self.module.suppress_exports {
                // The compiler may have pre-qualified the role name
                // (e.g. `R1` → `GH2613::R1`) when compiling under a
                // `unit module`. Exports use the short bare name and
                // the originating package, so split the qualified name.
                let (export_pkg, export_short) =
                    if let Some((pkg, short)) = crate::qualified::split_qualified(name_sym) {
                        (pkg.as_str().to_string(), short.as_str().to_string())
                    } else {
                        (current_package, name_str.clone())
                    };
                self.register_exported_var(export_pkg, export_short, export_tags.clone());
            }
            // Store language revision metadata from the version captured at parse time
            self.types
                .store_language_revision_from_version(&qualified_name, language_version);
            // Compile role method bodies to bytecode. A hoisted
            // forward-reference shell is skipped for the same reason the class
            // side skips it (see `exec_register_class_op`): `add_role_decl_plan`
            // leaves every `compiled_routine_key` `None` for a shell, so this
            // pass would compile every body from scratch only for the real,
            // source-position declaration to replace the whole `MethodDef` set
            // moments later.
            if !is_hoisted_shell {
                self.compile_role_methods(&qualified_name);
            }
            // See `exec_register_class_op`: a declaration does not set the topic.
            if !is_mangled {
                self.record_compound_type_binding(Symbol::intern(&qualified_name), name_sym);
            }
            if is_mangled {
                self.bind_lexical_role_names(&qualified_name, &source_qualified_name, &name_str);
            } else if !self
                .qualified_identity_binding_is_redundant(&qualified_name, &qualified_name)
            {
                self.env_mut().insert(
                    qualified_name.clone(),
                    Value::package(Symbol::intern(&qualified_name)),
                );
            }
            if !is_mangled && qualified_name != name_str {
                self.env_mut().insert(
                    name_str.clone(),
                    Value::package(Symbol::intern(&qualified_name)),
                );
            }
            if let Some(alias) = source_compound_name
                .clone()
                .filter(|alias| !self.has_type_direct(alias))
            {
                // See the class twin: a module mainline's qualified spelling
                // is a package symbol of the program (#7817).
                let value = Value::package(Symbol::intern(&qualified_name));
                if self.at_module_toplevel()
                    && crate::qualified::is_qualified(Symbol::intern(&alias))
                    && !self.env().contains_key(&alias)
                {
                    self.bind_package_symbol(alias, value);
                } else {
                    self.env_mut().insert(alias, value);
                }
            }
            // When a role is declared with an already-qualified name
            // (e.g. the compiler pre-qualified `role R1` inside
            // `unit module GH2613` to `GH2613::R1`), also register the
            // short name `R1`, package-scoped to the declaring package
            // rather than global (mirrors the class path above — see
            // todo/tickets/package-short-name-alias-is-global.md).
            // `qualified_name == name_str`, so the name's own split is the
            // qualified name's.
            if !is_mangled
                && qualified_name == name_str
                && let Some((parent, short)) = crate::qualified::split_qualified(name_sym)
            {
                let (parent, short) = (parent.as_str().to_string(), short.as_str().to_string());
                // Do not shadow built-in types (e.g. `role Cro::HTTP::Middleware::Pair`
                // must not make the bare name `Pair` resolve to the user role, which
                // would break every `when Pair` in the process). Mirrors the same
                // guard on the class path above.
                if !short.is_empty() && short != qualified_name && !Self::is_builtin_type(&short) {
                    crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
                        .entry(parent)
                        .or_default()
                        .entry(short)
                        .insert_entry(qualified_name.clone());
                }
            }
            // A role's non-declaration body statements are NOT run here. Rakudo
            // runs a role body once per *composition* (`class C does R`, a pun,
            // or a `but`/`does` mixin), never at the declaration itself:
            //
            //     role R { say "BODY" }               # prints nothing
            //     role R { say "BODY" }; class C does R { }   # prints BODY once
            //
            // The composition-time run lives in `registration_class_decl.rs`.

            // `is array_type(...)` is a core trait, applied to each composing
            // class (`runtime::array_type_trait`).
            self.types
                .record_role_array_type_trait(&qualified_name, custom_traits);
            self.apply_implementation_detail_argument(&qualified_name, custom_traits)?;

            // Gather deferred custom traits from role registration
            let role_deferred = self
                .types
                .get_role_def(&qualified_name)
                .map(|r| r.deferred_custom_traits)
                .unwrap_or_default();

            // Dispatch custom `is` traits via trait_mod:<is> if defined, once
            // per declaration, as rakudo runs them once, at compile time:
            // - a hoisted forward registration runs before the unit's
            //   lexicals exist and is registered again in place, so it runs
            //   none (#22071);
            // - a nested `our` declaration's shell is its compile-time
            //   declaration and runs them (#22078), as for a class (#12708);
            // - the in-place registration, repeated on every entry of the
            //   enclosing code, runs them only if neither the shell nor an
            //   earlier entry did (#22078). A `my role` has no shell, so its
            //   first entry runs them; what they record about the role in
            //   side tables persists, but the role's re-registration on a
            //   later entry rebuilds its definition from the declaration.
            let traits_already_ran = *decl_id != 0
                && self
                    .types
                    .registry()
                    .nested_shell_traits_applied
                    .contains(decl_id);
            let traits_run_here = (!pass.hoisted || pass.hoisted_nested) && !traits_already_ran;
            let has_trait_mod =
                traits_run_here && self.has_registry_or_lexical_trait_mod("trait_mod:<is>");
            let untaken_trait = (traits_run_here && !has_trait_mod)
                .then(|| user_type_trait(custom_traits))
                .flatten();
            if let Some(unknown) = untaken_trait
                && !self.has_any_trait_mod_is()
            {
                return Err(self.types.unknown_parent_error(&qualified_name, unknown));
            }
            if has_trait_mod && (!custom_traits.is_empty() || !role_deferred.is_empty()) {
                let type_obj = Value::package(Symbol::intern(&qualified_name));
                for (trait_name, trait_arg) in custom_traits {
                    // Skip internal markers (e.g. hoisted); they are not real `is` traits.
                    if trait_name.starts_with("__")
                        || crate::runtime::array_type_trait::is_array_type_trait(trait_name)
                        || trait_name == crate::runtime::implementation_detail_types::TRAIT_NAME
                    {
                        continue;
                    }
                    let trait_value = match trait_arg {
                        Some(arg) => self.eval_decl_trait_arg(arg)?,
                        None => Value::TRUE,
                    };
                    let named_arg = Value::pair(trait_name.clone(), trait_value);
                    match self.vm_call_trait_mod_is(vec![type_obj.clone(), named_arg]) {
                        Ok(_) => {}
                        Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                            return Err(self
                                .types
                                .unknown_parent_error(&qualified_name, trait_name));
                        }
                        Err(err) => return Err(err),
                    }
                }
                // Dispatch deferred unknown parents as custom traits (no
                // args); fall back to the unknown-parent diagnosis if no
                // candidate actually matches this shape (see the matching
                // comment on the class-registration site above).
                for trait_name in &role_deferred {
                    let args = parent_ops
                        .iter()
                        .find(|op| same_trait_spelling(op.name.as_str(), trait_name))
                        .and_then(|op| op.args.as_deref());
                    let named_arg = self.deferred_trait_argument(trait_name, args)?;
                    match self.vm_call_trait_mod_is(vec![type_obj.clone(), named_arg]) {
                        Ok(_) => {}
                        Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                            return Err(self
                                .types
                                .unknown_parent_error(&qualified_name, trait_name));
                        }
                        Err(err) => return Err(err),
                    }
                }
            }
            // Traits that were refused in the shell, or whose candidate is
            // declared in the same code, are left to the declaration in place.
            if (!pass.hoisted || (pass.hoisted_nested && untaken_trait.is_none())) && *decl_id != 0
            {
                self.types
                    .registry_mut()
                    .nested_shell_traits_applied
                    .insert(*decl_id);
            }

            if declared_early(custom_traits) {
                let mut registry = self.types.registry_mut();
                if let Some(role_id) = registry.roles.get(&qualified_name).map(|r| r.role_id) {
                    registry.how_built_roles.insert(*decl_id, role_id);
                }
            }

            // A role declared inside a routine closes over that routine's
            // lexicals exactly like a class does; its methods are stored on the
            // `RoleDef`, so the class-side pass never reaches them. Recording
            // the capture here means `compose_role_into_class`'s `md.clone()`
            // carries it into every composing class.
            self.capture_declared_role_method_envs(
                code,
                &qualified_name,
                method_outer_lexical_slots,
                type_param_defs,
                None,
            );
            self.record_role_body_bind_cells(code, &qualified_name, body_bind_source_slots);
            self.capture_declared_role_subs(
                code,
                &qualified_name,
                type_param_defs,
                method_outer_lexical_slots,
            );
            // A class composed before this registration ran (a hoisted shell)
            // copied the role's methods and attributes without these captures.
            self.types
                .give_role_captures_to_composed_classes(&qualified_name, *role_id);

            // A role declared through a superseded `role` declarator (or a
            // role-kind slang declarator) is built with that declarator's HOW.
            if let Some(keyword) = declarator.clone()
                && let Some(how_type) = self.declarator_how_type(&keyword)
            {
                let has_user_compose =
                    self.install_custom_class_how(&qualified_name, how_type, false)?;
                // The declaration expression (`(role { })`) evaluates to the
                // candidate-keyed type object, whose `.HOW` is keyed apart from
                // the group's.
                let role_id = self
                    .types
                    .registry()
                    .roles
                    .get(&qualified_name)
                    .map(|r| r.role_id);
                let how = self
                    .types
                    .registry()
                    .class_how_values
                    .get(&qualified_name)
                    .cloned();
                let mut composed_by = None;
                if let (Some(role_id), Some(how)) = (role_id, how)
                    && role_id != 0
                {
                    let candidate =
                        crate::runtime::types::role_candidate_type_name(&qualified_name, role_id);
                    // Rakudo builds the role's own (candidate) metaobject with
                    // the superseding HOW; the role group keeps its default.
                    self.types
                        .registry_mut()
                        .class_how_values
                        .remove(&qualified_name);
                    self.types
                        .registry_mut()
                        .class_how_values
                        .insert(candidate.clone(), how.clone());
                    if !is_hoisted_shell {
                        self.types
                            .registry_mut()
                            .how_built_roles
                            .insert(*decl_id, role_id);
                        self.declare_drive_role_how_protocol(
                            &how,
                            &candidate,
                            &qualified_name,
                            role_id,
                            method_decls,
                        )?;
                    }
                    composed_by = Some((how, candidate));
                }
                // The HOW's own `compose` runs as the declaration completes,
                // with the role's (candidate) type object, as rakudo composes a
                // role at the end of its declaration; its `callsame` reaches the
                // native role compose (#18081). A hoisted forward-reference shell is
                // registered again in place, which composes it. One the parse
                // composed already (#20911) was adopted above.
                if has_user_compose
                    && !is_hoisted_shell
                    && let Some((how, candidate)) = composed_by
                {
                    let type_obj = Value::package(Symbol::intern(&candidate));
                    self.try_compiled_method_or_interpret(how, "compose", vec![type_obj])?;
                }
            }

            self.record_module_owned_type(&qualified_name);
            self.types.last_registered_role_key = Some(qualified_name.clone());

            Ok(())
        } else {
            Err(RuntimeError::new("RegisterRole expects RoleDecl"))
        }
    }

    // Cost: O(n + p + e), n = type name bytes, p = predicate AST size, e = export tags.
    pub(super) fn exec_register_subset_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        predicate_closure: Option<Value>,
        refinement: Option<Value>,
    ) -> Result<Symbol, RuntimeError> {
        let stmt = &code.stmt_pool[idx as usize];
        if let Stmt::SubsetDecl {
            spans: _,
            name,
            base,
            predicate,
            version,
            is_export,
            export_tags,
            // Applied by `ApplyPackageTrait` ops the compiler emits after
            // this registration.
            custom_traits: _,
            is_my,
            decl_id,
            // Only the RakuAST converter cares whether the base type was
            // written out; execution treats an implied `Any` as an `Any`.
            base_is_explicit: _,
        } = stmt
        {
            let resolved_name = name.resolve();
            let subset_package = self.current_package();
            let registered = loan_env!(
                self,
                register_subset_decl(
                    &resolved_name,
                    base,
                    predicate.as_ref(),
                    predicate_closure,
                    refinement,
                    version,
                    *is_my,
                    *decl_id
                )
            );
            self.types.note_lexical_package_member(registered);
            // A subset declared in a CLASS body (`class Req { subset Method of
            // Str … }`) is scoped to that class, exactly like a nested `my class`.
            // Record the short name so `resolve_suppressed_type` resolves it
            // through the owner package chain from the class's own methods and
            // during construction — the bare env alias `register_subset_decl`
            // leaves behind does not outlive the class body.
            let name_split = crate::qualified::split_qualified(*name);
            if name_split.is_none() && self.types.has_class(&subset_package) {
                self.types.register_class_scoped_short_name(&resolved_name);
            }
            // When a subset is declared `is export` inside a module, record it
            // in the export table so `import M` (and `use M`) can find it.
            // The subset type itself is already registered under its bare name
            // in the global env by `register_subset_decl`, so importing only
            // needs to make `import M` succeed (and validate export tags).
            if *is_export && !self.module.suppress_exports {
                let (export_pkg, export_short) = if let Some((pkg, short)) = name_split {
                    (pkg.as_str().to_string(), short.as_str().to_string())
                } else {
                    (self.current_package(), resolved_name)
                };
                self.register_exported_var(export_pkg, export_short, export_tags.clone());
            }
            Ok(registered)
        } else {
            Err(RuntimeError::new("RegisterSubset expects SubsetDecl"))
        }
    }
}
