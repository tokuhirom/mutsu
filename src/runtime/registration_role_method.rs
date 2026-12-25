//! Named passes of `register_role_decl` (ADR-0019 D0): the `method` /
//! `submethod` arm of the role-body walk. Pure mechanical extraction from
//! `registration_role.rs` — no behavior change.

use super::registration_class::make_delegation_method;
use super::registration_role_decl::RoleDeclCx;
use super::*;
use crate::ast::HandleSpec;

impl Interpreter {
    /// The `method` arm of the role-body walk: validate the declaration and
    /// install its `MethodDef` (and `handles` forwarders) on the role.
    pub(super) fn role_body_method_decl(
        &mut self,
        cx: &mut RoleDeclCx<'_>,
    ) -> Result<(), RuntimeError> {
        // ADR-0019 D3-7: `decl` is precompiled by the compiler at plan
        // lowering (`CompiledRoleDeclPlan::method_decls`) and read here by
        // position via the same cursor `method_name_chunks` already uses
        // (D3-1/D3-3) instead of calling `CompiledMethodDecl::from_stmt` on
        // the raw statement. This walk does not read
        // `is_our`/`custom_traits`/`is_export`/
        // `export_tags` — a role method is never `our`-registered as a
        // package sub and custom traits/exports on a role method are not
        // handled here, matching the walk's original ignored bindings.
        let chunk_idx = cx.method_name_chunk_idx;
        cx.method_name_chunk_idx += 1;
        let decl = cx
            .method_decls
            .get(chunk_idx)
            .cloned()
            .expect("method_decls misaligned with role body walk");
        let name = cx.name;
        // Validate that $!attr references in the method body are declared
        // in this role (same check as for class methods).
        crate::runtime::registration_class_attr::validate_attr_declared_in_class(&cx.attr_ctx(), &decl.body)?;
        // Validate that type constraints in method parameters are resolvable.
        // Undeclared types like A::C should throw X::Parameter::InvalidType.
        // A role nested in an enclosing package (e.g. `unit class A`)
        // registers sibling classes under the qualified name
        // (`A::Identifier`), but a method param may reference them by
        // their short name. The role's own registered name carries the
        // enclosing namespace (`SQL::Abstract::Renderer::SQL`); collect
        // every `::`-prefix of it (`SQL::Abstract::Renderer`,
        // `SQL::Abstract`, `SQL`) so an unqualified sibling type resolves
        // under whichever enclosing package actually declared it. The
        // role's own short name can itself be compound (`Renderer::SQL`),
        // so a single rsplit is not enough.
        let mut enclosing_prefixes: Vec<String> = Vec::new();
        {
            let mut rest = name;
            while let Some((pfx, _)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(rest))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                enclosing_prefixes.push(pfx.to_string());
                rest = pfx;
            }
        }
        // The role's registered short name may omit the enclosing
        // package (a compound role like `Renderer::SQL` is stored
        // without the `unit class` prefix), so also qualify with the
        // current package and its own `::`-prefixes.
        {
            let cur = self.current_package();
            let mut rest = cur.as_str();
            loop {
                if !rest.is_empty() && !enclosing_prefixes.iter().any(|p| p == rest) {
                    enclosing_prefixes.push(rest.to_string());
                }
                match crate::qualified::split_qualified(crate::qualified::known_symbol(rest))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
                {
                    Some((pfx, _)) => rest = pfx,
                    None => break,
                }
            }
        }
        for pd in &decl.param_defs {
            if let Some(tc) = pd.type_constraint.as_deref() {
                // Skip type captures (::T), invocant markers, and role type params
                if crate::qualified::is_type_capture(tc)
                    || tc == "__invocant__"
                    || cx.type_params.iter().any(|tp| tp == tc)
                {
                    continue;
                }
                // Base name of the constraint: strip definedness smiley,
                // coercion `(...)`, and parameterization `[...]`.
                let tc_base = crate::type_smiley::strip_type_smiley(tc);
                let tc_base = tc_base.split(['(', '[']).next().unwrap_or(tc_base);
                // A role may reference its own type in a method param
                // (`role R { method f(R:D $x) }`); the role is not yet in
                // the registry while its methods validate, so accept its
                // own name (full or short) explicitly. "Short" includes the
                // name relative to any enclosing package: `role A::Item`
                // inside `module Core` registers as `Core::A::Item` and names
                // itself `A::Item` (Intl::CLDR's `role CLDR::Item`).
                // A `my role` registers under its declaration-site storage
                // name (`A\u{0}<id>`, ADR-0047); it names itself by the source
                // spelling before the separator.
                let source_name = name.split('\u{0}').next().unwrap_or(name);
                let self_short = crate::qualified::unqualified_part(Symbol::intern(source_name));
                let self_short = self_short.as_str();
                let names_self_relative = enclosing_prefixes.iter().any(|pfx| {
                    crate::qualified::qualified(Symbol::intern(pfx), Symbol::intern(tc_base))
                        .as_str()
                        == source_name
                });
                let resolvable_without_deferred = tc_base == source_name
                    || tc_base == self_short
                    || names_self_relative
                    // A role type parameter carrying a definiteness
                    // smiley (`role R[::T] { method f(T:D $x) }`,
                    // NativeHelpers::CStruct's `LinearArray`). The
                    // bare-`T` check above compares the whole
                    // constraint, so only the base name matches here.
                    || cx.type_params.iter().any(|tp| tp == tc_base)
                    // A type declared in this role's own body (`my enum`,
                    // `my subset`, ...) is not registered until the body
                    // runs; accept its name here.
                    || cx.body_declared_types.contains(tc_base)
                    // ... under its storage name when the signature was already
                    // resolved: only a declaration has one (ADR-0047).
                    || tc_base.contains('\u{0}')
                    // A bare enum member in a method signature is a literal
                    // value constraint, not a type name (`multi method
                    // encode(Text, ...)` where Text is an enum member).
                    || self.enum_bare_value(tc_base).is_some()
                    // ... and so is a sigil-less value constant (#9962).
                    || self.term_value(tc_base).is_some()
                    || crate::env::global_base_contains(tc_base)
                    || self.is_resolvable_type(tc)
                    // Qualify with each enclosing package. `tc_base`, not
                    // `tc`: a decorated constraint (`Column::List(Any)`,
                    // `Event:D`) never matches a registered name verbatim,
                    // so prefixing the undecorated form is the only spelling
                    // that can resolve. And a RELATIVELY qualified name is
                    // exactly what needs prefixing: `unit class SQL::Abstract`
                    // registers its nested `class Column::List` as
                    // `SQL::Abstract::Column::List`, while
                    // `role Distinction { multi method COERCE(Column::List(Any) $c) }`
                    // in the same file names it by the relative `Column::List`
                    // ([#7993]). Gating this walk on an unqualified `tc` left
                    // every such sibling unresolvable.
                    //
                    // [#7993]: https://github.com/tokuhirom/mutsu/issues/7993
                    || enclosing_prefixes
                        .iter()
                        .any(|pfx| self.is_resolvable_type(crate::qualified::qualified_text(pfx, tc_base).as_str()))
                    // Last resort: any registered type known by this
                    // short name. A compound role name in a `unit
                    // package` (`my role Packet::Empty`) leaves the
                    // enclosing package out of both the role name and
                    // `current_package`, so the prefix walk cannot
                    // reach a sibling like `P::DecodeBuffer`; a
                    // short-name match still finds it, mirroring how the
                    // sub pre-pass accepts any type declared in the unit.
                    || (!crate::qualified::is_qualified_str(tc)
                        && self.types.type_known_by_short_name(tc_base));
                if !resolvable_without_deferred {
                    // A type supplied by a module `use`d within this role
                    // body is not yet loaded at registration time (the
                    // body's `use` runs after this validation), so accept
                    // the constraint optimistically if a body import could
                    // still provide it. Applies equally to a qualified name
                    // (`Event::Test`) and a bare one (`Event`): nothing
                    // about either spelling predicts which `use`d module
                    // supplies it (`unit package Outer; class Event is
                    // export; class Event::Test is Event { }` — `Event::Test`
                    // shares no textual prefix with the module name
                    // `Types1` that exports it, #8023), so a name-based match
                    // against the module name is unsound either way. Only a
                    // body `use` of a module that has NOT been loaded yet
                    // defers.
                    //
                    // The optimism is not unconditional, though (#8083): a
                    // GENUINELY mistyped name is never supplied by any
                    // module, and used to be accepted forever with no
                    // re-check, silently dropping the method that named it
                    // once the role composed. Record the pending check so
                    // `compose_role_into_class` can re-run it once this
                    // role's own deferred body -- which runs its `use`
                    // statements -- has actually executed, and reject it
                    // then if the name still does not resolve.
                    if cx
                        .body_used_modules
                        .iter()
                        .any(|m| !self.module.is_module_loaded(m))
                    {
                        cx.role_def
                            .pending_param_type_checks
                            .push(PendingRoleParamTypeCheck {
                                tc: tc.to_string(),
                                tc_base: tc_base.to_string(),
                                enclosing_prefixes: enclosing_prefixes.clone(),
                            });
                    } else {
                        let mut attrs = ValueMap::default();
                        attrs.insert("type".to_string(), Value::str(tc.to_string()));
                        attrs.insert(
                            "message".to_string(),
                            Value::str(format!(
                                "Invalid typename '{}' in parameter declaration.",
                                tc
                            )),
                        );
                        return Err(RuntimeError::typed("X::Parameter::InvalidType", attrs));
                    }
                }
            }
        }
        // ADR-0019 D3-1: see `class_body_method_decl`'s identical comment —
        // the compiler and this walk flatten `SyntheticBlock` identically, so
        // the chunk at this cursor position matches this statement.
        let resolved_method_name = if decl.name_expr.is_some() {
            let chunk = cx
                .method_name_chunks
                .get(chunk_idx)
                .and_then(|c| c.as_ref())
                .expect("method_name_chunks misaligned with role body walk");
            // A computed name may read the role body's own `my constant`
            // (`my constant rname = 'b'; method ::(rname) { ... }`), which is
            // the role's lexical and not left in the declaring env (#17833):
            // show the recorded bindings for the evaluation.
            let constants: Vec<(String, Value)> = self
                .types.registry()
                .role_evaluated_constants
                .iter()
                .filter(|((role, _), _)| role == name)
                .flat_map(|(_, bindings)| bindings.iter().cloned())
                .collect();
            let saved: Vec<(String, Option<Value>)> = constants
                .iter()
                .map(|(k, _)| (k.clone(), self.env.get(k).cloned()))
                .collect();
            for (k, v) in constants {
                self.env.insert(k, v);
            }
            let evaluated = self.run_decl_expr(chunk);
            for (k, v) in saved {
                crate::runtime::registration_class_compose_body::restore_env_entry(&mut self.env, &k, v);
            }
            evaluated?.to_string_value()
        } else {
            // `method d:sym(NAWS)` names its colon pair now (#20670).
            let name = decl.name.resolve();
            self.resolve_deferred_decl_name(&name)?.unwrap_or(name)
        };
        // A method always carries an implicit `*%_` slurpy so callers
        // can pass (or forward) named arguments the signature does not
        // name. Class methods get this via `effective_method_param_defs`
        // at registration; role methods must too, so a role-composed
        // method absorbs stray named args the same way a class-declared
        // one does.
        let effective_param_defs =
            crate::method_signature_shared::effective_method_param_defs(&decl.param_defs, false);
        let effective_params: Vec<String> = effective_param_defs
            .iter()
            .map(|p| p.name.clone())
            .collect();
        // ADR-0019 D3-8c: install by key with the same equality guard as
        // the class walker (D3-8b, decision 4). `add_role_decl_plan`
        // compiled this body with `is_hidden: false` and no auto `@_`
        // detection (matching this walk exactly, no ::?CLASS-style
        // substitution here), so `effective_param_defs` above IS what
        // `compile_method_body` computed — no separate pre-substitution
        // snapshot needed, unlike the class side. A mismatch (or missing
        // key) leaves `compiled_code`/`compiled_fns` `None`, falling back
        // unchanged to the registration-time throwaway compile. Installing
        // here (inside `register_role_decl`, before the `role_candidates`
        // snapshot is cloned) is what makes the per-composing-class
        // recompile disappear for free (design decision 6).
        let matched_compiled_fn = decl
            .compiled_routine_key
            .and_then(|key| cx.compiled_fns.get(&key))
            .filter(|cf| {
                let expected_full_params: Vec<String> =
                    ["self", "__ANON_STATE#", "?CLASS", "?ROLE"]
                        .iter()
                        .map(|s| s.to_string())
                        .chain(effective_params.iter().cloned())
                        .collect();
                cf.params.as_ref() == &expected_full_params
                    && format!("{:?}", cf.param_defs) == format!("{effective_param_defs:?}")
            });
        let installed_compiled_code =
            matched_compiled_fn.map(|cf| cf.code.clone());
        let installed_compiled_fns = matched_compiled_fn.and_then(|cf| cf.compiled_fns.clone());
        // A role method is lexically inside the ROLE, and that is the only
        // anchor a lookup from its body can use: composition rewrites
        // `owner_class` to the COMPOSING class, and `current_package` while a
        // `unit role` body registers is GLOBAL, which anchors nothing. Without
        // the role here, the role compunit's own bare names — imported
        // `constant`s and enum keys, which live in `module_scope_lexicals`
        // keyed by the declaring package — were unreachable from every composed
        // method, and a bareword like `AlphaOpaque` silently degraded to the
        // string `"AlphaOpaque"` (Selkie's `Selkie::Widget` role).
        // `lookup_in_package_chain` walks up the `::` chain, so a role nested
        // in a package still reaches that package's entries too.
        let lexical_package = if name.is_empty() {
            self.current_package_sym()
        } else {
            crate::symbol::Symbol::intern(name)
        };
        // The role's method table owns its declaration's cell (ADR-21055 M1):
        // a trait that wraps the method wraps it there, and each class
        // composing the role forks it.
        let method_cell =
            crate::value::RoutineCell::default().for_method_owner(Symbol::intern(name));
        if decl.multi && (!decl.is_my || decl.is_submethod) {
            method_cell.note_method_family(Symbol::intern(name), Symbol::intern(&resolved_method_name));
        }
        method_cell.note_declared_traits(
            decl.custom_traits.iter().map(|(t, _)| t.as_str()),
            decl.is_hidden_from_backtrace,
            decl.deprecated_message.as_ref(),
        );
        let def = MethodDef {
            value_prototype: decl.value_prototype.map(|site| std::sync::Arc::new(
                crate::value::RoutinePrototype::new(site, method_cell.clone()))),
            syms: Default::default(),
            lexical_package,
            lexical_import_chain: Default::default(),
            params: (effective_params).into(),
            param_defs: (effective_param_defs).into(),
            body: std::sync::Arc::new(decl.body.clone()),
            is_rw: decl.is_rw,
            is_raw: decl.is_raw,
            is_private: decl.is_private,
            is_multi: decl.multi,
            is_my: decl.is_submethod,
            role_origin: None,
            original_role: None,
            return_type: decl.return_type.clone(),
            compiled_code: installed_compiled_code,
            compiled_fns: installed_compiled_fns,
            delegation: None,
            is_default: decl.is_default_candidate,
            deprecated_message: decl.deprecated_message.clone(),
            is_submethod: decl.is_submethod,
            is_hidden_from_backtrace: decl.is_hidden_from_backtrace,
            captured_env: None,
            capture_cell: None,
            source_file: self.current_source_file(),
            role_param_bindings: None,
            nested_capture_index: decl.nested_capture_index,
            captured_readonly: Some(self.lexicals.capture_declaring_readonly_state()),
            routine_cell: method_cell,
            augment_epoch: 0,
        };
        // A role method's custom `is` traits dispatch to a user
        // `trait_mod:<is>` at declaration time, with `$*PACKAGE` the role --
        // exactly when rakudo runs them.
        self.types.registry_mut()
            .roles_in_trait_dispatch
            .push(name.to_string());
        let candidate_idx = cx.role_def.methods.get(&resolved_method_name).map_or(0, |defs| {
            if decl.multi { defs.len() } else { defs.iter().filter(|def| def.is_private != decl.is_private).count() }
        });
        let traits_result = self.apply_method_is_traits(
            name,
            &resolved_method_name,
            &def.params,
            &def.param_defs,
            &decl.body,
            decl.is_rw,
            decl.is_raw,
            super::trait_dynamics::RoutineTraitDynamics::new(if decl.is_our { "our" } else { "" }, if decl.multi { "multi" } else { "" }),
            decl.return_type.as_deref(),
            &decl.custom_traits,
            &def.routine_cell,
            candidate_idx,
        );
        self.types.registry_mut().roles_in_trait_dispatch.pop();
        traits_result?;
        self.types.finish_method_value_prototype(def.value_prototype.as_deref(), name, &resolved_method_name, candidate_idx)?;
        self.types.registry_mut()
            .note_method_value_prototype(Symbol::intern(name), &def);
        // `my method` in roles are role-private, skip method table.
        // Submethods (is_submethod) DO get composed even though
        // is_my is true.
        let is_role_private = decl.is_my && !decl.is_submethod;
        if !is_role_private {
            if decl.multi {
                cx.role_def
                    .methods
                    .entry(resolved_method_name.clone())
                    .or_default()
                    .push(def);
            } else {
                // A public `method STORE` and a private `method !STORE`
                // share the base name but are distinct methods (dispatch
                // filters by is_private). Preserve any existing entry of
                // the opposite privacy instead of overwriting it; only a
                // genuine same-privacy redeclaration replaces the prior
                // non-multi def.
                let entry = cx
                    .role_def
                    .methods
                    .entry(resolved_method_name.clone())
                    .or_default();
                entry.retain(|d| d.is_private != def.is_private || d.is_multi);
                entry.push(def);
            }
        }
        // `handles` on a role method: synthesize forwarder methods.
        if !is_role_private && !decl.handles.is_empty() {
            let source_attr_marker = format!("&{}", resolved_method_name);
            let handles = self.expand_handle_specs(&decl.handles);
            for spec in &handles {
                match spec {
                    HandleSpec::Name(target) => {
                        cx.role_def
                            .methods
                            .entry(target.clone())
                            .or_default()
                            .push(make_delegation_method(&source_attr_marker, target));
                    }
                    HandleSpec::Rename { exposed, target } => {
                        cx.role_def
                            .methods
                            .entry(exposed.clone())
                            .or_default()
                            .push(make_delegation_method(&source_attr_marker, target));
                    }
                    HandleSpec::Wildcard => {
                        cx.role_def
                            .wildcard_handles
                            .push(source_attr_marker.clone());
                    }
                    HandleSpec::Regex(pattern) => {
                        cx.role_def
                            .wildcard_handles
                            .push(format!("{}:regex:{}", source_attr_marker, pattern));
                    }
                    HandleSpec::Type(_) => {}
                    // Expression-backed specs are expanded before this branch.
                    HandleSpec::Expr(_) => {}
                }
            }
        }
        Ok(())
    }

    /// Re-run every param-type check `role_body_method_decl` deferred for
    /// this role (#8083), once its deferred body -- and therefore its `use`
    /// statements -- has actually executed. A name that still does not
    /// resolve is a genuine typo, not a type some `use`d module just hadn't
    /// loaded yet, and is reported the same way an immediately-unresolvable
    /// one already was.
    pub(super) fn revalidate_pending_role_param_type_checks(
        &self,
        pending: &[PendingRoleParamTypeCheck],
    ) -> Result<(), RuntimeError> {
        for check in pending {
            // The role body's own `use` (which has now run) typically
            // leaves its exports bound in `self.env` rather than registering
            // the exact qualified spelling written in the parameter --
            // `Event::Test` resolves through the freshly-bound `Event` ->
            // `Outer::Event` and a package-stash lookup for `Test`, not
            // through a literal `Event::Test` registry entry. This is
            // exactly the indirect lookup `resolve_declared_type_name`
            // already performs for a real reference to the type; reuse it
            // here instead of re-deriving the same resolution.
            let resolved_indirect = self.resolve_declared_type_name(&check.tc_base);
            let resolvable = self.is_resolvable_type(&check.tc)
                || check.enclosing_prefixes.iter().any(|pfx| {
                    self.is_resolvable_type(
                        crate::qualified::qualified_text(pfx, &check.tc_base).as_str(),
                    )
                })
                || (!crate::qualified::is_qualified_str(&check.tc)
                    && self.types.type_known_by_short_name(&check.tc_base))
                || (resolved_indirect != check.tc_base
                    && self.is_resolvable_type(&resolved_indirect));
            if !resolvable {
                let mut attrs = ValueMap::default();
                attrs.insert("type".to_string(), Value::str(check.tc.clone()));
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!(
                        "Invalid typename '{}' in parameter declaration.",
                        check.tc
                    )),
                );
                return Err(RuntimeError::typed("X::Parameter::InvalidType", attrs));
            }
        }
        Ok(())
    }
}
