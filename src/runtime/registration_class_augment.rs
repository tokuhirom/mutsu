use super::registration_class::{
    AttrValidationCtx, ResolvedHandle, make_delegation_method, resolve_role_pseudo_types_in_method,
};
use super::registration_class_body_method_forms::method_sub_form_params;
use super::*;
use crate::ast::HandleSpec;
use crate::symbol::Symbol;
use crate::value::ValueMap;

impl Interpreter {
    pub(crate) fn augment_role_error(&self, name: &str) -> RuntimeError {
        // Built-in roles that are closed but not present in the user registry.
        const BUILTIN_ROLES: &[&str] = &[
            "Positional",
            "Associative",
            "Callable",
            "Iterable",
            "Numeric",
            "Real",
            "Stringy",
            "Mixy",
            "Setty",
            "Baggy",
            "Blob",
            "Buf",
        ];
        // A role declared under a non-GLOBAL package registers package-qualified
        // (`M::R`), so `augment role R` inside that package has to resolve the
        // bare name the same way every other bare type reference does --
        // otherwise an existing role reports X::Augment::NoSuchType instead of
        // the X::Syntax::Augment::Illegal that a *closed* role earns.
        let exists = self.types.registry().roles.contains_key(name)
            || self.types.registry().classes.contains_key(name)
            || self.resolve_bare_type_name(name).is_some()
            || crate::runtime::utils::is_known_type_constraint(name)
            || BUILTIN_ROLES.contains(&name);
        if exists {
            let message = format!("Cannot augment {} because it is closed", name);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(message.clone()));
            let ex = Value::make_instance(
                crate::sym!("X::Syntax::Augment::Illegal"),
                attrs,
            );
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(ex));
            err
        } else {
            let message = format!("You tried to augment role {}, but it does not exist", name);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(message.clone()));
            attrs.insert("package-kind".to_string(), Value::str("role".to_string()));
            attrs.insert("package".to_string(), Value::str(name.to_string()));
            let ex = Value::make_instance(
                crate::sym!("X::Augment::NoSuchType"),
                attrs,
            );
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(ex));
            err
        }
    }


    /// Augment an existing class by adding methods (and attributes) from the body.
    /// This implements `augment class ClassName { ... }` (monkey-patching).
    pub(crate) fn augment_class(
        &mut self,
        name: &str,
        body: &[Stmt],
        does_roles: &[String],
        lexical_import_chain: &[Symbol],
    ) -> Result<(), RuntimeError> {
        self.caches.clear_private_zeroarg_method_cache();
        // `augment class C` inside a non-GLOBAL package names the qualified
        // declaration `M::C`, the same as every other bare type reference.
        let qualified = self.resolve_bare_type_name(name);
        let name: &str = qualified.as_deref().unwrap_or(name);
        // Check if the class exists (user-defined or builtin)
        let is_builtin = !self.types.registry().classes.contains_key(name);
        if is_builtin {
            // For builtin types, create a minimal class def so we can add methods
            const BUILTIN_TYPES: &[&str] = &[
                "Mu",
                "Any",
                "Cool",
                "Int",
                "Num",
                "Str",
                "IntStr",
                "NumStr",
                "RatStr",
                "ComplexStr",
                "Allomorph",
                "Bool",
                "Rat",
                "FatRat",
                "Complex",
                "Array",
                "Hash",
                "List",
                "Map",
                "Set",
                "Bag",
                "Mix",
                "Range",
                "Pair",
                "IO",
                "IO::Path",
                "IO::Handle",
                "Regex",
                "Match",
                "Junction",
                "Exception",
                "Failure",
                "Version",
                "Nil",
                "Block",
                "Code",
                "Routine",
                "Sub",
                "Method",
                "Seq",
                "Slip",
                "Whatever",
                "WhateverCode",
                "HyperWhatever",
                "Callable",
                "Numeric",
                "Real",
                "Stringy",
                "Positional",
                "Associative",
                "Order",
                "Endian",
                "Proc",
                "Capture",
                "DateTime",
                "Date",
                "Dateish",
                "Instant",
                "Duration",
            ];
            if !BUILTIN_TYPES.contains(&name) {
                let message = format!("You tried to augment class {}, but it does not exist", name);
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("message".to_string(), Value::str(message.clone()));
                attrs.insert("package-kind".to_string(), Value::str("class".to_string()));
                attrs.insert("package".to_string(), Value::str(name.to_string()));
                let ex = Value::make_instance(
                    crate::sym!("X::Augment::NoSuchType"),
                    attrs,
                );
                let mut err = RuntimeError::new(message);
                err.exception = Some(Box::new(ex));
                return Err(err);
            }
            // Create a minimal entry for the builtin type
            self.types.registry_mut()
                .classes
                .entry(name.to_string())
                .or_default();
        }

        let saved_package = self.current_package();
        // The augmented class owns the method for dispatch, but imports used
        // by its body belong to the compunit that declared the augment.
        let lexical_package = if crate::qualified::is_global_package(self.current_package_sym()) {
            self.module
                .module_load_stack
                .last()
                .map(|module| Symbol::intern(module))
                .unwrap_or_else(|| Symbol::intern(name))
        } else {
            self.current_package_sym()
        };
        self.set_current_package(name.to_string());

        // Process body statements and add methods/attributes to the existing class
        // ADR-0019 D3-6: BUILD/TWEAK's `:$!attr` validation (below) needs the
        // full set of attribute names visible on this class — those already
        // registered plus any this augmentation itself declares — matching
        // the class walker's pre-scanned `class_own_attrs` (confirmed against
        // `raku`: `augment class Foo { method BUILD(:$!y) {} }` with no
        // declared `$.y`/`$!y` anywhere reports X::Attribute::Undeclared).
        let mut own_attrs: HashSet<String> = self
            .types.registry()
            .classes
            .get(name)
            .map(|cd| cd.attributes.iter().map(|a| a.name.clone()).collect())
            .unwrap_or_default();
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::HasDecl { .. } = stmt {
                own_attrs.insert(
                    crate::opcode::CompiledAttrDecl::from_stmt(
                        stmt,
                        crate::opcode::AttrDeclChunks::default(),
                    )
                    .name,
                );
            }
        }
        for stmt in crate::ast::scope_members(body) {
            match stmt {
                Stmt::MethodDecl { .. } => {
                    // ADR-0019 D3-4: shared typed mirror of `Stmt::MethodDecl`
                    // (see `CompiledMethodDecl`, D3-2/D3-3). Unlike the class
                    // and role walkers, `augment_class` has no compiled
                    // declaration plan (`Stmt::AugmentClass` still indexes
                    // `stmt_pool`), so a computed `name_expr` is still
                    // evaluated from the raw AST here rather than through a
                    // precompiled `method_name_chunks` cursor.
                    let decl = crate::opcode::CompiledMethodDecl::from_stmt(stmt);
                    // ADR-0019 D3-6: matching the class walker, an augmented
                    // BUILD/TWEAK submethod's `:$!attr` parameters must refer
                    // to declared attributes; reject undeclared ones with
                    // X::Attribute::Undeclared.
                    {
                        let mn = decl.name.resolve();
                        if mn == "BUILD" || mn == "TWEAK" {
                            for pd in &decl.param_defs {
                                if pd.name.starts_with('!') && pd.name != "!" {
                                    let attr_name = &pd.name[1..];
                                    if !own_attrs.contains(attr_name) {
                                        let ctx = AttrValidationCtx {
                                            attrs: &own_attrs,
                                            pkg_name: name,
                                            pkg_kind: "class",
                                        };
                                        let err = crate::runtime::registration_class_attr::undeclared_attr_error(&ctx, attr_name, "!");
                                        self.set_current_package(saved_package);
                                        return Err(err);
                                    }
                                }
                            }
                        }
                    }
                    let resolved_method_name = if let Some(expr) = &decl.name_expr {
                        self.eval_block_value(&[Stmt::Expr(expr.clone())])?
                            .to_string_value()
                    } else {
                        decl.name.resolve()
                    };
                    let mut effective_param_defs =
                        crate::method_signature_shared::effective_method_param_defs(
                            &decl.param_defs,
                            false,
                        );
                    // Raku methods never get an implicit `*@_` (unlike subs)
                    // -- a signature-less method body that reads a bare `@_`
                    // directly (ADR-0019 D3-9's precomputed
                    // `decl.uses_bare_positional_args`) is rejected instead:
                    // the installed body below is swapped for the synthetic
                    // die-only body, mirroring `class_body_method_decl`.
                    let needs_placeholder_die =
                        crate::method_signature_shared::needs_direct_positional_placeholder_die_from_flag(
                            decl.param_defs.is_empty(),
                            decl.uses_bare_positional_args,
                            &mut effective_param_defs,
                        );
                    let effective_params: Vec<String> = effective_param_defs
                        .iter()
                        .map(|p| p.name.clone())
                        .collect();
                    let method_cell = crate::value::RoutineCell::default();
                    method_cell.note_declared_traits(
            decl.custom_traits.iter().map(|(t, _)| t.as_str()),
            decl.is_hidden_from_backtrace,
            decl.deprecated_message.as_ref(),
        );
                    let prototype = decl.value_prototype.map(|site| std::sync::Arc::new(
                        crate::value::RoutinePrototype::new(site, method_cell.clone())));
                    let def = MethodDef {
                        value_prototype: prototype.clone(),
                        syms: Default::default(),
                        lexical_package,
                        lexical_import_chain: lexical_import_chain.into(),
                        params: (effective_params.clone()).into(),
                        param_defs: (effective_param_defs.clone()).into(),
                        body: std::sync::Arc::new(if needs_placeholder_die {
                            crate::method_signature_shared::direct_positional_placeholder_die_body()
                        } else {
                            decl.body.clone()
                        }),
                        is_rw: decl.is_rw,
                        is_raw: decl.is_raw,
                        is_private: decl.is_private,
                        is_multi: decl.multi,
                        // ADR-0019 D3-5: mirror the class/role walkers, which
                        // store `is_submethod` here (inheritance filtering),
                        // not the raw parser `is_my` flag — `my method` is
                        // gated out of the method table entirely below, so by
                        // construction the stored `MethodDef` only needs
                        // `is_my` to mean "is this a submethod".
                        is_my: decl.is_submethod,
                        role_origin: None,
                        original_role: None,
                        return_type: decl.return_type.clone(),
                        compiled_code: None,
                        compiled_fns: None,
                        delegation: None,
                        is_default: decl.is_default_candidate,
                        deprecated_message: decl.deprecated_message.clone(),
                        is_submethod: decl.is_submethod,
                        is_hidden_from_backtrace: decl.is_hidden_from_backtrace,
                        captured_env: None,
                        capture_cell: None,
                        source_file: self.current_source_file(),
                        role_param_bindings: None,
                        nested_capture_index: None,
                        captured_readonly: Some(self.lexicals.capture_declaring_readonly_state()),
                        routine_cell: method_cell.clone(),
                        augment_epoch: 0,
                    };
                    // ADR-0019 D3-5: `my method`/`our method` are not part of
                    // the class method table — only callable as functions,
                    // registered below — matching the class walker's
                    // `is_lexical_only`/`is_our_only` gating (confirmed
                    // against `raku`: `augment class Foo { my method secret
                    // {...} }` leaves `Foo.can('secret')` empty). Submethods
                    // still go in the table even though they also carry
                    // `is_my=true` from the parser.
                    let is_lexical_only = decl.is_my && !decl.is_submethod;
                    let is_our_only = decl.is_our;
                    let mut candidate_idx = 0;
                    // #10234: the core type itself declares `only` this method.
                    if !is_lexical_only
                        && !is_our_only
                        && !decl.is_private
                        && let Some(message) =
                            crate::builtins::method_introspection::augment_core_method_conflict(
                                name,
                                &resolved_method_name,
                                decl.multi,
                            )
                    {
                        return Err(RuntimeError::new(message));
                    }
                    // ADR-0019 F4c-9b: single write through the registry
                    // mutator API -- augment mutates the already-registered
                    // `ClassDef`, but there is no `ClassDef::methods` left to
                    // mutate in place, so the conflict check reads the
                    // canonical table directly instead of the local
                    // short-lived `class_def` borrow the pre-9b dual-write
                    // needed.
                    if !is_lexical_only
                        && !is_our_only
                        && self.types.registry().classes.contains_key(name)
                    {
                        let owner = Symbol::intern(name);
                        let method_sym = Symbol::intern(&resolved_method_name);
                        if decl.multi {
                            let mut def = def;
                            def.augment_epoch = crate::runtime::resolution::next_decl_order().max(1);
                            self.types.freeze_subclass_dispatchers(owner, method_sym, def.augment_epoch);
                            candidate_idx = self.types.registry_mut().push_user_method(owner, method_sym, def);
                        } else {
                            // Check for duplicate non-multi method
                            // definition. Only error if the existing
                            // method was defined in this class (not
                            // composed from a role) AND shares the same
                            // privacy — a private `method !foo` and a
                            // public `method foo` live in separate
                            // namespaces and do not collide (confirmed
                            // against `raku`), matching the class
                            // walker's privacy-aware check (ADR-0019
                            // D3-5).
                            let new_is_private = def.is_private;
                            if let Some(existing) = self
                                .types.registry()
                                .user_method_overloads(name, &resolved_method_name)
                            {
                                let conflicts = existing.iter().any(|m| {
                                    m.role_origin.is_none() && m.is_private == new_is_private
                                });
                                if conflicts {
                                    return Err(RuntimeError::new(format!(
                                        "Package '{}' already has a method '{}' (did you mean to declare a multi method?)",
                                        name, resolved_method_name
                                    )));
                                }
                            }
                            self.types.registry_mut()
                                .retain_user_methods(owner, method_sym, |m| {
                                    m.is_private != new_is_private
                                });
                            candidate_idx = self.types.registry_mut().push_user_method(owner, method_sym, def);
                        }
                    }
                    self.apply_method_is_traits(
                        name, &resolved_method_name, &effective_params, &effective_param_defs,
                        &decl.body, decl.is_rw, decl.is_raw,
                        super::trait_dynamics::RoutineTraitDynamics::new(if decl.is_our { "our" } else { "" }, if decl.multi { "multi" } else { "" }),
                        decl.return_type.as_deref(),
                        &decl.custom_traits, &method_cell, candidate_idx,
                    )?;
                    self.types.finish_method_value_prototype(prototype.as_deref(), name, &resolved_method_name, candidate_idx)?;
                    // ADR-0019 D3-5: `our method` also registers as a
                    // package-scoped sub, and `my method` as a
                    // lexically-scoped function — matching the class
                    // walker (confirmed against `raku`: both
                    // `Foo::pkg(invocant)` and an in-body call to a `my
                    // method` resolve).
                    if decl.is_our {
                        let qualified_name =
                            crate::qualified::qualified_text(name, &resolved_method_name)
                                .as_str()
                                .to_string();
                        let (our_params, our_param_defs) =
                            method_sub_form_params(&effective_params, &effective_param_defs);
                        let func_def = crate::ast::FunctionDef {
                            is_cached: false,
                            package: Symbol::intern(name),
                            name: Symbol::intern(&resolved_method_name),
                            params: our_params.into(),
                            param_defs: our_param_defs.into(),
                            body: decl.body.clone(),
                            is_test_assertion: false,
                            is_hidden_from_backtrace: false,
                            is_implementation_detail: false,
                            is_rw: decl.is_rw,
                            is_raw: decl.is_raw,
                            declarator: crate::ast::RoutineDeclarator::Method,
                            empty_sig: false,
                            is_stub: crate::runtime::registration::is_stub_routine_body(&decl.body),
                            return_type: None,
                            is_default: decl.is_default_candidate,
                            deprecated_message: None,
                            op_prec: None,
                            source_file: self.current_source_file(),
                            source_line: None,
                            decl_order: crate::runtime::resolution::next_decl_order(),
                            scope_depth: 0,
                            parse_order: None,
                            compiled: Default::default(),
                            dispatchee_host: Default::default(),
                            body_fp_cache: std::sync::OnceLock::new(),
                            captured_readonly_host: Default::default(),
                            body_facts_cache: std::sync::OnceLock::new(),
                            routine_host: crate::value::routine_cell_slot(method_cell.clone()),
                        };
                        self.types.routines_mut().functions_mut().insert(
                            Symbol::intern(&qualified_name),
                            std::sync::Arc::new(func_def),
                        );
                        self.invalidate_fn_resolution();
                    }
                    if decl.is_my && !decl.is_submethod {
                        let (my_params, my_param_defs) =
                            method_sub_form_params(&effective_params, &effective_param_defs);
                        let func_def = crate::ast::FunctionDef {
                            is_cached: false,
                            package: Symbol::intern(name),
                            name: Symbol::intern(&resolved_method_name),
                            params: my_params.into(),
                            param_defs: my_param_defs.into(),
                            body: decl.body.clone(),
                            is_test_assertion: false,
                            is_hidden_from_backtrace: false,
                            is_implementation_detail: false,
                            is_rw: decl.is_rw,
                            is_raw: decl.is_raw,
                            declarator: crate::ast::RoutineDeclarator::Method,
                            empty_sig: false,
                            is_stub: crate::runtime::registration::is_stub_routine_body(&decl.body),
                            return_type: None,
                            is_default: decl.is_default_candidate,
                            deprecated_message: None,
                            op_prec: None,
                            source_file: self.current_source_file(),
                            source_line: None,
                            decl_order: crate::runtime::resolution::next_decl_order(),
                            scope_depth: 0,
                            parse_order: None,
                            compiled: Default::default(),
                            dispatchee_host: Default::default(),
                            body_fp_cache: std::sync::OnceLock::new(),
                            captured_readonly_host: Default::default(),
                            body_facts_cache: std::sync::OnceLock::new(),
                            routine_host: crate::value::routine_cell_slot(method_cell.clone()),
                        };
                        self.types.routines_mut().functions_mut().insert(
                            Symbol::intern(&resolved_method_name),
                            std::sync::Arc::new(func_def.clone()),
                        );
                        let qualified_name =
                            crate::qualified::qualified_text(name, &resolved_method_name)
                                .as_str()
                                .to_string();
                        self.types.routines_mut().functions_mut().insert(
                            Symbol::intern(&qualified_name),
                            std::sync::Arc::new(func_def),
                        );
                        self.invalidate_fn_resolution();
                        self.types.mark_my_scoped_package_item(qualified_name);
                    }
                    // ADR-0019 D3-6: `is export` on an augmented method,
                    // matching the class walker (confirmed against `raku`:
                    // `augment class Foo { method greet() is export {...} }`
                    // then `import Foo` exposes a `greet` sub — for any
                    // method name, not just an operator-categorical one; see
                    // the class walker's identical fix).
                    if decl.is_export && !self.module.suppress_exports {
                        let tags = if decl.export_tags.is_empty() {
                            vec!["DEFAULT".to_string()]
                        } else {
                            decl.export_tags.clone()
                        };
                        self.register_exported_operator_method_sub(
                            name,
                            &resolved_method_name,
                            &effective_param_defs,
                            tags,
                        );
                    }
                    // ADR-0019 D3-5 follow-up: `handles` on a method
                    // synthesizes forwarder methods, matching the
                    // class/role walkers (confirmed against `raku`:
                    // `augment class Foo { method inner() handles 'uc'
                    // {...} }` makes `Foo.new.uc` dispatch through
                    // `inner`).
                    if !decl.handles.is_empty() && self.types.registry().classes.contains_key(name) {
                        let owner = Symbol::intern(name);
                        let source_attr_marker = format!("&{}", resolved_method_name);
                        let handles = self.expand_handle_specs(&decl.handles);
                        for spec in &handles {
                            match spec {
                                HandleSpec::Name(target) => {
                                    self.types.registry_mut().push_user_method(
                                        owner,
                                        Symbol::intern(target),
                                        make_delegation_method(&source_attr_marker, target),
                                    );
                                }
                                HandleSpec::Rename { exposed, target } => {
                                    self.types.registry_mut().push_user_method(
                                        owner,
                                        Symbol::intern(exposed),
                                        make_delegation_method(&source_attr_marker, target),
                                    );
                                }
                                HandleSpec::Wildcard => {
                                    if let Some(class_def) =
                                        self.types.registry_mut().classes.get_mut(name)
                                    {
                                        class_def.wildcard_handles.push(source_attr_marker.clone());
                                    }
                                }
                                HandleSpec::Regex(pattern) => {
                                    if let Some(class_def) =
                                        self.types.registry_mut().classes.get_mut(name)
                                    {
                                        class_def.wildcard_handles.push(format!(
                                            "{}:regex:{}",
                                            source_attr_marker, pattern
                                        ));
                                    }
                                }
                                HandleSpec::Type(_) => {}
                                // Expression-backed specs are expanded before
                                // this branch; ignore one left by a partial
                                // declaration rather than panicking.
                                HandleSpec::Expr(_) => {}
                            }
                        }
                    }
                }
                Stmt::HasDecl { .. } => {
                    let decl = crate::opcode::CompiledAttrDecl::from_stmt(
                        stmt,
                        crate::opcode::AttrDeclChunks::default(),
                    );
                    let attr_name_str = decl.name.clone();
                    let attr_var_name = if decl.is_public {
                        format!(".{}", attr_name_str)
                    } else {
                        format!("!{}", attr_name_str)
                    };
                    // Resolve handles/shape before taking mutable borrow on class_def
                    let resolved =
                        self.resolve_handle_specs_to_names(&decl.handles, &attr_var_name);
                    let declared_shape = decl
                        .declared_shape
                        .clone()
                        .or_else(|| self.resolve_dynamic_attr_shape(&decl));
                    let is_required = self.attr_required_trait(&decl)?;
                    if let Some(class_def) = self.types.registry_mut().classes.get_mut(name) {
                        class_def.attributes.push(ClassAttributeDef {
                            name: attr_name_str.clone(),
                            is_public: decl.is_public,
                            default: decl.default.clone(),
                            captured_env: None,
                            captured_unit: None,
                            declaring_package: Some(crate::symbol::Symbol::intern(name)),
                            is_rw: decl.is_rw,
                            is_required,
                            sigil: decl.sigil,
                            type_constraint: decl.type_constraint.clone(),
                            where_constraint: decl.where_constraint.clone(),
                            declared_shape,
                            source_line: None,
                            source_file: None,
                            default_is_seed: decl.default_is_seed,
                            default_is_trait: decl.default_is_trait,
                        });
                        if decl.where_constraint.is_some() {
                            Self::mark_attr_where_constraint_seen();
                        }
                        if decl.is_alias {
                            class_def.alias_attributes.insert(crate::runtime::alias_attribute_var(
                &attr_name_str,
                decl.sigil,
            ));
                        }
                        if let Some(tc) = &decl.type_constraint {
                            class_def
                                .attribute_types
                                .insert(attr_name_str.clone(), tc.clone());
                        }
                        // ADR-0019 F4c-9b: only the wildcard half of
                        // `apply_resolved_handles` applies here now -- a
                        // `ResolvedHandle::Method` writes straight to the
                        // registry below, there is no `ClassDef::methods`
                        // left for the shared helper to target.
                        for handle in &resolved {
                            match handle {
                                ResolvedHandle::Regex { attr_var, pattern } => {
                                    class_def
                                        .wildcard_handles
                                        .push(format!("{}:regex:{}", attr_var, pattern));
                                }
                                ResolvedHandle::WildcardHandle(attr_var) => {
                                    class_def.wildcard_handles.push(attr_var.clone());
                                }
                                ResolvedHandle::Method { .. } => {}
                            }
                        }
                    }
                    if self.types.registry().classes.contains_key(name) {
                        let owner = Symbol::intern(name);
                        for handle in &resolved {
                            if let ResolvedHandle::Method {
                                exposed,
                                target,
                                attr_var,
                            } = handle
                            {
                                self.types.registry_mut().push_user_method(
                                    owner,
                                    Symbol::intern(exposed),
                                    make_delegation_method(attr_var, target),
                                );
                            }
                        }
                    }
                }
                // `also does R;` in the body composes like a `does R` on the
                // augment declaration itself, after the body's own methods.
                Stmt::DoesDecl { .. } => {}
                // Sub declarations in the class body should persist across scope
                // boundaries so that methods can call them. Use run_block_raw
                // instead of eval_block_value to avoid function registry rollback.
                Stmt::SubDecl { .. } => {
                    let _ = self.run_block_raw(std::slice::from_ref(stmt));
                }
                other => {
                    // #11596: a `proto method` conflicts with a method the
                    // core type itself declares, exactly like a plain one.
                    if let Stmt::ProtoDecl {
                        name: proto_name,
                        is_method: true,
                        ..
                    } = other
                        && let Some(message) =
                            crate::builtins::method_introspection::augment_core_method_conflict(
                                name,
                                proto_name.as_str(),
                                false,
                            )
                    {
                        return Err(RuntimeError::new(message));
                    }
                    // #22737: an `augment grammar` may add regexes but not
                    // redeclare one the grammar already has (rakudo:
                    // "Package 'G' already has a regex 'TOP' ...").
                    if let Stmt::TokenDecl {
                        name: tok,
                        multi: false,
                        ..
                    }
                    | Stmt::RuleDecl {
                        name: tok,
                        multi: false,
                        ..
                    } = other
                    {
                        let tok = tok.resolve().to_string();
                        let key = crate::runtime::dispatch_key::qualified_intern(name, &tok);
                        if self.types.routines().token_defs.contains_key(&key) {
                            return Err(RuntimeError::new(format!(
                                "Package '{}' already has a regex '{}' (did you mean to declare a multi method?)",
                                name, tok
                            )));
                        }
                    }
                    let _ = self.eval_block_value(std::slice::from_ref(other));
                }
            }
        }

        // Mix in roles composed via `does Role` on the augment declaration
        // (`augment class Str does Rotate { }`): copy each role's methods
        // (including those of its parent roles) onto the augmented class, and
        // record the composition so `.^roles`/`does` introspection sees it.
        let body_roles = body.iter().filter_map(|stmt| match stmt {
            Stmt::DoesDecl { name, .. } => Some(name.resolve()),
            _ => None,
        });
        for role_name in does_roles.iter().cloned().chain(body_roles) {
            self.compose_role_into_augmented_class(name, &role_name);
        }

        // Augmentation is a declaration boundary just like an ordinary class
        // declaration. Compile newly installed bodies once here, then publish
        // the compiled candidates through the canonical method table.
        self.compile_class_methods(name);
        self.set_current_package(saved_package);
        Ok(())
    }

    /// Copy the methods and attributes of `role_name` (and its parent roles)
    /// onto an already-registered class `name`, marking them as role-origin so
    /// class-local methods still take priority. Used by `augment class X does R`.
    fn compose_role_into_augmented_class(&mut self, name: &str, role_name: &str) {
        self.caches.clear_private_zeroarg_method_cache();
        // Ensure a parameterized/bare role is available. Strip any `[...]`
        // type-parameter suffix, then resolve the (possibly short) name to its
        // registered qualified name — a role imported from a module is stored
        // under its full `Module::Role` name with the short name as an alias.
        let stripped = role_name
            .split_once('[')
            .map(|(b, _)| b)
            .unwrap_or(role_name);
        let resolved = self.resolve_declared_type_name(stripped);
        let base_role = if self.types.registry().roles.contains_key(resolved.as_str()) {
            resolved.as_str()
        } else {
            stripped
        };
        let role_def = match self.types.registry().roles.get(base_role) {
            Some(r) => r.clone(),
            None => return,
        };
        let base_role = base_role.to_string();
        let base_role = base_role.as_str();
        // Collect this role's methods plus every parent role's methods.
        let mut all_methods: HashMap<String, Vec<MethodDef>> = role_def.methods.clone();
        let mut all_attributes = role_def.attributes.clone();
        let mut composed = vec![base_role.to_string()];
        if let Some(parent_names) = self.types.registry().role_parents.get(base_role).cloned() {
            let mut stack: Vec<String> = parent_names;
            while let Some(parent) = stack.pop() {
                if composed.contains(&parent) {
                    continue;
                }
                composed.push(parent.clone());
                if let Some(parent_role) = self.types.registry().roles.get(&parent).cloned() {
                    for (mname, mdefs) in &parent_role.methods {
                        all_methods
                            .entry(mname.clone())
                            .or_default()
                            .extend(mdefs.clone());
                    }
                    for attr in &parent_role.attributes {
                        if !all_attributes
                            .iter()
                            .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                        {
                            all_attributes.push(attr.clone());
                        }
                    }
                }
                if let Some(grandparents) = self.types.registry().role_parents.get(&parent).cloned() {
                    for gp in grandparents {
                        if !composed.contains(&gp) {
                            stack.push(gp);
                        }
                    }
                }
            }
        }
        if let Some(class_def) = self.types.registry_mut().classes.get_mut(name) {
            for attr in all_attributes {
                if !class_def
                    .attributes
                    .iter()
                    .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                {
                    class_def.attributes.push(attr);
                }
            }
        }
        // Only add a role method the class does not already define itself
        // (a class-local method wins over a composed one).
        if self.types.registry().classes.contains_key(name) {
            let owner = Symbol::intern(name);
            for (mname, mdefs) in all_methods {
                let has_local = self
                    .types.registry()
                    .user_method_overloads(name, &mname)
                    .is_some_and(|defs| defs.iter().any(|d| d.role_origin.is_none()));
                if !has_local {
                    let method_sym = Symbol::intern(&mname);
                    for mut d in mdefs {
                        if d.original_role.is_none() {
                            d.original_role = d.role_origin.clone();
                        }
                        let source_role = d
                            .original_role
                            .as_deref()
                            .or(d.role_origin.as_deref())
                            .unwrap_or(base_role)
                            .to_string();
                        resolve_role_pseudo_types_in_method(&mut d, name, &source_role);
                        if d.role_origin.is_none() {
                            d.role_origin = Some(base_role.to_string());
                        }
                        self.types.registry_mut().push_user_method(owner, method_sym, d);
                    }
                }
            }
        }
        // Record the `does` relationship for introspection (`.^roles`, `does`).
        if base_role != name {
            self.types.registry_mut()
                .class_does_only_roles
                .entry(name.to_string())
                .or_default()
                .push(base_role.to_string());
        }
        self.types.registry_mut()
            .class_composed_roles
            .entry(name.to_string())
            .or_default()
            .extend(composed);
        self.types.registry_mut()
            .sync_accessor_entries(Symbol::intern(name));
        // Recompile so the fast path sees the newly composed methods.
        self.compile_class_methods(name);
    }

    pub(crate) fn register_cunion_class(&mut self, name: &str) {
        self.caches.clear_private_zeroarg_method_cache();
        self.types.registry_mut().cunion_classes.insert(name.to_string());
    }





    /// Get the type constraint for a class attribute: that of its most-derived
    /// declaration in the MRO (`None` when that one is untyped).
    // Cost: O(d * a), d = ancestors of `class_name`, a = attributes a level
    // declares (scanned only at a level with no typed entry for the name).
    pub(crate) fn get_attr_type_constraint(
        &self,
        class_name: &str,
        attr_name: &str,
    ) -> Option<String> {
        for cls in self.types.mro_syms_readonly(class_name).iter() {
            let cls = cls.as_str();
            let Some(tc) = self.types.registry().classes.get(cls).and_then(|class_def| {
                // The most-derived declaration of the name is the attribute
                // the bare name stores: a derived class's untyped `@.label`
                // redeclaring a base `Str $.label` is untyped, not `Str`
                // (#17994).
                match class_def.attribute_types.get(attr_name) {
                    Some(tc) => Some(Some(tc.clone())),
                    None => class_def
                        .attributes
                        .iter()
                        .any(|a| a.name == attr_name)
                        .then_some(None),
                }
            }) else {
                continue;
            };
            // The declaration site writes the short name, but a type declared
            // inside the owning package is named `Owner::Name` (raku reports
            // that in every type-check message). Resolve it here rather than
            // at record time: a `subset` in a class body is registered when
            // the body runs, after `has` is recorded.
            return tc.map(|tc| self.resolve_type_name_for_owner(cls, tc));
        }
        // A role instantiated directly (`R.new`) has no ClassDef until something
        // puns it, but its instances still report the role as their class — so
        // resolve the attribute's declared type from the role registry. Punning
        // eagerly instead would change how a later `class C does R` composes.
        // A same-named parametric role (`role S[::T] { has T $.value }` beside
        // `role S { has $.value }`) shares the (role, attr) key, so the type
        // counts only if this plain role declares it.
        if self.types.registry().roles.contains_key(class_name)
            && self.types.role_owner_declares_typed_attribute(class_name, attr_name)
            && let Some(tc) = self
                .types.registry()
                .role_attribute_types
                .get(&(class_name.to_string(), attr_name.to_string()))
        {
            let tc = tc.clone();
            return Some(self.resolve_type_name_for_owner(class_name, tc));
        }
        None
    }

    /// Materialise the class a *parameterised* role puns to, e.g. `R[Int]` for
    /// `R[Int].new`. Unlike `ensure_role_punned_to_class` — which copies a
    /// non-parametric role's attributes and methods into a class shell — this
    /// runs the real composition path (`register_class_decl` with a single
    /// `does R[Int]` parent), because only composition binds the type
    /// parameters, evaluates the role body's deferred statements against them
    /// and pulls the role's `BUILD` into the class.
    ///
    /// Returns the name of the punned class, or `Ok(None)` when `type_args`
    /// match no candidate of the role (the caller then falls back to its own
    /// path). An error raised by the composition itself — most importantly a
    /// role body guard rejecting the type argument — is propagated, because
    /// that parameterisation must not be silently accepted.
    pub(crate) fn ensure_parametric_role_pun_class(
        &mut self,
        base_name: &str,
        type_args: &[Value],
    ) -> Result<Option<String>, RuntimeError> {
        self.ensure_parametric_role_pun_class_for(base_name, type_args, false)
    }

    /// `ensure_parametric_role_pun_class`; `from_defaults` says the
    /// arguments are the role's own defaults, filled in because the bare role
    /// was punned (`role E[::R = Any] {}; E.new`). Rakudo names that pun after
    /// the role (`E`), and it is a different class from an explicit `E[Any]`
    /// pun, so its storage name is `E\u{0}default[Any]`, which
    /// `user_facing_type_name` displays as `E` (#11281).
    // Cost: O(a) on a cache hit, a = total length of the argument spellings;
    // the first pun also composes the role.
    pub(crate) fn ensure_parametric_role_pun_class_for(
        &mut self,
        base_name: &str,
        type_args: &[Value],
        from_defaults: bool,
    ) -> Result<Option<String>, RuntimeError> {
        if type_args.is_empty() && !from_defaults {
            return Ok(None);
        }
        let (role_spelling, pun_name) = parametric_role_pun_name(base_name, type_args);
        let pun_name = if from_defaults {
            format!("{base_name}\u{0}default{}", &pun_name[base_name.len()..])
        } else {
            pun_name
        };
        if self.types.registry().classes.contains_key(&pun_name)
            && !super::pun_compose::composed_elsewhere(&pun_name)
        {
            return Ok(Some(pun_name));
        }
        // One thread at a time composes a pun; the one that finds it being
        // composed waits here, and then finds it complete (#18858).
        let mut compose = super::pun_compose::PunComposeGuard::acquire()?;
        if self.types.registry().classes.contains_key(&pun_name) {
            return Ok(Some(pun_name));
        }
        compose.mark(&pun_name);
        // Only pun what actually resolves to a role candidate; anything else
        // (an unknown name, a parametric *class*) keeps its existing handling.
        //
        // Keep the already-evaluated arguments on the value path. Rebuilding
        // `R[...]` as source text loses named-argument boundaries: a Pair such
        // as `:lc` is rendered as a tab-separated string and the role binder
        // can then associate it with the following named value. Passing the
        // values as literal declaration arguments preserves both their order
        // and their namedness.
        let candidate = self.resolve_role_candidate_with_args(base_name, Some(type_args))?;
        let Some((role, _, _)) = candidate else {
            return Ok(None);
        };
        if role.is_stub_role {
            return Ok(None);
        }
        // `^language-revision` on the pun must report the revision of the
        // *matched* candidate, not whichever one happened to register last
        // (`VerRole[Str].new` is 6.d even when a 6.e candidate exists).
        let language_version = self
            .types.registry()
            .role_candidates
            .get(base_name)
            .and_then(|candidates| {
                candidates
                    .iter()
                    .find(|c| c.role_def.role_id == role.role_id)
                    .map(|c| c.language_version.clone())
            })
            .unwrap_or_else(crate::parser::current_language_version);
        // Keep the parameterised spelling on the parent itself so the class's
        // composed-role ledger records `R[Int]` (needed by smartmatch and
        // introspection). The pre-evaluated arguments still drive candidate
        // binding, so named/value arguments do not have to survive a source
        // spelling round-trip.
        let parents = [role_spelling];
        let parent_args = [type_args
            .iter()
            .cloned()
            .map(crate::opcode::DeclTraitArg::Literal)
            .collect::<Vec<_>>()];
        let parent_pre_args = [Some(parent_args[0].as_slice())];
        let modifiers = super::registration_class::ClassDeclModifiers {
            is_grammar: false,
            class_is_rw: false,
            is_hidden: false,
            is_lexical: false,
            hidden_parents: &[],
            body_parents: &[],
            does_parents: &parents,
            language_version: &language_version,
            is_stub: false,
            trusts: &[],
            own_attribute_names: &[],
            attr_decls: &[],
            attr_type_aliases: &[],
            method_name_chunks: &[],
            method_decls: &[],
            declared_static_names: &[],
            nested_decl_names: &[],
            parent_pre_args: &parent_pre_args,
            compiled_fns: &crate::opcode::CompiledFns::default(),
            body_plan: &[],
            is_hoisted_shell: crate::runtime::HoistedShell::No,
            traits_ran_in_shell: false,
        };
        self.register_class_decl(&pun_name, &parents, modifiers)?;
        if from_defaults {
            // Rakudo composes the default curry, which is named after the
            // role: `E.new.^roles` is `(E)` and `E.new ~~ E[Any]` is False.
            // Record that bare name instead of the spelled `E[Any]` curry, so
            // the pun no longer matches an explicit parameterisation (#11535).
            if let Some(composed) = self.types.registry_mut().class_composed_roles.get_mut(&pun_name) {
                for role in composed.iter_mut().filter(|r| **r == parents[0]) {
                    *role = base_name.to_string();
                }
            }
        }
        self.types.store_language_revision_from_version(&pun_name, &language_version);
        // Another thread can reach this class by name (a type cached in a
        // shared Map, a `but`-mixed type); let it compose the same pun. Only
        // plain type objects are published: they carry no GC-managed state.
        let plain_args: Option<Vec<String>> = type_args
            .iter()
            .map(|a| match a.view() {
                ValueView::Package(name) => Some(name.resolve().to_string()),
                _ => None,
            })
            .collect();
        if let Some(type_args) = plain_args {
            self.types.published_mixins.publish_pun(
                &pun_name,
                crate::runtime::published_mixins::PunRecipe {
                    base_name: base_name.to_string(),
                    type_args,
                    from_defaults,
                },
            );
        }
        Ok(Some(pun_name))
    }



    pub(crate) fn ensure_role_punned_to_class(
        &mut self,
        role_name: &str,
    ) -> Result<(), RuntimeError> {
        if self.types.registry().classes.contains_key(role_name) {
            return Ok(());
        }
        self.caches.clear_private_zeroarg_method_cache();
        let role_def = match self.types.registry().roles.get(role_name) {
            Some(r) => r.clone(),
            None => return Ok(()),
        };
        // A method copied into the pun still *came from* the role, and has to
        // say so: `role_origin` is how the rest of the runtime tells a composed
        // method from one the class declares itself. Left unset, the pun's
        // construction phases counted the role's `BUILD`/`TWEAK` twice — once as
        // the composed-role submethod (`class_composed_roles` below finds it)
        // and again as an apparently class-declared candidate, so a
        // `submethod BUILD { @!a.push(1) }` punned to `[1, 1]`. Real `does`
        // composition tags them the same way, which is why it never doubled.
        let tag_role_origin = |owner: &str, defs: &[MethodDef]| -> Vec<MethodDef> {
            defs.iter()
                .map(|md| {
                    let mut md = md.clone();
                    if md.original_role.is_none() {
                        md.original_role = md.role_origin.clone();
                    }
                    let source_role = md
                        .original_role
                        .as_deref()
                        .or(md.role_origin.as_deref())
                        .unwrap_or(owner)
                        .to_string();
                    resolve_role_pseudo_types_in_method(&mut md, role_name, &source_role);
                    md.role_origin = Some(owner.to_string());
                    md
                })
                .collect()
        };
        // Collect attributes and methods from the role itself and all composed parent roles
        let mut all_attributes = role_def.attributes.clone();
        let mut attribute_built = role_def.attribute_built.clone();
        let mut all_methods: HashMap<String, Vec<MethodDef>> = role_def
            .methods
            .iter()
            .map(|(name, defs)| (name.clone(), tag_role_origin(role_name, defs)))
            .collect();
        let mut all_wildcard_handles = role_def.wildcard_handles.clone();
        let mut composed_roles_list = vec![role_name.to_string()];
        // A role's `is P` (P a class) is recorded in `role_parents` next to its
        // `does` parents. The pun is the class that inherits it.
        let mut class_parents: Vec<String> = Vec::new();
        if let Some(parent_names) = self.types.registry().role_parents.get(role_name).cloned() {
            let mut role_stack: Vec<String> = parent_names;
            while let Some(parent_role_name) = role_stack.pop() {
                if self.types.registry().is_role_class_parent(&parent_role_name) {
                    if !class_parents.contains(&parent_role_name) {
                        class_parents.push(parent_role_name);
                    }
                    continue;
                }
                if !composed_roles_list.contains(&parent_role_name) {
                    composed_roles_list.push(parent_role_name.clone());
                    if let Some(parent_role) = self.types.registry().roles.get(&parent_role_name).cloned()
                    {
                        for attr in &parent_role.attributes {
                            if !all_attributes
                                .iter()
                                .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                            {
                                all_attributes.push(attr.clone());
                            }
                        }
                        for (attr_name, &built) in &parent_role.attribute_built {
                            attribute_built.entry(attr_name.clone()).or_insert(built);
                        }
                        for (method_name, method_defs) in &parent_role.methods {
                            all_methods
                                .entry(method_name.clone())
                                .or_insert_with(|| tag_role_origin(&parent_role_name, method_defs));
                        }
                        for wh in &parent_role.wildcard_handles {
                            if !all_wildcard_handles.contains(wh) {
                                all_wildcard_handles.push(wh.clone());
                            }
                        }
                    }
                    // Also recurse into grandparent roles
                    if let Some(grandparents) =
                        self.types.registry().role_parents.get(&parent_role_name).cloned()
                    {
                        for gp_name in &grandparents {
                            if !composed_roles_list.contains(gp_name) {
                                role_stack.push(gp_name.clone());
                            }
                        }
                    }
                }
            }
        }
        // A punned role's attributes keep their declared types: the pun IS the
        // class here, so `::?CLASS` resolves to the role's own name. Parent
        // roles' entries are collected first so the punned role's own
        // declaration wins on a name clash. Defaulted type captures need the
        // same substitution as a class composing the role; otherwise a direct
        // `R.new(value => ...)` sees the literal capture name as its constraint.
        let default_bindings = self.role_default_type_param_bindings(role_name)?;
        let default_type_subs: Vec<(String, String)> = default_bindings
            .iter()
            .map(|(name, value)| {
                (
                    name.clone(),
                    super::registration_class::type_value_name(value),
                )
            })
            .collect();
        let mut attribute_types: HashMap<String, String> = HashMap::new();
        let mut attribute_smileys: HashMap<String, String> = HashMap::new();
        for owner in composed_roles_list.iter().rev() {
            let base = owner.split_once('[').map(|(b, _)| b).unwrap_or(owner);
            let typed: Vec<(String, String)> = self
                .types.registry()
                .role_attribute_types
                .iter()
                .filter(|((r, _), _)| r == base)
                .map(|((_, attr), tc)| (attr.clone(), tc.clone()))
                .collect();
            for (attr, tc) in typed {
                if self.types.role_owner_declares_typed_attribute(owner, &attr) {
                    let tc = tc.replace("::?CLASS", role_name);
                    attribute_types.insert(
                        attr.clone(),
                        super::registration_class_compose::substitute_type_param_tokens(
                            &tc,
                            &default_type_subs,
                        ),
                    );
                }
            }
            for ((r, attr), s) in &self.types.registry().role_attribute_smileys {
                if r == base {
                    attribute_smileys.insert(attr.clone(), s.clone());
                }
            }
        }
        // A punned role is a class for construction purposes, so carry its
        // declared `is Type` container traits onto the generated class as well
        // as its ordinary type constraints. Without this, a role attribute
        // such as `has %.commodities is AccountableBagHash` is seeded as a
        // plain Hash when the role is instantiated directly.
        let mut attribute_is_types: HashMap<String, String> = HashMap::new();
        for owner in composed_roles_list.iter().rev() {
            let base = owner.split_once('[').map(|(b, _)| b).unwrap_or(owner);
            for ((r, attr), ty) in &self.types.registry().role_attribute_is_types {
                if r == base {
                    attribute_is_types.insert(
                        attr.clone(),
                        super::registration_class_compose::substitute_type_param_tokens(
                            ty,
                            &default_type_subs,
                        ),
                    );
                }
            }
        }
        let mro = if class_parents.is_empty() {
            None
        } else {
            let mut names = vec![role_name.to_string()];
            for parent in &class_parents {
                for entry in self.types.class_mro(parent).iter() {
                    let entry = entry.resolve();
                    if !names.contains(&entry) {
                        names.push(entry);
                    }
                }
            }
            let refs: Vec<&str> = names.iter().map(String::as_str).collect();
            Some(super::sym_mro(&refs))
        };
        let punned_class = ClassDef {
            parents: class_parents.clone(),
            attributes: all_attributes.into(),
            attribute_types,
            attribute_smileys,
            attribute_built,
            embedded_attributes: HashSet::new(),
            native_methods: HashSet::new(),
            mro: match (mro, self.types.registry().role_associative_base(role_name)) {
                (Some(m), _) => m,
                // `role R is Hash`: the pun reaches Hash/Map so its instances get
                // the associative backing store and delegation.
                (None, Some("Hash")) => {
                    super::sym_mro(&[role_name, "Hash", "Map", "Cool", "Any", "Mu"])
                }
                (None, Some(_)) => super::sym_mro(&[role_name, "Map", "Cool", "Any", "Mu"]),
                (None, None) => super::sym_mro(&[role_name, "Any", "Mu"]),
            },
            wildcard_handles: all_wildcard_handles,
            alias_attributes: HashSet::new(),
            class_level_attrs: ValueMap::default(),
        };
        self.types.registry_mut()
            .classes
            .insert(role_name.to_string(), punned_class.into());
        for (attr, ty) in attribute_is_types {
            self.types.registry_mut()
                .class_attribute_is_types
                .insert((role_name.to_string(), attr), ty);
        }
        let owner = Symbol::intern(role_name);
        for (name, defs) in all_methods {
            self.types.registry_mut()
                .set_user_methods(owner, Symbol::intern(&name), defs);
        }
        // Register the role and its composed roles
        self.types.registry_mut()
            .class_composed_roles
            .insert(role_name.to_string(), composed_roles_list);
        if !default_bindings.is_empty() {
            self.types.registry_mut().class_role_param_bindings.insert(
                role_name.to_string(),
                default_bindings.into_iter().collect(),
            );
        }
        // A role pun materializes a new dispatch owner. Compile its copied
        // declarations once at that boundary so VM dispatch sees them in the
        // canonical method-entry table immediately.
        // A pun is a composition like `class R does R { }`, so a role that
        // still requires a method (`method m { ... }`) cannot be punned:
        // Rakudo refuses `R.new` with the same "must be implemented by R
        // because it is required by roles: R." error. Withdraw the half-built
        // pun so the name stays a plain role.
        if let Err(e) = self.resolve_class_stub_requirements(role_name) {
            self.withdraw_role_pun(role_name);
            return Err(e);
        }
        self.compile_class_methods(role_name);
        // When punning a bare role (no type params), update the language
        // revision metadata from the matching candidate so that
        // `.^language-revision` on the pun instance returns the correct
        // revision (not the last-registered candidate's revision).
        let candidate_lang_version =
            self.types.registry()
                .role_candidates
                .get(role_name)
                .and_then(|candidates| {
                    candidates
                        .iter()
                        .find(|c| c.type_params.is_empty())
                        .map(|c| c.language_version.clone())
                });
        if let Some(version) = candidate_lang_version {
            self.types.store_language_revision_from_version(role_name, &version);
        }
        // Punning is a composition, so the role's non-declaration body runs
        // here. Rakudo behaves the same way:
        //
        //     my $side; role R { $side = 1 }; say $side;  # (Any)
        //     R.new;                                      # now 1
        //
        // The `classes` lookup at the top of this function is not enough of a
        // memo: a construction path that punned a role only to build one
        // instance drops the pun class again afterwards, which would re-run the
        // body on the next `R.new`. The body runs *after* the pun class is
        // registered so a self-reference in it (`R.some-method`) resolves
        // against the class it just became. A dying body rejects the pun
        // exactly as it rejects a `does` composition (X::Role::Instantiation).
        self.run_pun_role_bodies(role_name)
    }

    /// Run a role's own body, and its composed ancestors' bodies, as the
    /// composition that punning it performs — then persist what they declared
    /// as the pun's own package lexicals.
    ///
    /// Split out of [`Interpreter::ensure_role_punned_to_class`] because
    /// running the bodies and *registering a pun class* are separable, and the
    /// VM's compiled dispatch path needs only the first. A method call on a
    /// role type object must observe the body's declarations, but making that
    /// path register the class as well would put the role into
    /// `registry.classes`, which `.isa`, `.^methods` and candidate-list
    /// introspection all read — a role would start reporting itself as a
    /// class the moment anything called a method on it.
    ///
    /// The memo key is shared with the full pun, so whichever happens first
    /// runs the bodies exactly once. `registry.classes` is not a sufficient
    /// memo on its own: a construction path that puns a role only to build one
    /// instance drops the pun class again afterwards, which would re-run the
    /// body on the next `R.new`.
    // Cost: O(n) on a memo hit, n = role_name.len() (one key build and a
    // read-locked set probe); the first call also runs the bodies.
    pub(crate) fn run_pun_role_bodies(&mut self, role_name: &str) -> Result<(), RuntimeError> {
        let memo_key = format!("pun:{role_name}");
        // Probe the memo under the READ lock first: `registry_mut()` bumps the
        // registry write generation, which flushes every generation-keyed
        // resolution cache (`user_method_probe_memo`, ...), so taking it on
        // every method call on a role type object made each such call redo
        // those caches' full MRO and class-table walks (#11115).
        if self.types.registry().composed_role_bodies.contains(&memo_key) {
            return Ok(());
        }
        let Some(role_def) = self.types.registry().roles.get(role_name).cloned() else {
            return Ok(());
        };
        if !self.types.registry_mut().composed_role_bodies.insert(memo_key) {
            return Ok(());
        }
        let decl_file = role_def.decl_file.clone();
        // The pun IS the type these bodies' lexicals belong to, so record what
        // they declare the same way `compose_role_body` records it for a `does`
        // consumer — otherwise the bindings live only in the frame that
        // happened to trigger the composition (for `Hash::Agnostic`, inside its
        // own `method new`, discarded on return) and every method of the role
        // loses its own body scope.
        let mut declared: HashSet<String> = HashSet::new();
        collect_role_body_declared_names(&role_def.deferred_body, &mut declared);
        for ancestor in self.types.role_ancestor_names(role_name) {
            if let Some(parent) = self.types.registry().roles.get(&ancestor).cloned() {
                collect_role_body_declared_names(&parent.deferred_body, &mut declared);
            }
        }
        let saved_constants = self.save_role_body_constant_bindings(&role_def.deferred_body);
        self.run_role_body_for_composition(
            role_name,
            role_name,
            &role_def.deferred_body,
            decl_file.as_deref(),
        )?;
        self.run_composed_role_ancestor_bodies(role_name, role_name)?;
        self.persist_role_body_lexicals(role_name, &declared);
        self.restore_role_body_constant_bindings(saved_constants);
        Ok(())
    }


    /// Composing a role composes the roles it composes, so their bodies run
    /// too — nearest first, the order Rakudo runs them in.
    pub(crate) fn run_composed_role_ancestor_bodies(
        &mut self,
        role_name: &str,
        regex_owner: &str,
    ) -> Result<(), RuntimeError> {
        for ancestor in self.types.role_ancestor_names(role_name) {
            // An ancestor can be reached through more than one directly
            // composed role (for example, a diamond through B and C). Its
            // deferred body belongs to the consuming type and must run only
            // once for that (type, role) pair, just like the direct role body
            // in `compose_role_into_class`. Without this guard a `proto
            // rule`/`token`/`regex` in the shared ancestor is registered once
            // per path and the second registration is mistaken for a genuine
            // redeclaration.
            let compose_key = format!("class:{regex_owner}:{ancestor}");
            if !self
                .types.registry_mut()
                .composed_role_bodies
                .insert(compose_key.clone())
            {
                self.reapply_composed_nested_method_captures(&ancestor, regex_owner);
                continue;
            }
            let (ops, decl_file) = self
                .types.registry()
                .roles
                .get(&ancestor)
                .map(|r| (r.deferred_body.clone(), r.decl_file.clone()))
                .unwrap_or_default();
            // A nearer role's rule of the same name stays (#22773).
            let kept = self.ancestor_ops_without_held_rules(regex_owner, &ops);
            let ops: &[_] = kept.as_deref().unwrap_or(&ops);
            let saved_constants = self.save_role_body_constant_bindings(ops);
            if let Err(error) = self.run_role_body_for_composition(
                &ancestor,
                regex_owner,
                ops,
                decl_file.as_deref(),
            ) {
                // A failed role composition must remain retryable. The direct
                // role path removes its memo key on the same kind of failure.
                self.types.registry_mut()
                    .composed_role_bodies
                    .remove(&compose_key);
                return Err(error);
            }
            // The ancestor's own lexicals (`my constant`, `my $x`) belong to
            // the composing type's statics like the direct role's do; the
            // next role body run must not overwrite them in the env.
            let mut declared: HashSet<String> = HashSet::new();
            collect_role_body_declared_names(ops, &mut declared);
            self.persist_role_body_lexicals(regex_owner, &declared);
            self.restore_role_body_constant_bindings(saved_constants);
        }
        Ok(())
    }

    /// `role R[T] does R { }` composes the group's nullary candidate (`role R
    /// { }`) as a parent: when a type composes the parameterized candidate
    /// `composed`, that candidate's body runs, then the nullary one's, as for
    /// any composed parent role. The group name is not an ancestor in
    /// [`crate::runtime::type_state::TypeState::role_ancestor_names`], so the sibling is handled here.
    // Cost: O(c + b), c = candidates of the group, b = body statements.
    pub(crate) fn run_sibling_candidate_body(
        &mut self,
        base_role_name: &str,
        composed: &RoleDef,
        owner: &str,
    ) -> Result<(), RuntimeError> {
        let candidates = self
            .types.registry()
            .role_candidates
            .get(base_role_name)
            .cloned()
            .unwrap_or_default();
        let composes_sibling = candidates.iter().any(|c| {
            c.role_def.role_id == composed.role_id
                && !c.type_params.is_empty()
                && c.parents.iter().any(|p| p == base_role_name)
        });
        if !composes_sibling {
            return Ok(());
        }
        let Some(sibling) = candidates.iter().find(|c| c.type_params.is_empty()) else {
            return Ok(());
        };
        let compose_key = format!("class:{owner}:{base_role_name}#sibling");
        if !self
            .types.registry_mut()
            .composed_role_bodies
            .insert(compose_key.clone())
        {
            return Ok(());
        }
        let decl_file = sibling.role_def.decl_file.clone();
        let saved_constants =
            self.save_role_body_constant_bindings(&sibling.role_def.deferred_body);
        if let Err(error) = self.run_role_body_for_composition(
            base_role_name,
            owner,
            &sibling.role_def.deferred_body,
            decl_file.as_deref(),
        ) {
            self.types.registry_mut().composed_role_bodies.remove(&compose_key);
            return Err(error);
        }
        let mut declared: HashSet<String> = HashSet::new();
        collect_role_body_declared_names(&sibling.role_def.deferred_body, &mut declared);
        self.persist_role_body_lexicals(owner, &declared);
        self.restore_role_body_constant_bindings(saved_constants);
        Ok(())
    }


    /// Run a role's deferred (non-declaration) body statements as part of a
    /// composition, from their precompiled ops (ADR-0019 D8-2). A type
    /// declaration in the body is qualified by the role (`type_owner`) so
    /// `$?CLASS.^name` reports `R::Inner`; a `token`/`rule` is qualified by
    /// the type being composed into (`regex_owner`) because it is composed
    /// like a method. Everything else keeps the surrounding package so a
    /// bare `&sub` reference from a role method still resolves. Runs each
    /// op's precompiled `chunk` via `run_compiled_block_raw` (matching
    /// `run_block_raw`'s exact writeback/topic semantics, unlike
    /// `run_decl_expr` which would restore the topic per statement instead
    /// of once for the whole body); a `TokenRule` op has no chunk (the
    /// composing package is not known until composition — the same
    /// ADR-0009 carve-out D6/D9 apply elsewhere) and falls back to
    /// `run_block_raw` on its `raw` statement.
    pub(crate) fn run_role_body_for_composition(
        &mut self,
        type_owner: &str,
        regex_owner: &str,
        ops: &[crate::opcode::DeferredBodyOp],
        decl_file: Option<&str>,
    ) -> Result<(), RuntimeError> {
        if ops.is_empty() {
            return Ok(());
        }
        // `$?ROLE` in the body's own statements is the role (#19926).
        self.with_role_body_role_var(type_owner, |this| {
            this.run_role_body_ops_for_composition(
                type_owner,
                regex_owner,
                ops,
                decl_file,
            )
        })
    }

    // Cost: O(o), o = the body's deferred ops, plus running them.
    fn run_role_body_ops_for_composition(
        &mut self,
        type_owner: &str,
        regex_owner: &str,
        ops: &[crate::opcode::DeferredBodyOp],
        decl_file: Option<&str>,
    ) -> Result<(), RuntimeError> {
        let saved_pkg = self.current_package().to_string();
        // The body belongs to the ROLE's compunit, not to whoever is composing
        // it, so re-establish `?FILE` for the duration -- otherwise a nested
        // `my class` in the body registers its methods as declared in the
        // composing file. See `RoleDef::decl_file`.
        let saved_file = self.enter_source_file(decl_file);
        // Each body statement publishes its value through `$_`; composition can
        // happen inside a `with`/`given` block, so the topic is restored.
        let saved_topic = self.env.get("_").cloned();
        let restore_topic = |this: &mut Self, topic: Option<Value>| match topic {
            Some(topic) => {
                this.env.insert("_".to_string(), topic);
            }
            None => {
                this.env.remove("_");
            }
        };
        // A lexical `my constant` of a non-parametric role is initialised once
        // per role (#16255), as in the twin `run_composed_role_deferred_body`.
        let role_is_parametric = self
            .types.registry()
            .role_candidates
            .get(type_owner)
            .is_some_and(|cands| cands.iter().any(|c| !c.type_params.is_empty()));
        for op in ops {
            let constant_name = match &op.raw {
                Stmt::VarDecl {
                    name,
                    constant: Some(_),
                    is_our: false,
                    ..
                } if !role_is_parametric => Some(name.as_str()),
                _ => None,
            };
            if let Some(name) = constant_name
                && self.reuse_role_evaluated_constant(type_owner, name)
            {
                continue;
            }
            // See the twin in `run_composed_role_deferred_body`: a sub-level
            // `proto` is registered once per role.
            let sub_proto_key = match &op.raw {
                Stmt::ProtoDecl {
                    name,
                    is_method: false,
                    ..
                } => Some((type_owner.to_string(), name.resolve())),
                _ => None,
            };
            if let Some(key) = &sub_proto_key
                && self.types.registry().role_registered_sub_protos.contains(key)
            {
                continue;
            }
            // A composed role's `proto method` dispatches the composing
            // class's candidates, whether the role is composed directly or
            // through another role (`role S does R`): install it on the class
            // unless the class declared its own proto for the name (the twin of
            // `run_composed_role_deferred_body_inner`, #16751).
            if let Stmt::ProtoDecl {
                name: proto_name,
                is_method: true,
                ..
            } = &op.raw
            {
                if self
                    .types.registry()
                    .method_entry_proto(regex_owner, proto_name.as_str())
                    .is_none()
                {
                    self.register_proto_method_decl(regex_owner, type_owner, &op.raw, None)?;
                }
                continue;
            }
            let body_pkg = match op.kind {
                crate::opcode::DeferredBodyOpKind::TypeDecl => Some(type_owner),
                crate::opcode::DeferredBodyOpKind::TokenRule => Some(regex_owner),
                // A `use`/`need` statement imports into "the current
                // package" (`import_module`'s `target_pkg`), which must be
                // the ROLE's own package -- not whoever is composing it --
                // or the import silently lands under the composer's package
                // instead and the role's own methods can never find it via
                // `bare_name_packages`. Without this, a role that imports a
                // custom operator (or any bare-name routine) from another
                // file could not call it from its own methods.
                crate::opcode::DeferredBodyOpKind::Plain
                    if matches!(op.raw, Stmt::Use { .. } | Stmt::Need { .. }) =>
                {
                    Some(type_owner)
                }
                // A `proto token name {*}` is keyed under the grammar that
                // owns its `:sym<>` candidates, like the tokens above.
                crate::opcode::DeferredBodyOpKind::Plain
                    if matches!(op.raw, Stmt::ProtoToken { .. }) =>
                {
                    Some(regex_owner)
                }
                // A multi `sub` registers where the composer can reach it, as
                // before. An exported plain one does not: it is the role
                // body's routine, and the twin in
                // `run_composed_role_deferred_body_inner` runs it in the role's
                // package too. Re-declared in the composer's package, the
                // copy shadowed the importer's own import of it and read the
                // role body's lexicals (`my constant %D`) under the composer's
                // package, where they are not (#18106).
                crate::opcode::DeferredBodyOpKind::Plain
                    if matches!(op.raw, Stmt::SubDecl { multi: true, .. }) =>
                {
                    None
                }
                // Every other body statement runs in the role's package: its
                // own plain `sub`s are registered there at declaration, and a
                // statement that calls one finds it there -- see the twin in
                // `run_composed_role_deferred_body` (#13645).
                crate::opcode::DeferredBodyOpKind::Plain
                | crate::opcode::DeferredBodyOpKind::Begin => Some(type_owner),
            };
            let is_use_or_need = matches!(op.raw, Stmt::Use { .. } | Stmt::Need { .. });
            if let Some(pkg) = body_pkg {
                self.set_current_package(pkg.to_string());
                // The importer package a module load keys its type aliases by
                // comes from `unit_module_loading_stack`, not from
                // `current_package`, so the switch above does not reach the
                // import itself. See the twin in
                // `run_composed_role_deferred_body` (#8842).
                if is_use_or_need {
                    self.module.import_target_package = Some(pkg.to_string());
                }
            }
            let run_one = |this: &mut Self| -> Result<(), RuntimeError> {
                // The body's `:=` sources are the declaration site's
                // variables, not the composer's (#11087).
                let bind_cells = this.enter_role_body_bind_cells(type_owner);
                let result = match &op.chunk {
                    Some(chunk) => this.run_compiled_block_raw(&chunk.code, &chunk.fns),
                    // See the identical branch in
                    // `run_composed_role_deferred_body`: recompiling a `TokenRule`
                    // op's raw statement through `run_block_raw` would silently
                    // lose `Code.line`/`Code.file` (a fresh `Compiler::new()` has
                    // no line history), so register directly instead.
                    None if op.kind == crate::opcode::DeferredBodyOpKind::TokenRule => this
                        .register_token_decl_from_stmt(
                            &op.raw,
                            op.source_line,
                            &op.qq_thunk_chunks,
                        ),
                    None => this
                        .register_role_body_proto_token(&op.raw)
                        .unwrap_or_else(|| this.run_block_raw(std::slice::from_ref(&op.raw))),
                };
                this.leave_role_body_bind_cells(bind_cells);
                result
            };
            // A `use`/`need`'s installed functions must survive an enclosing
            // bare block's routine-registry restore (#8646) — see
            // `run_role_deferred_use_stmt`.
            let import_mark = self.module.deferred_body_import_mark();
            // See the twin in `run_composed_role_deferred_body`.
            self.lexicals
                .nested_capture_owners
                .push(Symbol::intern(type_owner));
            // The composition turns what escapes the role body into
            // X::Role::Instantiation: no `CATCH` outside runs for the raw
            // exception at its throw site (ADR-19969).
            let r = self.with_catch_marker(|this| {
                if is_use_or_need {
                    this.run_role_deferred_use_stmt(run_one)
                } else {
                    run_one(this)
                }
            });
            self.lexicals.nested_capture_owners.pop();
            if body_pkg.is_some() {
                self.set_current_package(saved_pkg.clone());
            }
            if is_use_or_need {
                self.module.import_target_package = None;
                // See the twin in `run_composed_role_deferred_body` (#8842).
                self.module.record_deferred_body_imports(type_owner, import_mark);
            }
            if r.is_ok()
                && let Some(key) = sub_proto_key
            {
                self.types.registry_mut().role_registered_sub_protos.insert(key);
            }
            if r.is_ok()
                && let Some(name) = constant_name
            {
                self.record_role_evaluated_constant(type_owner, name);
            }
            if let Err(err) = r {
                if err.control.is_none() {
                    restore_topic(self, saved_topic);
                    self.leave_source_file(saved_file);
                    self.set_current_package(saved_pkg);
                    return Err(RuntimeError::role_instantiation(type_owner, err));
                }
                self.leave_source_file(saved_file);
                return Err(err);
            }
        }
        restore_topic(self, saved_topic);
        self.leave_source_file(saved_file);
        self.apply_nested_method_captures(type_owner, regex_owner);
        Ok(())
    }
}

/// Whether a curried role argument's spelling in a pun class name already
/// identifies it: a type object, a nested curried role, a named argument,
/// or a value type whose text is its value. Anything else (a Block, an
/// object instance, a container) needs its `.WHICH` to stay distinct.
/// The name of the class a parameterised role `base_name[type_args]` puns
/// to, and its user-facing spelling. The class is cached under the name, so
/// the name must tell apart every pair of argument lists that bind the role
/// differently. The spelling does so for type objects and plain values
/// (`R[Int]`, `R[3]`, `R[More]`), but not for a value whose text is not its
/// identity: every Block renders the same, so `R[{ 1 }].new` and a later
/// `R[{ 2 }].new` shared one class and the second silently ran the first
/// block (MergeOrderedSeqs' `:before{...}` comparators). Such an argument
/// adds its `.WHICH` after a `\u{0}`, the storage-name mangling
/// `user_facing_type_name` already strips, so `.^name` is unchanged.
///
/// The role body's lexicals are persisted under this name, so a role
/// method's dispatch must look them up under the same name (#11528).
// Cost: O(a), a = total length of the arguments' spellings.
pub(crate) fn parametric_role_pun_name(
    base_name: &str,
    type_args: &[Value],
) -> (String, String) {
    let role_spelling = format!(
        "{}[{}]",
        base_name,
        type_args
            .iter()
            .map(super::registration_class::type_value_name)
            .collect::<Vec<_>>()
            .join(",")
    );
    let identity_suffix: Vec<String> = type_args
        .iter()
        .filter(|arg| !pun_arg_spelling_is_identity(arg))
        .map(crate::runtime::utils::value_which_key)
        .collect();
    let pun_name = if identity_suffix.is_empty() {
        role_spelling.clone()
    } else {
        format!("{role_spelling}\u{0}{}", identity_suffix.join(","))
    };
    for registered in [&role_spelling, &pun_name] {
        crate::value::value_arg_role_display::note_value_arg_role(registered, base_name, type_args);
    }
    (role_spelling, pun_name)
}

fn pun_arg_spelling_is_identity(arg: &Value) -> bool {
    matches!(
        arg.view(),
        ValueView::Package(_)
            | ValueView::ParametricRole { .. }
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Enum { .. }
            | ValueView::Rat(..)
            | ValueView::Nil
    )
}

/// Names a role body declares as its own lexicals, for
/// [`Interpreter::persist_role_body_lexicals`].
///
/// `DeferredBodyOp::declared_vars` covers plain `my $x` only. A body-scoped
/// TYPE (`my class KV does Iterator { ... }`, as `Hash::Agnostic` declares
/// for its `.kv` iterator) is a `ClassDecl`/`RoleDecl` op, so it is absent
/// there — and a type object that is not recognized as declared is dropped
/// by the package-value filter, on the assumption that it belongs to the
/// surrounding compunit. That left a punned role's `.kv` reporting
/// `Undeclared name: KV`. Only a LEXICAL declaration counts: an `our class`
/// is a package symbol, already reachable by its qualified name.
pub(crate) fn collect_role_body_declared_names(
    ops: &[crate::opcode::DeferredBodyOp],
    out: &mut HashSet<String>,
) {
    for op in ops {
        out.extend(op.declared_vars.iter().map(|s| s.as_str().to_string()));
        match &op.raw {
            Stmt::ClassDecl {
                name,
                is_lexical: true,
                ..
            }
            | Stmt::RoleDecl { name, .. } => {
                out.insert(name.as_str().to_string());
            }
            _ => {}
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Record that the user classes inheriting from `owner` which declare a
    /// `multi` candidate of `method` themselves composed their dispatcher
    /// before the `augment` stamped `epoch` added a candidate to `owner`:
    /// Rakudo builds a subclass's dispatcher from its parent's at composition,
    /// so that candidate never joins it (#16049).
    // Cost: O(c * m), c = registered classes, m = overloads of `method` per class.
    fn freeze_subclass_dispatchers(&mut self, owner: Symbol, method: Symbol, epoch: u64) {
        let frozen: Vec<Symbol> = {
            let reg = self.registry();
            reg.classes
                .iter()
                .filter(|(_, class_def)| class_def.mro.contains(&owner))
                .filter(|(name, _)| name.as_str() != owner.as_str())
                .filter(|(name, _)| {
                    reg.user_method_overloads(name, method.as_str())
                        .is_some_and(|defs| defs.iter().any(|d| d.is_multi))
                })
                .map(|(name, _)| Symbol::intern(name))
                .collect()
        };
        if frozen.is_empty() {
            return;
        }
        let mut reg = self.registry_mut();
        for class in frozen {
            reg.frozen_dispatchers.entry((class, method)).or_insert(epoch);
        }
    }

    pub(crate) fn register_cstruct_class(&mut self, name: &str) {
        self.registry_mut().cstruct_classes.insert(name.to_string());
    }

    /// `is repr('CPPStruct')`: a struct with C++ layout rules, which for the
    /// fields NativeCall marshals are C's. Laid out and allocated as a CStruct;
    /// only the REPR it reports differs.
    pub(crate) fn register_cppstruct_class(&mut self, name: &str) {
        let mut reg = self.registry_mut();
        reg.cstruct_classes.insert(name.to_string());
        reg.cppstruct_classes.insert(name.to_string());
    }

    pub(crate) fn register_cpointer_class(&mut self, name: &str) {
        self.registry_mut()
            .cpointer_classes
            .insert(name.to_string());
    }

    /// `is repr('VMArray')` / `is repr('VMHash')`: a bare VM storage class.
    /// Recorded under its short name (the last `::` segment), which is what
    /// `nqp::create` matches it by.
    pub(crate) fn register_vm_storage_class(&mut self, name: &str, is_hash: bool) {
        let name = crate::qualified::last_segment(crate::qualified::known_symbol(name))
            .as_str()
            .to_string();
        if is_hash {
            self.registry_mut().vmhash_classes.insert(name);
        } else {
            self.registry_mut().vmarray_classes.insert(name);
        }
    }

    /// The roles a role composes, transitively, nearest first — the order
    /// Rakudo runs their bodies in when a class composes `role_name`.
    pub(crate) fn role_ancestor_names(&self, role_name: &str) -> Vec<String> {
        let mut seen: Vec<String> = Vec::new();
        let mut queue: Vec<String> = vec![role_name.to_string()];
        let mut idx = 0;
        while idx < queue.len() {
            let current = queue[idx].clone();
            idx += 1;
            let base = current
                .split_once('[')
                .map(|(b, _)| b.to_string())
                .unwrap_or(current);
            let Some(parents) = self.registry().role_parents.get(&base).cloned() else {
                continue;
            };
            for parent in parents {
                let parent_base = parent
                    .split_once('[')
                    .map(|(b, _)| b.to_string())
                    .unwrap_or(parent);
                if parent_base != role_name
                    && !seen.contains(&parent_base)
                    && self.registry().roles.contains_key(&parent_base)
                {
                    seen.push(parent_base.clone());
                    queue.push(parent_base);
                }
            }
        }
        seen
    }
}
