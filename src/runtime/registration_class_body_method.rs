//! Named phases of `register_class_decl` (ADR-0019 D0): the `method` /
//! `submethod` arm of the class-body walk. Pure mechanical extraction from
//! `registration_class_decl.rs` — no behavior change.

use super::registration_class::make_delegation_method;
use super::registration_class_body::ClassBodyCx;
use super::registration_class_body_method_forms::method_sub_form_params;
use super::*;
use crate::ast::HandleSpec;
use crate::symbol::Symbol;

impl Interpreter {
    /// The `method` arm of the class-body walk: validate the declaration,
    /// build its `MethodDef`, install it in the method table, and register
    /// its exported / native / `our` / `my` side forms.
    pub(super) fn class_body_method_decl(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
    ) -> Result<(), RuntimeError> {
        // ADR-0019 D3-7: `decl` is precompiled by the compiler at plan
        // lowering (`CompiledClassDeclPlan::method_decls`) and read here by
        // position via the same cursor `method_name_chunks` already uses
        // (D3-1) — `class_body_method_decl` no longer calls
        // `CompiledMethodDecl::from_stmt` on the raw statement itself.
        let chunk_idx = cx.method_name_chunk_idx;
        cx.method_name_chunk_idx += 1;
        let decl = cx
            .method_decls
            .get(chunk_idx)
            .cloned()
            .expect("method_decls misaligned with class body walk");
        self.validate_private_access_in_stmts(cx.name, &decl.body, &cx.type_aliases)?;
        crate::runtime::registration_class_attr::validate_attr_declared_in_class(&cx.attr_ctx(), &decl.body)?;
        let deprecated_message = self.declared_deprecated_message(
            decl.deprecated_message.as_ref(),
            &decl.custom_traits,
        )?;
        // In BUILD/TWEAK submethods, :$!attr parameters must refer
        // to declared attributes; reject undeclared ones with
        // X::Attribute::Undeclared.
        {
            let mn = decl.name.resolve();
            if mn == "BUILD" || mn == "TWEAK" {
                for pd in &decl.param_defs {
                    if pd.name.starts_with('!') && pd.name != "!" {
                        let attr_name = &pd.name[1..]; // strip '!'
                        if !cx.class_own_attrs.contains(attr_name) {
                            let err = crate::runtime::registration_class_attr::undeclared_attr_error(&cx.attr_ctx(), attr_name, "!");
                            self.set_current_package(cx.saved_package.clone());
                            self.env = cx.saved_env.clone();
                            return Err(err);
                        }
                    }
                }
            }
        }
        // ADR-0019 D3-1: the chunk at this cursor position was compiled from
        // this exact statement's `name_expr` at plan-lowering time — the
        // compiler and this walk both flatten `SyntheticBlock` the same way,
        // so position, not name, is the shared key (see
        // `Compiler::compile_method_name_chunks`).
        let resolved_method_name = if decl.name_expr.is_some() {
            let chunk = cx
                .method_name_chunks
                .get(chunk_idx)
                .and_then(|c| c.as_ref())
                .expect("method_name_chunks misaligned with class body walk");
            self.run_decl_expr(chunk)?.to_string_value()
        } else {
            // `method d:sym(NAWS)` names its colon pair now (#20670).
            let name = decl.name.resolve();
            self.resolve_deferred_decl_name(&name)?.unwrap_or(name)
        };
        let mut effective_param_defs = crate::method_signature_shared::effective_method_param_defs(
            &decl.param_defs,
            cx.is_hidden,
        );
        // ADR-0019 D3-8b: the main-pass compiled bytecode this method body
        // may already have (`decl.compiled_routine_key`,
        // `Compiler::compile_method_body`, ADR-0019 D3-8a) was compiled from
        // `effective_param_defs` at THIS point in the pipeline — before the
        // ::?CLASS substitution below, which `compile_method_body`
        // deliberately never performs (design decision 3: a type-constraint
        // STRING is bind-time-only data, never baked into bytecode).
        // Snapshot it here so the install-by-key guard further down compares
        // against exactly what the compiler computed, not this function's
        // substituted copy.
        let mut raw_param_defs_for_key_check = effective_param_defs.clone();
        // Resolve the ::?CLASS pseudo-type in parameter type
        // constraints to the enclosing class (raku fixes ::?CLASS
        // at compile time to the declaring class), mirroring the
        // attribute-type resolution above. Without this, binding a
        // non-invocant `::?CLASS:U \t` param type-checks against
        // the literal string "::?CLASS:U" and always fails.
        for pd in effective_param_defs.iter_mut() {
            if let Some(tc) = &pd.type_constraint
                && tc.contains("::?CLASS")
            {
                pd.type_constraint = Some(tc.replace("::?CLASS", cx.name));
            }
        }
        // A nested class's short name in a method type constraint is private
        // to its declaring class (`Docker::File::Label` written as `Label`).
        // Qualify it once in the stored method signature so dispatch does not
        // perform package resolution on every invocation.
        for pd in effective_param_defs.iter_mut() {
            if let Some(tc) = &pd.type_constraint {
                let resolved = self.resolve_method_type_name(cx.name, tc);
                if resolved != *tc {
                    pd.type_constraint = Some(resolved);
                }
            }
        }
        // A `constant` alias of a type names the aliased type, resolved here
        // in the declaring scope as for a sub (#11555). A multi keeps its
        // spellings, as `register_sub_decl_with_metadata` does.
        if !decl.multi
            && let Some(defs) = self.canonical_signature_param_types(&effective_param_defs)
        {
            effective_param_defs = defs;
        }
        // A `C[T]` parameter type is evaluated once, here, so the method's
        // `Signature` reports the type object it denotes (`.REPR`, `.of`): an
        // `is native` method's trait handler reads exactly that.
        self.resolve_decl_parameterizations(&effective_param_defs, decl.return_type.as_deref());
        // A parameter trait only a user `trait_mod:<is>(Parameter ...)` knows
        // (`method m(Int :$val! is mcp-type<number>)`) is applied here, in
        // the declaring scope, as for a sub's parameters.
        self.check_param_custom_traits(&effective_param_defs)?;
        // Raku methods never get an implicit `*@_` (unlike subs) -- a
        // signature-less method body that reads a bare `@_` directly (ADR-
        // 0019 D3-9's precomputed `uses_bare_positional_args`, so this reads
        // a bool instead of re-scanning `decl.body`) is rejected instead:
        // the installed `MethodDef` body below is swapped for the synthetic
        // die-only body, matching `Compiler::compile_method_body`'s
        // identical check so the byte-parity match further down still
        // lines up. Mirror the same implicit-`*@_` insertion onto the
        // pre-substitution snapshot: it depends only on names/slurpy-ness
        // (never on `type_constraint` content), so it commutes with the
        // substitution above and stays byte-identical to what
        // `compile_method_body` computed.
        let needs_placeholder_die =
            crate::method_signature_shared::needs_direct_positional_placeholder_die_from_flag(
                decl.param_defs.is_empty(),
                decl.uses_bare_positional_args,
                &mut effective_param_defs,
            );
        crate::method_signature_shared::needs_direct_positional_placeholder_die_from_flag(
            decl.param_defs.is_empty(),
            decl.uses_bare_positional_args,
            &mut raw_param_defs_for_key_check,
        );
        let effective_params: Vec<String> = effective_param_defs
            .iter()
            .map(|p| p.name.clone())
            .collect();
        // ADR-0019 D3-8b (design decision 4): install the main-pass compiled
        // bytecode by key when it resolves in the ambient compiled-function
        // pool AND its params/param_defs match what THIS registration walk
        // just computed. `ParamDef` has no `PartialEq` (it embeds `Expr`,
        // which does not derive it either — adding that is a much larger,
        // separate change), so structural equality is checked via `Debug`
        // formatting, matching the comparison already used to pin
        // main-pass/registration-time byte parity in the D3-8a test suite
        // (`compiler/helpers_method_body.rs`). This is exact, not a
        // heuristic: both sides are derived from the SAME cloned
        // `decl.param_defs`/`decl.body` in this single process, so there is
        // no cross-run Symbol-id or closure-ordinal divergence to normalize
        // away (unlike that test, which compares two separate compiles).
        // A mismatch (or missing key) leaves `compiled_code`/`compiled_fns`
        // `None`, falling back unchanged to the registration-time throwaway
        // compile (`compile_method_def_in_place_with_dist` via the bulk
        // `compile_class_methods` pass).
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
                    && format!("{:?}", cf.param_defs) == format!("{raw_param_defs_for_key_check:?}")
            });
        // mutsu mutsu#14870: an `is export` routine nested in a method body is
        // exported at compile time, like one nested in a `sub` body.
        if let Some(cf) = matched_compiled_fn
            && cf.has_nested_export_plans()
        {
            self.register_nested_exported_subs(cf, cx.compiled_fns)?;
        }
        let installed_compiled_code =
            matched_compiled_fn.map(|cf| cf.code.clone());
        let installed_compiled_fns = matched_compiled_fn.and_then(|cf| cf.compiled_fns.clone());
        // A method hoisted out of a nested block of the body closes over that
        // block's lexicals; the block filed the capture when it ran (see
        // `vm_nested_method_capture`). A block that never ran leaves none, and
        // the method is installed regardless, as in rakudo.
        let nested_capture = decl.nested_capture_index.and_then(|index| {
            self.lexicals
                .nested_method_captures
                .remove(&(Symbol::intern(cx.name), index))
        });
        // A method a slang's action worked on at parse time keeps that
        // object's cell: its composed roles, their attributes and its
        // identity (ADR-19903).
        let method_cell =
            crate::runtime::minted_meta_objects::adopted_routine_cell(&decl.custom_traits)
                .unwrap_or_default();
        method_cell.note_declared_traits(
            decl.custom_traits.iter().map(|(t, _)| t.as_str()),
            decl.is_hidden_from_backtrace,
            deprecated_message.as_ref(),
        );
        let def = MethodDef {
            value_prototype: decl.value_prototype.map(|site| std::sync::Arc::new(
                crate::value::RoutinePrototype::new(site, method_cell.clone()))),
            syms: Default::default(),
            lexical_package: crate::symbol::Symbol::intern(&cx.saved_package),
            lexical_import_chain: Default::default(),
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
            // Use is_submethod for the MethodDef is_my flag, which
            // controls inheritance filtering (submethods not inherited).
            // `my method` and `our method` are NOT added to the method
            // table at all — they are only registered as functions.
            is_my: decl.is_submethod,
            role_origin: None,
            original_role: None,
            // `::?CLASS` is fixed at compile time to the declaring class, in a
            // RETURN constraint (`method mark(--> ::?CLASS:D)`, the idiom
            // Language/grammars.rakudoc uses) exactly as in the parameter
            // constraints substituted above. Left literal, the return check
            // tried to resolve a type literally named `::?CLASS:D`.
            return_type: decl.return_type.as_ref().map(|rt| {
                let resolved = rt.replace("::?CLASS", cx.name);
                // Return constraints have the same declaring-class lexical
                // scope as parameter constraints.  Resolve a nested short
                // name here so a class such as `class Attribute` shadows a
                // core type with the same leaf name in `--> Attribute`.
                let resolved = self.resolve_method_type_name(cx.name, &resolved);
                self.declared_type_alias_target(&resolved)
                    .unwrap_or(resolved)
            }),
            compiled_code: installed_compiled_code,
            compiled_fns: installed_compiled_fns,
            delegation: None,
            is_default: decl.is_default_candidate,
            deprecated_message: deprecated_message.clone(),
            is_submethod: decl.is_submethod,
            is_hidden_from_backtrace: decl.is_hidden_from_backtrace,
            captured_env: nested_capture,
            capture_cell: None,
            source_file: self.current_source_file(),
            role_param_bindings: None,
            nested_capture_index: decl.nested_capture_index,
            captured_readonly: Some(self.lexicals.capture_declaring_readonly_state()),
            routine_cell: method_cell.clone(),
            augment_epoch: 0,
        };
        // `my method` and `our method` are NOT part of the class
        // method table — they are only callable as functions.
        // Submethods (is_submethod=true) DO go in the table even
        // though they also have is_my=true from the parser.
        // `my method` and `our method` are NOT part of the class
        // method table — they are only callable as functions.
        // Submethods (is_submethod=true) DO go in the table even
        // though they also have is_my=true from the parser.
        let prototype = def.value_prototype.clone();
        let mut candidate_idx = 0;
        let is_lexical_only = decl.is_my && !decl.is_submethod;
        let is_our_only = decl.is_our;
        if !is_lexical_only && !is_our_only {
            // ADR-0019 F4c-9b: the registry's `method_entries` table is the
            // sole store now -- every write goes straight through the
            // mutator API, with no `cx.class_def.methods` half left to keep
            // in lockstep.
            let owner = Symbol::intern(cx.name);
            let method_sym = Symbol::intern(&resolved_method_name);
            if decl.multi {
                candidate_idx = self.types.registry_mut().push_user_method(owner, method_sym, def);
            } else {
                // Check for duplicate non-multi method definition.
                // Only error if the existing method was defined in
                // this class (not composed from a role) AND shares the
                // same privacy: a private `method !foo` and a public
                // `method foo` live in separate namespaces and do not
                // collide (they are stored together but dispatch filters
                // on `is_private`).
                let new_is_private = def.is_private;
                if let Some(existing) = self
                    .types.registry()
                    .user_method_overloads(cx.name, &resolved_method_name)
                {
                    let conflicts = existing
                        .iter()
                        .any(|m| m.role_origin.is_none() && m.is_private == new_is_private);
                    if conflicts {
                        return Err(RuntimeError::new(format!(
                            "Package '{}' already has a method '{}' (did you mean to declare a multi method?)",
                            cx.name, resolved_method_name
                        )));
                    }
                }
                // A non-multi method replaces prior same-privacy
                // candidates but must preserve methods of the OTHER
                // privacy stored under the same name.
                self.types.registry_mut()
                    .retain_user_methods(owner, method_sym, |m| {
                        // A role's `multi` stays, for the class's conflict
                        // check to refuse beside this only method.
                        m.is_private != new_is_private || (m.is_multi && m.role_origin.is_some())
                    });
                candidate_idx = self.types.registry_mut().push_user_method(owner, method_sym, def);
            }
        }
        // A method declared `is export` is importable as a *sub* whose
        // invocant becomes the first (typed) positional and whose body
        // dispatches back to the method — `import ClassName` then makes
        // both an operator method (`method infix:<as> is export`, so
        // `$obj as $x` resolves to it) and a plain-named one (`method
        // greet() is export`, so `greet($obj)` resolves to it) importable.
        // `register_exported_operator_method_sub`'s forwarding body is
        // name-agnostic despite the name — it dispatches on whatever
        // `resolved_method_name` is.
        if decl.is_export && !self.module.suppress_exports {
            let tags = if decl.export_tags.is_empty() {
                vec!["DEFAULT".to_string()]
            } else {
                decl.export_tags.clone()
            };
            self.register_exported_operator_method_sub(
                cx.name,
                &resolved_method_name,
                &effective_param_defs,
                tags,
            );
        }
        // Apply custom trait_mod:<is> for each non-builtin trait on methods.
        // `__`-prefixed entries are internal parser markers, never user
        // traits, so they never reach a user `trait_mod:<is>` candidate.
        self.apply_method_is_traits(
            cx.name,
            &resolved_method_name,
            &effective_params,
            &effective_param_defs,
            &decl.body,
            decl.is_rw,
            decl.is_raw,
            super::trait_dynamics::RoutineTraitDynamics::new(if decl.is_our { "our" } else { "" }, if decl.multi { "multi" } else { "" }),
            decl.return_type.as_deref(),
            &decl.custom_traits,
            &method_cell,
            candidate_idx,
        )?;
        self.types.finish_method_value_prototype(prototype.as_deref(), cx.name, &resolved_method_name, candidate_idx)?;
        // `handles` on a method: synthesize forwarder methods that
        // delegate to the return value of this method. E.g.
        //   method Str() handles 'uc' { 'x' }
        // registers a `uc` method that calls `self.Str.uc(|@_)`.
        if !decl.handles.is_empty() {
            // Encode "method-based delegation" by prefixing the
            // source method name with `&`; the delegation dispatch
            // sites recognize this prefix and invoke the named
            // method on self to obtain the delegate.
            let source_attr_marker = format!("&{}", resolved_method_name);
            let handles = self.expand_handle_specs(&decl.handles);
            for spec in &handles {
                match spec {
                    HandleSpec::Name(target) => {
                        let delegation = make_delegation_method(&source_attr_marker, target);
                        self.types.registry_mut().push_user_method(
                            Symbol::intern(cx.name),
                            Symbol::intern(target),
                            delegation,
                        );
                    }
                    HandleSpec::Rename { exposed, target } => {
                        let delegation = make_delegation_method(&source_attr_marker, target);
                        self.types.registry_mut().push_user_method(
                            Symbol::intern(cx.name),
                            Symbol::intern(exposed),
                            delegation,
                        );
                    }
                    HandleSpec::Wildcard => {
                        cx.class_def
                            .wildcard_handles
                            .push(source_attr_marker.clone());
                    }
                    HandleSpec::Regex(pattern) => {
                        cx.class_def
                            .wildcard_handles
                            .push(format!("{}:regex:{}", source_attr_marker, pattern));
                    }
                    HandleSpec::Type(_) => {
                        // Method-based delegation via a type name
                        // is not yet supported; fall through.
                    }
                    // Expression-backed specs are expanded before this branch.
                    HandleSpec::Expr(_) => {}
                }
            }
        }
        // `our method` also registers as a package-scoped sub
        if decl.is_our {
            let qualified_name = crate::qualified::qualified_text(cx.name, &resolved_method_name)
                .as_str()
                .to_string();
            let (our_params, our_param_defs) =
                method_sub_form_params(&effective_params, &effective_param_defs);
            let func_def = crate::ast::FunctionDef {
                is_cached: false,
                package: Symbol::intern(cx.name),
                name: Symbol::intern(&resolved_method_name),
                params: our_params.into(),
                param_defs: our_param_defs.into(),
                body: decl.body.clone(),
                is_test_assertion: false,
                is_hidden_from_backtrace: decl.is_hidden_from_backtrace,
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
                routine_host: Default::default(),
            };
            self.types.routines_mut().functions_mut().insert(
                Symbol::intern(&qualified_name),
                std::sync::Arc::new(func_def),
            );
            // Invalidate name-keyed resolution caches.
            self.invalidate_fn_resolution();
        }
        // `my method` registers as a lexically-scoped function
        // (callable as `name(invocant)` inside the class body). A submethod
        // carries `is_my` too but is no function: registering it took the
        // name from a same-named `our sub` in the class body (Monad::Result's
        // `submethod ok` next to `our sub ok`).
        if decl.is_my && !decl.is_submethod {
            let (my_params, my_param_defs) =
                method_sub_form_params(&effective_params, &effective_param_defs);
            let mut func_def = crate::ast::FunctionDef {
                is_cached: false,
                package: Symbol::intern(cx.name),
                name: Symbol::intern(&resolved_method_name),
                params: my_params.into(),
                param_defs: my_param_defs.into(),
                body: decl.body.clone(),
                is_test_assertion: false,
                is_hidden_from_backtrace: decl.is_hidden_from_backtrace,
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
                routine_host: Default::default(),
            };
            // The sub form compiles like any routine, so a call of the value
            // runs bytecode instead of recompiling the AST (#14572).
            let compiled = self.otf_compile_function_def_in_sets(&func_def, &[]);
            func_def.compiled = crate::ast::host_slot::HostSlot::new(std::sync::Arc::new(
                crate::compiled_lazy::RoutineBody::plain(crate::compiled_lazy::LazyFn::owned(
                    compiled,
                )),
            ));
            // The class body's registry restore drops the short name, but the
            // methods of the class are closures over this scope: carry the
            // routine in the env under the reserved block-lexical key, the way
            // a `my sub` of the body does, so `foo(self)` / `&foo` resolve from
            // a sibling method (Proxy's `callwith :&FETCH, :&STORE`).
            let lexical_sub = self.sub_value_from_function_def(func_def.clone());
            self.env.insert(
                format!("{}{resolved_method_name}", crate::env::CLASS_LEXICAL_METHOD_PREFIX),
                lexical_sub.clone(),
            );
            self.env.insert(
                format!("{}{resolved_method_name}", crate::env::BLOCK_LEXICAL_SUB_PREFIX),
                lexical_sub,
            );
            // Register under the short name (lexical scope)
            self.types.routines_mut().functions_mut().insert(
                Symbol::intern(&resolved_method_name),
                std::sync::Arc::new(func_def.clone()),
            );
            // Also register under the qualified name for consistency
            let qualified_name = crate::qualified::qualified_text(cx.name, &resolved_method_name)
                .as_str()
                .to_string();
            self.types.routines_mut().functions_mut().insert(
                Symbol::intern(&qualified_name),
                std::sync::Arc::new(func_def),
            );
            // Invalidate name-keyed resolution caches.
            self.invalidate_fn_resolution();
            // Mark as my-scoped so it doesn't appear in the package stash
            self.types.mark_my_scoped_package_item(qualified_name);
        }
        Ok(())
    }
}
