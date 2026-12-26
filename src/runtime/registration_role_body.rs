//! Attribute declarations and eager lexical routine/subset registration for
//! the role-body walk (ADR-0019 D0).

use super::registration_role_arguments::insert_own_attribute;
use super::registration_role_decl::RoleDeclCx;
use super::*;

impl Interpreter {
    /// Whether an attribute's `is default(...)` argument means the same thing
    /// at the role's declaration as in every class that composes the role: it
    /// names no type parameter, consuming class, role-body type or lexical
    /// variable, and every bare word in it already resolves. An argument with
    /// a closure or a declaration in it is not looked into and answers
    /// `false`.
    // Cost: O((c + o) * p), c = constants of the chunk, o = its ops, p = type
    // parameters and body-declared types of the role.
    fn role_attr_default_is_closed(
        &self,
        cx: &RoleDeclCx<'_>,
        arg: &crate::opcode::DeclTraitArg,
    ) -> bool {
        let chunk = match arg {
            crate::opcode::DeclTraitArg::Literal(_) => return false,
            crate::opcode::DeclTraitArg::Ast(_) => return false,
            crate::opcode::DeclTraitArg::Compiled(chunk) => chunk,
        };
        let code = &chunk.code;
        if !code.stmt_pool.is_empty()
            || code
                .free_var_syms
                .iter()
                .any(|sym| {
                    // The slot of a value computed at compile time is no
                    // variable of the program.
                    sym.with_str(|name| {
                        crate::env::is_plain_user_lexical(name)
                            && !crate::anon_names::is_begin_value_slot(name)
                    })
                })
        {
            return false;
        }
        let bound_by_role = |word: &str| {
            matches!(word, "CLASS" | "ROLE" | "PACKAGE" | "self")
                || cx.body_declared_types.contains(word)
                || cx
                    .type_params
                    .iter()
                    .any(|p| p.trim_start_matches(['$', '@', '%', '&', ':', '\\']) == word)
        };
        let names_role_binding = code.constants.iter().any(|c| match c.view() {
            ValueView::Str(s) => s
                .split(|ch: char| !(ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\'')))
                .any(bound_by_role),
            _ => false,
        });
        !names_role_binding
            && code.ops.iter().all(|op| match op {
                crate::opcode::OpCode::GetBareWord(idx, _)
                | crate::opcode::OpCode::GetBareWordOverScalar(idx, _) => {
                    let name = code.const_sym(*idx);
                    let term = crate::term_names::term_key_sym(name);
                    self.env.get_sym(term).is_some()
                        || self.env.get_sym(name).is_some()
                        || self.has_type(name.as_str())
                }
                _ => true,
            })
    }

    /// The `has` arm of the role-body walk: record the attribute (or
    /// class-level attribute) and its per-(role, attr) trait metadata.
    pub(super) fn role_body_has_decl(
        &mut self,
        cx: &mut RoleDeclCx<'_>,
        name: crate::symbol::Symbol,
        sigil: char,
    ) -> Result<(), RuntimeError> {
        // Look up this attribute's precompiled descriptor (ADR-0019 D2b
        // remainder/D10) by name — see the identical rationale in
        // `class_body_has_decl`. `compile_role_attr_decls` has always
        // covered a class-level `our`/`my` role attribute too (unlike the
        // class side before D10), so this lookup has never needed a
        // raw-statement fallback.
        let mut decl = cx
            .attr_decls
            .iter()
            .find(|(n, decl)| *n == name && decl.sigil == sigil)
            .map(|(_, decl)| decl.clone())
            .expect("role_body_has_decl: no attr_decls entry for this Attr op's name");
        let attr_name_str = decl.name.clone();
        // A class-level (`my $.x` / `our $.x`) role attribute is NOT a
        // per-instance attribute: it becomes a class-level attribute on the
        // consuming class (accessor on the type object, `C.x`) — exactly
        // like `class C { my $.x }`. Record its default expr keyed by
        // (role, attr) and skip the per-instance attribute registration, so
        // no per-instance accessor shadows the class-level fallback.
        if decl.is_my || decl.is_our {
            let mut registry = self.types.registry_mut();
            let position = registry.role_class_level_attrs.len();
            registry.role_class_level_attrs.insert(
                (cx.name.to_string(), attr_name_str.clone()),
                super::decl_types::RoleClassLevelAttr {
                    position,
                    sigil: decl.sigil,
                    scalar: super::class_scoped_accessor::ClassLevelScalar {
                        type_constraint: decl.type_constraint.clone(),
                        is_default: decl.is_default.clone(),
                    },
                    initializer: decl.default.clone(),
                },
            );
            return Ok(());
        }
        cx.role_def
            .own_attribute_names
            .insert(attr_name_str.clone());
        // Carry an `is Type` container trait (`has @.a is G::A`) so it
        // can be transferred to the consuming class at composition and
        // its element type enforced.
        if let Some(it) = &decl.is_type {
            self.types.registry_mut()
                .role_attribute_is_types
                .insert((cx.name.to_string(), attr_name_str.clone()), it.clone());
        }
        // The declared type of a role attribute (`has Int $.x`,
        // `has Callable %!c{Mu:U}`) is recorded per (role, attr) and
        // copied onto every consuming/punned class, since a role has
        // no class of its own to hold `attribute_types`. `::?CLASS`
        // stays unresolved here — it names the *consuming* class, so
        // it is substituted at composition.
        if let Some(tc) = &decl.type_constraint {
            // A type imported under its short name (`has Pointer $!p` after
            // `use NativeCall`) is named by what the DECLARING scope maps the
            // spelling to, as a class attribute's is
            // (`class_body_has_decl`): the consuming class may not import it.
            let tc = self.lexical_type_storage_name(tc.clone());
            self.types.registry_mut()
                .role_attribute_types
                .insert((cx.name.to_string(), attr_name_str.clone()), tc);
        }
        if let Some(ts) = &decl.type_smiley {
            self.types.registry_mut()
                .role_attribute_smileys
                .insert((cx.name.to_string(), attr_name_str.clone()), ts.clone());
        }
        // `is default(...)` on a role attribute can reference the role's
        // type parameters (`is default(T)`), and such an argument cannot be
        // evaluated until composition: stash the expression keyed by (role,
        // attr); it is copied to the consuming class and evaluated at instance
        // construction (with type params bound). Any other argument is
        // evaluated here, once for every consumer, as rakudo does (#23061).
        if !cx.is_hoisted_shell
            && let Some(def_arg) = &decl.is_default
            && self.role_attr_default_is_closed(cx, def_arg)
            && let Ok(value) = self.eval_decl_trait_arg(def_arg)
        {
            let value = crate::opcode::DeclTraitArg::Literal(value);
            if decl.default_is_trait {
                decl.default = Some(value.clone());
            }
            decl.is_default = Some(value);
        }
        if let Some(def_arg) = &decl.is_default {
            self.types.registry_mut().role_attribute_default_exprs.insert(
                (cx.name.to_string(), attr_name_str.clone()),
                def_arg.clone(),
            );
        }
        // Check if this attribute already exists from a composed role
        if let Some(existing) = cx
            .role_def
            .attributes
            .iter()
            .find(|a| a.name == attr_name_str && a.sigil == decl.sigil)
        {
            // The attribute already exists from a parent role composition.
            // Record the conflict; the existing one came from a composed role.
            // We need to figure out which role contributed it.
            let parent_role = self
                .types.registry()
                .role_parents
                .get(cx.name)
                .and_then(|parents| {
                    parents.iter().find(|p| {
                        let base = p.split_once('[').map(|(b, _)| b).unwrap_or(p.as_str());
                        self.types.registry().roles.get(base).is_some_and(|r| {
                            r.attributes
                                .iter()
                                .any(|a| a.name == attr_name_str && a.sigil == decl.sigil)
                        })
                    })
                })
                .cloned()
                .unwrap_or_else(|| "unknown".to_string());
            let _ = existing;
            cx.role_def.attribute_conflicts.push((
                format!("{}!{attr_name_str}", decl.sigil),
                cx.name.to_string(),
                parent_role,
            ));
        }
        if crate::runtime::attribute_accessor_conflicts(
            &cx.role_def.attributes,
            &attr_name_str,
            decl.sigil,
            decl.is_public,
        ) {
            return Err(RuntimeError::new(format!(
                "Two or more attributes declared that both want an accessor method '{}'",
                attr_name_str
            )));
        }
        // The type may be a parameter of the role, or a name only a consumer
        // binds: what a default can never fit is decided for a core type.
        if let Some(constraint) = decl.type_constraint.as_deref()
            && crate::known_types::is_known_type_constraint(constraint)
            // A native one is unboxed when a class composes the role.
            && (decl.default_is_trait
                || !crate::native_types::is_native_array_element_type(constraint))
            && !cx.type_params.iter().any(|p| p.trim_start_matches(':') == constraint)
        {
            self.validate_static_attribute_default(
                &attr_name_str,
                decl.sigil,
                decl.default.as_ref().filter(|_| !decl.default_is_seed),
                Some(constraint),
                decl.type_smiley.as_deref(),
                decl.default_is_trait,
            )?;
        }
        // Apply role-level `is rw`: same logic as class_is_rw
        // `is readonly` on individual attributes overrides `is rw` on the role
        let effective_is_rw =
            !decl.is_readonly && (decl.is_rw || cx.role_is_rw);
        let declared_shape = decl
            .declared_shape
            .clone()
            .or_else(|| self.resolve_dynamic_attr_shape(&decl));
        let own = ClassAttributeDef {
            name: attr_name_str.clone(),
            is_public: decl.is_public,
            default: decl.default.clone(),
            captured_env: self.capture_attr_decl_lexicals(decl.default.as_ref()),
            captured_unit: None,
            role_param_bindings: None,
            declaring_package: Some(crate::symbol::Symbol::intern(cx.name)),
            is_rw: effective_is_rw,
            is_required: self.attr_required_trait(&decl)?,
            sigil: decl.sigil,
            type_constraint: decl.type_constraint.clone(),
            where_constraint: decl.where_constraint.clone(),
            declared_shape,
            source_line: decl.decl_line,
            source_file: self.current_source_file_sym(),
            default_is_seed: decl.default_is_seed,
            default_is_trait: decl.default_is_trait,
        };
        insert_own_attribute(&mut cx.role_def.attributes, own);
        if decl.where_constraint.is_some() {
            Self::mark_attr_where_constraint_seen();
        }
        if let Some(built) = decl.is_built {
            cx.role_def
                .attribute_built
                .insert(attr_name_str.clone(), built);
        }
        if crate::runtime::box_target::declares_box_target(&decl) {
            self.types.register_box_target(cx.name, &attr_name_str);
        }
        let attr_var_name = if decl.is_public {
            format!(".{}", attr_name_str)
        } else {
            format!("!{}", attr_name_str)
        };
        let handles = self.expand_handle_specs_with(&decl.handles, &decl.handle_exprs);
        self.apply_handle_specs_to_role(&handles, &attr_var_name, &mut cx.role_def);
        self.types.record_role_attribute_traits(cx, &decl, &attr_name_str);
        Ok(())
    }


    /// Register every `is export`ed `subset` declared directly in a role body
    /// at ROLE-DECLARATION time, in addition to the composition-time run.
    ///
    /// A role body's statements are deferred to composition (see
    /// `exec_register_role_op`'s comment on why), but a `subset` is a
    /// *declaration*, and rakudo installs it — and its `is export` entry — when
    /// the role is compiled, not when some class finally composes it. Deferring
    /// it wholesale meant a module that hands its types out from a role body
    /// exported nothing until an unrelated class composed the role:
    ///
    /// ```raku
    /// # Types.rakumod
    /// role Types { my subset IndRef of Pair is export(:IndRef) where {.key eq 'ind-ref'} }
    /// # consumer
    /// use Types :IndRef;   # imported nothing; `IndRef` fell back to a bareword Str
    /// ```
    ///
    /// `PDF::COS` is exactly this shape, and `PDF::COS::Tie`'s
    /// `multi method deref(IndRef $ind-ref!)` then failed role-composition
    /// validation with `Invalid typename 'IndRef' in parameter declaration.` —
    /// six PDF-family distributions ([#7993]).
    ///
    /// [#7993]: https://github.com/tokuhirom/mutsu/issues/7993
    ///
    /// Only `is export` subsets are registered here. A role-private one is
    /// already accepted in its own body via `RoleDeclCx::body_declared_types`
    /// and has no cross-module consumer to serve, so registering it early would
    /// widen its visibility for no gain. A subset whose base type is one of the
    /// role's own type parameters (`role R[::T] { my subset S of T … }`) is
    /// skipped too: its base is not known until the role is parameterised, so
    /// composition remains the only point where it can be registered correctly.
    pub(crate) fn register_role_body_exported_subsets(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
        type_params: &[String],
    ) {
        for op in deferred_body_ops {
            let Stmt::SubsetDecl {
                name,
                base,
                predicate,
                version,
                is_export: true,
                export_tags,
                is_my,
                ..
            } = &op.raw
            else {
                continue;
            };
            if type_params.iter().any(|tp| tp == base) {
                continue;
            }
            let resolved_name = name.resolve();
            self.register_subset_decl(
                &resolved_name,
                base,
                predicate.as_ref(),
                None,
                None,
                version,
                *is_my,
                0,
            );
            if self.module.suppress_exports {
                continue;
            }
            let (export_pkg, export_short) = match crate::qualified::split_qualified(
                crate::qualified::known_symbol(&resolved_name),
            )
            .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                Some((pkg, short)) => (pkg.to_string(), short.to_string()),
                // A role body's own package IS the role, so an unqualified
                // subset exports from the role's name (`use PDF::COS :IndRef`).
                None => (role_name.to_string(), resolved_name.clone()),
            };
            self.register_exported_var(export_pkg, export_short, export_tags.clone());
        }
    }

    /// Register every top-level (non-method) `sub` declared directly in a role
    /// body when the role is declared, rather than waiting for a later
    /// composition.
    ///
    /// A plain `sub` in a role body is a lexical helper of the role's own
    /// compilation unit, not a composition-time effect: Rakudo makes it (and
    /// any `is export` sub that calls it) callable the moment the role loads,
    /// with no class ever composing the role. Before this ran only the
    /// `is export`ed subs early (see the historical `Red::ResultSeq` note
    /// below) — a role-private helper stayed in `deferred_body_ops`, invisible
    /// until composition, so an exported sub that forward-referenced one (the
    /// common "public wrapper calls a private `_helper`" shape,
    /// `Date::Calendar::Strftime`'s `strftime` -> `_strftime`) died with
    /// "Unknown function" the moment it was called without ever composing the
    /// role. `run_block_raw`'s ordinary `SubDecl` handling already
    /// marks a non-`is export` sub my-scoped (see
    /// `runtime_encoding::mark_my_scoped_package_item`), so registering it
    /// here does not leak it to an importer that never asked for it — it only
    /// makes it resolvable to bare-name calls from routines running under this
    /// role's own package, exactly like a module's own private top-level
    /// helper already is.
    ///
    /// `SubDecl` is the only *executable* statement widened this way — a
    /// plain (or side-effecting) statement stays composition-only, since
    /// re-running it eagerly AND again at every composition would replay its
    /// side effects. Lexical TYPE declarations (`my class`, `my grammar`, …)
    /// get the equivalent treatment in
    /// [`Self::register_role_body_lexical_types`].
    ///
    /// Like an exported subset, an exported routine is a declaration that a
    /// consumer can import immediately.  Deferring it until composition loses
    /// `use Red::ResultSeq`'s `create-resultseq` export: Red's custom HOW calls
    /// that routine while composing a model, before anything has composed the
    /// `Red::ResultSeq` role itself.
    ///
    /// A hoisted forward-reference registration runs at the head of the unit,
    /// before its constants, BEGIN blocks and other compile-time lexicals
    /// exist. A sub with a user trait waits for the role's in-sequence
    /// registration then: the trait's argument may read any of them
    /// (`sub calloc(...) is native(stdlib)`, #19944), and a trait applied at
    /// the hoist would have read `Any`. The hoist of a plain sub
    /// (`Compiler::hoist_one_sub_decl`) strips the same traits.
    pub(crate) fn register_role_body_exported_subs(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
        hoisted: bool,
    ) -> Result<(), RuntimeError> {
        let saved_package = self.current_package().to_string();
        self.set_current_package(role_name.to_string());
        let shadowed = self.bind_role_body_static_aggregates(role_name, deferred_body_ops);
        // A `my method`'s routine also binds `&name`, which is the role body's
        // and no other scope's: its methods find the routine in the role's
        // package.
        let method_forms: Vec<(String, Option<Value>)> = deferred_body_ops
            .iter()
            .filter_map(|op| match &op.raw {
                Stmt::SubDecl {
                    name,
                    custom_traits,
                    ..
                } if custom_traits
                    .iter()
                    .any(|(t, _)| crate::compiler::is_method_sub_form_mark(t)) =>
                {
                    let amp = format!("&{name}");
                    let prior = self.env.get(&amp).cloned();
                    Some((amp, prior))
                }
                _ => None,
            })
            .collect();
        let result = self.register_role_body_subs_in_package(role_name, deferred_body_ops, hoisted);
        for (name, prior) in method_forms {
            crate::runtime::registration_class_compose_body::restore_env_entry(
                &mut self.env,
                &name,
                prior,
            );
        }
        self.restore_role_body_static_aggregates(shadowed);
        self.set_current_package(saved_package);
        // The role's methods find these in the role's package
        // (`method_body_package`).
        let names: Vec<String> = deferred_body_ops
            .iter()
            .filter_map(|op| match &op.raw {
                Stmt::SubDecl { name, .. } => Some(crate::qualified::qualified_text(role_name, name.as_str()).to_string()),
                _ => None,
            })
            .collect();
        if !names.is_empty() {
            let mut registry = self.types.registry_mut();
            let subs = registry.class_subs.entry(role_name.to_string()).or_default();
            for name in names {
                subs.insert(name, Value::TRUE);
            }
        }
        result
    }

    // Cost: O(b) plus each sub's registration, b = deferred body statements.
    fn register_role_body_subs_in_package(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
        hoisted: bool,
    ) -> Result<(), RuntimeError> {
        for op in deferred_body_ops {
            // An exported sub-level `proto` (`proto sub to-file(|) is
            // export(:to-file) {*}` in PDF::Filespec) declares the routine its
            // multis join, so it registers with them — once per role
            // (`role_registered_sub_protos`).
            if !matches!(
                &op.raw,
                Stmt::SubDecl { .. }
                    | Stmt::ProtoDecl {
                        is_method: false,
                        is_export: true,
                        ..
                    }
            ) {
                continue;
            }
            if let Stmt::ProtoDecl { name, .. } = &op.raw
                && self
                    .types.registry()
                    .role_registered_sub_protos
                    .contains(&(role_name.to_string(), name.resolve()))
            {
                continue;
            }
            if hoisted
                && let Stmt::SubDecl { custom_traits, .. } = &op.raw
                && custom_traits
                    .iter()
                    .any(|(trait_name, _)| is_user_routine_trait(trait_name))
            {
                continue;
            }
            self.run_role_body_stmt(&op.raw)?;
            if let Stmt::ProtoDecl { name, .. } = &op.raw {
                self.types.registry_mut()
                    .role_registered_sub_protos
                    .insert((role_name.to_string(), name.resolve()));
            }
        }
        Ok(())
    }

    /// Run the `BEGIN`s written directly in the role body `role_name`, once,
    /// as the role is declared: in the role's package, with `$?ROLE` naming
    /// it, as rakudo runs them while it parses the body. Composition skips
    /// them, and a later registration of the same declaration `role_id` (a
    /// role declared in a routine) does not run them again (#21001). A `BEGIN` the parse ran, or the prologue lifted, is no
    /// longer in the body.
    // Cost: O(b) plus each BEGIN's run, b = deferred body statements.
    pub(crate) fn run_role_body_begins(
        &mut self,
        role_name: &str,
        role_id: u64,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) -> Result<(), RuntimeError> {
        let begins = deferred_body_ops
            .iter()
            .filter(|op| op.kind == crate::opcode::DeferredBodyOpKind::Begin)
            .filter_map(|op| op.chunk.as_ref());
        let mut begins = begins.peekable();
        if begins.peek().is_none()
            || !self.types.registry_mut().role_body_begins_run.insert(role_id)
        {
            return Ok(());
        }
        let saved_package = self.current_package().to_string();
        self.set_current_package(role_name.to_string());
        let result = self.with_role_body_role_var(role_name, |interp| {
            for chunk in begins {
                interp.run_compiled_block_raw(&chunk.code, &chunk.fns)?;
            }
            Ok(())
        });
        self.set_current_package(saved_package);
        result
    }
}

/// Whether `trait_name` is a user routine trait: one a `trait_mod:<is>`
/// candidate applies, as opposed to the internal markers and the traits the
/// registrar reads as metadata (the set `preregister_inline_package_subs`
/// registers early).
// Cost: O(1).
fn is_user_routine_trait(trait_name: &str) -> bool {
    !trait_name.starts_with("__")
        && trait_name != "default"
        && !trait_name.starts_with("DEPRECATED")
        && trait_name != "hidden-from-USAGE"
}
