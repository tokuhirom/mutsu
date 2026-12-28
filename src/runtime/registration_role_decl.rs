//! Named passes of `register_role_decl` (ADR-0019 D0): the body validation
//! pre-pass, registration-state reset, the body pre-scan, the body walk
//! driver, and the candidate finalization. Pure mechanical extraction from
//! `registration_role.rs` — no behavior change.

use super::registration_class::AttrValidationCtx;
use super::*;
use crate::ast::ParamDef;

/// Shared state of the role-declaration walk, passed by `&mut` to the
/// per-statement arms instead of threading the individual locals
/// (ADR-0019 D0).
pub(super) struct RoleDeclCx<'a> {
    /// The revision the role was declared under.
    pub(super) language_version: &'a str,
    pub(super) name: &'a str,
    pub(super) type_params: &'a [String],
    /// The registration hoisted to the head of the unit, before the
    /// statements an attribute trait's argument may read have run.
    pub(super) is_hoisted_shell: bool,
    pub(super) role_is_rw: bool,
    pub(super) role_def: RoleDef,
    /// Attribute names declared in this role body (pre-scan pass).
    pub(super) role_own_attrs: HashSet<String>,
    /// Names of modules `use`d / `need`ed inside the body (pre-scan pass).
    pub(super) body_used_modules: HashSet<String>,
    /// Types declared inside the role body itself (pre-scan pass).
    pub(super) body_declared_types: HashSet<String>,
    /// Precompiled typed descriptor for each attribute this role declares
    /// (ADR-0019 D2b remainder), keyed by attribute name; see
    /// `role_body_has_decl`.
    pub(super) attr_decls: &'a [(Symbol, crate::opcode::CompiledAttrDecl)],
    /// Precompiled runtime-resolved-name chunk for each top-level `method`/
    /// `submethod` declaration in the body (ADR-0019 D3-1), read by position
    /// via `method_name_chunk_idx`; see `role_body_method_decl`.
    pub(super) method_name_chunks: &'a [Option<crate::opcode::CompiledDeclExpr>],
    /// Precompiled typed mirror of each top-level `method`/`submethod`
    /// declaration in the body (ADR-0019 D3-7), read by position via
    /// `method_name_chunk_idx`; see `role_body_method_decl`.
    pub(super) method_decls: &'a [crate::opcode::CompiledMethodDecl],
    /// Cursor into `method_name_chunks`/`method_decls`, advanced by one on
    /// every method statement `role_body_method_decl` processes.
    pub(super) method_name_chunk_idx: usize,
    /// Typed `does`/`hides`/`is hidden` ops for this role's own body
    /// (ADR-0019 D7-3), read by position via `parent_op_idx`; see
    /// `role_body_does_decl`.
    pub(super) parent_ops: &'a [crate::opcode::RoleParentOp],
    /// Cursor into `parent_ops`, advanced by one on every `DoesDecl`
    /// statement `role_body_does_decl` processes.
    pub(super) parent_op_idx: usize,
    /// The ambient program-wide compiled-function pool (ADR-0019 D3-8c); see
    /// `role_body_method_decl`.
    pub(super) compiled_fns: &'a crate::opcode::CompiledFns,
}

impl RoleDeclCx<'_> {
    pub(super) fn attr_ctx(&self) -> AttrValidationCtx<'_> {
        AttrValidationCtx {
            attrs: &self.role_own_attrs,
            pkg_name: self.name,
            pkg_kind: "role",
        }
    }
}

impl Interpreter {
    /// Validate the role's own type-parameter list: a bare-type parameter
    /// (`role R[SomeType]`) must name a resolvable type, or a value.
    ///
    /// A bare name that is not a type but a value -- an enum key
    /// (`role Event[ASSIGN]`, #20468), or a term bound to one: an enum key the
    /// block imported (`use Types; role R[ASSET]`), which the running `use`
    /// binds as the block's own term (ADR-8751), or a `constant` -- selects a
    /// value-dispatched candidate. It is resolved here, in the declaring
    /// scope, as rakudo resolves it at compile time, and the parameter becomes
    /// a literal-value one: the scope that instantiates the role (`Amt[ASSET]`
    /// in another module) need not see the name at all (#20626).
    // Cost: O(p), p = the role's type parameters; no copy when none is a value.
    pub(super) fn resolve_role_type_params<'p>(
        &mut self,
        type_param_defs: &'p [ParamDef],
    ) -> Result<std::borrow::Cow<'p, [ParamDef]>, RuntimeError> {
        let mut resolved = std::borrow::Cow::Borrowed(type_param_defs);
        for (i, param_def) in type_param_defs.iter().enumerate() {
            let Some(type_name) = param_def.type_constraint.as_deref() else {
                continue;
            };
            if !param_def.is_type_only()
                || crate::qualified::is_type_capture(type_name)
                || self.is_resolvable_type(type_name)
            {
                continue;
            }
            let boolean = match type_name {
                "True" => Some(Value::TRUE),
                "False" => Some(Value::FALSE),
                _ => None,
            };
            let value = boolean.or_else(|| self.enum_bare_value(type_name)).or_else(|| {
                self.names_value_constant(type_name)
                    .then(|| self.type_name_binding(type_name))
                    .flatten()
            });
            if let Some(value) = value {
                let pd = &mut resolved.to_mut()[i];
                pd.make_literal(crate::ast::Literal::from(value));
                continue;
            }
            {
                let mut attrs = ValueMap::default();
                attrs.insert("type".to_string(), Value::str(type_name.to_string()));
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!(
                        "Invalid type '{}' used in role parameter list",
                        type_name
                    )),
                );
                return Err(RuntimeError::typed("X::Parameter::InvalidType", attrs));
            }
        }
        Ok(resolved)
    }


    /// Walk the role body, dispatching each op through the per-statement
    /// arms. Declared attributes, used modules, and body-declared types are
    /// precomputed by the compiler (ADR-0019 D2a) and already populate `cx`
    /// by the time this runs.
    ///
    /// `body_plan` (ADR-0019 D7-4/D9) is the sole driver of this walk — it
    /// is already `SyntheticBlock`-flattened (`crate::ast::scope_members`) and classified by
    /// the compiler (`crate::opcode::role_body_plan`), so there is no
    /// runtime-side flatten to redo.
    pub(super) fn walk_role_body(
        &mut self,
        body_plan: &[crate::opcode::RoleBodyOp],
        cx: &mut RoleDeclCx<'_>,
        traits: Option<&crate::opcode::DeclTraits>,
    ) -> Result<(), RuntimeError> {
        // Attribute names, `use`d/`need`ed module names, and body-declared
        // types are precomputed by the compiler at plan lowering (ADR-0019
        // D2a) and already populate `cx.role_own_attrs`/`body_used_modules`/
        // `body_declared_types` — see `register_role_decl`. A `unit role X;
        // use A::B::C; method m(A::B::C:D $p) {...}` imports the type at
        // BEGIN time, but this registration validates method param types
        // before the body's `use` has loaded the module, so a qualified
        // imported type looks unresolvable; the precomputed used-module
        // names let the param check accept a qualified type that a body
        // import supplies (the real resolution happens at the call site
        // regardless). Types declared inside the role body itself (`my
        // enum`, `my subset`, `my class`, ...) are not yet in the registry
        // while the role's method signatures are validated, so the
        // precomputed names are accepted as parameter/attribute constraints;
        // the real registration happens when the role body runs below.
        let mut custom = traits.unwrap_or_default().iter().filter(|(n, _)| !n.starts_with("__"));
        for op in body_plan {
            match op {
                crate::opcode::RoleBodyOp::CustomIs => {
                    if let Some(entry) = custom.next() {
                        self.run_role_is_trait(cx, entry)?;
                    }
                }
                crate::opcode::RoleBodyOp::Attr { name, sigil } => {
                    self.role_body_has_decl(cx, *name, *sigil)?;
                }
                crate::opcode::RoleBodyOp::Parent => {
                    let before = cx.role_def.deferred_custom_traits.len();
                    self.role_body_does_decl(cx)?;
                    if traits.is_some()
                        && let Some(name) = cx.role_def.deferred_custom_traits.get(before)
                        && crate::ast::routine_trait::does_type(name).is_none()
                    {
                        let op = &cx.parent_ops[cx.parent_op_idx - 1];
                        let arg = self.deferred_trait_argument(name, op.args.as_deref())?;
                        self.dispatch_role_is_trait(cx, name, arg)?;
                    }
                }
                crate::opcode::RoleBodyOp::Method => {
                    self.role_body_method_decl(cx)?;
                }
                crate::opcode::RoleBodyOp::Deferred {
                    is_stub_marker,
                    raw,
                } => {
                    if *is_stub_marker {
                        cx.role_def.is_stub_role = true;
                    }
                    if let Stmt::ProtoDecl {
                        is_method: true, ..
                    } = &**raw
                    {
                        self.role_body_deferred_proto_method(cx.name, raw, cx.compiled_fns)?;
                    }
                    // Every other statement (non-method/non-attribute/non-`does`,
                    // including `SetLine` source-line markers) is deferred to
                    // composition time, so role methods can be called from
                    // within the role block body (e.g. `role R { method foo {};
                    // R.foo }`) and, for a parameterized role, so it can be
                    // re-evaluated with concrete type bindings. The compiler's
                    // `deferred_body_ops` (ADR-0019 D8-1/D8-2) already covers
                    // running it at every composition site — nothing to record
                    // here.
                }
            }
        }
        Ok(())
    }

    /// Finalize the registration: capture the closure env when needed, record
    /// the role candidate, publish the `RoleDef`, and merge back a role
    /// group's previous parents.
    pub(super) fn finish_role_registration(
        &mut self,
        name: &str,
        type_params: &[String],
        type_param_defs: &[ParamDef],
        language_version: &str,
        mut role_def: RoleDef,
        prev_parents: Option<Vec<String>>,
    ) {
        // Capture the current environment for anonymous roles so that attribute
        // defaults referencing closure variables can be evaluated later.
        // A parameter default (`role R[Renderer :$r = PrettyTree]`) is
        // evaluated when a class composes the role, in the composer's scope;
        // it names what the role's own scope can see, so it needs the env too.
        let has_expr_default = role_def
            .attributes
            .iter()
            .any(|attr| attr.default.is_some())
            || type_param_defs.iter().any(|pd| pd.default.is_some())
            // A deferred body runs in the composing class's scope, but names
            // what the role's own scope sees (`my role Excluded {}` in the
            // role's module).
            || !role_def.deferred_body.is_empty();
        if has_expr_default {
            // Held as a lookup tier, not a map: a default resolves a name the
            // composing scope lacks through it, with nothing inserted into the
            // live env per construction (#13018).
            let captured_env = self.env.flattened().capture_view();
            let captured_unit = self.current_unit;
            // One shared copy for every attribute: a `ClassAttributeDef` is
            // cloned per consuming class and per construction plan, and a
            // deep copy of the role scope's lexicals rode along each time
            // (#12981). The role's own copy is the same `Arc`.
            let shared_env = captured_env.clone();
            role_def.captured_env = Some(captured_env);
            for attr in &mut role_def.attributes {
                if attr.default.is_some() && attr.captured_env.is_none() {
                    attr.captured_env = Some(shared_env.clone());
                    attr.captured_unit = Some(captured_unit);
                }
            }
        }
        // The role body has finished, so `role_def.methods` now holds both
        // this role's own declarations and everything its `does` parents
        // contributed. That is the point Rakudo's role-to-role applier
        // resolves same-signature multi candidates at, and doing it here
        // makes `roles[name].methods` canonical for every consumer -- the
        // pun, mixin dispatch and class composition alike -- instead of
        // leaving each to spot the duplicate for itself.
        self.prune_role_parent_shadowed_multis(&mut role_def.methods);
        // Capture the parents that were added during this registration
        // (these are the parents specific to this candidate).
        let candidate_parents = self
            .types.registry()
            .role_parents
            .get(name)
            .cloned()
            .unwrap_or_default();
        let candidate = RoleCandidateDef {
            type_params: type_params.to_vec(),
            type_param_defs: type_param_defs.to_vec(),
            role_def: role_def.clone(),
            parents: candidate_parents,
            // The revision the role was *declared* under, snapshotted at parse
            // time (`Stmt::RoleDecl.language_version`) exactly like a class's.
            // Reading the parser global here instead would report whatever
            // revision happens to be active when the declaration executes,
            // which for a role in a `use`d module is the importer's.
            language_version: language_version.to_string(),
        };
        let replaced_first_candidate = {
            let mut registry = self.types.registry_mut();
            let cands = registry
                .role_candidates
                .entry(name.to_string())
                .or_default();
            // Re-registering the same declaration (a hoisted shell followed
            // by the in-place declaration, a module body re-run, a loop) must
            // REPLACE the same-signature candidate, not append a duplicate:
            // `.HOW.candidates` counts these, and two same-signature candidates
            // in one scope are impossible in Raku (roast
            // S14-roles/parameterized-basic.t counts 3, not 6).
            let sig_match = cands.iter().position(|c| {
                c.type_params == candidate.type_params
                    && format!("{:?}", c.type_param_defs)
                        == format!("{:?}", candidate.type_param_defs)
            });
            match sig_match {
                Some(i) => cands[i] = candidate,
                None => cands.push(candidate),
            }
            sig_match == Some(0)
        };
        // `roles[name]` holds the first candidate's definition. Re-registering
        // that same candidate (the in-place declaration after a hoisted
        // shell, a routine re-entered) replaces it too, so the methods it
        // carries close over the re-registration's lexicals, not the
        // shell's (#10470).
        if replaced_first_candidate
            || self
                .types.registry()
                .roles
                .get(name)
                .is_none_or(|existing| existing.is_stub_role || type_params.is_empty())
        {
            // A role-composed `DESTROY` submethod is dispatched straight off
            // `RoleDef::methods` (6.e role-submethod DESTROY), never through
            // the class method table, so it needs its own arming of the
            // "some user DESTROY exists" latch instance death consults.
            if role_def.methods.contains_key("DESTROY") {
                crate::value::note_destroy_method_declared();
            }
            // A role supplying `WRITE`/`READ` to an `IO::Handle` subclass arms
            // the same probe. Composition into a class would pass through
            // `reindex_user_method_name` and arm it there too, so this is
            // belt-and-braces: an over-set only makes the correct probe run,
            // and a missed one would lose a user handle's output.
            if role_def.methods.contains_key("WRITE") || role_def.methods.contains_key("READ") {
                crate::vm::note_io_handle_user_method_declared();
            }
            // A role's methods are called on a `but`-mixed value without ever
            // entering the class method table; a raw invocant parameter among
            // them (`method m(\SELF:)`) must still arm ADR-0067's arrival
            // channel, whose gate reads the flag the table's writers raise.
            for (method_name, defs) in role_def.methods.iter() {
                self.types.registry_mut()
                    .note_raw_invocant_methods(Symbol::intern(method_name), defs);
            }
            self.types.registry_mut().roles.insert(name.to_string(), role_def.into());
            self.types.registry_mut()
                .user_declared_roles
                .insert(name.to_string());
        }
        if !type_params.is_empty() && !self.types.registry().role_type_params.contains_key(name) {
            self.types.registry_mut()
                .role_type_params
                .insert(name.to_string(), type_params.to_vec());
        }
        // When a parametric variant was registered over an existing non-parametric
        // role (forming a role group), merge the previous parents back into
        // role_parents so that role_application_does can find all candidates' parents.
        if let Some(prev) = prev_parents {
            let mut registry = self.types.registry_mut();
            let current = registry.role_parents.entry(name.to_string()).or_default();
            for p in prev {
                if !current.contains(&p) {
                    current.push(p);
                }
            }
        }
    }
}


impl Interpreter {
    /// Run a role body's `use`/`need` statements when the role is declared.
    ///
    /// `use` is a BEGIN-time statement: in `role R { use A::B; also does
    /// A::B; has $.x is entry }` the module is loaded and its exports (the
    /// `A::B` role, the `trait_mod:<is>` handler for `is entry`) are in scope
    /// before the rest of the body is compiled. mutsu defers every
    /// non-declaration statement of a role body to composition, so without
    /// this the `also does` parent walk reported `Unknown role: A::B`, a
    /// nested `my role` doing it failed the same way, and a role that is
    /// never composed itself (PDF::Destination, whose nested `DestDict` is
    /// what consumers compose) never imported its trait handler at all.
    /// The imports land in the role's own package scope exactly as at
    /// composition (`run_composed_role_deferred_body`), whose re-run of the
    /// same `use` then finds the module loaded.
    ///
    /// Cost: O(u + L), u = statements in the role body, L = the used
    /// modules' load cost (paid once per process).
    pub(crate) fn run_role_body_uses_at_declaration(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) -> Result<(), RuntimeError> {
        for op in deferred_body_ops {
            if op.kind != crate::opcode::DeferredBodyOpKind::Plain
                || !matches!(op.raw, Stmt::Use { .. } | Stmt::Need { .. })
            {
                continue;
            }
            let saved_package = self.current_package();
            self.set_current_package(role_name.to_string());
            let saved_target = self
                .module
                .import_target_package
                .replace(role_name.to_string());
            let mark = self.module.deferred_body_import_mark();
            let result = self.run_role_deferred_use_stmt(|this| match &op.chunk {
                Some(chunk) => this.run_compiled_block_raw(&chunk.code, &chunk.fns),
                None => this.run_block_raw(std::slice::from_ref(&op.raw)),
            });
            self.module.import_target_package = saved_target;
            self.set_current_package(saved_package);
            result?;
            self.module.record_deferred_body_imports(role_name, mark);
        }
        Ok(())
    }
}

impl crate::runtime::type_state::TypeState {
    /// Clean up stale registry entries for this role name before
    /// re-registration, returning the previous parents when registering a
    /// parametric variant over an existing non-parametric role (so the role
    /// group can restore them afterwards).
    pub(super) fn reset_role_registration_state(
        &mut self,
        name: &str,
        type_params: &[String],
    ) -> Option<Vec<String>> {
        // Clean up stale punned class entry for this role name. Asked first
        // because the class table is shared copy-on-write: a removal of an
        // absent name would still copy it.
        if self.registry().classes.contains_key(name) {
            self.registry_mut().classes.remove(name);
        }
        // ADR-0019 F4c-8(e): explicit mutator calls, matching
        // `__MUTSU_UNREGISTER_CLASS__`'s own F4c-8(e) fix -- this
        // `classes.remove` called no sync at all, leaving permanently stale
        // `method_entries` rows behind from the withdrawn pun.
        let owner = crate::symbol::Symbol::intern(name);
        self.registry_mut().clear_user_methods_for_owner(owner);
        self.registry_mut().sync_accessor_entries(owner);
        self.registry_mut().hidden_classes.remove(name);
        self.set_implementation_detail(name, false);
        if self.registry().class_composed_roles.contains_key(name) {
            self.registry_mut().class_composed_roles.remove(name);
        }
        // When registering a parametric variant of an existing non-parametric role
        // (forming a role group), save the non-parametric role's parents so we can
        // restore them after the parametric variant adds its own parents.
        let prev_parents = if !type_params.is_empty()
            && self
                .registry()
                .roles
                .get(name)
                .is_some_and(|existing| !existing.is_stub_role)
        {
            self.registry().role_parents.get(name).cloned()
        } else {
            None
        };
        self.registry_mut().role_parents.remove(name);
        self.registry_mut().role_hides.remove(name);
        prev_parents
    }

    /// Move into `role_def` the methods a method trait of the body added to the
    /// role by name (`$*PACKAGE.^add_method`): the role is not registered
    /// while its body is walked, so they were filed under a stub class.
    // Cost: O(1) without such a method; O(a), a = the methods added.
    pub(super) fn adopt_methods_added_in_body(&mut self, name: &str, role_def: &mut RoleDef) {
        if !self.registry().classes.contains_key(name) {
            return;
        }
        let owner = crate::symbol::Symbol::intern(name);
        let added: Vec<(String, Vec<MethodDef>)> = {
            let registry = self.registry();
            registry
                .owner_method_names(name)
                .into_iter()
                .filter_map(|method| {
                    let defs = registry.user_method_overloads(name, method.as_str())?;
                    Some((method.resolve(), defs.to_vec()))
                })
                .collect()
        };
        for (method, defs) in added {
            role_def.methods.insert(method, defs);
        }
        let mut registry = self.registry_mut();
        registry.classes.remove(name);
        registry.clear_user_methods_for_owner(owner);
    }

    /// Record a role attribute's custom traits (`has $.x is entry(...)`) for
    /// `apply_pending_role_attribute_traits` to run at the role's first
    /// composition. Rakudo applies them once to the role's own attribute at
    /// compile time, with the role body's `use` imports already in scope;
    /// mutsu runs that `use` only when the role is composed, so the handler
    /// may not be callable yet at declaration.
    ///
    /// A parameterized role is skipped: a trait argument may name a type
    /// parameter that is only bound per composition.
    ///
    /// Cost: O(t), t = traits on the attribute.
    pub(super) fn record_role_attribute_traits(
        &mut self,
        cx: &RoleDeclCx<'_>,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name: &str,
    ) {
        if decl.unknown_traits.is_empty() {
            return;
        }
        if !cx.type_params.is_empty() {
            // A trait argument may name a type parameter that is only bound
            // per composition: applied by the composition itself.
            self.registry_mut()
                .param_role_attribute_traits
                .insert((cx.role_def.role_id, attr_name.to_string()), decl.clone());
            return;
        }
        let key = (cx.name.to_string(), attr_name.to_string());
        let mut registry = self.registry_mut();
        // A different declaration under the same name (sibling scopes each
        // declaring `my role R`) starts over; the first one's applied
        // meta-object is not this attribute's.
        let fingerprint = format!("{:?}", decl.unknown_traits);
        if registry
            .role_attribute_trait_fingerprints
            .insert(key.clone(), fingerprint.clone())
            .is_some_and(|previous| previous != fingerprint)
        {
            registry.class_attribute_trait_objects.remove(&key);
        }
        // A re-registration (hoisted shell, then the real declaration) of a
        // role whose traits already ran must not run them twice.
        if !registry.class_attribute_trait_objects.contains_key(&key) {
            registry
                .role_attribute_pending_traits
                .insert(key, decl.clone());
        }
    }
}
