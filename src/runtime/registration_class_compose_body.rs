//! Named phases of `register_class_decl` (ADR-0019 D0): execution of a
//! parameterized role's deferred body during composition, propagation of the
//! composed role's declared parents, and role punning. Pure mechanical
//! extraction from `registration_class_decl.rs` — no behavior change.

use super::registration_class::{
    parse_role_type_args, resolve_role_pseudo_types_in_method, substitute_type_params_in_method,
    type_value_name,
};
use super::registration_class_compose::{RoleCompositionCx, RoleCompositionOutcome};
use super::registration_class_decl::{BUILTIN_INHERITABLE_TYPES, BUILTIN_PARENT_TYPES};
use super::registration_role_arguments::{RoleArguments, role_arguments};
use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

impl Interpreter {
    /// Persist the lexicals a just-run role body added to `env` as
    /// `package_lexicals[owner]`, so a method that closes over one still
    /// resolves it once the composing frame's env is gone.
    ///
    /// `declared` names what the body itself declared (each
    /// `DeferredBodyOp::declared_vars`, plus the role's bound type params).
    /// Only a declared name is a body lexical -- even when a same-named
    /// binding already leaked into the outer env; anything else in the env
    /// belongs to the scope that composed the role.
    ///
    /// Both role-composition routes need this. A `class C does R` runs the
    /// body through `compose_role_body`; punning the role instead
    /// (`R.method`, `my %h is R`) runs it through
    /// `ensure_role_punned_to_class`, which used to leave the lexicals in
    /// the composing frame's env only — so every method of a punned role
    /// lost its own body scope, reporting `Undeclared name: KV` for a body
    /// `my class` and reading a body `my $x` back as `Nil`.
    pub(crate) fn persist_role_body_lexicals(&mut self, owner: &str, declared: &HashSet<String>) {
        self.persist_role_body_lexicals_except(owner, declared, &HashSet::new());
    }

    /// [`Self::persist_role_body_lexicals`], recording the names in `bound`
    /// (a parametric role's type parameters, bound per composition rather
    /// than declared by the body) as plain values instead of shared cells.
    pub(crate) fn persist_role_body_lexicals_except(
        &mut self,
        owner: &str,
        declared: &HashSet<String>,
        bound: &HashSet<String>,
    ) {
        let mut new_lexicals: Vec<(String, Value)> = self
            .env
            .iter()
            .filter_map(|(k, v)| {
                let bare = k.resolve();
                // Only what the body declared is its lexical. A name the env
                // gained otherwise is the composing scope's: a role composed
                // from a routine's trait handler runs where the caller's
                // lexicals are visible, and recording them as body statics
                // injected the caller's `$c` into a later method call's
                // caller frame (upstream NativeCall's `-> |c` body, #11203).
                // A sigil-less `my constant H` is declared as `H` but lives in
                // the env under its term key (`\H`).
                // An enum key lives under its own key too.
                if declared.contains(bare.as_str()) && crate::runtime::enum_bare_names::is_enum_bare_key(&bare) {
                    return Some((bare, v.clone()));
                }
                let declared_name = bare
                    .strip_prefix(crate::term_names::TERM_PREFIX)
                    .or_else(|| bare.strip_prefix(crate::term_names::LEXICAL_TYPE_PREFIX))
                    .unwrap_or(bare.as_str());
                if !declared.contains(declared_name) {
                    return None;
                }
                if crate::qualified::is_qualified_str(&bare)
                    || bare.starts_with("__")
                    || bare.starts_with('?')
                    || bare.starts_with('!')
                    || bare == "self"
                    || bare == "_"
                {
                    return None;
                }
                Some((bare, v.clone()))
            })
            .collect();
        if new_lexicals.is_empty() {
            return;
        }
        super::registration_class_body_exit::share_aliased_term_cells(&mut new_lexicals, |key| {
            self.env.get_sym(key).cloned()
        });
        self.lexicals.class_body_static_names.write(|t| {
    let marks = t.entry(owner.to_string()).or_default();
    for (bare, _) in &new_lexicals {
        marks.insert(bare.clone());
    }
});
        let marks = self.lexicals.readonly_vars.borrow().clone();
        let read_only = |bare: &str| marks.get(&crate::symbol::Symbol::intern(bare)).copied();
        self.lexicals.package_lexicals_write(|table| {
            let store = table.entry(owner.to_string()).or_default();
            for (bare, v) in new_lexicals {
                let v = if bound.contains(&bare) {
                    v
                } else {
                    super::registration_class_body_exit::share_body_static_scalar(&bare, v, read_only(&bare))
                };
                store.insert(bare, v);
            }
        });
    }

    /// Apply a role through the ClassHOW add_role MOP operation.
    ///
    /// Dynamically-created classes (the metamodel pattern used by
    /// ASN::META) are already registered as empty class shells. Reuse the
    /// same role composition machinery as a class-header does declaration,
    /// then publish the updated class metadata and MRO.
    /// `pre_args` are the bracket arguments of a role APPLICATION value
    /// (`Numish[* * 10]`) already evaluated: the type name alone
    /// (`Numish[WhateverCode]`) cannot carry non-type argument values, so they
    /// travel to the candidate resolution (#17007).
    // Cost: O(m), m = the members of the role and class composed.
    pub(crate) fn add_role_to_class_with_args(
        &mut self,
        class_name: &str,
        role_name: &str,
        pre_args: Option<&[Value]>,
    ) -> Result<(), RuntimeError> {
        let role_name = self.resolve_declared_type_name(role_name);
        let base_role_name = role_name
            .split_once('[')
            .map(|(base, _)| base)
            .unwrap_or(role_name.as_str());
        if !self.types.registry().roles.contains_key(base_role_name)
            && crate::runtime::types::is_builtin_role_name(base_role_name)
        {
            let mut class_def = self
                .types.registry()
                .classes
                .get(class_name)
                .cloned()
                .ok_or_else(|| RuntimeError::new(format!("Unknown class: {class_name}")))?;
            if !class_def.parents.iter().any(|parent| parent == &role_name) {
                class_def.parents.push(role_name.clone());
                class_def.mro = [].into();
            }
            self.types
                .record_builtin_role(class_name, &mut class_def, &role_name);
            self.types.registry_mut()
                .classes
                .insert(class_name.to_string(), class_def);
            return Ok(());
        }
        let resolved = self
            .resolve_role_candidate_with_args(&role_name, pre_args)?
            .ok_or_else(|| self.types.refused_role_error(&role_name, class_name))?;
        let old_composed = self
            .types.registry()
            .class_composed_roles
            .get(class_name)
            .cloned()
            .unwrap_or_default();
        let old_direct = self
            .types.registry()
            .class_direct_composed_roles
            .get(class_name)
            .cloned()
            .unwrap_or_default();
        let mut class_def = self
            .types.registry()
            .classes
            .get(class_name)
            .cloned()
            .ok_or_else(|| RuntimeError::new(format!("Unknown class: {class_name}")))?;
        let outcome = {
            let mut cx = RoleCompositionCx {
                name: class_name,
                class_lang_rev: "c",
                class_def: &mut class_def,
                out: RoleCompositionOutcome::default(),
                is_hoisted_shell: crate::runtime::HoistedShell::No,
                pending_attrs: &[],
                class_body_names: &Default::default(),
                defer_role_bodies: false,
                class_body_ran: false,
            };
            self.compose_role_into_class(&mut cx, &role_name, base_role_name, false, resolved)?;
            cx.out
        };
        let mut outcome = outcome;
        let role_param_bindings = std::mem::take(&mut outcome.class_role_param_bindings);
        self.types.registry_mut()
            .class_role_param_bindings
            .entry(class_name.to_string())
            .or_default()
            .extend(role_param_bindings);
        outcome.composed_roles_list.splice(0..0, old_composed);
        outcome.direct_composed_roles.splice(0..0, old_direct);
        self.types.record_class_composed_roles(
            class_name,
            &mut class_def,
            &outcome.composed_roles_list,
            &outcome.direct_composed_roles,
        );
        self.types.registry_mut()
            .classes
            .insert(class_name.to_string(), class_def);
        let mro = self.types.class_mro(class_name);
        if let Some(class_def) = self.types.registry_mut().classes.get_mut(class_name) {
            class_def.mro = mro;
        }
        // The role's public attributes are the class's now: their accessors answer
        // before a built-in method of the same name (`has $.sort` over `Any.sort`).
        self.types.registry_mut()
            .sync_accessor_entries(Symbol::intern(class_name));
        self.caches.native_ctor_plan_cache.clear();
        self.caches.native_ctor_plan_builtin.clear();
        Ok(())
    }

    /// Rename a class declared inside a parametric role body to its
    /// per-composition parameterized name. `old_name` is the registry key it was
    /// registered under while running the role's deferred body (`G::A` for a
    /// class nested in `my package G`, `R::A` for a direct role-body class);
    /// `role_name` is the composing role (`R`); `suffix` is the bracketed concrete
    /// type args (`[Int]`). Returns the new registry key, or `None` when no rename
    /// is needed.
    fn rename_generic_composed_class(
        &mut self,
        old_name: &str,
        role_name: &str,
        suffix: &str,
    ) -> Option<String> {
        // Prefix the class with the role unless it is already role-qualified, so
        // a `my package G` nested class (`G::A`) becomes `R::G::A` while a direct
        // role-body class (`R::A`) keeps its single role prefix.
        let role_prefix = format!("{role_name}::");
        let base = if old_name.starts_with(&role_prefix) || old_name == role_name {
            old_name.to_string()
        } else {
            format!("{role_prefix}{old_name}")
        };
        let new_name = format!("{base}{suffix}");
        if new_name == old_name {
            return None;
        }
        // Move the class definition to the new key with a cleared MRO cache so it
        // recomputes with the new name as its head.
        let mut def = self.types.registry_mut().classes.remove(old_name)?;
        def.mro = std::sync::Arc::from(Vec::<Symbol>::new());
        self.types.registry_mut().classes.insert(new_name.clone(), def);
        // ADR-0019 F4c-5: `rename_method_owner` replaces the old "sync old
        // (clears via the pure-clear path), sync new (re-derives from
        // `def.methods`)" idiom for the user-method column; the accessor
        // column has no owner-rename mutator (design: it stays keyed off
        // `ClassDef::attributes`, which the `classes.insert` above already
        // moved to `new_name`), so it still goes through the same
        // `sync_accessor_entries` calls the old `sync_user_method_entries`
        // pair made internally.
        let old_owner = Symbol::intern(old_name);
        let new_owner = Symbol::intern(&new_name);
        self.types.registry_mut()
            .rename_method_owner(old_owner, new_owner);
        self.types.registry_mut().sync_accessor_entries(old_owner);
        self.types.registry_mut().sync_accessor_entries(new_owner);
        if self.types.user_declared_classes.remove(old_name) {
            self.types.user_declared_classes.insert(&new_name);
        }
        // Register the new type object so `R::G::A[Int]` resolves; the caller
        // aliases the bare `G::A` reference to the same value.
        self.env
            .insert(new_name.clone(), Value::package(Symbol::intern(&new_name)));
        // Prime the MRO for the new name.
        self.types.class_mro(&new_name);
        self.renew_sibling_compositions(&base, new_owner);
        Some(new_name)
    }

    /// Let the classes a composition just renamed (`renamed`, old and new
    /// names) that inherit from each other name their parents anew: `R::D` is a
    /// `R::C` no longer, `R::D[Int]` is a `R::C[Int]`.
    // Cost: O(c * p * c + c * m), c = renamed classes, p = parents of one, m =
    // recomputing an MRO.
    fn repoint_renamed_parents(&mut self, renamed: &[(String, String)]) {
        if renamed.len() < 2 {
            return;
        }
        let mut registry = self.types.registry_mut();
        for (_, name) in renamed {
            let Some(def) = registry.classes.get(name) else {
                continue;
            };
            let parents: Vec<String> = def
                .parents
                .iter()
                .map(|parent| match renamed.iter().find(|(old, _)| old == parent) {
                    Some((_, new)) => new.clone(),
                    None => parent.clone(),
                })
                .collect();
            if parents != def.parents
                && let Some(def) = registry.classes.get_mut(name)
            {
                def.parents = parents;
            }
        }
        // A class further down inherits from the parent's parent as well.
        for (_, name) in renamed {
            if let Some(def) = registry.classes.get_mut(name) {
                def.mro = [].into();
            }
        }
        drop(registry);
        for (_, name) in renamed {
            self.types.class_mro(name);
        }
    }

    /// Execute deferred body statements from parameterized roles
    /// with concrete type parameter bindings. These statements
    /// (e.g., `my T $v .= new;`) may create closure variables that
    /// are referenced by composed methods, so we must keep their
    /// effects on the env (only clean up the type capture markers).
    /// Put `key` back to `saved` (or remove it when it was unset).
    /// What the composing scope binds under the names of a role body's
    /// sigilless `my constant`s (the name and its term key), to put back once
    /// the body's own bindings are persisted: the constant is the role body's
    /// lexical, not the composing scope's (#17833). A sigiled one stays, as a
    /// body `my @x` does (the body's subs still reach it through the env).
    // Cost: O(s), s = body statements.
    pub(crate) fn save_role_body_constant_bindings(
        &self,
        ops: &[crate::opcode::DeferredBodyOp],
    ) -> Vec<(String, Option<Value>)> {
        let mut saved = Vec::new();
        for op in ops {
            if let Stmt::VarDecl {
                name,
                constant: Some(_),
                is_our: false,
                ..
            } = &op.raw
                && !name.starts_with(['$', '@', '%', '&'])
            {
                for key in [
                    name.clone(),
                    format!("{}{}", crate::term_names::TERM_PREFIX, name),
                ] {
                    let value = self.env.get(&key).cloned();
                    saved.push((key, value));
                }
            }
        }
        saved
    }

    /// Put back what [`Self::save_role_body_constant_bindings`] saved.
    // Cost: O(c), c = saved entries.
    pub(crate) fn restore_role_body_constant_bindings(
        &mut self,
        saved: Vec<(String, Option<Value>)>,
    ) {
        for (key, value) in saved {
            restore_env_entry(&mut self.env, &key, value);
        }
    }


    /// Runs a role's deferred body for the class `cx` is composing. Rakudo
    /// composes at the END of the class, so the body's `::?CLASS.^attributes`
    /// already lists the class's own `has` declarations; mutsu composes
    /// header roles before the class body registers them. Publish the pending
    /// declarations for the duration of the body so introspection agrees.
    ///
    /// Cost: O(a + m), a = pending attributes, m = the role's methods, plus the body.
    /// Run a parameterized role's custom attribute traits (`has T $.x is
    /// mooish(:lazy)`) on the composing class's attribute, with the role's type
    /// parameters bound as they are for its body: Rakudo specializes the role
    /// per consumer, so the trait runs once per composition.
    ///
    /// Cost: O(p + t), p = the role's recorded attribute traits, t = traits applied.
    fn apply_param_role_attribute_traits(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        base_role_name: &str,
        role: &RoleDef,
        role_param_values: &ValueMap,
    ) -> Result<(), RuntimeError> {
        if role_param_values.is_empty() || self.types.registry().param_role_attribute_traits.is_empty() {
            return Ok(());
        }
        let traits: Vec<(String, crate::opcode::CompiledAttrDecl)> = self
            .types.registry()
            .param_role_attribute_traits
            .iter()
            .filter(|((id, _), _)| *id == role.role_id)
            .map(|((_, attr), decl)| (attr.clone(), decl.clone()))
            .collect();
        if traits.is_empty() {
            return Ok(());
        }
        let type_capture_names: HashSet<String> = self
            .types.registry()
            .role_candidates
            .get(base_role_name)
            .into_iter()
            .flat_map(|candidates| candidates.iter())
            .find(|candidate| candidate.role_def.role_id == role.role_id)
            .map(|candidate| {
                candidate
                    .type_param_defs
                    .iter()
                    .filter_map(|pd| pd.captured_type_name().map(str::to_string))
                    .collect()
            })
            .unwrap_or_default();
        for (param_name, param_value) in role_param_values {
            if type_capture_names.contains(param_name) {
                self.bind_type_capture(param_name, param_value);
            }
        }
        let saved_package = self.current_package();
        self.set_current_package(cx.name.to_string());
        let mut result = Ok(());
        for (attr, mut decl) in traits {
            // `has T $.x` is the argument's type for this consumer.
            if let Some(tc) = decl.type_constraint.as_deref()
                && type_capture_names.contains(tc)
                && let Some(bound) = role_param_values.get(tc)
                && let ValueView::Package(name) = bound.view()
            {
                let boxed = crate::runtime::box_native::boxed_type_name(name.as_str());
                decl.type_constraint = Some(boxed.unwrap_or(name.as_str()).to_string());
            }
            let mut composes = Vec::new();
            if let Err(err) = self.apply_attribute_traits(&decl, &attr, cx.name, &mut composes) {
                result = Err(err);
                break;
            }
            // The class body has already queued and fired its attributes'
            // `compose` hooks (`queue_role_attribute_composes`) before this
            // deferred role body made the attribute's meta-object, so fire
            // its hook here: AttrX::Mooish's `compose` installs the clearer
            // and predicate methods (#22144).
            if cx.class_body_ran
                && let Err(err) = self.run_attr_composes(composes)
            {
                result = Err(err);
                break;
            }
        }
        self.set_current_package(saved_package);
        for param_name in role_param_values.keys() {
            if type_capture_names.contains(param_name) {
                self.env.remove(&crate::runtime::types::type_capture_marker_key(param_name));
            }
        }
        result
    }

    pub(super) fn run_composed_role_deferred_body(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        base_role_name: &str,
        role: &RoleDef,
        role_param_values: &ValueMap,
        role_arg_values: &[Value],
    ) -> Result<(), RuntimeError> {
        self.apply_param_role_attribute_traits(cx, base_role_name, role, role_param_values)?;
        if role.deferred_body.is_empty() {
            return Ok(());
        }
        // Initializers run before the pending composed method rows are
        // published. Their declaration metadata must already be bound to the
        // composing owner, without changing method-table publication timing.
        {
            let owner = Symbol::intern(cx.name);
            let mut registry = self.types.registry_mut();
            for methods in role.methods.values() {
                for method in methods {
                    registry.note_method_value_prototype(owner, method);
                }
            }
        }
        let mut peeked: Vec<(String, char)> = Vec::new();
        let mut unpublished = false;
        let mut saved_attrs: Option<Vec<ClassAttributeDef>> = None;
        if !cx.pending_attrs.is_empty() {
            let mut added = Vec::new();
            for (_, decl) in cx.pending_attrs {
                if decl.is_my || decl.is_our || decl.is_alias {
                    continue;
                }
                peeked.push((decl.name.clone(), decl.sigil));
                added.push(ClassAttributeDef {
                    name: decl.name.clone(),
                    is_public: decl.is_public,
                    default: decl.default.clone(),
                    captured_env: None,
                    captured_unit: None,
                    role_param_bindings: None,
                    declaring_package: Some(Symbol::intern(cx.name)),
                    is_rw: !decl.is_readonly && decl.is_rw,
                    is_required: self.attr_required_trait(decl)?,
                    sigil: decl.sigil,
                    type_constraint: decl.type_constraint.clone(),
                    where_constraint: decl.where_constraint.clone(),
                    declared_shape: decl.declared_shape.clone(),
                    source_line: decl.decl_line,
                    source_file: None,
                    default_is_seed: decl.default_is_seed,
                    default_is_trait: decl.default_is_trait,
                });
            }
            // Only the class's own declarations: Rakudo has not yet composed
            // the role's attributes into the class when its body runs.
            // `is built(...)` is read from the class by `Attribute.is_built`, so
            // the body's `$?CLASS.^attributes.grep(*.is_built)` needs it too.
            let built: Vec<(String, crate::ast::BuiltTrait)> = cx
                .pending_attrs
                .iter()
                .filter(|(_, d)| !(d.is_my || d.is_our || d.is_alias))
                .filter_map(|(_, d)| d.is_built.map(|b| (d.name.clone(), b)))
                .collect();
            let mut registry = self.types.registry_mut();
            if let Some(class) = registry.classes.get_mut(cx.name) {
                saved_attrs = Some(std::mem::replace(&mut class.attributes, added));
                class.attribute_built.extend(built);
            } else {
                // Header roles compose before the class shell is published.
                let mut shell = cx.class_def.clone();
                shell.parents.retain(|p| !registry.roles.contains_key(p.split('[').next().unwrap_or(p)));
                shell.attributes = added.into();
                shell.attribute_built.extend(built);
                registry.classes.insert(cx.name.to_string(), shell.into());
                unpublished = true;
            }
        } else if !self.types.registry().classes.contains_key(cx.name) {
            // No `has` declarations to show, but the body still sees the class
            // with its parents (`::?CLASS.^mro`, `.^find_method`), as Rakudo
            // specializes a role after the class's `is Parent` traits apply.
            let mut shell = cx.class_def.clone();
            let mut registry = self.types.registry_mut();
            shell.parents.retain(|p| !registry.roles.contains_key(p.split('[').next().unwrap_or(p)));
            registry.classes.insert(cx.name.to_string(), shell.into());
            unpublished = true;
        }
        // Custom attribute traits (`is hidden-from-ValueType`) have already run
        // by the time Rakudo composes; run them on the published stand-ins so
        // the body sees their effect. The real class body runs them again, so
        // the stand-in meta-objects are dropped afterwards.
        // Only a body that names the class (`::?CLASS`) can observe them: for
        // any other body the pass would only run user trait code twice, the
        // first time with arguments naming class-body declarations not
        // reached yet (#21473).
        let mut trait_keys: Vec<(String, String)> = Vec::new();
        let mut trait_err = None;
        if !cx.class_body_ran
            && !peeked.is_empty()
            && super::role_body_class_scan::role_body_names_class(
                role.deferred_body.iter().map(|op| &op.raw),
            )
        {
            let saved_package = self.current_package();
            self.set_current_package(cx.name.to_string());
            for (_, decl) in cx.pending_attrs {
                if decl.unknown_traits.is_empty()
                    || !peeked.contains(&(decl.name.clone(), decl.sigil))
                {
                    continue;
                }
                let key = (cx.name.to_string(), decl.name.clone());
                let had = self
                    .types.registry()
                    .class_attribute_trait_objects
                    .contains_key(&key);
                let mut composes = Vec::new();
                if let Err(err) = self.apply_attribute_traits(decl, &decl.name, cx.name, &mut composes)
                {
                    // A trait argument naming a declaration that the class
                    // body has not reached yet (`is xml-serialise(&from)`
                    // with `sub from` declared in the body) evaluates to Nil
                    // here (so a typed handler declines it and the trait
                    // reads as unknown) or is an undeclared routine. The
                    // real class body run re-applies the trait with the
                    // argument bound and reports a genuine error there; this
                    // stand-in pass only skips it.
                    if err.message.starts_with("Can't use unknown trait")
                        || err.message.starts_with("Undeclared routine")
                    {
                        continue;
                    }
                    trait_err = Some(err);
                    break;
                }
                if !had {
                    trait_keys.push(key);
                }
            }
            self.set_current_package(saved_package);
        }
        // Names from the role's declaring scope that the composer's scope
        // lacks are visible to the body only while it runs.
        let mut borrowed: Vec<Symbol> = Vec::new();
        if let Some(captured) = role.captured_env.as_ref() {
            for (k, v) in captured.iter() {
                if !self.env.contains_key_sym(*k) {
                    self.env.insert_sym(*k, v.clone());
                    borrowed.push(*k);
                }
            }
        }
        let saved_types = self.save_role_type_bindings(base_role_name, &role.deferred_body);
        let readonly_scope = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        let around = self.enter_role_body_names(&role.deferred_body);
        let result = match trait_err {
            Some(err) => Err(err),
            None => self.run_composed_role_deferred_body_inner(
                cx,
                base_role_name,
                role,
                role_param_values,
                role_arg_values,
            ),
        };
        self.module.role_body_names = around;
        drop(readonly_scope);
        self.restore_role_type_bindings(saved_types);
        for k in &borrowed {
            self.env.remove_sym(*k);
        }
        for key in &trait_keys {
            self.types.registry_mut().class_attribute_trait_objects.remove(key);
        }
        if unpublished {
            self.types.registry_mut().classes.remove(cx.name);
        } else if let Some(attrs) = saved_attrs
            && let Some(class) = self.types.registry_mut().classes.get_mut(cx.name)
        {
            class.attributes = attrs.into();
        }
        result
    }

    fn run_composed_role_deferred_body_inner(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        base_role_name: &str,
        role: &RoleDef,
        role_param_values: &ValueMap,
        role_arg_values: &[Value],
    ) -> Result<(), RuntimeError> {
        if role.deferred_body.is_empty() {
            return Ok(());
        }
        // Bind `::T` parameters as type captures, but keep ordinary value
        // parameters (for example `Str:D :$prefix` and `Bool :$lc`) as their
        // actual values. `bind_type_capture` intentionally turns a value into
        // its type object; applying it to every role parameter makes `$prefix`
        // become `Str` and `$lc` become `Bool` inside role-local subs.
        let type_capture_names: HashSet<String> = self
            .types.registry()
            .role_candidates
            .get(base_role_name)
            .into_iter()
            .flat_map(|candidates| candidates.iter())
            .find(|candidate| candidate.role_def.role_id == role.role_id)
            .map(|candidate| {
                candidate
                    .type_param_defs
                    .iter()
                    .filter_map(|pd| pd.captured_type_name().map(str::to_string))
                    .collect()
            })
            .unwrap_or_default();
        // A value parameter that shadows a binding the composing scope already
        // holds (`role U[\units]` composed from a routine with its own
        // `$units`) is put back once the body has run: composition can happen
        // inside a routine's frame, whose return merge would otherwise write
        // the role's argument over the caller's same-named variable. The
        // composed methods do not need the live binding — they read the
        // parameter through `class_role_param_bindings` and the persisted
        // body statics below.
        let mut shadowed_params: Vec<(String, Value)> = Vec::new();
        let mut fresh_params: Vec<String> = Vec::new();
        for (param_name, param_value) in role_param_values {
            if type_capture_names.contains(param_name) {
                // A type capture is the body's binding too: put back what the
                // composing scope held under `::T`'s name once the body ran,
                // or a later `role T` of that scope reads the capture (#19980).
                match self.env.get(param_name) {
                    Some(prior) => shadowed_params.push((param_name.clone(), prior.clone())),
                    None => fresh_params.push(param_name.clone()),
                }
                self.bind_type_capture(param_name, param_value);
            } else {
                if let Some(prior) = self.env.get(param_name) {
                    shadowed_params.push((param_name.clone(), prior.clone()));
                } else {
                    fresh_params.push(param_name.clone());
                }
                self.env.insert(param_name.clone(), param_value.clone());
            }
        }
        // Lexical subs in a role method resolve in the package captured when
        // the role method was declared, not in the package of the class that
        // happens to compose the role later.  Deferred role-body execution
        // normally uses the ambient composer package; recover the method's
        // lexical package for `sub`/`proto` declarations so a bare call from
        // the composed method can find the helper.
        //
        // A role lists its methods in the order of its body, and a method the runtime synthesizes (a `handles`
        // delegate) carries GLOBAL as its lexical package. Take the first
        // method BY NAME that was declared in some package, and GLOBAL only
        // when every method is: otherwise the body's `sub` declarations ran
        // under GLOBAL on some runs, where the role's own imports (upstream
        // NativeCall's trait candidates) are not in scope.
        let role_lexical_package = (!role_arg_values.is_empty())
            .then(|| {
                let global = crate::symbol::wk::global_package();
                let mut methods: Vec<(&String, &MethodDef)> = role
                    .methods
                    .iter()
                    .flat_map(|(name, defs)| defs.iter().map(move |def| (name, def)))
                    .collect();
                methods.sort_by(|a, b| a.0.cmp(b.0));
                methods
                    .iter()
                    .map(|(_, def)| def.lexical_package)
                    .find(|package| *package != global)
                    .or_else(|| methods.first().map(|(_, def)| def.lexical_package))
                    .map(|package| package.resolve())
            })
            .flatten();
        // A class declared inside a *parametric* role body becomes
        // parametric over the role's type args: `class A is Array[T]`
        // in `role R[::T]` composed with `Int` is `R::A[Int]` (or
        // `R::G::A[Int]` when nested in `my package G`). Snapshot the
        // registry so the freshly-declared nested class(es) can be
        // renamed to their per-composition parameterized names below.
        // A role with value parameters alone keeps one class for all of them, as
        // Rakudo does.
        let class_suffix: Option<String> = if role_arg_values.is_empty()
            || !role_param_values
                .keys()
                .any(|name| type_capture_names.contains(name))
        {
            None
        } else {
            Some(format!(
                "[{}]",
                role_arg_values
                    .iter()
                    .map(type_value_name)
                    .collect::<Vec<_>>()
                    .join(",")
            ))
        };
        // A copy of the class table (reference-count bumps), diffed below
        // with `keys_added_since` only when its key set moved: a body that
        // declares no class (NativeCall's `Native[$r, $lib]`, once per
        // `is native` routine) must not cost a walk of every class (#18003).
        let classes_before = class_suffix
            .is_some()
            .then(|| self.types.registry().classes.clone());
        // Run a nested TYPE declaration (`my class CR2`) in the role
        // body with the ROLE as the current package so it is named
        // `R2::CR2`, not the composing class. Only type declarations get
        // the role package — a lexical `sub`/`my $x` keeps the outer
        // package so a bare reference from a role method still resolves.
        let saved_body_pkg = self.current_package().to_string();
        // The body belongs to the ROLE's compunit, not to whoever is composing
        // it, so re-establish `?FILE` for the duration -- otherwise a nested
        // `my class` in the body registers its methods as declared in the
        // composing file. See `RoleDef::decl_file`.
        let saved_file = self.enter_source_file(role.decl_file.as_deref());
        // The body's lexical effects are kept on purpose (a composed
        // method may close over `my $sol = nativesizeof(T)`), but the
        // *topic* is not one of them: the body has its own (#25252).
        let body_topic = self.begin_role_body_topic();
        // `$?CLASS` in a role body is the class being composed: Rakudo runs
        // the body once per consuming class, so `my @attrs =
        // $?CLASS.^attributes` computes each class's own list (SBOM). The
        // class body sets `?CLASS` only after its roles are composed, so
        // without this the body saw the PREVIOUSLY registered class.
        // `$?ROLE` is the role whose body this is (#19926).
        let fixtures_mark =
            self.begin_role_body_scope(Symbol::intern(cx.name), Symbol::intern(base_role_name));
        // The `my` variables the body declares: a statement naming one reaches
        // the declared variable, not a package variable of the role.
        let body_lexicals: std::collections::HashSet<String> = role
            .deferred_body
            .iter()
            .flat_map(|op| op.declared_vars.iter().map(|name| name.resolve().to_string()))
            .collect();
        // What the composing scope bound under each of those names before the
        // body ran: the body's own bindings are persisted as the composing
        // class's statics below and then leave the env, as a class body's do.
        let saved_body_bindings: Vec<(String, Option<Value>)> = body_lexicals
            .iter()
            .map(|name| (name.clone(), self.env.get(name).cloned()))
            .collect();
        let saved_type_lanes = self.save_type_lanes(body_lexicals.iter());
        // The keys of the body's `my enum`s, under the keys the env holds them.
        let body_enum_keys: HashSet<String> = role
            .deferred_body
            .iter()
            .flat_map(|op| crate::opcode::deferred_body_op_enum_keys(&op.raw))
            .map(crate::runtime::enum_bare_names::enum_bare_key)
            .collect();
        let saved_enum_keys: Vec<(String, Option<Value>)> = body_enum_keys
            .iter()
            .map(|key| (key.clone(), self.env.get(key).cloned()))
            .collect();
        // A key of another body's enum is no second declaration in this one.
        self.types.push_enum_scope();
        let saved_constant_bindings = if role_arg_values.is_empty() {
            self.save_role_body_constant_bindings(&role.deferred_body)
        } else {
            Vec::new()
        };
        for op in role.deferred_body.iter() {
            // A body `BEGIN` ran once, when the role was declared
            // (`run_role_body_begins`, #21001).
            if op.kind == crate::opcode::DeferredBodyOpKind::Begin {
                continue;
            }
            // A lexical `my constant` is initialised once per role, not once
            // per composing class (#16255): a later composition of a
            // non-parametric role reuses the binding the first one persisted.
            // (`my @x = $?CLASS.^attributes` stays per composition.)
            let constant_key = match &op.raw {
                Stmt::VarDecl {
                    name,
                    constant: Some(_),
                    is_our: false,
                    ..
                } if role_arg_values.is_empty() => Some((base_role_name.to_string(), name.clone())),
                _ => None,
            };
            if let Some((role, name)) = &constant_key
                && self.reuse_role_evaluated_constant(role, name)
            {
                continue;
            }
            // A sub-level `proto` declares one routine per role: registered
            // by the first composition (or, exported, at declaration), never
            // again.
            let sub_proto_key = match &op.raw {
                Stmt::ProtoDecl {
                    name,
                    is_method: false,
                    ..
                } => Some((base_role_name.to_string(), name.resolve())),
                _ => None,
            };
            if let Some(key) = &sub_proto_key
                && self.types.registry().role_registered_sub_protos.contains(key)
            {
                continue;
            }
            // A role's `proto method` dispatches the composing class's
            // candidates: install it on the class, unless the class declared
            // its own proto for the name.
            if let Stmt::ProtoDecl {
                name,
                is_method: true,
                ..
            } = &op.raw
            {
                if self
                    .types.registry()
                    .method_entry_proto(cx.name, name.as_str())
                    .is_none()
                {
                    self.register_proto_method_decl(cx.name, base_role_name, &op.raw, None)?;
                }
                continue;
            }
            let is_type_decl = op.kind == crate::opcode::DeferredBodyOpKind::TypeDecl;
            // A `token`/`rule`/`regex` in a role body is composed into
            // the consuming grammar, exactly like a method: it must
            // register under the COMPOSING class's package, not the
            // role's and not the enclosing one. Registering it under
            // the outer package makes every grammar share one global
            // `<item>`, so two roles declaring the same token name
            // silently alias (`grammar GA does A` seeing B's `item`).
            let is_regex_decl = op.kind == crate::opcode::DeferredBodyOpKind::TokenRule;
            // The class's own `token` of the same name wins over the role's,
            // as its own method does. The role body now runs after the class
            // body (#21526), so registering the role's token here would
            // replace the class's (EBNF::Grammar's `Relaxed` grammar
            // overriding its role's `assign-symbol`, #22156).
            if is_regex_decl
                && cx.class_body_ran
                && let Stmt::TokenDecl {
                    name,
                    multi: false,
                    is_my: false,
                    ..
                }
                | Stmt::RuleDecl {
                    name,
                    multi: false,
                    is_my: false,
                    ..
                } = &op.raw
                && self
                    .types.routines()
                    .token_defs
                    .contains_key(&crate::runtime::dispatch_key::qualified_intern(
                        cx.name,
                        name.as_str(),
                    ))
            {
                continue;
            }
            // A `proto token name {*}` is likewise keyed under the composing
            // grammar (its `:sym<>` candidates were registered there).
            let is_proto_token_decl = matches!(op.raw, Stmt::ProtoToken { .. });
            // A `use`/`need` statement imports into "the current package"
            // (`import_module`'s `target_pkg`), which must be the ROLE's
            // own package -- not whoever is composing it -- or the import
            // silently lands under the composer's package instead and the
            // role's own methods can never find it via `bare_name_packages`.
            let is_use_decl = op.kind == crate::opcode::DeferredBodyOpKind::Plain
                && matches!(op.raw, Stmt::Use { .. } | Stmt::Need { .. });
            let is_lexical_sub_decl = op.kind == crate::opcode::DeferredBodyOpKind::Plain
                && matches!(op.raw, Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. });
            // A plain role's body statements run in the role's own package:
            // its `sub`s are registered there at declaration
            // (`register_role_body_exported_subs`), and a body statement
            // that calls one (`my constant H = det()`) finds it there. A
            // second copy of such a sub under the composer's package was
            // what a trait applied the second time (#13645). An `is export`
            // sub is no exception: composed into a class of another
            // compunit it would otherwise be re-declared in the composer's
            // package, where the role's private helpers (`SL::FS::ser`)
            // are out of reach of its body (Shareable via Storable::Lite).
            let runs_in_role_package = role_lexical_package.is_none()
                && op.kind == crate::opcode::DeferredBodyOpKind::Plain;
            let lexical_sub_name = match &op.raw {
                Stmt::SubDecl {
                    name,
                    multi: false,
                    is_export: false,
                    ..
                } if is_lexical_sub_decl => Some(name.resolve()),
                _ => None,
            };
            if is_type_decl || is_use_decl {
                self.set_current_package(base_role_name.to_string());
                // `set_current_package` alone does not reach the import: the
                // importer package a module load keys its type aliases by comes
                // from `unit_module_loading_stack`, which still names the
                // compunit whose body is composing this role. Say so explicitly
                // (#8842) -- otherwise everything the role body imports is
                // recorded against the COMPOSING class, and the role's own
                // attribute defaults, which resolve in the role's package, see
                // an empty alias table.
                if is_use_decl {
                    self.module.import_target_package = Some(base_role_name.to_string());
                }
            } else if is_regex_decl || is_proto_token_decl {
                self.set_current_package(cx.name.to_string());
            } else if is_lexical_sub_decl && let Some(package) = role_lexical_package.as_deref() {
                self.set_current_package(package.to_string());
            } else if runs_in_role_package {
                self.set_current_package(base_role_name.to_string());
            }
            let run_one = |this: &mut Self| -> Result<(), RuntimeError> {
                // The body's `:=` sources are the declaration site's
                // variables, not the composer's (#11087).
                let bind_cells = this.enter_role_body_bind_cells(base_role_name);
                this.show_role_body_topic(&body_topic);
                let result = match &op.chunk {
                    Some(chunk) => this.run_compiled_block_raw(&chunk.code, &chunk.fns),
                    // `TokenRule`: register directly from the raw statement plus
                    // its precomputed `source_line` instead of recompiling it
                    // through `run_block_raw` (a fresh `Compiler::new()` there has
                    // no line history, so the recompile would silently lose
                    // `Code.line`/`Code.file` -- see `register_token_decl_from_stmt`).
                    None if is_regex_decl => this.register_token_decl_from_stmt(
                        &op.raw,
                        op.source_line,
                        &op.qq_thunk_chunks,
                    ),
                    None => this.register_role_body_proto_token(&op.raw).unwrap_or_else(|| {
                        this.run_block_raw_with_body_lexicals(
                            std::slice::from_ref(&op.raw),
                            &body_lexicals,
                        )
                    }),
                };
                this.leave_role_body_bind_cells(bind_cells);
                result
            };
            // A `use`/`need`'s installed functions must survive an enclosing
            // bare block's routine-registry restore (#8646) — see
            // `run_role_deferred_use_stmt`.
            let import_mark = self.module.deferred_body_import_mark();
            // A method declared in a nested block of the role body files its
            // capture under the role, not the composing class's package.
            self.lexicals
                .nested_capture_owners
                .push(Symbol::intern(base_role_name));
            // The methods of a class the body declares read the role's
            // parameters. Rakudo has one such class for every composition; it
            // closes over the last one (#25839).
            let outer_role_arguments = (is_type_decl && !role_param_values.is_empty()).then(|| {
                let own = role_arguments(role_param_values.iter());
                self.lexicals.role_body_arguments.replace(own)
            });
            // The composition turns what escapes the role body into
            // X::Role::Instantiation: no `CATCH` outside runs for the raw
            // exception at its throw site (ADR-19969).
            let r = self.with_catch_marker(|this| {
                if is_use_decl {
                    this.run_role_deferred_use_stmt(&role.deferred_body, run_one)
                } else {
                    run_one(this)
                }
            });
            self.lexicals.nested_capture_owners.pop();
            if let Some(outer) = outer_role_arguments {
                self.lexicals.role_body_arguments = outer;
            }
            if is_type_decl
                || is_regex_decl
                || is_proto_token_decl
                || is_use_decl
                || is_lexical_sub_decl
                || runs_in_role_package
            {
                self.set_current_package(saved_body_pkg.clone());
            }
            if is_use_decl {
                self.module.import_target_package = None;
                // The role's compunit finished loading long before this body
                // ran, so nothing will ever fold these names into the role's own
                // package scope. Do it here (#8842).
                self.module.record_deferred_body_imports(base_role_name, import_mark);
            }
            if r.is_ok()
                && let Some(key) = sub_proto_key
            {
                self.types.registry_mut().role_registered_sub_protos.insert(key);
            }
            if r.is_ok() {
                self.share_role_body_static_aggregate(base_role_name, &op.raw);
            }
            if r.is_ok()
                && let Some((role, name)) = constant_key
            {
                self.record_role_evaluated_constant(&role, &name);
            }
            if r.is_ok()
                && let (Some(package), Some(name)) =
                    (role_lexical_package.as_deref(), lexical_sub_name.as_deref())
            {
                self.seclude_role_lexical_routine(package, name, role.decl_file.as_deref());
            }
            // A role body statement that dies rejects this
            // parameterisation (`role R[::T] { die unless T.REPR eq
            // 'CStruct' }`). Restore the topic the composition
            // borrowed before unwinding, and report it as Rakudo
            // does: X::Role::Instantiation wrapping the original.
            if let Err(err) = r {
                self.types.pop_enum_scope();
                self.end_scoped_fixtures(fixtures_mark);
                self.restore_role_body_statics(base_role_name, &role.deferred_body);
                self.end_role_body_topic(body_topic);
                if err.control.is_none() {
                    self.set_current_package(saved_body_pkg.clone());
                    self.leave_source_file(saved_file);
                    return Err(RuntimeError::role_instantiation(base_role_name, err));
                }
                self.leave_source_file(saved_file);
                return Err(err);
            }
        }
        self.types.pop_enum_scope();
        self.end_role_body_topic(body_topic);
        self.end_scoped_fixtures(fixtures_mark);
        self.leave_source_file(saved_file);
        self.restore_role_body_statics(base_role_name, &role.deferred_body);
        self.apply_nested_method_captures(base_role_name, cx.name);
        // Persist the role body's lexicals as class-body statics of
        // the composing class. Leaving them only in the live env
        // works for the frame that ran the composition, but a later
        // method call from another frame (a require-in-method load
        // whose frame is gone) reads them as Nil — DBIish's
        // `LinearArray[MYSQL_BIND].new` computed its stride from a
        // Nil `$sol` on the second construction and calloc'd a
        // 0-byte bind array. Same recognition rules as the
        // class-body statics pass at the end of this function: a
        // name the body explicitly declared counts even when a
        // same-named lexical already leaked into the outer env.
        {
            let mut declared: HashSet<String> = role
                .deferred_body
                .iter()
                .flat_map(|op| op.declared_vars.iter())
                .map(|s| s.resolve().to_string())
                .collect();
            let bound: HashSet<String> =
                role_param_values.keys().map(|k| k.to_string()).collect();
            declared.extend(bound.iter().cloned());
            declared.extend(body_enum_keys.iter().cloned());
            let home = self.role_body_lexicals_home(
                cx.name,
                base_role_name,
                cx.class_body_names,
                &body_lexicals.union(&body_enum_keys).cloned().collect(),
            );
            self.persist_role_body_lexicals_except(home.as_str(), &declared, &bound);
            self.leave_role_body_static_types(home.as_str(), saved_type_lanes);
            // A `my subset` of the body is the same type in every composition
            // of a role without parameters: it is kept under the role, where
            // the default of an attribute of that type looks for it.
            if role_arg_values.is_empty() {
                let subsets: HashSet<String> = role
                    .deferred_body
                    .iter()
                    .filter_map(|op| match &op.raw {
                        Stmt::SubsetDecl { name, is_my: true, .. } => Some(name.resolve().to_string()),
                        _ => None,
                    })
                    .collect();
                if !subsets.is_empty() {
                    self.persist_role_body_lexicals(base_role_name, &subsets);
                }
            }
            // A parametric composition re-declares the subs only when it has
            // parameters for them to close over; otherwise the declaration
            // under the role's lexical package serves. A type capture (`::T`)
            // counts for the untraited subs: one typed with `T` is checked
            // against this composition's `T`, not against whichever
            // composition declared the role package's copy last (#22604). A
            // traited sub (`is native`) keeps the role's one routine there.
            let has_value_params = role_param_values
                .keys()
                .any(|name| !type_capture_names.contains(name));
            let params: Vec<(String, Value)> = role_param_values
                .iter()
                .map(|(name, value)| (name.clone(), value.clone()))
                .collect();
            if role_lexical_package.is_none() || !params.is_empty() {
                self.register_role_body_subs_per_composer(
                    cx.name,
                    cx.class_body_names,
                    (base_role_name, role),
                    (home, &declared),
                    &params,
                    role_lexical_package.is_none() || has_value_params,
                )?;
            }
            // The body is these names' whole scope: their authoritative copy is
            // the composing class's static store, which method dispatch binds.
            // Left in the env, a role-body `my $n` outlived the composition
            // and answered a later, unrelated `$n` -- another class body's
            // static, read from the env ahead of that class's own cell, became
            // a per-thread copy on a worker (ADR-16595 slice 5).
            // An `@`/`%` too: the body's subs are declared again per composer,
            // closed over this class's own aggregate (#17854).
            for (name, saved) in saved_body_bindings {
                if !bound.contains(&name) {
                    restore_env_entry(&mut self.env, &name, saved);
                }
            }
            // The keys another body declares too are not this body's outside it.
            if home.as_str() != cx.name {
                for (key, saved) in saved_enum_keys {
                    restore_env_entry(&mut self.env, &key, saved);
                }
            }
            self.restore_role_body_constant_bindings(saved_constant_bindings);
        }
        // Rename each newly-declared nested class to its
        // per-composition parameterized name and record an alias so a
        // bare reference (`G::A`) from a composed method still resolves
        // to this instantiation's class.
        if let (Some(suffix), Some(classes_before)) = (&class_suffix, &classes_before) {
            let new_classes: Vec<String> = {
                let registry = self.types.registry();
                if registry.classes.key_generation() == classes_before.key_generation() {
                    Vec::new()
                } else {
                    registry
                        .classes
                        .keys_added_since(classes_before)
                        .cloned()
                        .collect()
                }
            };
            let mut renamed: Vec<(String, String)> = Vec::new();
            for old_name in new_classes {
                if let Some(new_name) =
                    self.rename_generic_composed_class(&old_name, base_role_name, suffix)
                {
                    // Repoint any attribute typed `is G::A` at the
                    // parameterized class so its element type is
                    // enforced at construction (`is_type_array_subclass_element`
                    // resolves it via the registry, not a runtime env
                    // alias that `.new` would have already reset).
                    let attrs_to_fix: Vec<(String, String)> = self
                        .types.registry()
                        .class_attribute_is_types
                        .iter()
                        .filter(|((c, _), t)| c == cx.name && *t == &old_name)
                        .map(|((c, a), _)| (c.clone(), a.clone()))
                        .collect();
                    for key in attrs_to_fix {
                        self.types.registry_mut()
                            .class_attribute_is_types
                            .insert(key, new_name.clone());
                    }
                    cx.out
                        .class_role_param_bindings
                        .insert(old_name.clone(), Value::package(Symbol::intern(&new_name)));
                    renamed.push((old_name, new_name));
                }
            }
            self.repoint_renamed_parents(&renamed);
        }
        // Remove type capture markers; the captures themselves are put back
        // with the value parameters below.
        for param_name in role_param_values.keys() {
            self.env.remove(&crate::runtime::types::type_capture_marker_key(param_name));
        }
        for (param_name, prior) in shadowed_params {
            self.env.insert(param_name, prior);
        }
        // A value parameter the composing scope did not hold must not outlive
        // the body: left behind, the next composition of the same role
        // restores it as its "prior", and a closure that escapes a method
        // (`method m { -> $y { $param ~ $y } }`) reads that first
        // specialization's value instead of its own class's.
        for param_name in fresh_params {
            self.env.remove(&param_name);
        }
        Ok(())
    }

    /// Propagate the composed role's declared parents (`role R is C1 does R2`)
    /// into the class: parent roles' methods and attributes transit into the
    /// class, parent classes become inheritance parents. `ancestors` are the
    /// arguments of the roles it composes, its own parameters filled in.
    pub(super) fn propagate_composed_role_parent_specs(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        base_role_name: &str,
        role: &RoleDef,
        role_param_values: &ValueMap,
        ancestors: &[(String, RoleArguments)],
    ) {
        // ADR-0019 F4c-3: hoisted out of `if let Some(x) = self.registry()
        // ....cloned() { .. }` -- see the matching comment further down in
        // this function for why (temporary-lifetime-extension keeps the
        // `RegistryReadGuard` alive for the whole body, which now contains a
        // `self.registry_mut()` call).
        let maybe_parent_specs = self.types.registry().role_parents.get(base_role_name).cloned();
        let param_value = |arg: &str| {
            role_param_values.get(arg.strip_prefix('$').unwrap_or(arg))
        };
        if let Some(parent_specs) = maybe_parent_specs {
            for parent_spec in parent_specs {
                let resolved_parent = if let Some(v) = role_param_values.get(&parent_spec) {
                    type_value_name(v)
                } else if let Some((pbase, _)) = parent_spec.split_once('[') {
                    let p_args_str = &parent_spec[pbase.len() + 1..parent_spec.len() - 1];
                    let p_args = parse_role_type_args(p_args_str)
                        .into_iter()
                        .map(|arg| {
                            param_value(&arg)
                                .map(|v| match v.view() {
                                    ValueView::Package(name) => name.resolve(),
                                    // Quoted, as the header spells it: a bare
                                    // word would name a type.
                                    ValueView::Str(text) if arg.starts_with('$') => {
                                        format!("\"{}\"", text.as_str())
                                    }
                                    _ => v
                                        .to_string_value()
                                        .trim_start_matches('(')
                                        .trim_end_matches(')')
                                        .to_string(),
                                })
                                .unwrap_or(arg)
                        })
                        .collect::<Vec<_>>();
                    format!("{pbase}[{}]", p_args.join(","))
                } else {
                    parent_spec.clone()
                };
                let parent_base = resolved_parent
                    .split_once('[')
                    .map(|(b, _)| b)
                    .unwrap_or(resolved_parent.as_str());
                // ADR-0019 F4c-3: bind the clone in its own `let` rather
                // than `if let Some(x) = self.registry()....cloned() { ...
                // }` -- the latter's temporary-lifetime-extension rule keeps
                // the `RegistryReadGuard` alive for the WHOLE if-let body
                // (not just the condition), which panics the moment that
                // body calls `self.registry_mut()` (read -> write reentrant
                // lock upgrade; see `lock_reentry.rs`). This is the exact
                // hazard the F4c design note's R8 warns about.
                let maybe_parent_role = self.types.registry().roles.get(parent_base).cloned();
                if let Some(parent_role) = maybe_parent_role {
                    self.types.note_inherited_role_values(cx.name, &resolved_parent, ancestors);
                    let first_composition = !cx.out.composed_roles_list.contains(&resolved_parent);
                    if first_composition {
                        cx.out.composed_roles_list.push(resolved_parent.clone());
                        // rakudo specializes a role's done roles onto the same
                        // class, so a `specialize` mixed into their HOW runs
                        // too (AttrX::Mooish through `role T does G`, #21793).
                        self.types.queue_role_how_specialize(cx.name, parent_base, parent_role.role_id);
                    }
                    let parent_type_subs: Vec<(String, String)> = if let Some(parent_tps) =
                        self.types.registry().role_type_params.get(parent_base)
                    {
                        if let Some(bracket_start) = resolved_parent.find('[') {
                            let args_str =
                                &resolved_parent[bracket_start + 1..resolved_parent.len() - 1];
                            let args = parse_role_type_args(args_str);
                            parent_tps
                                .iter()
                                .zip(args.iter())
                                .map(|(p, a)| (p.clone(), a.clone()))
                                .collect()
                        } else {
                            Vec::new()
                        }
                    } else {
                        Vec::new()
                    };
                    for attr in &parent_role.attributes {
                        if !cx
                            .class_def
                            .attributes
                            .iter()
                            .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                        {
                            cx.class_def.attributes.push(attr.clone());
                        }
                    }
                    for (mname, overloads) in parent_role.methods.iter() {
                        // Skip methods declared with `my` scope -- role-private
                        let non_my_overloads: Vec<&MethodDef> =
                            overloads.iter().filter(|md| !md.is_my).collect();
                        if non_my_overloads.is_empty() {
                            continue;
                        }
                        // If the composing role (base_role_name, e.g. R2) defines
                        // this method itself, it has already resolved the same-named
                        // method it inherits from its parent role (parent_base, e.g.
                        // R1). Do not re-propagate the parent's copy into the consumer
                        // as an independent candidate -- doing so would create a spurious
                        // X::Role::Composition::Conflict. The parent role's method is
                        // still reachable via a qualified call (self.R1::method).
                        let resolved_by_composing_role =
                            role.methods.get(mname).is_some_and(|defs| {
                                defs.iter().any(|d| {
                                    d.role_origin.is_none() && !d.is_my
                                        // Composed with the role's own methods.
                                        || d.role_origin.as_deref() == Some(parent_base)
                                })
                            });
                        if resolved_by_composing_role {
                            continue;
                        }
                        let composed: Vec<MethodDef> = if parent_type_subs.is_empty() {
                            non_my_overloads
                                .into_iter()
                                .map(|md| {
                                    let mut method = md.clone();
                                    if method.original_role.is_none() {
                                        method.original_role = method.role_origin.clone();
                                    }
                                    let source_role = method
                                        .original_role
                                        .as_deref()
                                        .or(method.role_origin.as_deref())
                                        .unwrap_or(parent_base)
                                        .to_string();
                                    resolve_role_pseudo_types_in_method(
                                        &mut method,
                                        cx.name,
                                        &source_role,
                                    );
                                    method.role_origin = Some(parent_base.to_string());
                                    method
                                })
                                .collect()
                        } else {
                            non_my_overloads
                                .into_iter()
                                .map(|md| {
                                    let mut method =
                                        substitute_type_params_in_method(md, &parent_type_subs);
                                    if method.original_role.is_none() {
                                        method.original_role = method.role_origin.clone();
                                    }
                                    let source_role = method
                                        .original_role
                                        .as_deref()
                                        .or(method.role_origin.as_deref())
                                        .unwrap_or(parent_base)
                                        .to_string();
                                    resolve_role_pseudo_types_in_method(
                                        &mut method,
                                        cx.name,
                                        &source_role,
                                    );
                                    method.role_origin = Some(parent_base.to_string());
                                    method
                                })
                                .collect()
                        };
                        let owner = Symbol::intern(cx.name);
                        let method_sym = Symbol::intern(mname);
                        let mut registry = self.types.registry_mut();
                        for def in composed {
                            registry.push_user_method(owner, method_sym, def);
                        }
                    }
                    // The parent role has parents of its own (`role P[::H] is H`
                    // composed as `P[Metamodel::ClassHOW]`): they are the
                    // class's too, with P's type parameters bound to the
                    // arguments this composition gave them (#15377).
                    if first_composition && !parent_type_subs.is_empty() {
                        let mut nested_values = ValueMap::default();
                        for (param, arg) in &parent_type_subs {
                            nested_values.insert(
                                param.clone(),
                                Value::package(Symbol::intern(arg)),
                            );
                            // The parent's own parameter is bound for the class
                            // too, so its `BUILD`/methods see `T` as the argument
                            // this role forwarded (`role Q[::U] does R[U]` composed
                            // as `Q[Array]` binds R's `T` to `Array`, #15588).
                            // Only a type-named argument: a literal (`R["g"]`) is a
                            // value the role registration already bound.
                            if arg
                                .chars()
                                .next()
                                .is_some_and(|c| c.is_alphabetic() || c == '_')
                                && !arg.contains(['"', '\''])
                            {
                                cx.out
                                    .class_role_param_bindings
                                    .insert(param.clone(), Value::package(Symbol::intern(arg)));
                            }
                        }
                        self.propagate_composed_role_parent_specs(
                            cx,
                            parent_base,
                            &parent_role,
                            &nested_values,
                            ancestors,
                        );
                    }
                } else if ((self.types.registry().classes.contains_key(parent_base)
                    || BUILTIN_PARENT_TYPES.contains(&parent_base)
                    || BUILTIN_INHERITABLE_TYPES.contains(&parent_base))
                    && !self.types.is_role_type_name(parent_base)
                    // A role's `CORE::`-spelled parent: the core type its own
                    // name shadows (`role Exception is Exception`, #11072).
                    || parent_base.strip_prefix("CORE::").is_some_and(|core| {
                        crate::builtin_types::catalog::builtin_type_info(core).is_some()
                    }))
                    && !cx.class_def.parents.iter().any(|p| p == &resolved_parent)
                {
                    cx.class_def.parents.push(resolved_parent.clone());
                }
            }
        }
    }

}

pub(super) fn restore_env_entry(env: &mut crate::env::Env, key: &str, saved: Option<Value>) {
    match saved {
        Some(value) => {
            env.insert(key.to_string(), value);
        }
        None => {
            env.remove(key);
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Handle role punning: `is Role` creates a punned class from the role.
    pub(super) fn install_role_puns(
        &mut self,
        punned_roles: &[String],
        hidden_punned_role_bases: &HashSet<String>,
    ) {
        for punned_role in punned_roles {
            let base_role = punned_role
                .split_once('[')
                .map(|(b, _)| b)
                .unwrap_or(punned_role.as_str());
            // Create a punned class entry if one doesn't already exist
            if !self.registry().classes.contains_key(punned_role.as_str())
                && !self.registry().classes.contains_key(base_role)
            {
                // Collect class parents and composed roles recursively from role hierarchy
                let mut punned_class_parents = Vec::new();
                let mut punned_composed_roles = Vec::new();
                let mut role_stack = vec![base_role.to_string()];
                let mut seen_roles = HashSet::new();
                while let Some(role_name) = role_stack.pop() {
                    if !seen_roles.insert(role_name.clone()) {
                        continue;
                    }
                    if let Some(rparents) = self.registry().role_parents.get(&role_name).cloned() {
                        for rp in rparents {
                            let rp_base = rp.split_once('[').map(|(b, _)| b).unwrap_or(rp.as_str());
                            if self.is_role_type_name(rp_base) {
                                // It's a role - add as composed role and recurse
                                if !punned_composed_roles.contains(&rp) {
                                    punned_composed_roles.push(rp.clone());
                                }
                                role_stack.push(rp_base.to_string());
                            } else if (self.registry().classes.contains_key(rp_base)
                                || BUILTIN_PARENT_TYPES.contains(&rp_base)
                                || BUILTIN_INHERITABLE_TYPES.contains(&rp_base))
                                && !self.is_role_type_name(rp_base)
                                && !punned_class_parents.contains(&rp)
                            {
                                // It's a class - add as parent
                                punned_class_parents.push(rp);
                            }
                        }
                    }
                }
                let punned_class = ClassDef {
                    parents: punned_class_parents,
                    attributes: Default::default(),
                    attribute_types: HashMap::new(),
                    attribute_smileys: HashMap::new(),
                    attribute_built: HashMap::new(),
                    embedded_attributes: HashSet::new(),
                    native_methods: HashSet::new(),
                    mro: [].into(),
                    wildcard_handles: Vec::new(),
                    class_level_attrs: ValueMap::default(),
                };
                self.registry_mut()
                    .classes
                    .insert(base_role.to_string(), punned_class.into());
                self.registry_mut()
                    .role_pun_stand_ins
                    .insert(base_role.to_string());
                if !punned_composed_roles.is_empty() {
                    self.registry_mut()
                        .class_composed_roles
                        .insert(base_role.to_string(), punned_composed_roles);
                }
                // Propagate hidden status from role to punned class
                // Read the flag under the guard, drop it, then write (read->write on
                // the same lock would deadlock).
                let base_role_is_hidden = self
                    .registry()
                    .roles
                    .get(base_role)
                    .is_some_and(|role_def| role_def.is_hidden);
                if base_role_is_hidden {
                    self.registry_mut()
                        .hidden_classes
                        .insert(base_role.to_string());
                }
                if hidden_punned_role_bases.contains(base_role) {
                    self.registry_mut()
                        .hidden_classes
                        .insert(base_role.to_string());
                }
                // Recompute MRO for the punned class
                let mro = self.class_mro(base_role);
                if let Some(cd) = self.registry_mut().classes.get_mut(base_role) {
                    cd.mro = mro;
                }
            }
            if hidden_punned_role_bases.contains(base_role) {
                self.registry_mut()
                    .hidden_classes
                    .insert(base_role.to_string());
            }
        }
    }
}
