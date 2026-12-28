//! The class a plain (non-parametric) role puns to when a method is called on
//! its type object: `role Q { method m {...} }; Q.m` (#17408).
//!
//! Rakudo keeps one pun per role in the role's HOW and dispatches `Q.m` to it.
//! mutsu used to compose a class named after the role itself for each such
//! call and withdraw it again afterwards, because a class of the role's own
//! name left in the registry changes later role composition and construction
//! (see `withdraw_role_pun`). That rebuilt the pun -- cloning every method
//! definition -- and wrote the registry twice per call, which also moved the
//! write generation every generation-keyed cache is dropped by: ~80 us per
//! call against ~2 us for a method on a class.
//!
//! The pun now lives under a storage name of its own, `Q\0pun`. The `\0`
//! suffix is the storage-name mangling `.^name` already strips, the same way a
//! parametric role's default pun is `P\0default[Any]`. The class is composed
//! once through the ordinary class declaration path (`does Q`), so it is the
//! pun rakudo would build: `self.HOW` in its methods is a `ClassHOW`,
//! `self ~~ Q` holds, and the role body runs once.
use super::*;

impl Interpreter {


    /// Call the user hook `hook` of `role_name`'s HOW (looked up by `key`, the
    /// role's own name, or its program-visible name) with the role's type
    /// object followed by `extra`, if the HOW carries one. `None` when no HOW
    /// of the role overrides `hook`.
    // Cost: O(1) plus the hook's own cost.
    pub(crate) fn call_role_how_hook(
        &mut self,
        key: &str,
        role_name: &str,
        hook: &str,
        extra: Vec<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        let visible = role_name.split('\u{0}').next().unwrap_or(role_name);
        // Native type mixins and plain puns arrive with only the group
        // name. A trait installed the hook on the individual declaration.
        let candidate = if key == role_name {
            self.types.registry().roles.get(role_name).map(|role| {
                super::types::role_candidate_type_name(role_name, role.role_id)
            })
        } else {
            None
        };
        let how = [candidate.as_deref().unwrap_or(key), role_name, visible]
            .into_iter()
            .filter_map(|k| self.types.registry().class_how_values.get(k).cloned())
            .find(|how| self.mixin_has_hook(how, hook));
        let Some(how) = how else {
            return Ok(None);
        };
        let mut args = Vec::with_capacity(extra.len() + 1);
        args.push(Value::package(Symbol::intern(role_name)));
        args.extend(extra);
        // The `specialize` hook's call, shared (it was the one site of this
        // call before `make_pun` joined it): a user method on a HOW mixin,
        // which the runtime reaches through the by-name dispatcher.
        self.call_method_with_values(how, hook, args).map(Some)
    }

    /// The pun class of the plain role `role_name`, composed on the first call
    /// and found by name afterwards. `None` when `role_name` is not a role, is
    /// a stub, or is a role group without a zero-parameter candidate (those
    /// pun through their parameterization instead). A group that has one puns
    /// that candidate, persistently, like a lone plain role (#18160).
    // Cost: O(n) while the pun exists, n = bytes of the role name (the name
    // and one registry probe); the first call composes the role into a class,
    // O(m), m = the role's and its parents' members.
    pub(crate) fn ensure_plain_role_pun_class(
        &mut self,
        role_name: &str,
    ) -> Result<Option<String>, RuntimeError> {
        if let Some(pun) = self.user_make_pun(role_name)? {
            return Ok(Some(pun));
        }
        let role_id = self
            .types.registry()
            .roles
            .get(role_name)
            .map_or(0, |role| role.role_id);
        let pun_name = plain_role_pun_name(role_name, role_id);
        if self.types.registry().classes.contains_key(&pun_name)
            && !super::pun_compose::composed_elsewhere(&pun_name)
        {
            return Ok(Some(pun_name));
        }
        // One thread at a time composes a pun (`pun_compose.rs`, #18858).
        let mut compose = super::pun_compose::PunComposeGuard::acquire()?;
        if self.types.registry().classes.contains_key(&pun_name) {
            return Ok(Some(pun_name));
        }
        compose.mark(&pun_name);
        let (language_version, repr) = {
            let registry = self.types.registry();
            match registry.roles.get(role_name) {
                Some(role) if !role.is_stub_role => {}
                _ => return Ok(None),
            }
            // A role group puns its zero-parameter candidate, which is the one a
            // bare `R` selects (`role R[\a] {...}; role R {...}; R.m`, the
            // `CSS::Units` shape). A group with no such candidate puns through a
            // parameterization instead.
            let version = match registry.role_candidates.get(role_name) {
                Some(cs) => match cs.iter().rev().find(|c| c.type_params.is_empty()) {
                    Some(plain) => plain.language_version.clone(),
                    None => return Ok(None),
                },
                None => crate::parser::current_language_version(),
            };
            let repr = registry
                .role_candidates
                .get(role_name)
                .and_then(|cs| cs.iter().rev().find(|c| c.type_params.is_empty()))
                .and_then(|plain| plain.role_def.repr.clone());
            (version, repr)
        };
        let parents = [role_name.to_string()];
        let modifiers = super::registration_class::ClassDeclModifiers {
            type_traits: None,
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
            body_names: &Default::default(),
            nested_decl_names: &[],
            parent_pre_args: &[None],
            compiled_fns: &crate::opcode::CompiledFns::default(),
            body_plan: &[],
            is_hoisted_shell: crate::runtime::HoistedShell::No,
            traits_ran_in_shell: false,
        };
        self.register_class_decl(&pun_name, &parents, modifiers)?;
        if let Some(repr) = repr {
            self.register_class_repr(&pun_name, &repr);
        }
        self.types.store_language_revision_from_version(&pun_name, &language_version);
        // Another thread can meet the pun by name (a method returned `self`);
        // let it compose the same class. A recipe without type arguments is a
        // plain role's pun (a parametric pun always has some).
        self.types.published_mixins.publish_pun(
            &pun_name,
            crate::runtime::published_mixins::PunRecipe {
                base_name: role_name.to_string(),
                type_args: Vec::new(),
                from_defaults: false,
            },
        );
        Ok(Some(pun_name))
    }

    /// The pun a user `make_pun` on `role_name`'s HOW builds (`R.HOW does
    /// role { method make_pun($obj) { ... } }`), made on the first call and
    /// kept for the role afterwards, as rakudo's `Metamodel::RolePunning.pun`
    /// caches what `make_pun` returned. `None` when no HOW of the role
    /// overrides `make_pun`, so the role puns natively.
    // Cost: O(n) once made, n = bytes of the role name; the first call runs
    // the hook.
    fn user_make_pun(&mut self, role_name: &str) -> Result<Option<String>, RuntimeError> {
        if let Some(pun) = self.types.registry().role_user_puns.get(role_name) {
            return Ok(Some(pun.clone()));
        }
        if self.types.registry().class_how_values.is_empty() {
            return Ok(None);
        }
        let Some(pun) = self.call_role_how_hook(role_name, role_name, "make_pun", Vec::new())?
        else {
            return Ok(None);
        };
        let ValueView::Package(name) = pun.view() else {
            return Err(RuntimeError::new(format!(
                "make_pun of role {} must return a type object, got {}",
                crate::value::user_facing_type_name(role_name),
                crate::runtime::utils::value_type_name(&pun)
            )));
        };
        let name = name.resolve();
        self.types.registry_mut()
            .role_user_puns
            .insert(role_name.to_string(), name.clone());
        Ok(Some(name))
    }

    /// The pun a class inherits from when its header names the role `base`
    /// with `is`: `resolved_parent` is the header's spelling, `given` the
    /// arguments in its brackets, `candidate` the role they select.
    // Cost: O(a) once the pun exists, a = its arguments; composing it the
    // first time.
    pub(super) fn inherited_role_pun(
        &mut self,
        resolved_parent: &str,
        base: &str,
        given: Option<Vec<Value>>,
        candidate: &super::registration_class::ResolvedRoleCandidate,
    ) -> Result<Option<String>, RuntimeError> {
        if resolved_parent.contains('[') {
            let args = given.unwrap_or_else(|| candidate.2.clone());
            return self.ensure_parametric_role_pun_class(base, &args);
        }
        if candidate.1.is_empty() {
            return self.ensure_plain_role_pun_class(base);
        }
        let pun = self.default_parametric_role_pun(&Value::package(Symbol::intern(base)))?;
        Ok(match pun.as_ref().map(Value::view) {
            Some(ValueView::Package(name)) => Some(name.resolve().to_string()),
            _ => None,
        })
    }

    /// Make the class under construction inherit from `pun_name`, the pun of
    /// the plain role its header names with `is` (`class C is R`, #20633):
    /// the header's `R` parent becomes the pun class. A hidden role
    /// (`role R is hidden`; of a role group, the candidate the header selects)
    /// hides its pun, and with it the pun's roles.
    // Cost: O(p), p = the class's header parents.
    pub(super) fn inherit_role_pun(
        &mut self,
        cx: &mut super::registration_class_compose::RoleCompositionCx<'_>,
        parent: &str,
        resolved_parent: &str,
        pun_name: &str,
        role_is_hidden: bool,
    ) {
        let parents = &mut cx.class_def.parents;
        if let Some(slot) = parents
            .iter_mut()
            .find(|p| p.as_str() == parent || p.as_str() == resolved_parent)
        {
            *slot = pun_name.to_string();
        } else if !parents.iter().any(|p| p == pun_name) {
            parents.push(pun_name.to_string());
        }
        if role_is_hidden {
            self.types.registry_mut()
                .hidden_classes
                .insert(pun_name.to_string());
        }
        // `class C hides R` hides the pun from `C` alone.
        let hidden_here = {
            let reg = self.types.registry();
            reg.is_hidden_defer_parent(cx.name, parent)
                || reg.is_hidden_defer_parent(cx.name, resolved_parent)
        };
        if hidden_here {
            let mut reg = self.types.registry_mut();
            let mut set = reg
                .hidden_defer_parents
                .get(cx.name)
                .cloned()
                .unwrap_or_default();
            set.insert(pun_name.to_string());
            reg.hidden_defer_parents.insert(cx.name.to_string(), set);
        }
    }
}

/// The storage name of the pun class of the plain role `role_name`
/// declared with id `role_id`: `R\0pun<id>`, or `R\0pun` for a role
/// without a minted id. The id keeps two declarations of one role name
/// (`{ role R { has $.a } }; { role R { has $.b } }`) from sharing a pun,
/// while a declaration run repeatedly keeps one (#20789).
// Cost: O(n), n = bytes of the role name.
fn plain_role_pun_name(role_name: &str, role_id: u64) -> String {
    // The inverse of `plain_role_pun_source`.
    if role_id == 0 {
        format!("{role_name}\u{0}pun")
    } else {
        format!("{role_name}\u{0}pun{role_id}")
    }
}

/// The role whose pun class is named `class_name` (`R` for `R\0pun` or
/// `R\0pun<id>`), or `None` for any other name.
// Cost: O(n), n = bytes of the name.
pub(crate) fn plain_role_pun_source(class_name: &str) -> Option<&str> {
    let at = class_name.rfind("\u{0}pun")?;
    let id = &class_name[at + "\u{0}pun".len()..];
    id.bytes()
        .all(|b| b.is_ascii_digit())
        .then(|| &class_name[..at])
}
