//! Named phases of `register_class_decl` (ADR-0019 D0): the body-level
//! `also does Role` arm of the class-body walk. Pure mechanical extraction
//! from `registration_class_decl.rs` — no behavior change.

use super::registration_class_body::{ClassBodyCx, ClassBodyFlow, PendingAttrCompose};
use super::registration_class_compose::{RoleCompositionCx, RoleCompositionOutcome};
use super::*;

impl Interpreter {
    /// The type `also does WRITTEN` names in a class body.
    // Cost: a few scope and registry probes.
    fn body_does_type(&mut self, written: &str) -> String {
        match self.bound_lexical_type_storage(written) {
            Some(storage) => storage.resolve(),
            None => self.resolve_declared_type_name(written),
        }
    }

    /// The `custom_traits` entries of the `also does TYPE` statements of the
    /// class `name` that a handler of the program's own takes.
    // Cost: O(1) without a handler, else O(b * c), b = statements of the
    // body, c = the handler's candidates.
    pub(super) fn handled_body_does(
        &mut self,
        name: &str,
        body_plan: &[crate::opcode::ClassBodyOp],
    ) -> Vec<String> {
        if !self.has_trait_mod_handler(crate::ast::var_does::HANDLER) {
            return Vec::new();
        }
        body_plan
            .iter()
            .filter_map(|op| match op {
                crate::opcode::ClassBodyOp::Does { name: written, .. } => {
                    let composer = self.body_does_type(&written.resolve());
                    self.handled_type_does(name, &composer)
                }
                _ => None,
            })
            .collect()
    }

    /// The `also does Role` arm of the class-body walk: compose the named
    /// role's attributes, methods, and parents into the class under
    /// construction and run its body for the composition.
    pub(super) fn class_body_does_decl(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        role_name: Symbol,
        arg_chunks: Option<&[crate::opcode::DeclTraitArg]>,
    ) -> Result<ClassBodyFlow, RuntimeError> {
        let raw_role_name = role_name.resolve();
        // An imported role referenced by its short alias (`does
        // PackageRepo` where the role is registered as
        // `MyMod::PackageRepo`) must be resolved to its qualified
        // name. `does_parents` on a named class already resolves via
        // `resolve_declared_type_name`; the body `DoesDecl` emitted
        // for an anonymous `class :: does R` did not, so it failed
        // with "Unknown role" for module-exported roles.
        // A lexical role in scope -- or captured by the running closure from
        // the block that declared it, after the block exited (#18177) -- is
        // what the bare spelling names, even where a same-named package role
        // is registered.
        let role_name_str = self.body_does_type(&raw_role_name);
        // The program's own `trait_mod:<does>` takes it once the class is
        // there (`handled_body_does`).
        if self.handled_type_does(cx.name, &role_name_str).is_some() {
            return Ok(ClassBodyFlow::SkipTail);
        }
        let role_name_str = self.does_name_through_enum(role_name_str)?;
        if let Some(header) = self.types.class_headers.last_mut()
            && header.name == cx.name
        {
            header.queued.push(role_name_str.clone());
        }
        let base_role_name = role_name_str
            .split_once('[')
            .map(|(base, _)| base)
            .unwrap_or(role_name_str.as_str());
        if !self.types.registry().roles.contains_key(base_role_name)
            && crate::runtime::types::is_builtin_role_name(base_role_name)
        {
            if !cx.class_def.parents.iter().any(|p| p == &role_name_str) {
                cx.class_def.parents.insert(0, role_name_str.clone());
                cx.class_def.mro = [].into();
            }
            self.types
                .record_builtin_role(cx.name, &mut cx.class_def, &role_name_str);
            return Ok(ClassBodyFlow::SkipTail);
        }
        let has_type_expr_arg = self.role_has_type_argument(&role_name_str);
        let pre_args = if has_type_expr_arg {
            None
        } else if let Some(chunks) = arg_chunks {
            Some(self.eval_role_argument_chunks(&role_name_str, chunks)
.map_err(|err| self.role_argument_error_at_compile_time(err, &role_name_str))?)
        } else {
            None
        };
        let resolved = self
            .resolve_role_candidate_with_args(&role_name_str, pre_args.as_deref())
            .map_err(|err| super::role_candidate_errors::composed_into(err, cx.name))?
            .ok_or_else(|| self.types.refused_role_error(&role_name_str, cx.name))?;

        let old_composed = self
            .types.registry()
            .class_composed_roles
            .get(cx.name)
            .cloned()
            .unwrap_or_default();
        let old_direct = self
            .types.registry()
            .class_direct_composed_roles
            .get(cx.name)
            .cloned()
            .unwrap_or_default();
        let mut composition = RoleCompositionCx {
            name: cx.name,
            class_lang_rev: cx.class_lang_rev,
            class_def: &mut cx.class_def,
            out: RoleCompositionOutcome::default(),
            is_hoisted_shell: cx.is_hoisted_shell,
            pending_attrs: &[],
            class_body_names: cx.body_names,
            defer_role_bodies: false,
            class_body_ran: false,
        };
        self.compose_role_into_class(
            &mut composition,
            &role_name_str,
            base_role_name,
            false,
            resolved,
        )?;
        let mut outcome = composition.out;
        cx.class_own_attrs.extend(
            cx.class_def
                .attributes
                .iter()
                .map(|attribute| attribute.name.clone()),
        );
        outcome.composed_roles_list.splice(0..0, old_composed);
        outcome.direct_composed_roles.splice(0..0, old_direct);
        self.types.registry_mut()
            .class_role_param_bindings
            .entry(cx.name.to_string())
            .or_default()
            .extend(outcome.class_role_param_bindings);
        self.types.record_class_composed_roles(
            cx.name,
            &mut cx.class_def,
            &outcome.composed_roles_list,
            &outcome.direct_composed_roles,
        );
        Ok(ClassBodyFlow::RunTail)
    }

    /// Queue the `compose` hook of every role-composed attribute whose
    /// trait-mutated meta-object (copied onto this class by
    /// `compose_role_into_class`) overrides `Attribute.compose`, so it runs
    /// with this class as the package — before the stub-requirement check, as
    /// in Rakudo, where an accessor such a hook adds can satisfy a role's
    /// `method x {...}`. Attributes declared in the class body itself were
    /// already queued by `apply_attribute_traits`.
    ///
    /// Cost: O(a), a = attributes of the class.
    pub(super) fn queue_role_attribute_composes(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        own_attribute_names: &[Symbol],
    ) {
        for attr in &cx.class_def.attributes {
            if own_attribute_names
                .iter()
                .any(|own| own.as_str() == attr.name)
            {
                continue;
            }
            let Some(obj) = self
                .types.registry()
                .class_attribute_trait_objects
                .get(&(cx.name.to_string(), attr.name.clone()))
                .cloned()
            else {
                continue;
            };
            if self.mixin_has_compose_hook(&obj) {
                cx.pending_attr_composes.push(PendingAttrCompose::Attribute(
                    cx.name.to_string(),
                    attr.name.clone(),
                ));
            }
        }
    }
}
