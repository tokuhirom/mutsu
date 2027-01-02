//! The bodies of the roles a class composes: run when the role is composed,
//! or, for a class declaration, held back until the class body has run
//! (#21526).

use super::registration_class_compose::{DeferredRoleBody, RoleCompositionCx};
use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

impl Interpreter {
    /// Run the deferred body of one role composed into `cx.name`, and the
    /// bodies it brings along (ancestor roles, a sibling candidate, a
    /// MOP-built role's block), once per (class, role) composition.
    pub(super) fn run_role_bodies_of_composition(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        base_role_name: &str,
        resolved_parent_name: &str,
        role: &RoleDef,
        role_param_values: &ValueMap,
        role_arg_values: &[Value],
    ) -> Result<(), RuntimeError> {
    // A unit-level forward shell runs no role body: the real declaration
    // runs it, after the class body's attribute traits, as rakudo composes
    // the class once. Running it in the shell too ran the body twice, the
    // first time ahead of the traits, whenever the unit queued check code
    // and so shelled its types (#21526).
    if cx.is_hoisted_shell != super::registration_class::HoistedShell::Forward {
        self.scope_role_parameters_beside(
            cx.name,
            base_role_name,
            cx.class_body_names,
            role_param_values.iter(),
        );
        self.scope_role_methods_beside(cx.name, base_role_name, role, cx.class_body_names);
        let compose_key = format!("class:{}:{resolved_parent_name}", cx.name);
        let held_defaults = self.types.nested_role_defaults.replace(Vec::new());
        if self
            .types.registry_mut()
            .composed_role_bodies
            .insert(compose_key.clone())
        {
            // A body that dies (a guard rejecting this parameterisation,
            // `role Guarded[::T] { die unless ... }`) must reject EVERY
            // attempt at this same composition, not just the first: the
            // key was inserted before running the body to guarantee it is
            // consumed at most once on success, but a failed attempt has
            // not actually composed anything, so its slot must be freed
            // again on error rather than permanently masking the retry
            // (`t/role-body-guard-parameterisation.t`'s `.new` on a
            // rejected parameterisation caught this).
            let run = (|| -> Result<(), RuntimeError> {
                self.run_composed_role_deferred_body(
                    cx,
                    base_role_name,
                    role,
                    role_param_values,
                    role_arg_values,
                )?;
                // Composing a role composes the roles it composes, so
                // their bodies run too — nearest first, which is the
                // order Rakudo runs them in for `role GP {...}; role P
                // does GP {...}; class K does P { }` (P, then GP). Their
                // methods already transit into the class below; only the
                // bodies were missing.
                let (names, values): (Vec<String>, Vec<Value>) = role_param_values
                    .iter()
                    .map(|(name, value)| (name.clone(), value.clone()))
                    .unzip();
                self.run_composed_role_ancestor_bodies(
                    base_role_name,
                    cx.name,
                    cx.class_body_names,
                    &role.arguments_of_ancestors(&names, &values),
                )?;
                self.run_sibling_candidate_body(base_role_name, role, cx.name)?;
                // A MOP-built role's body is a block, not deferred ops.
                self.run_role_body_block(
                    base_role_name,
                    Value::package(Symbol::intern(cx.name)),
                )
            })();
            if run.is_err() {
                self.types.registry_mut()
                    .composed_role_bodies
                    .remove(&compose_key);
            }
            run?;
        }
        // The attributes a block of a body declares read the variables of that
        // run (`role R { { my $n = 3; has $.a = $n } }`).
        let defaults = std::mem::replace(&mut self.types.nested_role_defaults, held_defaults);
        for bound in defaults.iter().flatten() {
            bound.give_to(&mut cx.class_def.attributes);
            if let Some(class) = self.types.registry_mut().classes.get_mut(cx.name) {
                bound.give_to(&mut class.attributes);
            }
        }
    }
        Ok(())
    }

    /// Run the role bodies a class declaration held back while it composed
    /// its header roles, now that its body (and so its attribute traits) has
    /// run, in composition order (#21526).
    pub(super) fn run_deferred_role_bodies(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        bodies: Vec<DeferredRoleBody>,
    ) -> Result<(), RuntimeError> {
        if bodies.is_empty() {
            return Ok(());
        }
        let name = cx.name;
        let owner = Symbol::intern(name);
        // Rakudo specializes the roles of one declaration last-named first
        // (`class K does A does B` runs B's body, then A's).
        for body in bodies.into_iter().rev() {
            // The role's methods are already in the class, but the body runs
            // before Rakudo adds them: `::?CLASS.^find_method` in the body
            // finds a parent's method, not the role's own (#11628).
            let hidden = self.types.hide_role_methods_of(name, &body.base_role_name);
            let result = self.run_role_bodies_of_composition(
                cx,
                &body.base_role_name,
                &body.resolved_parent_name,
                &body.role,
                &body.role_param_values,
                &body.role_arg_values,
            );
            {
                let mut registry = self.types.registry_mut();
                for (method, defs) in hidden {
                    registry.set_user_methods(owner, method, defs);
                }
            }
            result?;
            // What the body filed for the composed methods' captures, and
            // the types its `use` brought in, apply now that it has run.
            self.reapply_composed_nested_method_captures(&body.base_role_name, name);
            for ancestor in self.types.role_ancestor_names(&body.base_role_name) {
                self.reapply_composed_nested_method_captures(&ancestor, name);
            }
            self.revalidate_pending_role_param_type_checks(&body.role.pending_param_type_checks)?;
        }
        // A class the body declared under a parametric role was renamed per
        // composition; the bare name the composed methods use resolves
        // through these bindings.
        let bindings = std::mem::take(&mut cx.out.class_role_param_bindings);
        if !bindings.is_empty() {
            self.types.registry_mut()
                .class_role_param_bindings
                .entry(name.to_string())
                .or_default()
                .extend(bindings);
        }
        Ok(())
    }

}

impl crate::runtime::type_state::TypeState {
    /// Take the candidates `role` composed into `class` out of its method
    /// table, returning every touched name's full candidate list so the
    /// caller can put the table back exactly as it was.
    // Cost: O(m * c), m = the class's method names, c = candidates per name.
    fn hide_role_methods_of(&mut self, class: &str, role: &str) -> Vec<(Symbol, Vec<MethodDef>)> {
        let owner = Symbol::intern(class);
        let names = self.registry().owner_method_names(class);
        let mut hidden = Vec::new();
        for method in names {
            let Some(defs) = self.registry().user_method_overloads_sym(owner, method) else {
                continue;
            };
            if !defs.iter().any(|d| d.role_origin.as_deref() == Some(role)) {
                continue;
            }
            hidden.push((method, defs.to_vec()));
        }
        let mut registry = self.registry_mut();
        for (method, _) in &hidden {
            registry.retain_user_methods(owner, *method, |d| d.role_origin.as_deref() != Some(role));
        }
        hidden
    }
}
