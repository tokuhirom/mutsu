//! Ordering a class's role-provided construction submethods (`BUILD`,
//! `TWEAK`, `DESTROY`): the order the roles were composed in, parents first,
//! taken from the candidate (parametric or plain) each composition used.

use super::*;

impl Interpreter {
    /// For a given class, return the ordered list of (role_name, MethodDef) pairs
    /// for role submethods with the given name (e.g. "BUILD", "TWEAK", "DESTROY").
    /// The order respects role composition: sub-roles come before the role that
    /// composes them (see [`Self::merged_role_line`]). Only submethods
    /// (is_my == true) are included; regular methods in roles are skipped.
    /// Each one is bound to `class_name` as the class that composed it.
    pub(super) fn ordered_role_submethods_for_class(
        &self,
        class_name: &str,
        method_name: &str,
    ) -> Vec<(String, MethodDef)> {
        // Initializers run in the reverse of the order `.^mro(:roles)` lists the
        // roles in: for `class C1 does R1 does R2`, `R1.BUILD` runs before
        // `R2.BUILD` even though `.^roles` is `(R2, R1)`, and a role that is
        // reached by two ways runs once, before each role that does it.
        let composed = match self.types.registry().class_composed_roles.get(class_name) {
            Some(roles) => roles.clone(),
            None => return Vec::new(),
        };
        let mut ordered = self.merged_role_line(class_name, &composed);
        ordered.reverse();
        // A parameterized role and an unparameterized one may share a name
        // (`role Some[::T] {...}` beside `role Some {...}`), and `roles` keeps
        // only one of them under it. A role composed with brackets takes its
        // submethods from the parametric candidate, one composed bare from
        // the plain candidate (Definitely: `Some[Int].new` ran the plain
        // `Some`'s TWEAK).
        let parameterized_bases: std::collections::HashSet<&str> = composed
            .iter()
            .filter_map(|role| role.split_once('[').map(|(base, _)| base))
            .collect();
        let bare_composed: std::collections::HashSet<&str> = composed
            .iter()
            .filter(|role| !role.contains('['))
            .map(String::as_str)
            .collect();
        // Only the requested submethod's candidates are copied out, under the
        // registry guard; cloning each role's whole `RoleDef` (every method
        // table and attribute) to read one entry was the bulk of a YAMLish
        // `.new` (#12917).
        let mut result = Vec::new();
        let registry = self.types.registry();
        for role_name in &ordered {
            let role_def = if parameterized_bases.contains(role_name.as_str()) {
                registry.role_candidate_of_shape(role_name, true)
            } else if bare_composed.contains(role_name.as_str()) {
                registry.role_candidate_of_shape(role_name, false)
            } else {
                None
            }
            .or_else(|| registry.roles.get(role_name).map(|r| &**r));
            if let Some(role_def) = role_def
                && let Some(overloads) = role_def.methods.get(method_name)
            {
                // A plain method replaces the submethods of the same name of
                // the roles this one does, as any method of theirs (#26014).
                if overloads.iter().any(|md| !md.is_my && md.original_role.is_none()) {
                    let parents = Self::role_line_of(&registry, role_name);
                    result.retain(|(role, _): &(String, MethodDef)| !parents.contains(role));
                }
                for md in overloads {
                    // A role that `does` another copies the parent's
                    // submethod into its own table; the parent is walked on
                    // its own, so a copy would run the submethod twice.
                    let copied_from_other_role = md
                        .original_role
                        .as_deref()
                        .or(md.role_origin.as_deref())
                        .is_some_and(|origin| origin != role_name && ordered.iter().any(|r| r == origin));
                    if md.is_my && !copied_from_other_role {
                        let mut def = md.clone();
                        bind_to_composing_class(&registry, class_name, role_name, &mut def);
                        result.push((role_name.clone(), def));
                    }
                }
            }
        }
        result
    }

    /// The roles that `role` does, directly or through another one.
    // Cost: O(r), r = those roles.
    fn role_line_of(
        registry: &crate::runtime::registry::Registry,
        role: &str,
    ) -> std::collections::HashSet<String> {
        let mut line = std::collections::HashSet::new();
        let mut pending = vec![role];
        while let Some(next) = pending.pop() {
            for parent in registry.role_parents.get(next).into_iter().flatten() {
                let base = parent.split_once('[').map_or(parent.as_str(), |(base, _)| base);
                if line.insert(base.to_string()) {
                    pending.push(base);
                }
            }
        }
        line
    }
}

/// Give `def`, a submethod read from the table of `role`, its origin and the `?CLASS` and the
/// type arguments of `class`, which composed the role: a parent and a child
/// that both do it each run it on their own private attributes (#26002).
// Cost: O(b), b = type arguments of the roles of `class`.
fn bind_to_composing_class(
    registry: &crate::runtime::registry::Registry,
    class: &str,
    role: &str,
    def: &mut MethodDef,
) {
    // It closes over the role body's run for this class, as the role's
    // composed methods do (`role_method_scope`), and `$?ROLE` is the role.
    if def.role_origin.is_none() {
        def.role_origin = Some(role.split('[').next().unwrap_or(role).to_string());
    }
    let mut bindings = def.role_param_bindings.as_deref().cloned().unwrap_or_default();
    bindings.retain(|(name, _)| name != "?CLASS");
    if let Some(arguments) = registry.class_role_param_bindings.get(class) {
        for (name, value) in arguments {
            if !bindings.iter().any(|(bound, _)| bound == name) {
                bindings.push((name.clone(), value.clone()));
            }
        }
    }
    bindings.push(("?CLASS".to_string(), Value::package(Symbol::intern(class))));
    def.role_param_bindings = Some(std::sync::Arc::new(bindings));
}
