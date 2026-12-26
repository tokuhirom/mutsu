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
                        result.push((role_name.clone(), md.clone()));
                    }
                }
            }
        }
        result
    }
}
