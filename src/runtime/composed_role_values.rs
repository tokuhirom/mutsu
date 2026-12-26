//! The argument values of composed roles, for `.^roles`.
//!
//! A class records the roles it composes by name (`class_composed_roles`), and
//! the name `R[3]` spells its argument without holding it. Rakudo's `.^roles`
//! answers the curried role itself, whose `.^role_arguments` is `(3)` and which
//! is `=== R[3]`. The values are kept beside the names here, for the roles that
//! have an argument that is no type (#24670).

use super::*;
use super::registration_role_arguments::{RoleArguments, forwarded_param_name};

/// Whether `arg` is an argument its role's name does not hold.
// Cost: O(1).
fn is_value_argument(arg: &Value) -> bool {
    !matches!(
        arg.view(),
        ValueView::Package(_)
            | ValueView::ParametricRole { .. }
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
    )
}

/// The role name `role` with its arguments separated by bare commas: a class
/// records `P[7,2]` for the `P[$n, 2]` of a role it composes.
// Cost: O(n), n = length of the name.
pub(super) fn with_joined_arguments(role: &str) -> String {
    match role.split_once('[').and_then(|(base, args)| Some((base, args.strip_suffix(']')?))) {
        Some((base, args)) => {
            let args = super::registration_class::parse_role_type_args(args);
            format!("{base}[{}]", args.join(","))
        }
        None => role.to_string(),
    }
}

impl crate::runtime::type_state::TypeState {
    /// Record that `composer` composes the role registered as `role` with the
    /// arguments `args`.
    // Cost: O(a + r), a = arguments, r = the roles `composer` recorded.
    pub(super) fn note_composed_role_values(&self, composer: &str, role: &str, args: &[Value]) {
        if !role.contains('[')
            || !args.iter().any(is_value_argument)
            || args.iter().any(|arg| forwarded_param_name(arg).is_some())
        {
            return;
        }
        let role = with_joined_arguments(role);
        let mut registry = self.registry_mut();
        let rows = registry
            .composed_role_values
            .entry(composer.to_string())
            .or_default();
        rows.retain(|(name, _)| *name != role);
        rows.push((role, args.iter().map(|arg| arg.clone().deitemize_element()).collect()));
    }

    /// [`Self::note_composed_role_values`] for `role`, which a role `composer`
    /// composes does itself: `ancestors` are the bindings of the parameters of
    /// the roles that one does. Two applications of one role are not told
    /// apart, and are left with their names.
    // Cost: O(n + p), n = the ancestors, p = the parameters of `role`.
    pub(super) fn note_inherited_role_values(
        &self,
        composer: &str,
        role: &str,
        ancestors: &[(String, RoleArguments)],
    ) {
        let Some((base, _)) = role.split_once('[') else {
            return;
        };
        let mut of_role = ancestors.iter().filter(|(name, _)| name == base);
        let (Some((_, bindings)), None) = (of_role.next(), of_role.next()) else {
            return;
        };
        let params = self.registry().role_type_params.get(base).cloned();
        let args: Option<Vec<Value>> = params.unwrap_or_default().iter().map(|param| {
            let (_, value) = bindings.iter().find(|(name, _)| name == param)?;
            Some(value.clone())
        }).collect();
        self.note_composed_role_values(composer, role, &args.unwrap_or_default());
    }

    /// The arguments of the parameterized roles mixed into objects of the class
    /// `class` (`A+{R[3]}`), by the name the class records each role under.
    // Cost: O(d * r), d = the depth of mixins, r = roles of each.
    pub(super) fn mixed_in_role_arguments(&self, class: &str) -> Vec<(String, Vec<Value>)> {
        let mut found = Vec::new();
        let mut class = class.to_string();
        while let Some(recipe) = self.published_mixins.lookup(&class) {
            let roles = recipe.roles.into_iter().zip(recipe.role_args);
            found.extend(roles.filter_map(|(role, args)| Some((role, args?))));
            class = recipe.base;
        }
        found
    }

    /// The role registered as `role` that one of `composers` composes, as
    /// `.^roles` lists it: the curried role with its argument values where
    /// they are recorded, else the type of that name.
    // Cost: O(c * r), c = composers, r = the roles each recorded.
    pub(super) fn composed_role_value(&self, composers: &[&str], role: &str) -> Value {
        if let Some((base, _)) = role.split_once('[') {
            let name = with_joined_arguments(role);
            let registry = self.registry();
            let args = composers.iter().find_map(|composer| {
                let rows = registry.composed_role_values.get(*composer)?;
                rows.iter().find(|(recorded, _)| *recorded == name).map(|(_, args)| args.clone())
            });
            if let Some(args) = args {
                return Value::parametric_role(Symbol::intern(base), args);
            }
        }
        Value::package(Symbol::intern(role))
    }
}
