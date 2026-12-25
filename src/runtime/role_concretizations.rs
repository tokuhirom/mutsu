//! The concretizations of a role (`C.^concretization(R)`,
//! `C.^mro(:concretizations)`).
//!
//! Composing a role into a class makes a type of its own there: the role with
//! its type parameters bound, named like the role, whose metaclass is
//! `ConcreteRoleHOW`. Two classes that do one role hold two of them. mutsu
//! composes a role without that type, so it is made when a program asks for it:
//! a role registered as `Role\0<id>`, whose id names the class and the role as
//! the class spelled it. The name part is what `.^name` shows, as for a lexical
//! type.

use super::*;

/// Sets the ids of concretizations apart from those of lexical declarations,
/// which are far smaller.
const CONCRETIZATION_ID: u64 = 1 << 48;

/// Stands between the class and the role in the name an id belongs to. The
/// registry name of a lexical type holds a single `\0`.
const SEPARATOR: &str = "\u{0}\u{0}";

/// The registry name of the concretization of `role` (as `class` spelled it,
/// type arguments included) in `class`.
// Cost: O(n), n = the length of the two names.
fn storage_name(class: &str, role: &str) -> String {
    let site = Symbol::intern(&format!("{class}{SEPARATOR}{role}"));
    let id = CONCRETIZATION_ID | u64::from(site.raw());
    format!("{}\u{0}{id}", base_role_name(role))
}

/// The class whose composition made the concretization registered as `name`;
/// `None` for any other type.
// Cost: O(n), n = the length of the name.
pub(in crate::runtime) fn concretization_owner(name: &str) -> Option<String> {
    let id: u64 = name.rsplit_once('\u{0}')?.1.parse().ok()?;
    if id & CONCRETIZATION_ID == 0 {
        return None;
    }
    let site = Symbol::from_raw(u32::try_from(id & !CONCRETIZATION_ID).ok()?);
    Some(site.as_str().split_once(SEPARATOR)?.0.to_string())
}

/// A role's spelling without its type arguments.
// Cost: O(n), n = the length of the spelling.
pub(super) fn base_role_name(role: &str) -> &str {
    role.split_once('[').map_or(role, |(base, _)| base)
}

impl Interpreter {
    /// The role `wanted` among those `class` itself composes and the roles
    /// those do, as it is spelled there: the exact spelling first, else any
    /// parameterization of the role.
    // Cost: O(r), r = the roles of the class and theirs (`merged_role_line`).
    pub(super) fn composed_role_spelled(&self, class: &str, wanted: &str) -> Option<String> {
        let composed = self
            .types
            .registry()
            .class_composed_roles
            .get(class)
            .cloned()
            .filter(|roles| !roles.is_empty())
            .unwrap_or_else(|| self.catalog_roles(class));
        composed
            .iter()
            .find(|role| *role == wanted)
            .or_else(|| {
                composed
                    .iter()
                    .find(|role| base_role_name(role) == base_role_name(wanted))
            })
            .cloned()
            .or_else(|| {
                self.merged_role_line(class, &composed)
                    .into_iter()
                    .find(|role| role == base_role_name(wanted))
            })
    }

    /// The type object of `role`'s concretization in `class`, registered the
    /// first time it is asked for.
    // Cost: O(n) for a registered one, n = the length of the names; else the
    // copy of the role's definition.
    pub(super) fn role_concretization(&mut self, class: &str, role: &str) -> Value {
        let storage = storage_name(class, role);
        let base = base_role_name(role);
        if !self.types.registry().roles.contains_key(&storage) {
            let definition = self.types.registry().roles.get(base).cloned();
            match definition {
                Some(definition) => {
                    self.types
                        .registry_mut()
                        .roles
                        .insert(storage.clone(), definition);
                }
                None => self.types.register_metamodel_role(&storage),
            }
            let mut registry = self.types.registry_mut();
            registry
                .role_parents
                .insert(storage.clone(), vec![role.to_string()]);
            registry
                .declared_native_how
                .insert(storage.clone(), "Metamodel::ConcreteRoleHOW".to_string());
        }
        Value::package(Symbol::intern(&storage))
    }
}
