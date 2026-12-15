//! What a method does to a lazy receiver besides its pull: its *role* in the
//! lazy step (ADR-13891, ADR-21132 D3).
//!
//! Most methods on a `LazyList` either have a pull (`lazy_pull`), are reified
//! whole first (`lazy_pull::reification`), or go on unchanged. A few of the
//! reifying ones keep the receiver lazy under a condition the receiver
//! decides, and `sink` reifies through the lazy step only. Those are
//! registered here by the owner Rakudo declares the method on, and found by
//! walking the reported type's MRO as pulls are, so the VM's lazy lanes and
//! the interpreter's lazy step ask one table instead of testing names.

use crate::value::Value;

/// A method's role on a lazy receiver.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum LazyRole {
    /// `map` / `grep`: on a lazy pipeline, an infinite spec or a gather the
    /// call appends a lazy stage (`LazyList::map_grep_appends_stage`) instead
    /// of reifying.
    Stage,
    /// A laziness-preserving coercion (`Seq`, `List`, `list`, `Array`,
    /// `cache`, `values`, `lazy`): on a lazy pipe or an infinite spec it
    /// keeps the receiver lazy rather than reifying it.
    Coercion,
    /// `join`: a lazy `join` (`is_join_lazy`) renders a placeholder rather
    /// than reifying.
    Join,
    /// `sink`: reified by the lazy step itself, which also marks a sunk
    /// gather consumed; the VM's forcing lanes leave it to the step.
    Sink,
}

struct RoleEntry {
    owner: &'static str,
    name: &'static str,
    role: LazyRole,
}

macro_rules! roles {
    ($($owner:literal . $name:literal => $role:ident),* $(,)?) => {
        &[$(RoleEntry { owner: $owner, name: $name, role: LazyRole::$role }),*]
    };
}

/// Every role.
static ROLES: &[RoleEntry] = roles![
    "Any"."map" => Stage,
    "Any"."grep" => Stage,
    "Any"."Seq" => Coercion,
    "Any"."List" => Coercion,
    "Any"."list" => Coercion,
    "Any"."Array" => Coercion,
    "Any"."cache" => Coercion,
    "Any"."values" => Coercion,
    "Iterable"."lazy" => Coercion,
    "Seq"."join" => Join,
    "List"."join" => Join,
    "Mu"."sink" => Sink,
];

/// The role `method` has on the lazy receiver `target`, if any: the first
/// one its reported type's MRO reaches.
// Cost: O(o * r), o = owners in the MRO (at most 5), r = registered roles.
pub(crate) fn lazy_role(target: &Value, method: &str) -> Option<LazyRole> {
    super::lazy_pull::owners_of(target)
        .iter()
        .find_map(|&owner| {
            ROLES
                .iter()
                .find(|entry| entry.owner == owner && entry.name == method)
                .map(|entry| entry.role)
        })
}

#[cfg(test)]
mod tests {
    use super::ROLES;

    /// A role belongs to a method Rakudo declares on the role's owner, as a
    /// pull does (`pulls_are_declared_by_rakudo`).
    #[test]
    fn roles_are_declared_by_rakudo() {
        let undeclared: Vec<String> = ROLES
            .iter()
            .filter(|r| {
                !crate::builtins::method_introspection::native_method_declared(r.owner, r.name)
            })
            .map(|r| format!("{}.{}", r.owner, r.name))
            .collect();
        assert!(
            undeclared.is_empty(),
            "roles Rakudo does not declare: {undeclared:?}"
        );
    }

    /// One role per `(owner, name)`: the walk takes the first.
    #[test]
    fn roles_are_unique() {
        for (i, a) in ROLES.iter().enumerate() {
            assert!(
                !ROLES[i + 1..]
                    .iter()
                    .any(|b| a.owner == b.owner && a.name == b.name),
                "duplicate role {}.{}",
                a.owner,
                a.name
            );
        }
    }
}
