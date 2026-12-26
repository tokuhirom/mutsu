//! The rules one composition of several roles must meet, and the composition
//! of several roles and values onto one value.
//!
//! `class C does A does B`, `$x but (A, B)` and `$x.^mixin(A, B)` each make
//! ONE type out of a set of roles. A method two of them implement, a multi
//! candidate two of them declare with one signature, a method that is an
//! `only` in one place and a `multi` in another, and an attribute two of them
//! declare are all errors of that set. (`($x but A) but B` is two types, and
//! the later one wins.)
//!
//! A class reads its flattened method table (`runtime::class`,
//! `runtime::registration`); a mixin of a value has no such table and is
//! checked here from its members ([`Interpreter::check_role_set`]). Both phrase
//! the errors through the functions at the end of this file.

use super::*;
use crate::runtime::class::{multi_constraints_distinguish, raku_method_def_signature};
use crate::runtime::registration::{is_stub_routine_body, method_signatures_match};
use crate::runtime::declared_map::DeclaredMap;

/// One role or value on the right of a single `but`/`does`.
struct RoleSetMember {
    /// The name messages use for it: `A`, `<anon|1>` for a value.
    name: String,
    /// Its entry in the mixin type's name: `A[Int]`.
    suffix: String,
    /// Identity of the application: a role composed twice with the same
    /// arguments is one member.
    key: String,
    base_role: String,
    /// `None` for a value and for a built-in role without a declaration.
    role: Option<std::sync::Arc<RoleDef>>,
    /// The method a value mixes in, named by the value's type.
    value_method: Option<String>,
}

/// A method one member supplies.
struct SuppliedMethod<'a> {
    member: usize,
    /// The role that declares it, which differs from the member when the
    /// member composed it from another role.
    origin: &'a str,
    /// `None` for a value's method.
    def: Option<&'a MethodDef>,
}

impl Interpreter {
    /// Check that `members`, composed onto `target` as one set, make a type.
    // Cost: O(m), m = the methods and attributes of the roles.
    pub(crate) fn check_role_set(
        &mut self,
        target: &Value,
        members: &[Value],
    ) -> Result<(), RuntimeError> {
        let mut set: Vec<RoleSetMember> = Vec::with_capacity(members.len());
        let mut suffixes = Vec::with_capacity(members.len());
        for value in members {
            let member = self.role_set_member(value)?;
            suffixes.push(member.suffix.clone());
            if !set.iter().any(|seen| seen.key == member.key) {
                set.push(member);
            }
        }
        let class_name = format!(
            "{}+{{{}}}",
            crate::value::types::what_type_name(target),
            suffixes.join(",")
        );
        self.types
            .class_parents_of_role_set(set.iter().map(|member| member.base_role.as_str()))?;
        self.check_role_set_methods(target, &set, &class_name)?;
        self.check_role_set_attributes(&set)
    }

    /// [`Self::check_role_set`] for a single role application, skipped when
    /// the role has nothing that could fail it. Anything else is no role and
    /// passes.
    // Cost: O(m), m = the methods of the role.
    pub(crate) fn check_role_alone(
        &mut self,
        target: &Value,
        application: &Value,
    ) -> Result<(), RuntimeError> {
        let Some((role_name, ..)) = self.extract_role_application(application) else {
            return Ok(());
        };
        let may_fail = self.types.registry().roles.get(&role_name).is_some_and(|role| {
            !role.attribute_conflicts.is_empty()
                || role.methods.values().any(|defs| {
                    defs.len() > 1 || defs.iter().any(|def| is_stub_routine_body(&def.body))
                })
        });
        if may_fail {
            self.check_role_set(target, std::slice::from_ref(application))?;
        }
        Ok(())
    }

    fn role_set_member(&mut self, value: &Value) -> Result<RoleSetMember, RuntimeError> {
        let Some((name, args, parametric)) = self.extract_role_application(value) else {
            let anon = crate::value::user_facing_type_name(&crate::parser::next_anon_role_name())
                .into_owned();
            return Ok(RoleSetMember {
                name: anon.clone(),
                suffix: anon.clone(),
                key: anon.clone(),
                base_role: anon,
                role: None,
                value_method: Some(crate::vm::vm_mixin_does_ops::value_mixin_method(value)),
            });
        };
        let display = crate::value::user_facing_type_name(&name).into_owned();
        let type_args = parametric && !args.is_empty();
        let role = if type_args {
            self.resolve_role_candidate_with_args(&name, Some(&args))?
                .map(|(role, _, _)| std::sync::Arc::new(role))
        } else {
            None
        }
        .or_else(|| {
            self.types
                .registry()
                .roles
                .get(&name)
                .map(|role| std::sync::Arc::new(RoleDef::clone(role)))
        });
        let (suffix, key) = if type_args {
            let rendered: Vec<String> = args
                .iter()
                .map(crate::value::types::what_type_name)
                .collect();
            (
                format!("{display}[{}]", rendered.join(",")),
                super::role_mixin_class::parameterized_mixin_role_key(&name, &args),
            )
        } else {
            (display.clone(), name.clone())
        };
        Ok(RoleSetMember {
            name: display,
            suffix,
            key,
            base_role: name,
            role,
            value_method: None,
        })
    }

    fn check_role_set_methods(
        &mut self,
        target: &Value,
        set: &[RoleSetMember],
        class_name: &str,
    ) -> Result<(), RuntimeError> {
        // In the order of declaration, which is the order rakudo judges them in.
        let mut supplied: DeclaredMap<Vec<SuppliedMethod<'_>>> = DeclaredMap::default();
        for (member, entry) in set.iter().enumerate() {
            if let Some(method) = &entry.value_method {
                supplied.or_default(method).push(SuppliedMethod {
                    member,
                    origin: &entry.base_role,
                    def: None,
                });
            }
            let Some(role) = &entry.role else { continue };
            // 6.e does not compose a role's public submethods.
            let composes_submethods = !self.types.type_decl_is_6e(&entry.base_role)
                && !crate::parser::current_language_version().starts_with("6.e");
            for (name, defs) in role.methods.iter() {
                // The role's own `proto` hides the `only` method of a role it
                // composes (see `drop_only_methods_under_proto`).
                let has_proto = defs.len() > 1 && role.declares_proto_method(name);
                for def in defs {
                    if has_proto && !def.is_multi && !def.is_private && def.role_origin.is_some() {
                        continue;
                    }
                    if def.is_my && !def.is_submethod
                        || def.is_submethod && !def.is_private && !composes_submethods
                    {
                        continue;
                    }
                    supplied.or_default(name).push(SuppliedMethod {
                        member,
                        origin: def
                            .original_role
                            .as_deref()
                            .or(def.role_origin.as_deref())
                            .unwrap_or(&entry.base_role),
                        def: Some(def),
                    });
                }
            }
        }
        for (method, candidates) in supplied.iter() {
            let (stubs, concrete): (Vec<_>, Vec<_>) = candidates.iter().partition(|candidate| {
                candidate
                    .def
                    .is_some_and(|def| is_stub_routine_body(&def.body))
            });
            for is_private in [false, true] {
                let only: Vec<&SuppliedMethod<'_>> = concrete
                    .iter()
                    .copied()
                    .filter(|c| c.def.map_or(!is_private, |d| !d.is_multi && d.is_private == is_private))
                    .collect();
                if let Some(roles) = conflicting_role_names(set, &only) {
                    return Err(unresolved_method_error(method, class_name, &roles));
                }
                let has_multi = concrete.iter().any(|c| {
                    c.def.is_some_and(|d| d.is_multi && d.is_private == is_private)
                });
                if has_multi && !only.is_empty() {
                    return Err(RuntimeError::typed_msg(
                        "X::AdHoc",
                        only_and_multi_message(method, class_name),
                    ));
                }
            }
            let multis: Vec<&SuppliedMethod<'_>> = concrete
                .iter()
                .copied()
                .filter(|c| c.def.is_some_and(|d| d.is_multi))
                .collect();
            for (i, a) in multis.iter().enumerate() {
                let same: Vec<&SuppliedMethod<'_>> = std::iter::once(*a)
                    .chain(multis[i + 1..].iter().copied().filter(|b| {
                        // One role composed with two arguments declares its
                        // candidates over its type parameters, which only the
                        // composition can tell apart.
                        let one_role = a.member != b.member
                            && set[a.member].base_role == set[b.member].base_role;
                        !one_role
                            && a.def.zip(b.def).is_some_and(|(a, b)| {
                                method_signatures_match(a, b)
                                    && !multi_constraints_distinguish(a, b)
                            })
                    }))
                    .collect();
                if let Some(roles) = conflicting_role_names(set, &same) {
                    // The signature shown is the one of the role named first.
                    let within_one = same.iter().all(|c| c.member == a.member);
                    let shown = if within_one { same.first() } else { same.last() };
                    if let Some(def) = shown.and_then(|c| c.def) {
                        return Err(unresolved_multi_error(method, class_name, def, &roles));
                    }
                }
            }
            self.check_role_set_stubs(target, set, class_name, method, &stubs, &concrete)?;
        }
        Ok(())
    }

    /// The stubs among one method's candidates: something in the set, or the
    /// value itself, has to implement them.
    fn check_role_set_stubs(
        &mut self,
        target: &Value,
        set: &[RoleSetMember],
        class_name: &str,
        method: &str,
        stubs: &[&SuppliedMethod<'_>],
        concrete: &[&SuppliedMethod<'_>],
    ) -> Result<(), RuntimeError> {
        for stub in stubs {
            if let Some(def) = stub.def
                && def.is_multi
                && !concrete.iter().any(|c| {
                    c.def
                        .is_none_or(|have| have.is_multi && method_signatures_match(def, have))
                })
            {
                return Err(unimplemented_multi_error(method, class_name, def));
            }
        }
        let mut requiring: Vec<&str> = Vec::new();
        for stub in stubs {
            let name = set[stub.member].name.as_str();
            if stub.def.is_some_and(|d| !d.is_private && !d.is_multi) && !requiring.contains(&name) {
                requiring.push(name);
            }
        }
        let has_accessor = || {
            set.iter().filter_map(|entry| entry.role.as_ref()).any(|role| {
                role.attributes
                    .iter()
                    .any(|attr| attr.is_public && attr.name == method)
            })
        };
        if requiring.is_empty()
            || !concrete.is_empty()
            || has_accessor()
            || self.runtime_value_has_concrete_method(target, method)
        {
            return Ok(());
        }
        requiring.reverse();
        Err(RuntimeError::typed_msg(
            "X::AdHoc",
            format!(
                "Method '{method}' must be implemented by {class_name} because it is required by roles: {}.",
                requiring.join(", ")
            ),
        ))
    }

    fn check_role_set_attributes(&self, set: &[RoleSetMember]) -> Result<(), RuntimeError> {
        let mut seen: Vec<(&ClassAttributeDef, String, &str)> = Vec::new();
        for entry in set {
            let Some(role) = &entry.role else { continue };
            if let Some((attr, first, second)) = role.attribute_conflicts.first() {
                return Err(attribute_conflict_error(attr, &entry.name, first, second));
            }
            for attr in &role.attributes {
                let origin = self
                    .types
                    .role_attribute_origin(&entry.base_role, role, &attr.name);
                if let Some((_, earlier_origin, earlier)) = seen
                    .iter()
                    .find(|(a, _, _)| a.name == attr.name && a.sigil == attr.sigil)
                {
                    if *earlier_origin != origin {
                        return Err(attribute_conflict_error(
                            &attribute_spelling(attr),
                            &anonymous_role_display(),
                            &entry.name,
                            earlier,
                        ));
                    }
                    continue;
                }
                if attr.is_public
                    && seen
                        .iter()
                        .any(|(a, _, _)| a.is_public && a.name == attr.name)
                {
                    return Err(RuntimeError::new(format!(
                        "Two or more attributes declared that both want an accessor method '{}'",
                        attr.name
                    )));
                }
                seen.push((attr, origin, &entry.name));
            }
        }
        Ok(())
    }
}

impl crate::runtime::type_state::TypeState {
    /// The role whose body declares attribute `attr` of `role`: `role_name`
    /// itself, or the role it composed the attribute from.
    // Cost: O(p), p = the roles `role_name` composes, transitively.
    pub(crate) fn role_attribute_origin(
        &self,
        role_name: &str,
        role: &RoleDef,
        attr: &str,
    ) -> String {
        if role.own_attribute_names.contains(attr) {
            return role_name.to_string();
        }
        let registry = self.registry();
        let mut seen: Vec<String> = vec![role_name.to_string()];
        let mut next = 0;
        while next < seen.len() {
            let parents = registry
                .role_parents
                .get(&seen[next])
                .cloned()
                .unwrap_or_default();
            for parent in parents {
                let base = parent.split_once('[').map_or(parent.as_str(), |(b, _)| b);
                if seen.iter().any(|s| s == base) {
                    continue;
                }
                if registry
                    .roles
                    .get(base)
                    .is_some_and(|r| r.own_attribute_names.contains(attr))
                {
                    return base.to_string();
                }
                seen.push(base.to_string());
            }
            next += 1;
        }
        role_name.to_string()
    }

    /// The role among `composed` (base names or parameterizations) that brings
    /// `attr` from another declaration than `role_name` does.
    // Cost: O(p), p = the roles `composed` stand for, transitively.
    pub(crate) fn other_role_declaring_attribute(
        &self,
        composed: &[String],
        role_name: &str,
        role: &RoleDef,
        attr: &ClassAttributeDef,
    ) -> Option<String> {
        let origin = self.role_attribute_origin(role_name, role, &attr.name);
        composed.iter().find_map(|parent| {
            let base = parent.split_once('[').map_or(parent.as_str(), |(b, _)| b);
            if base == role_name {
                return None;
            }
            let earlier = self.registry().roles.get(base).cloned()?;
            let declares = earlier
                .attributes
                .iter()
                .any(|a| a.name == attr.name && a.sigil == attr.sigil);
            (declares && self.role_attribute_origin(base, &earlier, &attr.name) != origin)
                .then(|| base.to_string())
        })
    }
}

/// The roles to name when `candidates` come from more than one declaration:
/// the members, last first, or -- when one member brought them all -- the
/// roles it composed them from, in order.
fn conflicting_role_names(
    set: &[RoleSetMember],
    candidates: &[&SuppliedMethod<'_>],
) -> Option<Vec<String>> {
    let mut origins: Vec<(usize, &str)> = Vec::new();
    for candidate in candidates {
        let own = candidate.origin == set[candidate.member].base_role;
        let known = origins.iter().any(|&(member, origin)| {
            // The same role applied with other arguments is another
            // declaration; a role both composed is one.
            origin == candidate.origin && (!own || member == candidate.member)
        });
        if !known {
            origins.push((candidate.member, candidate.origin));
        }
    }
    if origins.len() < 2 {
        return None;
    }
    let mut members: Vec<usize> = origins.iter().map(|&(member, _)| member).collect();
    members.dedup();
    Some(if members.len() == 1 {
        origins
            .iter()
            .map(|(_, origin)| crate::value::user_facing_type_name(origin).into_owned())
            .collect()
    } else {
        members.iter().rev().map(|&m| set[m].name.clone()).collect()
    })
}

pub(in crate::runtime) fn unresolved_method_error(
    method: &str,
    class_name: &str,
    roles: &[String],
) -> RuntimeError {
    RuntimeError::typed_msg(
        "X::Role::Unresolved::Method",
        format!(
            "Method '{method}' must be resolved by class {} because it exists in multiple roles ({})",
            crate::value::user_facing_type_name(class_name),
            roles.join(", ")
        ),
    )
}

pub(in crate::runtime) fn unresolved_multi_error(
    method: &str,
    class_name: &str,
    def: &MethodDef,
    roles: &[String],
) -> RuntimeError {
    let class_name = crate::value::user_facing_type_name(class_name);
    RuntimeError::typed_msg(
        "X::Role::Unresolved::Multi",
        format!(
            // The unpaired quote is rakudo's.
            "Multi method '{method}' with signature :{}' must be resolved by class {class_name} because it exists in multiple roles ({})",
            raku_method_def_signature(def, &class_name),
            roles.join(", ")
        ),
    )
}

/// A role's `multi method m(Int $x) { ... }` that nothing implements.
// Cost: O(p), p = parameters of `def`.
pub(in crate::runtime) fn unimplemented_multi_error(
    method: &str,
    class_name: &str,
    def: &MethodDef,
) -> RuntimeError {
    let class_name = crate::value::user_facing_type_name(class_name);
    RuntimeError::typed_msg(
        "X::Role::Unimplemented::Multi",
        format!(
            "Multi method '{method}' with signature :{} must be implemented by {class_name} because it is required by a role",
            raku_method_def_signature(def, &class_name)
        ),
    )
}

pub(in crate::runtime) fn only_and_multi_message(method: &str, class_name: &str) -> String {
    format!(
        "Cannot have a multi candidate for '{method}' when an only method is also in the package '{}'",
        crate::value::user_facing_type_name(class_name)
    )
}

/// `attr` with its sigil and twigil, or a bare name for a `$` attribute.
pub(in crate::runtime) fn attribute_conflict_error(
    attr: &str,
    role: &str,
    first: &str,
    second: &str,
) -> RuntimeError {
    let attr = if attr.starts_with(['$', '@', '%', '&']) {
        attr.to_string()
    } else {
        format!("$!{attr}")
    };
    RuntimeError::typed_msg(
        "X::Role::Attribute::Conflicts",
        format!(
            "Attribute '{attr}' conflicts in role '{}' composition: declared in both '{}' and '{}'",
            crate::value::user_facing_type_name(role),
            crate::value::user_facing_type_name(first),
            crate::value::user_facing_type_name(second)
        ),
    )
}

/// The attribute as a message spells it: `$!x`.
pub(in crate::runtime) fn attribute_spelling(attr: &ClassAttributeDef) -> String {
    format!("{}!{}", attr.sigil, attr.name)
}

/// The name of the role a class or a mixin gathers its members into, which
/// rakudo reports for an attribute two of them declare.
pub(in crate::runtime) fn anonymous_role_display() -> String {
    crate::value::user_facing_type_name(&crate::parser::next_anon_role_name()).into_owned()
}
