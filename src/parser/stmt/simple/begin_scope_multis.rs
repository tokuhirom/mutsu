//! The `multi` families a parse-time `BEGIN` of the program reaches by name
//! (ADR-20414, #20166).
//!
//! A `multi` candidate or a `proto` is lexical to the scope that declares it,
//! as on rakudo: a call by the name dispatches over the family the innermost
//! scope binding the name sees. With no `proto` of its own, a scope's
//! candidates join the family of the next scope out that declares candidates
//! of the name, up to one that declares a `proto` (rakudo derives the scope's
//! implicit proto from the outer one), the unit's top level included. The
//! loader installs the whole family for the `BEGIN`'s run only, as it does a
//! scope's plain `sub` (`scope_subs_snapshot`), and takes it out again after
//! the run: the unit registers its own candidates when it runs.
//!
//! A family is not modelled, and a `BEGIN` calling it keeps its prologue
//! position, when one of its members is not a plain lexical candidate or
//! routine `proto` (an `our` one, a computed name), or when candidates an
//! import provides would join it. An operator's family (`infix:<+>`) is
//! modelled: the loader installs it for every `BEGIN`'s run, since the
//! body's operators reach it without naming it. One no `proto` closes is
//! open to the core routine of its name, at parse time as in the run.

use super::*;

/// The name of the routine family `stmt` declares a member of: a `multi`
/// candidate or a `proto` of a routine. `None` for anything else.
// Cost: O(1).
pub(super) fn family_member_name(stmt: &Stmt) -> Option<String> {
    match stmt {
        Stmt::SubDecl {
            name, multi: true, ..
        } => Some(name.resolve().to_string()),
        Stmt::ProtoDecl {
            name,
            is_method: false,
            is_hoisted_copy: false,
            ..
        } => Some(name.resolve().to_string()),
        _ => None,
    }
}

/// Whether `decl`, a member [`family_member_name`] names, is one the loader
/// installs for a run: a plain `my` candidate or a routine `proto` that is
/// not `our`, under an ordinary name or an operator's (`infix:<+>`).
// Cost: O(1).
pub(in crate::parser) fn is_modelled_member(decl: &Stmt) -> bool {
    match decl {
        Stmt::SubDecl {
            name,
            name_expr: None,
            scope: crate::ast::SubScope::My | crate::ast::SubScope::WrittenMy,
            ..
        }
        | Stmt::ProtoDecl {
            name,
            is_our: false,
            ..
        } => {
            let name = name.resolve();
            !name.contains(':')
                || crate::parser::stmt::sub::is_operator_routine_name(&name)
                // A user trait's handler, which a parse-time variable trait
                // calls (#20166).
                || name.starts_with("trait_mod:<")
        }
        _ => false,
    }
}

/// One member of a routine family: its declaration, and the variables of the
/// scopes around the `BEGIN` it sees as the `BEGIN` does
/// ([`super::begin_scope_subs::visible_at`]).
pub(crate) type FamilyMember = (Stmt, Vec<String>);

/// A routine family by name, with whether it is open (see
/// [`scope_multis_snapshot`]).
pub(crate) type ScopeFamily = (String, Vec<FamilyMember>, bool);

/// The routine families the open scopes (the unit's top level included)
/// declare at the parse position, by name, each the family a call by that name from the
/// innermost open scope dispatches over: its members outermost first, in
/// source order, and whether no `proto` closes it (then a core routine of
/// the name would join it, which the loader checks). A name whose family the
/// parse does not model (see the module docs), or which a nearer scope binds
/// otherwise, is left out.
// Cost: O(s * m + v^2), s = open scopes, m = family members they declare,
// v = variables and parameters of the open scopes.
pub(in crate::parser) fn scope_multis_snapshot() -> Vec<ScopeFamily> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let bound = super::begin_scope_vars::bound_vars(&scopes);
        let mut names: Vec<&String> = Vec::new();
        for scope in scopes.iter() {
            for (name, _) in &scope.begin_scope_vars.multis {
                if !names.contains(&name) {
                    names.push(name);
                }
            }
        }
        names
            .into_iter()
            .filter_map(|name| {
                family(&scopes, &bound, name).map(|(members, open)| (name.clone(), members, open))
            })
            .collect()
    })
}

/// The operator routines (`infix:<+>`) the open scopes declare a family
/// member of, the unit's top level included: a `BEGIN`'s operators reach
/// their families without naming them, so the loader installs each one
/// [`scope_multis_snapshot`] models, and declines the `BEGIN` when one is
/// not modelled.
// Cost: O(s * m), s = open scopes, m = family members they declare.
pub(in crate::parser) fn scope_operator_names() -> Vec<String> {
    SCOPES.with(|scopes| {
        let mut names: Vec<String> = Vec::new();
        for scope in scopes.borrow().iter() {
            for (name, _) in &scope.begin_scope_vars.multis {
                if crate::parser::stmt::sub::is_operator_routine_name(name) && !names.contains(name)
                {
                    names.push(name.clone());
                }
            }
        }
        names
    })
}

/// The `proto`s the open scopes declare, the unit's top level included, each
/// name with its declaration's site (ADR-20879 R1); innermost last.
///
/// A `proto` a deeper open scope adds candidates to is not named: rakudo
/// derives that scope's dispatcher from it, and `&name` there is the derived
/// one, so a change made through it is not the declaration's (#20895). The
/// derived dispatcher is named instead, under the site of the deepest such
/// scope's first candidate (#20908).
// Cost: O(s * m^2), s = open scopes, m = family members they declare.
pub(in crate::parser) fn scope_proto_sites() -> Vec<(String, u64)> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let extended_deeper = |depth: usize, name: &str| {
            scopes[depth + 1..].iter().any(|scope| {
                scope
                    .begin_scope_vars
                    .multis
                    .iter()
                    .any(|(known, _)| known == name)
            })
        };
        scopes
            .iter()
            .enumerate()
            .flat_map(|(depth, scope)| {
                scope
                    .begin_scope_vars
                    .multis
                    .iter()
                    .map(move |member| (depth, member))
            })
            .filter_map(|(depth, (name, decl))| match decl {
                Stmt::ProtoDecl {
                    spans: Some(spans), ..
                } if spans.site.0 != 0 => Some(if extended_deeper(depth, name) {
                    derived_dispatcher_site(&scopes[depth + 1..], name)?
                } else {
                    (name.clone(), spans.site.0)
                }),
                _ => None,
            })
            .collect()
    })
}

/// The derived dispatcher of the deepest of `scopes` that declares candidates
/// of `name`, under a `proto` of a scope around them (#20908): `name` with
/// the site of that scope's first candidate, which keys its prototype
/// (ADR-20879 R1). `None` when that scope declares a `proto` of its own (a
/// family of its own, which [`scope_proto_sites`] names) or its first
/// candidate has no site.
// Cost: O(s * m), s = `scopes`, m = family members they declare.
fn derived_dispatcher_site(scopes: &[LexicalScope], name: &str) -> Option<(String, u64)> {
    let members: Vec<&Stmt> = scopes.iter().rev().find_map(|scope| {
        let members: Vec<&Stmt> = scope
            .begin_scope_vars
            .multis
            .iter()
            .filter(|(known, _)| known == name)
            .map(|(_, decl)| decl)
            .collect();
        (!members.is_empty()).then_some(members)
    })?;
    match members.as_slice() {
        [
            Stmt::SubDecl {
                multi: true,
                spans: Some(spans),
                ..
            },
            rest @ ..,
        ] if spans.site.0 != 0
            && !rest
                .iter()
                .any(|decl| matches!(decl, Stmt::ProtoDecl { .. })) =>
        {
            Some((name.to_string(), spans.site.0))
        }
        _ => None,
    }
}

/// The family of `name` a call from the innermost open scope reaches (see
/// [`scope_multis_snapshot`]).
// Cost: O(s * m + v^2), as [`scope_multis_snapshot`].
fn family(
    scopes: &[LexicalScope],
    bound: &[Vec<&String>],
    name: &str,
) -> Option<(Vec<FamilyMember>, bool)> {
    let code_var = format!("&{name}");
    // Inner scope first.
    let mut members: Vec<Vec<FamilyMember>> = Vec::new();
    let mut complete = false;
    for depth in (0..scopes.len()).rev() {
        let scope = &scopes[depth];
        // Candidates an import provides join a family of the top level.
        // (Test's native `trait_mod:<is>` provides none: a variable trait's
        // family is the unit's own, #20166.)
        if depth == 0
            && scope.imported_functions.contains(name)
            && (!name.starts_with("trait_mod:<")
                || scopes.iter().any(|scope| scope.foreign_trait_mods))
        {
            return None;
        }
        let own: Vec<FamilyMember> = scope
            .begin_scope_vars
            .multis
            .iter()
            .filter(|(known, _)| known == name)
            .map(|(_, decl)| {
                (
                    decl.clone(),
                    super::begin_scope_subs::visible_at(bound, depth),
                )
            })
            .collect();
        if own.iter().any(|(decl, _)| !is_modelled_member(decl)) {
            return None;
        }
        if !own.is_empty() {
            let has_proto = own
                .iter()
                .any(|(decl, _)| matches!(decl, Stmt::ProtoDecl { .. }));
            members.push(own);
            if has_proto {
                complete = true;
                break;
            }
            continue;
        }
        let plain_sub = scope
            .begin_scope_vars
            .subs
            .iter()
            .any(|(known, _)| known == name);
        // A plain `sub` further out is not derived from: the family has an
        // implicit proto of its own.
        if plain_sub && !members.is_empty() {
            complete = true;
            break;
        }
        // A nearer scope binds the name otherwise (a plain `sub`, a `my &name`,
        // a type or a term): the call is not to the family.
        if plain_sub
            || bound[depth].iter().any(|var| **var == code_var)
            || scope.bound_names().any(|bound_name| bound_name == name)
        {
            return None;
        }
    }
    // Open: a core routine of the name would join it (the loader checks).
    if members.is_empty() {
        return None;
    }
    Some((members.into_iter().rev().flatten().collect(), !complete))
}
