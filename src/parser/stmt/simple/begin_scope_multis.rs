//! The `multi` families a parse-time `BEGIN` nested in a block or a routine
//! of the program reaches by name (ADR-20414, #20166).
//!
//! A `multi` candidate or a `proto` of such a scope is lexical to it, as on
//! rakudo: a call by the name dispatches over the family the innermost scope
//! binding the name sees. With no `proto` of its own, a scope's candidates
//! join the family of the next scope out that declares candidates of the
//! name, up to one that declares a `proto` (rakudo derives the scope's
//! implicit proto from the outer one). The loader installs the whole family
//! for the `BEGIN`'s run only, as it does a scope's plain `sub`
//! (`scope_subs_snapshot`), and takes it out again after the run.
//!
//! A family whose candidates would reach past the scopes inside the unit's
//! top level (to a routine of the top level, an import, or a core routine)
//! is not modelled here: a `BEGIN` calling it keeps its prologue position.

use super::*;

/// The name `stmt` adds to the routine family of the scope that declares it:
/// a plain `my` `multi` candidate, or a `proto` of a routine that is not
/// `our`. `None` for anything else.
// Cost: O(1).
pub(super) fn lexical_family_member(stmt: &Stmt) -> Option<String> {
    match stmt {
        Stmt::SubDecl {
            name,
            name_expr: None,
            multi: true,
            scope: crate::ast::SubScope::My | crate::ast::SubScope::WrittenMy,
            ..
        } => Some(name.resolve().to_string()),
        Stmt::ProtoDecl {
            name,
            is_method: false,
            is_our: false,
            is_hoisted_copy: false,
            ..
        } => Some(name.resolve().to_string()),
        _ => None,
    }
}

/// One member of a routine family: its declaration, and the variables of the
/// scopes around the `BEGIN` it sees as the `BEGIN` does
/// ([`super::begin_scope_vars::visible_at`]).
pub(crate) type FamilyMember = (Stmt, Vec<String>);

/// A routine family by name, with whether it is open (see
/// [`scope_multis_snapshot`]).
pub(crate) type ScopeFamily = (String, Vec<FamilyMember>, bool);

/// The routine families the scopes inside the unit's top level declare at
/// the parse position, by name, each the family a call by that name from the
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
        for scope in scopes.iter().skip(1) {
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
    for depth in (1..scopes.len()).rev() {
        let scope = &scopes[depth];
        let own: Vec<FamilyMember> = scope
            .begin_scope_vars
            .multis
            .iter()
            .filter(|(known, _)| known == name)
            .map(|(_, decl)| {
                (
                    decl.clone(),
                    super::begin_scope_vars::visible_at(bound, depth),
                )
            })
            .collect();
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
    // Candidates the unit's top level, an import or the setting provide too
    // would join the family; they are not modelled here.
    if members.is_empty()
        || (!complete
            && (scopes[0].bound_names().any(|bound_name| bound_name == name)
                || bound[0].iter().any(|var| **var == code_var)))
    {
        return None;
    }
    Some((members.into_iter().rev().flatten().collect(), !complete))
}
