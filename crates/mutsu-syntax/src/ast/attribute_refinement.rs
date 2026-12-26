//! `has Int $.x where * > 3` declares an attribute of an anonymous subset:
//! `has <anon> $.x` beside `subset <anon> of Int where * > 3`, as `my Int $x
//! where * > 3` does for a variable. The subset is then the type of the
//! attribute everywhere: what an `@.x` or `%.x` accepts as an element, the type
//! object an uninitialized `$.x` holds, and `Attribute.type`.

use super::{Expr, Stmt};
use crate::symbol::Symbol;

/// Give every attribute the type body `body` declares with a `where` clause its
/// subset. `type_params` are the parameters of a role.
///
/// An attribute whose base is such a parameter keeps its clause, which is
/// checked beside the type the role is composed with: no subset can refine a
/// type that is not known yet.
// ast-walkers: allow -- replaces the members of one type body in place, and only
// the statements a declarator list groups belong to it: nested blocks and types
// have their own bodies.
// Cost: O(n * p), n = statements of the body, p = type parameters.
pub(super) fn refine_members(body: &mut [Stmt], type_params: &[String]) {
    for stmt in body {
        match stmt {
            crate::ast::sequence!(members) => refine_members(members, type_params),
            Stmt::HasDecl { .. } => refine(stmt, type_params),
            _ => {}
        }
    }
}

// Cost: O(p), p = type parameters.
fn refine(stmt: &mut Stmt, type_params: &[String]) {
    let Stmt::HasDecl {
        type_constraint,
        type_smiley,
        where_constraint,
        default,
        default_is_seed,
        is_type: None,
        hash_key_type: None,
        sigil,
        ..
    } = stmt
    else {
        return;
    };
    if where_constraint.is_none()
        || type_constraint
            .as_deref()
            .is_some_and(|base| !is_refinable(base, type_params))
    {
        return;
    }
    let predicate = where_constraint.take().map(|clause| *clause);
    let name = crate::parser::mint_anon_subset_name();
    let smiley = type_smiley.take().filter(|smiley| smiley != "_");
    let base_is_explicit = type_constraint.is_some();
    let base = type_constraint
        .replace(name.clone())
        .unwrap_or_else(|| "Any".to_string());
    // An attribute that nothing initializes starts as its type object.
    if matches!(sigil, '$') && (*default_is_seed || default.is_none()) {
        *default = Some(Expr::BareWord(name.clone()));
        *default_is_seed = true;
    }
    let subset = Stmt::SubsetDecl {
        name: Symbol::intern(&name),
        base: smiley.map_or(base.clone(), |smiley| format!("{base}:{smiley}")),
        base_is_explicit,
        predicate,
        version: String::new(),
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        is_my: true,
        decl_id: 0,
        spans: None,
    };
    let attribute = std::mem::replace(stmt, Stmt::SyntheticBlock(Vec::new()));
    *stmt = Stmt::SyntheticBlock(vec![subset, attribute]);
}

/// Whether a subset can refine `base`: not a type parameter or capture, whose
/// type is not known yet, nor a native type or a coercion.
// Cost: O(p + l), p = type parameters, l = length of `base`.
fn is_refinable(base: &str, type_params: &[String]) -> bool {
    let named = |param: &String| {
        let param = param.trim_start_matches(':');
        base.strip_prefix(param)
            .is_some_and(|rest| rest.is_empty() || rest.starts_with([':', '[', '(']))
    };
    !base.starts_with("::")
        && !base.contains('(')
        && !base.starts_with(|c: char| c.is_ascii_lowercase())
        && !type_params.iter().any(named)
}
