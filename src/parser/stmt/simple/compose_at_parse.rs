//! Which package declarations of the program compose when the parser closes
//! them (ADR-19959 §2.1, slice 2; #20243).
//!
//! The unit adopts a package the parse composed (ADR-19959 §2.2): its
//! registration does not run again, its methods take the bodies the unit
//! compiled in place and close over the unit's frame. Nothing else of the
//! declaration runs with the unit. So a declaration composes at parse time
//! only when its body is purely declarative: attributes, methods and line
//! markers, with nothing evaluated at the declaration that could
//! read the unit's lexicals. The compose itself still declines what it
//! cannot resolve at parse time (an unknown parent or role), and such a
//! declaration keeps the unit's run-time registration.

use crate::ast::parsed::ParsedStmt;
use crate::ast::routine_trait::{ParentKind, RoutineTrait};
use crate::ast::{Expr, ParamDef, Stmt};

/// Whether `decl`, a top-level package declaration of the program the parser
/// just closed, composes now (see the module docs).
// Cost: O(b), b = the statements of the declaration's body.
pub(in crate::parser) fn composes_at_parse(decl: &Stmt) -> bool {
    // An effect the prologue runs (a `BEGIN` it kept, an `augment`) would run
    // after the compose, which rakudo runs before it.
    if super::begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get) {
        return false;
    }
    let Stmt::ClassDecl {
        name_expr: None,
        is_lexical: false,
        is_unit: false,
        is_native: false,
        repr: None,
        custom_traits,
        export_tags: None,
        body,
        ..
    } = decl
    else {
        return false;
    };
    custom_traits.is_empty() && body.iter().all(is_declarative)
}

/// Whether `stmt`, a statement of a package body, only declares: the unit's
/// adoption leaves nothing of it to run.
// Cost: O(1).
fn is_declarative(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::SetLine(..) => true,
        // The header's `is Parent` as written, which the lowering folds into
        // the declaration. A `does` keeps the run-time registration: a core
        // role's default methods (`Iterator`'s) come from a prelude the unit
        // declares after the parse (`inject_iterator_role_prelude`).
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::RoutineTraits(traits) => traits.iter().all(|t| {
                matches!(
                    t,
                    RoutineTrait::Parent {
                        kind: ParentKind::Is,
                        args: None,
                        ..
                    }
                )
            }),
            _ => false,
        },
        Stmt::MethodDecl {
            name_expr: None,
            is_our: false,
            is_my: false,
            is_export: false,
            custom_traits,
            param_defs,
            return_type,
            ..
        } => {
            custom_traits.is_empty()
                && params_resolve(param_defs)
                && return_type.as_deref().is_none_or(type_resolves)
        }
        Stmt::HasDecl {
            default,
            handles_terms,
            hash_key_type_expr: None,
            where_constraint: None,
            is_default,
            unknown_traits,
            is_our: false,
            is_my: false,
            type_constraint,
            hash_key_type,
            is_type,
            ..
        } => {
            handles_terms.is_empty()
                && type_constraint.as_deref().is_none_or(type_resolves)
                && hash_key_type.as_deref().is_none_or(type_resolves)
                && is_type.as_deref().is_none_or(type_resolves)
                && unknown_traits.is_empty()
                && default.as_ref().is_none_or(is_constant)
                && is_default.as_ref().is_none_or(is_constant)
        }
        _ => false,
    }
}

/// Whether `expr`, an attribute's default, is a literal: one that reads
/// nothing of the unit, so the parse-time compose evaluates it the same.
// Cost: O(1).
fn is_constant(expr: &Expr) -> bool {
    matches!(expr, Expr::Literal(_))
}

/// Whether every parameter of a signature names only types the parse-time
/// compose resolves the way the unit would, and has no default or `where`
/// the binder would evaluate against the parse-time environment.
// Cost: O(p), p = the parameters, nested signatures included.
fn params_resolve(params: &[ParamDef]) -> bool {
    params.iter().all(|param| {
        param.type_constraint.as_deref().is_none_or(type_resolves)
            && param.default.as_ref().is_none_or(is_constant)
            && param.where_constraint.is_none()
            && param.sub_signature.as_deref().is_none_or(params_resolve)
            && param
                .outer_sub_signature
                .as_deref()
                .is_none_or(params_resolve)
            && param
                .code_signature
                .as_ref()
                .is_none_or(|(params, returns)| {
                    params_resolve(params) && returns.as_deref().is_none_or(type_resolves)
                })
    })
}

/// Whether `name`, a type as a declaration writes it, means at parse time
/// what it means in the unit: a core type, or a package the parse already
/// composed. A type the unit declares otherwise (a `constant` alias, a
/// lexical class, a package it registers at run time) is not known yet.
// Cost: O(n), n = the length of `name`.
fn type_resolves(name: &str) -> bool {
    let name = name
        .strip_suffix(":D")
        .or_else(|| name.strip_suffix(":U"))
        .or_else(|| name.strip_suffix(":_"))
        .unwrap_or(name);
    // A coercion type `Target(Source)`.
    if let Some((target, source)) = name.strip_suffix(')').and_then(|n| n.split_once('(')) {
        return type_resolves(target) && (source.is_empty() || type_resolves(source));
    }
    if name.contains(['[', '{', ' ']) {
        return false;
    }
    crate::known_types::is_known_type_constraint(name)
        || crate::compile_time_loader::composed_package(name)
        || crate::parser::statement_package_name().is_some_and(|package| {
            crate::compile_time_loader::composed_package(&format!("{package}::{name}"))
        })
}
