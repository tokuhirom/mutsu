//! Which package declarations of the program compose when the parser closes
//! them (ADR-19959 §2.1, slice 2; #20243).
//!
//! The unit adopts a package the parse composed (ADR-19959 §2.2): its
//! registration does not run again, its methods take the bodies the unit
//! compiled in place and close over the unit's frame. Nothing else of the
//! declaration runs with the unit. So a declaration composes at parse time
//! only when its body is purely declarative: attributes, methods, `does`
//! and line markers, with nothing evaluated at the declaration that could
//! read the unit's lexicals. The compose itself still declines what it
//! cannot resolve at parse time (an unknown parent or role), and such a
//! declaration keeps the unit's run-time registration.

use crate::ast::parsed::ParsedStmt;
use crate::ast::routine_trait::{ParentKind, RoutineTrait};
use crate::ast::{Expr, Stmt};

/// Whether `decl`, a top-level package declaration of the program the parser
/// just closed, composes now (see the module docs).
// Cost: O(b), b = the statements of the declaration's body.
pub(in crate::parser) fn composes_at_parse(decl: &Stmt) -> bool {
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
        // The header's `is Parent` / `does Role` as written, which the
        // lowering folds into the declaration.
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::RoutineTraits(traits) => traits.iter().all(|t| {
                matches!(
                    t,
                    RoutineTrait::Parent {
                        kind: ParentKind::Is | ParentKind::Does,
                        args: None,
                        ..
                    }
                )
            }),
            _ => false,
        },
        Stmt::DoesDecl { args: None, .. } => true,
        Stmt::MethodDecl {
            name_expr: None,
            is_our: false,
            is_my: false,
            is_export: false,
            custom_traits,
            ..
        } => custom_traits.is_empty(),
        Stmt::HasDecl {
            default,
            handles_terms,
            hash_key_type_expr: None,
            where_constraint: None,
            is_default,
            unknown_traits,
            is_our: false,
            is_my: false,
            ..
        } => {
            handles_terms.is_empty()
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
