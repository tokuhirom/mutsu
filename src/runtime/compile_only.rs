//! What `-c` keeps of a unit.
//!
//! A syntax check runs what happens at compile time and nothing else: the
//! BEGIN prologue (which the caller keeps as a whole), the CHECK phasers, and
//! the declarations their code may use. The statements of the mainline and of
//! package bodies never run, so a variable is declared without its value.

use crate::ast::{Expr, Literal, PhaserKind, Stmt};
use crate::value::{Value, ValueMap};

/// The label of the block a lifted CHECK phaser becomes
/// (`begin_prologue::nested::phasers::check_label`).
const CHECK_LABEL: &str = "__mutsu_check_phaser__";

/// The compile-time part of `stmts`, a scope's statements after its BEGIN
/// prologue.
// Cost: O(n), n = the statements of the scope and of the packages in it.
pub(crate) fn compile_time_rest(stmts: Vec<Stmt>) -> Vec<Stmt> {
    stmts.into_iter().filter_map(compile_time_part).collect()
}

/// The declaration `class` without the statements its body runs: what a copy of
/// it that only declares the type is made of.
// Cost: O(n), n = the statements of the body.
// ast-walkers: allow -- the class half of `compile_time_part`.
pub(crate) fn declaration_only(mut class: Stmt) -> Stmt {
    if let Stmt::ClassDecl { body, .. } = &mut class {
        *body = std::mem::take(body)
            .into_iter()
            .filter_map(class_body_part)
            .collect();
    }
    class
}

// Cost: O(n), n = the statements of a package body; O(1) for the rest.
// ast-walkers: allow -- it rewrites a declaration spine by what each statement
// is; an unknown statement is dropped, which is the point.
fn compile_time_part(mut stmt: Stmt) -> Option<Stmt> {
    match &mut stmt {
        Stmt::Package { body, .. } | Stmt::PackageRuntimeBody { body, .. } => {
            *body = compile_time_rest(std::mem::take(body));
            Some(stmt)
        }
        // A CHECK phaser of a nested block, lifted to the unit as the value
        // of a variable.
        Stmt::VarDecl { expr, .. } | Stmt::Assign { expr, .. } | Stmt::Expr(expr)
            if is_check_value(expr) =>
        {
            Some(stmt)
        }
        Stmt::ClassDecl { .. } => Some(declaration_only(stmt)),
        Stmt::VarDecl {
            name,
            expr,
            type_constraint,
            where_constraint,
            has_initializer,
            constant: None,
            bind,
            is_our,
            ..
        } => {
            if *is_our && type_constraint.is_some() {
                // The parse created the package's typed variable already.
                return None;
            }
            if *has_initializer || bind.is_some() || !matches!(expr, Expr::Literal(_)) {
                *expr = Expr::Literal(match name.as_bytes().first() {
                    Some(b'@') => Literal::empty_array(),
                    Some(b'%') => Literal::from(Value::hash(ValueMap::default())),
                    _ => Literal::NIL,
                });
                // `my Int:D $x = 5` has no default to hold.
                *type_constraint = None;
                *where_constraint = None;
                *has_initializer = false;
                *bind = None;
            }
            Some(stmt)
        }
        Stmt::Phaser {
            kind: PhaserKind::Check,
            ..
        }
        | Stmt::SubDecl { .. }
        | Stmt::ProtoDecl { .. }
        | Stmt::RoleDecl { .. }
        | Stmt::EnumDecl { .. }
        | Stmt::SubsetDecl { .. }
        | Stmt::RunCheckCode
        | Stmt::VarDecl {
            constant: Some(_), ..
        } => Some(stmt),
        _ => None,
    }
}

/// What stays of a statement of a class body: its declarations, whose
/// variables hold no value yet, but none of the statements that run.
// Cost: O(n), n = the statements nested packages hold.
// ast-walkers: allow -- the class-body half of `compile_time_part`.
fn class_body_part(stmt: Stmt) -> Option<Stmt> {
    match stmt {
        Stmt::VarDecl { .. } | Stmt::Package { .. } | Stmt::ClassDecl { .. } => {
            compile_time_part(stmt)
        }
        Stmt::Say(_)
        | Stmt::Print(_)
        | Stmt::Put(_)
        | Stmt::Note(_)
        | Stmt::Assign { .. }
        | Stmt::If { .. }
        | Stmt::For { .. }
        | Stmt::While { .. }
        | Stmt::Loop { .. }
        | Stmt::Given { .. }
        | Stmt::Block(_)
        | Stmt::Call { .. }
        | Stmt::Die(_) => None,
        // A declaration in term position is a `DoStmt`.
        Stmt::Expr(expr) if !is_check_value(&expr) && !matches!(expr, Expr::DoStmt(_)) => None,
        other => Some(other),
    }
}

/// Whether `expr` is the value of a lifted CHECK phaser.
// Cost: O(1).
fn is_check_value(expr: &Expr) -> bool {
    matches!(expr, Expr::DoBlock { label: Some(label), .. } if label == CHECK_LABEL)
}
