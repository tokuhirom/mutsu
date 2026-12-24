//! What `-c` keeps of a unit.
//!
//! A syntax check runs what happens at compile time and nothing else: the
//! BEGIN prologue (which the caller keeps as a whole), the CHECK phasers, and
//! the declarations their code may use. The statements of the mainline and of
//! package bodies never run, so a variable is declared without its value.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::value::Value;

/// The compile-time part of `stmts`, a scope's statements after its BEGIN
/// prologue.
// Cost: O(n), n = the statements of the scope and of the packages in it.
pub(crate) fn compile_time_rest(stmts: Vec<Stmt>) -> Vec<Stmt> {
    stmts.into_iter().filter_map(compile_time_part).collect()
}

// Cost: O(n), n = the statements of a package body; O(1) for the rest.
fn compile_time_part(mut stmt: Stmt) -> Option<Stmt> {
    match &mut stmt {
        Stmt::Package { body, .. } => {
            *body = compile_time_rest(std::mem::take(body));
            Some(stmt)
        }
        Stmt::VarDecl {
            name,
            expr,
            type_constraint,
            where_constraint,
            has_initializer,
            constant: None,
            bind,
            ..
        } => {
            if *has_initializer {
                *expr = Expr::Literal(if name.starts_with('@') {
                    Value::real_array(Vec::new())
                } else if name.starts_with('%') {
                    Value::hash(Default::default())
                } else {
                    Value::NIL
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
        | Stmt::ClassDecl { .. }
        | Stmt::RoleDecl { .. }
        | Stmt::EnumDecl { .. }
        | Stmt::SubsetDecl { .. }
        | Stmt::RunCheckCode => Some(stmt),
        _ => None,
    }
}
