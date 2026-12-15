//! The plain `my` variables a blockless `BEGIN` declares inside the expressions
//! of its statement (`BEGIN %*ENV<X> = (my $f = -> { 42 })()`), which rakudo
//! declares in the unit as it does a `BEGIN my $x = EXPR` (#20166).

use super::{Expr, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut};

/// The one statement of `body`, the body of a blockless `BEGIN`, when it is
/// not itself a declaration (that shape is `BEGIN my $x = EXPR`'s).
// Cost: O(n), n = statements of `body`.
pub(crate) fn sole_statement(body: &[Stmt]) -> Option<&Stmt> {
    let mut statements = body
        .iter()
        .filter(|stmt| !matches!(stmt, Stmt::SetLine(..)));
    match (statements.next(), statements.next()) {
        (Some(Stmt::VarDecl { .. }), _) => None,
        (Some(Stmt::Ast(node)), _)
            if matches!(node.as_ref(), super::parsed::ParsedStmt::SignatureDecl(_)) =>
        {
            None
        }
        (Some(stmt), None) => Some(stmt),
        _ => None,
    }
}

/// The declarations of the plain `my` variables that `body`, the body of a
/// blockless `BEGIN`, declares inside the expressions of its one statement,
/// outside any closure or block: what it declares into the unit. `None`
/// when it declares nothing there, or declares something these do not cover
/// (a typed, `state`, `our`, dynamic, bound or constant declaration, a
/// code variable or group, a declaration in a block of a nested
/// statement, or the same name twice). A declaration in a closure is that
/// closure's own and is not looked at.
// Cost: O(n), n = size of `body`.
pub(crate) fn expression_declared_vars(body: &[Stmt]) -> Option<Vec<&Stmt>> {
    let stmt = sole_statement(body)?;
    let mut finder = ExprDecls::default();
    walk_stmt(&mut finder, stmt);
    if finder.unsupported || finder.decls.is_empty() {
        return None;
    }
    let mut names: Vec<&str> = finder
        .decls
        .iter()
        .filter_map(|decl| decl_name(decl))
        .collect();
    names.sort_unstable();
    let count = names.len();
    names.dedup();
    (names.len() == count).then_some(finder.decls)
}

/// The name of `decl`, a declaration [`expression_declared_vars`] gave.
// Cost: O(1).
pub(crate) fn decl_name(decl: &Stmt) -> Option<&str> {
    match decl {
        Stmt::VarDecl { name, .. } => Some(name),
        _ => None,
    }
}

/// Whether `decl` is a plain untyped `my` scalar, array or hash declaration.
// Cost: O(1).
fn plain_scalar_decl(decl: &Stmt) -> bool {
    matches!(
        decl,
        Stmt::VarDecl {
            name,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            custom_traits,
            constant: None,
            bind: None,
            marks,
            where_constraint: None,
            anonymous: false,
            ..
        } if name
            .strip_prefix(['@', '%'])
            .unwrap_or(name)
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
            && custom_traits.is_empty()
            && marks.is_plain()
    )
}

/// Whether `expr` starts a scope of its own: what it declares is not the
/// unit's.
// Cost: O(1).
fn own_scope(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::WhateverCurry(..)
            | Expr::DoBlock { .. }
    )
}

#[derive(Default)]
struct ExprDecls<'ast> {
    decls: Vec<&'ast Stmt>,
    unsupported: bool,
    /// How many statements nested in the `BEGIN`'s statement (a block's) the
    /// walk is inside: a declaration there is the block's.
    nested: usize,
}

impl<'ast> Visit<'ast> for ExprDecls<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.unsupported {
            return;
        }
        if matches!(stmt, Stmt::VarDecl { .. }) {
            self.unsupported = true;
            return;
        }
        self.nested += 1;
        walk_stmt(self, stmt);
        self.nested -= 1;
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.unsupported || own_scope(expr) {
            return;
        }
        if let Expr::DoStmt(stmt) = expr
            && let decl @ Stmt::VarDecl { .. } = stmt.as_ref()
        {
            if self.nested > 0 || !plain_scalar_decl(decl) {
                self.unsupported = true;
                return;
            }
            self.decls.push(decl);
            walk_stmt(self, decl);
            return;
        }
        walk_expr(self, expr);
    }
}

/// Rewrites, in the lowered body of such a `BEGIN`, each declaration of one
/// of `declares` that stands in an expression of its statement
/// (`(my $f = EXPR)`) into an assignment to `run_name` of it (`($f = EXPR)`),
/// or a read of it when it has no initializer, so the run assigns the unit
/// variable the loader declared for it. Whether it rewrote each of them
/// exactly once and left no other declaration of them.
// Cost: O(n), n = size of `body`.
pub(crate) fn declarations_as_assignments(
    body: &mut [Stmt],
    declares: &[String],
    run_name: &dyn Fn(&str) -> String,
) -> bool {
    let mut rewrite = Rewrite {
        declares,
        run_name,
        done: Vec::new(),
        stray: false,
    };
    for stmt in body.iter_mut() {
        walk_stmt_mut(&mut rewrite, stmt);
    }
    let mut done = rewrite.done;
    done.sort_unstable();
    let count = done.len();
    done.dedup();
    !rewrite.stray && count == declares.len() && done.len() == count
}

struct Rewrite<'a> {
    declares: &'a [String],
    run_name: &'a dyn Fn(&str) -> String,
    done: Vec<String>,
    /// A declaration of one of `declares` somewhere this does not rewrite.
    stray: bool,
}

impl VisitMut for Rewrite<'_> {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::VarDecl { name, .. } = stmt
            && self.declares.contains(name)
        {
            self.stray = true;
            return;
        }
        walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if own_scope(expr) {
            return;
        }
        if let Expr::DoStmt(stmt) = expr
            && let Stmt::VarDecl {
                name,
                expr: init,
                has_initializer,
                ..
            } = stmt.as_mut()
            && self.declares.contains(name)
        {
            let declared = name.clone();
            let run = (self.run_name)(&declared);
            let mut init = std::mem::replace(init, Expr::Literal(super::Literal::NIL));
            walk_expr_mut(self, &mut init);
            *expr = if *has_initializer {
                Expr::AssignExpr {
                    name: run,
                    expr: Box::new(init),
                    is_bind: false,
                }
            } else {
                match run.as_bytes().first() {
                    Some(b'@') => Expr::ArrayVar(run[1..].to_string()),
                    Some(b'%') => Expr::HashVar(run[1..].to_string()),
                    _ => Expr::Var(run),
                }
            };
            self.done.push(declared);
            return;
        }
        walk_expr_mut(self, expr);
    }
}
