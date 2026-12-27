//! The variables a heredoc body declares behind the block it starts in.
//!
//! ```raku
//! my $got = do { qq:to/END/ };
//!     $v.fmt(my $fmt = '<%d>')
//!     END
//! say $fmt;
//! ```
//!
//! The body runs where the heredoc starts, but rakudo compiles it where it is
//! written: `$fmt` belongs to the scope open there. This pass moves such a
//! declaration in front of the statement of that scope and leaves the
//! assignment in the body.

use crate::ast::parsed::ParsedStmt;
use crate::ast::{Expr, Literal, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut};
use std::cell::RefCell;

thread_local! {
    /// Whether the unit has a heredoc this pass is for.
    static DECLARES: RefCell<bool> = const { RefCell::new(false) };
}

/// Forgets the unit before.
// Cost: O(1).
pub(in crate::parser) fn clear() {
    DECLARES.with(|declares| declares.replace(false));
}

/// The per-unit state of this module, for [`super::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut super::unit_state::SuspendedUnit) {
    unit.take(&DECLARES, false);
}

/// The declaration of a variable with a `:=` as the parser reads it, or `stmt`.
// Cost: O(1).
fn declaration(stmt: &Stmt) -> &Stmt {
    match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::BindDecl(inner) => inner,
            _ => stmt,
        },
        _ => stmt,
    }
}

/// Whether `stmt` declares a `my` variable that the heredoc's own scope gets.
// Cost: O(1).
fn is_my(stmt: &Stmt) -> bool {
    matches!(
        declaration(stmt),
        Stmt::VarDecl {
            is_state: false,
            is_our: false,
            constant: None,
            anonymous: false,
            ..
        }
    )
}

/// Finds a declaration outside of the blocks of a heredoc body.
struct Declaration(bool);

impl<'ast> Visit<'ast> for Declaration {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::DoStmt(stmt) if is_my(stmt) => self.0 = true,
            _ => walk_expr(self, expr),
        }
    }

    fn visit_stmts(&mut self, _block: &'ast [Stmt]) {}
}

/// Notes the heredoc with the code `body` that starts in `closes` blocks which
/// close on its line.
// Cost: O(1) when it starts in none, else O(n), n = size of `body`.
pub(in crate::parser) fn note_body(closes: u32, body: Option<&Expr>) {
    let Some(body) = body.filter(|_| closes > 0) else {
        return;
    };
    let mut declaration = Declaration(false);
    declaration.visit_expr(body);
    if declaration.0 {
        DECLARES.with(|declares| declares.replace(true));
    }
}

/// Moves the declarations in the heredoc bodies of the top-level statement
/// `stmt` to the scopes the bodies are written in.
// Cost: O(1) in a unit without such a body, else O(n), n = size of `stmt`.
pub(in crate::parser) fn hoist(stmt: &mut Stmt) {
    if !DECLARES.with(|declares| *declares.borrow()) {
        return;
    }
    let mut hoist = Hoist {
        scopes: vec![Vec::new()],
    };
    hoist.visit_stmt_mut(stmt);
    let mut group = hoist.scopes.pop().unwrap_or_default();
    if !group.is_empty() {
        group.push(std::mem::replace(stmt, Stmt::SyntheticBlock(Vec::new())));
        *stmt = Stmt::SyntheticBlock(group);
    }
}

struct Hoist {
    /// The declarations to put in front of the statement being visited, for
    /// each open scope, outermost first.
    scopes: Vec<Vec<Stmt>>,
}

impl VisitMut for Hoist {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        for mut stmt in std::mem::take(body) {
            self.scopes.push(Vec::new());
            self.visit_stmt_mut(&mut stmt);
            body.append(&mut self.scopes.pop().unwrap_or_default());
            body.push(stmt);
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        walk_expr_mut(self, expr);
        if let Expr::HeredocInterpolation(_, closes @ 1.., Some(body)) = expr {
            let mut moved = Vec::new();
            TakeDeclarations(&mut moved).visit_expr_mut(body);
            let innermost = self.scopes.len().saturating_sub(1);
            let written_in = innermost.saturating_sub(*closes as usize);
            if let Some(scope) = self.scopes.get_mut(written_in) {
                scope.append(&mut moved);
            }
        }
    }
}

/// Turns each declaration in a heredoc body, outside of its blocks, into the
/// assignment of its initializer.
struct TakeDeclarations<'a>(&'a mut Vec<Stmt>);

impl VisitMut for TakeDeclarations<'_> {
    fn visit_stmts_mut(&mut self, _block: &mut Vec<Stmt>) {}

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::DoStmt(stmt) = expr
            && is_my(stmt)
        {
            let is_bind = matches!(**stmt, Stmt::Ast(_));
            let mut declaration = declaration(stmt).clone();
            if let Stmt::VarDecl {
                name,
                expr: value,
                has_initializer,
                bind,
                ..
            } = &mut declaration
            {
                let empty = match name.chars().next() {
                    Some('@') => Expr::Literal(Literal::empty_array()),
                    Some('%') => Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer),
                    _ => Expr::Literal(Literal::NIL),
                };
                let value = std::mem::replace(value, empty);
                let is_bind = bind.take().is_some() || is_bind;
                *expr = if std::mem::replace(has_initializer, false) || is_bind {
                    Expr::AssignExpr {
                        name: name.clone(),
                        expr: Box::new(value),
                        is_bind,
                    }
                } else {
                    match name.split_at(name.chars().next().map_or(0, char::len_utf8)) {
                        ("@", bare) => Expr::ArrayVar(bare.to_string()),
                        ("%", bare) => Expr::HashVar(bare.to_string()),
                        ("&", bare) => Expr::CodeVar(bare.to_string()),
                        _ => Expr::Var(name.clone()),
                    }
                };
            }
            self.0.push(declaration);
        }
        walk_expr_mut(self, expr);
    }
}
