//! `if f() { … } elsif my $x = g() { … }`: a declaration written in the
//! condition of an `elsif`.

use super::*;
use crate::ast::HashSpelling;
use crate::ast_visit::VisitMut;

/// Takes the variable declarations out of a condition: each leaves its
/// assignment, or its variable when it has no initializer.
#[derive(Default)]
struct TakeDecls {
    declarations: Vec<Stmt>,
}

impl VisitMut for TakeDecls {
    // A block inside the condition has a scope of its own.
    // Cost: O(1).
    fn visit_stmt_mut(&mut self, _stmt: &mut Stmt) {}

    // Cost: O(n), n = nodes of `expr`.
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        crate::ast_visit::walk_expr_mut(self, expr);
        if let Expr::DoStmt(stmt) = expr
            && let Some((declaration, value)) = split_decl(stmt)
        {
            self.declarations.push(declaration);
            *expr = value;
        }
    }
}

/// The declaration `stmt` without its initializer, and what its place
/// evaluates; `None` for anything but a plain `my`.
// Cost: O(n), n = nodes of the declaration.
fn split_decl(stmt: &Stmt) -> Option<(Stmt, Expr)> {
    let Stmt::VarDecl {
        name,
        expr,
        is_state: false,
        is_our: false,
        has_initializer,
        constant: None,
        bind: None,
        marks,
        ..
    } = stmt
    else {
        return None;
    };
    // The value under test of an `orwith` is no variable of the program, and
    // an assignment would itemize it (`orwith (3, 4) -> *@a`).
    if marks.bound || marks.sigilless_decl || crate::with_desugar::is_tmp_name(name) {
        return None;
    }
    if !has_initializer {
        return Some((stmt.clone(), super::expr_feed::declared_variable(name)));
    }
    let value = Expr::AssignExpr {
        name: name.clone(),
        expr: Box::new(expr.clone()),
        is_bind: false,
    };
    let empty = match name.chars().next() {
        Some('@') => Expr::Literal(crate::ast::Literal::empty_array()),
        Some('%') => Expr::Hash(Vec::new(), HashSpelling::Composer),
        _ => Expr::Literal(crate::ast::Literal::NIL),
    };
    let mut declaration = stmt.clone();
    if let Stmt::VarDecl {
        expr,
        has_initializer,
        ..
    } = &mut declaration
    {
        *has_initializer = false;
        *expr = empty;
    }
    Some((declaration, value))
}

/// The `elsif` of an `if`: the one statement of its `else` branch. An `if`
/// written in an `else` block has a line marker before it.
// Cost: O(1).
fn elsif_of(else_branch: &mut [Stmt]) -> Option<(&mut Expr, &mut [Stmt])> {
    match else_branch {
        [
            Stmt::If {
                cond, else_branch, ..
            },
        ] => Some((cond, else_branch)),
        _ => None,
    }
}

impl Compiler {
    /// A variable declared in the condition of an `elsif` belongs to the scope
    /// around the whole `if`, as one of the first condition does, but the
    /// branch that holds the condition is a scope here. Declare it ahead of
    /// the `if`, and leave the assignment. `None` for a statement without
    /// such a declaration.
    // Cost: compile time only, O(n), n = nodes of the conditions; plus those
    // of the whole statement when it is rewritten.
    pub(super) fn hoist_elsif_condition_decls(&mut self, stmt: &Stmt) -> Option<Stmt> {
        let mut rest = match stmt {
            Stmt::If { else_branch, .. } => else_branch.as_slice(),
            _ => return None,
        };
        // Look at copies of the conditions first: only an `if` that needs the
        // rewrite is copied.
        let mut seen = TakeDecls::default();
        while let [
            Stmt::If {
                cond, else_branch, ..
            },
        ] = rest
        {
            seen.visit_expr_mut(&mut cond.clone());
            rest = else_branch;
        }
        if seen.declarations.is_empty() {
            return None;
        }
        for declaration in &seen.declarations {
            self.compile_stmt(declaration);
        }
        let mut rewritten = stmt.clone();
        if let Stmt::If { else_branch, .. } = &mut rewritten {
            let mut take = TakeDecls::default();
            let mut rest = else_branch.as_mut_slice();
            while let Some((cond, deeper)) = elsif_of(rest) {
                take.visit_expr_mut(cond);
                rest = deeper;
            }
        }
        Some(rewritten)
    }
}
