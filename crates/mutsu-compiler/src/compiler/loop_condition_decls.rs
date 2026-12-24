//! `while (my $n)++ < 3 { … }`: a declaration written in a loop's condition.

use super::*;

impl Compiler {
    /// A variable declared in the condition or the step of a loop belongs to
    /// the scope around the loop and is made once, on entry to that scope.
    /// Both parts run again on every pass, so an uninitialized declaration
    /// left inside them would reset the variable each time. Declare such
    /// variables ahead of the loop and name them in its header. A declaration
    /// with an initializer (`while my $x = f()`) assigns on every pass and
    /// stays where it is.
    // Cost: compile time only, O(n), n = nodes of the loop's header.
    pub(super) fn hoist_loop_condition_decls(&mut self, stmt: &Stmt) -> Option<Stmt> {
        use crate::ast_visit::VisitMut;
        struct Hoist {
            declarations: Vec<Stmt>,
        }
        impl VisitMut for Hoist {
            // A block inside the header has a scope of its own.
            fn visit_stmt_mut(&mut self, _stmt: &mut Stmt) {}
            fn visit_expr_mut(&mut self, expr: &mut Expr) {
                if let Expr::DoStmt(stmt) = expr
                    && let Stmt::VarDecl {
                        name,
                        is_state: false,
                        is_our: false,
                        has_initializer: false,
                        constant: None,
                        bind: None,
                        ..
                    } = stmt.as_ref()
                {
                    let variable = super::expr_feed::declared_variable(name);
                    self.declarations.push((**stmt).clone());
                    *expr = variable;
                    return;
                }
                crate::ast_visit::walk_expr_mut(self, expr);
            }
        }
        if !matches!(stmt, Stmt::While { .. } | Stmt::Loop { .. }) {
            return None;
        }
        let mut hoist = Hoist {
            declarations: Vec::new(),
        };
        let header: Vec<&Expr> = match stmt {
            Stmt::While { cond, .. } => vec![cond],
            Stmt::Loop { cond, step, .. } => cond.iter().chain(step).collect(),
            _ => return None,
        };
        // Look at copies of the header first: the body is copied only for a
        // loop that needs the rewrite.
        for expr in header {
            hoist.visit_expr_mut(&mut expr.clone());
        }
        if hoist.declarations.is_empty() {
            return None;
        }
        for declaration in std::mem::take(&mut hoist.declarations) {
            self.compile_stmt(&declaration);
        }
        let mut rewritten = stmt.clone();
        match &mut rewritten {
            Stmt::While { cond, .. } => hoist.visit_expr_mut(cond),
            Stmt::Loop { cond, step, .. } => {
                for expr in cond.iter_mut().chain(step) {
                    hoist.visit_expr_mut(expr);
                }
            }
            _ => {}
        }
        Some(rewritten)
    }
}
