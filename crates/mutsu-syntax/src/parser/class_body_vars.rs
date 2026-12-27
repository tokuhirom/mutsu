//! A variable that an expression of a class or role body declares.
//!
//! ```raku
//! class C { if my $x = 5 { }; method m { $x } }
//! class N { my \v = my $x = 1; method m { $x } }
//! ```
//!
//! The variable is the body's own, as one that a whole statement declares: the
//! methods read it. The statements of such a body run apart from each other,
//! so this pass declares the variable in a statement of its own ahead of the
//! expression, which keeps the assignment.

use std::slice;

use crate::ast::{AssignOp, Expr, Stmt, scope_members};
use crate::ast_visit::{VisitMut, walk_expr_mut};

use super::later_vars::{declared_key, split_declaration, stands_ahead};

/// Declare the variables of the expressions of `body` ahead of their
/// statements.
// Cost: O(n), n = size of the expressions that stand in the body itself; O(d * s)
// more for d declarations found among s statements.
pub(super) fn declare_ahead(body: &mut Vec<Stmt>) {
    let mut at = 0;
    while at < body.len() {
        let mut found = Found::default();
        found.visit_stmt_mut(&mut body[at]);
        let mut ahead = found.0;
        ahead.retain(|decl| !declared(&body[..at], decl));
        let count = ahead.len();
        body.splice(at..at, ahead);
        at += count + 1;
    }
}

/// Whether a statement of `body` declares the variable that `decl` does.
// Cost: O(s), s = statements of the body.
fn declared(body: &[Stmt], decl: &Stmt) -> bool {
    let key = scope_members(slice::from_ref(decl)).find_map(declared_key);
    scope_members(body).any(|stmt| key.is_some() && declared_key(stmt) == key)
}

/// The declarations taken out of the expressions that belong to the scope of
/// the body: neither those of a block or a routine, nor those of an inner
/// block's statements.
#[derive(Default)]
struct Found(Vec<Stmt>);

impl Found {
    // Cost: O(n), n = size of the statements outside their own scopes.
    fn visit_all(&mut self, body: &mut [Stmt]) {
        for stmt in body {
            self.visit_stmt_mut(stmt);
        }
    }

    /// Take what `stmt`, the statement that an expression holds, declares.
    // Cost: O(d * s), d = its declarations, s = statements it was lowered to.
    fn take(&mut self, stmt: &mut Stmt) {
        let names: Vec<String> = scope_members(slice::from_ref(stmt))
            .filter(|decl| stands_ahead(decl))
            .filter_map(declared_key)
            .collect();
        for name in names {
            self.0.extend(split_declaration(stmt, &name));
        }
    }
}

impl VisitMut for Found {
    // Cost: O(n), n = size of the statement outside its own scopes.
    // ast-walkers: allow -- enters only what belongs to the scope the statement stands in; any other construct has a scope of its own
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            crate::ast::sequence!(inner) => self.visit_all(inner),
            // A condition, a topic or a list belongs to the scope the
            // statement stands in, and so does what a statement modifier
            // stands after.
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                is_statement_modifier,
                ..
            } => {
                self.visit_expr_mut(cond);
                if *is_statement_modifier {
                    self.visit_all(then_branch);
                }
                if crate::ast::is_chain_clause(else_branch) {
                    self.visit_all(else_branch);
                }
            }
            Stmt::While {
                cond: operand,
                body,
                is_statement_modifier,
                ..
            }
            | Stmt::When {
                cond: operand,
                body,
                is_statement_modifier,
            }
            | Stmt::For {
                iterable: operand,
                body,
                is_statement_modifier,
                ..
            }
            | Stmt::Given {
                topic: operand,
                body,
                is_statement_modifier,
                ..
            } => {
                self.visit_expr_mut(operand);
                if *is_statement_modifier {
                    self.visit_all(body);
                }
            }
            Stmt::Loop {
                init: Some(init), ..
            } => {
                self.take(init);
                self.visit_stmt_mut(init);
            }
            // `my $v = my $x = 1`: the initializer declares.
            Stmt::VarDecl {
                expr,
                constant: None,
                ..
            }
            | Stmt::Assign { expr, .. }
            | Stmt::Expr(expr) => self.visit_expr_mut(expr),
            Stmt::Say(args) | Stmt::Put(args) | Stmt::Print(args) | Stmt::Note(args) => {
                for arg in args {
                    self.visit_expr_mut(arg);
                }
            }
            Stmt::Call { .. } => crate::ast_visit::walk_stmt_mut(self, stmt),
            _ => {}
        }
    }

    // Cost: O(n), n = size of the expression outside its own scopes.
    // ast-walkers: allow -- stops at the expressions with a scope of their own and rewrites declarations; the rest goes to `walk_expr_mut`
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            _ if crate::ast::begin_expr_decls::own_scope(expr) => return,
            // `try my $x = 5`; the statements of a block start with a line.
            Expr::Try { body, .. } | Expr::Gather(body) => {
                if matches!(body.as_slice(), [Stmt::Expr(_)]) {
                    self.visit_all(body);
                }
                return;
            }
            Expr::DoStmt(stmt) => {
                self.take(stmt);
                self.visit_stmt_mut(stmt);
                let value = match stmt.as_mut() {
                    Stmt::Assign {
                        name,
                        expr: value,
                        op: op @ (AssignOp::Assign | AssignOp::Bind),
                        target_is_sigilless: false,
                    } => Expr::AssignExpr {
                        name: std::mem::take(name),
                        expr: Box::new(std::mem::replace(value, Expr::Whatever)),
                        is_bind: matches!(op, AssignOp::Bind),
                    },
                    Stmt::Expr(value) => std::mem::replace(value, Expr::Whatever),
                    _ => return,
                };
                *expr = value;
                return;
            }
            _ => {}
        }
        walk_expr_mut(self, expr);
    }
}
