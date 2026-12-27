//! A `state` variable or `once` written in a thunk: the left side of `xx`, the
//! statement after a `gather` or `start` without a block. A thunk is no block,
//! so the variable belongs to the block around it: one variable for all runs
//! of the thunk, which each clone of that block starts over (#24974).

use super::enter_phaser_exprs::first_body_value;
use super::*;
use crate::ast::scope_scan::{is_scope_declaration, opens_own_scope};
use crate::ast::signature_decl::declared_var_read;
use crate::ast::{blockless_start_body, is_blockless_prefix};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};

/// Takes the `state` declarations of a thunk out of it, leaving a read of the
/// variable, or its initialization on the first run, where each was.
struct Lift<'a> {
    counter: &'a mut usize,
    declarations: Vec<Stmt>,
}

impl Lift<'_> {
    // Cost: O(1).
    fn hidden_name(&mut self) -> String {
        *self.counter += 1;
        format!("__mutsu_thunk_state_{}", *self.counter)
    }

    /// Declares `name` as a state variable without a value.
    // Cost: O(1).
    fn declare_hidden(&mut self) -> String {
        let name = self.hidden_name();
        let mut decl = Compiler::first_term_state_decl(name.clone(), &[]);
        if let Stmt::VarDecl {
            expr,
            has_initializer,
            ..
        } = &mut decl
        {
            *expr = Expr::Literal(crate::ast::Literal::NIL);
            *has_initializer = false;
        }
        self.declarations.push(decl);
        name
    }

    /// `$ran++ ?? <read name> !! (name = value)`.
    // Cost: O(n), n = the length of `name`.
    fn on_first_run(&mut self, name: String, value: Expr) -> Expr {
        let ran = self.declare_hidden();
        Expr::Ternary {
            cond: Box::new(Expr::PostfixOp {
                op: TokenKind::PlusPlus,
                expr: Box::new(Expr::Var(ran)),
            }),
            then_expr: Box::new(declared_var_read(&name)),
            else_expr: Box::new(Expr::AssignExpr {
                name,
                expr: Box::new(value),
                is_bind: false,
            }),
        }
    }

    /// Lifts the declaration `decl` and answers what stands in its place.
    // Cost: O(n), n = size of `decl`.
    fn lift(&mut self, mut decl: Stmt) -> Option<Expr> {
        let Stmt::VarDecl {
            name,
            expr,
            type_constraint: None,
            bind: None,
            has_initializer: has_initializer @ true,
            ..
        } = &mut decl
        else {
            let Stmt::VarDecl { name, .. } = &decl else {
                return None;
            };
            let read = declared_var_read(name);
            self.declarations.push(decl);
            return Some(read);
        };
        let name = name.clone();
        if name.starts_with(['@', '%', '&']) || matches!(expr, Expr::Literal(_)) {
            self.declarations.push(decl);
            return Some(declared_var_read(&name));
        }
        // The initializer runs with the thunk, which may never run.
        let value = std::mem::replace(expr, Expr::Literal(crate::ast::Literal::NIL));
        *has_initializer = false;
        self.declarations.push(decl);
        Some(self.on_first_run(name, value))
    }
}

impl VisitMut for Lift<'_> {
    // A body is a block of its own, unless `visit_stmt_mut` enters it.
    fn visit_stmts_mut(&mut self, _body: &mut Vec<Stmt>) {}

    // ast-walkers: allow -- enters the body of a statement modifier only, which
    // the visitor cannot tell from the body of a block
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if is_scope_declaration(stmt) || matches!(stmt, Stmt::Phaser { .. }) {
            return;
        }
        walk_stmt_mut(self, stmt);
        match stmt {
            Stmt::For {
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::While {
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::Given {
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::When {
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::If {
                then_branch: body,
                is_statement_modifier: true,
                ..
            } => body.iter_mut().for_each(|stmt| self.visit_stmt_mut(stmt)),
            _ => {}
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::DoStmt(stmt) = expr
            && matches!(**stmt, Stmt::VarDecl { is_state: true, .. })
        {
            if let Some(read) = self.lift((**stmt).clone()) {
                *expr = read;
            }
            return;
        }
        if let Expr::Once { body } = expr {
            let value = first_body_value(body);
            let name = self.declare_hidden();
            *expr = self.on_first_run(name, value);
            return;
        }
        if blockless_start_body(expr).is_some() {
            if let Expr::Call { args, .. } = expr
                && let Some(Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. }) =
                    args.first_mut()
            {
                body.iter_mut().for_each(|stmt| self.visit_stmt_mut(stmt));
            }
            return;
        }
        if is_blockless_prefix(expr) {
            if let Expr::Try { body, .. } | Expr::Gather(body) = expr {
                body.iter_mut().for_each(|stmt| self.visit_stmt_mut(stmt));
            }
            return;
        }
        if !opens_own_scope(expr) {
            walk_expr_mut(self, expr);
        }
    }

    // A regex code block is a closure of its own.
    fn visit_regex_node_mut(&mut self, _node: &mut crate::regex_tree::RegexNode) {}
}

impl Compiler {
    /// Declares the `state` variables of `thunk` here and answers the thunk
    /// that reads them; `None` if it has none.
    // Cost: O(n), n = size of `thunk`.
    pub(super) fn lift_thunk_state(&mut self, thunk: &Expr) -> Option<Expr> {
        if !super::body_scans::expr_declares_state(thunk) {
            return None;
        }
        let mut thunk = thunk.clone();
        let mut lift = Lift {
            counter: &mut self.tmp_counter,
            declarations: Vec::new(),
        };
        lift.visit_expr_mut(&mut thunk);
        let declarations = lift.declarations;
        if declarations.is_empty() {
            return None;
        }
        for decl in &declarations {
            self.compile_stmt(decl);
        }
        Some(thunk)
    }
}
