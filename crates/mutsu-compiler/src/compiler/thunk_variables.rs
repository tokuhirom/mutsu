//! A variable declared in a thunk: `* + (state $x = 5)`, `(my $x += 5) xx 3`.
//!
//! A WhateverCode and the left side of `xx` are no scopes in Rakudo: the
//! variable belongs to the block around, which can read it, and all
//! repetitions share it. So the declaration is compiled there, and the thunk
//! keeps the initializer. That of a `state` variable runs once for each copy
//! of the block around.

use super::*;
use crate::ast::DoBlockOrigin;
use crate::ast_visit::{VisitMut, walk_expr_mut};

impl Compiler {
    /// Declare the `state` variables of the thunk `body` in the current
    /// scope, and with `with_my` its `my` variables. Returns what the thunk is then compiled from; `None`
    /// when `body` declares none.
    // Cost: O(n), n = size of `body`.
    pub(super) fn declare_thunk_variables(&mut self, body: &Expr, with_my: bool) -> Option<Expr> {
        let mut rest = body.clone();
        let mut moved = ThunkDecls {
            with_my,
            moved: Vec::new(),
        };
        moved.visit_expr_mut(&mut rest);
        if moved.moved.is_empty() {
            return None;
        }
        for decl in &moved.moved {
            self.compile_stmt(decl);
        }
        Some(rest)
    }
}

impl Compiler {
    /// `$(my $x = 5; $x)`: the statements of `body` stand in the scope around,
    /// though they are compiled as a block. Declares their variables there, and
    /// returns what is left of the statements; `None` when nothing is declared.
    // Cost: O(n), n = size of `body`.
    pub(super) fn declare_shared_scope(&mut self, body: &[Stmt]) -> Option<Vec<Stmt>> {
        if !body.iter().any(|stmt| matches!(stmt, Stmt::VarDecl { .. })) {
            return None;
        }
        let mut rest = body.to_vec();
        let mut moved = ThunkDecls {
            with_my: true,
            moved: Vec::new(),
        };
        for stmt in &mut rest {
            if let Some((_, value)) = moved.take(stmt) {
                *stmt = Stmt::Expr(value);
            }
        }
        for decl in &moved.moved {
            self.compile_stmt(decl);
        }
        Some(rest)
    }
}

/// Takes the declarations out of an expression.
struct ThunkDecls {
    with_my: bool,
    moved: Vec<Stmt>,
}

impl ThunkDecls {
    /// Take the declaration `stmt`. Returns the variable, and what stands in
    /// the place of the declaration.
    // Cost: O(1), plus O(n) to copy the declaration, n = its size.
    fn take(&mut self, stmt: &mut Stmt) -> Option<(Expr, Expr)> {
        let Stmt::VarDecl {
            name,
            is_state,
            is_our: false,
            constant: None,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } = stmt
        else {
            return None;
        };
        if name.starts_with('&') || !custom_traits.is_empty() || !(*is_state || self.with_my) {
            return None;
        }
        let once = *is_state;
        let variable = match name.split_at_checked(1) {
            Some(("@", bare)) => Expr::ArrayVar(bare.to_string()),
            Some(("%", bare)) => Expr::HashVar(bare.to_string()),
            _ => Expr::Var(name.clone()),
        };
        let mut decl = stmt.clone();
        let Stmt::VarDecl {
            name,
            expr,
            has_initializer,
            ..
        } = &mut decl
        else {
            return None;
        };
        let value = if std::mem::replace(has_initializer, false) {
            let init = std::mem::replace(expr, Expr::uninitialized(name));
            let assign = |name: &str, value: Expr| Stmt::Assign {
                name: name.to_string(),
                expr: value,
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            };
            let mut body = vec![assign(name, init)];
            let done = once.then(|| {
                let done = format!("__mutsu_state_set_{}", name.replace(['@', '%'], "_"));
                body.push(assign(&done, Expr::Literal(crate::ast::Literal::int(1))));
                self.moved.push(set_marker(stmt, &done));
                done
            });
            body.push(Stmt::Expr(variable.clone()));
            let set = Expr::DoBlock {
                body,
                label: None,
                origin: DoBlockOrigin::Desugar,
            };
            match done {
                Some(done) => Expr::Ternary {
                    cond: Box::new(Expr::Var(done)),
                    then_expr: Box::new(variable.clone()),
                    else_expr: Box::new(set),
                },
                None => set,
            }
        } else {
            variable.clone()
        };
        self.moved.push(decl);
        Some((variable, value))
    }
}

impl ThunkDecls {
    /// `(state $x = 5)++`: the operator needs the variable itself, so the
    /// initializer becomes a statement ahead of it. True when `expr` is that.
    // Cost: O(n), n = size of `expr`.
    fn take_changed_operand(&mut self, expr: &mut Expr) -> bool {
        let (Expr::PostfixOp { op, expr: operand }
        | Expr::Unary {
            op, expr: operand, ..
        }) = expr
        else {
            return false;
        };
        if !matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) {
            return false;
        }
        let mut target = &mut **operand;
        while let Expr::Grouped(inner) = target {
            target = &mut **inner;
        }
        let Expr::DoStmt(decl) = target else {
            return false;
        };
        let Some((variable, value)) = self.take(decl) else {
            return false;
        };
        *target = variable;
        if !matches!(value, Expr::Ternary { .. } | Expr::DoBlock { .. }) {
            return true;
        }
        let changed = std::mem::replace(expr, Expr::Literal(crate::ast::Literal::NIL));
        *expr = Expr::DoBlock {
            body: vec![Stmt::Expr(value), Stmt::Expr(changed)],
            label: None,
            origin: DoBlockOrigin::Desugar,
        };
        true
    }
}

/// The declaration of `name`, a `state` variable beside the one of `decl`: it
/// is true once that one has its initial value.
// Cost: O(n), n = size of `decl`.
fn set_marker(decl: &Stmt, flag_name: &str) -> Stmt {
    let mut flag = decl.clone();
    if let Stmt::VarDecl {
        name,
        expr,
        type_constraint,
        has_initializer,
        ..
    } = &mut flag
    {
        *name = flag_name.to_string();
        *expr = Expr::uninitialized(flag_name);
        *type_constraint = None;
        *has_initializer = false;
    }
    flag
}

impl VisitMut for ThunkDecls {
    /// A block is a scope of its own.
    fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if self.take_changed_operand(expr) {
            return;
        }
        if let Expr::DoStmt(stmt) = expr {
            match &mut **stmt {
                // `state $x += 5`: the declaration, then the assignment.
                Stmt::DeclCompoundGroup(group) => {
                    if let Some(first) = group.first_mut()
                        && self.take(first).is_some()
                    {
                        group.remove(0);
                        if let [
                            Stmt::Assign {
                                name, expr: value, ..
                            },
                        ] = &group[..]
                        {
                            *expr = Expr::AssignExpr {
                                name: name.clone(),
                                expr: Box::new(value.clone()),
                                is_bind: false,
                            };
                        }
                    }
                }
                decl => {
                    if let Some((_, value)) = self.take(decl) {
                        *expr = value;
                    }
                }
            }
            return;
        }
        walk_expr_mut(self, expr);
    }
}
