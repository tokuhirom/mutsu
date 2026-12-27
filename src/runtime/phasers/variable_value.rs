//! An `INIT` or `CHECK` term whose value is a variable of the unit.
//!
//! The phaser runs before the unit's statements, but what it answers is the
//! variable's container, not the value it had then: `my $s = 42; say INIT $s`
//! says 42 in rakudo, which reads the container where the term stands
//! (#24992). A variable of an inner scope is another one at each entry, so the
//! phaser keeps the value of the one it saw.

use crate::ast::{DoBlockOrigin, Expr, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut, walk_param, walk_stmt, walk_stmt_mut};
use std::collections::HashMap;

/// Put the variable where such a term stands, ahead of which the phaser's
/// other statements still run early.
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn settle(stmts: &mut [Stmt]) {
    let mut wanted = Wanted::default();
    for stmt in stmts.iter() {
        wanted.visit_stmt(stmt);
    }
    if wanted.names.is_empty() {
        return;
    }
    let mut declared = Declared {
        times: wanted.names,
    };
    for stmt in stmts.iter() {
        declared.visit_stmt(stmt);
    }
    // One declaration in the whole unit, and that at its level: nothing
    // between it and the phaser shadows it.
    let mut settle = Settle {
        names: declared.times,
    };
    settle
        .names
        .retain(|name, times| *times == 1 && stmts.iter().any(|stmt| declares(stmt, name)));
    if settle.names.is_empty() {
        return;
    }
    for stmt in stmts {
        settle.visit_stmt_mut(stmt);
    }
}

/// Whether `stmt` declares the plain `my` scalar `name`.
// Cost: O(1).
fn declares(stmt: &Stmt, name: &str) -> bool {
    matches!(
        stmt,
        Stmt::VarDecl {
            name: declared,
            is_state: false,
            is_our: false,
            constant: None,
            bind: None,
            ..
        } if declared == name
    )
}

/// The variable an `INIT` or `CHECK` term answers.
// Cost: O(1).
fn answered(expr: &Expr) -> Option<&str> {
    let Expr::PhaserExpr {
        kind: PhaserKind::Init | PhaserKind::Check,
        body,
    } = expr
    else {
        return None;
    };
    match body.last()? {
        Stmt::Expr(tail) => match tail.peel_parens() {
            Expr::Var(name) if crate::compiler::Compiler::is_plain_lexical_name(name) => Some(name),
            _ => None,
        },
        _ => None,
    }
}

/// Collects the variables such terms answer.
#[derive(Default)]
struct Wanted {
    names: HashMap<String, usize>,
}

impl<'ast> Visit<'ast> for Wanted {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Some(name) = answered(expr) {
            self.names.insert(name.to_string(), 0);
        }
        walk_expr(self, expr);
    }
}

/// Counts the declarations of those names, parameters included.
struct Declared {
    times: HashMap<String, usize>,
}

impl Declared {
    // Cost: O(1).
    fn note(&mut self, name: &str) {
        if let Some(times) = self.times.get_mut(name) {
            *times += 1;
        }
    }
}

impl<'ast> Visit<'ast> for Declared {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl { name, .. } => self.note(name),
            Stmt::For { param, params, .. } => {
                param.iter().chain(params).for_each(|name| self.note(name));
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Lambda { param, .. } = expr {
            self.note(param);
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.note(&param.name);
        walk_param(self, param);
    }
}

struct Settle {
    names: HashMap<String, usize>,
}

impl VisitMut for Settle {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        let was_phaser = matches!(
            stmt,
            Stmt::VarDecl {
                expr: Expr::PhaserExpr { .. },
                ..
            }
        );
        walk_stmt_mut(self, stmt);
        // `my $y := INIT $x` binds to the variable.
        if was_phaser {
            super::mark_bound_to_slot(stmt);
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        walk_expr_mut(self, expr);
        let Some(name) = answered(expr).filter(|name| self.names.contains_key(*name)) else {
            return;
        };
        let variable = Expr::Var(name.to_string());
        let runs_more = matches!(
            expr,
            Expr::PhaserExpr { body, .. }
                if body.iter().filter(|stmt| !matches!(stmt, Stmt::SetLine(..))).count() > 1
        );
        *expr = if runs_more {
            let phaser = std::mem::replace(expr, Expr::Var(String::new()));
            Expr::DoBlock {
                body: vec![Stmt::Expr(phaser), Stmt::Expr(variable)],
                label: None,
                origin: DoBlockOrigin::Desugar,
            }
        } else {
            variable
        };
    }
}
