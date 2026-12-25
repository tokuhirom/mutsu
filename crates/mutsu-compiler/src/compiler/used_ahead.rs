//! The variables a scope's subs can use before their declaration runs.
//!
//! rakudo creates a scope's variables when it enters the scope. A sub of the
//! scope that is called further up (`init(); my %table; sub init { … }`)
//! therefore stores into the variable itself, and a declaration without an
//! initializer keeps what is there.

use std::collections::HashSet;

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr};

/// Collects the variables a tree names, `@` and `%` ones with their sigil.
#[derive(Default)]
struct NamedVars(HashSet<String>);

impl<'ast> Visit<'ast> for NamedVars {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Var(name) => {
                self.0.insert(name.clone());
            }
            Expr::ArrayVar(name) => {
                self.0.insert(format!("@{name}"));
            }
            Expr::HashVar(name) => {
                self.0.insert(format!("%{name}"));
            }
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::AssignTarget) {
            self.0.insert(name.to_string());
        }
    }
}

/// Whether `stmt` runs nothing that could call a sub of the scope.
// Cost: O(1).
fn calls_nothing(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::SetLine(..) | Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. } | Stmt::Use { .. } => {
            true
        }
        Stmt::VarDecl {
            has_initializer, ..
        } => !has_initializer,
        _ => false,
    }
}

/// The variables that `stmts` declare without an initializer, after a statement
/// that may call one of the subs of `stmts` that name them.
// Cost: O(s), s = statements, plus O(n), n = size of the subs, when there is
// such a declaration.
pub(super) fn used_ahead(stmts: &[Stmt]) -> HashSet<String> {
    let mut late: HashSet<String> = stmts
        .iter()
        .skip_while(|stmt| calls_nothing(stmt))
        .filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                has_initializer: false,
                ..
            } => Some(name.clone()),
            _ => None,
        })
        .collect();
    if late.is_empty() {
        return late;
    }
    let mut used = HashSet::new();
    for stmt in stmts {
        if let Stmt::SubDecl {
            param_defs, body, ..
        } = stmt
        {
            let mut named = NamedVars::default();
            named.visit_stmt(stmt);
            // The sub's own variables hide those of the scope.
            for param in param_defs {
                named.0.remove(&param.name);
            }
            for own in body {
                if let Stmt::VarDecl { name, .. } = own {
                    named.0.remove(name);
                }
            }
            used.extend(named.0);
        }
    }
    late.retain(|name| used.contains(name));
    late
}
