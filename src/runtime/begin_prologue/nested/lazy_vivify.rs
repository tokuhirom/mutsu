//! A scope variable with a static cell and no initializer takes the cell's
//! value when the scope first touches it, not when the scope is entered
//! (ADR-21236).
//!
//! The scope's head still starts the variable from its cell, and declares a
//! flag beside it, false on each entry. Before every statement that mentions
//! the variable itself (in its own expressions, not only in a nested body),
//! at any depth of the scope, a refresh runs: while the flag is false it
//! assigns the cell's current value to the variable and sets the flag. So a
//! BEGIN-time closure that writes the cell between the entry and the first
//! touch is seen, and one that writes it after is not.
//!
//! A run-time closure's body is a statement list of the scope too, so its
//! own access refreshes (J, P of the ADR). A statement that runs an `EVAL` or
//! reads a pseudo-stash counts as mentioning every refreshed variable, since
//! either can reach the variable by name.
//!
//! The refresh assigns rather than binds: the variable keeps its own
//! container, with its declared type, default and descriptor, which an
//! `@`/`%` assignment fills with a shallow copy of the cell's elements.

use super::cell_ast::read_var;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_stmt};

/// A variable the scope refreshes from its cell: its name, its cell's name
/// and the name of its flag (all in `VarDecl` naming).
pub(super) struct LazyVar {
    pub(super) name: String,
    pub(super) cell: String,
    pub(super) flag: String,
}

/// Whether the scalar `name` with the static half `static_decl` takes the
/// cell's value at its first touch: one with no initializer. `static_decl` is
/// the static half `split_var_decl` split off: an initializer is the separate
/// assignment (`has_no_assign` says there is none), and a `:D` one is marked `begin_static_definite`.
/// A `state` one copies once per clone of its block instead, and an `@`/`%`
/// stays bound to its cell on every entry (#10333).
// Cost: O(1).
pub(super) fn is_lazy(name: &str, static_decl: &Stmt, has_no_assign: bool) -> bool {
    super::cell_ast::sigil_of(name).is_empty()
        && has_no_assign
        && matches!(static_decl, Stmt::VarDecl { marks, bind: None, is_state: false, .. }
            if !marks.begin_static_definite)
}

/// The flag's declaration in the scope's head: false on each entry. With
/// `seeded` (a variable whose user trait's replayed ENTER queue may have
/// stored into it through `Variable.var`), it is whether the variable no
/// longer holds the cell's value: such a store is a touch, which a refresh
/// must not overwrite. When the stored value happens to be the cell's, the
/// refresh assigns that same value again.
pub(super) fn flag_decl(flag: &str, seeded: Option<(&str, &str)>) -> Stmt {
    let mut decl = super::cell_ast::static_scalar(flag);
    if let Stmt::VarDecl {
        expr,
        has_initializer,
        ..
    } = &mut decl
    {
        *expr = match seeded {
            Some((name, cell)) => Expr::Unary {
                op: crate::token_kind::TokenKind::Bang,
                expr: Box::new(Expr::Binary {
                    left: Box::new(read_var(name)),
                    op: crate::token_kind::TokenKind::EqEqEq,
                    right: Box::new(read_var(cell)),
                    form: crate::ast::BinaryForm::Infix,
                }),
                word: false,
            },
            None => Expr::Literal(crate::ast::Literal::from(crate::value::Value::FALSE)),
        };
        *has_initializer = true;
    }
    decl
}

/// `if $flag { } else { VAR = CELL; $flag = True }`.
fn refresh(var: &LazyVar) -> Stmt {
    let assign = |name: &str, expr: Expr| Stmt::Assign {
        name: name.to_string(),
        expr,
        op: crate::ast::AssignOp::Assign,
        target_is_sigilless: false,
    };
    Stmt::If {
        cond: read_var(&var.flag),
        then_branch: Vec::new(),
        else_branch: vec![
            assign(&var.name, read_var(&var.cell)),
            assign(&var.flag, Expr::Literal(crate::ast::Literal::from(crate::value::Value::TRUE))),
        ],
        binding_var: None,
        is_statement_modifier: true,
        is_unless: false,
        with_kind: None,
    }
}

/// Inserts the refreshes of `vars` into `stmts`, the scope's statements after
/// its head.
// Cost: O(v * n * d), v = the variables, n = size of `stmts`, d = its nesting
// depth (each statement's mentions are counted once per enclosing list).
pub(super) fn insert_refreshes(stmts: &mut Vec<Stmt>, vars: &[LazyVar]) {
    for var in vars {
        let mut inserter = Inserter {
            var,
            refresh: refresh(var),
        };
        inserter.visit_stmts_mut(stmts);
    }
}

struct Inserter<'a> {
    var: &'a LazyVar,
    refresh: Stmt,
}

impl VisitMut for Inserter<'_> {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let old = std::mem::take(body);
        let mut shadowed = false;
        for mut stmt in old {
            if shadowed {
                body.push(stmt);
                continue;
            }
            // A declaration of the same name in a nested list shadows the
            // variable for the rest of that list.
            if matches!(&stmt, Stmt::VarDecl { name, .. } if *name == self.var.name) {
                shadowed = true;
                body.push(stmt);
                continue;
            }
            if direct_mentions(&stmt, &self.var.name) > 0 {
                body.push(self.refresh.clone());
            }
            self.visit_stmt_mut(&mut stmt);
            body.push(stmt);
        }
    }
}

/// How often `stmt` mentions `name` in its own expressions, outside the
/// statement lists nested in it.
// Cost: O(n), n = size of `stmt`.
fn direct_mentions(stmt: &Stmt, name: &str) -> usize {
    let mut all = Count { name, n: 0 };
    all.visit_stmt(stmt);
    let mut nested = Nested { name, n: 0 };
    walk_stmt(&mut nested, stmt);
    all.n.saturating_sub(nested.n)
}

/// Every mention of a variable in a subtree.
struct Count<'n> {
    name: &'n str,
    n: usize,
}

impl Count<'_> {
    fn names(&self, sigil: &str, bare: &str) -> bool {
        self.name.strip_prefix(sigil) == Some(bare)
    }
}

impl<'ast> Visit<'ast> for Count<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Assign { name, .. } = stmt
            && name == self.name
        {
            self.n += 1;
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let mentions = match expr {
            Expr::Var(var) => var == self.name,
            Expr::ArrayVar(var) => self.names("@", var),
            Expr::HashVar(var) => self.names("%", var),
            Expr::PseudoStash(_) => true,
            Expr::Call { name, .. } => name.resolve() == "EVAL",
            _ => false,
        };
        if mentions {
            self.n += 1;
        }
        walk_expr(self, expr);
    }
}

/// The mentions inside the statement lists nested in a statement.
struct Nested<'n> {
    name: &'n str,
    n: usize,
}

impl<'ast> Visit<'ast> for Nested<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let mut all = Count {
            name: self.name,
            n: 0,
        };
        for stmt in body {
            all.visit_stmt(stmt);
        }
        self.n += all.n;
    }
}
