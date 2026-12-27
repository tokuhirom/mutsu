//! How long a `state` variable of a phaser's own block lives (#24982).
//!
//! A block's `state` starts afresh with each clone of the block. rakudo clones
//! the block of a `LEAVE`, `KEEP`, `UNDO`, `PRE` or `POST` each time it runs,
//! that of a loop's `NEXT` once per loop, and that of an `ENTER` never. The
//! first are compiled as any nested block, which resets its variables on entry.
//! The variables of the other two carry a [`StateSite`]: their block does not
//! reset them, and all copies of one `NEXT` body share them.
//!
//! A phaser written over a bare statement has no block: its `state` variables
//! belong to the scope around it.

use super::*;
use crate::ast::DoBlockOrigin;
use crate::ast::var_marks::{StateSite, VarMarks};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};

impl Compiler {
    /// The statements of `body`, the body of an `ENTER` (`per_loop` unset) or
    /// of a loop's `NEXT` (`per_loop` set). Its block's own `state` variables
    /// are marked, and a `once` in it becomes one.
    // Cost: O(n), n = size of `body`.
    pub(super) fn mark_phaser_state(
        &mut self,
        body: &[Stmt],
        bare: bool,
        per_loop: bool,
    ) -> Vec<Stmt> {
        let mut body = body.to_vec();
        if bare {
            return body;
        }
        // An `ENTER` written as a term assigns its block's value to a slot
        // (`prefix_phaser_decls::enter_ahead`).
        let own = match body.as_mut_slice() {
            [
                Stmt::Assign {
                    expr:
                        Expr::DoBlock {
                            body,
                            origin: origin @ DoBlockOrigin::SourceBlock,
                            ..
                        },
                    op: AssignOp::Bind,
                    ..
                },
            ] => {
                // The phaser is the scope, whose exit keeps the variables;
                // that of a `do` block reverts them.
                if Self::stmts_declare_state(body) {
                    *origin = DoBlockOrigin::Desugar;
                }
                body
            }
            _ => &mut body,
        };
        if Self::stmts_declare_state(own) {
            let mut marker = MarkSites {
                next: &mut self.tmp_counter,
                per_loop,
            };
            for stmt in own.iter_mut() {
                marker.visit_stmt_mut(stmt);
            }
        }
        body
    }

    /// Start the `state` variables of a phaser's block afresh each time it
    /// runs; the marked ones are left alone.
    // Cost: O(n), n = size of `body`.
    pub(super) fn emit_phaser_state_reset(&mut self, body: &[Stmt], bare: bool) -> Option<usize> {
        (!bare)
            .then(|| self.emit_nested_block_state_reset(body))
            .flatten()
    }

    /// The key of the `state` variable `name` declared at op `offset`.
    // Cost: O(p + n), p = length of the package's name, n = that of `name`.
    pub(super) fn state_var_key(&self, name: &str, marks: &VarMarks, offset: usize) -> Symbol {
        match marks.state_site {
            None => super::compile_session::state_key(&self.current_package, name, offset),
            Some(StateSite { id, per_loop }) => {
                super::compile_session::phaser_state_key(&self.current_package, name, id, per_loop)
            }
        }
    }
}

/// Marks the `state` variables at the walked block's own level.
struct MarkSites<'a> {
    next: &'a mut usize,
    per_loop: bool,
}

impl MarkSites<'_> {
    // Cost: O(1).
    fn site(&mut self) -> StateSite {
        let id = *self.next as u32;
        *self.next += 1;
        StateSite {
            id,
            per_loop: self.per_loop,
        }
    }
}

impl VisitMut for MarkSites<'_> {
    // A nested statement list is a block with `state` variables of its own.
    fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::VarDecl {
                is_state: true,
                marks,
                ..
            } => marks.state_site = Some(self.site()),
            // Neither opens a scope.
            Stmt::SyntheticBlock(body)
            | Stmt::GroupDecl(body)
            | Stmt::DestructureGroup(body)
            | Stmt::If {
                then_branch: body,
                is_statement_modifier: true,
                ..
            } => {
                for stmt in body {
                    self.visit_stmt_mut(stmt);
                }
            }
            _ => {}
        }
        walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        let Expr::Once { body } = expr else {
            return walk_expr_mut(self, expr);
        };
        // `once EXPR` is `state $once = do EXPR` under a name of its own.
        let site = self.site();
        let value = Expr::DoBlock {
            body: std::mem::take(body),
            label: None,
            origin: DoBlockOrigin::Desugar,
        };
        *expr = Expr::DoStmt(Box::new(Stmt::VarDecl {
            name: format!("__mutsu_once_{}", site.id),
            anonymous: true,
            expr: value,
            type_constraint: None,
            is_state: true,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            marks: VarMarks {
                state_site: Some(site),
                ..Default::default()
            },
            where_constraint: None,
        }));
    }
}
