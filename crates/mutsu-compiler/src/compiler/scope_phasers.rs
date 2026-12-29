//! The bodies of the phasers a block or a routine runs around its own
//! statements: `ENTER`, `LEAVE`, `KEEP`, `UNDO`, `PRE` and `POST`.
//!
//! A phaser written over a block is a scope of its own, one written over a bare
//! statement (`LEAVE $x++`) runs in the scope around it. A `LEAVE` is compiled
//! twice, once for each way out of the block, so a declaration left in the
//! scope of the block would be met again as a redeclaration.

use super::*;

impl Compiler {
    /// Whether the body of a phaser is compiled in the scope around it: that of
    /// one written over a bare statement, whose declarations belong there. A
    /// statement that names an outer scope counts the phaser as a scope, as
    /// Raku does: `LEAVE say $OUTER::x` prints the `$x` of the block it leaves.
    // Cost: O(1) for a block, else O(n), n = size of `body`.
    pub(super) fn phaser_shares_scope(body: &[Stmt], bare: bool) -> bool {
        bare && (matches!(body, [Stmt::VarDecl { .. }])
            || !super::outer_ref::names_outer_scope(body))
    }

    /// Compile with `f` a part of `body`, the body of a phaser, in a scope of
    /// its own unless it shares the one around it.
    // Cost: that of `f`, plus O(v + n), v = names in scope, n = size of `body`.
    fn in_phaser_scope(&mut self, body: &[Stmt], bare: bool, f: impl FnOnce(&mut Self)) {
        if Self::phaser_shares_scope(body, bare) {
            return f(self);
        }
        let state_reset = self.emit_phaser_state_reset(body, bare);
        let mut saved = self.push_dynamic_scope_lexical();
        self.open_own_match_var(&mut saved, body);
        f(self);
        self.pop_dynamic_scope_lexical(saved);
        self.patch_nested_block_state_reset(state_reset);
    }

    /// Compile the body of a phaser whose value nobody wants.
    // Cost: O(n), n = size of `body`.
    pub(super) fn compile_sunk_phaser_body(&mut self, body: &[Stmt], bare: bool) {
        self.in_phaser_scope(body, bare, |c| {
            // The block's own `CATCH` handles what its statements throw.
            if Self::has_catch_or_control(body) {
                c.compile_implicit_try_sunk(body);
                c.code.emit(OpCode::Pop);
                return;
            }
            for stmt in body {
                // A phaser body is sunk (#15613).
                c.compile_stmt_of_sunk_block(stmt);
            }
        });
    }

    /// Compile the body of a phaser and leave its value on the stack: that of
    /// its last statement, `True` for one that is no expression.
    // Cost: O(n), n = size of `body`.
    pub(super) fn compile_phaser_body_value(&mut self, body: &[Stmt], bare: bool) {
        let Some((last, rest)) = body.split_last() else {
            self.emit_nil_value();
            return;
        };
        self.in_phaser_scope(body, bare, |c| {
            if Self::has_catch_or_control(body) {
                return c.compile_implicit_try(body);
            }
            for stmt in rest {
                c.compile_stmt_of_sunk_block(stmt);
            }
            match last {
                // The value outlives the phaser's scope.
                Stmt::Expr(expr) => {
                    c.with_escape(true, |c| c.with_stmt_root(|c| c.compile_expr(expr)))
                }
                // `POST $_ == 5 if $strict`: what the statement answers.
                Stmt::If { .. } | Stmt::For { .. } | Stmt::Given { .. } => {
                    c.compile_expr(&Expr::DoStmt(Box::new(last.clone())));
                }
                _ => {
                    c.compile_stmt(last);
                    c.compile_expr(&Expr::Literal(crate::ast::Literal::TRUE));
                }
            }
        });
    }

    /// Whether `stmts` has a KEEP or an UNDO phaser of its own.
    // Cost: O(n), n = statements.
    pub(super) fn has_keep_or_undo(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|stmt| {
            matches!(stmt, Stmt::Phaser { kind, .. }
                if matches!(kind, PhaserKind::Keep | PhaserKind::Undo))
        })
    }

    /// Compile the phasers of `stmts` that run when their block is left:
    /// `LEAVE`, and `on` (`KEEP` or `UNDO`), the last one first. Each stands
    /// behind a guard, so one that dies does not keep the others from running.
    // Cost: O(n), n = size of the phasers.
    pub(super) fn compile_exit_phasers(&mut self, stmts: &[Stmt], on: PhaserKind) {
        let mut prev_guard: Option<usize> = None;
        for stmt in stmts.iter().rev() {
            let Stmt::Phaser {
                kind, body, bare, ..
            } = stmt
            else {
                continue;
            };
            if *kind != PhaserKind::Leave && *kind != on {
                continue;
            }
            if let Some(guard) = prev_guard {
                self.code.patch_leave_guard_next(guard);
            }
            prev_guard = Some(self.code.emit(OpCode::LeaveGuard { next: 0 }));
            // The block of such a phaser takes no signature (ADR-0048 Phase 2).
            if kind.shares_parameters(*bare) || !self.emit_block_placeholder_die(body) {
                self.compile_sunk_phaser_body(body, *bare);
            }
        }
        if let Some(guard) = prev_guard {
            self.code.patch_leave_guard_next(guard);
        }
    }
}
