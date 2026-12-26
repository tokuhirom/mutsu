//! The bodies of the phasers a block or a routine runs around its own
//! statements: `ENTER`, `LEAVE`, `KEEP`, `UNDO`, `PRE` and `POST`.
//!
//! A phaser written over a block is a scope of its own, one written over a bare
//! statement (`LEAVE $x++`) runs in the scope around it. A `LEAVE` is compiled
//! twice, once for each way out of the block, so a declaration left in the
//! scope of the block would be met again as a redeclaration.

use super::*;

impl Compiler {
    /// Compile with `f` a part of a phaser's body, in a scope of its own unless
    /// the phaser is written over a bare statement.
    // Cost: that of `f`, plus O(v), v = names in scope.
    fn in_phaser_scope(&mut self, bare: bool, f: impl FnOnce(&mut Self)) {
        if bare {
            return f(self);
        }
        let saved = self.push_dynamic_scope_lexical();
        f(self);
        self.pop_dynamic_scope_lexical(saved);
    }

    /// Compile the body of a phaser whose value nobody wants.
    // Cost: O(n), n = size of `body`.
    pub(super) fn compile_sunk_phaser_body(&mut self, body: &[Stmt], bare: bool) {
        self.in_phaser_scope(bare, |c| {
            // The block's own `CATCH` handles what its statements throw.
            if Self::has_catch_or_control(body) {
                c.compile_implicit_try_sunk(body);
                c.code.emit(OpCode::Pop);
                return;
            }
            for stmt in body {
                c.compile_stmt(stmt);
                // A statement `given` nets a stack value; a phaser body is
                // sunk (#15613).
                if Compiler::stmt_nets_a_stack_value(stmt) {
                    c.code.emit(OpCode::Pop);
                }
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
        self.in_phaser_scope(bare, |c| {
            if Self::has_catch_or_control(body) {
                return c.compile_implicit_try(body);
            }
            for stmt in rest {
                c.compile_stmt(stmt);
                if Compiler::stmt_nets_a_stack_value(stmt) {
                    c.code.emit(OpCode::Pop);
                }
            }
            match last {
                // The value outlives the phaser's scope.
                Stmt::Expr(expr) => {
                    c.with_escape(true, |c| c.with_stmt_root(|c| c.compile_expr(expr)))
                }
                _ => {
                    c.compile_stmt(last);
                    c.compile_expr(&Expr::Literal(crate::ast::Literal::TRUE));
                }
            }
        });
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
            // ADR-0048 Phase 2: these phasers do not take a signature in raku.
            if !self.emit_block_placeholder_die(body) {
                self.compile_sunk_phaser_body(body, *bare);
            }
        }
        if let Some(guard) = prev_guard {
            self.code.patch_leave_guard_next(guard);
        }
    }
}
