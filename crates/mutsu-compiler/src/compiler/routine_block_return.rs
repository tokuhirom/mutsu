//! Which `return` is a routine's own (#20539).
//!
//! A routine with a definite return value (`sub f(--> 42)`) answers that value
//! for a bare `return` of its own block. A `return` nested in an inner block is
//! the `return` sub, which returns its argument (`Nil` included). The compiler
//! tracks the difference in `Compiler::routine_top_stmt` and, where it
//! matters (`Compiler::definite_return_marks_nested`), compiles a nested
//! `return` as the non-local return, whose `Nil` signal is stamped
//! `ReturnOrigin::Nested`.

use super::*;

impl Compiler {
    /// Whether a routine declared `--> return_type` compiles a `return` nested
    /// in an inner block as the `return` sub (#20539): only a definite return
    /// value the parser can classify, and not `Nil`, which a nested `return`
    /// answers either way (so a `--> Nil` routine keeps the plain
    /// `OpCode::Return`).
    // Cost: O(n), n = the spec's length.
    pub(super) fn definite_return_marks_nested(return_type: Option<&String>) -> bool {
        return_type
            .is_some_and(|s| s.trim() != "Nil" && Self::is_definite_return_spec(s).unwrap_or(false))
    }

    /// Whether `stmt` opens an inner block, so the statements it holds are
    /// no longer the routine's own: a block-bearing statement, but not its
    /// statement-modifier form (`return if $x`, `return for @a`), which
    /// opens no block. Declarations compile their bodies in a compiler of
    /// their own, and a non-lexical `SyntheticBlock` or a `Label` leaves the
    /// question to what it holds.
    // Cost: O(1).
    pub(super) fn opens_inner_block(stmt: &Stmt) -> bool {
        match stmt {
            Stmt::If {
                is_statement_modifier,
                ..
            }
            | Stmt::For {
                is_statement_modifier,
                ..
            }
            | Stmt::While {
                is_statement_modifier,
                ..
            }
            | Stmt::Given {
                is_statement_modifier,
                ..
            }
            | Stmt::When {
                is_statement_modifier,
                ..
            } => !is_statement_modifier,
            Stmt::Block(_)
            | Stmt::Loop { .. }
            | Stmt::React { .. }
            | Stmt::Whenever { .. }
            | Stmt::Default(_)
            | Stmt::Catch(_)
            | Stmt::Control(_)
            | Stmt::Phaser { .. }
            | Stmt::DocPhaser(_)
            | Stmt::LoopExitGuard { .. } => true,
            _ => false,
        }
    }

    /// Leave the routine's own block for an inner one when `opens` holds,
    /// returning the previous `routine_top_stmt` for the caller to restore.
    // Cost: O(1).
    pub(super) fn enter_inner_block_if(&mut self, opens: bool) -> bool {
        let top = self.routine_top_stmt;
        if opens {
            self.routine_top_stmt = false;
        }
        top
    }

    /// Whether the call `name(args)` is the `return` control statement in term
    /// position (`$x or return $y`), which [`Self::compile_return_term`]
    /// compiles. Not one: a call of a routine the program declares under that
    /// name, and several arguments (a list the call builds).
    // Cost: O(1).
    pub(super) fn is_return_term(&self, name: &Symbol, args: &[Expr]) -> bool {
        *name == crate::sym!("return")
            && args.len() <= 1
            && !self.user_listop_shadows.contains("return")
    }

    /// Compile a [`Self::is_return_term`] as the statement: its op leaves the
    /// frame, and pushes the term's value only when a lexically rebound
    /// `&return` ran instead.
    // Cost: O(n), n = the argument's size.
    pub(super) fn compile_return_term(&mut self, args: &[Expr]) {
        let value = args
            .first()
            .cloned()
            .unwrap_or(Expr::Literal(crate::ast::Literal::NIL));
        self.compile_stmt(&Stmt::Return(value));
    }
}
