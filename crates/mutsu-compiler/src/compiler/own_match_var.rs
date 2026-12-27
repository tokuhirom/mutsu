//! Which blocks get a `$/` of their own (`OpCode::OwnMatchVar`, #24984).
//!
//! In 6.e every block has one: it starts as the `$_` in force when that is a
//! `Match`, else as the `$/` around the block, and a match inside leaves the
//! outer one alone. Only a block that can tell the difference gets the op.

use super::Compiler;
use super::helpers_dynamic::LexicalScopeSnapshot;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;

/// Finds what reads or sets `$/`. Nested code counts too: it starts with the
/// `$/` of the block.
#[derive(Default)]
struct MatchStateScan {
    found: bool,
}

/// Whether `matcher` cannot be a regex.
// Cost: O(1).
fn is_no_regex(matcher: &Expr) -> bool {
    matches!(matcher, Expr::Literal(_) | Expr::BareWord(_))
}

impl<'ast> Visit<'ast> for MatchStateScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.found => {}
            Stmt::When { cond, .. } if !is_no_regex(cond) => self.found = true,
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            _ if self.found => {}
            Expr::RegexLiteral { .. }
            | Expr::MatchRegex(_)
            | Expr::MatchRegexTree { .. }
            | Expr::MatchRegexDynamicAdverbs { .. }
            | Expr::Subst { .. }
            | Expr::NonDestructiveSubst { .. }
            | Expr::DynamicMethodCall { .. } => self.found = true,
            Expr::Binary { op, right, .. }
                if matches!(op, TokenKind::SmartMatch | TokenKind::BangTilde)
                    && !is_no_regex(right) =>
            {
                self.found = true;
            }
            _ => walk_expr(self, expr),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= match kind {
            NameKind::Method => {
                matches!(
                    name,
                    "match" | "subst" | "subst-mutate" | "parse" | "subparse" | "parsefile"
                )
            }
            NameKind::Call | NameKind::UserRoutineCall => {
                matches!(name, "make" | "EVAL" | "EVALFILE")
            }
            NameKind::CaptureVar => true,
            _ => name != "!" && crate::symbol::is_routine_scoped_implicit_var(name),
        };
    }
}

impl Compiler {
    /// Give the block `stmts`, whose scope `saved` was just entered, a `$/` of
    /// its own when it needs one. `pop_dynamic_scope_lexical` ends it.
    // Cost: O(n), n = size of `stmts`, in 6.e; O(1) otherwise.
    pub(super) fn open_own_match_var(&mut self, saved: &mut LexicalScopeSnapshot, stmts: &[Stmt]) {
        if !std::mem::take(&mut self.next_body_shares_match_var) {
            saved.own_match_var = self.emit_own_match_var(stmts);
        }
    }

    /// Whether the block `stmts` gets a `$/` of its own.
    // Cost: O(n), n = size of `stmts`, in 6.e; O(1) otherwise.
    pub fn needs_own_match_var(&self, stmts: &[Stmt]) -> bool {
        if !self.code.blocks_own_match_var {
            return false;
        }
        let mut scan = MatchStateScan::default();
        walk_stmts(&mut scan, stmts);
        scan.found
    }

    /// Compile for the revision that `origin`, the code this chunk compiles
    /// again, was written in.
    // Cost: O(1).
    pub fn seed_match_var_revision(&mut self, origin: &crate::opcode::CompiledCode) {
        self.code.blocks_own_match_var = origin.blocks_own_match_var;
    }

    /// Open the `$/` of the block `stmts`, if it needs one, around the ops
    /// emitted until the caller patches the op. The `$_` in force goes on the
    /// stack: the new `$/` starts as that when it is a `Match`.
    // Cost: O(n), n = size of `stmts`, in 6.e; O(1) otherwise.
    pub(super) fn emit_own_match_var(&mut self, stmts: &[Stmt]) -> Option<usize> {
        self.needs_own_match_var(stmts).then(|| {
            self.compile_expr(&Expr::Var("_".to_string()));
            self.code.emit(OpCode::OwnMatchVar {
                body_end: 0,
                topic: true,
            })
        })
    }
}
