//! Whether a unit's compile can ask for its retry pass, judged before it
//! compiles.
//!
//! [`Compiler::compile`](super::Compiler::compile) recompiles a fold-root unit
//! when it folded a literal operator and then met a user operator declaration
//! or a module `use`, or when it `use`s a module from inside a block (the
//! BEGIN-time preload, GH-8201). The retry starts from a copy of the compiler
//! taken before the first pass, and that copy costs about as much as compiling
//! a small `EVAL` snippet. A unit with none of those declarations can never
//! retry, so it skips the copy (#22586).

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

use super::const_fold::declares_operator;

/// Statements and expressions the scan reads before it gives up and answers "may retry": a large
/// unit keeps the old copy rather than pay a full walk on top of it.
const SCAN_BUDGET: usize = 256;

/// True when compiling `stmts` might take the retry pass: the unit holds a
/// `use`, a routine or proto declaration, or a variable declaration that names
/// an operator (`my &infix:<+>`), or it is too large to scan cheaply.
// Cost: O(min(n, SCAN_BUDGET)), n = statements and expressions in the unit.
pub(super) fn may_retry(stmts: &[Stmt]) -> bool {
    let mut scan = RetryScan {
        seen: 0,
        may_retry: false,
    };
    scan.visit_stmts(stmts);
    scan.may_retry
}

struct RetryScan {
    seen: usize,
    may_retry: bool,
}

impl<'ast> Visit<'ast> for RetryScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.may_retry {
            return;
        }
        self.seen += 1;
        self.may_retry = self.seen > SCAN_BUDGET
            || match stmt {
                Stmt::Use { .. }
                | Stmt::Need { .. }
                | Stmt::SubDecl { .. }
                | Stmt::ProtoDecl { .. } => true,
                Stmt::VarDecl { name, .. } => declares_operator(name),
                _ => false,
            };
        if !self.may_retry {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.may_retry {
            return;
        }
        self.seen += 1;
        self.may_retry = self.seen > SCAN_BUDGET;
        if !self.may_retry {
            walk_expr(self, expr);
        }
    }
}
