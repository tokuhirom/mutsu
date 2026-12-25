//! The implicit `@_`/`%_` a signature-less routine body reads.

use super::placeholders::{walk_expr_placeholder_scope, walk_stmt_placeholder_scope};
use super::{Expr, Stmt};

/// Scan a signature-less routine body for a bare `@_`/`%_` read, returning
/// `(uses_positional, uses_named)`. Used to decide whether to synthesize the
/// implicit `*@_`/`*%_` slurpies a signature-less sub/method body needs.
///
/// Only the body's own placeholder scope counts: a closure, or the block of an
/// `if`, `for`, `while` or `given`, takes an `@_` of its own unless the body
/// has read its `@_` before, and that read is found here.
// Cost: O(n), n = size of the body's own placeholder scope.
pub fn auto_signature_uses(stmts: &[Stmt]) -> (bool, bool) {
    #[derive(Default)]
    struct ImplicitArgsScan {
        positional: bool,
        named: bool,
    }
    impl<'ast> crate::ast_visit::Visit<'ast> for ImplicitArgsScan {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if !matches!(stmt, Stmt::NestedMethodCapture { .. }) {
                walk_stmt_placeholder_scope(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            // `start EXPR` without a block reads the body's own `@_`.
            if let Expr::Call { name, args, .. } = expr
                && *name == crate::sym!("start")
                && let [arg] = args.as_slice()
                && let Some((body, false)) = super::start_block_body(arg)
            {
                for stmt in body {
                    self.visit_stmt(stmt);
                }
                return;
            }
            walk_expr_placeholder_scope(self, expr);
        }
        fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
            match kind {
                crate::ast_visit::NameKind::ArrayVar if name == "_" => self.positional = true,
                crate::ast_visit::NameKind::HashVar if name == "_" => self.named = true,
                crate::ast_visit::NameKind::AssignTarget if name == "@_" => self.positional = true,
                crate::ast_visit::NameKind::AssignTarget if name == "%_" => self.named = true,
                _ => {}
            }
        }
    }
    let mut scan = ImplicitArgsScan::default();
    for stmt in stmts {
        crate::ast_visit::Visit::visit_stmt(&mut scan, stmt);
    }
    (scan.positional, scan.named)
}
