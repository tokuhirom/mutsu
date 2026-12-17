//! The implicit `@_`/`%_` a signature-less routine body reads.

use super::Stmt;

/// Scan a signature-less routine body for a bare `@_`/`%_` read, returning
/// `(uses_positional, uses_named)`. Used to decide whether to synthesize the
/// implicit `*@_`/`*%_` slurpies a signature-less sub/method body needs.
///
/// The walk (ADR-0137 visitor) reaches every position of the body, blocks
/// and closures included, but not a nested routine or package declaration,
/// which has `@_`/`%_` of its own.
// Cost: O(n), n = size of `stmts` outside nested routine declarations.
pub(crate) fn auto_signature_uses(stmts: &[Stmt]) -> (bool, bool) {
    #[derive(Default)]
    struct ImplicitArgsScan {
        positional: bool,
        named: bool,
    }
    impl<'ast> crate::ast_visit::Visit<'ast> for ImplicitArgsScan {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            // A nested routine, package or captured nested method binds its
            // own `@_`/`%_`.
            if !crate::ast::scope_scan::is_scope_declaration(stmt)
                && !matches!(stmt, Stmt::NestedMethodCapture { .. })
            {
                crate::ast_visit::walk_stmt(self, stmt);
            }
        }
        fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
            match kind {
                crate::ast_visit::NameKind::ArrayVar if name == "_" => self.positional = true,
                crate::ast_visit::NameKind::HashVar if name == "_" => self.named = true,
                _ => {}
            }
        }
    }
    let mut scan = ImplicitArgsScan::default();
    crate::ast_visit::walk_stmts(&mut scan, stmts);
    (scan.positional, scan.named)
}
