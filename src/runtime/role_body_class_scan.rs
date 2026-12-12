//! Whether a role's deferred body names the class it is composed into.
//!
//! mutsu composes a class's header roles before the class body runs, while
//! rakudo composes after the body's attribute traits have applied. A role body
//! that introspects the composing class (`::?CLASS.^attributes`, as
//! ValueType's `is hidden-from-ValueType` reader does) therefore gets the
//! class's attributes as stand-ins, with their custom traits applied, before it
//! runs (`run_composed_role_deferred_body`). Those traits run again when the
//! real class body reaches them, so the stand-in pass runs user trait code
//! twice, the first time with arguments that name class-body declarations not
//! reached yet (#21473). The pass is only observable by a body that can reach
//! the class, which it does through `$?CLASS` / `::?CLASS`.

use crate::ast::Stmt;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// The walk of [`role_body_names_class`] (ADR-0137).
struct ClassNameScan {
    found: bool,
}

impl<'ast> Visit<'ast> for ClassNameScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if !self.found {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Var) && name == "?CLASS" {
            self.found = true;
        }
    }
}

/// Whether any of `stmts` (a role's deferred body) names `$?CLASS` /
/// `::?CLASS`, nested blocks and routines included.
// Cost: O(n), n = size of the AST of `stmts`.
pub(crate) fn role_body_names_class<'a>(stmts: impl IntoIterator<Item = &'a Stmt>) -> bool {
    let mut scan = ClassNameScan { found: false };
    for stmt in stmts {
        scan.visit_stmt(stmt);
        if scan.found {
            return true;
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;

    fn body(src: &str) -> Vec<Stmt> {
        crate::parse_dispatch::parse_source(src).expect("parses").0
    }

    #[test]
    fn finds_class_compile_time_variable() {
        assert!(role_body_names_class(&body("my $c = ::?CLASS;")));
        assert!(role_body_names_class(&body("say $?CLASS.^attributes;")));
        assert!(role_body_names_class(&body("sub f { ::?CLASS.^name }")));
    }

    #[test]
    fn ignores_a_body_without_it() {
        assert!(!role_body_names_class(&body("my @mutators; sub m($x) { @mutators.push: $x }")));
    }
}
