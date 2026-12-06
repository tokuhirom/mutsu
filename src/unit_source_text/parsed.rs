//! Retain a source-syntax tree only where the executing parse can prove it kept one.

use super::UNITS;
use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// Retain the executing unit's own parse before frontend lowering changes it.
/// Nested parses have separate unit guards; only the matching source is saved.
// Cost: O(n), n = size of the parsed tree.
pub(crate) fn publish_parsed_unit(source: &str, stmts: &[Stmt]) {
    if !syntax_unchanged_by_parse_time_effects(stmts) {
        return;
    }
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        if let Some(unit) = units
            .last_mut()
            .filter(|unit| unit.source.as_ref() == source)
        {
            unit.parsed = Some((stmts.to_vec(), crate::parser::decl_doc::clone_unit_docs()));
        }
    });
}

/// The executing parser tree can stand for source syntax only when no import
/// or BEGIN activation changed the parser or replaced source nodes.
// Cost: O(n), n = statements and expressions in the unit.
fn syntax_unchanged_by_parse_time_effects(stmts: &[Stmt]) -> bool {
    struct Effects(bool);
    impl<'ast> Visit<'ast> for Effects {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if self.0 {
                return;
            }
            self.0 = matches!(stmt, Stmt::Use { .. } | Stmt::BeginRan { .. })
                || matches!(
                    stmt,
                    Stmt::Phaser {
                        kind: PhaserKind::Begin,
                        ..
                    }
                );
            if !self.0 {
                walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if self.0 {
                return;
            }
            self.0 = matches!(
                expr,
                Expr::PhaserExpr {
                    kind: PhaserKind::Begin,
                    ..
                }
            );
            if !self.0 {
                walk_expr(self, expr);
            }
        }
    }
    let mut effects = Effects(false);
    effects.visit_stmts(stmts);
    !effects.0
}

/// Whether this is the main program's own parse, with a CU guard that will
/// retain the source syntax before frontend lowering.
// Cost: O(1).
pub(crate) fn capturing_program_syntax(source: &str) -> bool {
    UNITS.with(|units| {
        units.borrow().last().is_some_and(|unit| {
            unit.parsing && unit.capture_allowed && unit.source.as_ref() == source
        })
    })
}

#[cfg(test)]
mod tests {
    use super::syntax_unchanged_by_parse_time_effects;

    #[test]
    fn imports_and_begin_exclude_the_executing_tree() {
        let parsed = |source| {
            crate::parse_dispatch::parse_source_unfinalized(source)
                .unwrap()
                .0
        };
        assert!(syntax_unchanged_by_parse_time_effects(&parsed("say 42;")));
        assert!(!syntax_unchanged_by_parse_time_effects(&parsed(
            "use Test; say 42;"
        )));
        assert!(!syntax_unchanged_by_parse_time_effects(&parsed(
            "BEGIN say 1; say 42;"
        )));
    }
}
