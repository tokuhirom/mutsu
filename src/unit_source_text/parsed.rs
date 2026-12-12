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

/// The executing parser tree can stand for source syntax when no BEGIN
/// activation replaced source nodes. Imports remain as `Stmt::Use` nodes.
// Cost: O(n), n = statements and expressions in the unit.
fn syntax_unchanged_by_parse_time_effects(stmts: &[Stmt]) -> bool {
    struct Effects(bool);
    impl<'ast> Visit<'ast> for Effects {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if self.0 {
                return;
            }
            self.0 = matches!(stmt, Stmt::BeginRan { .. })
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

/// Whether this is the main program's or a module file's own parse, with a
/// CU guard that will retain the source syntax before frontend lowering.
// Cost: O(n), n = source length (one comparison).
pub(crate) fn capturing_unit_syntax(source: &str) -> bool {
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
    fn imported_unit_uses_its_retained_tree_for_cu() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source_unfinalized("use Test; say 42;").unwrap();
        // Re-parsing this source fails. A retained import tree still converts
        // to the compilation unit that CHECK sees.
        let source = "use Test; say (";
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(source);
        crate::unit_source_text::publish_parsed_unit(source, &stmts);
        assert!(crate::unit_source_text::compile_time_cu(&|_| false, &|_| false).is_some());
    }

    #[test]
    fn only_a_module_units_own_parse_captures_its_syntax() {
        use crate::unit_source_text::{UnitParseGuard, UnitSourceTextGuard, mark_module_unit};
        let source = "unit module M; use Test; say 42;";
        {
            // A unit that is not a module file (a `require`'s requirer) is
            // never marked by a module parse.
            let _unit = UnitSourceTextGuard::enter(source);
            let _parse = UnitParseGuard::enter_module(source);
            assert!(!super::capturing_unit_syntax(source));
        }
        let _unit = UnitSourceTextGuard::enter(source);
        mark_module_unit();
        {
            // Another source (a repository load parsing a different file).
            let _parse = UnitParseGuard::enter_module("say 1;");
            assert!(!super::capturing_unit_syntax(source));
        }
        let parse = UnitParseGuard::enter_module(source);
        assert!(super::capturing_unit_syntax(source));
        drop(parse);
        assert!(!super::capturing_unit_syntax(source));
    }

    #[test]
    fn imports_keep_the_executing_tree_but_begin_excludes_it() {
        let parsed = |source| {
            crate::parse_dispatch::parse_source_unfinalized(source)
                .unwrap()
                .0
        };
        assert!(syntax_unchanged_by_parse_time_effects(&parsed("say 42;")));
        assert!(syntax_unchanged_by_parse_time_effects(&parsed(
            "use Test; say 42;"
        )));
        assert!(!syntax_unchanged_by_parse_time_effects(&parsed(
            "BEGIN say 1; say 42;"
        )));
    }
}
