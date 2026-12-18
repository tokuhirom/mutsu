//! Retain a source-syntax tree only where the executing parse can prove it kept one.

use super::{UNITS, Unit};
use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use std::rc::Rc;

/// Retain the executing unit's own parse before frontend lowering changes it.
/// Nested parses have separate unit guards; only the matching source is saved.
// Cost: O(n), n = size of the parsed tree.
pub fn publish_parsed_unit(source: &str, stmts: &[Stmt]) {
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

/// A unit's retained source-syntax parser tree and its declarator docs (what
/// `$*CU` is built from), as a module's precompilation entry stores it.
pub type RetainedUnit = (Vec<crate::ast::Stmt>, Vec<crate::decl_doc::DocComment>);

/// Encode a retained unit for [`decode_retained_unit`].
// Cost: O(n), n = size of the tree.
pub fn encode_retained_unit(unit: &RetainedUnit) -> Option<Vec<u8>> {
    bincode::serde::encode_to_vec(unit, bincode::config::standard()).ok()
}

/// Decode a retained unit written by [`encode_retained_unit`]. A host value
/// in the bytes decodes through the codec the runtime installed at start-up.
// Cost: O(n), n = size of the encoding.
pub fn decode_retained_unit(bytes: &[u8]) -> Option<RetainedUnit> {
    bincode::serde::decode_from_slice(
        bytes,
        bincode::config::standard().with_limit::<{ 256 * 1024 * 1024 }>(),
    )
    .ok()
    .map(|(unit, _)| unit)
}

/// The retained parser tree of the unit compiling `source`, encoded for the
/// module's precompilation entry, so a load that hits the entry builds `$*CU`
/// from it instead of parsing the source again (#17558 plan B.5). `None`
/// when the unit retained no tree (its parse ran a `BEGIN`) or the tree does
/// not encode.
// Cost: O(n), n = size of the retained tree.
pub fn encoded_parsed_unit(source: &str) -> Option<Vec<u8>> {
    UNITS.with(|units| {
        let units = units.borrow();
        let unit = units
            .iter()
            .rev()
            .find(|unit| unit.source.as_ref() == source)?;
        let parsed = unit_parsed(unit)?;
        encode_retained_unit(&parsed)
    })
}

/// The innermost unit, compiling `source`, is a precompilation hit whose
/// entry carries the retained tree `encoded` ([`encoded_parsed_unit`]): its
/// `$*CU` is built from that tree, decoded only if something reads it.
// Cost: O(n), n = source length (one comparison).
pub fn publish_encoded_unit(source: &str, encoded: Rc<[u8]>) {
    UNITS.with(|units| {
        if let Some(unit) = units
            .borrow_mut()
            .last_mut()
            .filter(|unit| unit.source.as_ref() == source)
        {
            unit.parsed_encoded = Some(encoded);
        }
    });
}

/// The unit's retained tree: the one its parse published, or the one its
/// precompilation entry carried, decoded.
// Cost: O(n), n = size of the tree (a clone or a decode).
pub(super) fn unit_parsed(unit: &Unit) -> Option<RetainedUnit> {
    match (&unit.parsed, &unit.parsed_encoded) {
        (Some(parsed), _) => Some(parsed.clone()),
        (None, Some(encoded)) => decode_retained_unit(encoded),
        (None, None) => None,
    }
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
pub fn capturing_unit_syntax(source: &str) -> bool {
    UNITS.with(|units| {
        units.borrow().last().is_some_and(|unit| {
            unit.parsing && unit.capture_allowed && unit.source.as_ref() == source
        })
    })
}

/// Whether code that runs while `source`'s unit compiles could read the
/// unit's `$*CU`, so its parse has to retain the source syntax `$*CU` is
/// built from. Only compile-time code reads it: a `BEGIN` or `CHECK` phaser,
/// a `use`/`need`/`require`/`import` (a module's `EXPORT`, a slang), a
/// `constant` initializer, a trait, a macro, or a name looked up
/// indirectly through `::`. A source that spells none of them (an
/// arithmetic `EVAL`) skips the retention, which costs about as much as its
/// parse (#22586). A `$*CU` read regardless falls back to a re-parse of the
/// source.
// Cost: O(n), n = source length.
pub fn source_may_read_compunit(source: &str) -> bool {
    const COMPILE_TIME_WORDS: &[&str] = &[
        "BEGIN",
        "CHECK",
        "CU",
        "EXPORT",
        "constant",
        "import",
        "is",
        "macro",
        "need",
        "require",
        "slang",
        "trait_mod",
        "use",
    ];
    source.contains("::")
        || source
            .split(|c: char| !(c.is_alphanumeric() || c == '_'))
            .any(|word| COMPILE_TIME_WORDS.contains(&word))
}

/// Whether `source` spells no name at all: no identifier, so no bare word,
/// type, routine, sigilless term or named variable. Only ASCII is allowed, no
/// `_`, and the only letters are the `e`/`E` of a numeric exponent (`4e0`,
/// `5E-3`). An `EVAL` of such a string (`"3!+45e0/6"`) looks up none of the
/// calling scope's routine, type or term names while it parses (#22586).
// Cost: O(n), n = source length.
pub fn source_names_nothing(source: &str) -> bool {
    let bytes = source.as_bytes();
    bytes.iter().enumerate().all(|(i, &b)| match b {
        b'e' | b'E' => {
            let after_digit = i > 0 && bytes[i - 1].is_ascii_digit();
            let exponent = match bytes.get(i + 1) {
                Some(b'+' | b'-') => bytes.get(i + 2).is_some_and(u8::is_ascii_digit),
                next => next.is_some_and(u8::is_ascii_digit),
            };
            after_digit && exponent
        }
        _ => b.is_ascii() && !b.is_ascii_alphabetic() && b != b'_',
    })
}

#[cfg(test)]
mod tests {
    use super::{source_may_read_compunit, syntax_unchanged_by_parse_time_effects};

    #[test]
    fn only_compile_time_code_can_read_the_compunit() {
        assert!(!source_may_read_compunit("3e0-4e0/5e0**6e0+7!"));
        assert!(!source_may_read_compunit("my $x = abs(-3); $x + 1"));
        assert!(source_may_read_compunit("CHECK { say $*CU }; 1"));
        assert!(source_may_read_compunit("use Test; 1"));
        assert!(source_may_read_compunit("constant c = 1; c"));
        assert!(source_may_read_compunit("sub f is export { }"));
        assert!(source_may_read_compunit("::('$*CU')"));
    }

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
    fn only_name_free_sources_name_nothing() {
        use super::source_names_nothing as nameless;
        assert!(nameless("3!+45e0/6!-7e0**89"));
        assert!(nameless("(1 + 2) * 3.5e-2; -4"));
        assert!(!nameless("3 + x"));
        assert!(!nameless("$_ + 1"));
        assert!(!nameless("e + 1"));
        assert!(!nameless("1e"));
        assert!(!nameless("0x1F"));
        assert!(!nameless("3 \u{d7} 4"));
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
