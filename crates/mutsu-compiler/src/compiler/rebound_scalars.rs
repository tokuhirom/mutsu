//! Which scalar names a body rebinds with `:=` after their declaration
//! (ADR-19693 D2, stage 2a).
//!
//! A `my $x := <value>` declaration, a readonly alias of one and a readonly
//! `for` parameter have no container of their own, so a call argument naming
//! one is passed as a value with no rw source, and an `is rw` parameter refuses
//! it at the call site's decode rather than through a by-name probe in the
//! callee. That holds only while nothing rebinds the name: `$x := $c` later in
//! the body (in a loop, possibly *after* the call textually) makes the same
//! slot a container alias. Flow order cannot answer that, so the compiler asks
//! this whole-body scan once per routine, closure and unit.
//!
//! The scan covers nested blocks and closures, since a closure can rebind a
//! captured name. A name reached by a computed lookup (`EVAL`, `MY::`,
//! `OUTER::`, `::("$x")`, a signature bind) may be rebound without the body
//! spelling it, so such a body answers [`ReboundScalars::Unknown`].

use crate::ast::parsed::ParsedStmt;
use crate::ast::{AssignOp, Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, contains_word, walk_expr, walk_stmt};
use std::collections::HashSet;

/// The answer of [`rebound_scalars`].
#[derive(Debug, Clone, Default)]
pub enum ReboundScalars {
    /// Not scanned, or the body can rebind a name it does not spell: no
    /// scalar is known to keep its first binding.
    #[default]
    Unknown,
    /// These names are rebound somewhere in the body; every other name keeps
    /// the binding its declaration gave it.
    Names(HashSet<String>),
}

impl ReboundScalars {
    /// Whether `name` provably keeps the binding its declaration gave it.
    // Cost: O(|name|).
    pub fn keeps_binding(&self, name: &str) -> bool {
        match self {
            Self::Unknown => false,
            Self::Names(names) => !names.contains(name),
        }
    }
}

/// Names that reach a lexical by a name computed at run time.
const DYNAMIC_LOOKUP_NAMES: &[&str] = &["EVAL", "EVALFILE", "evalbytes"];

/// Pseudo-packages that can bind a lexical by name.
const DYNAMIC_LOOKUP_PREFIXES: &[&str] = &[
    "MY::",
    "OUTER::",
    "OUTERS::",
    "CALLER::",
    "CALLERS::",
    "LEXICAL::",
    "UNIT::",
    "DYNAMIC::",
];

/// Scan `body` for the scalar names it rebinds.
// Cost: O(n), n = size of `body`'s AST.
pub fn rebound_scalars(body: &[Stmt]) -> ReboundScalars {
    let mut scan = Scan::default();
    for stmt in body {
        scan.visit_stmt(stmt);
        if scan.unknown {
            return ReboundScalars::Unknown;
        }
    }
    ReboundScalars::Names(scan.names)
}

#[derive(Default)]
struct Scan {
    names: HashSet<String>,
    unknown: bool,
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.unknown {
            return;
        }
        match stmt {
            Stmt::Assign {
                name,
                op: AssignOp::Bind,
                ..
            } => {
                self.names.insert(name.clone());
            }
            // `:(...) := ...` binds whatever its signature names.
            Stmt::Ast(node) if matches!(node.as_ref(), ParsedStmt::SignatureBind { .. }) => {
                self.unknown = true;
                return;
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.unknown {
            return;
        }
        match expr {
            Expr::AssignExpr {
                name,
                is_bind: true,
                ..
            } => {
                self.names.insert(name.clone());
            }
            Expr::IndirectSymbolBind { .. }
            | Expr::SymbolicDeref { .. }
            | Expr::SymbolicDerefAssign { .. }
            | Expr::PseudoStash(..) => {
                self.unknown = true;
                return;
            }
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, s: &str, kind: NameKind) {
        if self.unknown {
            return;
        }
        // Every pseudo-package spells `::`: most names need one search.
        if s.contains("::") && DYNAMIC_LOOKUP_PREFIXES.iter().any(|p| s.contains(p)) {
            self.unknown = true;
            return;
        }
        let dynamic = if kind == NameKind::Source {
            DYNAMIC_LOOKUP_NAMES.iter().any(|w| contains_word(s, w))
        } else {
            DYNAMIC_LOOKUP_NAMES.contains(&s)
        };
        if dynamic {
            self.unknown = true;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scan(src: &str) -> ReboundScalars {
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("parses");
        rebound_scalars(&stmts)
    }

    #[test]
    fn a_later_rebind_is_found_anywhere_in_the_body() {
        let r = scan("my $c = 0; my $i := 5; for ^2 { f($i); $i := $c }");
        assert!(!r.keeps_binding("i"));
        assert!(r.keeps_binding("c"));
    }

    #[test]
    fn a_rebind_inside_a_closure_counts() {
        let r = scan("my $i := 5; my &g = { $i := 7 }; f($i)");
        assert!(!r.keeps_binding("i"));
    }

    #[test]
    fn a_dynamic_lookup_makes_every_name_unknown() {
        assert!(!scan("my $i := 5; EVAL '$i := 6'; f($i)").keeps_binding("i"));
        assert!(!scan("my $i := 5; f($MY::i)").keeps_binding("i"));
    }
}
