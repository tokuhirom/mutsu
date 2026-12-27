//! Package-scoped classes and roles that take a core type's name (#23539).
//!
//! The run time represents the values of the core types natively and knows
//! them by name, so a type registered under such a name would be taken for
//! theirs: `class Range { }` would own `1..2`. In Rakudo the declaration makes
//! a new type and leaves the core one alone.
//!
//! A `my class` does not have the problem, as it is stored under its
//! declaration-site name (ADR-0047). So a unit is compiled with those
//! declarations turned into lexical ones, before any pass looks at them. The
//! parser composes them as lexical ones too ([`crate::ast::core_named_type`]).
//!
//! Only names in `GLOBAL` can collide. A `class Range` inside `module M` is
//! `M::Range`.

use crate::ast::Stmt;
use crate::ast::core_named_type::{make_lexical, takes_core_name};
use crate::ast_visit::{Visit, VisitMut, walk_stmt, walk_stmt_mut, walk_stmts_mut};

/// Whether `stmt` opens a package, so that a name declared inside is not one
/// of `GLOBAL`.
// Cost: O(1).
pub(super) fn opens_package(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::Package { .. }
    )
}

#[derive(Default)]
struct Finder {
    found: bool,
}

impl<'ast> Visit<'ast> for Finder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found || takes_core_name(stmt) {
            self.found = true;
        } else if !opens_package(stmt) {
            walk_stmt(self, stmt);
        }
    }
}

struct Lexicalize;

impl VisitMut for Lexicalize {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if !make_lexical(stmt) && !opens_package(stmt) {
            walk_stmt_mut(self, stmt);
        }
    }
}

/// The leading statements of a unit that declare names of `GLOBAL`: those
/// behind a `unit module M;` are in `M`.
// Cost: O(s), s = top-level statements.
fn global_part(stmts: &[Stmt]) -> usize {
    stmts
        .iter()
        .position(|stmt| {
            // `unit module M:ver<1>;` is wrapped in its header.
            matches!(
                crate::ast::package_header::declaration(stmt),
                Some(Stmt::Package { is_unit: true, .. })
            )
        })
        .unwrap_or(stmts.len())
}

/// Whether a unit compiled in `GLOBAL` declares a core-named type.
// Cost: O(n), n = size of the unit.
fn declares_core_named(stmts: &[Stmt]) -> bool {
    let mut finder = Finder::default();
    for stmt in stmts {
        finder.visit_stmt(stmt);
    }
    finder.found
}

/// Turn the core-named types of a unit into lexical ones. The passes that run
/// ahead of the compiler (the BEGIN prologue) look at the declarations too.
// Cost: O(n), n = size of the unit.
pub fn make_core_named_types_lexical(stmts: &mut [Stmt]) {
    let own = global_part(stmts);
    if declares_core_named(&stmts[..own]) {
        walk_stmts_mut(&mut Lexicalize, &mut stmts[..own]);
    }
}

/// [`make_core_named_types_lexical`] on a copy, or `None` when the unit
/// declares no such type.
// Cost: O(n), n = size of the unit; a copy of it when there is one.
pub(super) fn as_lexical(stmts: &[Stmt]) -> Option<Vec<Stmt>> {
    declares_core_named(&stmts[..global_part(stmts)]).then(|| {
        let mut lexical = stmts.to_vec();
        make_core_named_types_lexical(&mut lexical);
        lexical
    })
}
