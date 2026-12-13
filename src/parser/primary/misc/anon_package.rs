//! `module { ... }` / `package Name { ... }` used as a term.
//!
//! A brace-scoped `module`/`package` declarator is a term in Raku, like
//! `class { }`: its value is the package's type object
//! (`say module { our $o = 1 }.^name` prints `<anon|1>`, and
//! `my $m = module { our $p = 2 }; $m.WHO<$p>` reads `2`). The statement
//! parsers build the declaration; the term evaluates it (`Expr::DoStmt`),
//! which yields the package.

use crate::ast::Expr;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::keyword;
use std::sync::atomic::AtomicU64;

static ANON_MODULE_COUNTER: AtomicU64 = AtomicU64::new(0);
static ANON_PACKAGE_COUNTER: AtomicU64 = AtomicU64::new(0);

/// Mint the internal registry name for a fresh anonymous module. It draws
/// from the class counter's kind (rakudo numbers anonymous modules and
/// classes from one sequence), and renders as `<anon|N>`.
pub(crate) fn next_anon_module_name() -> String {
    let id = crate::anon_names::next_id(crate::anon_names::AnonKind::Class, &ANON_MODULE_COUNTER);
    format!("__ANON_MODULE_{id}__")
}

/// Mint the internal registry name for a fresh anonymous package; rakudo
/// renders every anonymous package as plain `<anon>`.
pub(crate) fn next_anon_package_name() -> String {
    let id =
        crate::anon_names::next_id(crate::anon_names::AnonKind::Class, &ANON_PACKAGE_COUNTER);
    format!("__ANON_PACKAGE_{id}__")
}

/// Parse `module ... { }` or `package ... { }` in term position.
// Cost: O(n), n = the length of the declaration's source.
pub(crate) fn package_term(input: &str) -> PResult<'_, Expr> {
    let stmt = if keyword("module", input).is_some() {
        crate::parser::stmt::class::module_decl(input)
    } else if keyword("package", input).is_some() {
        crate::parser::stmt::class::package_decl(input)
    } else {
        return Err(PError::expected("module or package term"));
    };
    let (rest, stmt) = stmt?;
    Ok((rest, Expr::DoStmt(Box::new(stmt))))
}
