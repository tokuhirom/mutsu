//! `module { ... }` / `package Name { ... }` used as a term.
//!
//! A brace-scoped `module`/`package` declarator is a term in Raku, like
//! `class { }`: its value is the package's type object
//! (`say module { our $o = 1 }.^name` prints `<anon|1>`, and
//! `my $m = module { our $p = 2 }; $m.WHO<$p>` reads `2`). The statement
//! parsers build the declaration; the term evaluates it (`Expr::DoStmt`),
//! which yields the package. The anonymous names are minted by
//! `crate::anon_names::next_anon_module_name` and
//! `crate::anon_names::next_anon_package_name`.

use crate::ast::Expr;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::keyword;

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
