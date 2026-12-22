//! `use` / `no` / `need` as a statement of a semilist: `(use Test; 3)`,
//! `[use Test; 3]` (#23068).
//!
//! The contents of `( )` and `[ ]` are statements, so rakudo takes these
//! where one starts, but not as a term (`my $x = use Test` does not parse).
//! The value is `Nil`, and the imports are visible in the enclosing scope.

use crate::ast::Expr;
use crate::parser::helpers::ws;

/// The `use` / `no` / `need` statement at `input`, a statement start of a
/// semilist that `closer` ends, with the input at its `;` or `closer`.
// Cost: O(n), n = length of the statement; O(1) when no such keyword is there.
pub(super) fn item(input: &str, closer: char) -> Option<(&str, Expr)> {
    let (after, stmt) = crate::parser::stmt::pragma_stmt_pub(input)?;
    // The statement reads its own `;`: leave it to separate the sections.
    let consumed = input[..input.len() - after.len()].trim_end();
    let rest = if consumed.ends_with(';') {
        &input[consumed.len() - 1..]
    } else {
        ws(after).ok()?.0
    };
    rest.starts_with([';', closer])
        .then(|| (rest, Expr::DoStmt(Box::new(stmt))))
}
