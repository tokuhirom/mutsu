//! Statement-level word-logical tail wrapping.
//!
//! In Raku the loose word-logicals `and`/`or`/`xor`/`andthen`/`orelse`/
//! `notandthen` are the *loosest* infix operators — looser than item assignment
//! (`=`), the comma operator (`,`), and `return`/statement-level parsing. So
//! `my $x = 1 and 2` is `(my $x = 1) and 2` and `return True and False` is
//! `(return True) and False` (the `return` fires; `and False` is dead code).
//!
//! The hand-rolled statement-level assignment, declaration and `return` parsers
//! parse their RHS with [`expression_no_word_logical`](crate::parser::expr::expression_no_word_logical), which stops before a
//! top-level (unparenthesized) word-logical. This module then re-attaches the
//! trailing `... and ...` at the correct, looser precedence: it wraps the
//! value-producing statement as a `ParsedStmt::DeclTail`, whose tail re-reads the
//! assigned variable and applies the word-logical tail.
//!
//! Re-reading the assigned variable (`seed`) as the tail's left operand is exact
//! for `= ` assignment: the variable holds precisely the value the assignment
//! produced, so the boolean / definedness short-circuit and the `andthen`/
//! `orelse` value pass-through all match `(<assignment>) <op> ...`.

use crate::ast::{Expr, Stmt};
use crate::parser::expr::{starts_with_loose_word_logical, word_logical_tail_pub};
use crate::parser::helpers::ws;
use crate::parser::parse_result::PResult;

/// Re-attach a trailing loose word-logical to a *non-variable-lvalue* assignment
/// expression (`@a[i] = v`, `%h<k> = v`, ...) in expression / parenthesized
/// context.
///
/// Unlike the statement-level [`wrap_trailing_word_logical`] — which re-reads the
/// assigned variable to seed the tail — a subscripted-element assignment is an
/// *expression* (`IndexAssign`) whose value is precisely the assigned value. So
/// the assignment expression itself becomes the tail's left operand: it is
/// evaluated exactly once (no subscript re-evaluation) and the boolean /
/// definedness short-circuit and the `andthen`/`orelse` value pass-through match
/// `(<assignment>) <op> ...`. Returns `assigned` unchanged when no loose
/// word-logical follows.
pub fn wrap_trailing_word_logical_expr(rest: &str, assigned: Expr) -> PResult<'_, Expr> {
    let (r, _) = ws(rest)?;
    if !starts_with_loose_word_logical(r) {
        return Ok((rest, assigned));
    }
    word_logical_tail_pub(r, assigned)
}

/// The comma list `items` of a semilist, as the left operand of the loose
/// word-logical at `rest`: `1, 2 and 3, 4` is `(1, 2) and (3, 4)`. `items` then
/// holds the one value of the chain, whose operands took the commas after it.
/// `None` when no word-logical stands there.
// Cost: O(n), n = length of the chain and size of the list.
pub fn list_before_word_logical<'a>(
    rest: &'a str,
    items: &mut Vec<Expr>,
    finalize: impl FnOnce(Vec<Expr>) -> Expr,
) -> Option<PResult<'a, ()>> {
    if items.is_empty() || !starts_with_loose_word_logical(rest) {
        return None;
    }
    let mut left = std::mem::take(items);
    let left = if left.len() == 1 {
        left.remove(0)
    } else {
        finalize(left)
    };
    Some(word_logical_tail_pub(rest, left).map(|(rest, value)| {
        items.push(value);
        (rest, ())
    }))
}

/// The read expression for an assignment target's variable, used to re-read the
/// just-assigned value as the left operand of the hoisted word-logical.
/// `$x` is stored as `Var("x")`, `@a` as `ArrayVar("a")`, `%h` as `HashVar("h")`,
/// `&f` as `CodeVar("f")`.
pub fn seed_read_expr(name: &str) -> Expr {
    crate::ast::signature_decl::declared_var_read(name)
}

/// If `rest` begins with a loose word-logical operator, parse the word-logical
/// tail (seeded by `seed`, a re-read of the just-assigned variable) and wrap
/// `stmt` as a `DeclTail`. Otherwise returns
/// `(rest, stmt)` unchanged.
pub fn wrap_trailing_word_logical<'a>(rest: &'a str, stmt: Stmt, seed: Expr) -> PResult<'a, Stmt> {
    let (r, _) = ws(rest)?;
    if !starts_with_loose_word_logical(r) {
        return Ok((rest, stmt));
    }
    let (r, tail) = word_logical_tail_pub(r, seed)?;
    Ok((r, tail_stmt(stmt, tail)))
}

/// A declaration or assignment `head` followed by a loose `tail` that re-reads
/// its variable: the node RakuAST keeps as one expression
/// (`ParsedStmt::DeclTail`).
// Cost: O(n), n = size of the head and the tail.
pub fn tail_stmt(head: Stmt, tail: Expr) -> Stmt {
    debug_assert!(crate::ast::decl_tail::is_head(&head), "{head:?}");
    crate::parser::stmt::control::parsed_block::finish_total(
        crate::ast::parsed::ParsedStmt::DeclTail {
            head: Box::new(head),
            tail,
        },
    )
}
