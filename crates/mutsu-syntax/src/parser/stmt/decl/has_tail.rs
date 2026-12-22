//! An attribute declaration that an infix continues: `has $.v but True`
//! (#22962).
//!
//! Rakudo parses `has $.v` as a term, so the statement is one expression with
//! the declaration as its leading operand. The attribute is declared as if it
//! stood alone, and the rest runs with the class body, over `Nil`. As with a
//! `my` declaration, the parser keeps the two apart (`ParsedStmt::DeclTail`).

use std::cell::Cell;

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut};
use crate::parser::parse_result::PResult;

thread_local! {
    /// How much source is left at the `has` being read as a term.
    static TERM_AT: Cell<Option<usize>> = const { Cell::new(None) };
}

/// Whether the `has` at `input` is being read as the leading operand of an
/// expression.
// Cost: O(1).
pub(in crate::parser) fn is_term_at(input: &str) -> bool {
    TERM_AT.get() == Some(input.len())
}

/// The statement at `input` read as an expression that goes on past its
/// attribute declaration, which ends at `after`; `None` when nothing continues
/// the declaration.
// Cost: O(n), n = length of the statement.
pub(super) fn parse<'a>(
    input: &'a str,
    after: &'a str,
) -> Result<Option<(&'a str, Stmt)>, crate::parser::parse_result::PError> {
    if after.is_empty()
        || after.starts_with([';', '}', ')', ']', ',', ':'])
        || super::super::modifier::is_stmt_modifier_keyword(after)
    {
        return Ok(None);
    }
    // `has $.x[1]` / `has $.x(1)`: a declaration takes no subscript of its own.
    let glued = !input[..input.len() - after.len()].ends_with(char::is_whitespace);
    if glued && after.starts_with(['[', '{', '(', '<']) {
        return Ok(None);
    }
    let outer = TERM_AT.replace(Some(input.len()));
    let parsed: PResult<'a, Expr> = crate::parser::expr::expression(input);
    TERM_AT.set(outer);
    let Ok((rest, mut tail)) = parsed else {
        return Ok(None);
    };
    if rest.len() >= after.len() {
        return Ok(None);
    }
    let mut taker = TakeDeclaration(None);
    taker.visit_expr_mut(&mut tail);
    let Some(head) = taker.0 else {
        return Ok(None);
    };
    let stmt = super::super::word_logical_split::tail_stmt(head, tail);
    super::super::modifier::parse_statement_modifier(rest, stmt).map(Some)
}

/// Takes the attribute declaration out of the expression it leads, leaving
/// the `Nil` it evaluates to.
struct TakeDeclaration(Option<Stmt>);

impl VisitMut for TakeDeclaration {
    // Cost: O(n), n = size of the expression.
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if self.0.is_some() {
            return;
        }
        if let Expr::DoStmt(stmt) = expr
            && crate::ast::decl_tail::is_attribute(stmt)
        {
            if let Expr::DoStmt(stmt) =
                std::mem::replace(expr, crate::ast::decl_tail::attribute_seed())
            {
                self.0 = Some(*stmt);
            }
            return;
        }
        walk_expr_mut(self, expr);
    }
}
