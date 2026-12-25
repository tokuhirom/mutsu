//! `[&TERM]` used as an infix, for a `&`-term that is not a plain name:
//! `1 [&($f)] 2`, `1 [&infix:<+>] 2`, `1 R[&($f)] 2`.
//!
//! rakudo's `infixish` accepts `[&` followed by any `&`-term and calls it with
//! the two operands. A plain `[&name]` keeps its own `Expr::InfixFunc` path
//! (`parse_infix_func_op`); this one covers every other spelling by lowering
//! the operator to an ordinary call on the callable the term evaluates to.

use crate::ast::Expr;
use crate::parser::expr::operators::enrich_expected_error;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

/// A parsed `[&TERM]` operator: its meta prefix (`R`, `X`, `Z`), the callable
/// term, and the byte length of the whole operator.
pub struct InfixTermOp {
    pub modifier: Option<char>,
    pub callable: Expr,
    pub len: usize,
}

pub fn parse_infix_term_op(input: &str) -> Option<InfixTermOp> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    let (modifier, rest) = match input.as_bytes().first()? {
        m @ (b'R' | b'X' | b'Z') => (Some(*m as char), &input[1..]),
        _ => (None, input),
    };
    let term_src = rest.strip_prefix('[')?;
    if !term_src.starts_with('&') {
        return None;
    }
    let (r, callable) = crate::parser::primary::var::code_var(term_src).ok()?;
    // `[&&]` brackets the infix `&&`: a bare `&` names no routine.
    if matches!(&callable, Expr::CodeVar(name) if crate::ast::anon_state::is_code(name)) {
        return None;
    }
    let (r, _) = ws(r).ok()?;
    let r = r.strip_prefix(']')?;
    Some(InfixTermOp {
        modifier,
        callable,
        len: input.len() - r.len(),
    })
}

/// Read a run of `[&TERM]` / `R[&TERM]` applications at `r`, whose first left
/// operand is `left`, and make `left` the whole run. They are infixes of the
/// additive level, whatever the callable is: `2 * 3 [&f] 4 ~ "x"` calls `f`
/// with 6 and 4. A plain one groups to the left, a reversed one to the right.
/// `None` when no such operator starts at `r`; `X[&TERM]` and `Z[&TERM]` are
/// list infixes, and `[&TERM]=` is an assignment.
// Cost: O(n), n = source length of the run.
pub fn call_infix_run<'a>(
    r: &'a str,
    left: &mut Expr,
    operand: fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    let next_op = |r: &str| {
        if !r.starts_with("[&") && !r.starts_with("R[&") {
            return None;
        }
        let op = parse_infix_term_op(r)?;
        let after = &r[op.len..];
        (!after.starts_with('=') || after.starts_with("==")).then_some(op)
    };
    let Some(first) = next_op(r) else {
        return Ok(None);
    };
    // The applications whose right operand is still being read.
    let mut waiting: Vec<(InfixTermOp, Expr)> = Vec::new();
    let mut last = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
    let mut op = first;
    let mut rest = r;
    let settle = |waiting: &mut Vec<(InfixTermOp, Expr)>, mut last: Expr| {
        while let Some((op, left)) = waiting.pop() {
            last = infix_term_call(op, left, vec![last]);
        }
        last
    };
    loop {
        let (after, _) = ws(&rest[op.len..])?;
        let (mut after, right) = operand(after).map_err(|err| {
            enrich_expected_error(
                err,
                "expected expression after infixed function",
                after.len(),
            )
        })?;
        // `3 [&f] 4 :x(5)`: the adverbs are the call's.
        let mut args = vec![right];
        while let (r, _) = ws(after)?
            && r.starts_with(':')
            && !r.starts_with("::")
            && let Ok((r, adverb)) = crate::parser::primary::colonpair_expr(r)
        {
            args.push(adverb);
            after = r;
        }
        if op.modifier.is_none() {
            last = settle(&mut waiting, last);
        }
        if args.len() > 1 {
            last = settle(&mut waiting, infix_term_call(op, last, args));
        } else {
            waiting.push((op, last));
            last = args
                .pop()
                .unwrap_or(Expr::Literal(crate::ast::Literal::NIL));
        }
        rest = after;
        let (r, _) = ws(rest)?;
        match next_op(r) {
            Some(next) => {
                rest = r;
                op = next;
            }
            None => break,
        }
    }
    *left = settle(&mut waiting, last);
    Ok(Some(rest))
}

/// The call the operator stands for, given its left operand and the right
/// operand(s) (a comma list for `X`, one operand otherwise).
pub fn infix_term_call(op: InfixTermOp, left: Expr, right: Vec<Expr>) -> Expr {
    match op.modifier {
        // `X` / `Z` over a callable are `cross` / `zip` with `:with`.
        Some(m @ ('X' | 'Z')) => {
            // A comma-list right operand (`"%04x" X[&sprintf] 7, 11, 42`) is
            // ONE list operand, not one list per element.
            let right = if right.len() == 1 {
                right.into_iter().next().unwrap()
            } else {
                Expr::ArrayLiteral(right)
            };
            let args = vec![
                left,
                right,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str_from("with"))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(op.callable),
                    form: Default::default(),
                },
            ];
            Expr::Call {
                name: Symbol::intern(if m == 'X' { "cross" } else { "zip" }),
                args,
                listop: false,
            }
        }
        modifier => {
            // One operand each side, no meta: the spelling RakuAST keeps as
            // `ApplyInfix(FunctionInfix)` (#18469).
            let plain = modifier.is_none() && right.len() == 1;
            let mut args = vec![left];
            args.extend(right);
            if modifier == Some('R') {
                args.reverse();
            }
            let call = Expr::CallOn {
                target: Box::new(op.callable),
                args,
            };
            if plain {
                Expr::spelled(call, || crate::ast::spelled::Spelling::FunctionInfix)
            } else {
                call
            }
        }
    }
}
