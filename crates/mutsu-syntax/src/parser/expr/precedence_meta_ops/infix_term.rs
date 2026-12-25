//! `[&TERM]` used as an infix: `1 [&plus] 2`, `1 [&($f)] 2`, `1 R[&($f)] 2`,
//! `@a X[&plus]= 2`.
//!
//! rakudo's `infixish` accepts `[&` followed by any `&`-term and calls it with
//! the two operands, under any metaoperators in front of the bracket.

use crate::ast::Expr;
use crate::parser::expr::operators::enrich_expected_error;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};

/// A parsed `[&TERM]` operator.
pub struct InfixTermOp<'a> {
    /// The metaoperators in front of the bracket, outermost first (`XR`).
    pub metas: &'a str,
    /// The callable term.
    pub callable: Expr,
    /// `X[&op]=`: an assignment. The plain `[&op]=` is none here, the
    /// assignment parsers read it.
    pub assigns: bool,
    /// The byte length of the whole operator.
    pub len: usize,
}

impl InfixTermOp<'_> {
    /// Whether the operator is a list infix, whose operands are comma lists.
    // Cost: O(k), k = number of metaoperators.
    pub fn is_list_infix(&self) -> bool {
        self.metas.contains(['X', 'Z'])
    }
}

// Cost: O(k), k = length of the operator.
pub fn parse_infix_term_op(input: &str) -> Option<InfixTermOp<'_>> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    let bracket = input.trim_start_matches(['R', 'X', 'Z']);
    let metas = &input[..input.len() - bracket.len()];
    let term_src = bracket.strip_prefix('[')?;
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
    let sign = crate::parser::stmt::assign::assign_sign_len(r);
    Some(InfixTermOp {
        metas,
        callable,
        assigns: sign.is_some(),
        len: input.len() - r.len() + sign.unwrap_or(0),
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
    let next_op = |r: &'a str| {
        if !r.starts_with("[&") && !r.starts_with("R[&") {
            return None;
        }
        parse_infix_term_op(r).filter(|op| !op.assigns)
    };
    let Some(first) = next_op(r) else {
        return Ok(None);
    };
    // The applications whose right operand is still being read.
    let mut waiting: Vec<(InfixTermOp<'a>, Expr)> = Vec::new();
    let mut last = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
    let mut op = first;
    let mut rest = r;
    let settle = |waiting: &mut Vec<(InfixTermOp<'a>, Expr)>, mut last: Expr| {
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
        if op.metas.is_empty() {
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

/// The application of the operator to its left operand and the right
/// operand(s) (a comma list for a list infix; adverbs may follow the one
/// operand of any other).
// Cost: O(n), n = size of the operands.
pub fn infix_term_call(op: InfixTermOp, left: Expr, mut right: Vec<Expr>) -> Expr {
    if !op.assigns && (op.metas.is_empty() || (right.len() > 1 && !op.is_list_infix())) {
        // One operand each side: the spelling RakuAST keeps as
        // `ApplyInfix(FunctionInfix)` (#18469).
        let plain = op.metas.is_empty() && right.len() == 1;
        let mut args = vec![left];
        args.append(&mut right);
        if op.metas.len() % 2 == 1 {
            args.swap(0, 1);
        }
        let call = Expr::CallOn {
            target: Box::new(op.callable),
            args,
        };
        return if plain {
            Expr::spelled(call, || crate::ast::spelled::Spelling::FunctionInfix)
        } else {
            call
        };
    }
    // A comma-list right operand (`"%04x" X[&sprintf] 7, 11, 42`) is ONE list
    // operand, not one list per element.
    let right = if right.len() == 1 {
        right.remove(0)
    } else {
        Expr::ArrayLiteral(right)
    };
    let named = matches!(op.callable, Expr::CodeVar(_));
    // An assignment through a term keeps its operands, whose containers it
    // needs.
    if op.metas.is_empty() || (op.assigns && !named) {
        return crate::rakuast::function_meta::apply(
            op.metas,
            &op.callable,
            op.assigns,
            left,
            right,
        );
    }
    let (name, right) = crate::rakuast::function_meta::named_routine(op.callable, right);
    let sign = if op.assigns { "=" } else { "" };
    Expr::MetaOp {
        meta: op.metas[..1].to_string(),
        op: format!("{}&{name}{sign}", &op.metas[1..]),
        left: Box::new(left),
        right: Box::new(right),
    }
}
