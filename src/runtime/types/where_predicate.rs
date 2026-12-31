//! A `where` clause made only of comparisons of the argument with literals,
//! answered without evaluating it: `where * > 0`, `where 0 <= $_ <= 5`,
//! `where { $_ > 0 && $_ < 100 }`, `where { $_ %% 2 }`, `where 'a' | 'b'`,
//! `where 1..5`.
//!
//! The general check binds `$_`, runs the clause as code and smartmatches its
//! result, inside a frame a method would not need otherwise. For an `Int` or
//! `Str` argument the comparisons are the machine's own, as long as no
//! user-declared infix operator could change what one means
//! (`USER_INFIX_DECLS`, monotonic, so zero proves none exists anywhere) and
//! nothing wraps a built-in method (`ACCEPTS` of a literal). They have no
//! effect, so neither their order nor how often they are asked shows.

use crate::ast::{Expr, LitView, Stmt};
use crate::token_kind::TokenKind;
use crate::value::{Value, ValueView};

/// The argument, a plain `Int` or `Str`.
#[derive(Clone, Copy)]
enum Arg<'a> {
    Int(i64),
    Str(&'a str),
}

/// How a clause writes its argument.
#[derive(Clone, Copy)]
struct Topic<'a> {
    /// `*`, inside one `WhateverCode`; else `$_` or the parameter itself.
    curried: bool,
    param: &'a str,
}

impl Topic<'_> {
    // Cost: O(1).
    fn is_arg(self, e: &Expr) -> bool {
        match e {
            Expr::WhateverArg => self.curried,
            Expr::Var(name) => !self.curried && (name == "_" || name == self.param),
            _ => false,
        }
    }

    /// The value of an operand: the argument or a literal.
    // Cost: O(1).
    fn int(self, e: &Expr, arg: Arg<'_>) -> Option<i64> {
        if self.is_arg(e) {
            return match arg {
                Arg::Int(n) => Some(n),
                Arg::Str(_) => None,
            };
        }
        int_literal(e)
    }
}

// Cost: O(1).
fn int_literal(e: &Expr) -> Option<i64> {
    match e {
        Expr::Literal(v) => match v.view() {
            LitView::Int(n) => Some(n),
            _ => None,
        },
        _ => None,
    }
}

/// `a OP b` of two `Int`s; `None` for another operator, or a division by 0.
// Cost: O(1).
fn compare(op: &TokenKind, a: i64, b: i64) -> Option<bool> {
    Some(match op {
        TokenKind::Lt => a < b,
        TokenKind::Lte => a <= b,
        TokenKind::Gt => a > b,
        TokenKind::Gte => a >= b,
        TokenKind::EqEq => a == b,
        TokenKind::BangEq => a != b,
        TokenKind::PercentPercent => a.checked_rem(b)? == 0,
        _ => return None,
    })
}

/// One comparison, or a chain of them (`0 < $_ < 100`), under any number of
/// `!` or `not`.
// Cost: O(n + s), n = the operands, s = the length of a compared string.
fn comparison(mut e: &Expr, topic: Topic<'_>, arg: Arg<'_>) -> Option<bool> {
    let mut negate = false;
    let holds = loop {
        match e {
            Expr::Grouped(inner) => e = inner.as_ref(),
            Expr::Unary {
                op: TokenKind::Bang,
                expr,
                ..
            } => {
                negate = !negate;
                e = expr.as_ref();
            }
            Expr::Binary {
                left, op, right, ..
            } => {
                if let (Some(a), Some(b)) = (topic.int(left, arg), topic.int(right, arg)) {
                    break compare(op, a, b)?;
                }
                let (TokenKind::Ident(name), Arg::Str(have)) = (op, arg) else {
                    return None;
                };
                let Expr::Literal(want) = right.as_ref() else {
                    return None;
                };
                let (LitView::Str(want), true) = (want.view(), topic.is_arg(left)) else {
                    return None;
                };
                break match name.as_str() {
                    "eq" => have == want,
                    "ne" => have != want,
                    _ => return None,
                };
            }
            Expr::ChainedCompare { operands, ops } => {
                let mut all = true;
                for (pair, (op, negated)) in operands.windows(2).zip(ops) {
                    if *negated {
                        return None;
                    }
                    all &= compare(op, topic.int(&pair[0], arg)?, topic.int(&pair[1], arg)?)?;
                }
                break all;
            }
            _ => return None,
        }
    };
    Some(holds != negate)
}

/// Comparisons joined by one kind of connective: `a && b && c`, `a or b`.
// ast-walkers: allow -- follows the left spine of one connective; every other
// node declines the clause.
// Cost: O(n), n = the clause's nodes.
fn joined(mut e: &Expr, topic: Topic<'_>, arg: Arg<'_>) -> Option<bool> {
    let connective = |e: &Expr| match e {
        Expr::Binary { op, .. } => match op {
            TokenKind::AndAnd | TokenKind::AndWord => Some(true),
            TokenKind::OrOr | TokenKind::OrWord => Some(false),
            _ => None,
        },
        _ => None,
    };
    let Some(all) = connective(e) else {
        return comparison(e, topic, arg);
    };
    let mut answer = all;
    while let Expr::Binary { left, right, .. } = e
        && connective(e) == Some(all)
    {
        let holds = comparison(right, topic, arg)?;
        answer = if all { answer && holds } else { answer || holds };
        e = left.as_ref();
    }
    let first = comparison(e, topic, arg)?;
    Some(if all { answer && first } else { answer || first })
}

/// A clause that is a value to smartmatch: a literal, literals joined by `|`,
/// or a range of `Int`s.
// Cost: O(n + s), n = the literals, s = the length of a compared string.
fn literal_match(mut e: &Expr, arg: Arg<'_>) -> Option<bool> {
    if let (
        Arg::Int(n),
        Expr::Binary {
            left, op, right, ..
        },
    ) = (arg, e)
        && let (Some(from), Some(to)) = (int_literal(left), int_literal(right))
    {
        match op {
            TokenKind::DotDot => return Some(from <= n && n <= to),
            TokenKind::DotDotCaret => return Some(from <= n && n < to),
            TokenKind::CaretDotDot => return Some(from < n && n <= to),
            TokenKind::CaretDotDotCaret => return Some(from < n && n < to),
            _ => {}
        }
    }
    let is = |e: &Expr| match (e, arg) {
        (Expr::Literal(v), arg) => match (v.view(), arg) {
            (LitView::Int(want), Arg::Int(have)) => Some(want == have),
            (LitView::Str(want), Arg::Str(have)) => Some(want == have),
            _ => None,
        },
        _ => None,
    };
    let mut any = false;
    while let Expr::Binary {
        left,
        op: TokenKind::Pipe,
        right,
        ..
    } = e
    {
        any |= is(right)?;
        e = left.as_ref();
    }
    Some(is(e)? || any)
}

/// Whether `arg` satisfies `where_expr`, the clause of the parameter `param`,
/// when the clause is made of comparisons with literals and `arg` is an `Int`
/// or a `Str`; `None` leaves the clause to the general check.
// ast-walkers: allow -- evaluates a closed set of shapes along one path; every
// other node declines the clause.
// Cost: O(n + s), n = the clause's nodes, s = the length of a compared string.
pub(crate) fn answer(where_expr: &Expr, param: &str, arg: &Value) -> Option<bool> {
    let view = arg.view();
    let arg = match &view {
        ValueView::Int(n) => Arg::Int(*n),
        ValueView::Str(s) => Arg::Str(s.as_str()),
        _ => return None,
    };
    let topic = |curried| Topic { curried, param };
    let holds = match where_expr {
        Expr::WhateverCurry(inner, _) => comparison(inner, topic(true), arg),
        Expr::AnonSub { body, .. } => {
            let mut stmts = body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
            match (stmts.next(), stmts.next()) {
                (Some(Stmt::Expr(e)), None) => joined(e, topic(false), arg),
                _ => None,
            }
        }
        // A bare comparison smartmatches the argument against its own `Bool`
        // answer, which is that answer.
        e => joined(e, topic(false), arg).or_else(|| literal_match(e, arg)),
    }?;
    (crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0
        && !crate::value::RoutineCell::any_wrapped())
    .then_some(holds)
}
