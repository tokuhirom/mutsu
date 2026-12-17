//! A `where` clause that only compares the argument with an `Int` literal
//! (`where * > 0`, `where 0 <= *`), answered without evaluating it.
//!
//! The general check clones the env, binds `$_` and the parameter, runs the
//! clause as code and smartmatches its result (~10k instructions). For an
//! `Int` argument and a curried comparison with an `Int` literal, that is one
//! machine compare, as long as no user-declared infix operator could change
//! what the comparison means (`USER_INFIX_DECLS`, monotonic, so zero proves
//! none exists anywhere).

use crate::ast::{Expr, LitView};
use crate::token_kind::TokenKind;
use crate::value::{Value, ValueView};

#[derive(Clone, Copy)]
enum Cmp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

/// The comparison `where_expr` makes, when it is `* OP n` or `n OP *` with an
/// `Int` literal `n` and `OP` one of `< <= > >= == !=`, as `(op, n, star_left)`.
// Cost: O(1).
fn curried_int_compare(where_expr: &Expr) -> Option<(Cmp, i64, bool)> {
    let Expr::WhateverCurry(inner, _) = where_expr else {
        return None;
    };
    let Expr::Binary {
        left, op, right, ..
    } = inner.as_ref()
    else {
        return None;
    };
    let op = match op {
        TokenKind::Lt => Cmp::Lt,
        TokenKind::Lte => Cmp::Le,
        TokenKind::Gt => Cmp::Gt,
        TokenKind::Gte => Cmp::Ge,
        TokenKind::EqEq => Cmp::Eq,
        TokenKind::BangEq => Cmp::Ne,
        _ => return None,
    };
    let int_lit = |e: &Expr| match e {
        Expr::Literal(v) => match v.view() {
            LitView::Int(n) => Some(n),
            _ => None,
        },
        _ => None,
    };
    match (left.as_ref(), right.as_ref()) {
        (Expr::WhateverArg, r) => Some((op, int_lit(r)?, true)),
        (l, Expr::WhateverArg) => Some((op, int_lit(l)?, false)),
        _ => None,
    }
}

/// Whether `arg` satisfies `where_expr`, when the clause is a curried
/// comparison with an `Int` literal and `arg` is an `Int`; `None` leaves the
/// clause to the general check.
// Cost: O(1).
pub(crate) fn answer(where_expr: &Expr, arg: &Value) -> Option<bool> {
    let (op, n, star_left) = curried_int_compare(where_expr)?;
    let ValueView::Int(x) = arg.view() else {
        return None;
    };
    if crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0 {
        return None;
    }
    let (a, b) = if star_left { (x, n) } else { (n, x) };
    Some(match op {
        Cmp::Lt => a < b,
        Cmp::Le => a <= b,
        Cmp::Gt => a > b,
        Cmp::Ge => a >= b,
        Cmp::Eq => a == b,
        Cmp::Ne => a != b,
    })
}
