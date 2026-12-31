//! A `where` clause that only compares the argument with an `Int` literal
//! (`where * > 0`, `where 0 <= *`, `where { $_ > 0 }`, `$x where $x > 0`),
//! answered without evaluating it.
//!
//! The general check clones the env, binds `$_` and the parameter, runs the
//! clause as code and smartmatches its result (~10k instructions). For an
//! `Int` argument and a comparison with an `Int` literal, that is one
//! machine compare, as long as no user-declared infix operator could change
//! what the comparison means (`USER_INFIX_DECLS`, monotonic, so zero proves
//! none exists anywhere).

use crate::ast::{Expr, LitView, Stmt};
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

/// The comparison `where_expr` makes on the argument, when it is one with an
/// `Int` literal `n` on the other side and `OP` one of `< <= > >= == !=`, as
/// `(op, n, arg_left)`. The argument is written `*`, `$_`, or by the
/// parameter's own name `param`, in a block or without one (a bare
/// comparison smartmatches the argument against its own `Bool` answer, which
/// is that answer).
// Cost: O(s), s = the block's statements (one, and a line mark).
fn int_compare(where_expr: &Expr, param: &str) -> Option<(Cmp, i64, bool)> {
    let comparison = match where_expr {
        Expr::WhateverCurry(inner, _) => inner.as_ref(),
        Expr::AnonSub { body, .. } => {
            let mut stmts = body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
            match (stmts.next(), stmts.next()) {
                (Some(Stmt::Expr(e)), None) => e,
                _ => return None,
            }
        }
        e => e,
    };
    let Expr::Binary {
        left, op, right, ..
    } = comparison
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
    let curried = matches!(where_expr, Expr::WhateverCurry(..));
    let is_arg = |e: &Expr| match e {
        Expr::WhateverArg => curried,
        Expr::Var(name) => !curried && (name == "_" || name == param),
        _ => false,
    };
    match (left.as_ref(), right.as_ref()) {
        (l, r) if is_arg(l) => Some((op, int_lit(r)?, true)),
        (l, r) if is_arg(r) => Some((op, int_lit(l)?, false)),
        _ => None,
    }
}

/// Whether `arg` satisfies `where_expr`, the clause of the parameter `param`,
/// when the clause is one comparison with an `Int` literal and `arg` is an
/// `Int`; `None` leaves the clause to the general check.
// Cost: O(1).
pub(crate) fn answer(where_expr: &Expr, param: &str, arg: &Value) -> Option<bool> {
    let ValueView::Int(x) = arg.view() else {
        return None;
    };
    let (op, n, arg_left) = int_compare(where_expr, param)?;
    if crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0 {
        return None;
    }
    let (a, b) = if arg_left { (x, n) } else { (n, x) };
    Some(match op {
        Cmp::Lt => a < b,
        Cmp::Le => a <= b,
        Cmp::Gt => a > b,
        Cmp::Ge => a >= b,
        Cmp::Eq => a == b,
        Cmp::Ne => a != b,
    })
}
