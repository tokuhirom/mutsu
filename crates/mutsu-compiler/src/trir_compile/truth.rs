//! Truth values: `!`, the native comparisons, and `&&`/`||` over them.
//!
//! These operators compute a 0/1 word on the int bank, but their Raku value is
//! a `Bool`. A place that only asks for the truth (a condition, the operand of
//! `!`) or for a native integer reads the word as it is; everywhere else it is
//! boxed as a `Bool`. `nqp::islt_i` and its kin are not among them: their value
//! is an int.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::token_kind::TokenKind;
use crate::trir_ir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// Leave the truth of `e` on the int bank.
    // Cost: O(n), n = nodes of `e`.
    pub(super) fn compile_truth(&mut self, e: &Expr) -> Option<()> {
        match e.peel_parens() {
            Expr::Unary {
                op: TokenKind::Bang,
                expr,
                ..
            } => self.compile_not(expr)?,
            Expr::Binary {
                left, op, right, ..
            } if is_comparison(op) => {
                self.compile_native_binary(left, op, right)?;
            }
            Expr::Binary {
                left, op, right, ..
            } if matches!(op, TokenKind::AndAnd | TokenKind::OrOr) => {
                let and = *op == TokenKind::AndAnd;
                self.compile_short_circuit(and, left, right, true)?;
            }
            // A condition is read for its truth, which a sigilless parameter's
            // value answers as its container would (`obj ?? "true" !! "false"`).
            _ => {
                let kind = self.compile_nqp_operand(e)?;
                self.truthy(kind)?;
            }
        }
        Some(())
    }

    /// `!operand`, as a 0/1 word.
    // Cost: O(n), n = nodes of `operand`.
    fn compile_not(&mut self, operand: &Expr) -> Option<()> {
        self.compile_truth(operand)?;
        self.ops.push(TrOp::NotI);
        Some(())
    }

    /// Compile an operator [`is_truth_expr`] admits for its value: a `Bool`.
    // Cost: O(n), n = nodes of `e`.
    pub(super) fn compile_bool(&mut self, e: &Expr) -> Option<TrKind> {
        self.compile_truth(e)?;
        self.ops.push(TrOp::BoxB);
        // The last operand may have been an `nqp::` op; the `Bool` is not one.
        self.nqp_sourced = false;
        self.nqp_int_result = false;
        Some(TrKind::Obj)
    }

    /// Compile `e` where `want` is the kind of its consumer: a truth value a
    /// native consumer takes is the 0/1 word itself (`my int $y = $x < 3`).
    // Cost: O(n), n = nodes of `e`.
    pub(super) fn compile_expr_for(&mut self, e: &Expr, want: TrKind) -> Option<TrKind> {
        if want.is_native() && is_truth_expr(e) {
            self.compile_truth(e)?;
            self.nqp_sourced = false;
            self.nqp_int_result = false;
            return Some(TrKind::Int);
        }
        self.compile_expr(e)
    }
}

/// Whether `e` is an operator whose Raku value is a `Bool` that TRIR computes
/// as a 0/1 word: `!`, a comparison, or a `&&`/`||` chain of them.
// Cost: O(n), n = length of the `&&`/`||` chain.
pub(super) fn is_truth_expr(e: &Expr) -> bool {
    let mut e = e.peel_parens();
    while let Expr::Binary {
        left,
        op: TokenKind::AndAnd | TokenKind::OrOr,
        right,
        ..
    } = e
    {
        if !is_bool_operator(right.peel_parens()) {
            return false;
        }
        e = left.peel_parens();
    }
    is_bool_operator(e)
}

fn is_bool_operator(e: &Expr) -> bool {
    match e {
        Expr::Unary { op, .. } => *op == TokenKind::Bang,
        Expr::Binary { op, .. } => is_comparison(op),
        _ => false,
    }
}

/// Whether [`TrirCompiler::compile_truth`] reads `e` without boxing it.
// Cost: O(1) past the parentheses.
pub(super) fn reads_as_truth(e: &Expr) -> bool {
    let e = e.peel_parens();
    is_bool_operator(e)
        || matches!(
            e,
            Expr::Binary {
                op: TokenKind::AndAnd | TokenKind::OrOr,
                ..
            }
        )
}

fn is_comparison(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::EqEq
            | TokenKind::BangEq
            | TokenKind::Lt
            | TokenKind::Lte
            | TokenKind::Gt
            | TokenKind::Gte
    )
}
