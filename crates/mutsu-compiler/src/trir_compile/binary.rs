//! Binary operators in a TRIR body: short-circuit logic, concatenation,
//! and native arithmetic and comparison.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::token_kind::TokenKind;
use crate::trir_ir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// `a && b` / `a || b`, short-circuiting, on native int operands.
    ///
    /// Only there: the result is an OPERAND, not its truth value, and only an
    /// int is its own truth value. A boxed operand used to be narrowed to its
    /// truthiness, so `has-interp($s) && 'both'` answered `1`
    /// (`t/modules/import-export/imported-call-expression-prefix.t`); such an
    /// expression now declines, and the untyped path yields the operand.
    ///
    /// With `for_truth` only the truth of the result is read, so a comparison
    /// is an operand like an int.
    pub(super) fn compile_short_circuit(
        &mut self,
        and: bool,
        l: &Expr,
        r: &Expr,
        for_truth: bool,
    ) -> Option<TrKind> {
        let lk = self.compile_logic_operand(l, for_truth)?;
        if lk != TrKind::Int {
            self.note_decline(|| "a non-int left operand of && / ||".to_string());
            return None;
        }
        // The jump PEEKS: Raku's `&&`/`||` yield an OPERAND rather than a
        // boolean, and on the int bank the operand is its own truth value, so
        // the short-circuit result is the value already there.
        let jump_at = self.ops.len();
        self.ops.push(if and {
            TrOp::JumpIfFalseKeepI(0)
        } else {
            TrOp::JumpIfTrueKeepI(0)
        });
        self.ops.push(TrOp::PopI);
        let rk = self.compile_logic_operand(r, for_truth)?;
        if rk != TrKind::Int {
            self.note_decline(|| "a non-int right operand of && / ||".to_string());
            return None;
        }
        let end = self.ops.len() as u32;
        match &mut self.ops[jump_at] {
            TrOp::JumpIfFalseKeepI(x) | TrOp::JumpIfTrueKeepI(x) => *x = end,
            _ => return None,
        }
        Some(TrKind::Int)
    }

    /// An operand of [`Self::compile_short_circuit`].
    fn compile_logic_operand(&mut self, e: &Expr, for_truth: bool) -> Option<TrKind> {
        if for_truth && super::truth::reads_as_truth(e) {
            self.compile_truth(e)?;
            return Some(TrKind::Int);
        }
        let kind = self.compile_expr(e)?;
        Some(self.narrow_int_operand(kind))
    }

    /// Narrow a boxed operand that an int-returning `nqp::` op produced
    /// (`nqp::isge_i(...) && ...` through the generic op), whose value IS a
    /// native int; anything else keeps its kind.
    fn narrow_int_operand(&mut self, kind: TrKind) -> TrKind {
        if kind == TrKind::Obj && self.nqp_sourced && self.nqp_int_result {
            return self.narrow_nqp_result(kind);
        }
        kind
    }

    pub(super) fn compile_binary(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> Option<TrKind> {
        if matches!(op, TokenKind::AndAnd | TokenKind::OrOr) {
            return self.compile_short_circuit(*op == TokenKind::AndAnd, left, right, false);
        }
        self.compile_native_binary(left, op, right)
    }

    /// Every binary operator but `&&`/`||`. A comparison leaves its 0/1 word;
    /// `compile_truth` is what asks for one.
    pub(super) fn compile_native_binary(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> Option<TrKind> {
        if crate::compiler::late_writes::has_late_write(&[left, right]) {
            self.note_decline(|| format!("the right operand of {op:?} writes the left one"));
            return None;
        }
        // `=:=` between two operands that are never containers (a zen
        // slice, a literal, `True`/`False`) is object identity: the bytecode
        // compiler's `ContainerEq(0)` (ADR-20992 B.6). Any operand that names
        // a variable needs the container-aware forms, which TRIR does not
        // model.
        if matches!(op, TokenKind::Ident(name) if name == "=:=") {
            if !(is_bare_value(left) && is_bare_value(right)) {
                self.note_decline(|| "`=:=` on an operand that may be a container".to_string());
                return None;
            }
            let lk = self.compile_expr(left)?;
            self.coerce(lk, TrKind::Obj)?;
            let rk = self.compile_expr(right)?;
            self.coerce(rk, TrKind::Obj)?;
            self.ops.push(TrOp::SameObject);
            return Some(TrKind::Obj);
        }
        // `~` goes through the interpreter's own `Concat`, which is where a
        // user `infix:<~>` override is honoured — so TRIR neither reproduces
        // that rule nor has to prove nobody declared one.
        if matches!(op, TokenKind::Tilde) {
            let lk = self.compile_expr(left)?;
            self.coerce(lk, TrKind::Obj)?;
            let rk = self.compile_expr(right)?;
            self.coerce(rk, TrKind::Obj)?;
            self.ops.push(TrOp::ConcatBin);
            return Some(TrKind::Obj);
        }
        // An integer literal is a native `int` operand only while it fits in
        // 32 bits; a wider one is an `Int` (measured against rakudo:
        // `-> int $a { $a + 2147483647 }` wraps at the int64 edge, but
        // `$a + 2147483648` promotes to a big Int). Native `AddI`/`SubI`/`MulI`
        // would wrap, so such an expression declines to the untyped path,
        // whose `Int` arithmetic promotes. Comparisons cannot overflow and stay.
        if matches!(op, TokenKind::Plus | TokenKind::Minus | TokenKind::Star)
            && (is_wide_int_literal(left) || is_wide_int_literal(right))
        {
            self.note_decline(|| format!("an Int literal wider than 32 bits in {op:?}"));
            return None;
        }
        // Only arithmetic and comparison on operands the compiler already
        // proved native. A boxed operand declines: `+` on two boxed values is
        // full Raku multi-dispatch (a user `infix:<+>` may override it), and
        // reproducing that is not TRIR's job.
        let lk = self.compile_expr_for(left, TrKind::Int)?;
        let lk = self.narrow_nqp_result(lk);
        if !lk.is_native() {
            self.note_decline(|| format!("boxed left operand of {op:?}"));
            return None;
        }
        let rk = self.compile_expr_for(right, TrKind::Int)?;
        let rk = self.narrow_nqp_result(rk);
        if !rk.is_native() {
            self.note_decline(|| format!("boxed right operand of {op:?}"));
            return None;
        }
        // Widen to `num` when either side is one, exactly as Raku's own
        // native numeric promotion does.
        let want = if lk == TrKind::Num || rk == TrKind::Num {
            TrKind::Num
        } else {
            TrKind::Int
        };
        if rk != want {
            self.coerce(rk, want)?;
        }
        if lk != want {
            // The left operand is buried under the right one; Stage 1 does
            // not reorder the bank, so a mixed-kind pair with the NUM on the
            // right declines rather than emitting a swap.
            return None;
        }
        let (ops, result): (&[TrOp], TrKind) = match (want, op.clone()) {
            (TrKind::Int, TokenKind::Plus) => (&[TrOp::AddI], TrKind::Int),
            (TrKind::Int, TokenKind::Minus) => (&[TrOp::SubI], TrKind::Int),
            (TrKind::Int, TokenKind::Star) => (&[TrOp::MulI], TrKind::Int),
            (TrKind::Int, TokenKind::EqEq) => (&[TrOp::EqI], TrKind::Int),
            (TrKind::Int, TokenKind::BangEq) => (&[TrOp::NeI], TrKind::Int),
            (TrKind::Int, TokenKind::Lt) => (&[TrOp::LtI], TrKind::Int),
            (TrKind::Int, TokenKind::Lte) => (&[TrOp::LeI], TrKind::Int),
            (TrKind::Int, TokenKind::Gt) => (&[TrOp::GtI], TrKind::Int),
            (TrKind::Int, TokenKind::Gte) => (&[TrOp::GeI], TrKind::Int),
            (TrKind::Num, TokenKind::Plus) => (&[TrOp::AddN], TrKind::Num),
            (TrKind::Num, TokenKind::Minus) => (&[TrOp::SubN], TrKind::Num),
            (TrKind::Num, TokenKind::Star) => (&[TrOp::MulN], TrKind::Num),
            (TrKind::Num, TokenKind::Slash) => (&[TrOp::DivN], TrKind::Num),
            (TrKind::Num, TokenKind::EqEq) => (&[TrOp::EqN], TrKind::Int),
            (TrKind::Num, TokenKind::Lt) => (&[TrOp::LtN], TrKind::Int),
            (TrKind::Num, TokenKind::Lte) => (&[TrOp::LeN], TrKind::Int),
            (TrKind::Num, TokenKind::Gt) => (&[TrOp::GtN], TrKind::Int),
            (TrKind::Num, TokenKind::Gte) => (&[TrOp::GeN], TrKind::Int),
            // `int / int` is a `Rat` in Raku, not an integer division — it is
            // deliberately absent here. So is `%`: Raku's `%` takes the
            // divisor's sign (`-17 % 5 == 3`) where `ModI` is `nqp::mod_i`,
            // which takes the dividend's, and it raises its own error on a
            // zero divisor.
            _ => {
                self.note_decline(|| format!("operator {op:?} on {want:?}"));
                return None;
            }
        };
        self.ops.extend_from_slice(ops);
        Some(result)
    }
}

/// An integer literal outside the signed 32-bit range, which Raku types as
/// `Int` rather than as a native `int` operand.
fn is_wide_int_literal(e: &Expr) -> bool {
    matches!(e, Expr::Literal(v)
        if matches!(v.view(), crate::ast::LitView::Int(i) if i32::try_from(i).is_err()))
}

/// An operand of `=:=` that is never a container: a zen slice (`$x<>`), a
/// literal, or `True` / `False`.
// Cost: O(1).
fn is_bare_value(e: &Expr) -> bool {
    match e.peel_parens() {
        Expr::ZenSlice(_) | Expr::Literal(_) => true,
        Expr::BareWord(name) => matches!(name.as_str(), "True" | "False"),
        _ => false,
    }
}
