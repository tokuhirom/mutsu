//! TRIR's half of NQP's call-site conversion of a typed list op's native
//! operand (`push_i` / `push_n` / `push_s`, `unshift_*`, `bindpos_*`): the
//! bytecode compiler's `emit_nqp_native_operand_coercion` emits the same
//! conversions, so the two tiers agree (#21124).

use super::TrirCompiler;
use crate::ast::Expr;
use crate::trir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// After compiling operand `i` of `nqp::<op>` to `got`: when it is a typed
    /// list op's native operand, convert a native of another kind as NQP
    /// does — int to num and num to int in the native banks, a native `str`
    /// (a `str` slot or a string literal) through `coerce_si` / `numify`, and
    /// a native num to a `str` slot through `coerce_ns`. A `num` literal for
    /// an `int` slot stays boxed and is refused at run time, as in rakudo.
    /// Answers the operand's kind after the conversion.
    // Cost: O(1).
    pub(super) fn nqp_native_operand_kind_fix(
        &mut self,
        op: &str,
        i: usize,
        a: &Expr,
        got: TrKind,
    ) -> Option<TrKind> {
        let Some((idx, to)) = crate::nqp_op_ids::nqp_value_operand_native(op) else {
            return Some(got);
        };
        if idx != i {
            return Some(got);
        }
        let num_literal =
            matches!(a, Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Num(_)));
        match (got, to) {
            (TrKind::Int, 'n') => {
                self.ops.push(TrOp::IntToNum);
                Some(TrKind::Num)
            }
            (TrKind::Num, 'i') if !num_literal => {
                self.ops.push(TrOp::NumToInt);
                Some(TrKind::Int)
            }
            (TrKind::Num, 's') if !num_literal => {
                self.coerce(TrKind::Num, TrKind::Obj)?;
                self.push_nqp_coerce("coerce_ns")?;
                Some(TrKind::Obj)
            }
            (TrKind::Obj, 'i' | 'n') if self.is_native_str_operand(a) => {
                self.push_nqp_coerce(crate::nqp_op_ids::nqp_native_coerce_op('s', to)?)?;
                Some(TrKind::Obj)
            }
            _ => Some(got),
        }
    }

    /// One `nqp::<op>($x)` call on the boxed value on top of the stack.
    // Cost: O(1).
    fn push_nqp_coerce(&mut self, op: &str) -> Option<()> {
        let id = crate::runtime::nqp_op_ids::nqp_op_id(op)?;
        self.ops.push(TrOp::NqpOpGen { id, arity: 1 });
        Some(())
    }

    /// Whether `a` is a native `str`: a string literal, or a slot declared
    /// `str`.
    // Cost: O(1).
    fn is_native_str_operand(&self, a: &Expr) -> bool {
        match a {
            Expr::Literal(v) => matches!(v.view(), crate::ast::LitView::Str(_)),
            Expr::Var(n) => self
                .binding_of(n)
                .is_some_and(|b| b.kind == TrKind::Obj && self.native_str_slots.contains(&b.slot)),
            _ => false,
        }
    }
}
