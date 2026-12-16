//! The call-site conversion NQP applies to a typed list op's native operand
//! (`push_i` / `push_n` / `push_s`, `unshift_i` / `unshift_n`, `bindpos_*`):
//! a native register or literal of another kind is converted to the slot's
//! kind (#21017, #21124). The runtime ops then unbox their operand strictly,
//! as MoarVM does, so a boxed value of the wrong type is still refused.

use super::*;

impl Compiler {
    /// The native kind (`'i'`, `'n'`, `'s'`) `arg` holds at the call site,
    /// and whether it is a literal: a numeric or string literal, a variable
    /// declared with a native type, or an `nqp::` op answering a native.
    // Cost: O(1) (one local-type lookup).
    fn nqp_operand_native_kind(&self, arg: &Expr) -> Option<(char, bool)> {
        match arg {
            Expr::Literal(v) => match v.view() {
                crate::ast::LitView::Int(_) => Some(('i', true)),
                crate::ast::LitView::Num(_) => Some(('n', true)),
                crate::ast::LitView::Str(_) => Some(('s', true)),
                _ => None,
            },
            Expr::Var(var) => self
                .local_types
                .get(var)
                .and_then(|t| super::nqp_container_test::native_kind_of_type(t))
                .map(|k| (k, false)),
            Expr::Call { name, .. } => {
                let op = name.as_str().strip_prefix("nqp::")?;
                if crate::nqp_op_ids::nqp_op_returns_int(op) {
                    Some(('i', false))
                } else if crate::nqp_op_ids::nqp_op_returns_num(op) {
                    Some(('n', false))
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    /// After compiling operand `i` of `nqp::<op>`, emit the conversion NQP
    /// applies when it is a typed list op's native operand of another kind.
    /// A `str` slot stringifies a native int or num register; an `int` or
    /// `num` slot converts a native register of the other numeric kind or a
    /// `str` (and a string or integer literal). A `num` literal for an `int`
    /// slot stays boxed and is refused at run time, as in rakudo.
    // Cost: O(1).
    pub(super) fn emit_nqp_native_operand_coercion(&mut self, op: &str, i: usize, arg: &Expr) {
        let Some((idx, to)) = crate::nqp_op_ids::nqp_value_operand_native(op) else {
            return;
        };
        if idx != i {
            return;
        }
        let Some((from, literal)) = self.nqp_operand_native_kind(arg) else {
            return;
        };
        if to == 's' {
            if !literal && matches!(from, 'i' | 'n') {
                self.code.emit(OpCode::StrCoerce);
            }
            return;
        }
        if literal && from == 'n' {
            return;
        }
        if let Some(coerce) = crate::nqp_op_ids::nqp_native_coerce_op(from, to)
            && let Some(id) = crate::runtime::nqp_op_ids::nqp_op_id(coerce)
        {
            self.code.emit(OpCode::NqpOp { id, arity: 1 });
        }
    }
}
