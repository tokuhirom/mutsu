//! `nqp::istype(EXPR, Type)` whose type operand compiles to a constant type
//! object becomes [`OpCode::NqpIsTypeC`] (`runtime::nqp_istype_site`).

use super::*;

impl Compiler {
    /// Compile `nqp::istype` with two positional operands. The operands
    /// compile in source order as for any nqp op; when the type operand
    /// turned out to be a lone `LoadConst` of a type object, that load is
    /// folded into an [`OpCode::NqpIsTypeC`] site, which carries the type
    /// object itself. Otherwise the plain [`OpCode::NqpOp`] is emitted.
    /// `false` (nothing emitted) for any other op or shape.
    // Cost: O(1) beyond compiling the operands.
    pub(super) fn try_compile_nqp_istype_site(&mut self, op: &str, id: u16, args: &[Expr]) -> bool {
        if op != "istype" || args.len() != 2 {
            return false;
        }
        let (tested, ty) = (&args[0], &args[1]);
        self.with_call_arg_decl_slot(tested, |c| c.compile_expr(tested));
        let before = self.code.ops.len();
        self.with_call_arg_decl_slot(ty, |c| c.compile_expr(ty));
        let type_name = match self.code.ops.get(before..) {
            Some([OpCode::LoadConst(idx)]) => match self.code.constants[*idx as usize].view() {
                crate::value::ValueView::Package(p) if !p.as_str().is_empty() => Some(p),
                _ => None,
            },
            _ => None,
        };
        match type_name {
            Some(type_name) => {
                // `op_lines` runs parallel to `ops`. Nothing jumps to the
                // popped load: it was the whole of the type operand, emitted
                // just now (an operand of several ops -- a ternary, a
                // statement list -- keeps the plain op).
                self.code.ops.pop();
                self.code.op_lines.pop();
                self.code.emit(OpCode::NqpIsTypeC(Box::new(
                    crate::runtime::nqp_istype_site::NqpIsTypeSite::new(type_name),
                )));
            }
            None => {
                self.code.emit(OpCode::NqpOp { id, arity: 2 });
            }
        }
        true
    }
}
