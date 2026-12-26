//! Emit `OpCode::StrEqLocalConst` for `$local eq 'literal'` (ADR-18357 D1).

use super::*;

impl Compiler {
    /// Compile `left OP right` as a fused `StrEqLocalConst` when `OP` is `eq`
    /// or `ne`, `left` is a plain lexical that compiles to a bare `GetLocal`
    /// and `right` is a `Str` literal. Inside a lexical-import scope the
    /// fused op takes the operator's `LexImportBuiltinOp` prefix, as the
    /// unfused `StrEq` would (its slow arm consults the scoped candidates
    /// through `user_infix_override`, #18211). Returns `false`, having emitted nothing, when the shape does not
    /// qualify; `true` once it has compiled the whole expression, fused or
    /// not.
    // Cost: O(1) beyond compiling the operands.
    pub(super) fn try_emit_str_eq_local_const(
        &mut self,
        opcode: &OpCode,
        left: &Expr,
        right: &Expr,
    ) -> bool {
        let negate = match opcode {
            OpCode::StrEq => false,
            OpCode::StrNe => true,
            _ => return false,
        };
        let (Expr::Var(name), Expr::Literal(literal)) = (left, right) else {
            return false;
        };
        if literal.as_str().is_none()
            || !Self::is_plain_lexical_name(name)
            || !self.local_map.contains_key(name)
        {
            return false;
        }
        let start = self.code.ops.len();
        self.compile_expr(left);
        // Only a read that compiled to exactly one `GetLocal` is fused: any
        // other read (a sigilless alias, an outer write target, a captured
        // upvalue) keeps its own ops. Nothing can have recorded a jump target
        // at the `GetLocal` (it was emitted just now, with no statement
        // boundary after it), and a jump to its index lands on the fused op,
        // which does what falling through `GetLocal` did.
        if self.code.ops.len() == start + 1
            && let OpCode::GetLocal(slot) = self.code.ops[start]
        {
            let const_idx = self
                .code
                .add_constant(crate::value::Value::from(literal.clone()));
            let fused = OpCode::StrEqLocalConst {
                slot,
                const_idx,
                negate,
            };
            // The prefix takes the `GetLocal`'s index and the fused op follows
            // it, so the prefix scopes exactly the op after it.
            match self.lex_import_builtin_infix_prefix(opcode) {
                Some(prefix) => {
                    self.code.ops[start] = prefix;
                    self.code.emit(fused);
                }
                None => self.code.ops[start] = fused,
            }
            self.note_fused_operands(left, right);
            return true;
        }
        self.compile_expr(right);
        self.emit_lex_import_builtin_op(opcode);
        self.note_numeric_operands(opcode, Some(left), right);
        self.code.emit(opcode.clone());
        true
    }

    /// Compile `$a OP $b` as a fused `StrCmpLocals` when `OP` is one of the
    /// six string comparisons and both operands are plain lexicals that each
    /// compile to a bare `GetLocal`. Same contract as
    /// [`Self::try_emit_str_eq_local_const`]: `false` with nothing emitted
    /// when the shape does not qualify, `true` once the whole expression is
    /// compiled, fused or not.
    // Cost: O(1) beyond compiling the operands.
    pub(super) fn try_emit_str_cmp_locals(
        &mut self,
        opcode: &OpCode,
        left: &Expr,
        right: &Expr,
    ) -> bool {
        let kind: u8 = match opcode {
            OpCode::StrEq => 0,
            OpCode::StrNe => 1,
            OpCode::StrLt => 2,
            OpCode::StrGt => 3,
            OpCode::StrLe => 4,
            OpCode::StrGe => 5,
            _ => return false,
        };
        let (Expr::Var(lname), Expr::Var(rname)) = (left, right) else {
            return false;
        };
        if !Self::is_plain_lexical_name(lname)
            || !Self::is_plain_lexical_name(rname)
            || !self.local_map.contains_key(lname)
            || !self.local_map.contains_key(rname)
        {
            return false;
        }
        let start = self.code.ops.len();
        self.compile_expr(left);
        let left_slot = match (self.code.ops.len() == start + 1).then(|| &self.code.ops[start]) {
            Some(OpCode::GetLocal(slot)) => Some(*slot),
            _ => None,
        };
        let mid = self.code.ops.len();
        self.compile_expr(right);
        // Both reads must be exactly one `GetLocal` each (see
        // `try_emit_str_eq_local_const` for why a jump to either index is
        // safe to land on the fused op).
        if let Some(left_slot) = left_slot
            && self.code.ops.len() == mid + 1
            && let OpCode::GetLocal(right_slot) = self.code.ops[mid]
        {
            // Overwrite the two reads in place (`op_lines` stays in step):
            // the prefix, when there is one, takes the first read's index.
            let fused = OpCode::StrCmpLocals {
                left: left_slot,
                right: right_slot,
                kind,
            };
            match self.lex_import_builtin_infix_prefix(opcode) {
                Some(prefix) => {
                    self.code.ops[start] = prefix;
                    self.code.ops[mid] = fused;
                }
                None => {
                    self.code.ops[start] = fused;
                    self.code.ops.truncate(mid);
                    self.code.op_lines.truncate(mid);
                }
            }
            self.note_fused_operands(left, right);
            return true;
        }
        self.emit_lex_import_builtin_op(opcode);
        self.note_numeric_operands(opcode, Some(left), right);
        self.code.emit(opcode.clone());
        true
    }
}
