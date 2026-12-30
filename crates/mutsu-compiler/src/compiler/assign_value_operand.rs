//! An assignment read only for its value: `($i = $i + 1) < $n`,
//! `while $line = @lines.shift { ... }`.
//!
//! An assignment expression says which variable its value is of
//! ([`OpCode::TagContainerRef`]), for a consumer that writes back to it
//! (`($x = 5)++`, `given ($x = 5) { $_++ }`). The tag names the variable, so
//! the variable is kept reachable by name, which costs every later store to
//! it and keeps its loops out of the specialized bodies (#15786). An
//! arithmetic or comparison operator and a condition's test only read the
//! value: for them the assignment is compiled without the tag.

use super::*;

impl Compiler {
    /// Whether `operand` is an assignment to a scalar variable, or the update
    /// of one, whose tag [`Self::compile_expr_assign`] can leave out.
    // Cost: O(d), d = parentheses around it.
    fn is_scalar_assignment(operand: &Expr) -> bool {
        let scalar = |name: &str| !name.starts_with(['@', '%', '&', '.', '\\']);
        match operand.peel_parens() {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => scalar(name),
            Expr::CompoundAssign { op, expanded, .. } => {
                op != ".="
                    && matches!(expanded.as_ref(), Expr::AssignExpr { name, is_bind: false, .. }
                        if scalar(name))
            }
            _ => false,
        }
    }

    /// Compile an operand of an operator that reads only its value when
    /// `value_only` (`reads_operand_values_only`).
    // Cost: that of `compile_expr`.
    pub(super) fn compile_operand(&mut self, operand: &Expr, value_only: bool) {
        self.assign_value_only = value_only && Self::is_scalar_assignment(operand);
        self.compile_expr(operand);
        self.assign_value_only = false;
    }

    /// Whether the `nqp::` op `op` is an arithmetic or a comparison op on
    /// native operands, which reads them only for their values.
    // Cost: O(|op|).
    pub(super) fn nqp_op_reads_values(op: &str) -> bool {
        let name = ["_i", "_n", "_s"]
            .iter()
            .find_map(|kind| op.strip_suffix(kind));
        matches!(
            name,
            Some(
                "islt"
                    | "isle"
                    | "isgt"
                    | "isge"
                    | "iseq"
                    | "isne"
                    | "cmp"
                    | "add"
                    | "sub"
                    | "mul"
                    | "div"
                    | "mod"
                    | "neg"
                    | "abs"
                    | "bitand"
                    | "bitor"
                    | "bitxor"
            )
        )
    }

    /// Compile a condition whose value is tested and then dropped.
    // Cost: that of `compile_condition_expr`.
    pub(super) fn compile_tested_condition(&mut self, cond: &Expr) {
        self.assign_value_only = Self::is_scalar_assignment(cond);
        self.compile_condition_expr(cond);
        self.assign_value_only = false;
    }

    /// Say that the value on the stack is that of the variable `name`, just
    /// assigned, unless only the value is read.
    // Cost: O(1).
    pub(super) fn emit_assigned_tag(&mut self, name: &str, value_only: bool) {
        let source_slot = self.local_map.get(name).copied();
        if value_only && source_slot.is_some() {
            return;
        }
        let name_idx = self.variable_name_constant(name);
        self.code
            .emit(OpCode::TagContainerRef(name_idx, source_slot));
    }
}
