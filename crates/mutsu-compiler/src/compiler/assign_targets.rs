//! Element-wise assignment (`»+=»`, `X+=`, `Z=`) into a left side that is not a
//! plain variable: see `OpCode::AssignTargets` (#23204).

use super::*;
use crate::opcode::ThroughSource;
use crate::symbol::Symbol;

impl Compiler {
    /// Whether a hyper assignment stores its result into the variable `left`
    /// names, or into a slice of one that may hold no element containers to
    /// store through: an undefined scalar the store makes a hash
    /// (`my $h; $h<a b> »=» 7`), or a `SetHash`.
    // Cost: O(1).
    pub(super) fn is_named_assign_target(left: &Expr) -> bool {
        match left {
            Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Var(_) => true,
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                matches!(target.as_ref(), Expr::Var(_) | Expr::HashVar(_))
                    && (*is_positional || !matches!(index.as_ref(), Expr::Whatever))
            }
            _ => false,
        }
    }

    /// Compile `left` as the containers it denotes, the way the operand of
    /// `return-rw` is: a subscript yields the element containers, an `is rw`
    /// accessor the attribute's.
    // Cost: O(n), n = size of `left`.
    pub(super) fn compile_assign_targets(&mut self, left: &Expr, hyper: bool) {
        // `%h{*}` denotes the containers of all the values, as `%h.values` does.
        let values;
        let mut left = left;
        if let Expr::Index {
            target,
            index,
            is_positional: false,
            ..
        } = left
            && matches!(index.as_ref(), Expr::Whatever)
        {
            values = Expr::MethodCall {
                target: target.clone(),
                name: Symbol::intern("values"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            left = &values;
        }
        // `@a»[0] »+=» 1`: the elements the subscripts name.
        let cells = matches!(left, Expr::HyperMethodCall { .. })
            .then(|| super::list_item_cells::containers_source(left))
            .flatten();
        let left = cells.as_ref().unwrap_or(left);
        let elems_only = std::mem::replace(&mut self.rw_tail_elems_only, false);
        let block = std::mem::replace(&mut self.rw_tail_block, false);
        self.compile_return_rw_arg(left);
        self.rw_tail_elems_only = elems_only;
        self.rw_tail_block = block;
        self.code.emit(OpCode::AssignTargets { hyper });
    }

    /// `LEFT »OP=» RIGHT` through the containers of `left`; `base_op` is the
    /// operator without its `=` (`=` itself for `»=»`).
    // Cost: O(n), n = size of the operands.
    pub(super) fn compile_hyper_assign_through(
        &mut self,
        base_op: &str,
        left: &Expr,
        right: &Expr,
        dwim_left: bool,
        dwim_right: bool,
    ) {
        let op = Symbol::intern(base_op);
        self.compile_assign_targets(left, true);
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::DerefContainer);
        self.compile_expr(right);
        // Only a right side that sets the length can be the longer one.
        // Its cycled steps apply the operator again, so keep the right side.
        let cycled_right = (dwim_left && !dwim_right && base_op != "=").then(|| {
            let name = format!("__mutsu_tmp_hyper_rhs_{}", self.code.constants.len());
            let idx = self.code.add_constant(Value::str(name));
            self.code.emit(OpCode::Dup);
            self.code.emit(OpCode::SetGlobal(idx));
            idx
        });
        self.emit_lex_import_meta(op);
        if base_op != "=" {
            self.code.note_compound_op(self.code.ops.len());
        }
        self.code.emit(OpCode::HyperOp {
            op,
            dwim_left,
            dwim_right,
        });
        let source = match cycled_right {
            Some(idx) => {
                self.code.emit(OpCode::GetGlobal(idx));
                ThroughSource::Cycled(op)
            }
            None => ThroughSource::Hyper,
        };
        self.code.emit(OpCode::AssignThroughTargets(source));
    }
}
