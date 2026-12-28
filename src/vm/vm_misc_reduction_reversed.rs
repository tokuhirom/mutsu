//! `[\Rop]`: the scan form of a reversed operator that is list- or
//! chain-associative.

use super::*;
use crate::compiled_operator::ReductionSpec;

/// Whether `[\Rop]` hands out the reversed prefixes of its list: `[\Rmin] 1,
/// 2, 3` reduces `1`, then `2, 1`, then `3, 2, 1`. The `R` of a
/// left-associative operator makes it right-associative, so its scan starts
/// with the last value; a list- or chain-associative one stays what it is.
// Cost: O(k), k = length of `op`.
pub(super) fn reversed_scan_goes_forward(op: &str) -> bool {
    matches!(
        op,
        "min"
            | "max"
            | "minmax"
            | "|"
            | "&"
            | "^"
            | "^^"
            | "xor"
            | ","
            | "orelse"
            | "andthen"
            | "notandthen"
            | "..."
            | "...^"
            | "^..."
            | "^...^"
    ) || op.starts_with(['Z', 'X'])
        || crate::vm::vm_misc_reduction_setop::is_set_reduction_op(op)
        || crate::runtime::is_chain_comparison_op(op)
}

impl Interpreter {
    /// The values of `[\Rop] list` for an operator whose scan goes forward
    /// ([`reversed_scan_goes_forward`]); `spec` is the reduction's.
    // Cost: O(n) comparisons for a chaining operator, else O(n^2) applications
    // of the operator, n = values in `list`.
    pub(super) fn reversed_prefix_reductions(
        &mut self,
        code: Option<&CompiledCode>,
        spec: ReductionSpec,
        list: &[Value],
        chains: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let fold = ReductionSpec {
            scan: false,
            item_operand: false,
            ..spec
        };
        // A chain of no comparisons holds.
        if chains && list.is_empty() {
            return Ok(vec![Value::TRUE]);
        }
        let mut rows: Vec<Value> = Vec::with_capacity(list.len());
        for n in 1..=list.len() {
            if chains && n == 1 {
                rows.push(Value::TRUE);
                continue;
            }
            let from = if chains {
                if rows.last().is_some_and(|held| !held.truthy()) {
                    rows.push(Value::FALSE);
                    continue;
                }
                // The earlier pairs hold.
                n.saturating_sub(2)
            } else {
                0
            };
            self.stack.push(Value::array(list[from..n].to_vec()));
            // One list is one operand, whose values keep their order.
            let fold = ReductionSpec {
                reverse: fold.reverse && n > 1,
                ..fold
            };
            self.exec_reduction_op(code, fold, None)?;
            let row = self.stack.pop().unwrap_or(Value::NIL);
            // `2 notandthen 1` is empty, and so is what comes after it.
            if matches!(row.view(), ValueView::Slip(items) if items.is_empty()) {
                break;
            }
            rows.push(row);
        }
        Ok(rows)
    }

    /// What the scan of `op` hands out for its first value: `[op]` of that one.
    // Cost: O(e), e = elements of `value`.
    pub(super) fn first_of_scan(
        &mut self,
        code: Option<&CompiledCode>,
        op: &str,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        if crate::runtime::is_chain_comparison_op(op) {
            return Ok(Value::TRUE);
        }
        if crate::vm::vm_misc_reduction_setop::is_set_reduction_op(op) {
            return self.set_reduction_one_arg(op, value.clone());
        }
        match op {
            "minmax" => self.minmax_of(std::iter::once(value)),
            "min" | "max" => self.extreme_of_one(op, value.clone()),
            "," => Ok(Value::array(vec![value.clone()])),
            _ if op.starts_with(['X', 'Z']) => {
                self.stack.push(Value::array(vec![value.clone()]));
                self.exec_reduction_op(code, ReductionSpec::lower(op), None)?;
                Ok(self.stack.pop().unwrap_or(Value::NIL))
            }
            _ => Ok(value.clone()),
        }
    }
}
