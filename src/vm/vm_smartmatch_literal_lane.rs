//! The `$x ~~ 3` / `$x ~~ 'a'` lane of `SmartMatchExpr`.
//!
//! The general op topicalizes the left side, publishes the names the right
//! side may read and dispatches on both shapes. An integer matched against an
//! integer literal, or a string against a string literal, is one comparison
//! that runs no code and sets no `$/`.

use super::*;

/// What `left ~~ right` answers for two machine numbers of one type, `None`
/// for anything else. `NaN` matches itself, though it is not equal to itself.
// Cost: O(1).
#[inline]
pub(super) fn plain_number_match(left: &Value, right: &Value) -> Option<bool> {
    if let (Some(a), Some(b)) = (left.as_num(), right.as_num()) {
        return Some(a == b || (a.is_nan() && b.is_nan()));
    }
    Some(left.as_int()? == right.as_int()?)
}

impl Interpreter {
    /// Run the `SmartMatchExpr` at `*ip` as a plain comparison when its right
    /// side is an `Int` or `Str` literal and the value on the stack is of the
    /// same kind. `false`, having done nothing, otherwise.
    // Cost: O(1) for integers, O(s) for strings, s = the shorter length.
    pub(super) fn try_smart_match_literal_lane(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        rhs_end: u32,
        negate: bool,
        lhs: Option<&crate::opcode::SmartMatchLhs>,
    ) -> bool {
        use crate::opcode::SmartMatchLhs;
        let rhs_end = rhs_end as usize;
        if rhs_end != *ip + 2 {
            return false;
        }
        let Some(OpCode::LoadConst(idx)) = code.ops.get(*ip + 1) else {
            return false;
        };
        // A native variable's value answers for its container
        // (`direct_native_lhs_match`).
        if !matches!(
            lhs,
            None | Some(SmartMatchLhs::Var {
                boxed_native: false,
                native_declared: None,
                ..
            })
        ) {
            return false;
        }
        let literal = &code.constants[*idx as usize];
        let Some(left) = self.stack.last() else {
            return false;
        };
        let matched = if let Some(literal) = literal.as_int() {
            let Some(left) = left.as_int() else {
                return false;
            };
            left == literal
        } else {
            match (left.view(), literal.view()) {
                (ValueView::Str(left), ValueView::Str(literal)) => **left == **literal,
                _ => return false,
            }
        };
        self.stack.pop();
        self.stack.push(Value::truth(matched != negate));
        *ip = rhs_end;
        true
    }
}
