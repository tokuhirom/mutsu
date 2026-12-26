//! What a light closure body does with the elements of its `|c` parameter
//! (#17497).
//!
//! A `|c` Capture holds the containers of the arguments, so that `c[0] = 5`
//! and `f(|c)` reach the caller's variables. Finding the container of an
//! argument is the call site's knowledge, which a loop or a built-in that calls
//! the block does not pass on. A body that only computes with the elements
//! cannot tell a container from its value.

use crate::opcode::{CompiledCode, OpCode};

/// Whether the body uses its `|c` in `slot` only for `c.elems` and for elements
/// (`c[0]`) that are operands of an operator, and does nothing between that
/// could store into a variable an argument is.
// Cost: O(n), n = the body's ops.
pub(crate) fn computes_with_elements(cc: &CompiledCode, slot: u32) -> bool {
    let is_capture = |op: Option<&OpCode>| matches!(op, Some(OpCode::GetLocal(s)) if *s == slot);
    let on_capture = |ip: usize, back: usize| ip >= back && is_capture(cc.ops.get(ip - back));
    // The body's value is an operator's or a method's, not an element.
    if !cc
        .ops
        .last()
        .is_some_and(|op| is_operator(op) || matches!(op, OpCode::CallMethodMut { .. }))
    {
        return false;
    }
    cc.ops.iter().enumerate().all(|(ip, op)| match op {
        OpCode::GetLocal(s) if *s == slot => {
            matches!(cc.ops.get(ip + 1), Some(OpCode::CallMethodMut { .. }))
                || matches!(
                    cc.ops.get(ip + 2),
                    Some(OpCode::Index {
                        is_positional: true
                    })
                )
        }
        OpCode::Index {
            is_positional: true,
        } => on_capture(ip, 2),
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(target),
            modifier_idx: None,
            quoted: false,
            ..
        } => {
            *target == slot
                && on_capture(ip, 1)
                && cc.const_sym(*name_idx).with_str(|name| name == "elems")
        }
        OpCode::GetLocal(_)
        | OpCode::LoadConst(_)
        | OpCode::GetUpvalue { .. }
        | OpCode::GetUpvalueDeferred { .. }
        | OpCode::LexImportBuiltinOp { .. } => true,
        op => is_operator(op),
    })
}

/// The operators that answer a value computed from their operands' values.
// Cost: O(1).
pub(crate) fn is_operator(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::Negate
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::DivisibleBy
            | OpCode::NotDivisibleBy
            | OpCode::Not
            | OpCode::BoolCoerce
            | OpCode::NumCoerce
            | OpCode::StrCoerce
            | OpCode::Concat
            | OpCode::StringConcat(_)
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::StrLt
            | OpCode::StrGt
            | OpCode::StrLe
            | OpCode::StrGe
            | OpCode::Spaceship
            | OpCode::Cmp
            | OpCode::Leg
            | OpCode::Gcd
            | OpCode::Lcm
            | OpCode::Before
            | OpCode::After
            | OpCode::Eqv
            | OpCode::StringRepeat
    )
}
