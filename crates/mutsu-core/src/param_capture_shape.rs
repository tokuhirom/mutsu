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

/// How a light body uses its plain `\\a` parameters.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct ValueParams {
    /// The slots of those it only computes with, one bit each: whether such a
    /// parameter is bound to the argument's container or to its value makes no
    /// difference to the body.
    pub slots: u64,
    /// One of them is read after an operator has run. Only an operand with
    /// code of its own (an object's `Numeric`) could have stored into the
    /// caller's variable by then.
    pub read_after_operator: bool,
}

/// The [`ValueParams`] of a body with `params` parameters. None are when the
/// body does anything but compute, or may answer one of them.
// Cost: O(p + n), p = params, n = the body's ops.
pub(crate) fn value_params(cc: &CompiledCode, params: u32) -> ValueParams {
    let mut slots = 0u64;
    for (slot, name) in cc.locals.iter().take(params.min(64) as usize).enumerate() {
        if name.starts_with('\\') {
            slots |= 1 << slot;
        }
    }
    let is_value = |slot: u32| slot < 64 && slots & (1 << slot) != 0;
    if slots == 0 {
        return ValueParams::default();
    }
    // What the next op does with a value just pushed: an operator takes it, a
    // popping test drops it, and anything else may hand it out.
    let stays_inside = |ip: usize| {
        !cc.ops.get(ip + 1).is_none_or(|next| {
            matches!(
                next,
                OpCode::Dup | OpCode::Jump(_) | OpCode::JumpIfTrue(_) | OpCode::JumpIfNotNil(_)
            )
        })
    };
    let mut operated = false;
    let mut read_after_operator = false;
    for (ip, op) in cc.ops.iter().enumerate() {
        let computes = match op {
            OpCode::GetLocal(slot) if is_value(*slot) => {
                read_after_operator |= operated;
                stays_inside(ip)
            }
            OpCode::Index { .. } => stays_inside(ip),
            OpCode::GetLocal(_)
            | OpCode::LoadConst(_)
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::GetUpvalue { .. }
            | OpCode::GetUpvalueDeferred { .. }
            | OpCode::LexImportBuiltinOp { .. }
            | OpCode::ReplaceBelow(_)
            | OpCode::Dup
            | OpCode::Pop
            | OpCode::Jump(_)
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_) => true,
            OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                target_slot: Some(target),
                modifier_idx: None,
                quoted: false,
                ..
            } => {
                is_value(*target)
                    && cc.const_sym(*name_idx).with_str(|name| {
                        matches!(name, "elems" | "chars" | "abs" | "sqrt" | "uc" | "lc")
                    })
            }
            op => is_operator(op),
        };
        if !computes {
            return ValueParams::default();
        }
        operated |= is_operator(op) || matches!(op, OpCode::Index { .. });
    }
    ValueParams {
        slots,
        read_after_operator,
    }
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
            | OpCode::NativeIntArithmetic { .. }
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
