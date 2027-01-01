//! Which variables of a light closure body are elements of a list literal
//! (`{ ($_, $k) }`, ADR-23784 step 5, #17497).
//!
//! A list holds the container of a variable it is made of, so the element is
//! compiled as the variable's read and a `WrapVarRef`, whose consumer looks
//! the variable up by name. The light call has no names. It does hold the
//! container of a captured variable (the upvalue cell), and it knows where the
//! topic of its block came from, so an element that is one of those needs no
//! lookup, once it is certain that a list literal is what takes it.

use crate::opcode::{CompiledCode, OpCode};

/// The operands an op takes from the stack and the results it leaves, for the
/// ops an element of a list literal is made of; `None` for any other.
// Cost: O(1).
fn stack_effect(op: &OpCode) -> Option<(usize, usize)> {
    Some(match op {
        OpCode::LoadConst(_)
        | OpCode::LoadNil
        | OpCode::LoadTrue
        | OpCode::LoadFalse
        | OpCode::GetLocal(_)
        | OpCode::GetUpvalue { .. }
        | OpCode::GetBareWord(..)
        | OpCode::GetGlobal(..) => (0, 1),
        OpCode::WrapVarRef { .. }
        | OpCode::Decont
        | OpCode::ContainerizePair
        | OpCode::BoolCoerce
        | OpCode::NumCoerce
        | OpCode::StrCoerce
        | OpCode::Not
        | OpCode::Negate
        | OpCode::MakeListSlip(0)
        | OpCode::IndexUpvalue { .. }
        | OpCode::KeyUpvalue { .. } => (1, 1),
        OpCode::MakePair
        | OpCode::Add
        | OpCode::Sub
        | OpCode::Mul
        | OpCode::Div
        | OpCode::Mod
        | OpCode::Pow
        | OpCode::NativeIntArithmetic { .. }
        | OpCode::IntDiv
        | OpCode::IntMod
        | OpCode::Concat
        | OpCode::NumEq
        | OpCode::NumNe
        | OpCode::NumLt
        | OpCode::NumLe
        | OpCode::NumGt
        | OpCode::NumGe
        | OpCode::StrEq
        | OpCode::StrNe
        | OpCode::MakeRange
        | OpCode::Index { .. } => (2, 1),
        OpCode::MarkAccessorRefContext => (0, 0),
        OpCode::StringConcat(n) | OpCode::MakeArray(n) | OpCode::MakeRealArray(n) => {
            (*n as usize, 1)
        }
        OpCode::CallMethod { arity, .. } | OpCode::CallMethodMut { arity, .. } => {
            (*arity as usize + 1, 1)
        }
        OpCode::CallFunc { arity, .. } => (*arity as usize, 1),
        _ => return None,
    })
}

/// Whether the value the op at `ip` leaves on the stack becomes an element of
/// a list literal, or the value of a pair (`{ $_ => $k }`), untouched by
/// anything before it. Both hold the variable's container.
// Cost: O(e), e = the ops of the elements after it.
pub(crate) fn feeds_list(code: &CompiledCode, ip: usize) -> bool {
    let mut above = 0usize;
    for op in &code.ops[ip + 1..] {
        let Some((takes, leaves)) = stack_effect(op) else {
            return false;
        };
        if takes > above {
            return matches!(op, OpCode::MakeArray(_))
                || matches!(op, OpCode::MakePair) && above == 0;
        }
        above = above - takes + leaves;
    }
    false
}

/// Whether the variable the `WrapVarRef` at `ip` names is the body's value
/// (`{ $n++; $_ }`), which is its container.
// Cost: O(1).
pub(crate) fn ends_body(code: &CompiledCode, ip: usize) -> bool {
    matches!(code.ops.get(ip + 1), Some(OpCode::CaptureVarCell)) && code.ends_body_at(ip + 2)
}
