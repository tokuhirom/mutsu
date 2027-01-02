//! Compiling the ops a small nested `my sub` is made of (`vm_spec_body`):
//! `$x++`, `[$a, $b]`, `return ($a, $b)`, `%memo{$k} = v` and `@out.push(v)`
//! on the declaring routine's containers, and `return ... without $x`.
//! `vm_spec_exec_nested` runs them.

use super::vm_spec_body::SOp;
use super::vm_spec_body_ladder::LadderRegion;
use super::vm_spec_free::{SpecFree, read_index};
use super::*;
use crate::opcode::LexFreeKind;

/// `X with EXPR` / `X without EXPR` as one region of a compiled body: the ops
/// between a `GivenEnter` and its `GivenLeave`. The topic is held in a `my` of
/// the run. Every op of a region only computes, so a run that stops in one is
/// continued by the frame from the `GivenEnter`, with the topic on its stack.
#[derive(Debug, Clone, Copy)]
pub(super) struct SpecTopic {
    /// The `GivenEnter` and `GivenLeave` ops.
    pub(super) enter: usize,
    pub(super) leave: usize,
    /// The topic's `my`.
    pub(super) local: u8,
    /// The values below the topic when the region starts.
    pub(super) depth: usize,
}

/// The region that the `GivenEnter` at body op `at` starts, when its ops only
/// compute.
// Cost: O(n), n = the region's ops.
pub(super) fn topic_region(body: &CompiledCode, at: usize) -> Option<LadderRegion> {
    let OpCode::GivenEnter {
        slot,
        topic_readonly: true,
        tagged_source: false,
        catch: None,
    } = body.ops.get(at)?
    else {
        return None;
    };
    for (ip, op) in body.ops.iter().enumerate().skip(at + 1) {
        match op {
            OpCode::GivenLeave => {
                return Some(LadderRegion {
                    slot: *slot,
                    leave: ip,
                    start: at,
                    after_calls: Vec::new(),
                    foreign: Vec::new(),
                });
            }
            OpCode::GetLocal(_)
            | OpCode::GetLexFree { .. }
            | OpCode::GetBareWord(..)
            | OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::CallDefined
            | OpCode::Not
            | OpCode::Dup
            | OpCode::Pop
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_)
            | OpCode::Jump(_)
            | OpCode::WrapVarRef { .. }
            | OpCode::MakeArray(_)
            | OpCode::Return => {}
            _ => return None,
        }
    }
    None
}

/// Where a frame continues a run that stopped at body op `ip` with the values
/// `items`: in one of `topics`, from its `GivenEnter`.
// Cost: O(t), t = `topics`.
pub(super) fn topic_resume(
    topics: &[SpecTopic],
    ip: usize,
    locals: &[Value],
    items: &mut Vec<Value>,
) -> usize {
    let Some(topic) = topics.iter().find(|t| ip > t.enter && ip <= t.leave) else {
        return ip;
    };
    items.truncate(topic.depth);
    items.push(
        locals
            .get(usize::from(topic.local))
            .cloned()
            .unwrap_or(Value::NIL),
    );
    topic.enter
}

/// Whether the statement `$x++` (`$x--`, `++$x`, `--$x`) is body op `at` and
/// its sink (the `Pop` of a loop step), on local slot `.0`; `.1` is the step.
// Cost: O(1).
pub(super) fn sunk_step(body: &CompiledCode, at: usize) -> Option<(u32, bool)> {
    let step = match body.ops.get(at)? {
        OpCode::PostIncrement(_, Some(slot)) | OpCode::PreIncrement(_, Some(slot)) => (*slot, true),
        OpCode::PostDecrement(_, Some(slot)) | OpCode::PreDecrement(_, Some(slot)) => {
            (*slot, false)
        }
        _ => return None,
    };
    matches!(body.ops.get(at + 1)?, OpCode::SinkPop(..) | OpCode::Pop).then_some(step)
}

/// Whether an `Int` one up or down from one that a `my` of type constant `tc`
/// holds is one it can hold too (`None`: untyped). Not a subset, and not a
/// native type narrower than the value.
// Cost: O(1).
pub(super) fn steps_stay_in_type(body: &CompiledCode, tc: Option<u32>) -> bool {
    tc.is_none_or(|tc| {
        body.constants
            .get(tc as usize)
            .and_then(Value::as_str)
            .is_some_and(|t| matches!(t, "Int" | "int" | "int64"))
    })
}

/// The `WrapVarRef` at body op `at` tags an element of a list that is the
/// body's last act (`($name, $probe)` as its value, or `return` of it). The
/// list holds the variable's container, and nothing can reach the variable
/// after, so a container made for the list alone is that one. Not when the
/// list names the variable twice: both elements are one container then.
// Cost: O(e), e = the list's ops.
fn lone_list_element(body: &CompiledCode, at: usize) -> Option<u32> {
    let OpCode::WrapVarRef { slot, .. } = body.ops.get(at)? else {
        return None;
    };
    let plain = |op: &OpCode| {
        matches!(
            op,
            OpCode::GetLocal(_)
                | OpCode::LoadConst(_)
                | OpCode::GetLexFree { .. }
                | OpCode::WrapVarRef { .. }
        )
    };
    let list = (at + 1..body.ops.len()).find(|&i| !plain(&body.ops[i]))?;
    if !matches!(body.ops.get(list)?, OpCode::MakeArray(_))
        || !matches!(body.ops.get(list + 1), None | Some(OpCode::Return))
    {
        return None;
    }
    let first = (0..at)
        .rev()
        .find(|&i| !plain(&body.ops[i]))
        .map_or(0, |i| i + 1);
    let named = body.ops[first..list]
        .iter()
        .filter(|op| matches!(op, OpCode::WrapVarRef { slot: s, .. } if s == slot))
        .count();
    (named == 1).then_some(*slot)
}

/// The variable whose container the body's value is, when the `WrapVarRef` at
/// body op `at` and the `CaptureVarCell` after it are the last ops to run
/// (`my $z = ..; $z`, or an arm of `$z > 3 ?? $z !! 0` as the last statement).
/// Nothing can reach the variable after them.
// Cost: O(j), j = the jumps from there to the end.
fn tail_variable(body: &CompiledCode, at: usize) -> Option<u32> {
    let OpCode::WrapVarRef { slot, .. } = body.ops.get(at)? else {
        return None;
    };
    if !matches!(body.ops.get(at + 1)?, OpCode::CaptureVarCell) {
        return None;
    }
    let mut next = at + 2;
    while let Some(op) = body.ops.get(next) {
        let OpCode::Jump(target) = op else {
            return None;
        };
        // Forward only: a jump back is a loop.
        next = usize::try_from(*target).ok().filter(|t| *t > next)?;
    }
    Some(*slot)
}

/// The variable whose container the ops from `at` hand out as the body's last
/// act ([`SOp::VarCell`]), and how many ops that is.
// Cost: O(e + j), e = the ops of the list, j = the jumps to the end.
pub(super) fn handed_out_variable(body: &CompiledCode, at: usize) -> Option<(u32, usize)> {
    match lone_list_element(body, at) {
        Some(slot) => Some((slot, 1)),
        None => Some((tail_variable(body, at)?, 2)),
    }
}

/// The compiled form of body op `at` when it stores into a container of the
/// declaring routine that it has read before (`frees`), or builds a small
/// list or a Pair.
// Cost: O(f), f = the variables of `frees`.
pub(super) fn nested_op(body: &CompiledCode, at: usize, frees: &[SpecFree]) -> Option<SOp> {
    Some(match body.ops.get(at)? {
        OpCode::MakeRealArray(n) if *n > 0 => SOp::RealArray(u8::try_from(*n).ok()?),
        OpCode::MakeArray(n) => SOp::CommaList(u8::try_from(*n).ok()?),
        OpCode::MakePair => SOp::PairOf {
            chain: u32::MAX,
            name: 0,
        },
        // `%h{$k} = v`
        OpCode::IndexAssignExprNamed {
            name_idx,
            is_positional: false,
            index_first: true,
            concat_append: false,
            element_share: false,
            held_key: None,
        } => SOp::FreeHashStore(read_index(frees, (*name_idx, LexFreeKind::Hash))?),
        // The receiver on the stack is the variable's container.
        OpCode::CallMethodMut {
            name_idx,
            arity: 1,
            target_name_idx,
            target_slot: None,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        } if body.const_sym(*name_idx) == crate::sym!("push")
            && read_index(frees, (*target_name_idx, LexFreeKind::Array)).is_some() =>
        {
            SOp::FreePush(u16::try_from(at).ok()?)
        }
        _ => return None,
    })
}

/// The symbol of a wrapping native arithmetic op that a compiled body adds,
/// subtracts or multiplies `Int`s for.
// Cost: O(1).
pub(super) fn native_arith(op: crate::opcode::CompoundBaseOp) -> Option<u8> {
    use crate::opcode::CompoundBaseOp;
    match op {
        CompoundBaseOp::Add => Some(b'+'),
        CompoundBaseOp::Sub => Some(b'-'),
        CompoundBaseOp::Mul => Some(b'*'),
        _ => None,
    }
}

/// The call at body op `at` is `.item` of a `%` or `@` variable.
// Cost: O(1).
pub(super) fn item_of_container(body: &CompiledCode, at: usize) -> bool {
    matches!(
        body.ops.get(at),
        Some(OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        }) if body.const_sym(*name_idx) == crate::sym!("item")
            && body.const_sym(*target_name_idx).as_str().starts_with(['%', '@'])
    )
}

/// The local slot of the list of a `my ($a, $b) = ...` that body op `at`
/// declares.
// Cost: O(1).
pub(super) fn destructure_temp(body: &CompiledCode, at: usize) -> Option<u32> {
    match body.ops.get(at)? {
        OpCode::SetVarDynamic {
            name_idx,
            dynamic: false,
            local_slot: Some(slot),
            type_follows: false,
            bind_declaration: false,
            shadows_by_name: false,
            ..
        } if body.const_sym(*name_idx) == crate::sym!("@__destructure_tmp__") => Some(*slot),
        _ => None,
    }
}

/// The `Destructure` for the ops from body op `at` on, and their number: the
/// list's store into its temporary, then each element's into an untyped `my`
/// scalar of `declared`, in order.
// Cost: O(e), e = the elements.
pub(super) fn destructure(
    body: &CompiledCode,
    at: usize,
    (declared, typed): (&[u32], &[u32]),
) -> Option<(SOp, usize)> {
    let OpCode::SetLocalDecl {
        slot: temp,
        typechecked: false,
        ..
    } = body.ops.get(at + 1)?
    else {
        return None;
    };
    if body.locals.get(*temp as usize)? != "@__destructure_tmp__" {
        return None;
    }
    let mut to = [0u8; 4];
    let mut n = 0usize;
    let mut next = at + 2;
    while let Some(
        [
            OpCode::GetLocal(from),
            OpCode::LoadConst(index),
            OpCode::Index {
                is_positional: true,
            },
            OpCode::CheckReadOnly(_),
            OpCode::SetLocal(slot),
        ],
    ) = body.ops.get(next..next + 5)
        && from == temp
    {
        if body.constants.get(*index as usize)?.as_int()? != i64::try_from(n).ok()?
            || !super::vm_spec_body_shape::plain_scalar_name(body.locals.get(*slot as usize)?)
        {
            return None;
        }
        if typed.contains(slot) {
            return None;
        }
        let k = declared.iter().position(|d| d == slot)?;
        *to.get_mut(n)? = u8::try_from(k).ok()?;
        n += 1;
        next += 5;
    }
    let reads_again = matches!(body.ops.get(next), Some(OpCode::GetLocal(s)) if s == temp);
    (n > 0 && !reads_again).then_some((
        SOp::Destructure {
            n: u8::try_from(n).ok()?,
            to,
        },
        next - at,
    ))
}
