//! `if $!s ~~ /.../` in a compiled body whose routine never reads `$/`
//! (#22733): the match is asked only whether it matched.
//!
//! `$/` belongs to the routine that matched, so when no op of the routine
//! names it (or `$0`, `$<x>`), the Match and the capture variables would be
//! built to be dropped with the frame. Building them cost several times what
//! scanning a short string does.

use super::*;

/// Whether the `SmartMatchExpr` at body op `at` can be `SOp::MatchTruth`: a
/// literal that takes nothing from its scope and runs no user code, a result
/// only asked for its truth, in a routine that leaves its `$/` unread.
// Cost: O(o + c + p), o = ops, c = constants of the body, p = its literals.
pub(super) fn match_truth_at(body: &CompiledCode, at: usize) -> Option<()> {
    let OpCode::SmartMatchExpr {
        rhs_end, negate, ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let const_idx = literal_at(body, at)?;
    let end = *rhs_end as usize;
    (end == at + 2
        && super::vm_regex_literal_facts::regex_literal_facts(body, const_idx).runs_no_user_code
        && (*negate || asks_truth(body, end))
        && body.leaves_match_unread())
    .then_some(())
}

/// The constant of the regex literal on the right of the `SmartMatchExpr` at
/// body op `at`, when it captures nothing of its scope.
// Cost: O(1).
fn literal_at(body: &CompiledCode, at: usize) -> Option<u32> {
    match body.ops.get(at + 1)? {
        OpCode::LoadRegexClosure {
            const_idx,
            topic: None,
            captures,
            ..
        } if captures.is_empty() => Some(*const_idx),
        _ => None,
    }
}

/// Whether the value on top of the stack before body op `at` is only asked
/// for its truth, through any `&&` / `||` it is an operand of.
// Cost: O(n), n = the operators around it.
fn asks_truth(body: &CompiledCode, mut at: usize) -> bool {
    loop {
        match body.ops.get(at..) {
            Some(
                [
                    OpCode::BoolCoerce
                    | OpCode::Not
                    | OpCode::JumpIfFalse(_)
                    | OpCode::JumpIfTrue(_),
                    ..,
                ],
            ) => return true,
            Some(
                [
                    OpCode::Dup,
                    OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t),
                    OpCode::Pop,
                    ..,
                ],
            ) if *t as usize > at => {
                at = *t as usize;
            }
            _ => return false,
        }
    }
}

impl Interpreter {
    /// Whether the regex literal of the `SmartMatchExpr` at body op `at`
    /// matches `left`. `None` for a `left` that is no `Str`, or while some
    /// code could read the `$/` of a frame that is not its own.
    // Cost: as `regex_literal_matches`.
    pub(super) fn spec_match_truth(
        &mut self,
        body: &CompiledCode,
        at: usize,
        left: &Value,
    ) -> Option<bool> {
        if crate::opcode::non_eval_reflective_possible()
            || crate::opcode::caller_frame_read_possible()
            || crate::opcode::callframe_possible()
        {
            return None;
        }
        let literal = body.constants.get(literal_at(body, at)? as usize)?;
        self.regex_literal_matches(literal, left)
    }
}
