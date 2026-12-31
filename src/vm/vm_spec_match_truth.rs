//! `if $!s ~~ /.../` in a compiled body whose routine never reads `$/`
//! (#22733): the match is asked only whether it matched.
//!
//! `$/` belongs to the routine that matched, so when no op of the routine
//! names it (or `$0`, `$<x>`), the Match and the capture variables would be
//! built to be dropped with the frame. Building them cost several times what
//! scanning a short string does.
//!
//! In a routine that does read them, the run holds the Match as one of its
//! `my` values, as `vm_spec_try` holds `$!`, and the reads take it from there.

use super::vm_spec_body::SOp;
use super::*;

/// Whether the `SmartMatchExpr` at body op `at` can be `SOp::MatchTruth`: a
/// literal that takes nothing from its scope and runs no user code, a result
/// only asked for its truth, in a routine that leaves its `$/` unread.
// Cost: O(o + c + p), o = ops, c = constants of the body, p = its literals.
pub(super) fn match_truth_at(body: &CompiledCode, at: usize) -> Option<()> {
    let negate = literal_match(body, at)?;
    ((negate || asks_truth(body, at + 2)) && body.leaves_match_unread()).then_some(())
}

/// Whether the `SmartMatchExpr` at body op `at` is a `!~~`, when its right
/// side is a regex literal that takes nothing from its scope and runs no user
/// code; `None` for any other op.
// Cost: O(1) after the chunk's first literal (`regex_literal_facts`).
fn literal_match(body: &CompiledCode, at: usize) -> Option<bool> {
    let OpCode::SmartMatchExpr {
        rhs_end,
        negate,
        rhs_pure_regex: true,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let const_idx = literal_at(body, at)?;
    (*rhs_end as usize == at + 2
        && super::vm_regex_literal_facts::regex_literal_facts(body, const_idx).runs_no_user_code)
        .then_some(*negate)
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
        let target = match body.ops.get(at..) {
            Some(
                [
                    OpCode::BoolCoerce | OpCode::Not | OpCode::JumpIfFalse(_) | OpCode::SinkPop(..),
                    ..,
                ],
            ) => return true,
            // `a && b`: a false `a` is the value there.
            Some([OpCode::Dup, OpCode::JumpIfFalse(t), OpCode::Pop, ..]) => *t,
            // `a || b`: a true `a` is.
            Some([OpCode::JumpIfTrue(t), OpCode::Pop, ..]) => *t,
            _ => return false,
        };
        match usize::try_from(target) {
            Ok(t) if t > at => at = t,
            _ => return false,
        }
    }
}

/// The run's `my` that holds `$/` in `body`, declared among `declared`, when
/// the body matches a regex literal (in the ops `ops`) whose Match is read:
/// `$/`, `$0` and `$<x>` then read it, and a frame that continues the body
/// gets them in its env (`apply_spec_resume`).
///
/// Only for a body whose own literals are all that sets its `$/`, so that the
/// `my` is `$/` from its first op on.
// Cost: O(o + c), o = ops, c = constants of the body.
pub(super) fn match_local(
    body: &CompiledCode,
    ops: std::ops::Range<usize>,
    declared: &mut Vec<u32>,
) -> Option<u8> {
    let kept = |at: usize| literal_match(body, at).is_some() && match_truth_at(body, at).is_none();
    if !body.owns_match_reads()
        || declared.len() >= super::vm_spec_body::MAX_SPEC_LOCALS
        || !ops.into_iter().any(kept)
    {
        return None;
    }
    declared.push(MATCH_SLOT);
    u8::try_from(declared.len() - 1).ok()
}

/// The slot `$/` has among a body's `my` slots: no real one.
pub(super) const MATCH_SLOT: u32 = u32::MAX - 1;

/// The op for the `SmartMatchExpr` at body op `at` when the run holds its
/// Match in local `k`.
// Cost: O(n), n = the operators around it.
pub(super) fn match_keep_at(body: &CompiledCode, at: usize, k: u8) -> Option<SOp> {
    let negate = literal_match(body, at)?;
    let end = at + 2;
    Some(SOp::MatchKeep {
        at: u16::try_from(at).ok()?,
        k,
        gives: match (negate, asks_truth(body, end)) {
            (true, _) => MatchGives::NotTruth,
            (false, true) => MatchGives::Truth,
            (false, false) => MatchGives::Match,
        },
    })
}

/// The read of `$/`, `$0`, `$<x>`, `$/[0]` or `$/<x>` at body op `at`, from
/// the Match in local `k`, and the ops it takes.
// Cost: O(1).
pub(super) fn match_read(body: &CompiledCode, at: usize, k: u8) -> Option<(SOp, usize)> {
    match body.ops.get(at)? {
        OpCode::GetGlobal(name, _) if body.const_sym(*name) == crate::symbol::wk::match_var() => {
            Some(capture_of_slash(body, at, k).map_or((SOp::LocalGet(k), 1), |read| (read, 3)))
        }
        OpCode::GetGlobal(name, _) => {
            let i = body.constants.get(*name as usize)?.as_str()?.parse().ok()?;
            Some((SOp::MatchCapture(k, i), 1))
        }
        OpCode::GetCaptureVar(name, None) => {
            Some((SOp::MatchNamed(k, u16::try_from(*name).ok()?), 1))
        }
        _ => None,
    }
}

/// `$/[0]` (how `"$0"` is compiled too) and `$/<x>` at body op `at`.
// Cost: O(1).
fn capture_of_slash(body: &CompiledCode, at: usize, k: u8) -> Option<SOp> {
    let OpCode::LoadConst(key) = body.ops.get(at + 1)? else {
        return None;
    };
    let positional = match body.ops.get(at + 2)? {
        OpCode::Index { is_positional } => *is_positional,
        OpCode::IndexInvocantRef {
            is_positional,
            vivify: false,
            cell: false,
            ..
        } => *is_positional,
        _ => return None,
    };
    let constant = body.constants.get(*key as usize)?;
    if positional {
        let i = u16::try_from(constant.as_int()?).ok()?;
        return Some(SOp::MatchCapture(k, i));
    }
    // (`spec_match_read` takes the `<>` of `$<x>` off.)
    (!constant.as_str()?.starts_with('<')).then_some(())?;
    Some(SOp::MatchNamed(k, u16::try_from(*key).ok()?))
}

/// What a kept match leaves on the stack.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MatchGives {
    /// The Match, or `Nil`.
    Match,
    Truth,
    NotTruth,
}

/// Whether some code could read the `$/` of a frame that is not its own.
// Cost: O(1).
fn match_vars_reachable() -> bool {
    crate::opcode::non_eval_reflective_possible()
        || crate::opcode::caller_frame_read_possible()
        || crate::opcode::callframe_possible()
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
        if match_vars_reachable() {
            return None;
        }
        let literal = body.constants.get(literal_at(body, at)? as usize)?;
        self.regex_literal_matches(literal, left)
    }

    /// `SOp::MatchKeep`: `left` matched against the regex literal at body op
    /// `at`, its Match (or `Nil`) put in `kept`; what the op leaves for
    /// `left`. `None` as `spec_match_truth`.
    // Cost: as `regex_literal_match`.
    pub(super) fn spec_match_keep(
        &mut self,
        body: &CompiledCode,
        (at, gives): (usize, MatchGives),
        left: &Value,
        kept: &mut Value,
    ) -> Option<Value> {
        if match_vars_reachable() {
            return None;
        }
        let literal = body.constants.get(literal_at(body, at)? as usize)?;
        *kept = self.regex_literal_match(literal, left)?;
        let matched = !kept.is_nil();
        Some(match gives {
            MatchGives::Match => kept.clone(),
            MatchGives::Truth => Value::truth(matched),
            MatchGives::NotTruth => Value::truth(!matched),
        })
    }

    /// `$0` or `$<x>` of the Match a run holds. `None` without one: the frame
    /// answers what a failed or missing match has.
    // Cost: O(1) once the Match has built its captures.
    pub(super) fn spec_match_read(
        &mut self,
        body: &CompiledCode,
        op: SOp,
        locals: &[Value],
    ) -> Option<Value> {
        let (SOp::MatchCapture(k, _) | SOp::MatchNamed(k, _)) = op else {
            return None;
        };
        let kept = locals.get(usize::from(k))?;
        match op {
            SOp::MatchCapture(_, i) => kept.lazy_match_positional_capture(usize::from(i)),
            SOp::MatchNamed(_, name) if kept.is_lazy_match_value() => {
                let name = body.constants.get(usize::from(name))?.as_str()?;
                let key = name.strip_prefix('<').and_then(|n| n.strip_suffix('>'));
                Some(self.match_capture_at_key(kept.clone(), key.unwrap_or(name)))
            }
            _ => None,
        }
    }

    /// `~v` of a string, an Int, a Num or a plain Match.
    // Cost: O(t), t = bytes of the text; O(1) for a string.
    pub(super) fn spec_str_of(&self, v: &Value) -> Option<Value> {
        if v.is_str_value() {
            return Some(v.clone());
        }
        super::vm_coerce_concat_ops::plain_concat_operand(v)
            .then(|| Value::str(v.to_string_value()))
    }

    /// `+v` of a number, a Bool, or a string or plain Match that is a number.
    /// `None` for other text, whose Failure is the frame's to make.
    // Cost: O(1) for a number; O(t), t = bytes of the text.
    pub(super) fn spec_num_of(&mut self, v: &Value) -> Option<Value> {
        let operand = if v.is_unforced_plain_match() {
            Value::str(v.to_string_value())
        } else if v.is_str_value()
            || matches!(
                v.view(),
                ValueView::Int(_) | ValueView::Num(_) | ValueView::Bool(_)
            )
        {
            v.clone()
        } else {
            return None;
        };
        self.stack.push(operand);
        // (It fails on none of these kinds.)
        self.exec_num_coerce_op().ok()?;
        self.stack.pop().filter(Value::is_builtin_scalar)
    }
}
