//! A flattened `given` ladder (ADR-22515) in a compiled body: `when 1 { 'a' }`,
//! `when Int { $r = 'b' }`, `default { ... }`.
//!
//! The compiler made each `when` a test and a jump, so the body's own jumps
//! run the ladder; only the topic and the tests are special. The topic is
//! held in a `my` of the run (`SpecTopic`), a literal is asked by
//! `SOp::LitMatch` and a bare type name by `SOp::TypeMatch`.
//!
//! A run that stops inside is continued by the frame from the start of the
//! `given`, so what the clauses do must be safe to do twice: they compute,
//! and the one thing a clause may store, into a variable of the body, is its
//! last act.

use super::*;
use crate::opcode::WhenMatcherKind;

/// The ladder, or the plain body of a `given` or `with` (`with $a { $_ + 1 }`),
/// whose `GivenEnter` is body op `at`: its topic's local slot, its
/// `GivenLeave`, and the op a frame starts it from with the topic on its
/// stack (the topic's `TagContainerRef`, when it has one).
// Cost: O(n), n = the ladder's ops.
pub(super) fn ladder_region(body: &CompiledCode, at: usize) -> Option<(u32, usize, usize)> {
    let OpCode::GivenEnter { slot, .. } = body.ops.get(at)? else {
        return None;
    };
    let leave = at
        + body
            .ops
            .get(at..)?
            .iter()
            .position(|op| matches!(op, OpCode::GivenLeave))?;
    let mut ip = at + 1;
    while ip < leave {
        ip += match body.ops.get(ip)? {
            _ if let Some((_, width)) = clause_test(body, ip, *slot) => width,
            OpCode::GetLocal(read) if read != slot || topic_operand(body, ip) => 1,
            OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::ContainerizePair
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::Not
            | OpCode::CallDefined
            | OpCode::Pop
            | OpCode::JumpIfFalse(_)
            | OpCode::Jump(_)
            | OpCode::Return => 1,
            OpCode::CheckReadOnly(_) => last_store(body, ip, leave)?,
            _ => return None,
        };
    }
    let start = match at.checked_sub(1).and_then(|before| body.ops.get(before)) {
        Some(OpCode::TagContainerRef(..)) => at - 1,
        _ => at,
    };
    Some((*slot, leave, start))
}

/// Whether the read of the topic at body op `at` only feeds an operator. As
/// the value of a clause, or an argument, it would be the topic's own
/// container.
// Cost: O(1).
fn topic_operand(body: &CompiledCode, at: usize) -> bool {
    let operator = |ip: usize| {
        matches!(
            body.ops.get(ip),
            Some(
                OpCode::Add
                    | OpCode::Sub
                    | OpCode::Mul
                    | OpCode::NumEq
                    | OpCode::NumNe
                    | OpCode::NumLt
                    | OpCode::NumLe
                    | OpCode::NumGt
                    | OpCode::NumGe
            )
        )
    };
    match body.ops.get(at + 1) {
        Some(OpCode::CallDefined) => true,
        Some(OpCode::LoadConst(_) | OpCode::GetLocal(_)) => operator(at + 2),
        _ => operator(at + 1),
    }
}

/// The ops of the store `$r = e` at body op `at`, when nothing of its clause
/// but the store's own value comes after it. `$r` is a plain scalar.
// Cost: O(1).
fn last_store(body: &CompiledCode, at: usize, leave: usize) -> Option<usize> {
    let OpCode::SetLocal(slot) = body.ops.get(at + 1)? else {
        return None;
    };
    let name = body.locals.get(*slot as usize)?;
    if !name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        return None;
    }
    let width = match body.ops.get(at + 2)? {
        OpCode::GetLocal(read) if read == slot => 3,
        _ => 2,
    };
    let end = at + width;
    (end == leave || matches!(body.ops.get(end)?, OpCode::Jump(to) if *to as usize == leave))
        .then_some(width)
}

/// What one `when` asks of the topic.
#[derive(Debug, Clone, Copy)]
pub(super) enum ClauseTest {
    /// An `Int` or `Str` literal: the constant's index.
    Literal(u32),
    /// A bare type name, at body op `.0`.
    Type(usize),
}

/// The test that starts at body op `at`, of a ladder with its topic in
/// `slot`, and its ops.
// Cost: O(1).
pub(super) fn clause_test(
    body: &CompiledCode,
    at: usize,
    slot: u32,
) -> Option<(ClauseTest, usize)> {
    let asks = |ip: usize, kind: WhenMatcherKind| {
        matches!(body.ops.get(ip), Some(OpCode::WhenTest { slot: topic, matcher_kind, keep_falsy: false })
            if *topic == slot && *matcher_kind == kind)
    };
    match body.ops.get(at)? {
        OpCode::LoadConst(idx) if asks(at + 1, WhenMatcherKind::Literal) => {
            let literal = body.constants.get(*idx as usize)?;
            (literal.as_int().is_some() || literal.as_str().is_some())
                .then_some((ClauseTest::Literal(*idx), 2))
        }
        OpCode::GetBareWord(..) if asks(at + 1, WhenMatcherKind::BareName) => {
            Some((ClauseTest::Type(at), 2))
        }
        OpCode::LexImportCall { .. }
            if matches!(body.ops.get(at + 1), Some(OpCode::GetBareWord(..)))
                && asks(at + 2, WhenMatcherKind::BareName) =>
        {
            Some((ClauseTest::Type(at), 3))
        }
        _ => None,
    }
}

/// Whether `topic` matches `literal`, an `Int` or a `Str`, as `when` asks it:
/// `==` of two `Int`s, `eq` of two `Str`s. `None` for any other pair, which
/// the frame asks.
// Cost: O(1), or O(n) for two strings, n = their length.
pub(super) fn literal_matches(topic: &Value, literal: &Value) -> Option<bool> {
    let topic = topic.deref_container();
    match (topic.view(), literal.view()) {
        (ValueView::Int(have), ValueView::Int(want)) => Some(have == want),
        (ValueView::Str(have), ValueView::Str(want)) => Some(have.as_str() == want.as_str()),
        _ => None,
    }
}
