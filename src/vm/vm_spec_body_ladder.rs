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
//! last act. So is the one call it may make: the frame goes on after the
//! `given` with its answer. Such a ladder is a `SpecGiven` too, which takes the
//! callee's `succeed` and `proceed`. A clause that does anything else is the
//! frame's: the run stops where its body starts.

use super::vm_spec_body_given::is_clause_call;
use super::*;
use crate::opcode::WhenMatcherKind;

/// A ladder the tier compiles.
pub(super) struct LadderRegion {
    /// The topic's local slot.
    pub(super) slot: u32,
    /// The `GivenLeave`.
    pub(super) leave: usize,
    /// The op a frame starts it from with the topic on its stack: the topic's
    /// `TagContainerRef`, or the `GivenEnter`.
    pub(super) start: usize,
    /// The op after each call that is the last act of a clause.
    pub(super) after_calls: Vec<usize>,
    /// The clause bodies (first op, op after) only a frame can run: the run
    /// stops where one starts.
    pub(super) foreign: Vec<(usize, usize)>,
}

/// The ladder, or the plain body of a `given` or `with` (`with $a { $_ + 1 }`),
/// whose `GivenEnter` is body op `at`. `None` also when no clause is one the
/// run can take to its end.
// Cost: O(n + k * c), n = the ladder's ops, k = its calls, c = its clauses.
pub(super) fn ladder_region(body: &CompiledCode, at: usize) -> Option<LadderRegion> {
    let OpCode::GivenEnter { slot, catch, .. } = body.ops.get(at)? else {
        return None;
    };
    let leave = match catch {
        Some(catch) => catch.end as usize,
        None => {
            at + body
                .ops
                .get(at..)?
                .iter()
                .position(|op| matches!(op, OpCode::GivenLeave))?
        }
    };
    let start = match at.checked_sub(1).and_then(|before| body.ops.get(before)) {
        Some(OpCode::TagContainerRef(..)) => at - 1,
        _ => at,
    };
    let mut region = LadderRegion {
        slot: *slot,
        leave,
        start,
        after_calls: Vec::new(),
        foreign: Vec::new(),
    };
    let mut ip = at + 1;
    for clause in catch.iter().flat_map(|c| c.clauses.iter()) {
        let (from, to) = (clause.body_start as usize, clause.body_end as usize);
        region.walk(body, ip, from, None)?;
        let calls = region.after_calls.len();
        if region.walk(body, from, to, Some(to)).is_none() {
            region.after_calls.truncate(calls);
            region.foreign.push((from, to));
        }
        ip = to;
    }
    region.walk(body, ip, leave, None)?;
    let clauses = catch.as_ref().map_or(usize::MAX, |c| c.clauses.len());
    (region.foreign.len() < clauses).then_some(region)
}

impl LadderRegion {
    /// Look at the body ops `ip..end`: `None` when one is not for a run.
    /// `clause` is the end of the clause they are the body of.
    // Cost: O(n), n = the ops.
    fn walk(
        &mut self,
        body: &CompiledCode,
        mut ip: usize,
        end: usize,
        clause: Option<usize>,
    ) -> Option<()> {
        while ip < end {
            ip += match body.ops.get(ip)? {
                _ if let Some((_, width)) = clause_test(body, ip, self.slot) => width,
                OpCode::GetLocal(read) if *read != self.slot || topic_operand(body, ip) => 1,
                OpCode::LoadConst(_)
                | OpCode::LoadNil
                | OpCode::LoadTrue
                | OpCode::LoadFalse
                | OpCode::GetUpvalue { .. }
                | OpCode::GetBareWord(..)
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
                OpCode::WrapVarRef { slot, .. } if *slot != self.slot => 1,
                OpCode::CheckReadOnly(_) => last_store(body, ip, self.leave)?,
                op if is_clause_call(op)
                    && (clause == Some(ip + 1)
                        || clause.is_some()
                            && matches!(body.ops.get(ip + 1), Some(OpCode::Jump(to))
                                if clause == Some(*to as usize) || *to as usize == self.leave)) =>
                {
                    self.after_calls.push(ip + 1);
                    1
                }
                _ => return None,
            };
        }
        (ip == end).then_some(())
    }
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
