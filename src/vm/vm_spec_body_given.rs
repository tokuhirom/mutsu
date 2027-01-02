//! `do given $x { when T { ... } ... default { ... } }` in a compiled body
//! (ADR-23196 C3): the type-switch a multi's body often is.
//!
//! The topic stays on the run's value stack under the clause's own values.
//! Each `when` tests it as `$x ~~ T` (`SOp::TypeMatch`); a clause's body
//! leaves its value on top, `SOp::Nip` drops the topic below it, and the run
//! goes on after the `given`. `$_` itself is never set: a clause that reads
//! it has an op outside `pure_op` and is left to the frame.
//!
//! # Stopping inside a clause
//!
//! No frame can start in the middle of a `given`, so only the *last* op of a
//! clause's body may have an effect. A stop at any op before that is
//! continued by the frame from the `given`, starting with the clause the run
//! was in (`SpecResume::given_from`): what it repeats is pure, and earlier
//! clauses, one of which a callee may have left with `proceed`, do not run
//! again. A stop right after the last op has the clause's value already, and
//! continues after the `given`.

use super::vm_spec_exec::{SpecStack, Step};
use super::vm_spec_ops::SpecBody;
use super::*;
use crate::opcode::{SucceedReach, WhenMatcherKind};
use crate::runtime::when_clause_depth::WhenClauseGuard;

/// One clause: body ops `test..from` test the topic (for `default`, the one
/// `Default` op), `from..to` are its body.
#[derive(Debug, Clone, Copy)]
pub(super) struct GivenClause {
    pub(super) test: usize,
    pub(super) from: usize,
    pub(super) to: usize,
}

/// A `do given` whose clauses the tier compiles.
#[derive(Debug)]
pub(super) struct SpecGiven {
    /// The body op a frame continues the `given` from, with the topic on
    /// top of its stack: the topic's `TagContainerRef`, or the `given`.
    enter: usize,
    /// Its `DoGivenExpr` op, the first clause's test, and the op after the
    /// `given`.
    pub(super) at: usize,
    pub(super) first: usize,
    pub(super) end: usize,
    /// The values below the topic.
    pub(super) depth: usize,
    pub(super) clauses: Vec<GivenClause>,
    /// Of a flattened ladder (`vm_spec_body_ladder`): the `my` of the run that
    /// holds the topic, which is not on the stack then. `at` is its
    /// `GivenEnter`, `end` its `GivenLeave`.
    topic: Option<u8>,
    /// Of such a ladder: the op after each call that ends a clause.
    after_calls: Vec<usize>,
    /// The compiled ops at `end` and at each clause's test, once known.
    end_pc: u16,
    test_pcs: Vec<u16>,
}

/// What may end a clause besides a pure op.
// Cost: O(1).
pub(super) fn is_clause_call(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::CallFunc { .. }
            | OpCode::CallFuncNamed { .. }
            | OpCode::CallMethod { .. }
            | OpCode::CallMethodMut { .. }
            | OpCode::Die { .. }
    )
}

/// An op a stopped clause may run again: it computes a value from the run's
/// own ones and calls nothing.
// Cost: O(1).
fn pure_op(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::GetLocal(_)
            | OpCode::GetUpvalue { .. }
            | OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::GetBareWord(..)
            | OpCode::ContainerizePair
            | OpCode::WrapVarRef { .. }
            | OpCode::DerefContainer
            | OpCode::DerefResult
            | OpCode::Decont
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
    )
}

/// A clause's body the tier takes: pure ops, then one more or a call. A
/// `die` is the frame's (`SOp::Deopt`).
// Cost: O(n), n = ops of the clause.
fn clause_body_ok(ops: &[OpCode]) -> bool {
    let Some((last, before)) = ops.split_last() else {
        return false;
    };
    before.iter().all(pure_op) && (pure_op(last) || is_clause_call(last))
}

/// The `do given` that starts at body op `i` with its topic on the stack,
/// `depth` values deep: clauses that each test a bare type name, then a
/// `default`.
// Cost: O(n), n = ops of the `given`.
pub(super) fn given_shape(body: &CompiledCode, i: usize, depth: usize) -> Option<SpecGiven> {
    let at = match body.ops.get(i)? {
        OpCode::TagContainerRef(..) => i + 1,
        _ => i,
    };
    let OpCode::DoGivenExpr {
        body_end,
        restore_outer_topic: false,
        topic_slot: None,
        pointy_rw: false,
    } = body.ops.get(at)?
    else {
        return None;
    };
    let end = *body_end as usize;
    let mut clauses = Vec::new();
    // The barrier around the clauses takes the `succeed` of a callee: a run
    // does that itself (`SpecBody::in_clause`), and a frame that continues it
    // starts at a clause's test, behind the barrier.
    let first = match body.ops.get(at + 1)? {
        OpCode::SucceedBarrier {
            body_end: to,
            has_value: true,
            reach: SucceedReach::CallsOnly,
        } if *to as usize == end => at + 2,
        _ => at + 1,
    };
    let mut test = first;
    loop {
        if let OpCode::Default { body_end } = body.ops.get(test)? {
            let clause = GivenClause {
                test,
                from: test + 1,
                to: *body_end as usize,
            };
            if clause.to != end || !clause_body_ok(body.ops.get(clause.from..end)?) {
                return None;
            }
            clauses.push(clause);
            return Some(SpecGiven {
                enter: i,
                at,
                first,
                end,
                depth: depth.checked_sub(1)?,
                clauses,
                topic: None,
                after_calls: Vec::new(),
                end_pc: 0,
                test_pcs: Vec::new(),
            });
        }
        let when = match body.ops.get(test)? {
            OpCode::GetBareWord(..) => test + 1,
            OpCode::LexImportCall { .. }
                if matches!(body.ops.get(test + 1), Some(OpCode::GetBareWord(..))) =>
            {
                test + 2
            }
            _ => return None,
        };
        let OpCode::When {
            body_end,
            statement_modifier: false,
            matcher_kind: WhenMatcherKind::BareName,
        } = body.ops.get(when)?
        else {
            return None;
        };
        let to = *body_end as usize;
        if to >= end
            || !matches!(body.ops.get(to), Some(OpCode::Pop))
            || !clause_body_ok(body.ops.get(when + 1..to)?)
        {
            return None;
        }
        clauses.push(GivenClause {
            test,
            from: when + 1,
            to,
        });
        test = to + 1;
    }
}

impl SpecGiven {
    /// The flattened ladder `region`, whose `GivenEnter` is body op `at`, with
    /// its topic in the run's `topic` and `depth` values below it.
    // Cost: O(c), c = clauses.
    pub(super) fn of_ladder(
        body: &CompiledCode,
        at: usize,
        region: &super::vm_spec_body_ladder::LadderRegion,
        (topic, depth): (u8, usize),
    ) -> Option<Self> {
        let OpCode::GivenEnter {
            catch: Some(catch), ..
        } = body.ops.get(at)?
        else {
            return None;
        };
        let mut test = at + 1;
        let clauses = catch.clauses.iter().map(|c| {
            let clause = GivenClause {
                test,
                from: c.body_start as usize,
                to: c.body_end as usize,
            };
            test = c.next as usize;
            clause
        });
        Some(Self {
            enter: region.start,
            at,
            first: at + 1,
            end: region.leave,
            depth,
            clauses: clauses.collect(),
            topic: Some(topic),
            after_calls: region.after_calls.clone(),
            end_pc: 0,
            test_pcs: Vec::new(),
        })
    }

    /// The values on the run's stack when a clause's test starts.
    // Cost: O(1).
    fn height(&self) -> usize {
        self.depth + usize::from(self.topic.is_none())
    }

    /// The clause whose test starts at body op `i`, unless it is `default`.
    // Cost: O(c), c = clauses.
    pub(super) fn when_at(&self, i: usize) -> Option<GivenClause> {
        self.clauses
            .iter()
            .copied()
            .find(|c| c.test == i && c.to != self.end)
    }

    /// Body op `i` is the `default` clause's own op.
    // Cost: O(1).
    pub(super) fn default_at(&self, i: usize) -> bool {
        self.clauses.last().is_some_and(|c| c.test == i)
    }

    /// Body op `i` follows the body of a `when` clause.
    // Cost: O(c), c = clauses.
    pub(super) fn when_ends_at(&self, i: usize) -> bool {
        i != self.end && self.clauses.iter().any(|c| c.to == i)
    }

    /// Fill in the compiled ops the `given` goes on at. An op no path
    /// reaches has none, and is never asked for.
    // Cost: O(c), c = clauses.
    pub(super) fn place(&mut self, start_of: &[Option<u16>]) {
        let pc = |i: usize| start_of.get(i).copied().flatten().unwrap_or(u16::MAX);
        self.end_pc = pc(self.end);
        self.test_pcs = self.clauses.iter().map(|c| pc(c.test)).collect();
    }
}

/// A clause's body whose op is running: its `given` and its index there.
pub(super) type RunningClause = (usize, usize);

impl SpecBody {
    /// The `given` clause compiled op `pc` is in the body of.
    // Cost: O(1) for a body with no `given`, else O(c), c = its clauses.
    #[inline]
    pub(super) fn clause_at(&self, pc: usize) -> Option<RunningClause> {
        if self.givens.is_empty() {
            return None;
        }
        let ip = usize::from(*self.src_ip.get(pc)?);
        self.givens.iter().enumerate().find_map(|(g, given)| {
            let c = given
                .clauses
                .iter()
                .position(|c| (c.from..c.to).contains(&ip))?;
            Some((g, c))
        })
    }

    /// Run `step`, an op of `clause`'s body, as the frame runs the clause: a
    /// `succeed` of a callee ends the `given` with its value, a `proceed`
    /// goes on to the next clause.
    // Cost: O(1) beyond the step.
    pub(super) fn in_clause(
        &self,
        clause: Option<RunningClause>,
        stack: &mut SpecStack,
        step: impl FnOnce(&mut SpecStack) -> Option<Step>,
    ) -> Option<Step> {
        let Some((g, c)) = clause else {
            return step(stack);
        };
        let guard = WhenClauseGuard::new();
        let step = step(stack);
        drop(guard);
        let given = self.givens.get(g)?;
        match step {
            Some(Step::Err(e)) if e.is_proceed() => match given.test_pcs.get(c + 1) {
                Some(next) => {
                    stack.truncate(given.height());
                    Some(Step::Jump(*next))
                }
                None => {
                    stack.truncate(given.depth);
                    stack.push(Value::NIL)?;
                    Some(Step::Jump(given.end_pc))
                }
            },
            Some(Step::Err(e)) if e.is_any_succeed() => {
                stack.truncate(given.depth);
                stack.push(e.return_value.unwrap_or(Value::NIL))?;
                Some(Step::Jump(given.end_pc))
            }
            step => step,
        }
    }

    /// Where a frame continues a run that stopped at body op `ip` with the
    /// values `items` and the `my`s `locals`: outside a `given`, there. Inside
    /// one, from the `given`, at the clause the second result names (its `DoGivenExpr` op
    /// and the clause's first op); or after it, when the clause's last op
    /// was the one that ended the run (`done`).
    // Cost: O(c), c = clauses.
    pub(super) fn given_resume(
        &self,
        ip: usize,
        done: bool,
        locals: &[Value],
        items: &mut Vec<Value>,
    ) -> (usize, Option<(usize, usize)>) {
        for given in &self.givens {
            let over = given.clauses.iter().any(|c| c.to == ip);
            // (The op after a ladder's call only ends the clause.)
            if over && (done || given.topic.is_some()) || given.after_calls.contains(&ip) {
                let value = items.pop();
                items.truncate(given.depth);
                items.extend(value);
                return (given.end + usize::from(given.topic.is_some()), None);
            }
            if !done
                && let Some(clause) = given.clauses.iter().find(|c| (c.test..c.to).contains(&ip))
            {
                items.truncate(given.height());
                if let Some(topic) = given.topic {
                    items.push(
                        locals
                            .get(usize::from(topic))
                            .cloned()
                            .unwrap_or(Value::NIL),
                    );
                }
                return (given.enter, Some((given.at, clause.test)));
            }
        }
        (ip, None)
    }
}
