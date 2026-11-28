//! The TRIR peephole pass: fewer, fatter ops for the same program.
//!
//! The compiler emits a plain stack form on purpose — each rule in
//! [`super::compile`] reasons about one construct and its operands' kinds,
//! and never about what the next construct will do with the result. That
//! leaves sequences the switch loop executes op by op although the answer is
//! fixed by the sequence as a whole: `LoadI(n) ConstI(c) EqI JumpIfFalseI(t)`
//! is one test of a slot against a constant, dispatched four times with three
//! pushes and three pops on the native bank. The per-character loop of
//! `JSON::Fast`'s `unjsonify-string` was 22 ops, most of them this shape
//! (ADR-0116 §7).
//!
//! This pass runs once, on the finished chunk, and only ever replaces a
//! window of consecutive ops by a shorter window with the same effect on both
//! banks, the slots and the control flow. A window is rewritten only when no
//! jump lands strictly inside it, so every path that reaches the window
//! executes all of it. Jump targets are then renumbered through an
//! old-to-new index map.
//!
//! The rules:
//!
//! - **Jump threading.** A jump whose target is an unconditional `Jump(u)`
//!   jumps to `u` directly. A "keep" jump (`&&`/`||`, which leaves the tested
//!   value on the bank) whose target is a conditional jump on that same value
//!   knows the outcome of that second test; when the fall-through path pops
//!   the value straight away, the pair becomes one popping jump.
//! - **Dead pushes.** A push of a constant, a slot or a reference, followed
//!   by a pop of the same bank, is nothing.
//! - **Compare-and-branch.** An int comparison followed by a conditional jump
//!   on its result is one [`TrOp::JumpCmp`]; with a constant right operand,
//!   [`TrOp::JumpCmpC`]; with a slot left operand too, [`TrOp::JumpCmpLC`],
//!   which touches no bank at all. `ElemsLocal(n); JumpIfFalseI(t)` is
//!   [`TrOp::JumpIfEmptyLocal`].
//! - **Codepoint reads.** `LoadI(p); OrdAtLocal(t)` is
//!   [`TrOp::OrdAtLocalSlot`] and `GetRefI(r); OrdAtLocal(t)` is
//!   [`TrOp::OrdAtLocalRef`]: the position comes straight from the slot or
//!   through the reference, with no int-bank round trip.
//! - **Discarded push.** `PushILocal(n); PopObj` is [`TrOp::PushILocalVoid`].
//! - **Slot-to-slot list ops.** `ShiftILocal(l); [WrapI;] StoreI(s)` is
//!   [`TrOp::ShiftIStoreLocal`] and `LoadI(s); PushILocalVoid(l)` is
//!   [`TrOp::PushISlotLocalVoid`]; neither touches a bank. They are the
//!   per-character body of `unjsonify-string`.
//! - **Constant adds.** `LoadI(s); ConstI(c); AddI` (or `SubI`, as `-c`) is
//!   [`TrOp::AddLocalIC`], and a following `StoreI(s)` of the same slot
//!   makes it [`TrOp::AddLocalICVoid`]; through an `is rw` reference,
//!   `GetRefI(r); ConstI(c); AddI` is [`TrOp::AddRefIC`] and a following
//!   `SetRefI(r)` makes it [`TrOp::AddRefICVoid`]. Four ops, three pushes
//!   and three pops become one op that touches no bank: the
//!   `$pos = nqp::add_i($pos, 1)` of every scanner loop.
//! - **Table and codepoint tests.** `AtPosIOuter(o); JumpIf..I(t)` is
//!   [`TrOp::JumpAtPosIOuter`] (a character-class table test), and an
//!   `OrdAtLocalRef`/`OrdAtLocalSlot` followed by a `JumpCmpC` is
//!   [`TrOp::JumpCmpOrdAtRefC`]/[`TrOp::JumpCmpOrdAtSlotC`]: the codepoint
//!   is compared where it is read, with no int-bank round trip.
//! - **Boxed slot reads.** `LoadObj(a); StoreObj(b)` is
//!   [`TrOp::CopyObjLocal`], and `LoadObj(n); UnboxI` is
//!   [`TrOp::UnboxILocal`]: no push, no pop, and the unbox reads the slot in
//!   place instead of cloning it.
//! - **Loop rotation.** A backward `Jump(h)` onto a loop header
//!   `JumpIfEmptyLocal { slot, target: e }` becomes
//!   `JumpIfNonEmptyLocal { slot, target: h + 1 }; Jump(e)`: each further
//!   iteration runs one test instead of a jump and a test. This one rule
//!   grows the chunk, so it runs once, after the others reach their fixpoint.
//! - **Whole loops.** Last of all, and in place, a codepoint copy loop and a
//!   character-class scan loop each become one op that runs the loop itself
//!   ([`super::peephole_copy_loop`]).

use super::{TrCmp, TrOp};

/// Rewrite `ops` to the fused form. Answers the same program.
// Cost: O(p * n), n = ops in the chunk, p = passes until nothing changes
// (each pass removes at least one op, so p <= n; in practice 2-3).
pub(crate) fn optimize(mut ops: Vec<TrOp>) -> Vec<TrOp> {
    loop {
        thread_jumps(&mut ops);
        let before = ops.len();
        ops = rewrite(ops, thread_keep_jump);
        ops = rewrite(ops, fuse);
        if ops.len() == before {
            break;
        }
    }
    // Once, after the fixpoint: rotation only adds ops, and nothing it
    // produces is a window the rules above fuse (its `Jump` is forward, so
    // threading it is all that is left to do).
    let mut ops = rewrite(ops, rotate_loop);
    thread_jumps(&mut ops);
    // Last, and in place: it needs the rotated back edge, and it moves
    // nothing, so no rule after it could see a different window.
    super::peephole_copy_loop::fuse_copy_loops(&mut ops);
    ops
}

/// Every index some jump lands on.
fn targets(ops: &[TrOp]) -> Vec<bool> {
    let mut t = vec![false; ops.len() + 1];
    for op in ops {
        if let Some(x) = op.target() {
            let x = x as usize;
            if x < t.len() {
                t[x] = true;
            }
        }
    }
    t
}

/// Point every jump whose target is an unconditional `Jump(u)` at `u`.
/// In place: no op moves.
fn thread_jumps(ops: &mut [TrOp]) {
    for i in 0..ops.len() {
        let Some(mut t) = ops[i].target() else {
            continue;
        };
        // Bounded, so a `Jump` cycle (an empty infinite loop) terminates.
        let mut hops = 0;
        while let Some(TrOp::Jump(u)) = ops.get(t as usize) {
            if hops > ops.len() || *u == t {
                break;
            }
            t = *u;
            hops += 1;
        }
        if let Some(x) = ops[i].target_mut() {
            *x = t;
        }
    }
}

/// One rewrite rule: given the ops and the index a window starts at, answer
/// the window's length and its replacement, or `None` to leave it.
type Rule = fn(&[TrOp], usize) -> Option<(usize, Vec<TrOp>)>;

/// Apply `rule` at every index left to right, never inside a window already
/// taken, and never to a window that a jump enters anywhere but its start.
fn rewrite(ops: Vec<TrOp>, rule: Rule) -> Vec<TrOp> {
    let is_target = targets(&ops);
    let mut out: Vec<TrOp> = Vec::with_capacity(ops.len());
    // `map[old]` = the index the op at `old` (or, for a removed op, the op
    // that now follows it) has in `out`.
    let mut map = vec![0u32; ops.len() + 1];
    let mut changed = false;
    let mut i = 0;
    while i < ops.len() {
        if let Some((len, repl)) = rule(&ops, i)
            && len >= 1
            && i + len <= ops.len()
            && !(i + 1..i + len).any(|k| is_target[k])
        {
            for slot in &mut map[i..i + len] {
                *slot = out.len() as u32;
            }
            out.extend(repl);
            i += len;
            changed = true;
            continue;
        }
        map[i] = out.len() as u32;
        out.push(ops[i].clone());
        i += 1;
    }
    map[ops.len()] = out.len() as u32;
    if !changed {
        return out;
    }
    for op in &mut out {
        if let Some(t) = op.target_mut()
            && let Some(&m) = map.get(*t as usize)
        {
            *t = m;
        }
    }
    out
}

/// A keep jump whose target tests the same value again, and whose
/// fall-through drops it: `JumpIfTrueKeepI(t); PopI` where `ops[t]` is
/// `JumpIfFalseI(u)` — taken, the value is non-zero, so the test at `t`
/// falls through and pops it, which is `JumpIfTrueI(t + 1)`.
fn thread_keep_jump(ops: &[TrOp], i: usize) -> Option<(usize, Vec<TrOp>)> {
    let (keep_true, t) = match ops[i] {
        TrOp::JumpIfTrueKeepI(t) => (true, t),
        TrOp::JumpIfFalseKeepI(t) => (false, t),
        _ => return None,
    };
    if !matches!(ops.get(i + 1), Some(TrOp::PopI)) {
        return None;
    }
    let jumped = match ops.get(t as usize)? {
        // Taken with a value of the keep jump's truth: the second test
        // either jumps on, or falls through past itself.
        TrOp::JumpIfFalseI(u) => {
            if keep_true {
                t + 1
            } else {
                *u
            }
        }
        TrOp::JumpIfTrueI(u) => {
            if keep_true {
                *u
            } else {
                t + 1
            }
        }
        _ => return None,
    };
    let op = if keep_true {
        TrOp::JumpIfTrueI(jumped)
    } else {
        TrOp::JumpIfFalseI(jumped)
    };
    Some((2, vec![op]))
}

/// A loop's back edge onto its header's emptiness test, rotated: see the
/// module docs. Only a BACKWARD `Jump` is rotated, so the forward `Jump(e)`
/// it leaves behind is never rotated in turn.
fn rotate_loop(ops: &[TrOp], i: usize) -> Option<(usize, Vec<TrOp>)> {
    let TrOp::Jump(h) = ops[i] else {
        return None;
    };
    if h as usize >= i {
        return None;
    }
    let TrOp::JumpIfEmptyLocal { slot, target } = ops[h as usize] else {
        return None;
    };
    Some((
        1,
        vec![
            TrOp::JumpIfNonEmptyLocal {
                slot,
                target: h + 1,
            },
            TrOp::Jump(target),
        ],
    ))
}

/// The constant a `ConstI(c); AddI` or `ConstI(c); SubI` pair adds, as the
/// `i32` a fused op carries: `c`, or `-c` for a subtraction. Native `int`
/// arithmetic wraps, so `x - c` is `x + (-c)` exactly.
fn const_add(konst: Option<&TrOp>, op: Option<&TrOp>) -> Option<i32> {
    let TrOp::ConstI(c) = konst? else {
        return None;
    };
    let c = match op? {
        TrOp::AddI => *c,
        TrOp::SubI => c.checked_neg()?,
        _ => return None,
    };
    i32::try_from(c).ok()
}

/// The conditional jump at `i`, as `(on, target)`: jump when the popped
/// value's truth equals `on`.
fn cond_jump(op: Option<&TrOp>) -> Option<(bool, u32)> {
    match op? {
        TrOp::JumpIfTrueI(t) => Some((true, *t)),
        TrOp::JumpIfFalseI(t) => Some((false, *t)),
        _ => None,
    }
}

fn fuse(ops: &[TrOp], i: usize) -> Option<(usize, Vec<TrOp>)> {
    let at = |k: usize| ops.get(i + k);
    match &ops[i] {
        // ---- dead pushes ----
        TrOp::ConstObj(_) | TrOp::LoadObj(_) if matches!(at(1), Some(TrOp::PopObj)) => {
            Some((2, vec![]))
        }
        TrOp::ConstI(_) | TrOp::LoadI(_) | TrOp::GetRefI(_)
            if matches!(at(1), Some(TrOp::PopI)) =>
        {
            Some((2, vec![]))
        }
        TrOp::PushILocal(n) if matches!(at(1), Some(TrOp::PopObj)) => {
            Some((2, vec![TrOp::PushILocalVoid(*n)]))
        }
        // ---- a codepoint read at a slot or `is rw` position ----
        TrOp::LoadI(pos) if matches!(at(1), Some(TrOp::OrdAtLocal(_))) => {
            let Some(TrOp::OrdAtLocal(text)) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::OrdAtLocalSlot {
                    text: *text,
                    pos: *pos,
                }],
            ))
        }
        TrOp::GetRefI(pos_ref) if matches!(at(1), Some(TrOp::OrdAtLocal(_))) => {
            let Some(TrOp::OrdAtLocal(text)) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::OrdAtLocalRef {
                    text: *text,
                    pos_ref: *pos_ref,
                }],
            ))
        }
        // ---- boxed slot reads ----
        TrOp::LoadObj(from) if matches!(at(1), Some(TrOp::StoreObj(_))) => {
            let Some(TrOp::StoreObj(to)) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::CopyObjLocal {
                    from: *from,
                    to: *to,
                }],
            ))
        }
        TrOp::LoadObj(n) if matches!(at(1), Some(TrOp::UnboxI)) => {
            Some((2, vec![TrOp::UnboxILocal(*n)]))
        }
        // ---- table and codepoint tests ----
        TrOp::AtPosIOuter(outer) if cond_jump(at(1)).is_some() => {
            let (on, target) = cond_jump(at(1))?;
            Some((
                2,
                vec![TrOp::JumpAtPosIOuter {
                    outer: *outer,
                    on,
                    target,
                }],
            ))
        }
        TrOp::OrdAtLocalRef { text, pos_ref } if matches!(at(1), Some(TrOp::JumpCmpC { .. })) => {
            let Some(TrOp::JumpCmpC { cmp, on, c, target }) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::JumpCmpOrdAtRefC {
                    text: *text,
                    pos_ref: *pos_ref,
                    cmp: *cmp,
                    on: *on,
                    c: *c,
                    target: *target,
                }],
            ))
        }
        TrOp::OrdAtLocalSlot { text, pos } if matches!(at(1), Some(TrOp::JumpCmpC { .. })) => {
            let Some(TrOp::JumpCmpC { cmp, on, c, target }) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::JumpCmpOrdAtSlotC {
                    text: *text,
                    pos: *pos,
                    cmp: *cmp,
                    on: *on,
                    c: *c,
                    target: *target,
                }],
            ))
        }
        // ---- constant adds ----
        TrOp::GetRefI(pos_ref) if const_add(at(1), at(2)).is_some() => {
            let c = const_add(at(1), at(2))?;
            Some((
                3,
                vec![TrOp::AddRefIC {
                    pos_ref: *pos_ref,
                    c,
                }],
            ))
        }
        TrOp::AddRefIC { pos_ref, c } if matches!(at(1), Some(TrOp::SetRefI(r)) if r == pos_ref) => {
            Some((
                2,
                vec![TrOp::AddRefICVoid {
                    pos_ref: *pos_ref,
                    c: *c,
                }],
            ))
        }
        TrOp::LoadI(slot) if const_add(at(1), at(2)).is_some() => {
            let c = const_add(at(1), at(2))?;
            Some((3, vec![TrOp::AddLocalIC { slot: *slot, c }]))
        }
        TrOp::AddLocalIC { slot, c } if matches!(at(1), Some(TrOp::StoreI(s)) if s == slot) => {
            Some((2, vec![TrOp::AddLocalICVoid { slot: *slot, c: *c }]))
        }
        // ---- slot-to-slot list ops ----
        TrOp::ShiftILocal(list) => {
            let (len, bits, signed) = match at(1)? {
                TrOp::WrapI { bits, signed } => (3, *bits, *signed),
                _ => (2, 64, false),
            };
            let TrOp::StoreI(slot) = at(len - 1)? else {
                return None;
            };
            Some((
                len,
                vec![TrOp::ShiftIStoreLocal {
                    list: *list,
                    slot: *slot,
                    bits,
                    signed,
                }],
            ))
        }
        TrOp::LoadI(slot) if matches!(at(1), Some(TrOp::PushILocalVoid(_))) => {
            let Some(TrOp::PushILocalVoid(list)) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::PushISlotLocalVoid {
                    list: *list,
                    slot: *slot,
                }],
            ))
        }
        // ---- compare-and-branch ----
        TrOp::LoadI(slot) => {
            let Some(TrOp::ConstI(c)) = at(1) else {
                return None;
            };
            let c = i32::try_from(*c).ok()?;
            let cmp = TrCmp::of(at(2)?)?;
            let (on, target) = cond_jump(at(3))?;
            Some((
                4,
                vec![TrOp::JumpCmpLC {
                    cmp,
                    on,
                    slot: *slot,
                    c,
                    target,
                }],
            ))
        }
        TrOp::ConstI(c) => {
            let c = i32::try_from(*c).ok()?;
            let cmp = TrCmp::of(at(1)?)?;
            let (on, target) = cond_jump(at(2))?;
            Some((3, vec![TrOp::JumpCmpC { cmp, on, c, target }]))
        }
        TrOp::ElemsLocal(slot) => {
            let Some(TrOp::JumpIfFalseI(target)) = at(1) else {
                return None;
            };
            Some((
                2,
                vec![TrOp::JumpIfEmptyLocal {
                    slot: *slot,
                    target: *target,
                }],
            ))
        }
        op => {
            let cmp = TrCmp::of(op)?;
            let (on, target) = cond_jump(at(1))?;
            Some((2, vec![TrOp::JumpCmp { cmp, on, target }]))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn slot_constant_test_and_branch_is_one_op() {
        let ops = vec![
            TrOp::LoadI(1),
            TrOp::ConstI(92),
            TrOp::EqI,
            TrOp::JumpIfFalseI(5),
            TrOp::IncIVoid(1),
            TrOp::ReturnNil,
        ];
        let out = optimize(ops);
        assert!(matches!(
            out[0],
            TrOp::JumpCmpLC {
                cmp: TrCmp::Eq,
                on: false,
                slot: 1,
                c: 92,
                target: 2
            }
        ));
        assert!(matches!(out[1], TrOp::IncIVoid(1)));
        assert!(matches!(out[2], TrOp::ReturnNil));
    }

    #[test]
    fn a_constant_add_through_a_reference_is_one_op() {
        // `$pos = nqp::add_i($pos, 1)` through `int $pos is rw`, then
        // `nqp::sub_i($pos, 2)` used as a value.
        let ops = vec![
            TrOp::GetRefI(0),
            TrOp::ConstI(1),
            TrOp::AddI,
            TrOp::SetRefI(0),
            TrOp::GetRefI(0),
            TrOp::ConstI(2),
            TrOp::SubI,
            TrOp::ReturnI,
        ];
        let out = optimize(ops);
        assert!(matches!(out[0], TrOp::AddRefICVoid { pos_ref: 0, c: 1 }));
        assert!(matches!(out[1], TrOp::AddRefIC { pos_ref: 0, c: -2 }));
        assert!(matches!(out[2], TrOp::ReturnI));
        assert_eq!(out.len(), 3);
    }

    #[test]
    fn a_constant_add_to_a_slot_is_one_op_only_into_the_same_slot() {
        let ops = vec![
            TrOp::LoadI(3),
            TrOp::ConstI(5),
            TrOp::AddI,
            TrOp::StoreI(3),
            TrOp::LoadI(3),
            TrOp::ConstI(1),
            TrOp::AddI,
            TrOp::StoreI(4),
            TrOp::ReturnNil,
        ];
        let out = optimize(ops);
        assert!(matches!(out[0], TrOp::AddLocalICVoid { slot: 3, c: 5 }));
        assert!(matches!(out[1], TrOp::AddLocalIC { slot: 3, c: 1 }));
        assert!(matches!(out[2], TrOp::StoreI(4)));
    }

    #[test]
    fn a_constant_outside_i32_is_not_fused() {
        let ops = vec![
            TrOp::LoadI(0),
            TrOp::ConstI(i64::from(i32::MAX) + 1),
            TrOp::AddI,
            TrOp::ReturnI,
        ];
        let out = optimize(ops.clone());
        assert_eq!(out.len(), ops.len());
        // `- i32::MIN` does not fit either.
        let ops = vec![
            TrOp::LoadI(0),
            TrOp::ConstI(i64::from(i32::MIN)),
            TrOp::SubI,
            TrOp::ReturnI,
        ];
        assert_eq!(optimize(ops.clone()).len(), ops.len());
    }

    #[test]
    fn a_table_test_and_a_codepoint_test_are_one_op_each() {
        // `nom-ws`: skip while `$ws[ord]` is set; then test a quote.
        let ops = vec![
            TrOp::OrdAtLocalRef {
                text: 1,
                pos_ref: 0,
            },
            TrOp::AtPosIOuter(2),
            TrOp::JumpIfFalseI(4),
            TrOp::Jump(0),
            TrOp::OrdAtLocalRef {
                text: 1,
                pos_ref: 0,
            },
            TrOp::ConstI(34),
            TrOp::EqI,
            TrOp::JumpIfTrueI(9),
            TrOp::ReturnNil,
            TrOp::ReturnNil,
        ];
        let out = optimize(ops);
        assert!(matches!(
            out[0],
            TrOp::OrdAtLocalRef {
                text: 1,
                pos_ref: 0
            }
        ));
        assert!(matches!(
            out[1],
            TrOp::JumpAtPosIOuter {
                outer: 2,
                on: false,
                target: 3
            }
        ));
        assert!(matches!(out[2], TrOp::Jump(0)));
        assert!(matches!(
            out[3],
            TrOp::JumpCmpOrdAtRefC {
                text: 1,
                pos_ref: 0,
                cmp: TrCmp::Eq,
                on: true,
                c: 34,
                target: 5
            }
        ));
        assert_eq!(out.len(), 6);
    }

    #[test]
    fn boxed_slot_copies_and_unboxes_touch_no_bank() {
        let ops = vec![
            TrOp::LoadObj(0),
            TrOp::StoreObj(1),
            TrOp::LoadObj(1),
            TrOp::UnboxI,
            TrOp::ReturnI,
        ];
        let out = optimize(ops);
        assert!(matches!(out[0], TrOp::CopyObjLocal { from: 0, to: 1 }));
        assert!(matches!(out[1], TrOp::UnboxILocal(1)));
        assert!(matches!(out[2], TrOp::ReturnI));
    }

    #[test]
    fn a_window_entered_in_the_middle_is_left_alone() {
        // Index 2 (`EqI`) is a jump target, so the four-op window starting
        // at 0 cannot be fused; `EqI; JumpIfFalseI` from 2 still can.
        let ops = vec![
            TrOp::LoadI(0),
            TrOp::ConstI(1),
            TrOp::EqI,
            TrOp::JumpIfFalseI(0),
            TrOp::JumpIfTrueI(2),
            TrOp::ReturnNil,
        ];
        let out = optimize(ops);
        assert!(matches!(out[0], TrOp::LoadI(0)));
        assert!(matches!(out[1], TrOp::ConstI(1)));
        assert!(matches!(
            out[2],
            TrOp::JumpCmp {
                cmp: TrCmp::Eq,
                on: false,
                target: 0
            }
        ));
        assert!(matches!(out[3], TrOp::JumpIfTrueI(2)));
    }

    #[test]
    fn or_chain_threads_its_keep_jump() {
        // `$c == 9 || $c == 10` as a branch condition.
        let ops = vec![
            TrOp::LoadI(0),           // 0
            TrOp::ConstI(9),          // 1
            TrOp::EqI,                // 2
            TrOp::JumpIfTrueKeepI(8), // 3
            TrOp::PopI,               // 4
            TrOp::LoadI(0),           // 5
            TrOp::ConstI(10),         // 6
            TrOp::EqI,                // 7
            TrOp::JumpIfFalseI(10),   // 8
            TrOp::IncIVoid(1),        // 9
            TrOp::ReturnNil,          // 10
        ];
        let out = optimize(ops);
        let want_first = TrOp::JumpCmpLC {
            cmp: TrCmp::Eq,
            on: true,
            slot: 0,
            c: 9,
            target: 2,
        };
        assert_eq!(format!("{:?}", out[0]), format!("{want_first:?}"));
        assert!(matches!(
            out[1],
            TrOp::JumpCmpLC {
                on: false,
                c: 10,
                target: 3,
                ..
            }
        ));
        assert!(matches!(out[2], TrOp::IncIVoid(1)));
        assert!(matches!(out[3], TrOp::ReturnNil));
    }

    #[test]
    fn copy_loop_is_fused_and_rotated() {
        // `while elems(codes) { my uint32 $o = shift_i(codes); push_i($out, $o) }`
        let ops = vec![
            TrOp::JumpIfEmptyLocal { slot: 0, target: 7 }, // 0
            TrOp::ShiftILocal(0),                          // 1
            TrOp::WrapI {
                bits: 32,
                signed: false,
            }, // 2
            TrOp::StoreI(1),                               // 3
            TrOp::LoadI(1),                                // 4
            TrOp::PushILocalVoid(1),                       // 5
            TrOp::Jump(0),                                 // 6
            TrOp::ReturnNil,                               // 7
        ];
        let out = optimize(ops);
        let got: Vec<String> = out.iter().map(|op| format!("{op:?}")).collect();
        let want: Vec<String> = [
            TrOp::JumpIfEmptyLocal { slot: 0, target: 5 },
            // The rotated loop is a whole copy loop: its shift runs it
            // (`peephole_copy_loop.rs`), the ops behind it stay.
            TrOp::ShiftCopyRun {
                list: 0,
                slot: 1,
                dst: 1,
                bits: 32,
                signed: false,
                push: 2,
            },
            TrOp::PushISlotLocalVoid { list: 1, slot: 1 },
            // The back edge tests the header's condition itself and
            // re-enters the body past the header.
            TrOp::JumpIfNonEmptyLocal { slot: 0, target: 1 },
            TrOp::Jump(5),
            TrOp::ReturnNil,
        ]
        .iter()
        .map(|op| format!("{op:?}"))
        .collect();
        assert_eq!(got, want);
    }

    #[test]
    fn unwrapped_shift_store_and_forward_jumps_are_not_rotated() {
        let ops = vec![
            TrOp::Jump(3),                                 // 0: forward
            TrOp::ShiftILocal(2),                          // 1
            TrOp::StoreI(0),                               // 2
            TrOp::JumpIfEmptyLocal { slot: 2, target: 5 }, // 3
            TrOp::Jump(1),                                 // 4: back edge, header not a test
            TrOp::ReturnNil,                               // 5
        ];
        let out = optimize(ops);
        assert!(matches!(out[0], TrOp::Jump(2)));
        assert!(matches!(
            out[1],
            TrOp::ShiftIStoreLocal {
                list: 2,
                slot: 0,
                bits: 64,
                ..
            }
        ));
        assert!(matches!(
            out[2],
            TrOp::JumpIfEmptyLocal { slot: 2, target: 4 }
        ));
        assert!(matches!(out[3], TrOp::Jump(1)));
        assert_eq!(out.len(), 5);
    }

    #[test]
    fn dead_pushes_vanish_and_their_targets_move_on() {
        let ops = vec![
            TrOp::JumpIfFalseI(2),
            TrOp::Jump(4),
            TrOp::ConstObj(0),
            TrOp::PopObj,
            TrOp::ReturnNil,
        ];
        let out = optimize(ops);
        // Both jumps now land on `ReturnNil`.
        assert!(matches!(out[0], TrOp::JumpIfFalseI(2)));
        assert!(matches!(out[1], TrOp::Jump(2)));
        assert!(matches!(out[2], TrOp::ReturnNil));
        assert_eq!(out.len(), 3);
    }
}
