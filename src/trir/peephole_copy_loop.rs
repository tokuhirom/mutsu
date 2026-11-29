//! Codepoint copy loops as one op (#8673).
//!
//! The per-character loop of `JSON::Fast`'s `unjsonify-string` is, after the
//! rules of [`super::peephole`] reach their fixpoint, six ops:
//!
//! ```text
//!  h    ShiftIStoreLocal { list: L, slot: S }
//!  h+1  JumpCmpLC { Eq, on: false, slot: S, c: 92, target: t }   -- not `\`
//!       ...
//!  t    JumpCmpLC { Eq, on: true,  slot: S, c: 9,  target: die }
//!  t+1  JumpCmpLC { Eq, on: false, slot: S, c: 10, target: p }
//!       ...
//!  p    PushISlotLocalVoid { list: D, slot: S }
//!  p+1  JumpIfNonEmptyLocal { slot: L, target: h }
//! ```
//!
//! Each op is cheap on its own; what the loop pays for is dispatching six of
//! them per character, about a third of every op a decode runs. The tests
//! between the shift and the push read nothing but `S`, so the codepoint's
//! whole path through them is decided by its value: the loop can run inside
//! one op, walking the tests itself, until a codepoint leaves for somewhere
//! other than the push or the list runs out.
//!
//! `nom-ws`'s whitespace skip is the same shape on a smaller scale: four ops
//! per whitespace character (read the codepoint at `$pos`, test it in the
//! table, advance `$pos`, jump back), which [`TrOp::ScanAtPosIRef`] runs as
//! one.
//!
//! [`fuse_copy_loops`] replaces the shift at `h` by [`TrOp::ShiftCopyRun`]
//! in place. Nothing moves: the tests, the push and the back edge stay where
//! they were, since the paths that leave the loop (an escape, an error) and
//! come back to it still run them one by one.

use super::TrOp;

/// The most tests a codepoint may pass through between the shift and the
/// push. A longer chain is left to the switch loop: the walk is per
/// codepoint, so it should stay a handful of comparisons.
const MAX_TESTS: usize = 16;

/// Replace each codepoint copy loop's shift by [`TrOp::ShiftCopyRun`], and
/// each character-class scan loop's read by [`TrOp::ScanAtPosIRef`].
/// In place; no op moves, so no target changes. Answers the copy loops'
/// ASCII masks, indexed by each `ShiftCopyRun`'s `plan`: bit `c` is set when
/// codepoint `c` walks the tests to the push.
// Cost: O(n * MAX_TESTS + r * 128 * MAX_TESTS), n = ops in the chunk, r = copy
// loops fused.
pub(crate) fn fuse_copy_loops(ops: &mut [TrOp]) -> Vec<u128> {
    let mut masks = Vec::new();
    for h in 0..ops.len() {
        if let Some(scan) = scan_loop(ops, h) {
            ops[h] = scan;
            continue;
        }
        let TrOp::ShiftIStoreLocal {
            list,
            slot,
            bits,
            signed,
        } = ops[h]
        else {
            continue;
        };
        let Some((push, dst)) = copy_path(ops, h, list, slot) else {
            continue;
        };
        let Ok(plan) = u16::try_from(masks.len()) else {
            continue;
        };
        masks.push(
            (0..128u32)
                .filter(|&c| copy_run_walk(ops, h, slot, i64::from(c)) == push)
                .fold(0u128, |m, c| m | 1 << c),
        );
        ops[h] = TrOp::ShiftCopyRun {
            list,
            slot,
            dst,
            plan,
            bits,
            signed,
            push: push as u32,
        };
    }
    masks
}

/// Where codepoint `v` leaves the tests that follow the copy loop headed at
/// `h`: each is a [`TrOp::JumpCmpLC`] of `slot`, and all jump forward
/// ([`copy_path`] checked both), so the walk ends.
// Cost: O(t), t = tests walked.
#[inline]
pub(crate) fn copy_run_walk(ops: &[TrOp], h: usize, slot: u16, v: i64) -> usize {
    let mut j = h + 1;
    while let Some(TrOp::JumpCmpLC {
        cmp,
        on,
        slot: s,
        c,
        target,
    }) = ops.get(j)
        && *s == slot
    {
        j = if cmp.eval(v, *c as i64) == *on {
            *target as usize
        } else {
            j + 1
        };
    }
    j
}

/// The [`TrOp::ScanAtPosIRef`] for a character-class scan loop headed at
/// `h`: `OrdAtLocalRef { text, pos_ref }; JumpAtPosIOuter { outer, on,
/// target: exit }; AddRefICVoid { pos_ref, c }; Jump(h)`, the one reference
/// read, tested and advanced. The four ops stay behind it, as for a copy
/// loop.
// Cost: O(1).
fn scan_loop(ops: &[TrOp], h: usize) -> Option<TrOp> {
    let TrOp::OrdAtLocalRef { text, pos_ref } = *ops.get(h)? else {
        return None;
    };
    let TrOp::JumpAtPosIOuter {
        outer,
        on,
        target: exit,
    } = *ops.get(h + 1)?
    else {
        return None;
    };
    let TrOp::AddRefICVoid { pos_ref: r, c } = *ops.get(h + 2)? else {
        return None;
    };
    match ops.get(h + 3)? {
        TrOp::Jump(back) if *back as usize == h && r == pos_ref => Some(TrOp::ScanAtPosIRef {
            text,
            pos_ref,
            outer,
            on,
            c,
            exit,
        }),
        _ => None,
    }
}

/// The push of the copy loop headed by the shift at `h`, and the list it
/// pushes onto: the one leaf of the test tree below `h` that pushes `slot`
/// and jumps back to `h` while `list` is not empty. `None` when the tests
/// read anything but `slot`, jump backwards (the walk must end), number more
/// than [`MAX_TESTS`], or no leaf is such a push.
// Cost: O(MAX_TESTS).
fn copy_path(ops: &[TrOp], h: usize, list: u16, slot: u16) -> Option<(usize, u16)> {
    let mut found = None;
    let mut stack = vec![h + 1];
    let mut tests = 0;
    while let Some(j) = stack.pop() {
        match ops.get(j)? {
            TrOp::JumpCmpLC {
                slot: s, target, ..
            } if *s == slot => {
                tests += 1;
                let t = *target as usize;
                if tests > MAX_TESTS || t <= j {
                    return None;
                }
                stack.push(j + 1);
                stack.push(t);
            }
            TrOp::PushISlotLocalVoid { list: dst, slot: s }
                if *s == slot
                    && matches!(
                        ops.get(j + 1),
                        Some(TrOp::JumpIfNonEmptyLocal { slot: l, target })
                            if *l == list && *target as usize == h
                    ) =>
            {
                match found {
                    None => found = Some((j, *dst)),
                    Some((p, _)) if p == j => {}
                    Some(_) => return None,
                }
            }
            // Any other leaf leaves the loop.
            _ => {}
        }
    }
    found
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::trir::TrCmp;

    fn test(c: i32, on: bool, target: u32) -> TrOp {
        TrOp::JumpCmpLC {
            cmp: TrCmp::Eq,
            on,
            slot: 1,
            c,
            target,
        }
    }

    fn shift() -> TrOp {
        TrOp::ShiftIStoreLocal {
            list: 0,
            slot: 1,
            bits: 32,
            signed: false,
        }
    }

    #[test]
    fn unjsonify_shaped_loop_is_one_op() {
        let mut ops = vec![
            shift(),            // 0
            test(92, false, 3), // 1: not `\`
            TrOp::Jump(8),      // 2: the escape path
            test(9, true, 5),   // 3: a tab dies
            test(10, false, 6), // 4: not a newline: copy it
            TrOp::ReturnNil,    // 5: the error path
            TrOp::PushISlotLocalVoid { list: 2, slot: 1 },
            TrOp::JumpIfNonEmptyLocal { slot: 0, target: 0 },
            TrOp::ReturnNil, // 8
        ];
        let masks = fuse_copy_loops(&mut ops);
        assert!(matches!(
            ops[0],
            TrOp::ShiftCopyRun {
                list: 0,
                slot: 1,
                dst: 2,
                push: 6,
                ..
            }
        ));
        // Every ASCII codepoint but `\`, tab and newline copies.
        let want = (0..128u32)
            .filter(|c| ![92, 9, 10].contains(c))
            .fold(0u128, |m, c| m | 1 << c);
        assert_eq!(masks, vec![want]);
        // The ops it stands for stay where they were.
        assert!(matches!(ops[1], TrOp::JumpCmpLC { c: 92, .. }));
        assert!(matches!(ops[6], TrOp::PushISlotLocalVoid { .. }));
    }

    #[test]
    fn a_test_of_another_slot_or_a_backward_test_is_not_fused() {
        let mut other = vec![
            shift(),
            TrOp::JumpCmpLC {
                cmp: TrCmp::Eq,
                on: false,
                slot: 7,
                c: 1,
                target: 2,
            },
            TrOp::PushISlotLocalVoid { list: 2, slot: 1 },
            TrOp::JumpIfNonEmptyLocal { slot: 0, target: 0 },
        ];
        fuse_copy_loops(&mut other);
        // A test of another slot is a leaf that is not the push, and it is
        // the only leaf: there is no copy path.
        assert!(matches!(other[0], TrOp::ShiftIStoreLocal { .. }));

        let mut backward = vec![
            shift(),
            test(92, false, 0),
            TrOp::PushISlotLocalVoid { list: 2, slot: 1 },
            TrOp::JumpIfNonEmptyLocal { slot: 0, target: 0 },
        ];
        fuse_copy_loops(&mut backward);
        assert!(matches!(backward[0], TrOp::ShiftIStoreLocal { .. }));
    }

    #[test]
    fn nom_ws_shaped_scan_is_one_op() {
        let mut ops = vec![
            TrOp::OrdAtLocalRef {
                text: 0,
                pos_ref: 1,
            },
            TrOp::JumpAtPosIOuter {
                outer: 0,
                on: false,
                target: 4,
            },
            TrOp::AddRefICVoid { pos_ref: 1, c: 1 },
            TrOp::Jump(0),
            TrOp::ReturnNil,
        ];
        fuse_copy_loops(&mut ops);
        assert!(matches!(
            ops[0],
            TrOp::ScanAtPosIRef {
                text: 0,
                pos_ref: 1,
                outer: 0,
                on: false,
                c: 1,
                exit: 4,
            }
        ));
        // Advancing another reference than the one read is not a scan.
        let mut other = vec![
            TrOp::OrdAtLocalRef {
                text: 0,
                pos_ref: 1,
            },
            TrOp::JumpAtPosIOuter {
                outer: 0,
                on: false,
                target: 4,
            },
            TrOp::AddRefICVoid { pos_ref: 2, c: 1 },
            TrOp::Jump(0),
            TrOp::ReturnNil,
        ];
        fuse_copy_loops(&mut other);
        assert!(matches!(other[0], TrOp::OrdAtLocalRef { .. }));
    }

    #[test]
    fn a_push_that_does_not_loop_back_is_not_fused() {
        let mut ops = vec![
            shift(),
            TrOp::PushISlotLocalVoid { list: 2, slot: 1 },
            TrOp::JumpIfNonEmptyLocal { slot: 3, target: 0 },
        ];
        fuse_copy_loops(&mut ops);
        assert!(matches!(ops[0], TrOp::ShiftIStoreLocal { .. }));
    }
}
