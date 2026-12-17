//! Index-driven codepoint scans as one op (#8673).
//!
//! JSON::Fast's `str-escape` walks a `Uni` by index:
//!
//! ```text
//!  h    IncI(i)                                  -- ++$i
//!  h+1  ElemsLocal(codes)
//!  h+2  JumpCmp { Lt, on: false, target: exit }   -- $i < elems($codes)
//!  h+3  LoadI(i)
//!  h+4  AtPosILocal(codes)
//!  h+5  StoreI(code)                              -- $code = atpos_i($codes, $i)
//!  h+6  JumpCmpLC { Le, on: true,  slot: code, c: 92,  target: .. }
//!  h+7  JumpCmpLC { Ge, on: false, slot: code, c: 128, target: h }
//!       ...                                      -- the escapes
//! ```
//!
//! Every character that needs no escape walks the tests straight back to
//! `h`, so the loop paid six ops plus its tests per character: most of a
//! `to-json` of short strings. The tests read nothing but `code`, so where a
//! codepoint goes is decided by its value alone, and the loop can run inside
//! one op until a codepoint leaves for somewhere other than `h` or the index
//! runs past the end.
//!
//! [`fuse_index_scans`] replaces `h` by [`TrOp::IndexScanRun`] in place.
//! Nothing moves: the six ops behind it stay where they were, since the paths
//! that leave the loop (an escape) come back to `h` and run the fused op
//! again.

use crate::trir_ir::{TrCmp, TrOp};

/// The most tests a codepoint may walk between the read and the way back.
const MAX_TESTS: usize = 16;

/// Where codepoint `v` leaves the tests that start at `h + 6`: `Some(h)` when
/// they lead it back to the loop head, `None` when they lead anywhere else.
/// The tests are [`TrOp::JumpCmpLC`] of `code` (or a `Jump`) that go forward
/// or back to `h`; anything else ends the walk.
// Cost: O(MAX_TESTS).
fn walk(ops: &[TrOp], h: usize, code: u16, v: i64) -> Option<usize> {
    let mut j = h + 6;
    for _ in 0..MAX_TESTS {
        let next = match ops.get(j)? {
            TrOp::JumpCmpLC {
                cmp,
                on,
                slot,
                c,
                target,
            } if *slot == code => {
                if cmp.eval(v, *c as i64) == *on {
                    *target as usize
                } else {
                    j + 1
                }
            }
            TrOp::Jump(t) => *t as usize,
            _ => return None,
        };
        if next == h {
            return Some(h);
        }
        if next <= j {
            return None;
        }
        j = next;
    }
    None
}

/// The fused op for an index scan headed at `h`, and its ASCII mask (bit `c`
/// set when codepoint `c` walks the tests back to `h`); `None` when `h` does
/// not head one, or when no ASCII codepoint goes round.
// Cost: O(128 * MAX_TESTS).
fn index_scan(ops: &[TrOp], h: usize) -> Option<(u16, u16, u16, u32, u128)> {
    let TrOp::IncI(idx) = *ops.get(h)? else {
        return None;
    };
    let TrOp::ElemsLocal(list) = *ops.get(h + 1)? else {
        return None;
    };
    let TrOp::JumpCmp {
        cmp: TrCmp::Lt,
        on: false,
        target: exit,
    } = *ops.get(h + 2)?
    else {
        return None;
    };
    if !matches!(ops.get(h + 3)?, TrOp::LoadI(i) if *i == idx)
        || !matches!(ops.get(h + 4)?, TrOp::AtPosILocal(l) if *l == list)
    {
        return None;
    }
    let TrOp::StoreI(code) = *ops.get(h + 5)? else {
        return None;
    };
    if code == idx {
        return None;
    }
    let mask = (0..128u32)
        .filter(|&c| walk(ops, h, code, i64::from(c)) == Some(h))
        .fold(0u128, |m, c| m | 1 << c);
    (mask != 0).then_some((idx, list, code, exit, mask))
}

/// Replace each index scan's head by [`TrOp::IndexScanRun`], appending its
/// mask to `masks` (shared with the copy loops, `TrChunk::copy_masks`). In
/// place; no op moves, so no target changes.
// Cost: O(n * 128 * MAX_TESTS) worst case, n = ops in the chunk; a head is a
// rare op shape, so in practice O(n).
pub(crate) fn fuse_index_scans(ops: &mut [TrOp], masks: &mut Vec<u128>) {
    for h in 0..ops.len() {
        let Some((idx, list, code, exit, mask)) = index_scan(ops, h) else {
            continue;
        };
        let Ok(plan) = u16::try_from(masks.len()) else {
            continue;
        };
        masks.push(mask);
        ops[h] = TrOp::IndexScanRun {
            idx,
            list,
            code,
            plan,
            exit,
        };
    }
}
