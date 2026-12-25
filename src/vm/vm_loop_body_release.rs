//! Per-iteration lifetime of a loop body's `my` scalars while a `DESTROY`
//! exists (#19546).
//!
//! Each iteration of a Raku loop body is its own block entry: the scalars it
//! declares die when the iteration ends, so rakudo's next collection -- a
//! `$*VM.request-garbage-collection` at the top of the next iteration --
//! finalizes them. mutsu reuses the body's slots across iterations, and a slot
//! kept the previous iteration's value until the next iteration's declaration
//! re-ran, one statement too late: a `DESTROY` that rakudo had already run was
//! still pending (roast `S12-construction/destruction.t` made a second object
//! because of it).
//!
//! So at the end of each iteration the loop drops the slot's own reference to
//! what each body declaration bound. That is only observable through a
//! `DESTROY`, so it is done only while the process-wide latch says one exists
//! (`any_destroy_method_declared`), and the slots are collected once per loop
//! entry, not per iteration. Dropping the slot's reference never clears a
//! captured cell: a closure that captured the variable holds the cell itself.
//!
//! A loop kernel (ADR-19288 D5) runs iterations natively without this
//! boundary, so a loop with slots to release declines its kernel. A `DESTROY`
//! declared while a loop is already running takes effect from that loop's next
//! entry; until then its body values die one iteration late, as before.

use super::*;
use crate::opcode::DeclReset;

impl Interpreter {
    /// An iteration ended: drop each body slot's reference to its value, as
    /// the iteration's block exit would (see the module docs). The next
    /// iteration's declaration re-initializes the slot either way.
    // Cost: O(s), s = slots released (one branch when there are none).
    #[inline(always)]
    pub(super) fn release_loop_body_slots(&mut self, slots: Option<&[u32]>) {
        if let Some(slots) = slots {
            self.release_loop_body_slots_now(slots);
        }
    }

    // Cost: O(s), s = slots released.
    #[cold]
    #[inline(never)]
    fn release_loop_body_slots_now(&mut self, slots: &[u32]) {
        for &slot in slots {
            if let Some(v) = self.locals.get_mut(slot as usize) {
                *v = Value::package(crate::symbol::wk::any());
            }
        }
    }
}

/// The local slots of the scalar `my` declarations in `code.ops[start..end]`
/// to release at each iteration end, or `None` when no `DESTROY` exists or
/// the body declares none.
// Cost: O(1) without a DESTROY anywhere (one atomic load); otherwise O(b),
// b = the body's opcodes, once per loop entry.
#[inline]
pub(super) fn loop_body_release_slots(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> Option<Box<[u32]>> {
    if !crate::value::any_destroy_method_declared() {
        return None;
    }
    collect_loop_body_release_slots(code, start, end)
}

/// The scan half of [`loop_body_release_slots`], out of line so the
/// latch test is all a loop entry inlines.
// Cost: O(log d + k), d = plain declarations of the chunk, k = those of the
// body; the chunk is scanned once.
#[cold]
#[inline(never)]
fn collect_loop_body_release_slots(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> Option<Box<[u32]>> {
    let decls = code.plain_decl_ops_memo.get_or_init(|| {
        code.ops
            .iter()
            .enumerate()
            .filter_map(|(ip, op)| match op {
                OpCode::SetVarDynamic {
                    dynamic: false,
                    local_slot: Some(slot),
                    reset: DeclReset::Fresh | DeclReset::SeedIfUnbound | DeclReset::Shadow,
                    ..
                } => Some((ip as u32, *slot)),
                _ => None,
            })
            .collect()
    });
    let from = decls.partition_point(|&(ip, _)| (ip as usize) < start);
    let to = decls.partition_point(|&(ip, _)| (ip as usize) < end);
    (from < to).then(|| decls[from..to].iter().map(|&(_, slot)| slot).collect())
}
