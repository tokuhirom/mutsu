//! Whether a chunk's `stmt_pool` holds only closure literals that run their
//! compiled body, memoized per chunk.
//!
//! A body stashed in `stmt_pool` that runs by name against the live env (a
//! `gather`, an enum or subset declaration, a phaser, a closure with no
//! compiled body) can name any lexical of the chunk, so such a chunk mirrors
//! every store and parameter into env (`CompiledCode::mirrors_all_params`).
//! A closure literal with a compiled body does not: it reads the chunk's
//! locals through its upvalues, which `free_var_syms` accounts for. Before
//! this distinction, any closure in a routine (`$s.substr(*-16)`, `{ 1 }`)
//! made every store in it pay the env write, and `$s ~= ...` lost its
//! in-place append (#19751).
//!
//! The relaxation is limited to routines (`sub`/`method` bodies). A
//! non-routine chunk can be read back by name after it runs, whatever its
//! pool holds: a role body's lexicals are persisted from the env as the
//! composing class's statics (`t/oo/role/role-body-statics-only-declared.t`).

use super::{CompiledCode, OpCode};

/// The memo's value for a pool that holds a by-name body.
const RUNS_BY_NAME: usize = usize::MAX;

impl CompiledCode {
    /// Whether every `stmt_pool` body is a `MakeAnonSub` closure literal whose
    /// compiled body is what runs: such a body reads this chunk's locals
    /// through its upvalues, never by name (ADR-17376's readonly-term
    /// decision). `true` for an empty pool.
    // Cost: O(o + p), o = ops, p = `stmt_pool` slots.
    pub(super) fn stmt_pool_only_compiled_closures(&self) -> bool {
        self.stmt_pool_all_made_by(|op| match op {
            OpCode::MakeAnonSub(idx, Some(_), _) => Some(*idx),
            _ => None,
        })
    }

    /// As [`Self::stmt_pool_only_compiled_closures`], for every op that makes
    /// a closure value from a compiled body: `MakeAnonSub`,
    /// `MakeAnonSubParams`, `MakeLambda` and `MakeBlockClosure`.
    // Cost: O(o + p), o = ops, p = `stmt_pool` slots.
    fn stmt_pool_only_compiled_closure_literals(&self) -> bool {
        self.stmt_pool_all_made_by(|op| match op {
            OpCode::MakeAnonSub(idx, Some(_), _)
            | OpCode::MakeAnonSubParams(idx, Some(_), _, _, _)
            | OpCode::MakeLambda(idx, Some(_), _)
            | OpCode::MakeBlockClosure(idx, Some(_)) => Some(*idx),
            _ => None,
        })
    }

    /// Whether every `stmt_pool` slot is named by an op `pool_idx` maps to it.
    // Cost: O(o + p), o = ops, p = `stmt_pool` slots.
    fn stmt_pool_all_made_by(&self, pool_idx: impl Fn(&OpCode) -> Option<u32>) -> bool {
        if self.stmt_pool.is_empty() {
            return true;
        }
        let mut made = vec![false; self.stmt_pool.len()];
        for idx in self.ops.iter().filter_map(&pool_idx) {
            if let Some(seen) = made.get_mut(idx as usize) {
                *seen = true;
            }
        }
        made.into_iter().all(|seen| seen)
    }

    /// Whether some `stmt_pool` body may run by name against this chunk's
    /// env, or the chunk is not a routine and has a pool at all (see the
    /// module docs). The answer is memoized with the pool length it was
    /// computed for, so a pool that grows afterwards (a run-time-built chunk
    /// being patched) is asked again rather than trusted.
    // Cost: O(1) after the first call per chunk; O(o + p) once.
    #[inline]
    pub(crate) fn stmt_pool_runs_by_name(&self) -> bool {
        let len = self.stmt_pool.len();
        if len == 0 {
            return false;
        }
        if !self.is_routine {
            return true;
        }
        let memo = *self.stmt_pool_closure_len.get_or_init(|| {
            if self.stmt_pool_only_compiled_closure_literals() {
                len
            } else {
                RUNS_BY_NAME
            }
        });
        memo != len
    }
}
