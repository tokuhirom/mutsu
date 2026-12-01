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

use super::{CompiledCode, OpCode};

/// The memo's value for a pool that holds a by-name body.
const RUNS_BY_NAME: usize = usize::MAX;

impl CompiledCode {
    /// Whether every `stmt_pool` body is a closure literal whose compiled body
    /// is what runs: `MakeAnonSub`, `MakeAnonSubParams`, `MakeLambda` or
    /// `MakeBlockClosure` with a compiled code. Such a body reads this chunk's
    /// locals through its upvalues, never by name. `true` for an empty pool.
    // Cost: O(o + p), o = ops, p = `stmt_pool` slots.
    pub(super) fn stmt_pool_only_compiled_closures(&self) -> bool {
        if self.stmt_pool.is_empty() {
            return true;
        }
        let mut compiled = vec![false; self.stmt_pool.len()];
        for op in &self.ops {
            let idx = match op {
                OpCode::MakeAnonSub(idx, Some(_), _)
                | OpCode::MakeAnonSubParams(idx, Some(_), _, _, _)
                | OpCode::MakeLambda(idx, Some(_), _)
                | OpCode::MakeBlockClosure(idx, Some(_)) => *idx,
                _ => continue,
            };
            if let Some(seen) = compiled.get_mut(idx as usize) {
                *seen = true;
            }
        }
        compiled.into_iter().all(|seen| seen)
    }

    /// Whether some `stmt_pool` body may run by name against this chunk's
    /// env (see the module docs). The answer is memoized with the pool length
    /// it was computed for, so a pool that grows afterwards (a run-time-built
    /// chunk being patched) is asked again rather than trusted.
    // Cost: O(1) after the first call per chunk; O(o + p) once.
    #[inline]
    pub(crate) fn stmt_pool_runs_by_name(&self) -> bool {
        let len = self.stmt_pool.len();
        if len == 0 {
            return false;
        }
        let memo = *self.stmt_pool_closure_len.get_or_init(|| {
            if self.stmt_pool_only_compiled_closures() {
                len
            } else {
                RUNS_BY_NAME
            }
        });
        memo != len
    }
}
