//! A `for` loop's body entry, resolved once per loop instead of once per
//! iteration (#19537).
//!
//! A loop driver runs its body through `run_range` every iteration, and once
//! the body is hot each of those calls looks its native entry up again
//! (`try_enter_range`: the JIT switch, the range bounds, the 4-slot entry
//! cache) before calling it. [`LoopBodyEntry`] remembers the entry the
//! first time the cache holds it, and later iterations call it directly
//! through `vm_jit_loop_driver::enter_settled_range`, with the same entry poll and the same
//! goto/warn resumption (`finish_native_range`) as `run_range`. An entry
//! never changes once settled (0 -> fn pointer, see `try_enter`), so the
//! remembered one stays valid for the loop's whole run.

use super::*;

/// The state of one loop's body entry.
pub(super) struct LoopBodyEntry {
    start: usize,
    end: usize,
    #[cfg(feature = "jit")]
    state: EntryState,
}

#[cfg(feature = "jit")]
enum EntryState {
    /// Not settled yet; the count is how many more iterations may look.
    Unknown(u32),
    Native(crate::vm::vm_jit::JitEntryFn),
    /// Interpreted for good: a bailout, the JIT is off, or the body stayed
    /// unsettled past its last compile threshold (its cache entry was never
    /// published, the cache being full). `run_range` looks its entry up each
    /// time then.
    Interpreted,
}

impl LoopBodyEntry {
    /// The entry of the body `[start, end)`. `interpreted` keeps it out of
    /// the JIT for good: a parkable `start` body's own loop (ADR-19820).
    // Cost: O(1).
    pub(super) fn new(start: usize, end: usize, interpreted: bool) -> Self {
        #[cfg(not(feature = "jit"))]
        let _ = interpreted;
        LoopBodyEntry {
            start,
            end,
            #[cfg(feature = "jit")]
            state: if interpreted {
                EntryState::Interpreted
            } else {
                let settles = crate::vm::vm_jit_heat::statement_threshold()
                    .max(crate::vm::vm_jit_range_tier::loop_upgrade_threshold());
                EntryState::Unknown(settles.saturating_add(8))
            },
        }
    }
}

impl Interpreter {
    /// Run one iteration of the body of `entry` from `run_start` (the body's
    /// start, or an op inside it when a resumed iteration re-enters a nested
    /// loop): the same outcome as `run_range(code, run_start, end, ..)`.
    // Cost: O(1) plus the body.
    pub(super) fn run_for_body(
        &mut self,
        code: &CompiledCode,
        entry: &mut LoopBodyEntry,
        run_start: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // A parkable `start` body's own loops stay interpreted (ADR-19820).
        #[cfg(feature = "jit")]
        if run_start == entry.start {
            match entry.state {
                EntryState::Native(f) => {
                    let r = crate::vm::vm_jit_loop_driver::enter_settled_range(
                        self,
                        code,
                        f,
                        entry.start,
                        compiled_fns,
                        true,
                    );
                    return self.finish_native_range(code, entry.start, entry.end, compiled_fns, r);
                }
                EntryState::Unknown(left) => {
                    let r = self.run_range(code, entry.start, entry.end, compiled_fns);
                    entry.state = match crate::vm::vm_jit_loop_driver::settled_range_entry(
                        code,
                        entry.start,
                        entry.end,
                    ) {
                        Some(Ok(f)) => EntryState::Native(f),
                        Some(Err(())) => EntryState::Interpreted,
                        None if left == 0 => EntryState::Interpreted,
                        None => EntryState::Unknown(left - 1),
                    };
                    return r;
                }
                EntryState::Interpreted => {}
            }
        }
        // A resumed `take` can finish the last op of the body before the
        // caller enters it again. `run_range` handles that empty remainder
        // and still performs the loop's entry poll.
        debug_assert!((entry.start..=entry.end).contains(&run_start));
        self.run_range(code, run_start, entry.end, compiled_fns)
    }
}
