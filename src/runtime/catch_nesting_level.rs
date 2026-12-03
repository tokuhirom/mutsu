//! ADR-19969: running an inline `CATCH` handler that a suspended run
//! installed, from a throw inside a nested VM run.
//!
//! A nested run (`with_nested_registers`: a map/grep callback loop, an `EVAL`,
//! a block a built-in runs) takes the suspended run's call frames and parks
//! them in `control.nested_run_frames`. The slot stack (`self.locals`) is
//! shared, so the installing activation's slots stay where its handler entry
//! recorded them; only the call frames, which the handler's env and upvalue
//! reconstruction index by depth, belong to another level. Swapping that
//! level's frames back in gives the handler exactly the view it would have had
//! without the nested run.

use super::*;

/// The nesting levels set aside while a handler of an outer level runs.
pub(super) struct ParkedLevels {
    /// The parked frames of the handler's level and of every level above it,
    /// with the handler's own level's entry emptied while it runs.
    tail: Vec<Vec<crate::vm::VmCallFrame>>,
    /// The call frames of the run that threw.
    current: Vec<crate::vm::VmCallFrame>,
}

impl Interpreter {
    /// Make nesting level `level` current: its call frames are swapped in and
    /// the levels above it are set aside, so a nested run the handler opens
    /// starts at `level`, and a throw in the handler sees only the levels up
    /// to it. `None` when `level` is the current level.
    // Cost: O(d), d = nesting levels above `level`.
    pub(super) fn enter_nesting_level(&mut self, level: usize) -> Option<ParkedLevels> {
        if level >= self.control.nested_run_frames.len() {
            return None;
        }
        let mut tail = self.control.nested_run_frames.split_off(level);
        let frames = std::mem::take(&mut tail[0]);
        let current = std::mem::replace(&mut self.call_frames, frames);
        Some(ParkedLevels { tail, current })
    }

    /// Undo [`Self::enter_nesting_level`].
    // Cost: O(d), d = the levels it set aside.
    pub(super) fn leave_nesting_level(&mut self, parked: ParkedLevels) {
        let ParkedLevels { mut tail, current } = parked;
        tail[0] = std::mem::replace(&mut self.call_frames, current);
        self.control.nested_run_frames.extend(tail);
    }
}
