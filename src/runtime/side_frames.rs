//! Backtrace frames that live beside the routine stack instead of on it.
//!
//! Three kinds of Raku frame have no `RoutineFrame` of their own in mutsu, and
//! are recorded here, then spliced into a backtrace when one is rendered:
//!
//! - **An `EVAL`.** An `EVAL`'d string is a compilation unit of its own
//!   (`EVAL_<n>`), and rakudo's backtrace shows its mainline as a `<unit>`
//!   frame between the code the snippet called and the frame that called
//!   `EVAL`. mutsu runs the snippet on the caller's frame (a real frame would
//!   change what `callframe`, `CALLER::`, `self` and `return` see inside it)
//!   ([#19242]). Without the record, the snippet's line was reported under
//!   its caller's frame, and under the caller's *file* when that caller was a
//!   module routine, so a REPL walking `.backtrace` for the `EVAL_<n>` frame
//!   found none.
//! - **A source `do { ... }` block.** It is a Raku block, so a backtrace
//!   taken inside it shows an anonymous block frame above the routine that
//!   runs it, and that routine's frame at the line the block started on
//!   ([#19244]). Rakudo pays nothing for such a block until a backtrace is
//!   taken. A full `RoutineFrame` push per execution cost a hot `do` loop ~7%
//!   on a release build, so the block leaves only this record: a few words
//!   pushed and popped, and no frame for anything else to see.
//! - **The block of a `.map`, `.grep` or `.first`** whose body runs in place,
//!   without a call per element. One record stands for the whole loop.
//!
//! The records are ordered by the routine-stack depth they were made at
//! (each is popped before the stack shrinks below it), innermost last, so a
//! render merges them with the stack frames in one pass.
//!
//! [#19242]: https://github.com/tokuhirom/mutsu/issues/19242
//! [#19244]: https://github.com/tokuhirom/mutsu/issues/19244

use super::RoutineFrame;
use mutsu_core::routine_frame::FrameDisplay;
use crate::symbol::Symbol;

/// One side frame: the routine-stack depth it was made at, and the frame it
/// stands for in a backtrace.
#[derive(Clone, Copy, Debug)]
pub(crate) struct SideFrame {
    pub(crate) depth: usize,
    pub(crate) frame: RoutineFrame,
    /// An `EVAL`'s `<unit>` (as opposed to a `do` block).
    pub(crate) is_eval: bool,
    /// The index plus one of the innermost `EVAL` record below this one, or
    /// `0`, so [`SideFrames::innermost_eval`] is O(1) under nested blocks.
    prev_eval: u32,
}

/// The live side frames, innermost last.
#[derive(Clone, Debug, Default)]
pub(crate) struct SideFrames(Vec<SideFrame>);

/// A side frame's `RoutineFrame`, called from `line` of `file`.
// Cost: O(1).
fn side_frame(
    package: Symbol,
    name: Symbol,
    line: Option<u32>,
    file: Option<Symbol>,
    def_file: Option<Symbol>,
    is_block: bool,
) -> RoutineFrame {
    RoutineFrame {
        package,
        lexical_package: None,
        name,
        line,
        file,
        is_method: false,
        is_submethod: false,
        is_block,
        is_inlined_block: is_block,
        is_hidden_from_backtrace: false,
        def_file,
        invocation_id: 0,
        callable_id: 0,
        outer_id: 0,
        code: 0,
        fixtures: 0,
        unit_scoped: false,
        fixtures_floor: 0,
        value_only_result: false,
        display: Default::default(),
    }
}

impl SideFrames {
    // Cost: O(1) amortized.
    fn push(&mut self, depth: usize, frame: RoutineFrame, is_eval: bool) -> usize {
        let saved = self.0.len();
        let prev_eval = match self.0.last() {
            Some(last) if last.is_eval => saved as u32,
            Some(last) => last.prev_eval,
            None => 0,
        };
        self.0.push(SideFrame {
            depth,
            frame,
            is_eval,
            prev_eval,
        });
        saved
    }

    /// Enter an `EVAL` of `unit`, called from `line` of `file` while the
    /// routine stack is `depth` deep. Returns the count to [`Self::leave`] to.
    // Cost: O(1) amortized.
    pub(crate) fn enter_eval(
        &mut self,
        depth: usize,
        unit: Symbol,
        package: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
    ) -> usize {
        let frame = RoutineFrame {
            display: FrameDisplay::EvalUnit,
            ..side_frame(package, crate::sym!("<unit>"), line, file, Some(unit), false)
        };
        self.push(depth, frame, true)
    }

    /// Enter a source `do` block, or a loop over the block of a list method,
    /// that starts at `line` of `file`, while the routine stack is `depth`
    /// deep. Returns the count to [`Self::leave`] to.
    // Cost: O(1) amortized.
    pub(crate) fn enter_block(
        &mut self,
        depth: usize,
        package: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
    ) -> usize {
        let frame = RoutineFrame {
            display: FrameDisplay::Block,
            ..side_frame(package, crate::sym!(""), line, file, None, true)
        };
        self.push(depth, frame, false)
    }

    /// The innermost running `EVAL`, if any.
    // Cost: O(1).
    pub(crate) fn innermost_eval(&self) -> Option<&SideFrame> {
        let last = self.0.last()?;
        if last.is_eval {
            return Some(last);
        }
        match last.prev_eval {
            0 => None,
            n => self.0.get(n as usize - 1),
        }
    }

    /// Leave every side frame entered after the enter that returned `saved`.
    // Cost: O(1).
    pub(crate) fn leave(&mut self, saved: usize) {
        self.0.truncate(saved);
    }

    /// The side frames whose depth is within a `len`-deep stack, outermost
    /// first.
    // Cost: O(f), f = live side frames (the `EVAL`s and `do` blocks running).
    pub(crate) fn within(&self, len: usize) -> Vec<SideFrame> {
        self.0.iter().filter(|e| e.depth <= len).copied().collect()
    }

    /// Splice `side` (outermost first) into `frames` (outermost first) at
    /// their depths.
    // Cost: O(s + f), s = frames, f = side frames.
    pub(crate) fn splice(frames: Vec<RoutineFrame>, side: &[SideFrame]) -> Vec<RoutineFrame> {
        if side.is_empty() {
            return frames;
        }
        let mut out = Vec::with_capacity(frames.len() + side.len());
        let mut pending = side.iter().peekable();
        for (i, frame) in frames.into_iter().enumerate() {
            while let Some(e) = pending.next_if(|e| e.depth <= i) {
                out.push(e.frame);
            }
            out.push(frame);
        }
        out.extend(pending.map(|e| e.frame));
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn innermost_eval_skips_blocks() {
        let mut side = SideFrames::default();
        let p = crate::sym!("");
        assert!(side.innermost_eval().is_none());
        side.enter_block(0, p, Some(1), None);
        assert!(side.innermost_eval().is_none());
        let e = side.enter_eval(1, crate::sym!("EVAL_0"), p, Some(2), None);
        side.enter_block(1, p, Some(3), None);
        side.enter_block(2, p, Some(4), None);
        assert_eq!(side.innermost_eval().map(|f| f.depth), Some(1));
        side.leave(e);
        assert!(side.innermost_eval().is_none());
    }
}
