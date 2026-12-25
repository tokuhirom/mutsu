//! Which frames the text of a backtrace lists, and how it names them.
//!
//! Rakudo's text is not the list of frames. A routine is listed as itself. A
//! block is listed as the nearest frame on the stack that lexically encloses
//! it, and the walk goes on below that frame, so the routine that was handed
//! the block and called it does not appear (#23911):
//!
//! ```raku
//! sub f(&c) { c() }
//! sub g { f { die "x" } }     # in sub g, in block <unit>; no line for f
//! g
//! ```

use super::vm_backtrace::{
    BacktraceCapture, is_anonymous_block, is_anonymous_routine, routine_display_name,
};
use crate::runtime::RoutineFrame;
use mutsu_core::routine_frame::FrameDisplay;

/// What the text says for one frame of the stack.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Shown {
    /// The frame's own name.
    Itself,
    /// The name of the routine at this index of the stack.
    As(usize),
    /// `<unit>`: the block is written in a mainline that is running.
    Unit,
    /// A block with no name to give.
    Block,
    /// Nothing.
    Nothing,
}

/// Where the code around a called block is.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Outer {
    /// At this index of the stack.
    Frame(usize),
    /// In the program's mainline.
    Mainline,
    /// None of it is running.
    NotRunning,
}

/// What the text says for each frame of a stack (outermost first).
pub(super) struct ShownFrames {
    shown: Vec<Shown>,
    /// A block already stands for the program's mainline, so that has no line
    /// of its own.
    pub(super) unit_is_shown: bool,
}

/// The word a backtrace puts before the name of a routine's frame.
// Cost: O(1).
fn routine_kind(frame: &RoutineFrame) -> &'static str {
    match frame.display {
        FrameDisplay::Method => "method",
        FrameDisplay::Submethod => "submethod",
        FrameDisplay::Regex => "regex",
        FrameDisplay::ByFlags | FrameDisplay::EvalUnit => {
            if frame.is_submethod {
                "submethod"
            } else if frame.is_method {
                "method"
            } else {
                "sub"
            }
        }
    }
}

/// Whether the text of a backtrace leaves the frame out. An anonymous block is
/// covered by the line of the code around it, an `EVAL`'s mainline by the line
/// of the `EVAL` call.
// Cost: O(1).
fn is_left_out_of_text(frame: &RoutineFrame) -> bool {
    is_anonymous_block(frame)
        || frame.is_hidden_from_backtrace
        || frame.display == FrameDisplay::EvalUnit
}

impl ShownFrames {
    /// The line for frame `i` of `stack`, whose code was at `location`.
    // Cost: O(|name|).
    pub(super) fn line(&self, i: usize, stack: &[RoutineFrame], location: &str) -> Option<String> {
        let frame = match self.shown[i] {
            Shown::Nothing => return None,
            Shown::Unit => return Some(format!("  in block <unit>{location}")),
            Shown::Block => return Some(format!("  in block {location}")),
            Shown::Itself => &stack[i],
            Shown::As(routine) => &stack[routine],
        };
        if (frame.name.is_empty() && !is_anonymous_routine(frame))
            || frame.name == crate::sym!("<unit>")
            || frame.name == crate::sym!("<pointy-block>")
        {
            return Some(format!("  in block <unit>{location}"));
        }
        let name = routine_display_name(frame);
        Some(format!("  in {} {name}{location}", routine_kind(frame)))
    }
}

impl BacktraceCapture {
    /// Whether `frame`, entry `i` of the stack (outermost first),
    /// is the block a thread was started with. No code around that block is on
    /// the thread's stack, so the text lists the block itself.
    // Cost: O(1).
    fn is_thread_block(&self, i: usize, frame: &RoutineFrame) -> bool {
        self.on_thread && i == 0 && is_anonymous_block(frame)
    }

    /// Decide what the text says for each frame of `stack` (outermost first).
    // Cost: O(s * b), s = frames, b = called blocks among them whose enclosing
    // callable is not on the stack (O(s) otherwise).
    pub(super) fn shown_frames(&self, stack: &[RoutineFrame]) -> ShownFrames {
        let mut shown = vec![Shown::Nothing; stack.len()];
        let mut unit_is_shown = false;
        let mut end = stack.len();
        while end > 0 {
            let i = end - 1;
            let frame = &stack[i];
            end = i;
            if self.is_thread_block(i, frame) {
                shown[i] = Shown::Block;
            } else if frame.is_block && frame.callable_id != 0 {
                shown[i] = match self.outer_of(i, stack) {
                    Outer::Frame(outer) => {
                        end = outer;
                        if stack[outer].display == FrameDisplay::EvalUnit {
                            Shown::Unit
                        } else if stack[outer].is_block {
                            Shown::Block
                        } else if stack[outer].is_hidden_from_backtrace {
                            Shown::Nothing
                        } else {
                            Shown::As(outer)
                        }
                    }
                    Outer::Mainline => {
                        unit_is_shown = true;
                        end = 0;
                        Shown::Unit
                    }
                    Outer::NotRunning => Shown::Block,
                };
            } else if !is_left_out_of_text(frame) {
                shown[i] = Shown::Itself;
            }
        }
        ShownFrames {
            shown,
            unit_is_shown,
        }
    }

    /// The nearest frame around the called block at `i` in the source that is
    /// on the stack. A callable that has returned is taken for a routine of the
    /// mainline, the usual maker of a closure.
    // Cost: O(i).
    pub(super) fn outer_of(&self, i: usize, stack: &[RoutineFrame]) -> Outer {
        let frame = &stack[i];
        let below = &stack[..i];
        let callable = (frame.outer_id != 0)
            .then(|| below.iter().rposition(|f| f.callable_id == frame.outer_id))
            .flatten();
        let eval = || {
            below
                .iter()
                .rposition(|f| f.display == FrameDisplay::EvalUnit && f.def_file == frame.def_file)
        };
        if let Some(outer) = callable.or_else(eval) {
            Outer::Frame(outer)
        } else if self.is_of_running_mainline(frame, stack) {
            Outer::Mainline
        } else {
            Outer::NotRunning
        }
    }

    /// Whether the block `frame`, written in a mainline, belongs to the one at
    /// the bottom of `stack`.
    // Cost: O(1).
    fn is_of_running_mainline(&self, frame: &RoutineFrame, stack: &[RoutineFrame]) -> bool {
        if self.on_thread {
            return false;
        }
        let bottom = &stack[0];
        let unit_file = if self.bottom_is_mainline {
            bottom.def_file.or(bottom.file)
        } else {
            bottom.file
        };
        frame.def_file.is_none() || unit_file.is_none() || frame.def_file == unit_file
    }
}
