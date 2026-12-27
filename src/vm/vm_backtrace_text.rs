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
    eval_line: EvalLine,
}

/// The word a backtrace puts before the name of a routine's frame.
// Cost: O(1).
pub(super) fn routine_kind(frame: &RoutineFrame) -> &'static str {
    match frame.display {
        FrameDisplay::Method => "method",
        FrameDisplay::Submethod => "submethod",
        FrameDisplay::Regex => "regex",
        FrameDisplay::ByFlags
        | FrameDisplay::EvalUnit
        | FrameDisplay::Block
        | FrameDisplay::Thunk => {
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

/// Whether `frame` renders as `block <unit>`. An anonymous routine renders as
/// itself (`in sub  at ...`).
// Cost: O(1).
pub(super) fn is_unit_frame(frame: &RoutineFrame) -> bool {
    frame.name == crate::sym!("<unit>")
        || frame.name == crate::sym!("<pointy-block>")
        || (frame.name.is_empty() && !is_anonymous_routine(frame))
}

/// Whether `frame` is the mainline of an `EVAL`'d string or file.
// Cost: O(1).
pub(super) fn is_eval_unit(frame: &RoutineFrame) -> bool {
    frame.display == FrameDisplay::EvalUnit
}

/// The kind and name of a frame that is no anonymous block, as a backtrace
/// line has them: `sub f`, `method m`, `block <unit>`.
// Cost: O(|name|).
pub(super) fn described(frame: &RoutineFrame) -> String {
    if is_unit_frame(frame) {
        return "block <unit>".to_string();
    }
    format!("{} {}", routine_kind(frame), routine_display_name(frame))
}

/// The line an `EVAL`'s mainline hands on to the frame that called `EVAL`:
/// that mainline is no routine, so rakudo's `Backtrace.nice` shows its caller
/// in its place, at the line the mainline was on. The line of a bare block goes
/// on to the code around it the same way.
#[derive(Default)]
struct EvalLine {
    line: Option<Option<u32>>,
    /// The line is an `EVAL`'s mainline's, not only a bare block's.
    of_eval: bool,
}

impl EvalLine {
    /// Whether the mainline of an `EVAL`, at `line`, is shown by the next frame
    /// instead.
    // Cost: O(1).
    fn takes(&mut self, line: Option<u32>) -> bool {
        if self.of_eval {
            return false;
        }
        self.of_eval = true;
        self.line.get_or_insert(line);
        true
    }

    /// Hand on the line a bare block was at.
    // Cost: O(1).
    fn takes_of_block(&mut self, line: Option<u32>) {
        self.line.get_or_insert(line);
    }

    /// The line to show a frame at that itself is at `line`.
    // Cost: O(1).
    fn shown(&mut self, line: Option<u32>) -> Option<u32> {
        self.of_eval = false;
        self.line.take().unwrap_or(line)
    }
}

/// Whether the text of a backtrace leaves the frame out: an anonymous block is
/// covered by the line of the code around it. (For an `EVAL`'s mainline see
/// [`EvalLine`].)
// Cost: O(1).
fn is_left_out_of_text(frame: &RoutineFrame) -> bool {
    is_anonymous_block(frame) || frame.is_hidden_from_backtrace
}

impl ShownFrames {
    /// The line for frame `i` of `stack`, whose code was at `line` of `file`.
    /// To be asked for each frame in turn, innermost first.
    // Cost: O(|name| + |file|).
    pub(super) fn line(
        &mut self,
        i: usize,
        stack: &[RoutineFrame],
        file: Option<&str>,
        line: Option<u32>,
    ) -> Option<String> {
        let shown = self.shown[i];
        // A bare block runs in place: what it was at is where the code around
        // it was.
        if shown == Shown::Nothing && stack[i].is_inlined_block {
            self.eval_line.takes_of_block(line);
        }
        if shown == Shown::Nothing
            || shown == Shown::Itself && is_eval_unit(&stack[i]) && self.eval_line.takes(line)
        {
            return None;
        }
        let what = match shown {
            Shown::Unit => "block <unit>".to_string(),
            Shown::Block | Shown::Nothing => "block ".to_string(),
            Shown::Itself => described(&stack[i]),
            Shown::As(routine) => described(&stack[routine]),
        };
        let location = BacktraceCapture::format_location(file, self.line_to_show(line));
        Some(format!("  in {what}{location}"))
    }

    /// The line to show the next frame at that itself is at `line`.
    // Cost: O(1).
    pub(super) fn line_to_show(&mut self, line: Option<u32>) -> Option<u32> {
        self.eval_line.shown(line)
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
        // Whether the code that called an `EVAL` is next (see `EvalLine`).
        let mut called_eval = false;
        let mut end = stack.len();
        while end > 0 {
            let i = end - 1;
            let frame = &stack[i];
            end = i;
            let after_eval = called_eval;
            if self.is_thread_block(i, frame) {
                shown[i] = Shown::Block;
            } else if after_eval && frame.is_block && frame.callable_id != 0 {
                // It stands for the `EVAL`'s mainline, not for the code around
                // itself, so the routine that called it is listed too.
                shown[i] = Shown::Block;
            } else if frame.is_block && frame.callable_id != 0 {
                shown[i] = match self.outer_of(i, stack) {
                    Outer::Frame(outer) => {
                        end = outer;
                        if is_eval_unit(&stack[outer]) {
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
                called_eval = is_eval_unit(frame) && !after_eval;
                continue;
            }
            called_eval &= shown[i] == Shown::Nothing;
        }
        ShownFrames {
            shown,
            unit_is_shown,
            eval_line: EvalLine::default(),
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
