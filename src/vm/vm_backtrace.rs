//! Backtraces: capturing the call stack at a throw, and rendering it.
//!
//! A capture ([`BacktraceCapture`]) is an immutable snapshot of the routine
//! stack plus the few interpreter facts its rendering depends on. Taking one
//! is O(1) amortized ([`crate::runtime::routine_stack::RoutineStack::snapshot`]
//! shares the stack prefix earlier captures already copied), and rendering it
//! -- the text and the structured `Backtrace` -- is deferred until something
//! reads it. So a `die` inside a `try` that never asks for `.backtrace` no
//! longer pays for the whole stack (#9172); Rakudo's backtraces are lazy too.

use super::vm_backtrace_text::{Outer, described, is_eval_unit, is_unit_frame, routine_kind};
use crate::runtime::routine_stack::FrameNode;
use crate::runtime::side_frames::{SideFrame, SideFrames};
use crate::runtime::{Interpreter, RoutineFrame};
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};
use mutsu_core::routine_frame::FrameDisplay;
use std::sync::Arc;

/// The call stack at the moment of a throw, with everything its rendering
/// needs, so it can be rendered any time later.
#[derive(Debug)]
pub(crate) struct BacktraceCapture {
    /// The innermost live frame; `None` for an empty routine stack.
    top: Option<Arc<FrameNode>>,
    current_line: Option<u32>,
    current_file: Option<String>,
    /// See `Interpreter::executing_source_file`.
    executing_file: Option<String>,
    /// The stack is a thread's own: it starts at the block or routine the
    /// thread runs, with no mainline below it.
    pub(super) on_thread: bool,
    /// See `Interpreter::stack_bottom_is_mainline_unit`.
    pub(super) bottom_is_mainline: bool,
    /// The `EVAL`s and `do` blocks running at the throw, spliced into the
    /// frames (#19242, #19244).
    side: Vec<SideFrame>,
}

pub(super) fn is_anonymous_block(frame: &RoutineFrame) -> bool {
    frame.is_block && (frame.name.is_empty() || frame.name == crate::sym!("<pointy-block>"))
}

/// The setting frames between an `EVAL`'s mainline and the code that called
/// it, where rakudo 2026.11 has them. They are in `.list` only.
// Cost: O(1).
fn eval_setting_frames(frame: &RoutineFrame) -> impl Iterator<Item = Value> {
    const FILE: &str = "SETTING::src/core.c/ForeignCode.rakumod";
    let from_file = frame
        .def_file
        .is_some_and(|file| !file.as_str().starts_with("EVAL_"));
    [("EVAL", 199), ("EVALFILE", 224)]
        .into_iter()
        .take(1 + usize::from(from_file))
        .map(|(name, line)| setting_frame(name, Value::str_from(FILE), Value::int(line)))
}

impl Interpreter {
    /// Capture the current call stack for a backtrace rendered later.
    // Cost: O(1) amortized (the stack snapshot shares its prefix with earlier
    // ones), plus O(b), b = anonymous block frames on top of the stack
    // (`executing_source_file`).
    pub(crate) fn capture_backtrace(&self) -> Arc<BacktraceCapture> {
        let stack = self.routine_stack();
        let side = self.running_side_frames();
        Arc::new(BacktraceCapture {
            top: self.routine_stack_snapshot(),
            current_line: self.current_source_line(),
            current_file: self.current_source_file(),
            executing_file: self
                .executing_file_within_eval(stack, side.iter().rev().find(|f| f.is_eval)),
            on_thread: self.io.is_thread_clone(),
            bottom_is_mainline: self.io.stack_bottom_is_mainline_unit(stack),
            side,
        })
    }

    /// [`Self::executing_source_file`], except that a walk reaching the
    /// innermost running `EVAL`'s entry depth answers that `EVAL`'s unit: the
    /// code there runs in the snippet, not in the routine that called `EVAL`
    /// (a module method's frame would otherwise name the module).
    // Cost: O(b), b = frames above the innermost EVAL's entry depth.
    fn executing_file_within_eval(
        &self,
        stack: &[RoutineFrame],
        innermost: Option<&SideFrame>,
    ) -> Option<String> {
        let Some(eval) = innermost else {
            return self.executing_source_file();
        };
        for frame in stack[eval.depth.min(stack.len())..].iter().rev() {
            match frame.def_file {
                Some(file) => return Some(file.resolve()),
                None if frame.is_block => continue,
                None => return self.executing_source_file(),
            }
        }
        eval.frame.def_file.map(|f| f.resolve())
    }

    /// Build a backtrace string from the interpreter's routine stack (see
    /// [`BacktraceCapture::render_text`]).
    // Cost: O(s), s = routine-stack depth.
    pub(crate) fn build_backtrace_string(&self) -> String {
        self.capture_backtrace().render_text()
    }

    /// The line that names where a warning comes from: the innermost visible
    /// frame alone, as rakudo's default `CONTROL` handler prints it.
    // Cost: O(s), s = routine-stack depth.
    pub(crate) fn warning_location(&self) -> String {
        self.capture_backtrace()
            .render_innermost(self.io.program_path_sym)
    }

    /// Build a structured Backtrace Value from the interpreter's routine stack.
    /// Returns a `Backtrace` instance whose `frames` attribute is a list of
    /// `Backtrace::Frame` instances (each with `.subname`, `.file`, `.line`)
    /// and whose `text` attribute is the formatted backtrace string.
    pub(crate) fn build_backtrace_value(&self) -> Value {
        self.build_backtrace_value_with_leading(&[])
    }

    /// [`Self::build_backtrace_value`] with an explicit `is-runtime` stamp.
    /// Only a *compile-time* diagnosis passes `false`: rakudo's
    /// `Backtrace.is-runtime` distinguishes a backtrace captured while the
    /// program was running from one describing a compilation failure, and the
    /// live routine stack of the code that triggered the compilation is the
    /// best frame set mutsu can offer for the latter.
    pub(crate) fn build_backtrace_value_with_runtime(&self, is_runtime: bool) -> Value {
        let bt = self.build_backtrace_value_with_leading(&[]);
        stamp_backtrace_runtime(bt, is_runtime)
    }

    /// Build a `Backtrace` value from the current routine stack (see
    /// [`BacktraceCapture::render_value`]).
    // Cost: O(s), s = routine-stack depth.
    pub(crate) fn build_backtrace_value_with_leading(&self, leading: &[&str]) -> Value {
        self.capture_backtrace().render_value(leading)
    }
}

/// Overwrite a freshly built `Backtrace`'s `is-runtime` attribute.
fn stamp_backtrace_runtime(bt: Value, is_runtime: bool) -> Value {
    if let ValueView::Instance { attributes, .. } = bt.view() {
        attributes.insert("is-runtime".to_string(), Value::truth(is_runtime));
    }
    bt
}

/// A synthetic setting-routine `Backtrace::Frame` (structured-only).
pub(crate) fn setting_frame(subname: &str, file: Value, line: Value) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("subname".to_string(), Value::str(subname.to_string()));
    attrs.insert("is-setting".to_string(), Value::TRUE);
    attrs.insert("file".to_string(), file);
    attrs.insert("line".to_string(), line);
    Value::make_instance(crate::sym!("Backtrace::Frame"), attrs)
}

/// A frame's routine name as rakudo reports it: a private method (`!p`) is
/// `p` in a backtrace, its `.subname` and its rendered line.
// Cost: O(|name|).
pub(super) fn routine_display_name(frame: &RoutineFrame) -> std::borrow::Cow<'static, str> {
    if frame.name == crate::sym!("<anon>") {
        return std::borrow::Cow::Borrowed("");
    }
    let name = frame.name.resolve();
    if (frame.is_method || frame.is_submethod)
        && let Some(public) = name.strip_prefix('!')
    {
        return std::borrow::Cow::Owned(public.to_string());
    }
    std::borrow::Cow::Owned(name.to_string())
}

/// Whether the frame is a routine written without a name (`sub { }`), which
/// rakudo lists as `in sub  at FILE`.
// Cost: O(1).
pub(super) fn is_anonymous_routine(frame: &RoutineFrame) -> bool {
    frame.name.is_empty() && !frame.is_block && frame.callable_id != 0
}

/// Where rakudo 2026.11's CORE setting declares the routine behind a synthetic
/// leading frame: `Exception.throw` and the `die` sub.
// Cost: O(1).
fn setting_leading_location(name: &str) -> Option<(&'static str, i64)> {
    match name {
        "throw" => Some(("SETTING::src/core.c/Exception.rakumod", 65)),
        "die" => Some(("SETTING::src/core.c/control.rakumod", 253)),
        _ => None,
    }
}

/// The `file` attribute of the frame most recently pushed onto `frames`.
fn frame_file_value(frames: &[Value]) -> Value {
    if let Some(last) = frames.last()
        && let ValueView::Instance { attributes, .. } = last.view()
        && let Some(f) = attributes.as_map().get(crate::sym!("file"))
    {
        return f.clone();
    }
    Value::str(String::new())
}

impl BacktraceCapture {
    /// The innermost visible frame as a backtrace line. A block that is called
    /// (`.map({ ... })`) and a `do` block are frames of their own (`in block  at
    /// ...`); one that runs in place (`for`, `if`) is not, nor is the expression
    /// of a `WhateverCode`. `program` is the file of the main unit.
    // Cost: O(s), s = the captured stack's depth.
    fn render_innermost(&self, program: Option<Symbol>) -> String {
        let stack = SideFrames::splice(FrameNode::frames(self.top.as_ref()), &self.side);
        let mut line = self.current_line;
        let mut file = self.executing_file.clone();
        for frame in stack.iter().rev() {
            // The frame of a pulled `gather` names its unit, not a file.
            let def_file = match frame.def_file {
                Some(unit) if unit == crate::runtime::main_unit() => program,
                def_file => def_file,
            };
            let own_file = def_file.map(|s| s.resolve()).or(file);
            let is_thunk = frame.display == FrameDisplay::Thunk;
            let runs_in_place = frame.is_inlined_block && frame.display != FrameDisplay::Block;
            if !frame.is_hidden_from_backtrace && !is_thunk && !runs_in_place {
                return format!(
                    "  in {}{}",
                    if is_anonymous_block(frame) {
                        "block ".to_string()
                    } else {
                        described(frame)
                    },
                    Self::format_location(own_file.as_deref(), line)
                );
            }
            // An inlined block's lines are those of the frame it runs in.
            if frame.is_hidden_from_backtrace || is_thunk {
                line = frame.line;
            }
            file = frame.file.map(|s| s.resolve());
        }
        let file = stack
            .first()
            .and_then(|frame| frame.file.map(|s| s.resolve()))
            .or_else(|| self.current_file.clone());
        format!(
            "  in block <unit>{}",
            Self::format_location(file.as_deref(), line)
        )
    }

    /// Build a backtrace string from the interpreter's routine stack.
    /// Each frame is formatted as `  in sub <name> at <file> line <N>`.
    ///
    /// Each pushed frame stores the call-site (the line/file in the *caller*
    /// where this function was invoked).  To display "where each frame was
    /// executing when it called the next", we shift by one:
    ///   - innermost frame (i=0): use current ?LINE/?FILE (the die/error line)
    ///   - frame i>0: use the *next inner* frame's stored call-site
    ///     (i.e. `frame[i]`'s displayed line = the line where `frame[i]` called
    ///     frame[i-1])
    ///   - `<unit>` (outermost): use the outermost routine frame's stored
    ///     call-site (where `<unit>` called the first function)
    pub(crate) fn render_text(&self) -> String {
        let stack_frames = SideFrames::splice(FrameNode::frames(self.top.as_ref()), &self.side);
        let stack: &[RoutineFrame] = &stack_frames;
        let current_line = self.current_line;
        let current_file = self.current_file.clone();
        // The innermost frame's OWN file — see the matching comment on
        // `build_backtrace_value_with_leading` (#8743): `current_file`'s
        // dynamically-scoped `?FILE` had already reverted to the importer's
        // path by the time a `use`d module's own def_file-less frame ran.
        let executing_file = self.executing_file.clone();
        // Build reversed list: stack[last] is innermost, stack[0] is outermost
        let reversed: Vec<_> = stack.iter().rev().collect();
        let mut shown = self.shown_frames(stack);
        let mut lines = Vec::new();
        for (i, frame) in reversed.iter().enumerate() {
            let (line, file) = if i == 0 {
                // Innermost frame: use current ?LINE, and the frame's own
                // lexical file for ?FILE.
                (current_line, executing_file.clone())
            } else {
                // Outer frame: the line where this frame called the next inner frame.
                // That info is stored in the next-inner frame's call-site.
                let inner_frame = reversed[i - 1];
                (inner_frame.line, inner_frame.file.map(|s| s.resolve()))
            };
            // A routine defined in another file (a `use`d module) displays at
            // its defining file; the call-site line is within that file.
            let file = frame.def_file.map(|s| s.resolve()).or(file);
            lines.extend(shown.line(stack.len() - 1 - i, stack, file.as_deref(), line));
        }
        // Add the <unit> frame at the bottom
        if stack.is_empty() {
            let location = Self::format_location(current_file.as_deref(), current_line);
            lines.push(format!("  in block <unit>{}", location));
        } else if !self.bottom_is_mainline && !shown.unit_is_shown {
            // The outermost routine frame's stored call-site is where
            // <unit> called it.
            let outermost = &stack[0];
            let location = Self::format_location(
                outermost.file.map(|s| s.as_str()),
                shown.line_to_show(outermost.line),
            );
            lines.push(format!("  in block <unit>{}", location));
        }
        lines.join("\n")
    }

    /// Build a `Backtrace` value from the current routine stack, optionally
    /// prepending synthetic leading routine frames (e.g. `throw` and `die`).
    ///
    /// An explicit `ExceptionObject.throw` is dispatched natively, so the
    /// `throw` invocation never appears as its own callframe on the routine
    /// stack. Raku, by contrast, includes the `Exception.throw` setting frame at
    /// the top of `.backtrace().list` (it is hidden from the rendered gist as a
    /// setting frame, but still counts toward `.list.elems`). Passing the method
    /// names here reproduces those extra structured-only frames.
    pub(crate) fn render_value(&self, leading: &[&str]) -> Value {
        let mut bt_attrs = std::collections::HashMap::new();
        for (key, value) in self.render_attrs(leading) {
            bt_attrs.insert(key.to_string(), value);
        }
        Value::make_instance(crate::sym!("Backtrace"), bt_attrs)
    }

    /// The attributes of the `Backtrace` [`Self::render_value`] builds.
    // Cost: O(s), s = the captured stack's depth.
    pub(super) fn render_attrs(&self, leading: &[&str]) -> Vec<(&'static str, Value)> {
        self.render_attrs_skipping(leading, 0)
    }

    // Cost: O(s), s = the captured stack's depth; `skip` drops innermost frames.
    pub(super) fn render_attrs_skipping(
        &self,
        leading: &[&str],
        skip: usize,
    ) -> Vec<(&'static str, Value)> {
        use std::collections::HashMap;

        let stack_frames = SideFrames::splice(FrameNode::frames(self.top.as_ref()), &self.side);
        let stack: &[RoutineFrame] = &stack_frames;
        let current_line = self.current_line;
        let current_file = self.current_file.clone();
        // The innermost frame's OWN file — not `current_file`'s dynamically-
        // scoped `?FILE`, which had already reverted to the importer's path by
        // the time a `use`d module's own bare block (an inlined `{ ... }`/
        // `try { ... }`, `def_file: None`) ran (#8743). `executing_source_file`
        // resolves it the same way `def_file.or(file)` below does for every
        // OTHER frame in the walk, just starting from the frame this loop has
        // not reached yet.
        let executing_file = self.executing_file.clone();
        let reversed: Vec<_> = stack.iter().rev().collect();

        let mut shown = self.shown_frames(stack);
        let mut frames = Vec::new();
        let mut text_lines = Vec::new();
        // Where each frame of the stack is in `frames`.
        let mut places = vec![0; stack.len()];

        // Synthetic leading frame (setting `throw`/`rethrow`): structured-only,
        // omitted from the rendered text just like Raku hides setting frames.
        for name in leading {
            let mut frame_attrs = HashMap::new();
            frame_attrs.insert("subname".to_string(), Value::str((*name).to_string()));
            frame_attrs.insert("is-setting".to_string(), Value::TRUE);
            // `throw` and `rethrow` are `Exception` methods; `die` is a sub.
            frame_attrs.insert(
                "is-method".to_string(),
                Value::truth(matches!(*name, "throw" | "rethrow")),
            );
            // rakudo's `throw` and `die` are CORE-setting routines: their
            // frames sit at the setting's own source position, which is what
            // a consumer that skips `SETTING::` frames keys on (#19244).
            if let Some((file, line)) = setting_leading_location(name) {
                frame_attrs.insert("file".to_string(), Value::str(file.to_string()));
                frame_attrs.insert("line".to_string(), Value::int(line));
            } else {
                frame_attrs.insert(
                    "file".to_string(),
                    current_file
                        .clone()
                        .map(|f| Value::str(crate::module_display_files::display_owned(f)))
                        .unwrap_or(Value::str(String::new())),
                );
                frame_attrs.insert(
                    "line".to_string(),
                    current_line
                        .map(|l| Value::int(l as i64))
                        .unwrap_or(Value::int(0)),
                );
            }
            frames.push(Value::make_instance(
                crate::sym!("Backtrace::Frame"),
                frame_attrs,
            ));
        }

        for (i, frame) in reversed.iter().enumerate().skip(skip) {
            let (line, file) = if i == 0 {
                (current_line, executing_file.clone())
            } else {
                let inner_frame = reversed[i - 1];
                (inner_frame.line, inner_frame.file.map(|s| s.resolve()))
            };
            // Module routines display at their defining file (see
            // `build_backtrace_string`).
            let file = frame.def_file.map(|s| s.resolve()).or(file);
            // An anonymous block callframe (including `<pointy-block>`) is an
            // anonymous block in Raku: its `.subname` is the empty string (so
            // `.is-routine` is False and `.code.name` is empty), distinct from
            // the synthetic `<unit>` bottom frame.
            let is_anon_block = is_anonymous_block(frame);
            let subname = if is_anon_block {
                String::new()
            } else if is_unit_frame(frame) {
                "<unit>".to_string()
            } else {
                routine_display_name(frame).to_string()
            };

            // The rendered text (`.Str`/gist) is a concise view, like Raku's
            // `.nice`; every frame is in the structured `frames` below (so
            // `.list`/`.elems` count it).
            text_lines.extend(shown.line(stack.len() - 1 - i, stack, file.as_deref(), line));

            let mut frame_attrs = HashMap::new();
            frame_attrs.insert("subname".to_string(), Value::str(subname));
            // The routine's declaring package, so `.code.package` answers it.
            frame_attrs.insert("package".to_string(), Value::str(frame.package.resolve()));
            frame_attrs.insert("is-method".to_string(), Value::truth(frame.is_method));
            frame_attrs.insert("is-submethod".to_string(), Value::truth(frame.is_submethod));
            // An anonymous block's frame: its `.code` is a `Block`, not a
            // `Routine` (#21860).
            frame_attrs.insert("is-block".to_string(), Value::truth(is_anon_block));
            // A `method` or `regex` that ran as a plain code value: the flags
            // above do not tell it from a `sub`.
            if !is_anon_block && !is_unit_frame(frame) {
                let kind = routine_kind(frame);
                if kind != "sub" && !frame.is_method && !frame.is_submethod {
                    frame_attrs.insert("shown-kind".to_string(), Value::str_from(kind));
                }
            }
            frame_attrs.insert(
                "is-hidden".to_string(),
                Value::truth(frame.is_hidden_from_backtrace),
            );
            places[stack.len() - 1 - i] = frames.len();
            frame_attrs.insert(
                "file".to_string(),
                file.map(|f| Value::str(crate::module_display_files::display_owned(f)))
                    .unwrap_or(Value::str(String::new())),
            );
            frame_attrs.insert(
                "line".to_string(),
                line.map(|l| Value::int(l as i64)).unwrap_or(Value::int(0)),
            );
            frames.push(Value::make_instance(
                crate::sym!("Backtrace::Frame"),
                frame_attrs,
            ));
            if is_eval_unit(frame) {
                frames.extend(eval_setting_frames(frame));
            }
            // Rakudo runs BUILD/TWEAK from `POPULATE`, itself called from the
            // setting's `Mu.new`; both sit under the submethod's frame in
            // `.list` (hidden from the rendered text). Code that locates its
            // caller by skipping to the first setting frame (Proc::Easier)
            // depends on them.
            // TODO: a user `bless` call has `Mu.bless` here, not `Mu.new`.
            if frame.is_method && crate::sym_in!(frame.name, "BUILD" | "TWEAK") {
                let own_file = frame_file_value(&frames);
                frames.push(setting_frame("POPULATE", own_file, Value::int(0)));
                frames.push(setting_frame(
                    "new",
                    Value::str("SETTING::src/core.c/Mu.rakumod".to_string()),
                    Value::int(158),
                ));
            }
        }

        // How far below a called block the code around it is, for `.nice` and
        // `.outer-caller-idx`. Every frame is listed, and the mainline is last.
        let mainline = if self.bottom_is_mainline {
            frames.len().saturating_sub(1)
        } else {
            frames.len()
        };
        for (i, frame) in stack.iter().enumerate() {
            if i + skip >= stack.len() || !frame.is_block || frame.callable_id == 0 {
                continue;
            }
            let distance = match self.outer_of(i, stack) {
                Outer::Frame(outer) => places[outer] - places[i],
                Outer::Mainline => mainline - places[i],
                Outer::NotRunning => 0,
            };
            if let ValueView::Instance { attributes, .. } = frames[places[i]].view() {
                attributes.insert("outer".to_string(), Value::int(distance as i64));
            }
        }

        // Add <unit> frame at bottom if needed.
        if stack.is_empty() && skip > 0 {
            // The skipped innermost frame was this synthetic `<unit>`.
        } else if stack.is_empty() {
            let location = Self::format_location(current_file.as_deref(), current_line);
            text_lines.push(format!("  in block <unit>{}", location));

            let mut frame_attrs = HashMap::new();
            frame_attrs.insert("subname".to_string(), Value::str("<unit>".to_string()));
            frame_attrs.insert(
                "file".to_string(),
                current_file
                    .map(|f| Value::str(crate::module_display_files::display_owned(f)))
                    .unwrap_or(Value::str(String::new())),
            );
            frame_attrs.insert(
                "line".to_string(),
                current_line
                    .map(|l| Value::int(l as i64))
                    .unwrap_or(Value::int(0)),
            );
            frames.push(Value::make_instance(
                crate::sym!("Backtrace::Frame"),
                frame_attrs,
            ));
        } else if !self.bottom_is_mainline {
            let outermost = &stack[0];
            // If every live frame is an anonymous block (not rendered above),
            // the synthetic unit line is the only visible location and must
            // retain the actual throw site rather than the block-entry line.
            let only_anonymous_blocks = stack.iter().all(is_anonymous_block);
            let location = if only_anonymous_blocks {
                Self::format_location(current_file.as_deref(), current_line)
            } else {
                Self::format_location(
                    outermost.file.map(|s| s.as_str()),
                    shown.line_to_show(outermost.line),
                )
            };
            if !shown.unit_is_shown {
                text_lines.push(format!("  in block <unit>{}", location));
            }

            let mut frame_attrs = HashMap::new();
            frame_attrs.insert("subname".to_string(), Value::str("<unit>".to_string()));
            frame_attrs.insert(
                "file".to_string(),
                outermost
                    .file
                    .map(|s| Value::str(crate::module_display_files::display_owned(s.resolve())))
                    .unwrap_or(Value::str(String::new())),
            );
            frame_attrs.insert(
                "line".to_string(),
                outermost
                    .line
                    .map(|l| Value::int(l as i64))
                    .unwrap_or(Value::int(0)),
            );
            frames.push(Value::make_instance(
                crate::sym!("Backtrace::Frame"),
                frame_attrs,
            ));
        }

        let text = text_lines.join("\n");
        // Built from the live call stack, so this is a RUNTIME backtrace --
        // what rakudo's `Backtrace.is-runtime` reports True for. A compile-time
        // diagnosis never reaches either of these builders, so its backtrace
        // (synthesized from the error's file/line metadata) answers False.
        vec![
            ("frames", Value::array(frames)),
            ("text", Value::str(text)),
            ("is-runtime", Value::TRUE),
        ]
    }

    /// Format a `" at <file> line <N>"` suffix for backtrace entries.
    pub(super) fn format_location(file: Option<&str>, line: Option<u32>) -> String {
        match (file, line) {
            (Some(f), Some(l)) => {
                format!(" at {} line {}", crate::module_display_files::display(f), l)
            }
            (Some(f), None) => format!(" at {}", crate::module_display_files::display(f)),
            (None, Some(l)) => format!(" at line {}", l),
            (None, None) => String::new(),
        }
    }
}

impl crate::runtime::io_state::IoState {
    /// Does the bottom of `stack` already account for the mainline `<unit>`,
    /// so that no synthetic `<unit>` frame should be appended beneath it?
    ///
    /// Two independent reasons it can:
    ///
    /// 1. The outermost frame *is* the mainline boundary — the synthetic
    ///    `<unit>` frame, or an empty-named non-block frame. (A genuine
    ///    bare-block callframe is empty-named but `is_block`, and the
    ///    mainline `<unit>` really does sit below it.)
    /// 2. This interpreter is a **thread clone**. `spawn_clone` starts
    ///    the worker with an empty `routine_stack`, so the bottom frame is
    ///    the thread's entry block and there is no mainline `<unit>` under
    ///    it at all. Appending one there duplicated the entry block's own
    ///    line: `Promise.start({ die ... }).cause` rendered
    ///    `in block <unit> at f line 1` twice, once for the `<pointy-block>`
    ///    frame and once for the phantom unit frame synthesized beneath it.
    fn stack_bottom_is_mainline_unit(&self, stack: &[crate::runtime::RoutineFrame]) -> bool {
        if self.is_thread_clone() {
            return true;
        }
        stack.first().is_some_and(|f| {
            f.name == crate::sym!("<unit>")
                || (f.name.is_empty() && !f.is_block && f.callable_id == 0)
        })
    }
}
