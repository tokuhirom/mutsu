//! Attaching a lazily rendered backtrace to an error: the capture is taken at
//! the throw ([`Interpreter::capture_backtrace`]) and rendered, as text and as
//! a `Backtrace` object, only when read (#9172).

use super::vm_backtrace::BacktraceCapture;
use crate::runtime::Interpreter;
use crate::value::RuntimeError;
use crate::value::{Value, ValueView};
use std::sync::Arc;

/// A capture's text, rendered when an error's backtrace string is first read.
#[derive(Debug)]
struct LazyBacktraceString {
    capture: Arc<BacktraceCapture>,
    /// For an error raised by using an unhandled Failure: the backtrace of the
    /// `fail`, rendered in rakudo's dual form above this one.
    failure_origin: Option<String>,
}

impl crate::value::LazyBacktraceText for LazyBacktraceString {
    // Cost: O(s), s = the captured stack's depth.
    fn render(&self) -> String {
        let text = self.capture.render_text();
        match &self.failure_origin {
            Some(orig) => format!("{orig}\n\nActually thrown at:\n{text}"),
            None => text,
        }
    }
}

/// A capture's `Backtrace` attributes, materialized when the exception's
/// `Backtrace` object is first read.
#[derive(Debug)]
struct LazyBacktraceAttrs {
    capture: Arc<BacktraceCapture>,
    leading: Vec<&'static str>,
}

impl crate::value::lazy_attrs::LazyAttrSource for LazyBacktraceAttrs {
    // Cost: O(s), s = the captured stack's depth.
    fn materialize(&self) -> Vec<(&'static str, Value)> {
        self.capture.render_attrs(&self.leading)
    }
}

impl Interpreter {
    /// Attach the current call-stack backtrace (the string form on the error,
    /// and a structured `Backtrace` plus line/file attributes on the exception
    /// instance, if any) to a runtime error that does not carry one yet, with
    /// `leading` native setting routines (`throw`, `die`) that raised it but
    /// have no VM callframes. Both backtraces are captured now and rendered only
    /// when read.
    // Cost: O(1) amortized (see `capture_backtrace`); rendering is deferred.
    pub(crate) fn attach_lazy_backtrace_to_error(
        &self,
        err: &mut crate::value::RuntimeError,
        leading: &[&'static str],
    ) {
        let wants_text = !err.has_backtrace();
        let wants_value = err.exception.as_ref().is_some_and(|exc| {
            matches!(exc.view(), ValueView::Instance { attributes, .. }
                if !attributes.as_map().contains_key(crate::sym!("backtrace")))
        });
        if !wants_text && !wants_value {
            return;
        }
        let capture = self.capture_backtrace();
        if wants_text {
            let failure_origin = err.failure_original_backtrace().map(str::to_string);
            err.set_backtrace_lazy(Arc::new(LazyBacktraceString {
                capture: Arc::clone(&capture),
                failure_origin,
            }));
        }
        if wants_value
            && let Some(ref exc_box) = err.exception
            && let ValueView::Instance { attributes, .. } = exc_box.view()
        {
            let backtrace = Value::make_instance_lazy(
                crate::sym!("Backtrace"),
                std::collections::HashMap::new(),
                Arc::new(LazyBacktraceAttrs {
                    capture,
                    leading: leading.to_vec(),
                }),
            );
            attributes.insert("backtrace".to_string(), backtrace);
            if let Some(line) = self.current_source_line() {
                attributes.insert_if_absent("line".to_string(), Value::int(line as i64));
            }
            if let Some(file) = self.current_source_file() {
                attributes.insert_if_absent("file".to_string(), Value::str_from(&file));
            }
        }
    }

    /// Record on the Failures the op of `code` at `ip` made that they were made
    /// there, as Rakudo's `Failure.new` does: an error that one raises later
    /// names this place, not only the one that used the value.
    // Cost: O(1) when the op made none; else as `stamp_new_failures`.
    #[inline(always)]
    pub(super) fn stamp_failures_of_op(&mut self, code: &crate::opcode::CompiledCode, ip: usize) {
        if crate::value::failure_class::any_new_failure() {
            self.sync_source_line(code, ip);
            self.stamp_new_failures();
        }
    }

    /// [`Self::stamp_failures_of_op`] after the op of `code` at `ip` ended with
    /// `done`; the error of a division of native integers by zero, which made a
    /// Failure (see `CompiledCode::native_divisions`).
    // Cost: O(1) when the op made no Failure; else O(log d) and as
    // `stamp_new_failures`, d = divisions of native integers in the chunk.
    #[inline(always)]
    pub(super) fn settle_failures_of_op(
        &mut self,
        code: &crate::opcode::CompiledCode,
        ip: usize,
        done: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        if crate::value::failure_class::any_new_failure() {
            if code.native_divisions.binary_search(&(ip as u32)).is_ok() {
                crate::value::failure_class::take_new_failures();
                return Err(native_division_by_zero(&code.ops[ip]));
            }
            if done.is_ok() {
                self.stamp_failures_of_op(code, ip);
            }
        }
        done
    }

    /// Record on the Failures core routines made since the last call that they
    /// were made at the current line of the running frame.
    // Cost: O(n) amortized, n = new Failures (see `capture_backtrace`);
    // rendering is deferred.
    #[cold]
    #[inline(never)]
    pub(crate) fn stamp_new_failures(&mut self) {
        let origin = Value::make_instance_lazy(
            crate::sym!("Backtrace"),
            std::collections::HashMap::new(),
            Arc::new(LazyBacktraceAttrs {
                capture: self.capture_backtrace(),
                leading: Vec::new(),
            }),
        );
        for failure in crate::value::failure_class::take_new_failures() {
            if let ValueView::Instance { attributes, .. } = failure.view() {
                attributes.insert_if_absent(
                    Self::FAILURE_ORIGIN_BACKTRACE_ATTR.to_string(),
                    origin.clone(),
                );
            }
        }
    }

    /// Note the live frames for the `proceed`, `succeed` or `done` about to be
    /// raised, if a CONTROL handler may be given it (#24279).
    // Cost: O(1) with no CONTROL handler, else as `capture_backtrace`.
    pub(crate) fn note_control_raise(&mut self) {
        if !self.control.control_handlers.is_empty() {
            self.control.raised_at = Some(self.capture_backtrace());
            self.control.raised_before = None;
        }
    }

    /// Note the op at `ip` as the one raising a `proceed`, `succeed` or `done`,
    /// for a CONTROL handler that resumes it.
    // Cost: O(1).
    pub(super) fn note_control_raise_site(
        &mut self,
        code: &crate::opcode::CompiledCode,
        ip: usize,
    ) {
        if !self.control.control_handlers.is_empty() {
            self.control.raised_before =
                Some((crate::vm::vm_run_loop::resume_code_fp(code), ip + 1));
        }
    }

    /// The op of `code` where a resumed `proceed`, `succeed` or `done` that one
    /// of its own ops raised goes on.
    // Cost: O(1).
    pub(super) fn take_control_raise_site(
        &mut self,
        code: &crate::opcode::CompiledCode,
    ) -> Option<usize> {
        self.control
            .raised_before
            .take()
            .filter(|(raised_by, _)| *raised_by == crate::vm::vm_run_loop::resume_code_fp(code))
            .map(|(_, next)| next)
    }

    /// Attach a backtrace of the frames `capture` gives, with the `leading`
    /// native setting routines, to the exception instance `exc` when it has none.
    // Cost: O(1), plus `capture`.
    pub(super) fn attach_capture_to_exception(
        exc: &Value,
        leading: &[&'static str],
        capture: impl FnOnce() -> Arc<BacktraceCapture>,
    ) {
        if let ValueView::Instance { attributes, .. } = exc.view()
            && !attributes.as_map().contains_key(crate::sym!("backtrace"))
        {
            let backtrace = Value::make_instance_lazy(
                crate::sym!("Backtrace"),
                std::collections::HashMap::new(),
                Arc::new(LazyBacktraceAttrs {
                    capture: capture(),
                    leading: leading.to_vec(),
                }),
            );
            attributes.insert("backtrace".to_string(), backtrace);
        }
    }

    /// Give the exception instance `exc` a `Backtrace` with no frames.
    // Cost: O(1).
    pub(super) fn attach_empty_backtrace(exc: &Value) {
        if let ValueView::Instance { attributes, .. } = exc.view() {
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("frames".to_string(), Value::array(Vec::new()));
            attrs.insert("text".to_string(), Value::str(String::new()));
            attrs.insert("is-runtime".to_string(), Value::TRUE);
            let backtrace = Value::make_instance(crate::sym!("Backtrace"), attrs);
            attributes.insert("backtrace".to_string(), backtrace);
        }
    }

    /// Whether `exc` has the backtrace of [`Self::attach_empty_backtrace`]:
    /// a construct (`next`, `return`) raised it.
    // Cost: O(1).
    pub(crate) fn has_empty_backtrace(exc: &Value) -> bool {
        let ValueView::Instance { attributes, .. } = exc.view() else {
            return false;
        };
        let backtrace = attributes.as_map().get(crate::sym!("backtrace")).cloned();
        backtrace.is_some_and(|backtrace| match backtrace.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get(crate::sym!("text"))
                .is_some_and(|text| matches!(text.view(), ValueView::Str(text) if text.is_empty())),
            _ => false,
        })
    }

    /// The `Backtrace` rakudo's `Failure.new` records: the stack without the
    /// frame that called it (a top-level `Failure.new` has none), #18987.
    // Cost: O(s), s = routine-stack depth.
    pub(crate) fn build_backtrace_value_of_caller(&self) -> Value {
        let attrs = self.capture_backtrace().render_attrs_skipping(&[], 1);
        let attrs = attrs
            .into_iter()
            .map(|(k, v)| (k.to_string(), v))
            .collect::<std::collections::HashMap<_, _>>();
        Value::make_instance(crate::sym!("Backtrace"), attrs)
    }
}

/// What MoarVM's own integer division raises for the zero divisor of `op`.
// Cost: O(1).
#[cold]
fn native_division_by_zero(op: &crate::opcode::OpCode) -> RuntimeError {
    RuntimeError::new(if matches!(op, crate::opcode::OpCode::IntDiv) {
        "Division by zero"
    } else {
        "Modulation by zero"
    })
}
