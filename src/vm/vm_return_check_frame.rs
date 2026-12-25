//! The routine's own frame in the backtrace of its failed return-type check.
//!
//! The call paths check a routine's value once its frame is popped and the
//! caller's state is back. Rakudo checks it inside the routine, at the line of
//! the body's last statement, so the backtrace starts with that frame.

use super::*;
use crate::opcode::{CompiledCode, CompiledFunction};

/// The routine a value is returned from, as its popped frame showed it.
pub(crate) struct ReturningRoutine {
    pub(crate) package: Symbol,
    pub(crate) name: Symbol,
    pub(crate) def_file: Option<Symbol>,
    pub(crate) is_hidden_from_backtrace: bool,
    /// The line of the body's last statement, when the body records one.
    pub(crate) line: Option<i64>,
}

impl ReturningRoutine {
    // Cost: O(t), t = trailing instructions without a line.
    pub(crate) fn of_function(cf: &CompiledFunction, name: Symbol) -> Self {
        Self {
            package: cf.package_sym(),
            name,
            def_file: cf.source_file_sym(),
            is_hidden_from_backtrace: cf.is_hidden_from_backtrace,
            line: last_line(&cf.code),
        }
    }

    // Cost: O(t), t = trailing instructions without a line.
    pub(crate) fn of_closure(data: &crate::value::SubData, cc: &CompiledCode) -> Self {
        Self {
            package: data.package,
            name: frame_name(data.name),
            def_file: data.source_file_sym(),
            is_hidden_from_backtrace: false,
            line: last_line(cc),
        }
    }
}

/// The name a routine declared as `name` has on the routine stack: an
/// anonymous one is told from a unit's nameless frame by its sentinel.
// Cost: O(1).
pub(crate) fn frame_name(name: Symbol) -> Symbol {
    if name.is_empty() {
        crate::symbol::wk::anon_routine()
    } else {
        name
    }
}

/// The line of the last statement of `cc`.
// Cost: O(t), t = trailing instructions without a line.
pub(crate) fn last_line(cc: &CompiledCode) -> Option<i64> {
    (0..cc.ops.len()).rev().find_map(|ip| cc.line_at(ip))
}

/// Whether `err` is a failed return-type check that no backtrace is attached
/// to: the one the finishing routine itself just raised.
// Cost: O(1).
pub(crate) fn is_own_failed_check(err: &RuntimeError) -> bool {
    !err.has_backtrace()
        && matches!(
            err.exception.as_deref().map(Value::view),
            Some(ValueView::Instance { class_name, .. })
                if class_name == crate::sym!("X::TypeCheck::Return")
        )
}

impl Interpreter {
    /// `result`, the outcome of a routine's return check, with the backtrace of
    /// a failed one taken as if the routine's frame were still on the stack.
    // Cost: O(1) for an `Ok`; else O(t) amortized, t as `last_line`.
    #[inline]
    pub(crate) fn with_returning_frame<T>(
        &mut self,
        result: Result<T, RuntimeError>,
        routine: impl FnOnce() -> ReturningRoutine,
    ) -> Result<T, RuntimeError> {
        match result {
            Err(err) if is_own_failed_check(&err) => {
                Err(self.attach_returning_frame(err, routine()))
            }
            other => other,
        }
    }

    // Cost: O(1) amortized.
    #[cold]
    fn attach_returning_frame(
        &mut self,
        mut err: RuntimeError,
        routine: ReturningRoutine,
    ) -> RuntimeError {
        self.push_routine_with_visibility(
            routine.package,
            routine.name,
            self.current_source_line(),
            self.executing_source_file_sym(),
            routine.def_file,
            routine.is_hidden_from_backtrace,
            0,
            false,
        );
        let saved_line = self.cur_source_line;
        if let Some(line) = routine.line {
            self.cur_source_line = line;
        }
        self.attach_backtrace_to_error(&mut err);
        self.cur_source_line = saved_line;
        self.pop_routine();
        err
    }
}
