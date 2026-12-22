//! The error a `BEGIN`/`CHECK` region reports for an exception that escapes it
//! (#9927), worded and typed as rakudo's `X::Comp::BeginTime`.

use super::*;
use crate::runtime::undeclared_routines::{undeclared_callee, undeclared_routine_error};
use crate::value::RuntimeErrorCode;
use crate::value::ValueMap;

impl Interpreter {
    /// The error for `inner`, which left the BEGIN-time region `phaser`
    /// (`BEGIN` or `CHECK`).
    ///
    /// A routine the region itself calls before its declaration is reported as
    /// the undeclared routine it is at that point of the compile (found by
    /// `undeclared_routines::check_begin_time_order`); one that a routine it
    /// calls needs is wrapped like any other exception.
    // Cost: O(m), m = length of the exception's message, plus a user `message`.
    pub(super) fn begin_time_error(&mut self, inner: RuntimeError, phaser: &str) -> RuntimeError {
        let line = i64::from(self.current_source_line().unwrap_or(0));
        if let Some(early) = &self.control.early_routine_use {
            let callee = undeclared_callee(&inner);
            let early_error = early.error();
            if callee.as_deref() == Some(early.name.as_str())
                || early.as_value && inner.message == early_error.message
            {
                return early_error;
            }
        }
        let inner = match undeclared_callee(&inner) {
            Some(name) => {
                let suggestions = self.types.suggest_routine_names(&name);
                undeclared_routine_error(&name, line, suggestions)
            }
            None => inner,
        };
        let mut exception = inner.exception_value_with_backtrace(|| None);
        let message = self
            .exception_message_text(&exception)
            .unwrap_or_else(|| inner.message.to_string());
        let mut type_name = crate::value::what_type_name(&exception);
        // rakudo mixes `X::Comp` into what escapes a `BEGIN`, not a `CHECK`.
        if phaser == "BEGIN" && !self.exception_does_comp(&exception) {
            let comp = Value::package(crate::sym!("X::Comp"));
            if let Ok(mixed) = self.eval_does_values(exception.clone(), comp) {
                exception = mixed;
                type_name.push_str("+{X::Comp}");
            }
        }
        let use_case = format!("evaluating a {phaser}");
        let mut attrs = ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "An exception {type_name} occurred while {use_case}:\n{message}"
            )),
        );
        attrs.insert("exception".to_string(), exception);
        attrs.insert("use-case".to_string(), Value::str(use_case));
        attrs.insert("line".to_string(), Value::int(line));
        attrs.insert("is-compile-time".to_string(), Value::TRUE);
        if let Some(file) = self.current_source_file() {
            attrs.insert("filename".to_string(), Value::str(file));
        }
        let mut error = RuntimeError::typed("X::Comp::BeginTime", attrs);
        error.set_code(Some(RuntimeErrorCode::ParseGeneric));
        if line > 0 {
            error.set_line(Some(line as usize));
        }
        error
    }

    /// Whether `exception` does `X::Comp` already, by its class or a mixin.
    // Cost: O(c), c = classes in its MRO.
    fn exception_does_comp(&mut self, exception: &Value) -> bool {
        exception.does_check("X::Comp")
            || self
                .type_matches_value_checked("X::Comp", exception)
                .unwrap_or(false)
    }
}
