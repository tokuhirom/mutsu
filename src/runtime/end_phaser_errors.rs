//! Report the exceptions END phasers threw, after all of them ran (#22536).
//!
//! rakudo does not stop at an END phaser that dies: it runs the rest, then
//! prints the collected exceptions under one header on stderr and leaves the
//! exit status alone (`exit 3` still exits 3, a passing test file still 0).

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, ValueView};

impl Interpreter {
    /// Print `Some exceptions were thrown in END blocks:` and each exception
    /// as `  Type: message` with its backtrace indented under it, in the
    /// order the phasers threw them. Nothing when `errors` is empty.
    pub(crate) fn report_end_phaser_errors(&mut self, errors: &[RuntimeError]) {
        if errors.is_empty() {
            return;
        }
        let mut text = String::from("Some exceptions were thrown in END blocks:\n");
        for err in errors {
            let type_name = match err.exception.as_deref().map(|e| e.view()) {
                Some(ValueView::Instance { class_name, .. }) => class_name.resolve(),
                _ => "X::AdHoc".to_string(),
            };
            let message = self
                .resolved_message(err)
                .unwrap_or_else(|| err.message.to_string());
            text.push_str(&format!("  {type_name}: {message}\n"));
            for line in err.backtrace().unwrap_or("").lines() {
                if !line.trim().is_empty() {
                    text.push_str(&format!("    {line}\n"));
                }
            }
            text.push('\n');
        }
        self.emit_stderr(&text);
    }
}
