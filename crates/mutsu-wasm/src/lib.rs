//! The `wasm_bindgen` entry points of the browser build (ADR-20842).
//!
//! Each export adapts a library API to JavaScript: [`evaluate`] runs one
//! program on a fresh interpreter, and [`Repl`] wraps the library's
//! [`ReplSession`], returning its results as JSON strings. Nothing here
//! interprets Raku; logic a host needs belongs in the library.

use mutsu::repl_session::ReplSession;
use mutsu::{Entry, Interpreter};
use wasm_bindgen::prelude::*;

/// Evaluate Raku code and return the output as a string.
#[wasm_bindgen]
pub fn evaluate(code: &str) -> String {
    console_error_panic_hook::set_once();
    let mut interpreter = Interpreter::for_entry(Entry::Library);
    match interpreter.run(code) {
        Ok(output) => output,
        Err(err) => format!("Error: {}", err.message),
    }
}

/// A stateful REPL session for the site.
///
/// Unlike [`evaluate`], which spins up a fresh interpreter per call, a `Repl`
/// keeps one alive so declarations persist across lines, which is what the
/// REPL page is built around. [`Repl::eval_block`] runs a whole program
/// against that same interpreter; the playground drives it through a session
/// it resets before every run, so each run is its own.
#[wasm_bindgen]
pub struct Repl {
    session: ReplSession,
}

#[wasm_bindgen]
impl Repl {
    #[wasm_bindgen(constructor)]
    pub fn new() -> Repl {
        console_error_panic_hook::set_once();
        Repl {
            session: ReplSession::new(),
        }
    }

    /// Feed one line to the session.
    ///
    /// Returns a JSON object string: `{"output": String, "incomplete": bool}`.
    /// When `incomplete` is true the line was buffered (unbalanced brackets)
    /// and the caller should show a continuation prompt.
    #[wasm_bindgen(js_name = evalLine)]
    pub fn eval_line(&mut self, line: &str) -> String {
        let outcome = self.session.eval_line(line);
        json_result(&outcome.output, outcome.incomplete)
    }

    /// Run a whole script against the session's interpreter (the editor pane's
    /// Run button). Returns the same JSON shape as [`Repl::eval_line`], with
    /// `incomplete` always false.
    #[wasm_bindgen(js_name = evalBlock)]
    pub fn eval_block(&mut self, code: &str) -> String {
        json_result(&self.session.eval_block(code), false)
    }

    /// Drop all session state and start over with a fresh interpreter.
    pub fn reset(&mut self) {
        *self = Repl::new();
    }

    /// True when a previous line is still buffered awaiting its closing
    /// bracket (used to pick the `>` vs `*` prompt).
    #[wasm_bindgen(js_name = isPending)]
    pub fn is_pending(&self) -> bool {
        self.session.is_pending()
    }
}

impl Default for Repl {
    fn default() -> Self {
        Repl::new()
    }
}

/// Serialize a REPL step as `{"output": ..., "incomplete": ...}`. Hand-rolled
/// to keep the wasm bundle free of a serde derive for two fields.
fn json_result(output: &str, incomplete: bool) -> String {
    format!(
        "{{\"output\":{},\"incomplete\":{}}}",
        serde_json::Value::String(output.to_string()),
        incomplete
    )
}

#[cfg(test)]
mod tests {
    use super::json_result;

    #[test]
    fn json_result_quotes_the_output() {
        assert_eq!(
            json_result("a \"b\"\n", true),
            "{\"output\":\"a \\\"b\\\"\\n\",\"incomplete\":true}"
        );
    }
}
