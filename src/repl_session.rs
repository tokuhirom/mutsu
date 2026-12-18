//! A REPL session a host drives line by line and whose output it collects.
//!
//! The rustyline CLI REPL (`crate::repl`) writes its output as it is produced;
//! a host that embeds mutsu instead feeds it lines or whole programs and gets
//! the output back as a string. The browser playground (`crates/mutsu-wasm`)
//! is one such host; a C-ABI binding (#20336) would be another. Keeping the
//! session here, in the library, means each outer crate is only an adapter
//! from its host's calling convention (ADR-20842 D2).
//!
//! Line handling (bracket-continuation, last-value gist display) is delegated
//! to `repl_core::process_line` (crate-private), the same core the CLI REPL drives.

use crate::repl_core::{LineResult, process_line};
use crate::{Entry, Interpreter};

/// What feeding one line to a [`ReplSession`] produced.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LineOutcome {
    /// The output the line printed, followed by the gist of its value when it
    /// printed nothing; empty while the line is buffered.
    pub output: String,
    /// True when the line was buffered (unbalanced brackets) and the host
    /// should show a continuation prompt.
    pub incomplete: bool,
}

/// One interpreter kept alive across lines, so declarations persist.
pub struct ReplSession {
    interpreter: Interpreter,
    accumulated: String,
}

impl ReplSession {
    /// A fresh session (`<repl>` is its program path).
    // Cost: the interpreter's construction.
    pub fn new() -> Self {
        ReplSession {
            interpreter: Interpreter::for_entry(Entry::ReplSession),
            accumulated: String::new(),
        }
    }

    /// Feed one line to the session.
    // Cost: the line's parse and run, plus O(b) to re-join the buffer,
    // b = the bytes buffered by earlier incomplete lines.
    pub fn eval_line(&mut self, line: &str) -> LineOutcome {
        let (result, display) = process_line(&mut self.interpreter, &mut self.accumulated, line);
        LineOutcome {
            output: display.unwrap_or_default(),
            incomplete: matches!(result, LineResult::Continue),
        }
    }

    /// Run a whole program against the session's interpreter and return what
    /// it printed. On an error the output printed before it is followed by
    /// `Error: <message>` and a newline. A buffered incomplete line is dropped.
    // Cost: the program's parse and run.
    pub fn eval_block(&mut self, code: &str) -> String {
        self.accumulated.clear();
        self.interpreter.io.clear_output();
        match self.interpreter.run(code) {
            Ok(_) => {
                let output = self.interpreter.io.output().to_string();
                self.interpreter.io.clear_output();
                self.interpreter.eval.last_value.take();
                output
            }
            Err(err) => {
                let partial = self.interpreter.io.output().to_string();
                self.interpreter.io.clear_output();
                format!("{}Error: {}\n", partial, err.message)
            }
        }
    }

    /// True when an earlier line is still buffered awaiting its closing
    /// bracket (a host uses it to pick the `>` vs `*` prompt).
    // Cost: O(1).
    pub fn is_pending(&self) -> bool {
        !self.accumulated.is_empty()
    }
}

impl Default for ReplSession {
    fn default() -> Self {
        ReplSession::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn declarations_persist_across_lines() {
        let mut session = ReplSession::new();
        assert_eq!(
            session.eval_line("my $x = 41;"),
            LineOutcome {
                output: "41\n".to_string(),
                incomplete: false
            }
        );
        assert_eq!(session.eval_line("say $x + 1").output, "42\n");
    }

    #[test]
    fn an_unbalanced_line_is_buffered() {
        let mut session = ReplSession::new();
        let first = session.eval_line("for 1..2 {");
        assert!(first.incomplete);
        assert!(session.is_pending());
        let second = session.eval_line("say $_ }");
        assert!(!second.incomplete);
        assert!(!session.is_pending());
        assert_eq!(second.output, "1\n2\n");
    }

    #[test]
    fn eval_block_reports_output_before_an_error() {
        let mut session = ReplSession::new();
        let out = session.eval_block("say 'before'; die 'boom'");
        assert!(out.starts_with("before\nError: "), "{out:?}");
        assert!(out.contains("boom"), "{out:?}");
        assert_eq!(session.eval_block("say 'next'"), "next\n");
    }
}
