//! The arguments of `Proc::Async`'s methods: what each accepts, and what the
//! ones that write to the child or signal it make of theirs.

use super::native_proc_async::ProcAsyncOp;
use super::types::arity_message::{too_few_positionals, too_many_positionals};
use super::*;

/// How many positional arguments a method takes, the invocant included.
enum Takes {
    /// An attribute, or a method with a fixed signature.
    Exactly(usize),
    AtLeast(usize),
    /// A `multi`, whose candidates take at most `usize` arguments.
    Multi(usize),
    /// Checked elsewhere.
    Anything,
}

// Cost: O(1).
fn positionals(op: ProcAsyncOp) -> Takes {
    match op {
        ProcAsyncOp::Write | ProcAsyncOp::Print => Takes::Exactly(2),
        ProcAsyncOp::BindStdout | ProcAsyncOp::BindStderr | ProcAsyncOp::BindStdin => {
            Takes::Exactly(2)
        }
        // `|c` after the value goes on to `print`.
        ProcAsyncOp::Say | ProcAsyncOp::Put => Takes::AtLeast(2),
        ProcAsyncOp::Kill => Takes::Multi(2),
        ProcAsyncOp::Stdout | ProcAsyncOp::Stderr | ProcAsyncOp::Supply => Takes::Multi(1),
        ProcAsyncOp::Pty | ProcAsyncOp::ResizePty => Takes::Anything,
        ProcAsyncOp::Start
        | ProcAsyncOp::CloseStdin
        | ProcAsyncOp::Ready
        | ProcAsyncOp::Command
        | ProcAsyncOp::Args
        | ProcAsyncOp::Enc
        | ProcAsyncOp::TranslateNl
        | ProcAsyncOp::Path
        | ProcAsyncOp::Arg0
        | ProcAsyncOp::WinVerbatimArgs
        | ProcAsyncOp::Started
        | ProcAsyncOp::W
        | ProcAsyncOp::Pid => Takes::Exactly(1),
    }
}

impl Interpreter {
    /// Refuse a call of `op` on `target` whose positional arguments fit no
    /// signature of it.
    // Cost: O(a), a = arguments.
    pub(crate) fn check_proc_async_arguments(
        &mut self,
        target: &Value,
        op: ProcAsyncOp,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        let got = args.len() + 1;
        let no_match = || {
            Err(super::methods_signature_errors::builtin_method_no_match(
                target,
                op.name(),
                args,
            ))
        };
        match positionals(op) {
            Takes::Exactly(n) if got < n => {
                return Err(RuntimeError::new(too_few_positionals(n, Some(n), got)));
            }
            Takes::Exactly(n) if got > n => {
                return Err(RuntimeError::new(too_many_positionals(n, n, got)));
            }
            Takes::AtLeast(n) if got < n => {
                return Err(RuntimeError::new(too_few_positionals(n, None, got)));
            }
            Takes::Multi(max) if got > max => return no_match(),
            _ => {}
        }
        let Some(value) = args.first() else {
            return Ok(());
        };
        let (param, expected) = match op {
            ProcAsyncOp::Write => ("$b", "Blob"),
            ProcAsyncOp::BindStdout | ProcAsyncOp::BindStderr => ("$handle", "IO::Handle"),
            ProcAsyncOp::BindStdin => {
                return if self.type_matches_value("IO::Handle:D", value)
                    || self.type_matches_value("Proc::Async::Pipe:D", value)
                {
                    Ok(())
                } else {
                    no_match()
                };
            }
            ProcAsyncOp::Kill => {
                return if ["Signal:D", "Int:D", "Str:D"]
                    .iter()
                    .any(|t| self.type_matches_value(t, value))
                {
                    Ok(())
                } else {
                    no_match()
                };
            }
            _ => return Ok(()),
        };
        if self.type_matches_value(expected, value) {
            Ok(())
        } else {
            Err(self.typecheck_binding_parameter_failure(param, expected, value))
        }
    }

    /// The number of the signal `.kill` sends, `SIGHUP` without an argument.
    // Cost: O(s), s = known signals.
    pub(super) fn proc_async_signal(&mut self, arg: Option<&Value>) -> Result<i64, RuntimeError> {
        let Some(arg) = arg else {
            return Ok(crate::signal_table::signal_number("SIGHUP"));
        };
        match arg.view() {
            ValueView::Enum { value, .. } => Ok(value.as_i64()),
            ValueView::Str(name) => match crate::signal_table::signal_number(&name) {
                0 => {
                    let none = Value::package(crate::sym!("Int"));
                    Err(self.throw_type_check_return("Int:D", &none))
                }
                n => Ok(n),
            },
            _ => Ok(arg.to_f64() as i64),
        }
    }

    /// What `.print`, `.put` or `.say` writes for its arguments: the value's
    /// `Str`, its elements joined, or its `gist`.
    // Cost: O(n), n = chars of the text.
    pub(super) fn proc_async_stdin_text(
        &mut self,
        op: ProcAsyncOp,
        args: &[Value],
    ) -> Result<String, RuntimeError> {
        let mut positional = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        let value = positional.next().cloned().unwrap_or(Value::NIL);
        let more = positional.count();
        if more > 0 {
            return Err(RuntimeError::new(too_many_positionals(2, 2, 2 + more)));
        }
        Ok(match op {
            ProcAsyncOp::Say => self.render_gist_value(&value)? + "\n",
            ProcAsyncOp::Put => {
                let joined = self.call_method_with_values(value, "join", Vec::new())?;
                joined.to_string_value() + "\n"
            }
            _ => self.render_str_value_checked(&value)?,
        })
    }
}
