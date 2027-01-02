//! `$str.EVAL` straight to the `EVAL` routine (#22586, ADR-22586 D5).
//!
//! `Cool.EVAL` is a late interpreter row: a plain `Str` receiver used to try
//! every native probe, decline, and then walk the general method entry and
//! the receiver's MRO before the row called `EVAL`, about 36k instructions
//! per call ahead of the compile itself (Brute-force-style code calls it once
//! per candidate). The row's whole body is `EVAL(self)`, so a plain `Str`
//! with no arguments and no user declaration of the method takes that call
//! directly.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::RuntimeError;
use crate::value::Value;

impl Interpreter {
    /// `$str.EVAL` with no arguments, when nothing in the program declares
    /// `EVAL` for the receiver (an `augment`, a role mixed in, a `.wrap`).
    /// `None` leaves the call to the ordinary method entries. The answer is
    /// not env-pure: the evaluated code may write the caller's variables.
    // Cost: O(1) for any other call (one symbol compare); the shadow query
    // is memoized.
    #[inline]
    pub(crate) fn try_str_eval_method(
        &mut self,
        code: &crate::opcode::CompiledCode,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method_sym != crate::sym!("EVAL") || !args.is_empty() || !target.is_str_value() {
            return None;
        }
        self.str_eval_method_call(code, target, method_sym)
    }

    #[inline(never)]
    fn str_eval_method_call(
        &mut self,
        code: &crate::opcode::CompiledCode,
        target: &Value,
        method_sym: Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        match self.user_shadows_builtin(target, method_sym, &[]) {
            Ok(true) => None,
            Ok(false) => {
                // `call_function` without its argument passes: a plain string
                // is no lazy, shaped or call-site-tagged argument.
                self.test_pending_callsite_line = None;
                // The unit writes the variables of this frame by name, as that
                // of an `EVAL` call does.
                let carrier = self.coherence.begin_carrier();
                let result = self.builtin_eval_method(target);
                let written = self.coherence.end_carrier(carrier);
                self.writeback_carrier_writes(code, &written);
                Some(result)
            }
            Err(e) => Some(Err(e)),
        }
    }
}
