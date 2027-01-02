//! Function calls that can only end at the interpreter terminal
//! (`dispatch_interpreter_terminal`), entered without walking
//! `dispatch_func_call_inner`'s resolution ladder.
//!
//! Two kinds of name qualify:
//!
//! * the compiler-internal subscript-adverb builtin, which no user routine can
//!   carry;
//! * a re-dispatcher (`callsame`, `callwith`, `nextsame`, `nextwith`,
//!   `samewith`) when no user routine of that name is declared, proto'd or
//!   multi'd and no class-body `my method` carries it. A lexical
//!   `&callwith` binding was already asked for by `exec_call_func_op`, which
//!   calls it as an ordinary sub. The ladder would only confirm that nothing
//!   claims the name, at ~12k instructions per call (the compiled-function
//!   lookup, `try_native_function`, the typed resolutions); AttrX::Mooish's
//!   `AttrProxy.new` runs a `callwith` per attribute it proxies (#15688).
//!
//! The one thing the ladder does on the way that the terminal relies on is
//! `try_native_function`'s argument preparation (a gather argument read the
//! way a routine reads it, shaped-array leaves, a deferred `.map` Seq
//! reified), so that runs here too.

use super::*;
use crate::runtime::CallSite;
use crate::runtime::subscript_adverb_plain::plain_hash_adverb;

impl Interpreter {
    /// Run the call at the interpreter terminal when `name` can only end
    /// there (see the module docs); `None` when the ladder must decide.
    // Cost: O(1) to decide (cached name-table probes); O(a) argument
    // preparation, a = arguments; plus the terminal's own cost.
    pub(super) fn try_terminal_only_call(
        &mut self,
        code: &CompiledCode,
        (name, name_sym): (&str, Symbol),
        args: &mut Vec<Value>,
        arg_sources: &mut Option<Vec<Option<String>>>,
        site: &CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        let terminal_only = name_sym == crate::symbol::wk::subscript_adverb()
            || (matches!(
                name,
                "callsame" | "callwith" | "nextsame" | "nextwith" | "samewith"
            ) && !self.has_declared_function_cached_sym(name, name_sym)
                && !self.has_multi_candidates_cached_sym(name_sym)
                && !self.has_proto_cached_sym(name, name_sym));
        if !terminal_only {
            return None;
        }
        let mut args = std::mem::take(args);
        if Self::has_builtin_seq_read(&args) {
            args = match self.builtin_gather_args(name, &args) {
                Ok(read) => read.into_owned(),
                Err(e) => return Some(Err(e)),
            };
        }
        if let Some(leaves) = Self::shaped_routine_args(name, &args) {
            args = leaves;
        }
        match self.list_subclass_args(name, &args) {
            Ok(Some(lists)) => args = lists,
            Ok(None) => {}
            Err(e) => return Some(Err(e)),
        }
        if !Self::leaves_seq_args_unread(name)
            && let Err(e) = self.reify_map_grep_seq_args(&args)
        {
            return Some(Err(e));
        }
        if let Err(e) = self.reify_args_read_as_text(name, &args) {
            return Some(Err(e));
        }
        Some(self.dispatch_interpreter_terminal(code, name, args, arg_sources.take(), site))
    }

    /// Replace the `arity` arguments of a subscript adverb on the stack with
    /// its answer, when [`plain_hash_adverb`] has one; else they stay.
    // Cost: O(k) expected, k = length of the key.
    pub(super) fn try_subscript_adverb_site(&mut self, arity: usize) -> bool {
        if self.dispatch.skip_postcircumfix_overload
            || self.user_subscript_routine_may_answer(false)
        {
            return false;
        }
        let Some(start) = self.stack.len().checked_sub(arity) else {
            return false;
        };
        let Some(answer) = plain_hash_adverb(&self.stack[start..]) else {
            return false;
        };
        self.stack.truncate(start);
        self.stack.push(answer);
        true
    }
}
