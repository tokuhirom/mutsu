//! The early lane for an argument-less method call that `Nil` absorbs
//! (`$<properties><tag>.ast` with no `properties` capture).
//!
//! A call on `Nil` that `Nil` does not answer itself yields `Nil` (Rakudo's
//! `Nil.FALLBACK`). The scalar `MethodCall` dispatch reached that verdict
//! only after its whole receiver probe chain -- shaped and lazy receivers,
//! storage delegates, sequence and iterator lanes, the proto and failure
//! checks -- none of which can apply to a `Nil`: ~8.5k instructions per call,
//! which YAMLish's actions pay for every optional capture they read (#12917).
//! The lane asks exactly the questions that decide the verdict, the same
//! ones the dispatch's own `Nil` block asks, in the same order, and answers
//! only the absorbing outcome; anything else takes the full path.
use super::*;

impl Interpreter {
    /// Answer `Nil.method()` (no arguments, no modifier, an unquoted name)
    /// with `Nil` when the dispatch would: `Nil` declares no row of the name
    /// (so neither its own method nor a refused call answers), no Cool
    /// coercion verdict applies (`nil_predispatch_verdict`), the name is not
    /// one `Nil` answers through normal dispatch (`nil_dispatch_absorbs`),
    /// and no declaration of the program shadows the built-in answer
    /// (`user_shadows_builtin`: an `augment` of `Nil`, `Any`, ...). Returns
    /// `false`, with the stack untouched, to take the full dispatch.
    // Cost: O(1) plus `user_shadows_builtin`'s memoized probe.
    pub(super) fn try_nil_absorb_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<bool, RuntimeError> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || arg_sources_idx.is_some()
            || self.accessor_ref().get()
            || !self.stack.last().is_some_and(|v| v.is_nil())
        {
            return Ok(false);
        }
        let method = name.raw;
        let nil = crate::sym!("Nil");
        if (0..=7)
            .any(|arity| crate::builtins::method_table::owner_row(nil, name.sym, arity).is_some())
            || super::vm_protocol_verdicts::nil_predispatch_verdict(method, &[]).is_some()
            || !super::vm_protocol_verdicts::nil_dispatch_absorbs(method, &[])
            || self.user_shadows_builtin(&Value::NIL, name.sym, &[], false)?
        {
            return Ok(false);
        }
        crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "nil-absorb");
        // The receiver is replaced by the answer, which is the receiver.
        Ok(true)
    }
}
