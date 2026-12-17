//! Lazy-gather suspension through `given` / `when` / `default` (#20566).
//!
//! A bounded pull of a lazy `gather` suspends the body at a `take` by
//! unwinding with [`Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL`] and resumes
//! it from a saved ip. The pull driver can only re-enter a top-level op, so a
//! `take` inside a `when`/`default` clause (a nested range) used to resume
//! past the enclosing `given`: the rest of the clause was lost, or the clause
//! ran again from its start and the same value came out twice.
//!
//! These ops are therefore regions the way `try` and `do` blocks are (see
//! `vm_try_catch_gather.rs`): each parks a [`ForLoopResumeState::TryCatch`]
//! continuation naming where its body goes on, chaining the state of a nested
//! region or loop, and consumes it when the pull re-enters the op.

use super::*;
use crate::value::ForLoopResumeState;

impl Interpreter {
    /// The body `[op_ip + 1, body_end)` of the clause op at `op_ip` unwound
    /// with the take-limit signal `e`, its operand stack starting at
    /// `stack_base`. Park the clause's continuation and return `Ok` with the
    /// signal to propagate; `Err(e)` untouched, with the stack left as it
    /// was, when the suspension did not come from this body (a take in
    /// another code object), which the clause cannot resume.
    // Cost: O(s), s = values the body left on the stack.
    pub(super) fn park_clause_gather_suspend(
        &mut self,
        code: &CompiledCode,
        op_ip: usize,
        body_end: usize,
        e: RuntimeError,
        stack_base: usize,
    ) -> Result<RuntimeError, RuntimeError> {
        let code_id = code.ops.as_ptr() as usize;
        let body = (op_ip + 1)..body_end;
        let nested = self
            .async_state
            .gather_for_loop_resume
            .as_ref()
            .map(ForLoopResumeState::resume_op_site)
            .is_some_and(|(cid, op)| cid == code_id && body.contains(&op));
        let direct = e
            .take_suspend_site()
            .is_some_and(|(cid, t)| cid == code_id && body.contains(&t));
        if !nested && !direct {
            return Err(e);
        }
        let body_stack = self.suspended_body_stack(&e, code, stack_base);
        Ok(self.park_try_catch_gather_suspend(code, op_ip, body_end, e, body_stack))
    }

    /// On (re-)entry to the clause op at `op_ip`: the ip to continue its body
    /// at when a suspended pull parked a continuation here (the body's
    /// operand stack is pushed back first), `None` on a fresh entry.
    // Cost: O(s), s = the values pushed back.
    pub(super) fn clause_gather_resume(
        &mut self,
        code: &CompiledCode,
        op_ip: usize,
    ) -> Option<usize> {
        let resume_ip = self.async_state.take_try_catch_gather_resume(code, op_ip)?;
        self.resume_body_stack();
        Some(resume_ip)
    }
}
