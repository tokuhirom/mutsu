//! `if nqp::istype(..., Type)`: the type test and its branch in one dispatch.
//!
//! The condition compiles to
//!
//! ```text
//! ...                  ; push the tested value
//! NqpIsTypeC(site)     ; replace it with the site's 0/1 answer
//! JumpIfFalse(t)       ; pop it and branch
//! ```
//!
//! nqp-style code tests a value against a chain of types this way: JSON::Fast's
//! `jsonify` runs up to thirteen of them per encoded value. The jump is a full
//! dispatch with its own guards around a truthiness test of a value that can
//! only be 0 or 1, and the answer makes a round trip through the VM stack.
//!
//! When the `NqpIsTypeC` arm sees a `JumpIfFalse` after it, it asks
//! [`Interpreter::try_istype_branch`] for the branch target. That answers only
//! on the site's fast path: the tested value is no `VarRef` or Proxy and the
//! site's cache holds the answer for its built-in kind. The answer and the
//! branch are then exactly what the two ops compute, and nothing else they do
//! is observable: a site hit syncs no source line, and the jump's operand is
//! an `Int`, never a `Failure`. Anything else (a cache miss, the per-op
//! diagnostics or the profiler switched on: both count ops one by one)
//! declines before touching any state, and the two ops run one at a time as
//! before.
//!
//! Answering the jump at the `NqpIsTypeC` is the same as running the two in
//! sequence, which needs two things of the caller:
//!
//! - **It runs ops in sequence.** An interpreter loop does
//!   (`Interpreter::exec_one`). A caller that runs exactly one op and goes on
//!   by itself -- the JIT's `step` and `step_run` shims, whose generated code
//!   continues with the next op, and a lexical-import prefix -- uses
//!   `Interpreter::exec_one_single`, where the `NqpIsTypeC` arm never looks
//!   ahead.
//! - **The loop would not stop before the jump.** A loop running a range of a
//!   compound op stops at the range's end, where the next range or the code
//!   after the compound op begins. A `JumpIfFalse` cannot be the first op of
//!   such a range: it consumes a value pushed before it, and a range starts a
//!   statement or expression of its own. The two ops are the condition's last
//!   op and the branch of one `if`/`elsif`/`?? !!`, emitted together.
//!
//! A jump from elsewhere onto the `JumpIfFalse` runs it on its own.
//!
//! Only `NqpIsTypeC` looks ahead, never the read before it: a look-ahead in
//! the `GetLocal` arm, the most frequent op of the interpreter, cost every
//! program 1.5-4% (bench-det, JIT off).

use super::*;

impl Interpreter {
    /// The branch target of an `NqpIsTypeC(site)` at `ip` followed by
    /// `JumpIfFalse(target)`, when the site answers from its cache; `None`
    /// (with no state touched) otherwise.
    // Cost: O(1) (the site's inline cache).
    #[inline(never)]
    pub(super) fn try_istype_branch(
        &mut self,
        site: &crate::nqp_istype_site::NqpIsTypeSite,
        ip: usize,
        target: i32,
    ) -> Option<usize> {
        if !crate::vm::vm_op_diag::per_op_diagnostics_known_off()
            || crate::vm::vm_poll::profiler_armed()
        {
            return None;
        }
        // The site hit of `exec_nqp_istype_site`.
        let top = self.stack.last()?;
        if top.is_varref() || top.is_proxy_value() {
            return None;
        }
        let answer = if top.is_container_ref() || top.is_hash_entry_ref_value() {
            self.nqp_istype_site_hit(&top.deref_container(), site)?
        } else {
            self.nqp_istype_site_hit(top, site)?
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        // The site replaced the tested value with its answer, which the jump
        // then popped: the value leaves the stack either way.
        self.stack.pop();
        if answer {
            Some(ip + 2)
        } else {
            // What `JumpIfFalse` does on its taken path once the answer is
            // popped (`try_jump_if_false_taken`).
            Self::mark_failure_handled_on_stack(&mut self.stack);
            Some(target as usize)
        }
    }
}
