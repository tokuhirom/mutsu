//! `if nqp::istype($local, Type)`, answered in one dispatch.
//!
//! The condition compiles to three ops:
//!
//! ```text
//! GetLocal(s)          ; push the local
//! NqpIsTypeC(site)     ; replace it with the site's 0/1 answer
//! JumpIfFalse(t)       ; pop it and branch
//! ```
//!
//! nqp-style code tests a value against a chain of types this way: JSON::Fast's
//! `jsonify` runs up to thirteen of them per encoded value. Each op is a full
//! dispatch with its own guards -- the `GetLocal` arm's read probes, the site's
//! operand checks, the jump's truthiness test of a value that can only be 0 or
//! 1 -- and the tested value and the answer each make a round trip through the
//! VM stack.
//!
//! When the `GetLocal` arm sees the other two ops after it, it asks
//! [`Interpreter::try_istype_branch`] for the branch target. That answers only
//! when all three ops would take their fast paths: the local is read the way
//! `GetLocal`'s fast path reads it, and the site's cache holds an answer for
//! the value's built-in kind. The answer is then exactly what the three ops
//! compute, and nothing else they do is observable: a site hit syncs no source
//! line, and the jump's operand is an `Int`, never a `Failure`. Anything else
//! (a cache miss, a container the site must look through further, the per-op
//! diagnostics or the profiler switched on) declines before touching any
//! state, and the three ops run one at a time as before.
//!
//! Answering the run at its first op is the same as running its three ops in
//! sequence, which needs two things of the caller:
//!
//! - **It runs ops in sequence.** An interpreter loop does
//!   (`Interpreter::exec_one`). A caller that runs exactly one op and goes on
//!   by itself -- the JIT's `step` and `step_run` shims, whose generated code
//!   continues with the next op, and a lexical-import prefix -- uses
//!   `Interpreter::exec_one_single`, where the `GetLocal` arm never looks
//!   ahead.
//! - **The loop would not stop before the jump.** A loop running a range of a
//!   compound op stops at the range's end, where the next range or the code
//!   after the compound op begins. Neither `NqpIsTypeC` nor `JumpIfFalse` can
//!   be the first op of such a range: each consumes a value pushed before it,
//!   and a range starts a statement or expression of its own. The three ops
//!   are the condition and the branch of one `if`/`elsif`/`?? !!`, emitted
//!   together.
//!
//! A jump from elsewhere into the middle of the run lands on an op that runs
//! on its own, so the run needs no static proof that it is never entered
//! there.

use super::*;

impl Interpreter {
    /// The branch target of a `GetLocal(idx); NqpIsTypeC; JumpIfFalse` run
    /// starting at `ip`, when all three ops take their fast paths; `None`
    /// (with no state touched) otherwise.
    // Cost: O(1) (the site's inline cache).
    #[inline(never)]
    pub(super) fn try_istype_branch(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        ip: usize,
    ) -> Option<usize> {
        let (Some(OpCode::NqpIsTypeC(site)), Some(&OpCode::JumpIfFalse(target))) =
            (code.ops.get(ip + 1), code.ops.get(ip + 2))
        else {
            return None;
        };
        // The trace and the opcode histogram count ops one by one, and so
        // does the profiler's line table (it polls before every op).
        if !crate::vm::vm_op_diag::per_op_diagnostics_known_off()
            || crate::vm::vm_poll::profiler_armed()
        {
            return None;
        }
        let idx = idx as usize;
        let slot = self.get_local_fast_slot(code, idx)?;
        let answer = if slot.is_container_ref() {
            // What the fast path pushes for a cell: its value. A
            // `HashEntryRef` inside is read once more there; leave it to it.
            let inner = slot.deref_clone();
            if matches!(inner.view(), ValueView::HashEntryRef { .. })
                || inner.is_varref()
                || inner.is_proxy_value()
            {
                return None;
            }
            self.nqp_istype_site_hit(&inner, site)?
        } else {
            if slot.is_varref() || slot.is_proxy_value() {
                return None;
            }
            self.nqp_istype_site_hit(slot, site)?
        };
        // The rest of the site hit (`exec_nqp_istype_site`).
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        if answer {
            Some(ip + 3)
        } else {
            // What `JumpIfFalse` does on its taken path once the answer is
            // popped (`try_jump_if_false_taken`).
            Self::mark_failure_handled_on_stack(&mut self.stack);
            Some(target as usize)
        }
    }
}
