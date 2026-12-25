//! Resuming a condition-driven loop (`while`/`until`, C-style `loop`) right
//! after a `take` in its body (#21421).
//!
//! A bounded pull of a lazy `gather` suspends the body at a `take` by
//! unwinding with [`Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL`]. A `for` loop
//! records where in its body that `take` sat and continues there on resume;
//! a condition-driven loop used to re-enter only from its condition, so it
//! deferred the suspension to its iteration end (`lazy_take_boundary_defer`)
//! and the rest of the iteration ran before the consumer saw the value
//! (Getopt::Std's `take $opt => $x; $x = ''` handed the consumer `""`). The
//! loop now records the take's body position and operand stack in its
//! [`ForLoopResumeState::CStyleLoop`](crate::value::ForLoopResumeState::CStyleLoop)
//! marker, and keeps the boundary defer only while its condition runs.

use super::*;

impl Interpreter {
    /// Run one iteration's body. A call in it can park, unless the loop
    /// collects its iterations' values (`collect`): the marker does not carry
    /// what it has collected so far.
    // Cost: as `run_range`.
    pub(super) fn run_cond_loop_body(
        &mut self,
        code: &CompiledCode,
        body: std::ops::Range<usize>,
        collect: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if collect {
            return self.run_range(code, body.start, body.end, compiled_fns);
        }
        self.as_resumable_construct(|vm| vm.run_range(code, body.start, body.end, compiled_fns))
    }

    /// A take-limit suspension `e` caught from this loop's body
    /// `[body_start, body_end)`: where the resumed body continues (right after
    /// the `take`) and the body's operand stack at that point, when the take
    /// sits in this body itself. `(None, [])` otherwise (a take in a nested
    /// loop or a routine the body called is resumed through their own state).
    // Cost: O(s), s = the operand-stack values saved.
    pub(super) fn cond_loop_take_resume(
        &mut self,
        e: &mut RuntimeError,
        code: &CompiledCode,
        stack_base: usize,
        body_start: usize,
        body_end: usize,
    ) -> (Option<usize>, Vec<Value>) {
        let code_id = code.ops.as_ptr() as usize;
        let Some((_, take_ip)) = e
            .take_suspend_site()
            .filter(|(cid, t)| *cid == code_id && (body_start..body_end).contains(t))
        else {
            return (None, Vec::new());
        };
        let body_stack = self.suspended_body_stack(e, code, stack_base);
        e.set_take_suspend_site(None);
        // A parked call runs again; a `take` continues after itself.
        let resume_ip = if Self::is_await_park(e) {
            take_ip
        } else {
            take_ip + 1
        };
        (Some(resume_ip), body_stack)
    }

    /// Re-entering the loop at `site` from a resume marker that recorded a
    /// take in its body: push the saved operand stack back and answer the body
    /// ip to continue at. `None` (and nothing pushed) when the marker carries
    /// no body position or belongs to another loop op.
    // Cost: O(s), s = the saved operand-stack values.
    pub(super) fn cond_loop_resume_entry(
        &mut self,
        code: &CompiledCode,
        loop_ip: usize,
        site: (usize, usize),
        resume_body_ip: Option<usize>,
        body_stack: Vec<Value>,
    ) -> Option<usize> {
        let body_ip = resume_body_ip?;
        if site != (code.ops.as_ptr() as usize, loop_ip) {
            return None;
        }
        self.stack.extend(body_stack);
        Some(body_ip)
    }
}
