//! Lazy-gather suspension for opcodes that `take` several times per execution.
//!
//! A bounded pull of a lazy `gather` (`force_lazy_list_vm_n`) suspends the
//! body by unwinding with [`Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL`] and
//! resumes it from a saved ip/stack. That is exact only at an instruction
//! boundary: an opcode that runs its own element loop — a hyper method call
//! `@a».take` — cannot record how far that loop got, so a signal raised by
//! its first `take` unwound the op and the remaining elements were lost
//! (`(gather { @a».take }).map({ $_ })` yielded only the first value, #9785).
//!
//! Such an op therefore runs with [`AsyncState::take_defer_to_op_end`](crate::runtime::async_state::AsyncState::take_defer_to_op_end) set:
//! a take-limit hit inside it only parks `gather_suspend_pending` (the op's
//! iteration is finite, so letting it finish just over-produces into the
//! gather's cache), and the op suspends right after it completes — at its own
//! instruction boundary, exactly like an `OpCode::Take` at the same ip.
//!
//! The code of a `CATCH`, a `CONTROL` or a `LEAVE` is run the same way: the
//! region it belongs to cannot be entered again in the middle of it, and began
//! its body anew (`lazy gather { CATCH { default { take 7; take 8 } }; take 1;
//! die }` gave 1 7 1 7 ...).

use super::*;

impl Interpreter {
    /// Run `f` (the body of a multi-take opcode) with take-limit suspension
    /// deferred to the end of the op.
    // Cost: O(1) plus `f`.
    pub(crate) fn run_take_deferring_op<T>(
        &mut self,
        f: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        self.defer_takes(false, f)
    }

    /// Run `f`, the code of a phaser or a handler, with take-limit suspension
    /// deferred to the end of the region it belongs to. It may loop forever,
    /// so the deferral has a bound.
    // Cost: O(1) plus `f`.
    pub(crate) fn run_take_deferring_handler<T>(
        &mut self,
        f: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        self.defer_takes(true, f)
    }

    // Cost: O(1) plus `f`.
    fn defer_takes<T>(
        &mut self,
        bounded: bool,
        f: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        let state = &mut self.async_state;
        // A handler inside an op that must finish its iteration is part of it.
        let bounded = bounded && (!state.take_defer_to_op_end || state.take_defer_bounded);
        let saved = (
            std::mem::replace(&mut state.take_defer_to_op_end, true),
            std::mem::replace(&mut state.take_defer_bounded, bounded),
        );
        let result = f(self);
        (
            self.async_state.take_defer_to_op_end,
            self.async_state.take_defer_bounded,
        ) = saved;
        result
    }

    /// Called after the region op at `region_ip` (a `try`, a block) completed
    /// and moved `ip` past itself: when a `take` of its handler or phaser
    /// reached the lazy pull's limit, suspend now, at the last op of the
    /// region, after which the body goes on.
    // Cost: O(1).
    pub(super) fn suspend_after_region(
        &mut self,
        code: &CompiledCode,
        region_ip: usize,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        if !self.async_state.gather_suspend_pending || *ip <= region_ip {
            return Ok(());
        }
        let last = *ip - 1;
        let suspended = self.suspend_after_take_deferring_op(code, last);
        if suspended.is_err() {
            // No `take` call is waiting for its answer there.
            self.async_state.gather_take_return = None;
            *ip = last;
        }
        suspended
    }

    /// Run `code[from..end]`, where a handler's `.resume` goes on. When a
    /// `take` of the handler satisfied the lazy pull, suspend first: rakudo
    /// stops at that `take`, before the resumed code.
    // Cost: O(1) plus the range.
    pub(super) fn run_resumed_range(
        &mut self,
        code: &CompiledCode,
        from: usize,
        end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.suspend_after_take_deferring_op(code, from.saturating_sub(1))?;
        self.run_range(code, from, end, compiled_fns)
    }

    /// The call at `ip` completed. When a handler run inside it took what the
    /// lazy pull asked for and resumed, suspend here, before the code after the
    /// call runs.
    // Cost: O(1).
    #[inline]
    pub(super) fn suspend_after_resumed_call(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        if !self.async_state.gather_resumed_in_place {
            return Ok(());
        }
        if !self.async_state.gather_suspend_pending {
            self.async_state.gather_resumed_in_place = false;
            return Ok(());
        }
        let suspended = self.suspend_after_take_deferring_op(code, ip);
        if suspended.is_err() {
            self.async_state.gather_resumed_in_place = false;
            // No `take` call is waiting for its answer there.
            self.async_state.gather_take_return = None;
        }
        suspended
    }

    /// Called after a multi-take opcode at `ip` completed successfully: when a
    /// take inside it reached the lazy pull's limit, suspend now, stamping the
    /// op's location the way `OpCode::Take` does so an enclosing `for` loop
    /// re-enters the same iteration right after this op.
    ///
    /// Inside a condition-driven loop (`lazy_take_boundary_defer`) the pending
    /// flag is left for that loop's iteration boundary instead — a suspension
    /// there re-enters from the condition, which would skip the rest of the
    /// body. A take reached through a nested routine call is likewise left to
    /// the driver frame (`gather_suspend_boundary_reached`).
    // Cost: O(1).
    pub(super) fn suspend_after_take_deferring_op(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        if self.async_state.lazy_take_boundary_defer || !self.gather_suspend_boundary_reached() {
            return Ok(());
        }
        self.async_state.gather_suspend_pending = false;
        let mut e = RuntimeError::new(Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL);
        e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, ip)));
        Err(e)
    }

    /// Called by a `for` loop after one iteration of its body completed
    /// normally: when a `take` in a routine the body called reached the lazy
    /// pull's limit (it could only park `gather_suspend_pending`, see
    /// `lazy_pull_entry_call_depth`), the end of the iteration is a sound
    /// suspension point in the driver's own frame. The returned signal goes
    /// through the loop's ordinary take-limit arm, which, with no take site
    /// inside the body, resumes at the next element. Without this a
    /// `gather for 1..* { helper($_) }` whose `take` lives in `helper` never
    /// suspended and pulled the infinite source forever (#20844).
    // Cost: O(1).
    pub(super) fn for_iteration_take_suspend(&mut self) -> Option<RuntimeError> {
        if self.async_state.lazy_take_boundary_defer || !self.gather_suspend_boundary_reached() {
            return None;
        }
        self.async_state.gather_suspend_pending = false;
        Some(RuntimeError::new(Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL))
    }
}
