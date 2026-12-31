//! Lazy-gather suspension through a `try`/CATCH/CONTROL region.
//!
//! A bounded pull of a lazy `gather` (`force_lazy_list_vm_n`) suspends the
//! body at a `take` by unwinding with the internal
//! [`Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL`]. That is a coroutine
//! suspension, not an exception: a user `CATCH` (even `default`) must never
//! see it, and the region it passes through must not end. So `OpCode::TryCatch`
//! parks a [`ForLoopResumeState::TryCatch`] continuation instead of dispatching
//! the signal to its handlers, and consumes it when the pull re-enters the op.
//! `OpCode::LoopExitGuard` and a value-position `do` block
//! (`OpCode::DoBlockExpr`) are regions the same way.

use super::*;
use crate::value::{ForLoopResumeState, KeptBindings};

/// Whether `e` leaves a region that is only suspended: a lazy pull's take
/// limit, or a frame parked in a call the region made.
// Cost: O(m), m = length of the error message.
pub(super) fn is_suspension(e: &RuntimeError) -> bool {
    is_gather_take_limit_signal(e) || Interpreter::is_await_park(e)
}

/// What a suspended bare block or branch needs to go on where it stopped.
pub(super) struct BlockSuspension {
    /// The operands its body had left on the stack.
    body_stack: Vec<Value>,
    /// The values of its own slots, which its exit empties.
    slots: Vec<(usize, Value)>,
    /// The dynamic variables it declared, which callees read by name.
    dynamics: Vec<(Symbol, Value)>,
}

impl Interpreter {
    /// The protected body `[try_ip + 1, body_end)` of the `TryCatch` op at
    /// `try_ip` unwound with the take-limit signal `e`. Park where the body
    /// must continue on resume — right after a `take` directly in the body,
    /// or at a nested loop/region op whose own state is chained as `inner` —
    /// and hand the signal back to propagate to the pull driver, which keeps
    /// its ip on this op. A suspension this region cannot locate (one raised
    /// in another code object) propagates untouched, still unseen by CATCH.
    // Cost: O(1).
    /// `body_stack` is the region body's operand stack at the suspension
    /// (`suspended_body_stack`), handed back when the region resumes.
    pub(super) fn park_try_catch_gather_suspend(
        &mut self,
        code: &CompiledCode,
        try_ip: usize,
        body_end: usize,
        mut e: RuntimeError,
        body_stack: Vec<Value>,
    ) -> RuntimeError {
        let code_id = code.ops.as_ptr() as usize;
        let body = (try_ip + 1)..body_end;
        let nested_site = self
            .async_state
            .gather_for_loop_resume
            .as_ref()
            .map(ForLoopResumeState::resume_op_site)
            .filter(|(cid, op)| *cid == code_id && body.contains(op));
        let (resume_ip, inner) = if let Some((_, op)) = nested_site {
            (
                op,
                self.async_state.gather_for_loop_resume.take().map(Box::new),
            )
        } else if let Some((_, take_ip)) = e
            .take_suspend_site()
            .filter(|(cid, t)| *cid == code_id && body.contains(t))
        {
            e.set_take_suspend_site(None);
            // A parked `await` (ADR-19820) runs its own op again; a `take`
            // continues after itself.
            let resume_ip = if Self::is_await_park(&e) {
                take_ip
            } else {
                take_ip + 1
            };
            (resume_ip, None)
        } else {
            return e;
        };
        self.async_state.gather_for_loop_resume = Some(ForLoopResumeState::TryCatch {
            code_id,
            loop_ip: try_ip,
            resume_ip,
            body_stack,
            declared: Vec::new(),
            kept: KeptBindings::default(),
            inner,
        });
        e
    }

    /// [`Self::park_try_catch_gather_suspend`] for a region that takes the
    /// `temp` and `let` saves from `mark` on back when it ends: they wait with
    /// the continuation, or with the region around when this one has none.
    // Cost: O(s), s = the saves.
    pub(super) fn park_saving_region(
        &mut self,
        code: &CompiledCode,
        region: std::ops::Range<usize>,
        e: RuntimeError,
        body_stack: Vec<Value>,
        mark: usize,
    ) -> RuntimeError {
        let saves = self.suspend_let_saves(mark);
        let e = self.park_try_catch_gather_suspend(code, region.start, region.end, e, body_stack);
        self.keep_region_saves(code, region.start, saves);
        e
    }

    /// Hand `saves` to the continuation parked for the region at `region_ip`,
    /// or back to the region around when it has none.
    // Cost: O(s), s = the saves.
    pub(super) fn keep_region_saves(
        &mut self,
        code: &CompiledCode,
        region_ip: usize,
        saves: Vec<crate::runtime::LetSaveEntry>,
    ) {
        if let Some(ForLoopResumeState::TryCatch {
            code_id,
            loop_ip,
            kept,
            ..
        }) = &mut self.async_state.gather_for_loop_resume
            && *code_id == code.ops.as_ptr() as usize
            && *loop_ip == region_ip
        {
            kept.let_saves = saves;
        } else {
            self.resume_let_saves(&saves);
        }
    }

    /// Give a region that is entered again the saves
    /// [`Self::park_saving_region`] took.
    // Cost: O(s), s = the saves.
    pub(super) fn resume_region_saves(&mut self) {
        let saves = std::mem::take(&mut self.async_state.gather_resume_kept.let_saves);
        self.resume_let_saves(&saves);
    }

    /// Re-enter a suspended `do` block, whose scope is open again: give it back the bindings its exit reverted and
    /// the operands its body had left.
    // Cost: O(b + s), b = the bindings, s = the operands.
    pub(super) fn reenter_do_block(&mut self) {
        let KeptBindings { slots, env, .. } =
            std::mem::take(&mut self.async_state.gather_resume_kept);
        for (slot, value) in slots {
            self.locals[slot] = value;
        }
        for (name, value) in env {
            self.env_mut().insert_sym(name, value);
        }
        self.resume_body_stack();
    }

    /// Hand the bindings that the exit of the `do` block at `scope_ip` took
    /// back to the continuation parked for it.
    // Cost: O(1).
    pub(super) fn keep_do_block_bindings(
        &mut self,
        code: &CompiledCode,
        scope_ip: usize,
        bindings: KeptBindings,
    ) {
        if let Some(ForLoopResumeState::TryCatch {
            code_id,
            loop_ip,
            kept,
            ..
        }) = &mut self.async_state.gather_for_loop_resume
            && *code_id == code.ops.as_ptr() as usize
            && *loop_ip == scope_ip
        {
            *kept = bindings;
        }
    }
}

impl Interpreter {
    /// What the body of a block that a suspension (`e`) unwinds leaves
    /// for its resumption, taken before the block's exit; `None` when `e` is
    /// no such suspension.
    // Cost: O(m) for the message compare; on a suspension O(o + s), o =
    // the slots the block declares, s = the operands the body left.
    pub(super) fn block_suspension(
        &mut self,
        e: &RuntimeError,
        code: &CompiledCode,
        stack_base: usize,
        facts: &mutsu_core::op_scan_index::BlockRangeFacts,
    ) -> Option<BlockSuspension> {
        is_suspension(e).then(|| BlockSuspension {
            body_stack: self.suspended_body_stack(e, code, stack_base),
            slots: facts
                .owned_slots
                .iter()
                .chain(&facts.bound_slots)
                .map(|&slot| (slot, self.locals[slot].clone()))
                .collect(),
            dynamics: self.declared_block_dynamics(),
        })
    }

    /// The bare block or branch at `block_ip` unwound with the suspension `e`
    /// and has closed its scope: give its slots their values back and park where
    /// its body, which ends at `body_end`, continues, with the names it had
    /// declared (`names`).
    // Cost: O(o + d), o = the block's slots, d = `names`.
    pub(super) fn suspend_block(
        &mut self,
        code: &CompiledCode,
        block_ip: usize,
        body_end: usize,
        e: RuntimeError,
        suspension: BlockSuspension,
        names: &crate::runtime::NameSet,
    ) -> RuntimeError {
        let BlockSuspension {
            body_stack,
            slots,
            dynamics,
        } = suspension;
        for (slot, value) in slots {
            self.locals[slot] = value;
        }
        let e = self.park_try_catch_gather_suspend(code, block_ip, body_end, e, body_stack);
        // A suspension of another code object is not parked here.
        if let Some(ForLoopResumeState::TryCatch {
            code_id,
            loop_ip,
            declared,
            kept,
            ..
        }) = &mut self.async_state.gather_for_loop_resume
            && *code_id == code.ops.as_ptr() as usize
            && *loop_ip == block_ip
        {
            declared.extend(names.iter().copied());
            kept.env = dynamics;
        }
        e
    }

    /// Re-enter a suspended bare block or branch: give the names it had declared
    /// (`gather_resume_declared`) back to its scope. Their values are still in
    /// the block's slots.
    // Cost: O(d), d = names.
    pub(super) fn reenter_suspended_block(
        &mut self,
        code: &CompiledCode,
        facts: &mutsu_core::op_scan_index::BlockRangeFacts,
    ) {
        for name in std::mem::take(&mut self.async_state.gather_resume_declared) {
            let hidden = self.env().get_sym(name).cloned();
            if let Some(saved) = self.topic_state.loop_local_saved_env.last_mut() {
                saved.insert(name, hidden);
            }
            if let Some(set) = self.topic_state.loop_local_vars.last_mut() {
                set.insert(name);
            }
            for &slot in code.local_slots_of(name) {
                let slot_no = slot as usize;
                if facts.owned_slots.contains(&slot_no) || facts.bound_slots.contains(&slot_no) {
                    let value = self.locals[slot as usize].clone();
                    self.env_mut().insert_sym(name, value);
                }
            }
            if let Some(scope) = self.lexicals.block_declared_vars.last_mut() {
                scope.insert(name);
            }
        }
        // A slot of the name may be a nested block's own variable.
        for (name, value) in std::mem::take(&mut self.async_state.gather_resume_kept).env {
            self.env_mut().insert_sym(name, value);
        }
        self.resume_body_stack();
    }
}

/// Whether `e` is the lazy-gather take-limit suspension signal.
// Cost: O(m), m = length of the error message (a string compare).
pub(super) fn is_gather_take_limit_signal(e: &RuntimeError) -> bool {
    e.message == crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL
}

impl crate::runtime::async_state::AsyncState {
    /// On (re-)entry to the `TryCatch` op at `try_ip`: when a suspended pull
    /// parked a continuation for THIS region, consume it, restore the chained
    /// inner state into the resume slot, and return the ip to continue the
    /// protected body at. `None` is a fresh entry (run the body from its start).
    // Cost: O(1).
    pub(super) fn take_try_catch_gather_resume(
        &mut self,
        code: &CompiledCode,
        try_ip: usize,
    ) -> Option<usize> {
        let code_id = code.ops.as_ptr() as usize;
        if !matches!(
            self.gather_for_loop_resume,
            Some(ForLoopResumeState::TryCatch { code_id: cid, loop_ip, .. })
                if cid == code_id && loop_ip == try_ip
        ) {
            return None;
        }
        let Some(ForLoopResumeState::TryCatch {
            resume_ip,
            body_stack,
            declared,
            kept,
            inner,
            ..
        }) = self.gather_for_loop_resume.take()
        else {
            unreachable!("checked above");
        };
        self.gather_for_loop_resume = inner.map(|b| *b);
        self.gather_resume_body_stack = body_stack;
        self.gather_resume_declared = declared;
        self.gather_resume_kept = kept;
        Some(resume_ip)
    }
}
