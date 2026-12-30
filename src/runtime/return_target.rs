//! Which routine a non-local `return` inside a bare or pointy block targets.
//!
//! A block is not a return boundary: its `return` leaves the routine that
//! lexically encloses it. The signal is stamped with that routine's invocation
//! id from the block's captured env when it leaves the block
//! (`vm_closure_dispatch.rs`, `resolution_call_sub.rs`, the lazy `map`/`gather`
//! bridges).
//!
//! The callable id alone cannot carry that id through *nested* blocks:
//! every closure invocation, block or routine, rebinds it to its own id (`once`,
//! `leave` and flip-flop state key on the running block), so a block created
//! while an outer block runs captured the outer *block's* id. Its `return` then
//! targeted a callable no routine frame answers to, and escaped the routine as
//! "Attempt to return outside of immediately-enclosing Routine" — directly
//! (`sub f { { -> { return 5 }() }() }`) and for every `whenever` written in a
//! `supply { }` block, whose body is itself a block (#9630).
//!
//! So a block invocation also records the routine its own `return` targets.
//! Binding a callable id drops the record: a routine invoked from inside the
//! block does so, and is then the target itself.
//!
//! The callable id does not say which activation of a routine that calls
//! itself is meant. A routine whose body creates blocks therefore records its
//! own activation (`bind_top_invocation`), and the target carries it (#25569).
//!
//! The ids live in the env's [`crate::env::FrameIds`], not in its name map
//! (ADR-12529 phase 1).

use crate::env::Env;
use crate::routine_frame::ExitTarget;

/// The routine a `return` executed in `env` (the running frame's env,
/// or a block's captured env) should target: the enclosing routine recorded
/// by [`record_block_return_target`] when `env` belongs to a running block,
/// otherwise the running callable's own id.
// Cost: O(1).
pub(crate) fn return_target_in_env(env: &Env) -> Option<ExitTarget> {
    let running = env.callable_id()? as u64;
    Some(
        env.exit_target()
            .unwrap_or_else(|| ExitTarget::innermost(running)),
    )
}

/// Stamp a `return` or a `fail` that leaves a block written in `env` with the
/// routine it targets, unless it has a target already.
// Cost: O(1).
pub(crate) fn stamp_exit_target(err: &mut crate::value::RuntimeError, env: &Env) {
    if err.is_fail() {
        if err.fail_target().is_none() {
            err.set_fail_target(return_target_in_env(env));
        }
    } else if err.is_return()
        && err.return_target().is_none()
        && let Some(target) = return_target_in_env(env)
    {
        err.set_return_target(Some(target));
    }
}

/// Name, in the env of a block invocation about to run, the block `block_id`
/// and the routine its `return` targets — the one its captured env `captured`
/// resolves to.
// Cost: O(1).
pub(crate) fn bind_block_ids(env: &mut Env, captured: &Env, block_id: u64) {
    env.set_callable_id(block_id as i64);
    env.set_exit_target(return_target_in_env(captured));
}

impl crate::runtime::Interpreter {
    /// Record in the running env which activation the routine frame on top of
    /// the routine stack is, for the blocks its body creates. For a routine
    /// whose callable id the env was just given.
    // Cost: O(1).
    pub(crate) fn bind_top_invocation(&mut self) {
        let invocation = self.routine_stack.last().map_or(0, |f| f.invocation_id);
        let env = self.env_mut();
        let own = env.callable_id().map(|id| ExitTarget {
            routine: id as u64,
            invocation,
        });
        env.set_exit_target(own);
    }

    /// The activation of the routine frame at `index` of the routine stack.
    // Cost: O(1).
    pub(crate) fn invocation_at(&self, index: usize) -> u64 {
        self.routine_stack.get(index).map_or(0, |f| f.invocation_id)
    }

    /// The routine a `return` inside a `CATCH` installed here targets.
    ///
    /// Directly in a routine body (no called block between it and the
    /// handler), that is the routine on top of the routine stack. Its env does
    /// not always say so: the light call paths skip binding the callable id
    /// (a documented perf trade-off, `vm_call_light.rs`), so the env still
    /// carried the *caller's* id and a `return` from a handler run at a deep
    /// throw site (ADR-0072) targeted the caller -- the routine declined it
    /// and ran on past its `CATCH` (`sub f(--> Int) { CATCH { default {
    /// return 2 } }; thrower(); 0 }` answered 0). Inside a called block the
    /// env's record ([`return_target_in_env`]) is the right one: the block's
    /// `return` leaves the routine that lexically encloses it.
    // Cost: O(d) over the trailing inlined-block frames, plus one
    // registration-id lookup.
    pub(crate) fn catch_handler_return_target(&self) -> Option<ExitTarget> {
        let frame = self
            .routine_stack
            .iter()
            .rev()
            .find(|frame| !frame.is_inlined_block);
        if let Some(frame) = frame
            && !frame.is_block
        {
            let id = if frame.callable_id != 0 {
                Some(frame.callable_id)
            } else {
                self.registration_clone_id(frame.package.as_str(), frame.name.as_str())
            };
            if id.is_some() {
                return id.map(ExitTarget::innermost);
            }
        }
        return_target_in_env(self.env())
    }
}
