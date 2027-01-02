//! `react { ... }` (`OpCode::ReactScope`): a block that is handed to whoever
//! waits for it.
//!
//! Rakudo's `react` is `$*AWAITER.await` of an `Awaitable` that holds the
//! block. The built-in awaiters block the thread until the block's sources are
//! done, so without an awaiter of the program's own the block runs here, on the
//! waiting thread, with its event loop.

use super::*;

impl Interpreter {
    /// Wait for the `react` block `block`.
    // Cost: O(1) plus the block and its event loop, or the awaiter's method.
    pub(super) fn exec_react_op(
        &mut self,
        block: Value,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let ran = match self.user_awaiter() {
            Some(awaiter) => {
                // No CATCH around the `react` sees the error before it is
                // `X::React::Died` (ADR-0072).
                self.push_catch_marker();
                let waited = self.react_through_awaiter(awaiter, block);
                self.control.catch_handlers.pop();
                waited
            }
            None => self.run_react_block(block, Some(compiled_fns)),
        };
        ran.map_err(|err| {
            // A control exception goes to the construct it is meant for.
            if !err.is_fail() && super::vm_misc_block::is_exceptional_block_exit(&err) {
                self.wrap_react_died_if_needed(err)
            } else {
                err
            }
        })
    }

    /// Run a `react` block and its event loop on this thread, until every
    /// source is done.
    // Cost: O(1) plus the block, its `whenever`s and their events.
    pub(crate) fn run_react_block(
        &mut self,
        block: Value,
        compiled_fns: Option<&CompiledFns>,
    ) -> Result<(), RuntimeError> {
        // The block is that of a `supply`: its CLOSE phasers register on the
        // emitter it is called with, and run when the `react` is over, however
        // it ends.
        let emitter_id = crate::runtime::native_methods::next_supplier_id();
        let emitter = Value::make_instance(
            crate::sym!("Supplier"),
            HashMap::from([
                ("done".to_string(), Value::FALSE),
                ("supplier_id".to_string(), Value::int(emitter_id as i64)),
            ]),
        );
        // No `supply` around the `react` is the one its code belongs to: its
        // `whenever`s are not of that block, and an `emit` is not for it.
        let emitters = self.async_state.active_supply_emitters.len();
        self.async_state.active_supply_emitters.push(Value::NIL);
        let ran = self.run_react_block_with(block, emitter, compiled_fns);
        let closed = self.run_supply_close_callbacks(emitter_id);
        self.async_state.active_supply_emitters.truncate(emitters);
        crate::runtime::native_methods::supplier_forget(emitter_id);
        // A phaser that dies, or leaves with a `return`, has the last word.
        closed.and(ran)
    }

    // Cost: as `run_react_block`, without its CLOSE phasers.
    fn run_react_block_with(
        &mut self,
        block: Value,
        emitter: Value,
        compiled_fns: Option<&CompiledFns>,
    ) -> Result<(), RuntimeError> {
        // Enter react mode: whenever blocks will register subscriptions
        self.async_state.enter_react();
        // A bare `done` written directly in the react body's own top level
        // (not inside a `whenever`) is handled by the `body_done` check just
        // below — see `runtime::react_done_handler_depth`.
        let react_done_handler =
            crate::runtime::react_done_handler_depth::ReactDoneHandlerGuard::new();
        // What the body dies of becomes `X::React::Died` too, and what a
        // `whenever` callback throws goes to a QUIT first: no CATCH of the
        // code around the `react` sees the raw error at its throw (ADR-0072).
        self.push_catch_marker();
        let body_result = self.vm_call_on_value(block, vec![emitter], compiled_fns);
        drop(react_done_handler);

        // `done` in the body skips the event loop, and `last` ends the react
        // too, not a loop around it.
        let body_done = matches!(&body_result, Err(e)
            if e.is_react_done() || (e.is_last() && e.label.is_none()));
        let died = matches!(&body_result, Err(err)
            if !err.is_fail() && super::vm_misc_block::is_exceptional_block_exit(err));
        let event_result = if body_result.is_ok() {
            self.run_react_event_loop()
        } else {
            // The body did not reach its end: nothing it subscribed to is
            // heard. `done` and an exception close its taps; a `return` or a
            // loop control leaves them, as in rakudo.
            self.drop_react_subscriptions(body_done || died)
        };
        self.control.catch_handlers.pop();
        if !body_done {
            body_result?;
        }
        match event_result {
            Err(err) if !err.is_react_done() => Err(err),
            _ => Ok(()),
        }
    }
}
