//! Whether a `succeed` has a `when` clause to leave.
//!
//! As for `next`/`last` (`loop_handler_depth`), the question is dynamic: a
//! `succeed` in a routine called from a `when` body ends that clause, while one
//! that runs under no `when`/`default` body is a catchable `X::ControlFlow`,
//! "succeed without when clause", at the point it is raised. A `given` alone is
//! not a clause. A block with a clause among its statements takes a `succeed`
//! outside of the clauses too (`OpCode::SucceedBarrier`).
//!
//! Only an explicit `succeed` asks. The signal a clause raises when its own
//! body completes is the clause's, and needs no enclosing one.

use std::cell::Cell;

use crate::value::{Control, RuntimeError, Value};

thread_local! {
    static WHEN_CLAUSE_DEPTH: Cell<usize> = const { Cell::new(0) };
    static SUCCEED_TAKER_DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// Marks the dynamic extent of a block that has a `when`/`default` of its own
/// until dropped: a `succeed` outside of the clauses ends that block, while a
/// `proceed` there has no clause to leave.
pub(crate) struct SucceedTakerGuard;

impl SucceedTakerGuard {
    // Cost: O(1).
    pub(crate) fn new() -> Self {
        SUCCEED_TAKER_DEPTH.with(|d| d.set(d.get() + 1));
        Self
    }
}

impl Drop for SucceedTakerGuard {
    fn drop(&mut self) {
        SUCCEED_TAKER_DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
    }
}

/// Marks the dynamic extent of a `when`/`default` body until dropped.
pub(crate) struct WhenClauseGuard;

impl WhenClauseGuard {
    // Cost: O(1).
    pub(crate) fn new() -> Self {
        WHEN_CLAUSE_DEPTH.with(|d| d.set(d.get() + 1));
        Self
    }
}

impl Drop for WhenClauseGuard {
    fn drop(&mut self) {
        WHEN_CLAUSE_DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
    }
}

impl super::Interpreter {
    /// What an explicit `succeed` raises: the signal carrying `value` under a
    /// `when`/`default` body or in a block that has one, the catchable `X::ControlFlow` otherwise. A
    /// flattened ladder (`OpCode::GivenEnter`) runs its clause bodies inline,
    /// so its open scope record stands for the clause.
    // Cost: O(g), g = open inline `given` scopes; O(1) under a clause.
    pub(crate) fn succeed_error(&mut self, value: Option<Value>) -> RuntimeError {
        self.note_control_raise();
        if SUCCEED_TAKER_DEPTH.with(Cell::get) == 0 && !self.in_when_clause() {
            return RuntimeError::control_flow_illegal(Control::Succeed, "succeed", "when clause");
        }
        let mut signal = RuntimeError::succeed_signal();
        signal.control = Some(Control::SucceedCall);
        // Without a value the block answers rakudo's null, which reads as `Mu`.
        signal.return_value =
            Some(value.unwrap_or_else(|| Value::package(crate::symbol::Symbol::intern("Mu"))));
        signal
    }
    /// What a `proceed` raises: the signal under a `when`/`default` body, the
    /// catchable `X::ControlFlow` otherwise.
    // Cost: that of [`Self::succeed_error`].
    pub(crate) fn proceed_error(&mut self) -> RuntimeError {
        self.note_control_raise();
        if self.in_when_clause() {
            RuntimeError::proceed_signal()
        } else {
            RuntimeError::control_flow_illegal(Control::Proceed, "proceed", "when clause")
        }
    }

    /// Whether a `when`/`default` body is running.
    // Cost: O(g), g = open inline `given` scopes; O(1) under a clause.
    fn in_when_clause(&self) -> bool {
        WHEN_CLAUSE_DEPTH.with(Cell::get) > 0
            || self
                .topic_state
                .inline_given_scopes
                .iter()
                .any(|scope| scope.ladder_ip.is_some())
    }
}
