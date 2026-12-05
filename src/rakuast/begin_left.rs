//! The routines a parse-time `BEGIN` left in its variables (ADR-20166).
//!
//! A `BEGIN` that ran while the unit was parsed is replayed with the values it
//! left, as literals (`Stmt::ran_begin_replay`). A routine among them is the
//! object the `BEGIN` made or fetched, not a routine the parser built for the
//! conversion to read back, so the RakuAST finalization carries it as it is.
//! The record is per thread, like `minted`: one program's parse and its
//! finalization run on its interpreter's thread.

use crate::value::Value;
use std::cell::RefCell;

thread_local! {
    /// The cells of the routines left by the `BEGIN`s run on this thread.
    static LEFT: RefCell<Vec<crate::value::RoutineCell>> = const { RefCell::new(Vec::new()) };
}

/// Record `value`, a value a parse-time `BEGIN` left, when it is a routine.
// Cost: O(1).
pub(crate) fn record(value: &Value) {
    if let Some(cell) = super::minted::routine_cell_of(&value.deref_container()) {
        LEFT.with(|left| left.borrow_mut().push(cell));
    }
}

/// Whether `routine` is one a parse-time `BEGIN` on this thread left.
// Cost: O(l), l = the routines left by this thread's parse-time `BEGIN`s.
pub(crate) fn is_left(routine: &Value) -> bool {
    super::minted::routine_cell_of(routine)
        .is_some_and(|cell| LEFT.with(|left| left.borrow().iter().any(|l| l.same(&cell))))
}
