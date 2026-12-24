//! The on/off state of a flip-flop (`ff`, `fff` and their `^` forms).
//!
//! It is a hidden `state` variable of the block the operator is in, so each
//! clone of the block starts switched off. The variable counts the
//! evaluations of the current run, and is 0 while the operator is off.

use crate::value::{Value, ValueView};

/// Which flip-flop operator it is.
#[derive(Clone, Copy)]
pub(crate) struct Mode {
    /// `^ff`: the evaluation that switches it on is not part of the run.
    pub(crate) exclude_start: bool,
    /// `ff^`: nor is the one that switches it off.
    pub(crate) exclude_end: bool,
    /// `fff`: the end is not tested on the evaluation that switches it on.
    pub(crate) is_fff: bool,
}

/// The count of the current run held by `state`, 0 while off.
// Cost: O(1).
fn run_length(state: &Value) -> i64 {
    match state.deref_container().view() {
        ValueView::Int(count) if count > 0 => count,
        _ => 0,
    }
}

/// Whether the flip-flop whose variable is `state` is switched on.
// Cost: O(1).
pub(crate) fn is_on(state: &Value) -> bool {
    run_length(state) > 0
}

/// Advance the flip-flop by one evaluation whose start test gave `lhs` and
/// whose end test gave `rhs`, and answer its value.
// Cost: O(1).
pub(crate) fn step(state: &Value, lhs: bool, rhs: bool, mode: Mode) -> Value {
    let set = |count: i64| {
        if let ValueView::ContainerRef(cell) = state.view() {
            cell.store(Value::int(count));
        }
    };
    let current = run_length(state);
    if current > 0 {
        if rhs {
            set(0);
            if mode.exclude_end {
                return Value::NIL;
            }
        } else {
            set(current + 1);
        }
        return Value::int(current);
    }
    if !lhs {
        return Value::NIL;
    }
    let ends_at_once = rhs && !mode.is_fff;
    if !ends_at_once {
        set(2);
    }
    if mode.exclude_start || (ends_at_once && mode.exclude_end) {
        Value::NIL
    } else {
        Value::int(1)
    }
}
