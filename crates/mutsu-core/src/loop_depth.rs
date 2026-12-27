//! How many loop-control handlers are on the dynamic chain of this thread, and
//! which of them are method loops with a label (`.map(&block, :label(L))`).
//!
//! The interpreter's `runtime/loop_handler_depth.rs` raises and lowers the
//! depth; `RuntimeError::is_own_next` and its like read it, because the loop
//! that catches a signal is the innermost handler at that moment.

use crate::symbol::Symbol;
use std::cell::{Cell, RefCell};

thread_local! {
    static DEPTH: Cell<usize> = const { Cell::new(0) };
    /// The running method loops with a label, innermost last: the depth each
    /// stands at, and its label.
    static LABELED_METHOD_LOOPS: RefCell<Vec<(usize, Symbol)>> = const { RefCell::new(Vec::new()) };
}

/// The handlers on the chain now.
// Cost: O(1).
pub fn depth() -> usize {
    DEPTH.with(Cell::get)
}

/// Enter a handler.
// Cost: O(1).
pub fn raise() {
    DEPTH.with(|d| d.set(d.get() + 1));
}

/// Leave the innermost handler.
// Cost: O(1).
pub fn lower() {
    DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
}

/// The innermost handler, entered just now, is a method loop with `label`.
// Cost: O(1) amortized.
pub fn push_method_loop(label: Symbol) {
    let at = depth();
    LABELED_METHOD_LOOPS.with(|loops| loops.borrow_mut().push((at, label)));
}

/// Leave the innermost method loop with a label.
// Cost: O(1).
pub fn pop_method_loop() {
    LABELED_METHOD_LOOPS.with(|loops| loops.borrow_mut().pop());
}

/// Whether the innermost handler is a method loop with `label`.
// Cost: O(n), n = length of the label.
pub fn innermost_method_loop_has(label: &str) -> bool {
    let at = depth();
    LABELED_METHOD_LOOPS.with(|loops| {
        loops
            .borrow()
            .last()
            .is_some_and(|(depth, name)| *depth == at && name.as_str() == label)
    })
}
