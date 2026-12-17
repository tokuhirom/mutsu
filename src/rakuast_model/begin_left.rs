//! The routines and regexes a parse-time `BEGIN` left in its variables
//! (ADR-20166).
//!
//! A `BEGIN` that ran while the unit was parsed is replayed with the values it
//! left, as literals (`Stmt::ran_begin_replay`). A routine among them is the
//! object the `BEGIN` made or fetched, not a routine the parser built for the
//! conversion to read back, so the RakuAST finalization carries it as it is.
//! So is a regex among them: rakudo keeps any value in a `RakuAST::Literal`,
//! while a regex the parser folded into a literal is a conversion gap (#20558).
//! The record is per thread, like `minted`: one program's parse and its
//! finalization run on its interpreter's thread.

use crate::value::HostValueExt;
use crate::value::{Value, ValueView};
use std::cell::RefCell;
use std::sync::Arc;

thread_local! {
    /// The cells of the routines left by the `BEGIN`s run on this thread.
    static LEFT: RefCell<Vec<crate::value::RoutineCell>> = const { RefCell::new(Vec::new()) };
    /// The patterns of the regexes left by the `BEGIN`s run on this thread:
    /// a regex value's pattern handle is shared by every copy of it, so it
    /// names the value the `BEGIN` made. Held, so no later regex reuses it.
    static LEFT_REGEXES: RefCell<Vec<Arc<String>>> = const { RefCell::new(Vec::new()) };
}

/// Record `value`, a value a parse-time `BEGIN` left, when it is a routine
/// or a regex.
// Cost: O(1).
pub(crate) fn record(literal: &crate::ast::Literal) {
    // Only a host object can be a routine or a regex.
    let Some(host) = literal.host() else {
        return;
    };
    let value = host.value().deref_container();
    if let Some(cell) = crate::rakuast_model::minted::routine_cell_of(&value) {
        LEFT.with(|left| left.borrow_mut().push(cell));
    }
    if let Some(pattern) = regex_pattern(&value) {
        LEFT_REGEXES.with(|left| left.borrow_mut().push(pattern));
    }
}

/// Whether `regex` is one a parse-time `BEGIN` on this thread left.
// Cost: O(r), r = the regexes left by this thread's parse-time `BEGIN`s.
pub(crate) fn is_left_regex(regex: &Value) -> bool {
    regex_pattern(regex).is_some_and(|pattern| {
        LEFT_REGEXES.with(|left| left.borrow().iter().any(|l| Arc::ptr_eq(l, &pattern)))
    })
}

/// The shared pattern handle of the regex value `value`.
// Cost: O(1).
fn regex_pattern(value: &Value) -> Option<Arc<String>> {
    match value.view() {
        ValueView::Regex(pattern) => Some(Arc::clone(&pattern)),
        ValueView::RegexWithAdverbs(adverbs) => Some(Arc::clone(&adverbs.pattern)),
        _ => None,
    }
}

/// Whether `routine` is one a parse-time `BEGIN` on this thread left.
// Cost: O(l), l = the routines left by this thread's parse-time `BEGIN`s.
pub(crate) fn is_left(routine: &Value) -> bool {
    crate::rakuast_model::minted::routine_cell_of(routine)
        .is_some_and(|cell| LEFT.with(|left| left.borrow().iter().any(|l| l.same(&cell))))
}
