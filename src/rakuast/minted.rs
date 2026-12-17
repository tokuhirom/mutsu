//! The record of routine stand-ins a slang declarator's action worked on at
//! parse time, which the declaration adopts (ADR-19903).
//!
//! The runtime decides when a stand-in counts as minted (an in-process hook of
//! the program's parse, `runtime::minted_meta_objects`) and records it here;
//! lowering reads the record to tag the declaration with its stand-in. The
//! record is per thread: the hook, the lowering and the registration of one
//! program all run on its interpreter's thread.

use crate::value::ItemValueExt;
use crate::value::{Value, ValueView};
use std::cell::RefCell;

/// The internal trait lowering puts on a declaration whose node holds a minted
/// stand-in; its argument is the stand-in routine. Internal traits (`__`) are
/// never applied as user traits.
pub(crate) const MINTED_ROUTINE_TRAIT: &str = "__mutsu_minted_routine";

thread_local! {
    /// The cells of the stand-ins minted on this thread.
    static MINTED: RefCell<Vec<crate::value::RoutineCell>> = const { RefCell::new(Vec::new()) };
}

/// The cell of `routine`, a routine value or a role mixed into one.
// Cost: O(1).
pub(crate) fn routine_cell_of(routine: &Value) -> Option<crate::value::RoutineCell> {
    let inner = match routine.view() {
        ValueView::Mixin(inner, _) => (**inner).clone(),
        _ => routine.clone(),
    };
    match inner.view() {
        ValueView::Sub(data) => Some(data.routine_cell.clone()),
        _ => None,
    }
}

/// Record `stand_in` as minted.
// Cost: O(1).
pub(crate) fn record(stand_in: &Value) {
    if let Some(cell) = routine_cell_of(stand_in) {
        MINTED.with(|minted| minted.borrow_mut().push(cell));
    }
}

/// Whether `routine` is a stand-in recorded as minted on this thread.
// Cost: O(m), m = stand-ins minted on this thread.
pub(crate) fn is_minted(routine: &Value) -> bool {
    routine_cell_of(routine)
        .is_some_and(|cell| MINTED.with(|minted| minted.borrow().iter().any(|m| m.same(&cell))))
}

/// The stand-in a routine node holds, when it was recorded as minted: what the
/// declaration adopts.
// Cost: O(m), m = stand-ins minted on this thread (one per declarator
// production the program's slangs ran).
pub(crate) fn minted_stand_in(node: &super::RakuAstNode) -> Option<Value> {
    let stand_in = node.origin.4.as_ref()?.to_value();
    let cell = routine_cell_of(&stand_in)?;
    MINTED
        .with(|minted| minted.borrow().iter().any(|m| m.same(&cell)))
        .then_some(stand_in)
}

/// The name a routine node declares, when it is a static one (`hello`,
/// `item:sym<a>`): the name a slang's action reads from the stand-in at parse
/// time (`$method.meta-object.name`), as rakudo's meta-object answers it.
// Cost: O(n), n = size of the name node.
pub(crate) fn declared_name(node: &super::RakuAstNode) -> Option<String> {
    super::lower::call_name_str(node).ok()
}
