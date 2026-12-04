//! `$*CU` while the program's parse runs (ADR-20166, #20242).
//!
//! rakudo's `$*CU` is the compunit being built: a `BEGIN` the parse runs
//! reads it with an empty statement list, and the same object holds the
//! unit's statements once the parse ends, which its CHECK-time code (an
//! `add-check-code` closure) reads. mutsu builds `$*CU` from the unit's whole
//! tree, which exists only after the parse. So a `BEGIN` the parse runs gets a
//! pending compunit, which the unit keeps as its `$*CU`; the first read after
//! the parse builds the tree as before and fills the pending one with it in
//! place, so every holder sees the finished unit.

use super::{UNITS, Unit, Value, active_index};

/// The `$*CU` of the unit being parsed: the one it already has, or a new
/// pending one (see the module docs). `None` outside a unit.
// Cost: O(1).
pub(crate) fn parse_time_cu() -> Option<Value> {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let index = active_index(&units)?;
        let unit: &mut Unit = units.get_mut(index).filter(|unit| !unit.compiled)?;
        if let Some(cu) = &unit.cu {
            return Some(cu.clone());
        }
        let cu = crate::rakuast::pending_compunit(&unit.source);
        unit.cu = Some(cu.clone());
        unit.cu_pending = true;
        Some(cu)
    })
}

/// The unit's `$*CU` once its tree `full` is built: `pending`, filled with
/// `full` in place, when a parse-time `BEGIN` took one; `full` otherwise.
// Cost: O(f), f = the fields of `full`.
pub(super) fn fill(pending: Option<Value>, full: Value) -> Value {
    match pending {
        Some(pending) if pending.rakuast_fill_compunit(&full) => pending,
        _ => full,
    }
}
