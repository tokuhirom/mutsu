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

use super::{UNITS, Unit, Value, active_index, tree_fingerprint};
use std::rc::Rc;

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

/// Before the unit's check code runs: build `$*CU` again when a module read it
/// before the unit's own `use` lines and slang productions had run, so the
/// types they brought (a class Qwiratry's `aggsub` minted) resolve in the tree
/// the check code reads. The check code has not run yet, so nothing it could
/// have changed is lost; the queues live in the unit, not in the tree.
// Cost: O(n * d), n = nodes of the tree, d = scope depth; O(1) when `$*CU` was never read.
pub(crate) fn refresh_cu_resolution(
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) {
    enum Source {
        Source(Rc<str>, Rc<crate::slang_replay::Records>),
        Tree(Value),
    }
    let mut old = None;
    let source = UNITS.with(|units| {
        let units = units.borrow();
        let unit = active_index(&units).and_then(|i| units.get(i))?;
        if unit.cu.is_none() || unit.rewritten {
            return None;
        }
        old = unit.cu.clone();
        match &unit.tree {
            Some(tree) => Some(Source::Tree(tree.clone())),
            None => Some(Source::Source(
                unit.source.clone(),
                unit.slang_records.clone(),
            )),
        }
    });
    let cu = match source {
        None => return,
        Some(Source::Tree(tree)) => Some(crate::rakuast::compunit_of_tree(
            &tree,
            imported,
            imported_type,
        )),
        Some(Source::Source(source, records)) => {
            crate::slang_replay::replayed_compunit(&source, records, imported, imported_type)
        }
    };
    if let Some(cu) = cu {
        // The `$*CU` a `BEGIN` or a module kept is the one rebuilt, in place.
        let cu = fill(old, cu);
        let fingerprint = tree_fingerprint(&cu);
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            if let Some(unit) = active_index(&units).and_then(|i| units.get_mut(i)) {
                unit.cu = Some(cu);
                unit.cu_pending = false;
                unit.check_baseline = Some(fingerprint);
            }
        });
    }
}
