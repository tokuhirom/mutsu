//! A custom `$!descriptor` bound onto a Scalar container (ADR-20492).
//!
//! Rakudo's Scalar keeps its type, default and name on a `ContainerDescriptor`
//! the container owns, and a store through the container consults it. mutsu
//! keeps those facts on the cell itself (`CellConstraint`, `default`, `name`,
//! in its side box and meta word: `cell_meta`),
//! so a standard descriptor needs no object at all. A descriptor of any other
//! class (Trait::Traced's tracing descriptor, say) is kept here, as the hook
//! of the cell's constraint record.
//!
//! The constraint record is the carrier because it is what every checked
//! store already consults: a hooked constraint is never trivial
//! ([`super::lookup_cell_constraint_unless_trivial`]), so each writer that
//! honours a typed cell (`my Int $x` captured by a closure) reaches
//! `Interpreter::coerce_container_cell_store`, which runs the protocol.
//! Cells are writable while hooked: `readonly_kind` still answers `None`.

use super::{CELL_METADATA_SEEN, CellConstraint, ContainerCell, Value};
use std::sync::Arc;

/// Bind `hook` as `cell`'s descriptor. The cell's other constraint facts (its
/// `of`-type, element owner, `where` clause) are kept: the protocol asks the
/// descriptor, and a later standard descriptor bind replaces them anyway.
// Cost: O(1).
pub(crate) fn set_descriptor_hook(cell: &crate::gc::Gc<ContainerCell>, hook: Value) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    // The hook is a `Gc` edge the cycle collector must see (see
    // `<ContainerCell as Trace>`), traced only once a side edge is noted.
    cell.note_side_edge();
    let mut guard = cell
        .extras_or_init()
        .constraint
        .lock()
        .unwrap_or_else(|e| e.into_inner());
    let next = match guard.as_deref() {
        Some(c) => CellConstraint {
            hook: Some(hook),
            ..c.clone()
        },
        None => CellConstraint {
            ty: "Mu".to_string(),
            element_of: None,
            assign_to: None,
            where_check: None,
            hook: Some(hook),
        },
    };
    *guard = Some(Arc::new(next));
}

/// Drop `cell`'s custom descriptor: its stores are plain again.
// Cost: O(1).
pub(crate) fn clear_descriptor_hook(cell: &crate::gc::Gc<ContainerCell>) {
    let Some(extras) = cell.extras() else {
        return;
    };
    let mut guard = extras.constraint.lock().unwrap_or_else(|e| e.into_inner());
    let Some(c) = guard.as_deref() else {
        return;
    };
    if c.hook.is_none() {
        return;
    }
    *guard = Some(Arc::new(CellConstraint {
        hook: None,
        ..c.clone()
    }));
}

/// The custom descriptor bound onto `cell`, if any.
// Cost: O(1), one lock and a clone of the handle.
pub(crate) fn descriptor_hook(cell: &crate::gc::Gc<ContainerCell>) -> Option<Value> {
    if !super::cell_metadata_possible() {
        return None;
    }
    cell.extras()?
        .constraint
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .as_ref()
        .and_then(|c| c.hook.clone())
}

/// Whether `cell` carries a custom descriptor; one relaxed load for a cell
/// with no side edge, which is almost every cell.
// Cost: O(1).
pub(crate) fn is_hooked(cell: &crate::gc::Gc<ContainerCell>) -> bool {
    cell.may_have_side_edges() && descriptor_hook(cell).is_some()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cell() -> crate::gc::Gc<ContainerCell> {
        crate::gc::Gc::new(ContainerCell::new(Value::NIL))
    }

    #[test]
    fn a_hooked_cell_is_checked_but_stays_writable() {
        let c = cell();
        assert!(super::super::lookup_cell_constraint_unless_trivial(&c).is_none());
        set_descriptor_hook(&c, Value::str_from("desc"));
        assert!(descriptor_hook(&c).is_some());
        // Every checked writer sees a non-trivial constraint...
        assert!(super::super::lookup_cell_constraint_unless_trivial(&c).is_some());
        // ...while the readonly readers still answer writable.
        assert!(c.readonly_kind().is_none());
        assert!(c.may_have_side_edges());
        clear_descriptor_hook(&c);
        assert!(descriptor_hook(&c).is_none());
        assert!(super::super::lookup_cell_constraint_unless_trivial(&c).is_none());
    }

    #[test]
    fn a_hook_keeps_the_cells_of_type() {
        let c = cell();
        super::super::register_container_constraint(&c, "Int");
        set_descriptor_hook(&c, Value::str_from("desc"));
        assert_eq!(
            super::super::lookup_container_constraint(&c).as_deref(),
            Some("Int")
        );
        clear_descriptor_hook(&c);
        assert_eq!(
            super::super::lookup_container_constraint(&c).as_deref(),
            Some("Int")
        );
    }
}
