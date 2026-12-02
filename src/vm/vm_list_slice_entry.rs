//! One element of a positional slice of a `List` (#19883).
//!
//! A `List` built from a variable holds that variable's container
//! (`my $c = ($x, 2, 3)`). Rakudo's slice of a List hands back the
//! elements themselves, containers included, so a later write to `$x` shows
//! through `my $s = $c[0..1]` and an assignment through the slice
//! (`$c[0..0][0] = 6`) writes `$x`. An element read (`resolve_array_entry`)
//! decontainerizes instead: it is the value-context chokepoint.

use super::*;

impl Interpreter {
    /// The slice element at `idx` of `items`: a `List`'s container element as
    /// the container itself, anything else as [`Self::resolve_array_entry`]
    /// reads it.
    // Cost: O(1).
    pub(super) fn slice_array_entry(
        &self,
        items: &crate::gc::Gc<crate::value::ArrayData>,
        kind: ArrayKind,
        idx: usize,
        default: Value,
    ) -> Value {
        if matches!(kind, ArrayKind::List | ArrayKind::ItemList)
            && let Some(value) = items.get(idx)
            && value.is_container_ref()
        {
            return value.clone();
        }
        self.resolve_array_entry(items, kind, idx, default)
    }
}
