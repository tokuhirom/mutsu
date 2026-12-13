//! A `$` scalar bound to a subscript (`my $x := @a[$i]`).
//!
//! The subscript compiles to the element's own promoted cell (a
//! `ContainerRef`, from `IndexAutovivifyLazyTerminal`), wrapped in a
//! `VarRef` under a per-site `__mutsu_bind_index_ref_N` tag so the store sees
//! a bind. That tag names no variable: there is no source to alias by name,
//! to inherit readonly-ness from or to share a cell with -- the cell IS the
//! binding. Left in place, the store's by-name alias bookkeeping recorded an
//! env alias entry pointing at the tag, probed the tag's readonly marker and
//! walked its alias chain on every bind, which made a subscript bind in a
//! loop body (Text::CSV's `my Str $chunk := @ch[$i]`) several times dearer
//! than an assignment.

use super::*;

impl Interpreter {
    /// Whether the `:=` store of `value` under `bind_source` is a `$`-sigil
    /// bind (`scalar_bind`, `OpCode::MarkScalarBindContext`) of a subscript's
    /// promoted cell, whose tag names no source variable.
    ///
    /// A sigilless term (`-> (\i, \j)`, `my \t := @a[0]`) is not narrowed:
    /// it is read back by name (`GetBareWordOverScalar`), and its alias entry
    /// is what marks the name as bound. A value that is not a cell (an
    /// immutable `List` element, a deferred `HashEntryRef`) keeps the tag
    /// too, for the store's own handling of those shapes.
    // Cost: O(1): a flag test, a kind test and a prefix compare.
    #[inline]
    pub(crate) fn scalar_index_bind_names_no_source(
        scalar_bind: bool,
        value: &Value,
        bind_source: &Option<String>,
    ) -> bool {
        scalar_bind
            && value.is_container_ref()
            && bind_source
                .as_deref()
                .is_some_and(|n| n.starts_with("__mutsu_bind_index_ref_"))
    }
}
