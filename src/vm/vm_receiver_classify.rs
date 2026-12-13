//! Receiver classification (ADR-21132 D5, G5): which value a method call is
//! made on, decided before the method table is asked.
//!
//! A call's receiver may be a container rather than the value it holds: a
//! `ContainerRef` element cell, a `.VAR` view (`ContainerView`), an itemized
//! `Scalar`, a deferred hash-entry token, a `Proxy`. Most methods see through
//! it to the value; a few see the container itself. Those few are properties
//! of the method, named once here, so the VM's call-method ops ask a named
//! question instead of testing method names inline (ADR-21132 D6 condition 2).
//! None of this is a method lookup: the row that answers is found afterwards,
//! on the classified receiver.

use super::*;

/// `.VAR`: the one method that answers the container itself, never the value
/// it holds, and never a built-in row (Rakudo compiles it specially).
// Cost: O(1).
#[inline]
pub(crate) fn reflects_container(method: &str) -> bool {
    method == "VAR"
}

/// The identity pseudo-methods Rakudo's grammar treats as macros: refused
/// under `.*` / `.+`, and answered natively for a quoted call (`$x."WHAT"()`)
/// unless the class declares a method of that name.
// Cost: O(1).
#[inline]
pub(crate) fn is_pseudo_method(method: &str) -> bool {
    matches!(
        method,
        "WHAT" | "WHICH" | "WHERE" | "HOW" | "WHY" | "WHO" | "DEFINITE" | "VAR"
    )
}

/// The methods a `Proxy` receiver answers as the container, without
/// `FETCH`ing the value it stands for (its identity and its metaobject).
// Cost: O(1).
#[inline]
pub(crate) fn answers_without_fetch(method: &str) -> bool {
    matches!(
        method,
        "VAR" | "WHICH" | "WHERE" | "HOW" | "WHY" | "REPR" | "DEFINITE"
    )
}

/// The renderers, which show a receiver's `$` itemization (`$(1, 2).raku`), so
/// an itemized receiver reaches them with its `Scalar` wrapper intact.
// Cost: O(1).
#[inline]
pub(crate) fn renders_itemization(method: &str) -> bool {
    matches!(method, "raku" | "gist")
}

/// The `Range` methods that read an itemized `Range` as the `Range` itself.
// Cost: O(1).
#[inline]
fn reads_range_through_itemization(method: &str) -> bool {
    matches!(method, "ACCEPTS" | "combinations" | "int-bounds")
}

/// Whether a call on a `.VAR` view describes the `Scalar` container itself:
/// `.WHAT` / `.^name` with no argument answer the view as is.
// Cost: O(1).
#[inline]
fn describes_reflected_container(method: &str, args: &[Value]) -> bool {
    args.is_empty() && matches!(method, "WHAT" | "^name")
}

/// Whether a call on a `.VAR` view asks about the container's type: a
/// metamethod (`.^mro`) or `.isa`, which describe `Scalar`.
// Cost: O(1).
#[inline]
fn asks_reflected_container_type(method: &str) -> bool {
    method.starts_with('^') || method == "isa"
}

impl Interpreter {
    /// The receiver a `CallMethod` call is made on, from the raw `target`:
    /// a `.VAR` view describes `Scalar` or reads through to its cell, an
    /// element cell or deferred hash-entry token reads as its value, and an
    /// itemized receiver drops its `Scalar` except for the methods that see
    /// it. `.VAR` itself and a lazy `Match` (whose `view()` would materialise
    /// it, #12917) are left as they are.
    // Cost: O(1), plus the hash-entry write of a push onto a missing entry.
    pub(super) fn classify_call_receiver(
        &mut self,
        method: &str,
        target: Value,
        args: &[Value],
    ) -> Value {
        if reflects_container(method) || target.is_lazy_match_value() {
            return target;
        }
        match target.view() {
            // A `.VAR` view answers container metadata as Scalar. Other
            // methods retain ordinary value semantics by reading through the
            // same cell, exactly as a bare ContainerRef does.
            ValueView::ContainerView(_) if describes_reflected_container(method, args) => target,
            // The metamethods of a `.VAR` view describe the `Scalar`
            // container (`$obj.attr.VAR.^mro`, `.VAR.^isa(Scalar)`), as
            // `.WHAT` does above, not the value it holds.
            ValueView::ContainerView(_) if asks_reflected_container_type(method) => {
                Value::package(Symbol::intern("Scalar"))
            }
            ValueView::ContainerView(_) => target.deref_container(),
            ValueView::ContainerRef(_) => target.deref_container(),
            // A deferred hash-entry token straight off an lvalue return
            // (`sub g() is rw { %h<absent> }; g().defined`) reads as the
            // entry's current value — `Any` while the key does not exist —
            // exactly like the `:=`-bound spelling does through `GetLocal`.
            //
            // The push family is the exception for a MISSING entry: Raku's
            // `Any:U` autovivification stores a fresh Array into the entry
            // (`sub f($k) is rw { %h{$k} }; f('x').push: 5` leaves
            // `%h = x => [5]`), so the token is written through first.
            ValueView::HashEntryRef { .. } => Self::hash_entry_invocant(method, &target),
            // ADR-0040 slice 1: a reference-pushed element
            // (`@a.push(@b)`; `@a[0]` is `$`-itemized around a shared
            // `ContainerRef` alias, i.e. `Scalar(ContainerRef(cell))`)
            // is transparent to MOST method dispatch the same way a bare
            // `ContainerRef` is — `@a[0].elems` must see `@b`'s live
            // element count, not treat the wrapper as one item. But
            // unlike the bare-`ContainerRef` case above, the itemization
            // itself lives ONLY in this outer `Scalar` — stripping it
            // before a renderer runs would lose the very `$` the wrapper
            // exists to produce, so the renderers keep the Scalar wrapper
            // intact (mirrors the `VAR` exception above).
            ValueView::Scalar(inner)
                if inner.is_container_ref() && !renders_itemization(method) =>
            {
                inner.deref_container()
            }
            // Scalar itemization must not hide a Range's methods.  Keep it
            // visible to renderers, which deliberately show itemization.
            ValueView::Scalar(inner)
                if reads_range_through_itemization(method) && inner.is_range() =>
            {
                inner.clone()
            }
            // An itemized lazy sequence (`$seq.item`) answers through the
            // lazy step like the bare one.
            ValueView::Scalar(_)
                if let Some(inner) =
                    crate::builtins::method_table::lazy_pull::itemized_lazy_receiver(
                        &target, method,
                    ) =>
            {
                inner
            }
            _ => target,
        }
    }

    /// The receiver a `CallMethodMut` call is made on: a `.VAR` view keeps
    /// its cell, so a mutating method reached through `.VAR` writes through
    /// the established container writeback paths, except for the calls that
    /// describe the `Scalar` itself; an itemized `Range` reads as the `Range`
    /// for its own methods, while the renderers keep the wrapper.
    // Cost: O(1).
    pub(super) fn classify_mut_call_receiver(method: &str, target: Value) -> Value {
        let target = if !reflects_container(method)
            && !describes_reflected_container(method, &[])
            && let ValueView::ContainerView(cell) = target.view()
        {
            // The metamethods of a `.VAR` view describe the `Scalar`.
            if asks_reflected_container_type(method) {
                Value::package(Symbol::intern("Scalar"))
            } else {
                Value::container_ref(cell.clone())
            }
        } else {
            target
        };
        // A lexical receiver uses CallMethodMut even for a read-only method.
        if reads_range_through_itemization(method) && target.descalarize().is_range() {
            target.descalarize().clone()
        } else {
            target
        }
    }
}
