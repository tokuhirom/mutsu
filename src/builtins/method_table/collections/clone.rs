//! `clone` of the aggregates (ADR-11276 slice 3C remainder, #12389 item 1).
//!
//! `Array`, `Hash` and `Pair` declare `clone` (an immutable `Map` is answered by `Hash`'s row), and
//! so do `SetHash`, `BagHash` and `MixHash` (§9.73: a pure row, the type parameter of a
//! `SetHash[Int]` travels inside the copied data). One copy
//! routine, [`container_clone`], serves the cascade's arm and the
//! `Handler::Interp` rows; the row then re-tags the declared element/key type
//! (kept in an interpreter side table for arrays), as the VM's post-hoc step
//! for the native path always did.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    clone_row("Array"),
    clone_row("Hash"),
    clone_row("Pair"),
    quant_clone_row("SetHash"),
    quant_clone_row("BagHash"),
    quant_clone_row("MixHash"),
];

const fn quant_clone_row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "clone",
        arity: 0,
        handler: Handler::Narrow(quant_clone),
        flags: RowFlags::NONE,
        named: &[],
    }
}

/// The mutable quant hashes' row handler: the shared copy.
// Cost: O(e), e = elements of the invocant.
fn quant_clone(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            container_clone(target).map(Ok)
        }
        _ => None,
    }
}

const fn clone_row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "clone",
        arity: 0,
        handler: Handler::Interp(clone),
        flags: RowFlags::NONE,
        named: &[],
    }
}

/// The row handler: the shared copy, then the receiver's declared container
/// type carried over to it.
// Cost: O(e), e = elements of the invocant.
fn clone(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let copy = container_clone(target)?;
    Some(Ok(match interp.types.container_type_metadata(target) {
        Some(info) => interp.tag_container_metadata(copy, info),
        None => copy,
    }))
}

/// A shallow copy of an `Array`, `Hash`, `Pair`, `ValuePair` or quant hash;
/// `None` for any other receiver.
// Cost: O(e), e = elements of the invocant (O(d) per shaped row, d = cells).
pub(crate) fn container_clone(target: &Value) -> Option<Value> {
    Some(match target.view() {
        // Clone the whole `ArrayData`, not just its elements, so
        // per-slot metadata (`initialized` deletion holes, `default`,
        // `shape`, element type) survives the copy — e.g.
        // `@a[3]:delete; my @b := @a.clone` keeps `@b[3]:exists` False
        // (S02-types/array.t test 108). Elements are `Value`-cloned
        // (shared handles), matching a shallow `.clone` — EXCEPT for a
        // shaped array, whose rows are its own storage: rakudo's
        // `.clone` gives independent containers per dimension
        // (rakudo#3334, S09-multidim/methods.t), and with in-place
        // element writes (container identity §3) shared rows would
        // alias `@a[1;1] = v` into the clone.
        ValueView::Array(items, kind) => {
            let mut data = (**items).clone();
            // The clone is the same type: it keeps the roles a `does` put on
            // the node, with its own copy of their state (ADR-20967).
            data.composition = items.composition.copy_for_clone();
            // The clone gets containers of its own: a slot promoted to a
            // shared cell (a `for ... is rw` alias, a `:=` bind) must
            // not keep aliasing the source (`my @c = @a.clone; @c[0] = 9`
            // leaves `@a` alone, as in rakudo). A `List` keeps the containers
            // it was built of.
            if !kind.is_immutable_list() {
                data.rewrite_items_raw(|_, item| {
                    if item.is_container_ref() {
                        *item = item.deref_container();
                    }
                });
            }
            if kind.is_shaped() || data.shape.is_some() {
                fn clone_rows(v: &Value) -> Value {
                    match v.view() {
                        ValueView::Array(rows, k) => {
                            let mut d = (**rows).clone();
                            d.rewrite_items_raw(|_, item| *item = clone_rows(item));
                            Value::array_with_kind(crate::gc::Gc::new(d), k)
                        }
                        _ => v.clone(),
                    }
                }
                data.rewrite_items_raw(|_, item| *item = clone_rows(item));
            }
            // Itemization is a property of the CONTAINER, not of the
            // object, and `.clone` copies the object. So the clone comes
            // back de-itemized, exactly as rakudo has it:
            // `my $v = <a b c>; $v.raku` is `$("a", "b", "c")` but
            // `$v.clone.raku` is `("a", "b", "c")` — which is why
            // `my @a; @a = $v.clone` flattens where `@a = $v` does not.
            // (Crane's `Crane::In.in(container, @path) = $value.clone`
            // depends on exactly that: a List value must land in the
            // target array as elements, not as one nested list.)
            //
            // An `IterationBuffer` is a view of its storage node (ADR-12700
            // §3.1), so its copy is a view of the copied node: still an
            // `IterationBuffer`, which a `multi` with an `IterationBuffer:D`
            // candidate must keep choosing (#20115).
            if target.is_iteration_buffer_view() {
                return Some(Value::iteration_buffer_view(crate::gc::Gc::new(data)));
            }
            Value::array_with_kind(crate::gc::Gc::new(data), kind.decontainerize())
        }
        ValueView::Hash(map) => {
            let mut data = (**map).clone();
            data.composition = map.composition.copy_for_clone();
            // Containers of its own, as for an array: an element that
            // `$_++ for %h.values` or a `:=` promoted to a cell stays the
            // source's. An immutable `Map` keeps what it holds.
            if !data.bare_values && data.declared_type.as_deref() != Some("Map") {
                data.storage_cells = false;
                for value in data.map.values_mut() {
                    if value.is_container_ref() {
                        *value = value.deref_container();
                    }
                }
            }
            Value::hash_with_data(Value::hash_arc(data))
        }
        ValueView::Pair(key, value) => {
            Value::pair(key.clone(), crate::value::container_for_copy(value))
        }
        ValueView::ValuePair(key, value) => {
            Value::value_pair(key.clone(), crate::value::container_for_copy(value))
        }
        ValueView::Set(data, mutable) => {
            Value::set_parts(crate::gc::Gc::new((**data).clone()), mutable)
        }
        ValueView::Bag(data, mutable) => {
            Value::bag_parts(crate::gc::Gc::new((**data).clone()), mutable)
        }
        ValueView::Mix(data, mutable) => {
            Value::mix_parts(crate::gc::Gc::new((**data).clone()), mutable)
        }
        _ => return None,
    })
}
