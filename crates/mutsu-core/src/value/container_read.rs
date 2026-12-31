//! The reader side of ADR-0068: how a read of an `Array`/`Hash` that another
//! thread may be restructuring avoids walking a torn node (§16, §20).
//!
//! `ArrayData` dereferences to a borrowed `&[Value]`, so no lock can cover what
//! a caller does with the borrow. A reader of a node another thread can mutate
//! in place therefore takes one of two shapes, chosen by what it runs:
//!
//! - a **leaf** read (no user code) holds the node's stripe while it walks
//!   ([`super::container_lock::ContainerStructGuard`]);
//! - anything else runs on a [`shared_snapshot`], a shallow copy taken under
//!   the stripe, so user code never runs with a stripe held.
//!
//! Which methods are which is decided here, once, for every method funnel
//! (`method_table::dispatch::call`, `call_method_with_values`, the compiled
//! mut-call tail). Since §20 the snapshot is the DEFAULT: a method runs on the
//! live receiver only when [`reads_live_receiver`] names it -- a mutator, a
//! leaf read, an identity answer or an element-producer view. A reader added
//! later is therefore safe without being listed; only a method that writes
//! through its receiver must be.
//!
//! Every function here is a no-op (one relaxed load) until a second VM mutator
//! thread exists.

use super::container_lock::{ContainerStructGuard, multi_mutator_threads_live};
use crate::value::{ArrayData, HashData, Value, ValueView};

/// Whether `method` structurally mutates its container receiver, i.e. whether
/// two threads running it on one container race on the backing
/// `Vec`/`HashMap`. Its callers hold the receiver's stripe across the call, so
/// the list holds the mutators that run no user code.
// Cost: O(1).
pub fn is_container_mutator(method: &str) -> bool {
    matches!(
        method,
        "push"
            | "append"
            | "prepend"
            | "unshift"
            | "pop"
            | "shift"
            | "splice"
            // Of an `IterationBuffer`.
            | "clear"
            | "STORE"
            | "ASSIGN-POS"
            | "ASSIGN-KEY"
            | "DELETE-POS"
            | "DELETE-KEY"
    )
}

/// Whether `method` is a READ of a container's structure that runs no user
/// code: it walks the backing `Vec`/`HashMap`, so it must exclude a concurrent
/// structural writer (a rehash under an iterating `.keys` is a use after free,
/// #11701). The allowlist is the leaf reads only -- a method that takes a
/// callback (`map`, `grep`, `first`, ...) would hold the lock across user code,
/// which the module docs forbid.
///
/// `.keys`/`.values`/`.kv`/`.pairs`/`.antipairs` on an Array answer a lazy
/// view over the live node; each pull of it takes the stripe again
/// (`ListGen::pull_one`, §20), so the view can keep handing out the
/// receiver's own element containers.
// Cost: O(1).
pub fn is_leaf_structure_read(method: &str) -> bool {
    matches!(
        method,
        "keys"
            | "values"
            | "kv"
            | "pairs"
            | "antipairs"
            | "elems"
            | "end"
            | "list"
            | "Bool"
            | "so"
            | "AT-KEY"
            | "AT-POS"
            | "EXISTS-KEY"
            | "EXISTS-POS"
            | "Numeric"
            | "Int"
    )
}

/// Whether `method` reads a few elements of its receiver by position and
/// hands out those elements, never a view of the node: `.pick`/`.roll` and
/// `.head`/`.tail` (whose answer is the element's own container, so
/// `@a.tail++` must reach `@a` and not a snapshot of it). Such a
/// read is a leaf read when its implementation cannot run user code (a method
/// table row with no interpreter), so it holds the stripe and runs on the
/// live receiver. A snapshot would copy the whole node to read one slot. A
/// form that can run user code (a Callable count) still takes the snapshot.
// Cost: O(1).
pub fn is_element_sample_read(method: &str) -> bool {
    matches!(method, "pick" | "roll" | "head" | "tail")
}

/// Whether `method` on a shared `Array`/`Hash` runs on the LIVE receiver
/// rather than on a [`shared_snapshot`] of it (ADR-0068 §20). Everything not
/// named here is a read that runs on the snapshot.
// Cost: O(1).
pub fn reads_live_receiver(method: &str) -> bool {
    is_container_mutator(method)
        || is_leaf_structure_read(method)
        || matches!(
            method,
            // Answer the receiver itself, so a snapshot would break identity
            // (raku: `@a.list === @a`, `%h.Hash === %h`). `.Map` on a Hash is
            // a copy in raku, but mutsu answers the receiver too, and its walk
            // holds the stripe (§19).
            "self"
                | "item"
                | "cache"
                | "eager"
                | "VAR"
                | "Hash"
                | "hash"
                | "Map"
                // Read no element at all: a copy would be pure cost.
                | "WHAT"
                | "WHICH"
                | "WHERE"
                | "WHO"
                | "HOW"
                | "WHY"
                | "defined"
                | "DEFINITE"
                | "isa"
                | "does"
                | "can"
                | "sink"
                | "of"
                | "default"
                | "dynamic"
                | "is-lazy"
                // Write through the receiver while running user code, so they
                // can neither hold the stripe nor run on a copy.
                | "BIND-POS"
                | "BIND-KEY"
                | "classify-list"
                | "categorize-list"
        )
}

/// The receiver a `method` call should run on: a [`shared_snapshot`] of
/// `container`, or `None` to run on `container` itself (ADR-0068 §16, §20).
///
/// `.map`/`.grep` on a non-shaped Array are exempt (#12484): their callback
/// rw-binds `$_` to the source element, so they must write back into the LIVE
/// container, which a snapshot cannot (ADR-0068 §16.1). They never walk the
/// live node with nothing held instead: `MapGrepItems::Live` reads it under the
/// stripe, and the pull's element promotion (`grep`) and write-back (`map`)
/// take the stripe around the in-place store, with no user code inside.
/// `.first` is exempt for the same reason: it answers the element's own
/// container (`my $x := @a.first(...)` binds into `@a`), and its chunked scan
/// (`find_first_match_chunked_with`) reads the length and promotes each chunk
/// under the stripe, then runs the matcher with nothing held.
///
/// `.flat`, `.skip` and `.iterator` hand out the elements' own containers in
/// the same way (`$_ = 1 for @a.flat`), read under the stripe; their forms that
/// walk the whole Array at once copy it first ([`read_operand`]). So do
/// `.deepmap`, `.duckmap` and `.nodemap`, which read as `.map` does, `.reduce`
/// and `.produce`, whose reducer may write to the elements, and `.lazy`, which reads an element
/// when it is asked for.
///
/// `.hyper`/`.race` on any Array are exempt too: the sequence keeps the Array
/// for the callbacks of its stages, which write into it. They copy the
/// elements out, and store the written ones back, under the stripe.
// Cost: O(1) when no snapshot is taken; `shared_snapshot`'s otherwise.
pub fn snapshot_read_receiver(method: &str, container: &Value) -> Option<Value> {
    if !multi_mutator_threads_live() {
        return None;
    }
    // On an Array these make a new hash of its elements; on a Hash they answer
    // the receiver.
    if matches!(method, "Hash" | "hash" | "Map") && matches!(container.view(), ValueView::Array(..))
    {
        return shared_snapshot(container);
    }
    if reads_live_receiver(method) {
        return None;
    }
    if matches!(
        method,
        "map"
            | "grep"
            | "first"
            | "flat"
            | "skip"
            | "iterator"
            | "deepmap"
            | "duckmap"
            | "nodemap"
            | "flatmap"
            | "reduce"
            | "produce"
            | "lazy"
    ) && matches!(container.view(), ValueView::Array(..))
    {
        return if crate::value::shaped_array::is_shaped_array(container) {
            sharing_snapshot(container)
        } else {
            None
        };
    }
    // The `List` of an `IterationBuffer` is a view of the buffer's storage, and
    // so is what its `Slip` and `Seq` read.
    if matches!(method, "List" | "Slip" | "Seq") && container.is_iteration_buffer_view() {
        return None;
    }
    if matches!(method, "hyper" | "race") && matches!(container.view(), ValueView::Array(..)) {
        return None;
    }
    // A renderer names a container that it is inside of already, so a copy
    // of one that holds itself must hold the copy.
    if matches!(method, "gist" | "raku" | "Str" | "Stringy" | "join" | "fmt") {
        return super::container_tree::rendered_copy(container, false)
            .or_else(|| shared_snapshot(container));
    }
    // The Pairs that a Hash is made of hold its elements' containers, whichever
    // method hands them out, and so do the answers of these on an Array.
    if matches!(container.view(), ValueView::Hash(_))
        || matches!(method, "minpairs" | "maxpairs" | "Capture")
    {
        return sharing_snapshot(container);
    }
    shared_snapshot(container)
}

/// A [`shared_snapshot`] whose elements are the containers of the elements of
/// `container`: a write to one is seen in both.
// Cost: O(n), n = elements, with a cell for each the first time.
fn sharing_snapshot(container: &Value) -> Option<Value> {
    shared_snapshot_after(container, || container.promote_elements())
}

/// A shallow copy of a shared `Hash`/`Array`, taken while holding the stripe,
/// for a method that must then run user code over it with nothing held
/// (ADR-0068 §16). `None` -- run on the original -- when no second mutator
/// thread exists, when this thread already holds a stripe, or when `container`
/// is no `Hash`/`Array`. The elements are cloned `Value`s, so an element that is
/// itself a shared container cell stays shared with the live container.
// Cost: O(n), n = elements, the shallow clone of the backing node.
pub fn shared_snapshot(container: &Value) -> Option<Value> {
    shared_snapshot_after(container, || ())
}

/// [`shared_snapshot`] of `container` as `prepare` leaves it: both run under
/// the one stripe, so no other thread changes the container in between.
/// `prepare` runs once whatever is answered. It must be a leaf: no user code.
// Cost: O(n), n = elements, plus `prepare`.
pub fn shared_snapshot_after(container: &Value, prepare: impl FnOnce()) -> Option<Value> {
    let structure = ContainerStructGuard::acquire_for(None, container);
    prepare();
    structure.as_ref()?;
    match container.view() {
        ValueView::Hash(map) => {
            let mut copy = HashData::clone(&map);
            copy.which_id.adopt(&map.which_id);
            copy.composition = map.composition.copy_for_clone();
            Some(hash_held_as(container, crate::gc::Gc::new(copy)))
        }
        ValueView::Array(items, kind) => {
            let mut copy = ArrayData::clone(&items);
            copy.which_id.adopt(&items.which_id);
            copy.row_view = items.row_view;
            copy.composition = items.composition.copy_for_clone();
            Some(array_held_as(container, crate::gc::Gc::new(copy), kind))
        }
        _ => None,
    }
}

/// `node` in the kind of handle `original` is: a raw `nqp` collection, an
/// `IterationBuffer`, or an Array of `kind`.
// Cost: O(1).
pub(super) fn array_held_as(
    original: &Value,
    node: crate::gc::Gc<ArrayData>,
    kind: crate::value::ArrayKind,
) -> Value {
    if original.is_iteration_buffer_view() {
        Value::iteration_buffer_view(node)
    } else if original.is_vm_array() {
        Value::vm_array_from_gc(node)
    } else {
        Value::array_with_kind(node, kind)
    }
}

/// [`array_held_as`] for a Hash.
// Cost: O(1).
pub(super) fn hash_held_as(original: &Value, node: crate::gc::Gc<HashData>) -> Value {
    if original.is_vm_hash() {
        Value::vm_hash_from_gc(node)
    } else {
        Value::hash_with_data_itemized(node, original.hash_is_itemized())
    }
}

/// The right side of a list assignment (`@a = @b`), which reads it in several
/// passes: a copy of its own of a shared Array ([`Value::aggregate_value_copy`],
/// a new container), else the value itself. One with elements still to come is
/// left alone.
// Cost: O(1) until a second mutator thread exists; then O(n) for an Array, n =
// elements, which the assignment copies anyway.
pub fn assigned_list(source: Value) -> Value {
    let copied = multi_mutator_threads_live()
        && matches!(source.view(), ValueView::Array(items, kind)
            if kind.is_real_array() && items.lazy_tail.is_none());
    if copied {
        source.aggregate_value_copy()
    } else {
        source
    }
}

/// An operand of a VM op that only READS a container and is already linear in
/// its size (`eqv`, the set operators, `Z`/`X`, a hyper or reduction
/// operand), made safe to walk with nothing held: a [`shared_snapshot`] of a
/// shared `Array`/`Hash` (also one held in a `Scalar`), else the operand
/// itself. The op may run user code over the elements (an element's own
/// `eqv`, a hyper's operator), so it cannot hold the stripe instead.
// Cost: O(1) until a second mutator thread exists; then `shared_snapshot`'s
// for an Array/Hash operand, which the op's own walk already matches.
pub fn read_operand(operand: Value) -> Value {
    if !multi_mutator_threads_live() {
        return operand;
    }
    if let ValueView::Scalar(inner) = operand.view() {
        return match shared_snapshot(inner) {
            Some(copy) => Value::scalar(copy),
            None => operand,
        };
    }
    shared_snapshot(&operand).unwrap_or(operand)
}

/// [`read_operand`] for an op that hands out the elements' containers (the rows
/// of `Z` and `X`). An Array with elements still to come is read where it is,
/// which reifies it.
// Cost: as `read_operand`, with a cell for each element the first time.
pub fn read_sharing_operand(operand: Value) -> Value {
    let lazy = || matches!(operand.view(), ValueView::Array(items, _) if items.lazy_tail.is_some());
    if !multi_mutator_threads_live() || lazy() {
        return operand;
    }
    sharing_snapshot(&operand).unwrap_or_else(|| read_operand(operand))
}

/// [`read_operand`] of both sides of a comparison. One container on both sides
/// stays one container: `@a ~~ @a` is true without a look at the elements,
/// which may be endless or unequal to themselves.
// Cost: as `read_operand`, once for a container met twice.
pub fn read_operands(left: Value, right: Value) -> (Value, Value) {
    if multi_mutator_threads_live()
        && crate::value::identity::same_aggregate_node(left.descalarize(), right.descalarize())
    {
        let read = read_operand(left);
        return (read.clone(), read);
    }
    (read_operand(left), read_operand(right))
}
