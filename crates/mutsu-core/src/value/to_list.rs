//! `value_to_list`: the list-context expansion of a value (`for`, list
//! assignment, `.list`). A pure function of the value, so it lives in `value`
//! (#10779); `runtime::utils` re-exports it.

use crate::value::to_list_range::generic_range_to_list;
use crate::value::{Value, ValueView};

/// Maximum number of elements when expanding an infinite range to a list.
pub const MAX_RANGE_EXPAND: i64 = 1_000_000;

/// Expand `val` to its list-context elements: an itemized value stays one
/// item, ranges/Seqs/hashes/QuantHashes/Bufs spill their elements.
pub fn value_to_list(val: &Value) -> Vec<Value> {
    match val.view() {
        ValueView::Array(_, kind) if kind.is_itemized() => vec![val.clone()],
        // A role mixin over a (non-itemized) list-ish value lists as the inner
        // value does. An itemized inner keeps one item — `for $x` where
        // `my $x = (1,2); $x does R` iterates once, like the plain itemized
        // scalar — and a scalar mixin stays one item with its mixin identity.
        // Iteration METHODS (`.map`/`.grep`) unwrap itemization separately via
        // `Interpreter::mixin_iteration_target`.
        ValueView::Mixin(inner, _)
            if matches!(
                inner.view(),
                ValueView::Array(_, kind) if !kind.is_itemized()
            ) || matches!(
                inner.view(),
                ValueView::Seq(_)
                    | ValueView::HyperSeq(_)
                    | ValueView::RaceSeq(_)
                    | ValueView::Slip(_)
                    | ValueView::LazyList(_)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..)
            ) || (matches!(inner.view(), ValueView::Hash(_)) && !inner.hash_is_itemized()) =>
        {
            value_to_list(inner)
        }
        // Iterating an array reads each slot the way `@a[$i]` does, so a hole
        // yields the container's `is default(...)` value (`items_with_default`).
        // The copy holds the node's stripe: another thread may be
        // restructuring a shared node (ADR-0068 §20).
        ValueView::Array(items, kind) => {
            let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, val);
            // A multi-dimensional shaped array iterates its leaves (#14248).
            if kind.is_shaped()
                && let Some(leaves) = crate::value::shaped_array::shaped_array_iteration_leaves(val)
            {
                return leaves;
            }
            items.items_with_default(kind).into_owned()
        }
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            items.to_vec()
        }
        ValueView::LazyList(ll) => ll.cache.lock().unwrap().clone().unwrap_or_default(),
        // `Capture.list` is its positional part (`Any.list` on a Capture), so
        // `\(1, 2).join(",")`, `.grep`, `.reverse`, `for \(1, 2)` see 1 and 2.
        ValueView::Capture { positional, .. } => positional.to_vec(),
        // An itemized hash (`item %h` / `$(%h)`) is a single list element and does
        // NOT flatten to its pairs (mirrors the itemized-Array arm above).
        ValueView::Hash(_) if val.hash_is_itemized() => vec![val.clone()],
        // Its Pairs, each holding the element's own container.
        ValueView::Hash(_) => val.hash_pairs().unwrap_or_default(),
        ValueView::Range(a, b) => {
            let end = b.min(a + MAX_RANGE_EXPAND);
            (a..=end).map(Value::int).collect()
        }
        ValueView::RangeExcl(a, b) => {
            let end = b.min(a + MAX_RANGE_EXPAND);
            (a..end).map(Value::int).collect()
        }
        ValueView::RangeExclStart(a, b) => {
            let start = a + 1;
            let end = b.min(start + MAX_RANGE_EXPAND);
            (start..=end).map(Value::int).collect()
        }
        ValueView::RangeExclBoth(a, b) => {
            let start = a + 1;
            let end = b.min(start + MAX_RANGE_EXPAND);
            (start..end).map(Value::int).collect()
        }
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => generic_range_to_list(val, start, end, excl_start, excl_end),
        ValueView::Set(items, mutable) => {
            let pair = weight_pair_maker(val, mutable);
            items
                .iter()
                .map(|s| pair(items.typed_key(s), Value::TRUE))
                .collect()
        }
        ValueView::Bag(items, mutable) => {
            let pair = weight_pair_maker(val, mutable);
            items
                .iter()
                .map(|(k, v)| pair(items.typed_key(k), Value::from_bigint(v.clone())))
                .collect()
        }
        ValueView::Mix(items, mutable) => {
            let pair = weight_pair_maker(val, mutable);
            items
                .iter()
                .map(|(k, v)| {
                    pair(
                        items.typed_key(k),
                        crate::value::mix_weight_to_value(v.clone()),
                    )
                })
                .collect()
        }
        ValueView::Slip(items) => items.to_vec(),
        // A Uni (and its NFC/NFD/NFKC/NFKD forms) does `Positional[uint32]`:
        // in list context it flattens to its codepoints, not to itself as one
        // scalar (`for $str.NFC { }` / `$str.NFC.map(&wcwidth)` iterate Ints).
        ValueView::Uni(u) => u
            .codepoints()
            .into_iter()
            .map(|c| Value::int(c as i64))
            .collect(),
        // An object of a list or hash class in a `$` container is one item, as
        // an itemized Array is.
        ValueView::Instance { .. } if val.instance_is_itemized() => vec![val.clone()],
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => {
            // A package Stash is Map-like in list context: iterate its symbol
            // table as key/value pairs. PseudoStashes use the same visible
            // `symbols` representation; their frame metadata remains hidden.
            if crate::value::types::is_stash_class_name(class_name.as_str()) {
                if let Some(ValueView::Hash(symbols)) = attributes
                    .as_map()
                    .get(crate::sym!("symbols"))
                    .map(Value::view)
                {
                    return symbols
                        .iter()
                        .map(|(key, value)| symbols.typed_pair(key, value.clone()))
                        .collect();
                }
                return Vec::new();
            }
            // A WalkList flattens to its candidate closures in list context, so
            // `my @cands = $x.WALK(...)` yields the per-level candidates.
            if class_name.as_str() == "WalkList"
                && let Some(items) = walk_list_candidates(&attributes)
            {
                return items;
            }
            // Backtrace is Positional: list context yields its frames
            // (`$!.backtrace.any`, `$bt>>.file`, `for $e.backtrace {...}`).
            if class_name.as_str() == "Backtrace"
                && let Some(frames) = attributes.as_map().get(crate::sym!("frames"))
            {
                return value_to_list(frames);
            }
            // Rakudo itemizes IO::Path::Parts in list context despite the type
            // doing Iterable; its explicit `.flat` method exposes the parts.
            if class_name.as_str() == "IO::Path::Parts" {
                return vec![val.clone()];
            }
            // Buf/Blob are Positional: list context yields the elements
            // (`$blob.rotor(3)`, `for $buf { }` iterate bytes, as in rakudo).
            if let Some(elems) = crate::value::value_buf::buf_elems(&attributes) {
                return elems;
            }
            // An `is Array` subclass instance is Positional: in list context it
            // flattens to its backing storage elements (`for @$vec { ... }`).
            if let Some(storage) = attributes.as_map().get(crate::symbol::wk::array_storage()) {
                return value_to_list(storage);
            }
            // An `is Hash`/`is Map` subclass instance is Associative: in list
            // context it flattens to its backing storage's pairs (`$h.list`,
            // `for $h { ... }`), mirroring the Array/List arm above.
            if let Some(storage) = attributes.as_map().get(crate::symbol::wk::hash_storage()) {
                return value_to_list(storage);
            }
            vec![val.clone()]
        }
        // Nil is a single scalar item in list context (e.g. `for Nil { }` does
        // one iteration); it is not an empty list. Fall through to the scalar arm.
        _ => vec![val.clone()],
    }
}

/// Extract the candidate closures from a `WalkList` instance's attributes,
/// honoring its `reversed` flag. Returns `None` if the attributes are not
/// shaped like a WalkList.
pub fn walk_list_candidates(attributes: &crate::value::InstanceAttrs) -> Option<Vec<Value>> {
    let map = attributes.as_map();
    let Some(ValueView::Array(items, ..)) = map.get("candidates").map(Value::view) else {
        return None;
    };
    let mut cands = items.to_vec();
    if matches!(
        map.get("reversed").map(Value::view),
        Some(ValueView::Bool(true))
    ) {
        cands.reverse();
    }
    Some(cands)
}

/// The `(key, value)` entries of a `Stash`/`PseudoStash`, each value left as
/// the symbol's own container (a root `our $x` is published as its shared
/// cell), so `.kv` / `.values` hand out writable containers as rakudo's do.
/// Empty for anything that is not a stash.
// Cost: O(n), n = symbols in the stash.
pub fn stash_symbol_entries(value: &Value) -> Vec<(Value, Value)> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
    else {
        return Vec::new();
    };
    if !crate::value::types::is_stash_class_name(class_name.as_str()) {
        return Vec::new();
    }
    match attributes
        .as_map()
        .get(crate::sym!("symbols"))
        .map(Value::view)
    {
        Some(ValueView::Hash(symbols)) => symbols
            .iter()
            .map(|(key, value)| (symbols.typed_key(key), value.clone()))
            .collect(),
        _ => Vec::new(),
    }
}

/// Makes the pairs that a QuantHash lists as. A pair of a mutable one
/// (`BagHash`, `MixHash`, `SetHash`) writes its weight through `.value`, as
/// those of `.pairs` do.
// Cost: O(1), and O(1) for each pair made.
fn weight_pair_maker(quanthash: &Value, mutable: bool) -> impl Fn(Value, Value) -> Value {
    // A weight is stored in the QuantHash itself, so a container of our own
    // reaches it as well as the variable's.
    let source = mutable.then(|| {
        Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            quanthash.clone(),
        )))
    });
    move |key, weight| match &source {
        Some(source) => Value::quanthash_weight_pair(key, weight, source.clone()),
        None => crate::value::quanthash_keys::quanthash_typed_pair(key, weight),
    }
}
