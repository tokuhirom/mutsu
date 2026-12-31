//! Pure `.iterator` instance construction for plain (non-`Seq`, non-`Iterator`)
//! receivers (`Range`/`Set`/`Bag`/`Mix`/`List`/`Array`/...). Builds an
//! `Iterator` Instance wrapping the receiver's materialized items plus a zero
//! index (and `is_lazy` / `known_count` flags) — or, for a lazy receiver, an
//! empty prefix plus the `lazy_source` it is pulled from on demand — carrying
//! no interpreter state
//! (env / registry / type metadata). The single authoritative implementation
//! shared by the bytecode VM's native dispatch and the tree-walking interpreter
//! fallback (1 operation = 1 implementation).
//!
//! `Seq` (consumed-state tracking + `squish` env mutation) and an already-built
//! `Iterator` Instance are handled by the caller, not here.
//!
//! Spec: <https://docs.raku.org/routine/iterator>

use std::collections::HashMap;

use crate::value::{Value, ValueView};

/// The attribute of an `Iterator` that holds the Array it iterates.
const LIVE_ARRAY_ATTR: &str = "__mutsu_live_array";

/// The containers of the elements that the Array under an iterator gained
/// after the first `held`, which the iterator has already.
// Cost: O(k), k = the elements added.
pub(crate) fn iterator_live_tail(attrs: &crate::value::AttrMap, held: usize) -> Vec<Value> {
    let Some(array) = attrs.get(crate::sym!("__mutsu_live_array")) else {
        return Vec::new();
    };
    let len = match array.view() {
        ValueView::Array(items, _) => {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
            items.len()
        }
        _ => 0,
    };
    (held..len)
        .filter_map(|i| array.array_slot_ref(i, true))
        .collect()
}

/// The elements of a Buf/Blob receiver, or `None` when it is not one.
fn blob_elements(target: &Value) -> Option<Vec<Value>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !crate::runtime::utils::is_native_elems_class(class_name.as_str()) {
        return None;
    }
    Some(crate::value::value_buf::buf_elems_or_empty(&attributes))
}

/// Build the `Iterator` instance for a `.iterator` call on a plain receiver.
/// Mirrors the pure tail of `Interpreter::dispatch_iterator_method`.
///
/// Cost: O(1) for a lazy receiver (nothing is reified); O(n) otherwise,
/// n = the receiver's elements.
pub(crate) fn build_iterator_instance(target: &Value) -> Value {
    let lazy = crate::builtins::methods_0arg::is_value_lazy(target);
    // A lazy list with a known logical element count (`42 xx 10**9`, `42 xx ∞`)
    // carries that count so `.count-only` can report it without materializing —
    // the cached `items` are only a bounded prefix.
    let known_count = match target.view() {
        ValueView::LazyList(ll) => ll.elems_count.clone(),
        _ => None,
    };
    // A lazy source is pulled on demand rather than materialized here: the
    // instance starts with an empty prefix and keeps the source as
    // `lazy_source`, which the protocol methods top up from as far as each call
    // needs (`Interpreter::iterator_topup_from_lazy_source`). An unbounded Range
    // is pulled through its `.succ`-stepping LazyList, so `(1..*).iterator` and
    // `("a"..*).iterator` are O(1) to build and never hit a reification cap
    // (#10782).
    // A list pulled from a channel, a supply or a handle waits for its values,
    // so it is no more read here than a lazy one, though `.is-lazy` is False.
    let on_demand = lazy || matches!(target.view(), ValueView::LazyList(ll) if ll.is_cat_pull());
    let pull_source = if on_demand {
        match target.view() {
            ValueView::LazyList(_) => Some(target.clone()),
            _ => crate::runtime::unbounded_range::lazy_list(target)
                .map(|ll| Value::lazy_list(crate::gc::Gc::new(ll))),
        }
    } else {
        None
    };
    let mut live = false;
    let items = if pull_source.is_some() {
        Vec::new()
    } else if crate::runtime::utils::is_shaped_array(target) {
        crate::runtime::utils::shaped_array_leaves(target)
    } else if let Some(cells) = crate::runtime::Interpreter::array_element_cells(target) {
        // A real mutable Array's iterator yields its element CONTAINERS, as
        // rakudo's `ReifiedArrayIterator` does: `for` over a class whose
        // `iterator` is `@!x.iterator` aliases `@!x`'s elements, and
        // `my $x := @a.iterator.pull-one; $x = 5` writes `@a[0]` (#10350).
        // The same promotion `@a.values` hands out (ADR-0036 slice 3).
        live = true;
        cells
    } else if let ValueView::Array(arr, kind) = target.view()
        && kind.is_itemized()
    {
        // `.iterator` on an ITEMIZED array (`$[1,2,3].iterator`) still iterates
        // the array's elements — itemization only prevents flattening in list
        // context, which `value_to_list` below models by returning the array as
        // one opaque item (that made `pull-one` yield the whole array once;
        // Text::CSV's `CSV::Diag.iterator` returns `$[...].iterator`).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        arr.iter().cloned().collect()
    } else if let Some(bytes) = blob_elements(target) {
        // A Buf/Blob is an Instance holding its elements in a `bytes` attribute,
        // so `value_to_list` would see one opaque object. It iterates its elements
        // (`for Buf.new(1,2,3) { }` yields 1, 2, 3), so the iterator does too.
        bytes
    } else {
        // `target` is the RECEIVER of `.iterator`, and a method call
        // decontainerizes its invocant, so the receiver's own itemization (a
        // `$`-held / element-stored Hash's flag, a `Scalar` wrapper) must not
        // make it one opaque item: `my $s = {a => 1}; $s.iterator.pull-one` is
        // the Pair `:a(1)`, not the whole Hash. `value_to_list` answers "does
        // this flatten as an ELEMENT of another container" (ADR-0040), which is
        // a different question; the receiver-decomposition twin answers this one.
        crate::runtime::utils::value_to_list_for_receiver(
            &crate::value::container_read::read_operand(target.clone()),
        )
    };
    let mut attrs = HashMap::new();
    attrs.insert("items".to_string(), Value::array(items));
    attrs.insert("index".to_string(), Value::int(0));
    // `my $i = @a.iterator; @a.push(3)`: the elements added later are read
    // from the Array (`iterator_live_tail`).
    if live {
        attrs.insert(
            LIVE_ARRAY_ATTR.to_string(),
            target.clone().deitemize_element(),
        );
    }
    if on_demand {
        // The iterator's own `is-lazy` (which a `Seq` built from it reports)
        // asks its source: a gather is pulled on demand here but is not
        // `is-lazy` in Rakudo (Grammar::Extractor's `gather`-backed
        // `iterator`).
        let genuinely_lazy = match target.view() {
            ValueView::LazyList(ll) => ll.is_genuinely_lazy(),
            _ => true,
        };
        if genuinely_lazy {
            attrs.insert("is_lazy".to_string(), Value::TRUE);
        }
        if let Some(source) = pull_source {
            attrs.insert("lazy_source".to_string(), source);
        }
    }
    if let Some(count) = known_count {
        attrs.insert("known_count".to_string(), count);
    }
    // Rakudo's `Hash.iterator` is not a `PredictiveIterator` (the elements are
    // produced on demand from the hash's buckets); a list, array, range or
    // buffer iterator is.
    if matches!(target.view(), ValueView::Hash(..)) {
        attrs.insert(
            crate::value::NOT_PREDICTIVE_ITERATOR_ATTR.to_string(),
            Value::TRUE,
        );
    }
    // A non-empty Range iterates an increasing sequence; a `gather` is not
    // reproducible (`is-deterministic` is `False`).
    let non_empty_range = match target.view() {
        ValueView::Range(a, b) => a <= b,
        ValueView::RangeExcl(a, b) => a < b,
        ValueView::RangeExclStart(a, b) => a < b,
        ValueView::RangeExclBoth(a, b) => a + 1 < b,
        // Single characters are counted up (`"a".."c"`); longer texts
        // (`"1".."10"`) come from a list.
        ValueView::GenericRange { start, end, .. } => {
            let longer = |end: &Value| matches!(end.view(), ValueView::Str(text) if text.chars().nth(1).is_some());
            !attrs_items_empty(&attrs) && !longer(start) && !longer(end)
        }
        // `(1..*).lazy`: the range's `.succ` stepping list, or the identity
        // index pipe `Range.lazy` builds over it.
        ValueView::LazyList(ll) => {
            matches!(ll.sequence_spec, Some(crate::value::SequenceSpec::Succ))
                || ll.lazy_pipe.as_ref().is_some_and(|pipe| {
                    let spec = pipe.lock().unwrap_or_else(|e| e.into_inner());
                    matches!(
                        spec.index_transform,
                        Some(crate::value::IndexTransform::Identity)
                    ) && matches!(
                        spec.source.view(),
                        ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                    )
                })
        }
        _ => false,
    };
    if non_empty_range {
        attrs.insert(
            crate::value::MONOTONIC_ITERATOR_ATTR.to_string(),
            Value::TRUE,
        );
    }
    if let ValueView::Seq(body) = target.view()
        && body.is_nondeterministic()
    {
        attrs.insert(
            crate::value::NONDETERMINISTIC_ITERATOR_ATTR.to_string(),
            Value::TRUE,
        );
    }
    if let ValueView::LazyList(ll) = target.view()
        && ll.env.get("__mutsu_lazylist_from_gather").is_some()
        && !reads_an_array(&ll)
    {
        attrs.insert(
            crate::value::NONDETERMINISTIC_ITERATOR_ATTR.to_string(),
            Value::TRUE,
        );
    }
    Value::make_instance(crate::sym!("Iterator"), attrs)
}

/// Whether `list` is the `.lazy` of an Array, whose elements come out the same
/// each time.
// Cost: O(1), one lock.
fn reads_an_array(list: &crate::value::LazyList) -> bool {
    list.lazy_pipe.as_ref().is_some_and(|pipe| {
        let spec = pipe.lock().unwrap_or_else(|e| e.into_inner());
        matches!(
            spec.index_transform,
            Some(crate::value::IndexTransform::Identity)
        ) && matches!(spec.source.view(), ValueView::Array(..))
    })
}

/// Whether the iterator under construction has no cached element and no lazy
/// source to pull one from.
fn attrs_items_empty(attrs: &HashMap<String, Value>) -> bool {
    !attrs.contains_key("lazy_source")
        && matches!(
            attrs.get("items").map(Value::view),
            Some(ValueView::Array(items, ..)) if items.is_empty()
        )
}
