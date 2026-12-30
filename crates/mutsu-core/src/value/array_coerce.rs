//! Coercing a finite value into a real `Array` (the list-assign / `.Array`
//! tail) and the element itemization every real `Array` carries. Pure, so it
//! lives in `value` (#10779); `runtime::utils::coerce_to_array` adds the
//! unbounded-range case (a lazy `@` array) in front of it.

use crate::value::quanthash_weights::{unlinked_listing, value_to_plain_list};
use crate::value::shaped_array::mark_shaped_array;
use crate::value::to_list::{value_to_list, walk_list_candidates};
use crate::value::{ArrayKind, Value, ValueView};

/// Maximum number of elements eagerly pre-populated when a genuinely
/// *infinite* i64 `Range` (`b == i64::MAX`, e.g. `^Inf`, `1..*`) is bound
/// into a `Lazy`-kind Array, a slurpy (`*@`) parameter, or the RHS/index set
/// of a slice assignment — the initial window materialized before further
/// elements are reified on demand. This must NEVER be applied to a *finite*
/// range: a finite range has a real, known bound and always expands to it in
/// full (see `todo/tickets/finite-range-assign-truncates-at-100k.md` — a
/// prior bug applied this cap unconditionally, silently truncating finite
/// assignments above 100k elements).
///
/// This single constant replaces what used to be three independent
/// same-valued literals (`coerce_to_array`'s `MAX_ARRAY_EXPAND`,
/// `assignment_rhs_values`/`slice_indices_from_index`'s
/// `MAX_ASSIGN_SLICE_EXPAND`, and `flatten_into_slurpy`'s
/// `MAX_SLURPY_RANGE_EXPAND`) — all three capped the exact same case
/// (an infinite i64 Range) with the same value, so keeping them as separate
/// numbers was a maintenance hazard, not a deliberate difference.
///
/// Deliberately NOT unified with `value::to_list::MAX_RANGE_EXPAND`: that constant
/// bounds a full, non-lazy, one-shot materialization (`.List`/`.Array`
/// coercion, `map`/`grep` over a range) where a larger allowance is
/// reasonable because the result is not retained as an on-demand `Lazy`
/// array.
pub const MAX_LAZY_RANGE_PREFIX: i64 = 100_000;

/// ADR-0040 slice 2 (the Array half): itemize every element of a
/// freshly-constructed REAL `Array`. A `List`/`Seq`/`Lazy` result is left
/// alone — a `List` literal's elements are *not* containers (§1.6), which is
/// what keeps `((1,2),(3,4))[0]` a bare `(1, 2)`.
///
/// Scan-then-rebuild-only-if-needed (§5.2): the scan is a cheap discriminant
/// test per element and the `Gc` keeps being shared whenever nothing needs
/// itemizing, so the common `my @a = @b` path costs a refcount bump exactly
/// as before. Once the whole construction surface itemizes, a re-assignment
/// of an already-itemized array is itself a no-op, so the rebuild is paid at
/// most once per aggregate, at the point it first enters a real container.
pub fn itemize_real_array_elements(mut value: Value) -> Value {
    let needs = match value.view() {
        ValueView::Array(
            items,
            ArrayKind::Array | ArrayKind::Shaped | ArrayKind::ItemShaped | ArrayKind::ItemArray,
        ) => items.iter().any(Value::needs_element_itemization),
        _ => false,
    };
    if !needs {
        return value;
    }
    value.with_array_mut(|items, _kind| {
        let data = crate::gc::Gc::make_mut(items);
        for item in data.live_mut() {
            if item.needs_element_itemization() {
                *item = item.clone().itemize_for_element_store();
            }
        }
    });
    value
}

/// `coerce_to_array` for a value
/// that is not an unbounded range: build the real `Array` and itemize its
/// elements.
pub fn coerce_finite_to_array(value: Value) -> Value {
    // A `$`-held Seq (`ItemSeq`/`ItemList` view) assigned to an `@` container
    // is one item, as an itemized Array is: `C.new(a => $seq)` fills `@.a`
    // with the Seq itself, not its elements (#18193). The destructuring
    // staging temp below does not take this arm: `my ($a, $b) = $seq`
    // iterates the Seq in Rakudo.
    if let ValueView::Seq(body) = value.view()
        && matches!(
            body.view(),
            crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
        )
    {
        return Value::real_array(vec![value.clone()]);
    }
    itemize_real_array_elements(coerce_to_array_inner(value))
}

/// [`coerce_finite_to_array`] without the element itemization, for the
/// list-destructuring staging temp (`my ($a, %h) = RHS`). That temp IS the
/// RHS list rather than a user `Array`, so it must neither add element
/// itemization nor remove the itemization its source produced (ADR-0079 §6,
/// ADR-0040 amendment 2026-10-03): a `List` literal's bare `%h` stays a plain
/// hash and flattens into a `%` target, while an `Array`'s element is a
/// `Scalar` holder and stays itemized, so `my ($y, %r) = @a` dies as in Rakudo.
pub fn coerce_finite_to_array_unitemized(value: Value) -> Value {
    coerce_to_array_inner(value)
}

fn coerce_to_array_inner(value: Value) -> Value {
    fn metadata_shape_for_items(
        items: &crate::gc::Gc<crate::value::ArrayData>,
    ) -> Option<Vec<usize>> {
        // A jagged array's shape (one with a `*` dimension, kept as `0`) is
        // not a fixed one: the array stays a growable Array (#19282).
        items
            .shape
            .as_deref()
            .filter(|shape| !shape.contains(&0))
            .map(<[usize]>::to_vec)
    }

    match value.view() {
        ValueView::Array(items, kind) => {
            // Assigning an array to an `@` variable snapshots element VALUES
            // (Raku `=` semantics). A `:=`-bound element is a shared
            // `ContainerRef` cell (Phase 2); decontainerize it on copy so a
            // later write through the bound source does not leak into the copy.
            // Only rebuild when a cell is actually present (common path keeps
            // sharing the Arc, so there is no per-assignment cost). Nil
            // elements are left alone here — this coercion is type-blind, and
            // the assignment sites convert them to the element default (Any,
            // or the typed default via coerce_typed_array_elements).
            let items = if items.iter().any(Value::is_container_ref) {
                let mut copy: crate::value::ArrayData =
                    items.iter().map(|v| v.deref_container()).collect();
                // The unreified tail comes along (ADR-19760).
                copy.lazy_tail = items.lazy_tail.clone();
                crate::gc::Gc::new(copy)
            } else if kind.is_immutable_list() && items.initialized.is_some() {
                // A `List`'s null slots (an `nqp::setelems` / `bindpos` past
                // the end of its buffer) iterate as `Mu`, and the Array the
                // list is assigned to stores those values: they are elements
                // there, not holes it would read as its own default (#20085).
                let mut copy: crate::value::ArrayData =
                    items.items_with_default(kind).iter().cloned().collect();
                copy.lazy_tail = items.lazy_tail.clone();
                crate::gc::Gc::new(copy)
            } else if let Some(pairs) = unlinked_listing(&value, items.as_slice()) {
                crate::gc::Gc::new(pairs.into_iter().collect())
            } else {
                items.clone()
            };
            if kind.is_itemized() {
                // Itemized arrays (from `$` scalar containers) are treated as
                // a single item when assigned to an `@` variable.
                Value::real_array(vec![Value::array_with_kind(items, kind)])
            } else if kind.is_shaped() {
                Value::array_with_kind(items, kind)
            } else if let Some(shape) = metadata_shape_for_items(&items) {
                let value = Value::array_with_kind(items, ArrayKind::Shaped);
                mark_shaped_array(&value, Some(&shape));
                value
            } else if items.is_lazy() {
                // A copy of a lazy-tailed array is lazy too (ADR-19760).
                Value::array_with_kind(items, ArrayKind::Lazy)
            } else {
                Value::array_with_kind(items, ArrayKind::Array)
            }
        }
        ValueView::Nil => Value::real_array(vec![Value::package(crate::symbol::wk::any())]),
        ValueView::Range(a, b) => {
            if b == i64::MAX {
                // Infinite range — mark as lazy, capped to
                // MAX_LAZY_RANGE_PREFIX (the array is reified on demand
                // from here; see ArrayKind::Lazy / force_lazy_list_vm_n).
                let end = b.min(a.saturating_add(MAX_LAZY_RANGE_PREFIX));
                Value::array_with_kind(
                    crate::gc::Gc::new((a..=end).map(Value::int).collect()),
                    ArrayKind::Lazy,
                )
            } else {
                // Finite range: no cap. The bound is real, so materialize it
                // in full (matches raku, which has no built-in size limit here).
                Value::real_array((a..=b).map(Value::int).collect())
            }
        }
        ValueView::RangeExcl(a, b) => {
            if b == i64::MAX {
                let end = b.min(a.saturating_add(MAX_LAZY_RANGE_PREFIX));
                Value::array_with_kind(
                    crate::gc::Gc::new((a..end).map(Value::int).collect()),
                    ArrayKind::Lazy,
                )
            } else {
                Value::real_array((a..b).map(Value::int).collect())
            }
        }
        ValueView::RangeExclStart(a, b) => {
            if b == i64::MAX {
                let end = b.min(a.saturating_add(MAX_LAZY_RANGE_PREFIX));
                Value::array_with_kind(
                    crate::gc::Gc::new((a + 1..=end).map(Value::int).collect()),
                    ArrayKind::Lazy,
                )
            } else {
                Value::real_array((a + 1..=b).map(Value::int).collect())
            }
        }
        ValueView::RangeExclBoth(a, b) => {
            if b == i64::MAX {
                let end = b.min(a.saturating_add(MAX_LAZY_RANGE_PREFIX));
                Value::array_with_kind(
                    crate::gc::Gc::new((a + 1..end).map(Value::int).collect()),
                    ArrayKind::Lazy,
                )
            } else {
                Value::real_array((a + 1..b).map(Value::int).collect())
            }
        }
        ValueView::GenericRange { start, end, .. }
            if matches!(start.as_ref().view(), ValueView::Str(_))
                && matches!(end.as_ref().view(), ValueView::Str(_)) =>
        {
            Value::real_array(value_to_list(&value))
        }
        ValueView::GenericRange { start, end, .. } => {
            // An infinite numeric range is a lazy list (it cannot be fully
            // materialized): mark the resulting array `Lazy` so native typed
            // arrays reject it (`X::Cannot::Lazy`) and `.elems` stays lazy. This
            // covers a right-infinite end (`0e0..Inf`), a `-Inf`/`NaN` start
            // (`-Inf..0e0`, `NaN..NaN`), and a `Whatever` start (`*..1`). An
            // empty range (start strictly past end, e.g. `Inf..0`) is finite.
            let start_f = match start.as_ref().view() {
                ValueView::Whatever | ValueView::HyperWhatever => f64::NEG_INFINITY,
                _ => start.to_f64(),
            };
            let end_f = match end.as_ref().view() {
                ValueView::Whatever | ValueView::HyperWhatever => f64::INFINITY,
                _ => end.to_f64(),
            };
            // Not infinite when the start strictly exceeds the end (empty
            // range), or is a NaN that the end is not. A NaN end is unordered
            // (`partial_cmp` is `None`), so such a range counts as infinite.
            let empty = matches!(
                start_f.partial_cmp(&end_f),
                Some(std::cmp::Ordering::Greater)
            ) || crate::value::flat::is_range_from_nan(&value);
            let infinite = (!start_f.is_finite() || !end_f.is_finite()) && !empty;
            if infinite {
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(value_to_list(&value))),
                    ArrayKind::Lazy,
                )
            } else {
                Value::real_array(value_to_list(&value))
            }
        }
        ValueView::Slip(_) | ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
            let mut items = value_to_plain_list(&value);
            // Like the `Array` arm: assigning to an `@` variable snapshots
            // element VALUES, so decontainerize any shared `ContainerRef` cells the
            // Seq carries (e.g. `my @g = @a.grep(...)`, whose Seq references @a's
            // rw slots) so a later write through the copy does not leak into the
            // source. Only the cells are rewritten, in place, and the list is
            // moved into the array rather than copied a second time. (Nil
            // elements are handled by the assignment sites, not here.)
            for v in items.iter_mut() {
                if matches!(v.view(), ValueView::ContainerRef(_)) {
                    *v = v.deref_container();
                }
            }
            let arc = crate::value::Value::array_arc(items);
            Value::array_with_kind(arc, ArrayKind::Array)
        }
        ValueView::LazyList(_) => value.clone(),
        // A role mixed into a list (`my @b = (1, 2, 3) but R`) is still that
        // list, so it flattens into the array's elements as the bare list
        // would. The mix-in is a new object, not the container it was made
        // from: `my @g = $[1, 2] but R` holds two elements, as in Rakudo.
        ValueView::Mixin(inner, _)
            if matches!(
                inner.view(),
                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
            ) =>
        {
            coerce_to_array_inner(crate::value::flat::deitemize_flat_operand(inner))
        }
        // A bare Hash assigned to an @-var flattens into its pairs
        // (`my @a = %h`). An *itemized* hash (`my $h = %(...); my @a = $h`)
        // stays a single element — `ItemizeVar` now tags it with the per-holder
        // per-holder Hash itemization flag rather than the old `Scalar(Hash)`
        // wrapper, so it must be handled here too (the `Scalar(inner)` arm below
        // covers the Set/Bag/Mix itemized forms, which still use the wrapper).
        ValueView::Hash(_) if !value.hash_is_itemized() => {
            Value::real_array(value.hash_pairs().unwrap_or_default())
        }
        ValueView::Hash(_) => Value::real_array(vec![value.clone()]),
        // A scalar holding a Hash/Set/Bag/Mix (itemized by `ItemizeVar` as
        // `Scalar(container)`) stays a single element, but unwrap the Scalar so
        // `@a[0]` is the bare container (preserving its `.gist`/`.raku`/type),
        // rather than an opaque `$(...)`-wrapped value.
        ValueView::Scalar(inner)
            if matches!(
                inner.view(),
                ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            ) =>
        {
            Value::real_array(vec![inner.clone()])
        }
        // Set/Bag/Mix assigned to an @-var flatten into their `key => weight`
        // pairs in list context, exactly like a Hash (Raku: `my @a = set(1,2,3)`
        // yields three `* => True` pairs, so `@a.elems == 3`). This mirrors
        // `value_to_list`. (Note: an array *literal* `[set(...)]` does NOT
        // flatten — that path is handled separately in `exec_make_array_op`.)
        // ADR-0021 I2: data-minted pairs default positional.
        // `value_to_list` restores each element's original key object (`typed_key`),
        // so `my @a = bag(1, 2)` holds `1 => 1`, not the internal `Int|1` key.
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            Value::real_array(value_to_plain_list(&value))
        }
        // A package Stash is Associative, so assigning it to an array
        // materializes its symbol table as key/value pairs rather than
        // retaining the Stash as one opaque instance.
        ValueView::Instance { class_name, .. }
            if crate::value::types::is_stash_class_name(class_name.as_str()) =>
        {
            Value::real_array(value_to_list(&value))
        }
        // An `is Hash` instance is the list of its pairs, as a Hash is (#23204).
        ValueView::Instance { .. } if value.instance_has_hash_storage() => {
            Value::real_array(value_to_list(&value))
        }
        // A WalkList assigned to an `@` variable flattens to its candidate
        // closures, so `my @cands = $x.WALK(...)` yields the per-level candidates.
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name.as_str() == "WalkList" => match walk_list_candidates(&attributes) {
            Some(cands) => Value::real_array(cands),
            None => Value::real_array(vec![value.clone()]),
        },
        _ => Value::real_array(vec![value.clone()]),
    }
}
