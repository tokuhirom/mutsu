use crate::value::{RuntimeError, Value, ValueView};

/// Append `value`, one element of a list being flattened, to `out`, descending
/// at most `depth` more levels (`None`: all of them).
///
/// An itemized list stays one element unless `hammer` is set, and so does
/// every element of an `Array` (`in_array`), which lives in a Scalar.
// Cost: O(t), t = elements reached within `depth` levels.
fn flatten_with_depth(
    value: &Value,
    depth: Option<usize>,
    out: &mut Vec<Value>,
    hammer: bool,
    in_array: bool,
) {
    use crate::value::render_guard;
    // A list inside itself has no last level: the walk stops, and
    // `flatten_target` raises the overflow.
    if render_guard::overflow_pending()
        || render_guard::on_fresh_segment(
            || flatten_with_depth(value, depth, out, hammer, in_array),
            || (),
        )
        .is_some()
    {
        return;
    }
    // Array.Seq may carry an element's Scalar container (ADR-0045). `flat`
    // observes list values, including for `:hammer`, so do not let the cell
    // make an Array look itemized to the depth walker.
    if matches!(value.view(), ValueView::ContainerRef(_)) {
        return flatten_with_depth(&value.deref_container(), depth, out, hammer, in_array);
    }
    if in_array && (!hammer || depth == Some(0)) {
        return crate::builtins::flat_val(value, out, false);
    }
    if depth == Some(0) {
        out.push(value.clone());
        return;
    }
    if depth.is_none() && !hammer {
        return crate::builtins::flat_val(value, out, true);
    }
    let next = depth.map(|d| d - 1);
    match value.view() {
        ValueView::Array(items, kind) if hammer || !kind.is_itemized() => {
            for item in items.iter() {
                flatten_with_depth(item, next, out, hammer, kind.is_real_array());
            }
        }
        // A `Seq` element is a list value like a `List` one:
        // `(1..2).map(...)` results inside a list flatten one level per depth.
        ValueView::Seq(body)
            if hammer
                || !matches!(
                    body.view(),
                    crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
                ) =>
        {
            for item in body.iter() {
                flatten_with_depth(item, next, out, hammer, false);
            }
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            out.extend(crate::runtime::utils::value_to_list(value));
        }
        // Its pairs; a Pair is no list, so no deeper level reaches into one.
        ValueView::Hash(map) if hammer || !value.hash_is_itemized() => {
            for (key, item) in map.iter() {
                out.push(map.typed_pair(key, item.clone()));
            }
        }
        _ => out.push(value.clone()),
    }
}

/// `target.flat(depth, :hammer)`; `None` flattens every level.
// Cost: O(t), t = elements reached within `depth` levels.
pub(crate) fn flatten_target(
    target: &Value,
    depth: Option<usize>,
    hammer: bool,
) -> Result<Value, RuntimeError> {
    let mut flat = Vec::new();
    if let Some(items) = target.as_list_items() {
        let in_array = matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array());
        for item in items.iter() {
            flatten_with_depth(item, depth, &mut flat, hammer, in_array);
        }
    } else {
        flatten_with_depth(target, depth, &mut flat, hammer, false);
    }
    crate::value::render_guard::check_render(Ok(Value::seq(flat)))
}
