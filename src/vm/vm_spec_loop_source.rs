//! What the loops of a compiled body run over (`vm_spec_body_loop`): the
//! items of a source, and what a loop's parameter gets of each.

use super::vm_spec_map_key::{MapVerb, by_key, plain_key};
use super::*;

impl Interpreter {
    /// The keys `for %h.keys` runs over, as the built-in `Map.keys` hands
    /// them to the frame's loop: a plain Hash (no composed role, no typed
    /// keys) whose `keys` no user changed (no `^find_method`, no wrap, no
    /// override). `None` for anything else.
    // Cost: O(k), k = keys.
    pub(super) fn spec_loop_keys(&mut self, hash: &Value) -> Option<Vec<Value>> {
        let ValueView::Hash(map) = hash.view() else {
            return None;
        };
        if map.composition.is_composed() || map.has_typed_keys() {
            return None;
        }
        if self.types.wrap_chains_may_reach(hash)
            || self.native_lever_a_user_override_sym(hash, crate::sym!("keys"))
        {
            return None;
        }
        // Another thread may be growing the map under the walk (ADR-0068).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, hash);
        Some(crate::value::list_gen_mappy::mappy_snapshot(hash, false))
    }

    /// The keys `for %h.keys.sort` runs over: those of [`Self::spec_loop_keys`]
    /// as the built-in `sort` orders them, which no user changed.
    // Cost: O(k log k) comparisons, k = keys.
    pub(super) fn spec_loop_sorted_keys(&mut self, hash: &Value) -> Option<Vec<Value>> {
        let keys = self.spec_loop_keys(hash)?;
        // Of strings only: ordering them runs no code.
        if !keys.iter().all(|k| matches!(k.view(), ValueView::Str(_))) {
            return None;
        }
        let keys = Value::seq(keys);
        if self.types.wrap_chains_may_reach(&keys)
            || self.native_lever_a_user_override_sym(&keys, crate::sym!("sort"))
        {
            return None;
        }
        let sorted = self.dispatch_sort_method(keys, Vec::new()).ok()?;
        match sorted.view() {
            ValueView::Seq(items) => Some(items.to_vec()),
            ValueView::Array(items, _) => Some(items.to_vec()),
            _ => None,
        }
    }

    /// The values `for @l.reverse` and `for @l.kv` run over, first to last,
    /// as the built-in `method` hands them to the frame's loop: an Array's
    /// element containers, read when their iteration comes (a store the body
    /// makes is seen), or a List's plain values. A plain source, no hole, and
    /// a `method` no user changed; `None` for anything else.
    // Cost: O(k), k = items.
    pub(super) fn spec_loop_values(&mut self, list: &Value, method: Symbol) -> Option<Vec<Value>> {
        let ValueView::Array(items, kind) = list.view() else {
            return None;
        };
        if !plain_array_node(&items, kind, list) {
            return None;
        }
        if self.types.wrap_chains_may_reach(list)
            || self.native_lever_a_user_override_sym(list, method)
        {
            return None;
        }
        // Another thread may be restructuring the Array (ADR-0068).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, list);
        if let Some(cells) = Self::array_element_cells(list) {
            return Some(cells);
        }
        if kind.is_real_array() || !items.iter().all(plain_loop_item) {
            return None;
        }
        Some(items.to_vec())
    }

    /// The elements `for @l.sort` runs over: those of [`Self::spec_loop_values`]
    /// ordered by the numbers or strings they hold, which runs no code.
    // Cost: O(k log k), k = items.
    pub(super) fn spec_loop_sorted(&mut self, list: &Value) -> Option<Vec<Value>> {
        let items = self.spec_loop_values(list, crate::sym!("sort"))?;
        let keys: Vec<Value> = items.iter().map(Value::deref_container).collect();
        keys.iter().all(plain_key).then_some(())?;
        by_key(MapVerb::Sort, keys, items)
    }

    /// The values `for %h.values` runs over, or the keys and values of
    /// `for %h.kv` in turn: the Hash's element containers, as for
    /// [`Self::spec_loop_values`]. `None` for a Hash without any (a Map), one
    /// with typed keys, and a `method` a user changed.
    // Cost: O(k), k = entries.
    pub(super) fn spec_loop_entries(&mut self, hash: &Value, method: Symbol) -> Option<Vec<Value>> {
        let ValueView::Hash(map) = hash.view() else {
            return None;
        };
        if map.composition.is_composed()
            || map.has_typed_keys()
            || self.types.wrap_chains_may_reach(hash)
            || self.native_lever_a_user_override_sym(hash, method)
        {
            return None;
        }
        let entries = self.hash_element_producer(hash, method.as_str())?;
        Some(entries.as_list_items()?.to_vec())
    }
}

/// Eager, unshaped, with no composed role.
// Cost: O(1).
pub(super) fn plain_array_node(
    items: &crate::value::ArrayData,
    kind: ArrayKind,
    list: &Value,
) -> bool {
    !kind.is_lazy()
        && !items.is_lazy()
        && !crate::value::shaped_array::is_shaped_array(list)
        && !items.composition.is_composed()
}

/// Whether `list` is an eager, unshaped Array or List with no composed role.
// Cost: O(1).
pub(super) fn is_plain_array(list: &Value) -> bool {
    matches!(list.view(), ValueView::Array(items, kind) if plain_array_node(&items, kind, list))
}

/// Whether `for @l` reads `list` in place, one element per iteration.
// Cost: O(1).
pub(super) fn plain_array_source(list: &Value) -> bool {
    let ValueView::Array(items, kind) = list.view() else {
        return false;
    };
    plain_array_node(&items, kind, list) && Interpreter::for_source_reads_in_place(list)
}

/// What a loop's parameter over an array's elements gets from `item`: a
/// `$v` its value, an Array or Hash itemized; an `@v` the element's Array.
/// `None` for a value the parameter would not hold as it is.
// Cost: O(1).
pub(super) fn array_item(item: &Value, at_sigil: bool) -> Option<Value> {
    let v = if item.is_container_ref() {
        item.deref_container()
    } else {
        item.clone()
    };
    if !at_sigil && plain_loop_item(&v) {
        return Some(v);
    }
    match v.view() {
        ValueView::Array(items, kind) if plain_array_node(&items, kind, &v) => {}
        ValueView::Hash(map) if !at_sigil && !map.composition.is_composed() => {}
        _ => return None,
    }
    Some(if at_sigil {
        v.deitemize_for_sigil_bind()
    } else {
        Interpreter::itemize_scalar_store_value(v)
    })
}

/// Whether a loop's `$v` parameter can hold `v` as it is.
// Cost: O(1).
pub(super) fn plain_loop_item(v: &Value) -> bool {
    (v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) && !v.is_nil()
}

/// What a loop's `$v` parameter gets from `item`, reading an element's
/// container now; `None` for a value it would not hold as it is.
// Cost: O(1).
pub(super) fn loop_item(item: &Value) -> Option<Value> {
    if item.is_container_ref() {
        let v = item.deref_container();
        return plain_loop_item(&v).then_some(v);
    }
    Some(item.clone())
}
