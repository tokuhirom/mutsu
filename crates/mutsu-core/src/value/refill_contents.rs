//! A whole-contents store into an `Array` or a `Hash` (`@a = LIST`,
//! `@a>>.=succ`): the node stays and gets new contents.
//!
//! The store holds the node's stripe (ADR-0068). A read of what describes the
//! container, such as its element type, holds none: every type check would
//! have to take the lock for something that a store does not change. So the
//! store must not free it either. Replacing the whole struct freed the text of
//! the type name and put an equal one in its place, and a thread that was
//! copying the name read freed memory (#25382).

use super::{ArrayData, HashData, Value};

/// Store `new` in `slot` unless it is there already, and answer the one that
/// is left over.
// Cost: O(k), k = length of the text (or the dimensions).
fn settle<T: PartialEq>(slot: &mut Option<T>, new: Option<T>) -> Option<T> {
    if *slot == new {
        new
    } else {
        std::mem::replace(slot, new)
    }
}

/// [`settle`] for an `is default(...)`, which is the same one only when it is
/// the same value (`==` of two values could walk them).
// Cost: O(1).
fn settle_default(slot: &mut Option<Box<Value>>, new: Option<Box<Value>>) -> Option<Box<Value>> {
    let same = match (slot.as_deref(), new.as_deref()) {
        (Some(old), Some(new)) => old.nanbox_bits() == new.nanbox_bits(),
        (None, None) => true,
        _ => false,
    };
    if same {
        new
    } else {
        std::mem::replace(slot, new)
    }
}

impl ArrayData {
    /// Take over the contents `new` and answer the ones they replace. The
    /// type names, the default, the shape and the name stay where they are in
    /// memory when `new` has the same: another thread may be reading them.
    // Cost: O(k), k = length of the type names.
    pub fn refill(&mut self, mut new: ArrayData) -> ArrayData {
        let value_type = settle(&mut self.value_type, new.value_type.take());
        let key_type = settle(&mut self.key_type, new.key_type.take());
        let declared_type = settle(&mut self.declared_type, new.declared_type.take());
        let default = settle_default(&mut self.default, new.default.take());
        let shape = settle(&mut self.shape, new.shape.take());
        let descriptor_name = settle(&mut self.descriptor_name, new.descriptor_name.take());
        // Every field is named, so that a new one has to be decided on.
        let ArrayData {
            items,
            head,
            which_id,
            native,
            value_type: _,
            key_type: _,
            declared_type: _,
            default: _,
            shape: _,
            initialized,
            descriptor_name: _,
            nqp_elem,
            bound_slice,
            row_view,
            quanthash_listing,
            reified,
            bare_slots,
            snapshot_version,
            lazy_tail,
            composition,
        } = new;
        use std::mem::replace;
        ArrayData {
            items: replace(&mut self.items, items),
            head: replace(&mut self.head, head),
            which_id: replace(&mut self.which_id, which_id),
            native: replace(&mut self.native, native),
            value_type,
            key_type,
            declared_type,
            default,
            shape,
            initialized: replace(&mut self.initialized, initialized),
            descriptor_name,
            nqp_elem: replace(&mut self.nqp_elem, nqp_elem),
            bound_slice: replace(&mut self.bound_slice, bound_slice),
            row_view: replace(&mut self.row_view, row_view),
            quanthash_listing: replace(&mut self.quanthash_listing, quanthash_listing),
            reified: replace(&mut self.reified, reified),
            bare_slots: replace(&mut self.bare_slots, bare_slots),
            snapshot_version: replace(&mut self.snapshot_version, snapshot_version),
            lazy_tail: replace(&mut self.lazy_tail, lazy_tail),
            composition: replace(&mut self.composition, composition),
        }
    }
}

impl HashData {
    /// The `Hash` twin of [`ArrayData::refill`].
    // Cost: O(k), k = length of the type names.
    pub fn refill(&mut self, mut new: HashData) -> HashData {
        let value_type = settle(&mut self.value_type, new.value_type.take());
        let key_type = settle(&mut self.key_type, new.key_type.take());
        let declared_type = settle(&mut self.declared_type, new.declared_type.take());
        let default = settle_default(&mut self.default, new.default.take());
        let descriptor_name = settle(&mut self.descriptor_name, new.descriptor_name.take());
        let HashData {
            map,
            which_id,
            value_type: _,
            key_type: _,
            declared_type: _,
            original_keys,
            default: _,
            descriptor_name: _,
            bare_values,
            storage_cells,
            pseudo_stash_6e,
            snapshot_version,
            composition,
        } = new;
        use std::mem::replace;
        HashData {
            map: replace(&mut self.map, map),
            which_id: replace(&mut self.which_id, which_id),
            value_type,
            key_type,
            declared_type,
            original_keys: replace(&mut self.original_keys, original_keys),
            default,
            descriptor_name,
            bare_values: replace(&mut self.bare_values, bare_values),
            storage_cells: replace(&mut self.storage_cells, storage_cells),
            pseudo_stash_6e: replace(&mut self.pseudo_stash_6e, pseudo_stash_6e),
            snapshot_version: replace(&mut self.snapshot_version, snapshot_version),
            composition: replace(&mut self.composition, composition),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text_at(text: &Option<String>) -> *const u8 {
        text.as_deref().map_or(std::ptr::null(), str::as_ptr)
    }

    #[test]
    fn a_refill_leaves_an_equal_type_name_where_it_is() {
        let typed = |n: i64| {
            let mut data = ArrayData::new(vec![Value::int(n)]);
            data.value_type = Some("int".to_string());
            data.declared_type = Some("array[int]".to_string());
            data
        };
        let mut data = typed(1);
        let (value_type, declared_type) = (text_at(&data.value_type), text_at(&data.declared_type));
        let old = data.refill(typed(2));
        assert_eq!(text_at(&data.value_type), value_type);
        assert_eq!(text_at(&data.declared_type), declared_type);
        assert_eq!(data.items()[0].nanbox_bits(), Value::int(2).nanbox_bits());
        assert_eq!(old.items()[0].nanbox_bits(), Value::int(1).nanbox_bits());
        assert_eq!(old.value_type.as_deref(), Some("int"));
    }

    #[test]
    fn a_refill_takes_over_another_type_name() {
        let mut data = HashData::default();
        data.value_type = Some("Int".to_string());
        let mut new = HashData::default();
        new.value_type = Some("Str".to_string());
        let old = data.refill(new);
        assert_eq!(data.value_type.as_deref(), Some("Str"));
        assert_eq!(old.value_type.as_deref(), Some("Int"));
    }
}
