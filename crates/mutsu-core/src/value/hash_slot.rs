//! Hash element promotion: turning a hash's stored leaf into a first-class
//! `ContainerRef` cell that a binding can alias (Phase 2 Stage 1, ADR-0045).
//!
//! [`Value::hash_slot_ref`] promotes one element by key;
//! [`Value::hash_element_cells`] promotes every element in one pass over the
//! map, for the container-aware `.values`/`.kv`/`.pairs` producers. Both share
//! [`promote_leaf`], so a cell minted either way is indistinguishable.

use super::*;

/// The per-hash facts every promoted cell carries: the value constraint of a
/// typed hash, the name of the container the cell is an element of, and the
/// hash's `is default(...)` (what a `Nil` store through the cell decays to).
struct PromotionTag {
    value_type: Option<String>,
    owner: String,
    default: Option<Value>,
}

impl PromotionTag {
    fn of(data: &HashData) -> Self {
        // See `array_slot_ref` for why the owner name comes from the container
        // descriptor, with the bare sigil as the fallback.
        let owner = data
            .descriptor_name
            .as_deref()
            .filter(|n| n.starts_with('%'))
            .unwrap_or("%")
            .to_string();
        PromotionTag {
            value_type: data.value_type.clone(),
            owner,
            default: data.default.as_deref().cloned(),
        }
    }
}

/// Promote the stored leaf `elem` to a shared cell in place and return the
/// cell, or return the existing cell when it already is one.
// Cost: O(1).
fn promote_leaf(elem: &mut Value, tag: &PromotionTag) -> Value {
    // An already-promoted element hands out its own word. An element that
    // shares an Array or a Hash (`%h<a> = @a`) has no cell of its own yet: see
    // `array_slot_ref`.
    if elem.is_container_ref() && !elem.is_element_share_word() {
        return elem.clone();
    }
    // Build the cell from a copy and publish it with ONE store below: a
    // `mem::replace(elem, Nil)` left a window in which a lock-free reader on
    // another thread (`@a[1;1]` beside a `cas(@a[1;1], ..)`) saw `Nil` in
    // the slot (#17781).
    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(elem.clone()));
    // A typed hash's value constraint rides on the promoted cell (see
    // `array_slot_ref`), named after the bare sigil until the binding site
    // names the container (`retag_element_owner`).
    if let Some(tc) = tag.value_type.as_deref() {
        crate::value::register_element_constraint(&cell, tc, &tag.owner);
    }
    if let Some(def) = &tag.default {
        cell.set_default(def.clone());
    }
    // Named after the owning hash (`my $z := %k<a>; $z.VAR.name` is `%k`),
    // ahead of the bind naming the cell after the alias (#19157).
    if tag.owner.len() > 1 {
        cell.name_once(crate::symbol::Symbol::intern(&tag.owner));
    }
    *elem = Value::ContainerRef(cell.clone());
    Value::ContainerRef(cell)
}

impl Value {
    /// Bind to hash element `key`, promoting it to a first-class container
    /// (Phase 2 Stage 1) — the hash analogue of [`array_slot_ref`](crate::value::Value::array_slot_ref). An existing
    /// *scalar* leaf is replaced in place with a shared `ContainerRef` cell
    /// (reusing one if already present), and that same cell is returned so the
    /// binding aliases the element by **cell identity**, surviving COW clones of
    /// any enclosing container on a later write (the staleness that the old
    /// `HashEntryRef` back-reference suffers for deep `%h<a><b>` paths).
    ///
    /// An existing *container* leaf (Array/Hash) is an intermediate level of a
    /// deeper path (`%h<a><b>`, `%h<a>[1]`); it keeps the old `HashEntryRef` so
    /// the deeper traversal resolves through the shared inner Arc and the
    /// eventual leaf promotion lands in the physical map the entry points to.
    /// A *missing* key stays lazy (no entry created) — promotion is deferred to
    /// the first write (a `HashEntryRef` token carries the path until then).
    ///
    /// Reads decontainerize at the single chokepoint (`resolve_hash_entry`);
    /// writes go through `hash_insert_through` (Stage 0).
    // Cost: O(k) expected, k = key length (one hash probe).
    pub fn hash_slot_ref(&self, key: &str, terminal: bool) -> Option<Value> {
        let ValueView::Hash(arc) = self.view() else {
            return None;
        };
        // A concurrent insert rehashes the map under the node's stripe
        // (ADR-0068); the promotion below is a leaf write, so take it too.
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
        // SAFETY: aliased in-place mutation of a shared container; see
        // `gc_contents_mut`. No borrow into the map is live across the write.
        let data = unsafe { crate::value::gc_contents_mut(&arc) };
        let tag = PromotionTag::of(data);
        let Some(elem) = data.map.get_mut(key) else {
            return Some(Value::from_repr(ValueRepr::HashEntryRef {
                root: crate::value::EntryRoot::Hash(arc.clone()),
                path: vec![crate::value::EntryStep::Key(key.to_string())],
                eager: false,
            }));
        };
        if !terminal
            && !elem.is_container_ref()
            && matches!(elem.view(), ValueView::Array(..) | ValueView::Hash(..))
        {
            // Intermediate container: return the element value itself — it
            // shares the inner Arc, so the eventual leaf promotion by the next
            // index op lands in the physical map the entry points to (Stage 2:
            // no `HashEntryRef` back-reference needed).
            return Some(elem.clone());
        }
        if !terminal && elem.is_container_ref() {
            return Some(elem.clone());
        }
        Some(promote_leaf(elem, &tag))
    }

    /// Promote every value of this hash to its element cell once and mark the
    /// hash, so `nqp::atkey` can tell a value left in its cell from one
    /// `nqp::bindkey` replaced with a bare value (#15106).
    // Cost: O(n), n = number of elements, once per hash.
    pub fn promote_storage_cells(&self) {
        if self.hash_element_cells(|_, _| ()).is_some()
            && let ValueView::Hash(arc) = self.view()
        {
            // SAFETY: aliased in-place flag write; see `gc_contents_mut`.
            unsafe { crate::value::gc_contents_mut(&arc) }.storage_cells = true;
        }
    }

    /// Every element of this hash promoted to its own cell, in the map's
    /// iteration order (the order `keys()` yields), each passed with its key
    /// to `f` — the bulk form of `hash_slot_ref(key, true)` for every key.
    ///
    /// One pass over the map: no key is copied, re-hashed or re-probed, and
    /// the per-hash constraint and owner name are computed once rather than per
    /// element. `f` must not touch this hash (the map is mutably borrowed while
    /// it runs). `None` on a non-hash.
    // Cost: O(n), n = number of elements (at most one cell allocation each,
    // none for an already-promoted element), plus one stripe lock when a
    // second mutator thread exists.
    pub fn hash_element_cells<T>(&self, mut f: impl FnMut(&str, Value) -> T) -> Option<Vec<T>> {
        let ValueView::Hash(arc) = self.view() else {
            return None;
        };
        // Another thread can insert into a shared hash (`has %!h` written by
        // `start` blocks) while this walks it: hold the container's stripe,
        // as its writers do, for the pass (#22040). A no-op until a second
        // mutator thread exists, and when this thread already holds a stripe.
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
        // SAFETY: aliased in-place mutation of a shared container; see
        // `gc_contents_mut`. Promotion replaces values in place and never
        // changes the map's structure, and the stripe above keeps other
        // threads' writers out, so the iteration is undisturbed.
        let data = unsafe { crate::value::gc_contents_mut(&arc) };
        let tag = PromotionTag::of(data);
        Some(
            data.map
                .iter_mut()
                .map(|(k, elem)| f(k, promote_leaf(elem, &tag)))
                .collect(),
        )
    }

    /// Give every element of this Array or Hash the container that a method
    /// hands out for it. A List, a `Map`, a native array and the rows of a
    /// shaped one have none.
    // Cost: O(n), n = elements, at most one cell allocation each.
    pub(super) fn promote_elements(&self) {
        match self.view() {
            ValueView::Array(data, kind)
                if kind.is_real_array()
                    && data.native_storage_node().is_none()
                    && data.shape.as_ref().is_none_or(|shape| shape.len() < 2) =>
            {
                for index in 0..data.len() {
                    self.array_slot_ref(index, true);
                }
            }
            ValueView::Hash(data)
                if data.declared_type.as_deref() != Some("Map") && !data.bare_values =>
            {
                self.hash_element_cells(|_, _| ());
            }
            _ => {}
        }
    }

    /// The Pairs of this hash as `Any`'s list methods (`.sort`, `.head`,
    /// `.min`, `my @p = %h`) hand them out: each holds the element's own
    /// container, so a later `%h<k> = v` shows in the Pair (#25471). An
    /// immutable `Map` and a bare-valued hash make no containers: their Pairs
    /// hold what the entries are, which is a container in `Map.new((a => $x))`. `None` on a non-hash.
    // Cost: O(e + k), e = entries (at most one cell allocation each), k =
    // total key bytes.
    pub fn hash_pairs(&self) -> Option<Vec<Value>> {
        let ValueView::Hash(data) = self.view() else {
            return None;
        };
        if data.declared_type.as_deref() == Some("Map") || data.bare_values {
            let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
            return Some(
                data.iter()
                    .map(|(k, v)| data.held_pair(k, v.clone()))
                    .collect(),
            );
        }
        let cells = self.hash_element_cells(|key, cell| (key.to_string(), cell))?;
        Some(
            cells
                .into_iter()
                .map(|(key, cell)| Value::value_pair(data.typed_key(&key), cell))
                .collect(),
        )
    }

    /// The Pair of one entry of this hash, as [`Self::hash_pairs`] builds it.
    /// `None` on a non-hash and for a missing key.
    // Cost: O(k), k = key bytes.
    pub fn hash_pair_at(&self, key: &str) -> Option<Value> {
        let ValueView::Hash(data) = self.view() else {
            return None;
        };
        if data.declared_type.as_deref() == Some("Map") || data.bare_values {
            return Some(data.held_pair(key, data.get(key)?.clone()));
        }
        let cell = self.hash_slot_ref(key, true)?;
        cell.is_container_ref()
            .then(|| Value::value_pair(data.typed_key(key), cell))
    }
}
