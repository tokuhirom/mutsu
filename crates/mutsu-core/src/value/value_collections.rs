use super::*;

impl ArrayKind {
    /// True for `Array`, `ItemArray`, `Shaped`, and `Lazy` (the `[...]` constructor or shaped declaration).
    pub fn is_real_array(self) -> bool {
        matches!(
            self,
            ArrayKind::Array
                | ArrayKind::ItemArray
                | ArrayKind::Shaped
                | ArrayKind::ItemShaped
                | ArrayKind::Lazy
        )
    }

    /// True for `List` and `ItemList` — the IMMUTABLE list kinds, whose
    /// elements are plain values rather than `Scalar` containers. The
    /// complement of [`Self::is_real_array`].
    pub fn is_immutable_list(self) -> bool {
        matches!(self, ArrayKind::List | ArrayKind::ItemList)
    }

    /// True for lazy arrays backed by an infinite source.
    pub fn is_lazy(self) -> bool {
        matches!(self, ArrayKind::Lazy)
    }

    /// True for `Shaped` and `ItemShaped`: an array of fixed dimensions.
    // Cost: O(1).
    pub fn is_shaped(self) -> bool {
        matches!(self, ArrayKind::Shaped | ArrayKind::ItemShaped)
    }

    /// True for `ItemList`, `ItemArray` and `ItemShaped` (Scalar-wrapped).
    pub fn is_itemized(self) -> bool {
        matches!(
            self,
            ArrayKind::ItemList | ArrayKind::ItemArray | ArrayKind::ItemShaped
        )
    }

    /// Wrap in a Scalar container (`.item`).
    pub fn itemize(self) -> Self {
        match self {
            ArrayKind::List => ArrayKind::ItemList,
            ArrayKind::Array => ArrayKind::ItemArray,
            ArrayKind::Shaped => ArrayKind::ItemShaped,
            other => other,
        }
    }

    /// Remove Scalar wrapper (decontainerize).
    /// Strips itemization only: `ItemArray → Array`, `ItemList → List`,
    /// `ItemShaped → Shaped`.
    /// Non-itemized kinds are unchanged: `Array → Array`, `List → List`.
    pub fn decontainerize(self) -> Self {
        match self {
            ArrayKind::ItemArray => ArrayKind::Array,
            ArrayKind::ItemList => ArrayKind::List,
            ArrayKind::ItemShaped => ArrayKind::Shaped,
            other => other,
        }
    }
}

impl HashData {
    pub fn new(map: ValueMap) -> Self {
        HashData {
            map,
            which_id: crate::value::which_id::WhichId::default(),
            value_type: None,
            key_type: None,
            declared_type: None,
            original_keys: None,
            default: None,
            descriptor_name: None,
            bare_values: false,
            storage_cells: false,
            pseudo_stash_6e: false,
            snapshot_version: Default::default(),
            composition: Default::default(),
        }
    }

    /// Whether any container metadata is attached (type or object-hash keys).
    pub fn has_meta(&self) -> bool {
        self.has_type_meta() || self.original_keys.is_some()
    }

    /// Adopt `src`'s entire state while keeping this node's `.WHICH` identity
    /// and role composition. The hash twin of [`ArrayData::adopt_state_from`].
    pub fn adopt_state_from(&mut self, src: &HashData) {
        let identity = std::mem::take(&mut self.which_id);
        let composition = std::mem::take(&mut self.composition);
        drop(self.refill(src.clone()));
        self.which_id = identity;
        // The same object keeps the role `does` gave it (ADR-20967).
        self.composition = composition;
    }

    /// Whether container *type* metadata (element/key/declared type) is attached.
    /// This is the authoritative replacement for the `hash_type_metadata` side
    /// table: a freshly-built hash literal has `false` here, so it can never
    /// inherit a stale typed-hash entry via Arc-pointer reuse.
    pub fn has_type_meta(&self) -> bool {
        self.value_type.is_some() || self.key_type.is_some() || self.declared_type.is_some()
    }

    /// Clear all container *type* metadata (used when re-tagging in place).
    pub fn clear_type_meta(&mut self) {
        self.value_type = None;
        self.key_type = None;
        self.declared_type = None;
    }

    /// Whether some entry of a bare-valued hash is a container of its own: a
    /// `*%o` keeps the ones the caller passed.
    // Cost: O(n), n = entries.
    pub fn holds_container(&self) -> bool {
        self.map
            .values()
            .any(|value| value.is_container_ref() && !value.is_immutable_element())
    }

    /// Whether reading this hash's entries should yield typed (original) keys
    /// rather than plain `Str` keys. Only object hashes (`my %h{KeyType}`,
    /// marked by `key_type`) and hashes coerced from a Set/Bag/Mix (tagged with
    /// the `__mutsu_setty_origin` marker) preserve typed keys. A *plain* hash
    /// always reports `Str` keys even if construction speculatively recorded a
    /// typed key (e.g. the `Int` 1 from `my %h = 1..6`), because Raku hash keys
    /// are always stringified.
    pub fn has_typed_keys(&self) -> bool {
        self.original_keys.as_ref().is_some_and(|orig| {
            !orig.is_empty()
                && (self.key_type.is_some() || orig.contains_key("__mutsu_setty_origin"))
        })
    }

    /// Get the original (typed) key Value for a stored string key. For object
    /// hashes (`my %h{Int}`) the stored key is a `.WHICH` string (e.g.
    /// `"Int|1"`); this returns the real key object (`Int(1)`). Plain hashes
    /// report a `Str`. Mirrors `BagData::typed_key`. Honors [`Self::has_typed_keys`]:
    /// a plain hash's speculative `original_keys` is ignored.
    pub fn typed_key(&self, str_key: &str) -> Value {
        if self.has_typed_keys()
            && let Some(ref orig) = self.original_keys
            && let Some(v) = orig.get(str_key)
        {
            return v.clone();
        }
        Value::str(str_key.to_string())
    }

    /// Make an object hash (`my %h{Any}`) a plain one, whose entries lie under
    /// the text of their keys, as an assignment to a `my %h` leaves them.
    // Cost: O(1) for a plain hash, O(n) for an object hash, n = entries.
    pub fn key_by_text(&mut self) {
        if self.key_type.take().is_none() {
            return;
        }
        let keys = self.original_keys.take().unwrap_or_default();
        let entries = std::mem::take(&mut self.map);
        for (which, value) in entries {
            let text = match keys.get(which.as_str()) {
                Some(key) => Value::hash_key_encode(key),
                None => which.to_string(),
            };
            self.map.insert(text, value);
        }
    }

    /// Build a `Pair` for a hash entry `(str_key, value)`, honoring object-hash
    /// typed keys. ADR-0021: hash iteration is a data source, not a call site,
    /// so the result is always the positional flavour (`Value::ValuePair`) —
    /// for a plain string key too, not just object-hash typed keys. The value
    /// is decontainerized: a hash element is stored as a
    /// `ContainerRef` cell, but the pair must carry the inner value (matching a
    /// `%h<k>` read and `.values`) — otherwise iterating a hash as pairs leaks
    /// the cell and `+`/`.elems` on the pair value misbehave (the cell counts as
    /// a single scalar item). See t/bind-hash-value-pairs.t.
    pub fn typed_pair(&self, str_key: &str, value: Value) -> Value {
        let value = value.deref_container();
        Value::value_pair(self.typed_key(str_key), value)
    }

    /// [`Self::typed_pair`] for an entry of a hash that holds bare values,
    /// where a container is one the program put there: the Pair keeps it.
    // Cost: O(k), k = key bytes.
    pub fn held_pair(&self, str_key: &str, value: Value) -> Value {
        Value::value_pair(self.typed_key(str_key), value.without_readonly_cell())
    }
}

impl std::ops::Deref for HashData {
    type Target = ValueMap;
    fn deref(&self) -> &ValueMap {
        &self.map
    }
}

impl std::ops::DerefMut for HashData {
    fn deref_mut(&mut self) -> &mut ValueMap {
        &mut self.map
    }
}

impl From<ValueMap> for HashData {
    fn from(map: ValueMap) -> Self {
        HashData::new(map)
    }
}

/// Hash equality ignores container metadata — only the key/value map matters
/// (preserves the prior `Arc<HashMap>` PartialEq semantics).
impl PartialEq for HashData {
    fn eq(&self, other: &Self) -> bool {
        self.map == other.map
    }
}

impl ArrayData {
    pub fn new(items: Vec<Value>) -> Self {
        ArrayData {
            items,
            head: 0,
            which_id: crate::value::which_id::WhichId::default(),
            native: None,
            value_type: None,
            key_type: None,
            declared_type: None,
            default: None,
            shape: None,
            initialized: None,
            descriptor_name: None,
            nqp_elem: NqpElemKind::Object,
            bound_slice: false,
            row_view: false,
            quanthash_listing: false,
            reified: ReifiedKind::IterationBuffer,
            bare_slots: std::sync::atomic::AtomicBool::new(false),
            snapshot_version: std::sync::OnceLock::new(),
            lazy_tail: None,
            composition: Default::default(),
        }
    }

    /// Whether elements still come from an unreified lazy source after the
    /// reified prefix (ADR-19760). Such an array is lazy, as rakudo's
    /// `Array.is-lazy` reports, and its length is unknown.
    // Cost: O(1).
    #[inline]
    pub fn is_lazy(&self) -> bool {
        self.lazy_tail.as_ref().is_some_and(|tail| !tail.done)
    }

    /// Whether this array had a lazy tail that is now exhausted: it is
    /// eager, whatever `Lazy` kind a handle to it still carries (ADR-19760).
    // Cost: O(1).
    #[inline]
    pub fn lazy_tail_done(&self) -> bool {
        self.lazy_tail.as_ref().is_some_and(|tail| tail.done)
    }

    /// The lazy tail this array has once the elements of an array with the tail
    /// `src_tail` are stored into it. An array that loses its own tail keeps the mark of an ended one, so
    /// that a handle which still says `Lazy` reads as the eager array it is.
    // Cost: O(1).
    pub fn tail_after_store(&self, src_tail: Option<Box<LazyTail>>) -> Option<Box<LazyTail>> {
        src_tail.or_else(|| {
            self.lazy_tail.as_ref().map(|_| {
                Box::new(LazyTail {
                    source: Value::NIL,
                    pulled: 0,
                    done: true,
                    name: None,
                })
            })
        })
    }

    /// The kind a handle that says `kind` has now. The word keeps what the
    /// array was when the handle was made; the node knows whether a lazy
    /// source still feeds it. An exhausted tail leaves an eager `Array`
    /// (ADR-19760), and an endless list stored through one holder of the array
    /// makes every other holder's array lazy (#23822).
    // Cost: O(1).
    #[inline]
    pub fn held_kind(&self, kind: ArrayKind) -> ArrayKind {
        match kind {
            ArrayKind::Array | ArrayKind::ItemArray if self.is_lazy() => ArrayKind::Lazy,
            ArrayKind::Lazy if self.lazy_tail_done() => ArrayKind::Array,
            _ => kind,
        }
    }

    /// Whether container *type* metadata (element/key/declared type) is attached.
    pub fn has_type_meta(&self) -> bool {
        self.value_type.is_some() || self.key_type.is_some() || self.declared_type.is_some()
    }

    /// Whether this array has been promoted to ADR-0015/ADR-0030 native
    /// storage, so `items` is only a seed and every read has to go through
    /// [`ArrayData::items`]'s sync chokepoint. Read by the `@a[$i]` fast path
    /// (#8308), which reads the element vector directly and must not.
    pub fn has_native_backing(&self) -> bool {
        self.native.is_some()
    }

    /// Adopt `src`'s entire state while keeping this node's `.WHICH` identity.
    ///
    /// This is the "same container, new contents" half of a Raku list
    /// assignment (`@!items = LIST`): the array object survives, so every alias
    /// of it observes the store. `which_id` is the one field deliberately not
    /// taken from `src` -- it *is* the identity being preserved, and cloning an
    /// `ArrayData` mints a fresh one. `composition` stays with it: the role
    /// `does` gave this object survives the assignment (ADR-20967).
    pub fn adopt_state_from(&mut self, src: &ArrayData) {
        let identity = std::mem::take(&mut self.which_id);
        let composition = std::mem::take(&mut self.composition);
        drop(self.refill(src.clone()));
        self.which_id = identity;
        // The same object keeps the role `does` gave it (ADR-20967).
        self.composition = composition;
    }

    /// Borrow the element vector through the representation chokepoint.
    ///
    /// `#[inline]`: one branch over two field reads, on the call path of every
    /// positional argument list. Left to the heuristics it fell out of line
    /// whenever an unrelated change grew a caller, costing the call itself
    /// (bench-tak: ~16M Ir, ~0.9%).
    // Cost: O(1) for a boxed array; a native one syncs its boxed view first.
    #[inline]
    pub fn items(&self) -> &[Value] {
        match &self.native {
            None => &self.items[self.head..],
            Some(nb) => nb.sync_and_borrow(&self.items),
        }
    }

    /// Mutably borrow the element vector through the representation chokepoint.
    ///
    /// Handing out the raw `Vec` means the dead prefix a `shift`/`unshift`
    /// left behind has to be compacted away first, so this is for rare
    /// whole-vector rewrites. Hot mutators have head-aware counterparts that
    /// never compact: [`ArrayData::live_mut`] for overwrites, `push`/`extend`/
    /// `pop`/`insert`/`remove`/`resize`/`truncate`/`drain`,
    /// [`ArrayData::prepend_values`] and [`ArrayData::splice_live`].
    // Cost: O(1) when no front head offset is pending; otherwise O(e), e = live
    // elements (`compact_head` drains the dead prefix).
    pub(in crate::value) fn items_mut(&mut self) -> &mut Vec<Value> {
        // Sync first: if native-side code wrote the buffer since the last
        // read, `items` is stale. Marking dirty without syncing would make
        // the next sync encode that stale cache back over the native bytes,
        // silently discarding the native write.
        if let Some(nb) = &mut self.native {
            nb.sync_into_seed_mut(&mut self.items);
        }
        self.compact_head();
        &mut self.items
    }

    /// Promote a numeric `array[T]` to the shared native payload node.
    pub fn promote_native_storage(&mut self, elem_type: &str) {
        // A shaped array stores row arrays at this level. Native storage is
        // promoted per flat numeric array only; encoding a row object as a
        // scalar would destroy the shape (and its nested values).
        self.compact_head();
        if self
            .items
            .iter()
            .any(|value| matches!(value.view(), crate::value::ValueView::Array(..)))
        {
            return;
        }
        if self.native.is_none()
            && let Some(node) =
                crate::value::value_buf::make_native_array_storage(elem_type, &self.items)
        {
            let snapshot = node.bytes.to_vec();
            self.native = Some(super::NativeBacking::new(node, snapshot));
        }
    }

    pub fn native_storage_address(&self) -> Option<usize> {
        self.native
            .as_ref()
            .map(|nb| nb.node().bytes.as_ptr() as usize)
    }

    pub fn native_storage_node(&self) -> Option<crate::gc::Gc<BufData>> {
        self.native.as_ref().map(|nb| nb.node().clone())
    }

    /// Test-only: the decode-cache generation count, for the pruning probe
    /// in `native_cache_shapes`.
    #[cfg(test)]
    pub fn native_generation_count(&self) -> Option<usize> {
        self.native.as_ref().map(|nb| nb.generation_count())
    }

    /// Detach the native payload when a caller is about to replace or reshape
    /// the boxed element vector.  The vector is authoritative for such a
    /// reconstruction; retaining the old payload would let the next accessor
    /// decode stale values back over the new elements.
    pub fn clear_native_storage(&mut self) {
        self.native = None;
    }

    pub fn native_repr_body_address(&self) -> Option<usize> {
        self.native.as_ref().map(|nb| {
            let node = nb.node();
            node.body.address(node)
        })
    }

    /// Move all elements out through the representation chokepoint.
    pub fn take_items(&mut self) -> Vec<Value> {
        if let Some(nb) = &mut self.native {
            nb.sync_into_seed_readonly(&mut self.items);
        }
        self.compact_head();
        std::mem::take(&mut self.items)
    }

    /// Consume the array data and return its elements.
    pub fn into_items(mut self) -> Vec<Value> {
        if let Some(nb) = &mut self.native {
            nb.sync_into_seed_readonly(&mut self.items);
        }
        self.compact_head();
        self.items
    }
}

/// Field-wise clone, except that the copy carries only the live elements:
/// [`ArrayData::shift_front`]'s dead prefix is not worth duplicating.
impl Clone for ArrayData {
    fn clone(&self) -> Self {
        ArrayData {
            items: self.items[self.head..].to_vec(),
            head: 0,
            which_id: self.which_id.clone(),
            native: self.native.clone(),
            value_type: self.value_type.clone(),
            key_type: self.key_type.clone(),
            declared_type: self.declared_type.clone(),
            default: self.default.clone(),
            shape: self.shape.clone(),
            initialized: self.initialized.clone(),
            descriptor_name: self.descriptor_name.clone(),
            nqp_elem: self.nqp_elem,
            // A clone is a new container, not the binding's: never inherit.
            bound_slice: false,
            // A clone is a new array, not a view of a shaped array's row.
            row_view: false,
            quanthash_listing: self.quanthash_listing,
            // A clone is the same kind of storage (`nqp::clone` of an
            // `IterationBuffer` is an `IterationBuffer`, ADR-12700 §6).
            reified: self.reified,
            // ... holding the same kind of elements.
            bare_slots: std::sync::atomic::AtomicBool::new(
                self.bare_slots.load(std::sync::atomic::Ordering::Relaxed),
            ),
            // A clone is a new node: no snapshot was taken of it yet.
            snapshot_version: std::sync::OnceLock::new(),
            // The copy reifies from the same source on its own count; the
            // source's cache keeps what either has pulled.
            lazy_tail: self.lazy_tail.clone(),
            // A clone is a new object: it never inherits a role `does` put on
            // this node (ADR-20967; `NodeComposition::clone` is empty).
            composition: self.composition.clone(),
        }
    }
}

impl std::ops::Deref for ArrayData {
    type Target = [Value];
    fn deref(&self) -> &[Value] {
        self.items()
    }
}

impl From<Vec<Value>> for ArrayData {
    fn from(items: Vec<Value>) -> Self {
        ArrayData::new(items)
    }
}

/// Array equality ignores container metadata — only the elements matter
/// (preserves the prior `Arc<Vec<Value>>` PartialEq semantics).
impl PartialEq for ArrayData {
    fn eq(&self, other: &Self) -> bool {
        self.items[self.head..] == other.items[other.head..]
    }
}

impl FromIterator<Value> for ArrayData {
    fn from_iter<I: IntoIterator<Item = Value>>(iter: I) -> Self {
        ArrayData::new(iter.into_iter().collect())
    }
}

impl<'a> IntoIterator for &'a ArrayData {
    type Item = &'a Value;
    type IntoIter = std::slice::Iter<'a, Value>;
    fn into_iter(self) -> Self::IntoIter {
        self.items[self.head..].iter()
    }
}

impl Value {
    /// A fresh `Array` whose elements all still come from the lazy `source`
    /// (ADR-19760 D3): no reified prefix, and the tail at the source's start.
    /// Its kind is `ArrayKind::Lazy`, which has no dispatch shape, so every
    /// lane that answers a plain `Array` without the lazy step declines it.
    // Cost: O(1).
    pub fn lazy_tailed_array(source: Value) -> Value {
        let mut data = ArrayData::new(Vec::new());
        data.lazy_tail = Some(Box::new(LazyTail {
            source,
            pulled: 0,
            done: false,
            name: None,
        }));
        Value::array_with_kind(crate::gc::Gc::new(data), ArrayKind::Lazy)
    }

    /// [`Self::lazy_tailed_array`] over the lazy list `list`.
    // Cost: O(1).
    pub fn lazy_tailed_array_of(list: crate::value::LazyList) -> Value {
        Self::lazy_tailed_array(Value::lazy_list(crate::gc::Gc::new(list)))
    }
}
