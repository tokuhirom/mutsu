use super::*;

/// Replace the elements of the Array node `dst` in place with those of `src`,
/// and with `with_holes` the record of which slots `src` never stored to.
///
/// Each node is read or written under its own stripe, one after the other
/// (ADR-0068). What the readers of the old contents need is handed to them, and
/// the old elements are dropped, with nothing held.
// Cost: O(e + n), e = old elements, n = new ones.
fn refill_array_node(
    dst: &crate::gc::Gc<ArrayData>,
    src: &crate::gc::Gc<ArrayData>,
    with_holes: bool,
) {
    use crate::value::container_lock::ContainerStructGuard;
    let structure_lock = |node: &crate::gc::Gc<ArrayData>| {
        ContainerStructGuard::acquire(crate::gc::Gc::as_ptr(node) as usize)
    };
    let (new_items, new_initialized, new_tail) = {
        let _structure = structure_lock(src);
        (
            src.items().to_vec(),
            with_holes.then(|| src.initialized.clone()),
            src.lazy_tail.clone(),
        )
    };
    let has_readers = crate::value::live_lists::has_readers(dst);
    let _old_items;
    let detached;
    {
        let _structure = structure_lock(dst);
        detached = has_readers.then(|| ArrayData::clone(dst));
        // SAFETY: aliased in-place mutation of a shared container; see
        // `gc_contents_mut`. No borrow into the items is live across the
        // replacement, and the stripe keeps the other threads out.
        let data = unsafe { crate::value::gc_contents_mut(dst) };
        // The old element vector is authoritative for the reconstruction; a
        // stale native payload would decode back over the new elements.
        data.clear_native_storage();
        _old_items = std::mem::replace(data.items_mut(), new_items);
        if let Some(initialized) = new_initialized {
            data.initialized = initialized;
        }
        data.lazy_tail = data.tail_after_store(new_tail);
    }
    if let Some(old) = detached {
        let old = Value::array_with_kind(crate::gc::Gc::new(old), crate::value::ArrayKind::Array);
        crate::value::live_lists::hand_over(dst, &old);
    }
}

impl Value {
    /// Write a value through a `HashEntryRef`, walk-creating the intermediate
    /// containers and inserting at the terminal slot (interior mutation).
    ///
    /// A token a bind left for an element that did not exist gets a container
    /// there: its holders read through a container only (`hash_entry_read`).
    // Cost: O(k), k = path length.
    pub fn hash_entry_write(&self, val: Value) {
        // The walk may replace the slot `self` was borrowed from.
        let deferred = matches!(self.view(), ValueView::HashEntryRef { eager: false, .. });
        let Some(terminal) = self.hash_entry_terminal() else {
            return;
        };
        terminal.insert(val);
        if deferred {
            terminal.promote();
        }
    }

    /// Push a value to an Array in-place using interior mutation.
    /// This allows shared references (Arc refcount > 1) to see the mutation,
    /// matching Raku's container semantics where all references share state.
    /// Safety: same assumptions as hash_autovivify — callers ensure no
    /// concurrent reads/writes to the same Arc.
    pub fn array_push_in_place(&self, val: Value) -> bool {
        if let ValueView::Array(arc, _) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the items is live across the push.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            data.items.push(val);
            true
        } else {
            false
        }
    }

    /// Write `val` into array element `idx` in place, through the shared `Gc`.
    ///
    /// The counterpart of [`array_push_in_place`](Self::array_push_in_place) for
    /// an *existing* slot. Every holder of the same container — an instance
    /// attribute slot, a closure capture, a `.clone`d object that shares the
    /// attribute's container — observes the write, because the container is the
    /// one canonical cell rather than a value that has to be rebound by name.
    /// When the slot already holds a `ContainerRef` cell the write goes
    /// *through* the cell (via [`assign_element_slot`](Self::assign_element_slot)),
    /// so a `:=` binding to that element sees it too.
    ///
    /// Returns `false` (writing nothing) when `self` is not an Array or `idx`
    /// is out of range.
    pub fn array_set_in_place(&self, idx: usize, val: Value) -> bool {
        if let ValueView::Array(arc, _) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the items is live across the write.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            let items = data.items_mut();
            if idx >= items.len() {
                return false;
            }
            Value::assign_element_slot(&mut items[idx], val);
            // A store fills a hole: the slot is present from now on.
            if let Some(tracked) = data.initialized.as_mut() {
                tracked.insert(idx);
            }
            true
        } else {
            false
        }
    }

    /// Whether this is an instance of a class that `is Hash`, kept over a
    /// backing hash.
    // Cost: O(1).
    pub fn instance_has_hash_storage(&self) -> bool {
        match self.view() {
            ValueView::Instance { attributes, .. } => {
                attributes.contains_key(crate::symbol::wk::hash_storage())
            }
            _ => false,
        }
    }

    /// A fresh `List` of `cells` marked as a `:=`-bound slice
    /// (`ArrayData::bound_slice`).
    // Cost: O(1) beyond moving `cells`.
    pub fn bound_slice_array(cells: Vec<Value>) -> Value {
        let mut data = ArrayData::new(cells);
        data.bound_slice = true;
        Value::array_with_kind(crate::gc::Gc::new(data), ArrayKind::List)
    }

    /// This array re-homed in a fresh container marked as a `:=`-bound slice
    /// (sharing its element cells), or `self` unchanged when it already is
    /// one or is not an Array. A copy rather than an in-place flag store: the
    /// value may be reachable from elsewhere, and its only consumer is the
    /// binding being made.
    // Cost: O(n), n = the array's elements (copied once per bind).
    pub fn with_bound_slice_flag(self) -> Value {
        match self.view() {
            ValueView::Array(arc, kind) if !arc.bound_slice => {
                let mut data = (**arc).clone();
                data.bound_slice = true;
                Value::array_with_kind(crate::gc::Gc::new(data), kind)
            }
            _ => self,
        }
    }

    /// Whether this value (seen through a container cell) is an array marked
    /// by [`Value::bound_slice_array`] or [`Value::with_bound_slice_flag`].
    // Cost: O(1).
    //
    // Every scalar store asks it of the slot it overwrites, so the two tag
    // probes are inline here and only a container's walk is a call (the
    // recursion kept the whole function out of line).
    #[inline]
    pub fn is_bound_slice(&self) -> bool {
        if let Some((data, kind)) = self.as_array() {
            // An item is what a `$` container holds (`my $r = f()`): the slice
            // was assigned there, not bound.
            data.bound_slice && !kind.is_itemized()
        } else if self.is_container_ref() {
            self.container_holds_bound_slice()
        } else {
            false
        }
    }

    /// [`Self::is_bound_slice`] of a `ContainerRef`'s content.
    // Cost: O(d), d = nesting depth of container cells.
    #[inline(never)]
    fn container_holds_bound_slice(&self) -> bool {
        // `deref_container`'s answer, read in place: the clone (and its
        // release) it made only to ask one flag cost ~190 instructions on
        // every store into a cell-holding slot (#7573).
        self.with_deref(|inner| {
            if inner.is_hash_entry_ref_value() {
                inner.hash_entry_read().is_bound_slice()
            } else {
                inner.is_bound_slice()
            }
        })
    }

    /// A copy of this `Array`/`Hash` that shares nothing with the original: a
    /// fresh `Gc` holding cloned data (elements, and the container's own
    /// metadata). `None` for anything that is not a real `Array`/`Hash`.
    ///
    /// Used where a value must become a container the receiver *owns* — an
    /// `@`/`%` attribute initialized from a supplied named argument, which in
    /// Raku gets its own container so later mutation through the attribute
    /// cannot reach the caller's array (`C.new(x => @src); $o.x.push(9)` leaves
    /// `@src` alone). The elements are the copy's own too
    /// ([`Value::own_element_containers`]).
    // Cost: O(e), e = elements.
    pub fn detached_container_copy(&self) -> Option<Value> {
        let copy = match self.view() {
            ValueView::Array(arc, kind) => Some(Value::array_with_kind(
                crate::gc::Gc::new((**arc).clone()),
                kind,
            )),
            ValueView::Hash(arc) => Some(Value::hash_with_data_itemized(
                crate::gc::Gc::new((**arc).clone()),
                self.hash_is_itemized(),
            )),
            _ => None,
        };
        copy.map(Value::own_element_containers)
    }

    /// A new array or hash of the same type that holds the values of this one,
    /// and none of its elements' containers. Any other value is itself.
    // Cost: O(e), e = elements.
    pub fn aggregate_value_copy(&self) -> Value {
        use crate::value::container_lock::ContainerStructGuard;
        // Another thread may restructure the node while it is copied
        // (ADR-0068).
        let structure = ContainerStructGuard::acquire_for(None, self);
        match self.view() {
            ValueView::Array(items, kind) => {
                let mut data = items.as_ref().clone();
                drop(structure);
                if data.items().iter().any(Value::names_container) {
                    let values = data
                        .items()
                        .iter()
                        .map(|item| match item.names_container() {
                            true => item.deref_container().itemize_for_element_store(),
                            false => item.clone(),
                        })
                        .collect();
                    *data.items_mut() = values;
                }
                Value::array_with_kind(crate::gc::Gc::new(data), kind)
            }
            ValueView::Hash(entries) => {
                let mut data = entries.as_ref().clone();
                drop(structure);
                for value in data.map.values_mut().filter(|v| v.names_container()) {
                    *value = value.deref_container().itemize_for_hash_element();
                }
                Value::hash_with_data(crate::gc::Gc::new(data))
            }
            _ => self.clone(),
        }
    }

    /// Give an `Array` or a `Hash` the values of its elements in place of the
    /// containers they are in, as an assignment to it does. What other threads
    /// add or replace meanwhile stays.
    // Cost: O(n), n = elements.
    pub fn renew_element_containers(&self) {
        use crate::value::container_lock::ContainerStructGuard;
        let boxed = |v: &Value| v.is_container_ref() && !v.is_proxy_value();
        // The values are read with no stripe held; the old containers are
        // dropped with none held, too.
        match self.view() {
            ValueView::Array(node, kind) if kind.is_real_array() => {
                let structure = ContainerStructGuard::acquire_for(None, self);
                // A native element has no container: what is bound to it names
                // the position, whose value an assignment replaces.
                if node.native_storage_node().is_some()
                    || node
                        .value_type
                        .as_deref()
                        .is_some_and(crate::native_types::is_native_array_element_type)
                {
                    return;
                }
                let old: Vec<(usize, Value)> = node
                    .items()
                    .iter()
                    .enumerate()
                    .filter(|(_, v)| boxed(v))
                    .map(|(i, v)| (i, v.clone()))
                    .collect();
                drop(structure);
                let new: Vec<Value> = old
                    .iter()
                    .map(|(_, cell)| cell.deref_container().itemize_for_element_store())
                    .collect();
                if old.is_empty() {
                    return;
                }
                let _structure = ContainerStructGuard::acquire_for(None, self);
                // SAFETY: aliased in-place mutation of a shared container; see
                // `gc_contents_mut`. No borrow into the items is live across
                // the writes, and the stripe keeps the other threads out.
                let items = unsafe { crate::value::gc_contents_mut(&node) }.items_mut();
                for ((i, cell), value) in old.iter().zip(new) {
                    if let Some(slot) = items.get_mut(*i).filter(|slot| slot.same_cell(cell)) {
                        *slot = value;
                    }
                }
            }
            ValueView::Hash(node) if !self.is_immutable_map() => {
                let structure = ContainerStructGuard::acquire_for(None, self);
                let old: Vec<(String, Value)> = node
                    .map
                    .iter()
                    .filter(|(_, v)| boxed(v))
                    .map(|(k, v)| (k.clone(), v.clone()))
                    .collect();
                drop(structure);
                let new: Vec<Value> = old
                    .iter()
                    .map(|(_, cell)| cell.deref_container().itemize_for_hash_element())
                    .collect();
                if old.is_empty() {
                    return;
                }
                let _structure = ContainerStructGuard::acquire_for(None, self);
                // SAFETY: as above.
                let map = &mut unsafe { crate::value::gc_contents_mut(&node) }.map;
                for ((key, cell), value) in old.iter().zip(new) {
                    if let Some(slot) = map.get_mut(key).filter(|slot| slot.same_cell(cell)) {
                        *slot = value;
                    }
                }
            }
            _ => {}
        }
    }

    /// Whether both are the same element container.
    // Cost: O(1).
    fn same_cell(&self, other: &Value) -> bool {
        match (self.view(), other.view()) {
            (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) => {
                crate::gc::Gc::ptr_eq(&a, &b)
            }
            _ => false,
        }
    }

    /// Replace the *contents* of an `Array`/`Hash` container in place with
    /// those of `src`, keeping this container's identity.
    ///
    /// This is what Raku's `@a = (…)` / `%h = (…)` means: a list assignment
    /// clears and refills the **existing** container rather than rebinding the
    /// name to a fresh one. mutsu's public-accessor assignment
    /// (`$obj.array-attr = (…)`) used to store a brand-new container in the
    /// attribute slot, which silently severed every share of the old one — most
    /// visibly the `Array`/`Hash` attributes that `Mu.clone` deliberately shares
    /// between the original and the clone.
    ///
    /// Container *metadata* (element/key type constraints, `is default`,
    /// declared type, descriptor name) belongs to the container being assigned
    /// into and is deliberately preserved; only the elements come from `src`.
    /// Returns `false` when the two values are not the same container kind, in
    /// which case the caller must fall back to replacing the slot.
    pub fn replace_container_contents(&self, src: &Value) -> bool {
        self.note_vivified();
        match (self.view(), src.view()) {
            (ValueView::Array(dst_arc, _), ValueView::Array(src_items, _)) => {
                if crate::gc::Gc::ptr_eq(&dst_arc, &src_items) {
                    return true;
                }
                // The source's holes (slots an out-of-range store skipped) stay
                // holes in the destination: `$obj.d[2] = 1` goes through a
                // rebuilt array stored back here, and `$obj.d[1]:exists` must
                // stay False, as for `@a[2] = 1` (#17778).
                refill_array_node(&dst_arc, &src_items, true);
                true
            }
            (ValueView::Hash(dst_arc), ValueView::Hash(src_map)) => {
                if crate::gc::Gc::ptr_eq(&dst_arc, &src_map) {
                    return true;
                }
                // Another thread may restructure the source, too.
                let source_lock =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, src);
                let mut new_map = src_map.map.clone();
                let new_original_keys = src_map.original_keys.clone();
                drop(source_lock);
                // The elements are assigned, so the destination does not share
                // the source's cells.
                for value in new_map.values_mut() {
                    if value.is_container_ref() {
                        *value = std::mem::replace(value, Value::NIL)
                            .into_deref()
                            .itemize_for_hash_element();
                    }
                }
                // Dropped after the stripe is released.
                let _old_map;
                {
                    let _structure =
                        crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
                    // SAFETY: aliased in-place mutation of a shared container;
                    // see `gc_contents_mut`. No borrow into the map is live
                    // across the replacement, and the stripe keeps the other
                    // threads out.
                    let data = unsafe { crate::value::gc_contents_mut(&dst_arc) };
                    _old_map = std::mem::replace(&mut data.map, new_map);
                    data.original_keys = new_original_keys;
                }
                true
            }
            // Public aggregate accessors receive list-shaped RHS values in
            // several assignment paths.  Normalize a Seq/Slip here as a
            // final guard so replacing an Array's contents never leaves the
            // attribute slot holding an immutable list value.
            (ValueView::Array(dst_arc, _), ValueView::Seq(_) | ValueView::Slip(_)) => {
                let coerced = crate::value::array_coerce::coerce_finite_to_array(src.clone());
                let ValueView::Array(src_items, _) = coerced.view() else {
                    return false;
                };
                if crate::gc::Gc::ptr_eq(&dst_arc, &src_items) {
                    return true;
                }
                refill_array_node(&dst_arc, &src_items, false);
                true
            }
            _ => false,
        }
    }

    /// [`crate::value::which_id::WhichId::note_vivified`] for an Array or a
    /// Hash; nothing for any other value.
    // Cost: O(1).
    pub fn note_vivified(&self) {
        match self.view() {
            ValueView::Array(data, _) => data.which_id.note_vivified(),
            ValueView::Hash(data) => data.which_id.note_vivified(),
            _ => {}
        }
    }

    /// [`Self::note_vivified`] for an empty Array or Hash that an accessor
    /// hands out. One with elements exists already.
    // Cost: O(1).
    pub fn note_read_empty(&self) {
        if self.is_vivified() {
            return;
        }
        // Another thread may be editing the elements.
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
        match self.view() {
            ValueView::Array(data, _) if data.items().is_empty() => data.which_id.note_vivified(),
            ValueView::Hash(data) if data.is_empty() => data.which_id.note_vivified(),
            _ => {}
        }
    }

    /// Whether a program made this Array or Hash exist
    /// ([`crate::value::which_id::WhichId::is_vivified`]).
    // Cost: O(1).
    pub fn is_vivified(&self) -> bool {
        match self.view() {
            ValueView::Array(data, _) => data.which_id.is_vivified(),
            ValueView::Hash(data) => data.which_id.is_vivified(),
            _ => false,
        }
    }

    /// Ensure array element `idx` exists and is a descendable Array, creating
    /// it (and filling any gap with the element type object) when missing or a
    /// scalar hole. Returns the child Array value (sharing the inner `Arc`, so a
    /// later leaf promotion lands in the real container) — the array analogue of
    /// `hash_autovivify` for an *intermediate* multi-dim descent level. Returns
    /// `None` if `self` is not an Array or the existing element is a non-array
    /// container (a Hash — a shape the caller cannot descend as an array index).
    pub fn ensure_array_child(&self, idx: usize) -> Option<Value> {
        let ValueView::Array(arc, _kind) = self.view() else {
            return None;
        };
        // SAFETY: aliased in-place mutation of a shared container; see
        // `gc_contents_mut`. No borrow into the items is live across the write.
        let data = unsafe { crate::value::gc_contents_mut(&arc) };
        let hole = data
            .default
            .as_ref()
            .map(|d| (**d).clone())
            .unwrap_or_else(|| {
                Value::Package(Symbol::intern(data.value_type.as_deref().unwrap_or("Any")))
            });
        while data.len() <= idx {
            data.push(hole.clone());
        }
        // Only vivify an empty slot (`Nil`/type-object hole). A real scalar leaf
        // (`Int`/`Str`/…) or a `Hash` is NOT overwritten — returning `None` there
        // makes the caller fall back to a plain read, so a read-only use of the
        // subscript cannot corrupt existing data.
        let is_hole = |v: &Value| matches!(v.view(), ValueView::Nil | ValueView::Package(..));
        // Deref an existing ContainerRef cell so we inspect/replace its inner value.
        if let ValueView::ContainerRef(cell) = data[idx].view() {
            let inner = cell.load();
            if matches!(inner.view(), ValueView::Array(..)) {
                return Some(inner);
            }
            if is_hole(&inner) {
                let fresh = Value::real_array(Vec::new());
                cell.store(fresh.clone());
                return Some(fresh);
            }
            return None;
        }
        if matches!(data[idx].view(), ValueView::Array(..)) {
            Some(data[idx].clone())
        } else if is_hole(&data[idx]) {
            let fresh = Value::real_array(Vec::new());
            data.live_mut()[idx] = fresh.clone();
            Some(fresh)
        } else {
            None
        }
    }

    /// Grow the array so `idx` is in range, filling the gap with the element
    /// hole value (the declared element type object, or the `is default(...)`
    /// value) — the eager growth `array_slot_ref` used to do unconditionally.
    /// A no-op when `idx` is already in range or `self` is not an Array.
    ///
    /// Only for callers that genuinely need the slot to exist *now*; the `:=`
    /// bind path deliberately does not, and hands out a deferred token instead.
    pub fn array_grow_to(&self, idx: usize) {
        if let ValueView::Array(arc, _kind) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the items is live across the
            // growth.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            if idx < data.len() {
                return;
            }
            let hole = data.hole_value();
            // The grown slots are holes (`:exists` False, `.List` reads `Nil`)
            // until something is stored there (#17778).
            data.grow_with_holes(idx + 1, hole);
        }
    }

    /// Bind to array element `idx`, promoting it to a first-class container
    /// (Phase 2). The element is replaced in place with a shared
    /// `ContainerRef` cell (reusing an existing one), and that same cell is
    /// returned so the binding aliases the element by **cell identity**. Unlike
    /// the old array element back-reference (an array-Arc + index back-reference, which goes
    /// stale when an enclosing container is COW-cloned on a later write), the
    /// `Arc<Mutex>` cell is shared on every clone, so the alias survives
    /// arbitrarily deep `$struct[..]<..>[..]` paths. Reads decontainerize the
    /// element at the single read chokepoint (`resolve_array_entry`).
    ///
    /// An index PAST THE END has nothing to promote. When `terminal` (the
    /// outermost bind subscript) it stays lazy, exactly like `hash_slot_ref`'s
    /// missing-key arm: a deferred `HashEntryRef` token rooted on this array
    /// carries the index until the first write walk-creates it, so
    /// `my @a = 1, 2; my $r := @a[5]` does not grow `@a`. A NON-terminal step
    /// still grows eagerly — the intermediate level must exist for the next
    /// subscript to descend it (the analogue of `hash_autovivify_cell`).
    pub fn array_slot_ref(&self, idx: usize, terminal: bool) -> Option<Value> {
        self.array_slot_cell(idx, terminal, None)
    }

    /// [`Self::array_slot_ref`] where an element that is no container yet
    /// becomes `made`, a cell that something else shares already.
    // Cost: O(1).
    pub fn array_slot_cell(
        &self,
        idx: usize,
        terminal: bool,
        made: Option<Gc<ContainerCell>>,
    ) -> Option<Value> {
        if let ValueView::Array(arc, kind) = self.view() {
            // The bounds check and the promotion below write the node in place;
            // another thread's `push`/`shift` restructures it under the node's
            // stripe (ADR-0068), so take it too (a leaf: no user code runs).
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
            if idx >= arc.len() {
                if terminal {
                    // Past the end and nothing to promote: hand back a DEFERRED
                    // vivification token instead of growing, the array twin of
                    // `hash_slot_ref`'s missing-key arm. `my @a = 1, 2;
                    // my $r := @a[5]` must leave `@a` two elements long (raku),
                    // and only the first write through `$r` fills the gap — see
                    // `EntryTerminal`'s array arm, which grows with the same
                    // hole value this used to push eagerly.
                    return Some(Value::from_repr(ValueRepr::HashEntryRef {
                        root: crate::value::EntryRoot::Array(arc.clone()),
                        path: vec![crate::value::EntryStep::Index(idx)],
                        eager: false,
                    }));
                }
                // A non-terminal (intermediate) descent step is the eager
                // analogue of `hash_autovivify_cell`: the level has to exist
                // before the next subscript can descend it.
                self.array_grow_to(idx);
            }
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the items is live across the
            // promotion below.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            // An already-promoted element hands out its own word. An element
            // that shares an Array or a Hash (`@b[0] = @a`) has no cell of its
            // own yet: the word's cell is the source's, and a store through the
            // binding must replace the share, not write `@a`.
            if data[idx].is_container_ref() && !(terminal && data[idx].is_element_share_word()) {
                return Some(data[idx].clone());
            }
            // A typed array's element constraint rides on the promoted cell
            // (ADR-0036 slice 4), so a write through the cell — an lvalue
            // return, a `:=` alias — is checked exactly like `@a[i] = v`.
            let value_type = data.value_type.clone();
            let shaped = data.shape.is_some();
            // ... as does its `is default(...)`: a `Nil` stored through an
            // element alias decays to the array's default (#9831).
            let default = data.default.as_deref().cloned();
            // ... and so does the name of the container it is an element of.
            // rakudo blames the DECLARING variable, which is exactly what the
            // container descriptor records (ADR-0064) and which travels with the
            // container: `sub f() { my Int @z = 1, 2; @z }; my @b := f();
            // my $r := @b[0]; $r = "s"` blames `@z`, not `@b`. Falls back to the
            // bare sigil -- what rakudo prints for an anonymous container --
            // when there is no descriptor name, or when it is the `"element"`
            // sentinel an unsupplied `@`-parameter binds.
            let owner = data
                .descriptor_name
                .as_deref()
                .filter(|n| n.starts_with('@'))
                .unwrap_or("@");
            // The element's container is named after its owner (`my $y := @a[1];
            // $y.VAR.name` is `@a`), before a bind names the cell after the
            // alias; an anonymous owner leaves it to the bind (#19157).
            let cell_name = (owner.len() > 1).then(|| crate::symbol::Symbol::intern(owner));
            // Only a constraint spells it, so an untyped array copies nothing.
            let owner = value_type.is_some().then(|| owner.to_string());
            // An Array's nqp null (a hole holding the `Mu` marker) is promoted
            // to a cell holding the array's default, which it reads as
            // (#20085); the cell stays a hole until something is written.
            let null_read = data.array_null_read(kind, idx, &data[idx]);
            let elem = &mut data.live_mut()[idx];
            // Only promote a *scalar* leaf to a cell. A container element
            // (Array/Hash) is an intermediate level of a deeper path
            // (`$s[1][1]`, `$s[1]<k>`); return the element value itself —
            // it shares the inner Arc, so the eventual leaf promotion by
            // the next index op lands in the same physical Vec/HashMap the
            // stored element points to (Stage 2: no array element back-reference
            // back-reference needed).
            if !terminal && matches!(elem.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                return Some(elem.clone());
            }
            // Build the cell from a copy and publish it with ONE store below: a
            // `mem::replace(elem, Nil)` left a window in which a lock-free reader on
            // another thread (`@a[1;1]` beside a `cas(@a[1;1], ..)`) saw `Nil` in
            // the slot (#17781).
            let cell = made.unwrap_or_else(|| {
                Gc::new(ContainerCell::new(
                    null_read.unwrap_or_else(|| elem.clone()),
                ))
            });
            // The owner name defaults to the bare sigil, which is what raku
            // prints for an anonymous container; a promotion site that knows
            // the source variable retags it (`retag_element_owner`), so the
            // failure blames `@a` the way a direct store does.
            if let Some(tc) = value_type.as_deref() {
                if shaped {
                    // rakudo's element of a shaped array names no array.
                    crate::value::register_container_constraint(&cell, tc);
                } else {
                    crate::value::register_element_constraint(
                        &cell,
                        tc,
                        owner.as_deref().unwrap_or("@"),
                    );
                }
            }
            if let Some(def) = default {
                cell.set_default(def);
            }
            if let Some(name) = cell_name {
                cell.name_once(name);
            }
            *elem = Value::ContainerRef(cell.clone());
            Some(Value::ContainerRef(cell))
        } else {
            None
        }
    }

    /// Encode a Value as a hash key string.
    /// Regex values are encoded with a special prefix to preserve their identity.
    pub fn hash_key_encode(val: &Value) -> String {
        match val.view() {
            ValueView::Regex(pattern) => {
                format!("\0rx:{}", *pattern)
            }
            _ => val.to_string_value(),
        }
    }

    /// Decode a hash key string back to a Value.
    /// Regex-encoded keys (with \0rx: prefix) are restored to Regex values.
    pub fn hash_key_decode(key: &str) -> Value {
        if let Some(pattern) = key.strip_prefix("\0rx:") {
            return Value::regex(pattern.to_string());
        }
        Value::str(key.to_string())
    }

    // --- decont family (see docs/container-identity.md §3) ---
    // mutsu has THREE "decontainerize" operations on THREE different axes.
    // They are intentionally NOT fused into one helper:
    //   - Value::descalarize / into_descalarized — strips `Scalar` ($(...)), RECURSIVE
    //   - Value::with_deref / deref_container / into_deref — reads through `ContainerRef` (:=),
    //     single cell. with_deref is non-cloning; deref_container clones from &self;
    //     into_deref consumes self, cloning only the inner of a ContainerRef (move otherwise).
    //   - ArrayKind::decontainerize               — strips `ItemList`/`ItemArray` flag (list flatten)
    // A "full decont" that strips all three is deferred to Phase 1+; it must NOT be
    // applied at lvalue/container-requiring sites (is-rw writeback, :=, .VAR, =:=,
    // take-rw, autoviv slot-refs), which need the live cell or the container variant.

    /// Unwrap a `Scalar` container, returning a reference to the inner value.
    /// RECURSIVE: nested `$($(...))` are fully stripped. Non-Scalar values are
    /// returned as-is. See the decont family note above; this is the Scalar axis only.
    // Inlined: every typed parameter bind and return check asks, and the
    // answer for anything but a `Scalar` is one tag probe.
    #[inline]
    pub fn descalarize(&self) -> &Value {
        // Only a `Scalar` word has anything to strip. Probing the tag first
        // also keeps a lazy Match from being viewed, which would force its
        // materialization (`MatchNode::force_attrs`).
        if !self.0.is_scalar_item() {
            return self;
        }
        match self.view() {
            ValueView::Scalar(inner) => inner.descalarize(),
            _ => self,
        }
    }

    /// Owned, recursive `Scalar`-strip. Same axis/semantics as [`Value::descalarize`]
    /// but consumes `self` and returns the inner value by value (no extra clone for
    /// callers that already own the value). Canonical replacement for the former
    /// `runtime::methods_mut::strip_scalar`.
    pub fn into_descalarized(self) -> Value {
        // A value that is no `Scalar` is handed back as it is: rebuilt from its
        // parts it can lose what they do not carry (an instance's identity,
        // the endpoints of an allomorph Range).
        let held = self.descalarize();
        if std::ptr::eq(held, &self) {
            return self;
        }
        held.clone()
    }
    pub fn set(s: HashSet<String>) -> Self {
        Value::Set(crate::gc::Gc::new(SetData::new(s)), false)
    }
    pub fn set_hash(s: HashSet<String>) -> Self {
        Value::Set(crate::gc::Gc::new(SetData::new(s)), true)
    }
    /// Create a Set with preserved original key types.
    pub fn set_typed(elements: HashSet<String>, original_keys: ValueMap) -> Self {
        Value::Set(
            crate::gc::Gc::new(SetData::with_original_keys(elements, original_keys)),
            false,
        )
    }
    /// Create a SetHash with preserved original key types.
    pub fn set_hash_typed(elements: HashSet<String>, original_keys: ValueMap) -> Self {
        Value::Set(
            crate::gc::Gc::new(SetData::with_original_keys(elements, original_keys)),
            true,
        )
    }
    /// Convert an i64 count map to the arbitrary-precision BigInt map BagData uses.
    fn bag_counts_from_i64(m: HashMap<String, i64>) -> HashMap<String, NumBigInt> {
        m.into_iter()
            .map(|(k, v)| (k, NumBigInt::from(v)))
            .collect()
    }
    pub fn bag(m: HashMap<String, i64>) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::new(Self::bag_counts_from_i64(m))),
            false,
        )
    }
    pub fn bag_hash(m: HashMap<String, i64>) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::new(Self::bag_counts_from_i64(m))),
            true,
        )
    }
    /// Create a Bag from an arbitrary-precision BigInt count map.
    pub fn bag_big(m: HashMap<String, NumBigInt>) -> Self {
        Value::Bag(crate::gc::Gc::new(BagData::new(m)), false)
    }
    /// Create a BagHash from an arbitrary-precision BigInt count map.
    pub fn bag_hash_big(m: HashMap<String, NumBigInt>) -> Self {
        Value::Bag(crate::gc::Gc::new(BagData::new(m)), true)
    }
    /// Create a Bag with preserved original key types.
    pub fn bag_typed(counts: HashMap<String, i64>, original_keys: ValueMap) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::with_original_keys(
                Self::bag_counts_from_i64(counts),
                original_keys,
            )),
            false,
        )
    }
    /// Create a Bag with preserved original key types from a BigInt count map.
    pub fn bag_typed_big(counts: HashMap<String, NumBigInt>, original_keys: ValueMap) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::with_original_keys(counts, original_keys)),
            false,
        )
    }
    /// Create a BagHash with preserved original key types.
    pub fn bag_hash_typed(counts: HashMap<String, i64>, original_keys: ValueMap) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::with_original_keys(
                Self::bag_counts_from_i64(counts),
                original_keys,
            )),
            true,
        )
    }
    /// Create a BagHash with preserved original key types from a BigInt count map.
    pub fn bag_hash_typed_big(counts: HashMap<String, NumBigInt>, original_keys: ValueMap) -> Self {
        Value::Bag(
            crate::gc::Gc::new(BagData::with_original_keys(counts, original_keys)),
            true,
        )
    }
    pub fn mix<W: Into<MixWeight>>(m: HashMap<String, W>) -> Self {
        let mut m: HashMap<String, MixWeight> = m.into_iter().map(|(k, w)| (k, w.into())).collect();
        m.retain(|_, weight| *weight != 0.0);
        Value::Mix(crate::gc::Gc::new(MixData::new(m)), false)
    }
    pub fn mix_hash<W: Into<MixWeight>>(m: HashMap<String, W>) -> Self {
        let mut m: HashMap<String, MixWeight> = m.into_iter().map(|(k, w)| (k, w.into())).collect();
        m.retain(|_, weight| *weight != 0.0);
        Value::Mix(crate::gc::Gc::new(MixData::new(m)), true)
    }
    pub fn mix_with_original_keys<W: Into<MixWeight>>(
        weights: HashMap<String, W>,
        original_keys: ValueMap,
    ) -> Self {
        let mut weights: HashMap<String, MixWeight> =
            weights.into_iter().map(|(k, w)| (k, w.into())).collect();
        weights.retain(|_, weight| *weight != 0.0);
        Value::Mix(
            crate::gc::Gc::new(MixData::with_original_keys(weights, original_keys)),
            false,
        )
    }
    pub fn mix_hash_with_original_keys<W: Into<MixWeight>>(
        weights: HashMap<String, W>,
        original_keys: ValueMap,
    ) -> Self {
        let mut weights: HashMap<String, MixWeight> =
            weights.into_iter().map(|(k, w)| (k, w.into())).collect();
        weights.retain(|_, weight| *weight != 0.0);
        Value::Mix(
            crate::gc::Gc::new(MixData::with_original_keys(weights, original_keys)),
            true,
        )
    }
    pub fn slip(items: Vec<Value>) -> Self {
        Value::Slip(Arc::new(items), false)
    }
    pub fn junction(kind: JunctionKind, values: Vec<Value>) -> Self {
        // Eigenstates are values, never a source's containers: an array element
        // promoted to a shared `ContainerRef` cell (`grep`'s `$_` alias, a `:=`
        // bind) must not leak in, or a method threaded over the junction sees
        // the cell instead of the object. A non-cell value moves through as is.
        let values = if values.iter().any(|v| {
            matches!(
                v.view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            )
        }) {
            let value_of = |v: Value| match v.into_deref() {
                // The token of an element that does not exist yet (`%h<a b>`).
                missing if matches!(missing.view(), ValueView::HashEntryRef { .. }) => {
                    missing.hash_entry_read()
                }
                value => value,
            };
            values.into_iter().map(value_of).collect()
        } else {
            values
        };
        Value::from_repr(ValueRepr::Junction {
            kind,
            values: Arc::new(values),
        })
    }

    /// Fresh code-object data: the declaration-derived fields from the caller,
    /// every closure-creation field (`upvalues`, capture sets, `compiled_code`)
    /// left empty. The `make_sub*` constructors below each vary one or two fields
    /// on top of this; they used to repeat the whole literal.
    pub fn new_code_object(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
    ) -> SubData {
        SubData {
            // Like `body`, both halves of the signature are shared behind an
            // `Arc` (see `SubData::params`); `impl Into` keeps the existing
            // `Vec`-passing call sites working.
            params: params.into(),
            param_defs: param_defs.into(),
            body: body.into(),
            is_rw,
            env,
            is_rebuilt: true,
            ..SubData::empty(package, name)
        }
    }

    /// Create a new Sub value wrapping the given SubData in an Arc.
    pub fn make_sub(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
    ) -> Self {
        Value::Sub(crate::gc::Gc::new(Self::new_code_object(
            package, name, params, param_defs, body, is_rw, env,
        )))
    }

    /// A bodiless bare `Block` in `package`: the `.code` of a backtrace frame
    /// that ran an anonymous block.
    // Cost: O(1).
    pub fn make_bodiless_block(package: Symbol) -> Self {
        let mut data = Self::new_code_object(
            package,
            crate::sym!(""),
            Vec::new(),
            Vec::new(),
            Vec::new(),
            false,
            Env::new(),
        );
        data.is_bare_block = true;
        Value::Sub(crate::gc::Gc::new(data))
    }

    /// [`Self::make_sub`] for a body that is already compiled (a synthesized
    /// closure compiled once by `runtime::synthesized_closure_code`, or a
    /// method's own `compiled_code`): the code object runs that chunk instead
    /// of recompiling its AST body through the tree-walk carrier. Everything
    /// that differs per instance rides in `env`.
    // Cost: O(1).
    pub fn make_sub_compiled(
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        env: Env,
        chunk: (
            std::sync::Arc<crate::opcode::CompiledCode>,
            std::sync::Arc<crate::opcode::CompiledFns>,
        ),
    ) -> Self {
        Self::make_sub_compiled_in(
            (crate::sym!(""), name),
            (params, param_defs, body),
            false,
            env,
            chunk,
        )
    }

    /// [`Self::make_sub_compiled`] with the declaring package and `is rw`.
    // Cost: O(1).
    pub fn make_sub_compiled_in(
        (package, name): (Symbol, Symbol),
        (params, param_defs, body): (
            impl Into<std::sync::Arc<Vec<String>>>,
            impl Into<std::sync::Arc<Vec<ParamDef>>>,
            impl Into<std::sync::Arc<Vec<Stmt>>>,
        ),
        is_rw: bool,
        env: Env,
        (code, fns): (
            std::sync::Arc<crate::opcode::CompiledCode>,
            std::sync::Arc<crate::opcode::CompiledFns>,
        ),
    ) -> Self {
        let mut data = Self::new_code_object(package, name, params, param_defs, body, is_rw, env);
        data.is_bare_block = true;
        data.compiled_code = Some(code);
        data.compiled_fns = Some(fns);
        Value::Sub(crate::gc::Gc::new(data))
    }

    /// Create a code object for a *declared routine*: [`Self::make_sub`] plus the
    /// routine's own compiled body, so calling it dispatches as bytecode instead
    /// of re-compiling the AST body every time (see
    /// [`SubData::compiled_routine`], ADR-0019 C6c).
    ///
    /// `compiled_routine` is `None` for a routine the declaration plan could not
    /// attach a compiled function to (a synthesized def, or one installed through
    /// EVAL/the MOP); such a code object keeps the old AST behavior.
    #[allow(clippy::too_many_arguments)]
    pub fn make_sub_for_routine(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
        compiled_routine: Option<Arc<crate::opcode::CompiledFunction>>,
    ) -> Self {
        Self::make_sub_for_routine_owning(
            package,
            name,
            params,
            param_defs,
            body,
            is_rw,
            env,
            compiled_routine,
            Vec::new(),
        )
    }

    /// [`Self::make_sub_for_routine`] plus a vouch (`authoritative_captures`):
    /// the named lexicals are installed from the captured env with OVERWRITE at
    /// call time instead of losing to a same-named lexical in the calling
    /// frame. Used when a named `sub` escapes its declaring routine as that
    /// routine's return value — the declaring frame is gone, so its captured
    /// bindings are lexically authoritative and can never go stale.
    #[allow(clippy::too_many_arguments)]
    pub fn make_sub_for_routine_owning(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
        compiled_routine: Option<Arc<crate::opcode::CompiledFunction>>,
        authoritative_captures: Vec<Symbol>,
    ) -> Self {
        let data = Self::sub_data_for_routine(
            package,
            name,
            params,
            param_defs,
            body,
            is_rw,
            env,
            compiled_routine,
            authoritative_captures,
        );
        Value::Sub(crate::gc::Gc::new(data))
    }

    /// The `SubData` of [`Self::make_sub_for_routine_owning`], for a caller
    /// that sets more fields before wrapping it (one allocation instead of a
    /// clone of the wrapped data).
    #[allow(clippy::too_many_arguments)]
    pub fn sub_data_for_routine(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
        compiled_routine: Option<Arc<crate::opcode::CompiledFunction>>,
        authoritative_captures: Vec<Symbol>,
    ) -> SubData {
        let mut data = Self::new_code_object(package, name, params, param_defs, body, is_rw, env);
        data.authoritative_captures = authoritative_captures;
        // Declaration source location for `Code.line`/`Code.file`. Both already
        // ride on the routine's own `CompiledFunction` — the line stamped by
        // `Compiler::compile_sub_body`, the file by
        // `registration_sub::adapt_compiled_to_def` — so every construction site
        // of a declared-routine code object inherits them here rather than
        // needing its own channel.
        if let Some(cf) = &compiled_routine {
            data.source_line = cf.code.source_line.map(|l| l as u32);
            data.source_file = cf.source_file_sym();
        }
        data.compiled_routine = compiled_routine;
        data
    }

    /// Create a new Sub value with an explicit id.
    #[allow(clippy::too_many_arguments)]
    pub fn make_sub_with_id(
        package: Symbol,
        name: Symbol,
        params: impl Into<std::sync::Arc<Vec<String>>>,
        param_defs: impl Into<std::sync::Arc<Vec<ParamDef>>>,
        body: impl Into<std::sync::Arc<Vec<Stmt>>>,
        is_rw: bool,
        env: Env,
        id: u64,
    ) -> Self {
        let mut data = Self::new_code_object(package, name, params, param_defs, body, is_rw, env);
        data.id = id;
        data.is_rebuilt = false;
        Value::Sub(crate::gc::Gc::new(data))
    }

    /// Build a Sub value from an already-populated `SubData` (e.g. a modified
    /// clone of an existing sub's data).
    pub fn from_sub_data(data: SubData) -> Value {
        Value::Sub(crate::gc::Gc::new(data))
    }

    /// Access SubData fields if this is a Sub (or upgraded WeakSub).
    ///
    /// Hands out a `&SubData` borrowed from `self`, which a `view()` guard
    /// cannot do (the guard is a by-value temporary scoped to the match);
    /// implemented inside the seam as a payload-pointee deref.
    pub fn as_sub(&self) -> Option<&SubData> {
        self.0.as_sub_data()
    }

    /// Build a fresh instance. `attributes` is an [`AttrMap`] (the `Symbol`-keyed
    /// storage) or anything convertible into one — notably a
    /// `ValueMap`, which the many cold construction sites (typed
    /// exceptions, native-type constructors) still build; those keys are interned
    /// here, once, at construction.
    #[inline]
    pub fn make_instance(class_name: Symbol, attributes: impl Into<AttrMap>) -> Self {
        let id = next_instance_id();
        let attributes =
            match super::instance_recycle::revive_with(class_name, attributes.into(), id) {
                Ok(node) => return Value(nanbox::NanBox::from_instance(node)),
                Err(attributes) => attributes,
            };
        Value(nanbox::NanBox::from_instance(crate::gc::Gc::new_with(
            || InstanceAttrs::new_fresh(class_name, attributes, id),
        )))
    }

    /// [`Self::make_instance`] with a copy of `template` as the attributes,
    /// cloned straight into the new object's node: the constructor paths
    /// that stamp out objects from a class's slot template (#22816).
    // Cost: one allocation plus the template's clone, O(slots).
    #[inline]
    pub fn make_instance_from_template(class_name: Symbol, template: &AttrMap) -> Self {
        let id = next_instance_id();
        if let Some(node) = super::instance_recycle::revive_from_template(class_name, template, id)
        {
            return Value(nanbox::NanBox::from_instance(node));
        }
        Value(nanbox::NanBox::from_instance(crate::gc::Gc::new_with(
            || InstanceAttrs::new_fresh(class_name, template.clone(), id),
        )))
    }

    /// [`Self::make_instance`] for an object whose `source` attributes are
    /// computed on first access (see `lazy_attrs.rs`).
    pub fn make_instance_lazy(
        class_name: Symbol,
        attributes: impl Into<AttrMap>,
        source: std::sync::Arc<dyn super::lazy_attrs::LazyAttrSource>,
    ) -> Self {
        let id = next_instance_id();
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes: crate::gc::Gc::new(InstanceAttrs::new_lazy(
                class_name,
                attributes.into(),
                id,
                source,
            )),
            id,
        })
    }

    pub fn make_instance_without_destroy(
        class_name: Symbol,
        attributes: impl Into<AttrMap>,
    ) -> Self {
        Self::make_instance_with_destroy(class_name, attributes, false)
    }

    /// [`Self::make_instance_without_destroy`] under an existing identity: the
    /// invocant of a DESTROY call on the dying object keeps that object's id.
    pub fn make_instance_without_destroy_with_id(
        class_name: Symbol,
        attributes: impl Into<AttrMap>,
        id: u64,
    ) -> Self {
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes: crate::gc::Gc::new(InstanceAttrs::new(
                class_name,
                attributes.into(),
                id,
                false,
            )),
            id,
        })
    }

    /// Build a typed exception instance (`X::Foo`) from `(attr, value)` pairs.
    /// A `message` attr is added if not supplied. Convenience for compile-time
    /// error construction (parser/compiler) where the full sorrow/panic model is
    /// modelled with real exception objects.
    pub fn make_exception(class_name: &str, attrs: &[(&str, Value)]) -> Self {
        let mut map: ValueMap = ValueMap::default();
        for (k, v) in attrs {
            map.insert((*k).to_string(), v.clone());
        }
        Self::make_instance(Symbol::intern(class_name), map)
    }

    /// Build an `X::Comp::Group` wrapping a fatal `panic` exception together with
    /// accumulated `sorrows` and `worries` (non-fatal compile-time errors and
    /// warnings). This mirrors rakudo's compile-sorrow accumulator: when a single
    /// construct produces several diagnostics, they are bundled into one group
    /// exception rather than thrown one at a time.
    pub fn make_comp_group(
        message: String,
        panic: Option<Value>,
        sorrows: Vec<Value>,
        worries: Vec<Value>,
    ) -> Self {
        let mut map: ValueMap = ValueMap::default();
        map.insert("message".to_string(), Value::str(message));
        map.insert("sorrows".to_string(), Value::array(sorrows));
        map.insert("worries".to_string(), Value::array(worries));
        if let Some(p) = panic {
            map.insert("panic".to_string(), p);
        }
        Self::make_instance(crate::sym!("X::Comp::Group"), map)
    }

    /// Build an instance with the given id and a fresh attribute cell. Used for
    /// constructing a value with an explicit id (genuinely new instances, or
    /// sentinel ids). Cross-frame sharing of mutations comes from cloning an
    /// existing instance's `crate::gc::Gc<InstanceAttrs>` (see [`Value::instance_sharing_cell`]),
    /// not from this constructor — so this never reuses another holder's cell.
    pub fn make_instance_with_id(
        class_name: Symbol,
        attributes: impl Into<AttrMap>,
        id: u64,
    ) -> Self {
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes: crate::gc::Gc::new(InstanceAttrs::new_with_stable_id(
                class_name,
                attributes.into(),
                id,
                true,
            )),
            id,
        })
    }

    /// Phase 3 registry-removal: return a `Value::Instance` that SHARES `attrs`'s
    /// live cell, optionally under a new `class_name` (rebless / role mixin). This
    /// replaces the `make_instance_with_id` rebuild branch, which reused the cell
    /// by looking it up in the global `instance_cells` registry. Sharing the
    /// `crate::gc::Gc<InstanceAttrs>` directly keeps in-place mutations visible to every
    /// existing alias and to the returned value, without the registry.
    /// The cached user-`WHICH` identity of this value, if it is an instance of
    /// a class that overrides `WHICH` and the interpreter has already computed
    /// it (see `InstanceAttrs::which_memo`).
    pub fn user_which_memo(&self) -> Option<std::sync::Arc<str>> {
        match self.view() {
            ValueView::Instance { attributes, .. } => attributes.which_memo(),
            _ => None,
        }
    }

    /// Deposit this value's user-`WHICH` identity. No-op for non-instances.
    pub fn set_user_which_memo(&self, which: std::sync::Arc<str>) {
        if let ValueView::Instance { attributes, .. } = self.view() {
            attributes.set_which_memo(which);
        }
    }

    pub fn instance_sharing_cell(
        attrs: &crate::gc::Gc<InstanceAttrs>,
        class_name: Symbol,
        id: u64,
    ) -> Value {
        debug_assert_eq!(attrs.id, id, "instance_sharing_cell id mismatch");
        let attributes = if attrs.class_name() == class_name {
            crate::gc::Gc::clone(attrs)
        } else {
            crate::gc::Gc::new(InstanceAttrs::with_class(attrs, class_name))
        };
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes,
            id,
        })
    }

    /// Phase 3 registry-removal: write `map` into `attrs`'s shared cell in place
    /// and return a `Value::Instance` aliasing that same cell. The single helper
    /// for the common writeback-then-rebuild pattern: it replaces the paired
    /// `overwrite_instance_bindings_by_identity(..) + make_instance_with_id(..)`.
    pub fn write_back_sharing(
        attrs: &crate::gc::Gc<InstanceAttrs>,
        class_name: Symbol,
        map: impl Into<AttrMap>,
        id: u64,
    ) -> Value {
        attrs.commit_attrs(map.into());
        Value::instance_sharing_cell(attrs, class_name, id)
    }

    /// An independent snapshot for `temp`/`let` saves. An instance is deep-copied
    /// into a fresh, *unregistered* cell, so a later in-place mutation through
    /// the live shared cell does not alter the saved value (pre-Stage-1 this
    /// independence came for free from copy-on-write). Arrays/hashes keep their
    /// CoW `Arc` (forked on first mutation), so a plain clone is already
    /// independent for them.
    pub fn into_temp_snapshot(self) -> Value {
        match self.into_repr() {
            ValueRepr::Instance {
                class_name,
                attributes,
                id,
            } => Value::from_repr(ValueRepr::Instance {
                class_name,
                attributes: crate::gc::Gc::new((*attributes).clone()),
                id,
            }),
            other => Value::from_repr(other),
        }
    }

    fn make_instance_with_destroy(
        class_name: Symbol,
        attributes: impl Into<AttrMap>,
        queue_destroy: bool,
    ) -> Self {
        let id = next_instance_id();
        let attrs = if queue_destroy {
            InstanceAttrs::new_fresh(class_name, attributes.into(), id)
        } else {
            InstanceAttrs::new(class_name, attributes.into(), id, false)
        };
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes: crate::gc::Gc::new(attrs),
            id,
        })
    }

    /// Create an Instant value from the current system time.
    ///
    /// Like Rakudo's, the TAI seconds are an exact Rat at nanosecond
    /// resolution, so the Duration between two `now`s keeps sub-microsecond
    /// differences (#11273).
    // Cost: O(1).
    pub fn make_instant_now() -> Self {
        #[cfg(not(target_arch = "wasm32"))]
        if let Ok(d) = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH)
            && let Ok(secs) = i64::try_from(d.as_secs())
        {
            let tai_secs = secs + crate::value::temporal_core::leap_seconds_at(secs);
            if let Some(nanos) = tai_secs
                .checked_mul(1_000_000_000)
                .and_then(|n| n.checked_add(i64::from(d.subsec_nanos())))
            {
                let mut attrs = HashMap::new();
                attrs.insert(
                    "value".to_string(),
                    crate::value::make_rat(nanos, 1_000_000_000),
                );
                return Value::make_instance(crate::sym!("Instant"), attrs);
            }
        }
        Self::make_instant_from_posix(current_time_secs_f64())
    }

    /// Build an `Instant` from a POSIX timestamp (seconds). Used by IO::Path's
    /// `.modified`/`.accessed`/`.changed`, which return an `Instant` in Raku.
    pub fn make_instant_from_posix(posix: f64) -> Self {
        let tai = crate::value::temporal_core::posix_to_instant(posix);
        let mut attrs = HashMap::new();
        attrs.insert("value".to_string(), Value::Num(tai));
        Value::make_instance(crate::sym!("Instant"), attrs)
    }

    /// Create a Match object from TEXT-ONLY positional captures (no spans).
    /// The exploded-builder convenience for carriers that never recorded
    /// offsets (transliteration callbacks, code-block snapshots); each text
    /// renders as an eager leaf Match reporting `0..len`, same as pre-P4.
    /// Span-bearing callers use `make_match_object_full` instead.
    pub fn make_match_object_with_captures(
        from: i64,
        to: i64,
        positional_texts: &[String],
        named: &HashMap<String, Vec<String>>,
        target: crate::value::regex_caps::MatchTarget,
    ) -> Self {
        let m = Self::make_match_object_full(from, to, &[], &Default::default(), target.clone());
        if positional_texts.is_empty() && named.is_empty() {
            return m;
        }
        let mut updates: Vec<(&str, Value)> = Vec::new();
        if !positional_texts.is_empty() {
            let list: Vec<Value> = positional_texts
                .iter()
                .map(|s| Value::text_leaf_match(s, &target))
                .collect();
            updates.push(("list", Value::array(list)));
        }
        if !named.is_empty() {
            let named_vals: ValueMap = named
                .iter()
                .map(|(k, texts)| {
                    let vals: Vec<Value> = texts
                        .iter()
                        .map(|s| Value::text_leaf_match(s, &target))
                        .collect();
                    let v = if vals.len() == 1 {
                        vals[0].clone()
                    } else {
                        Value::real_array(vals)
                    };
                    (k.clone(), v)
                })
                .collect();
            updates.push(("named", Value::hash_bare_values(named_vals)));
        }
        m.match_with_attrs(updates).unwrap_or(m)
    }
}
