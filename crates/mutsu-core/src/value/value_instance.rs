use super::*;

impl<'a> AttrReadGuard<'a> {
    pub(super) fn new(guard: std::sync::RwLockReadGuard<'a, AttrMap>, cell: &'a AttrCell) -> Self {
        HELD_READ_CELLS.with(|c| c.borrow_mut().push(cell_addr(cell)));
        Self {
            guard: Some(guard),
            cell,
        }
    }
}

impl std::ops::Deref for AttrReadGuard<'_> {
    type Target = AttrMap;
    #[inline]
    fn deref(&self) -> &Self::Target {
        self.guard.as_ref().expect("attr read guard live")
    }
}

impl Drop for AttrReadGuard<'_> {
    fn drop(&mut self) {
        let addr = cell_addr(self.cell);
        let still_held = HELD_READ_CELLS.with(|c| {
            let mut v = c.borrow_mut();
            if let Some(pos) = v.iter().rposition(|&a| a == addr) {
                v.swap_remove(pos);
            }
            v.contains(&addr)
        });
        // Release this read lock before flushing, so a deferred blocking write
        // does not deadlock against it.
        self.guard = None;
        if still_held {
            return;
        }
        // Deferred writes are a rare self-deadlock escape hatch; the counter
        // answers "none anywhere" without a second thread-local round trip.
        if !super::pending_cell_writes_possible() {
            return;
        }
        // Partition rather than `retain` + clone: a `PendingWrite` owns its map
        // (or its delta ops), and the queue is drained in push order.
        let flush = PENDING_CELL_WRITES.with(|p| {
            let mut v = p.borrow_mut();
            let mut mine: Vec<PendingWrite> = Vec::new();
            let mut keep: Vec<PendingCellWrite> = Vec::new();
            for (queued, write) in std::mem::take(&mut *v) {
                if queued == addr {
                    mine.push(write);
                } else {
                    keep.push((queued, write));
                }
            }
            *v = keep;
            mine
        });
        super::note_pending_cell_writes_drained(flush.len());
        for write in flush {
            write.apply(&mut write_attrs(self.cell));
        }
    }
}

impl Clone for InstanceAttrs {
    /// Deep, independent copy: a fresh cell with a snapshot of the map. Used for
    /// `.clone`-style independent copies and `temp`/`let` snapshots; it must NOT
    /// share the cell — sharing flows through `crate::gc::Gc<InstanceAttrs>`. The copy does
    /// not participate in DESTROY refcounting (`queue_destroy = false`).
    fn clone(&self) -> Self {
        let mut map = read_attrs(self.cell()).clone();
        // Snapshot any `ContainerRef`-promoted slot (a `:=`-bound attribute):
        // an independent copy must not alias the original's attribute cell.
        // Likewise detach Array/Hash attribute values: element mutations write
        // through the shared backing node (container identity §3), so a copy
        // sharing the `Gc` would observe the original's `@!attr.push` — an
        // independent copy must own distinct containers (rakudo `.clone`
        // clones each `has` container too).
        for v in map.values_mut() {
            if let ValueView::ContainerRef(cell) = v.view() {
                let inner = cell.load();
                *v = inner;
            }
            *v = std::mem::replace(v, Value::NIL).detach_shared_container();
        }
        if self.class_name() == crate::symbol::wk::signature() {
            super::signature::sig_instance_born(self.id);
        }
        // An independent copy carries the same attribute values, so its
        // user-`WHICH` identity is the same string — but in its own side
        // state, since the copy is a separate object whose later mutations
        // must not retag the original.
        let which = self.which_memo();
        let rakuast_base = self.rakuast_base();
        let side = std::sync::OnceLock::new();
        if which.is_some() || rakuast_base.is_some() {
            let _ = side.set(Box::new(RwLock::new(super::lazy_attrs::InstanceSide {
                which,
                rakuast_base,
                lazy: None,
                pending_attr_initializers: Default::default(),
            })));
        }
        Self {
            class_name: std::sync::atomic::AtomicU32::new(self.class_name().raw()),
            home: InstanceHome::Own(ObjectCore {
                attributes: RwLock::new(map),
                side,
            }),
            id: self.id,
            queue_destroy: false,
            registered: false,
            lazy_pending: std::sync::atomic::AtomicBool::new(false),
            finalized: std::sync::atomic::AtomicBool::new(false),
        }
    }
}

/// Whether an instance being built now takes part in `DESTROY` at all: the
/// caller asks for it (`queue_destroy`) and some user `DESTROY` already exists.
///
/// Decided once, at construction, as rakudo does: a `DESTROY` added later (an
/// `.^add_method`, a class declared or `EVAL`ed afterwards) runs for the
/// instances built after it, not for those already alive. It is also what
/// keeps a program with no `DESTROY` anywhere off the DESTROY bookkeeping: no
/// `live_instance_refcounts` entry at birth, and `finalize_destroy` returns
/// on its first test at death.
// Cost: O(1) (one atomic load).
#[inline]
pub(super) fn destroy_applies_at_birth(queue_destroy: bool) -> bool {
    queue_destroy && super::any_destroy_method_declared()
}

impl InstanceAttrs {
    /// Build a private attribute store for a role mixin. It reuses the
    /// interior-mutability and GC tracing machinery of ordinary instances but
    /// is not a Raku object: it has no user identity or DESTROY lifecycle.
    pub fn role_storage(attributes: AttrMap) -> Self {
        Self::new(crate::sym!("Any"), attributes, 0, false)
    }

    /// A node that rebuilds the live object `id` (a copy of it under a new
    /// class or with new attributes): with `queue_destroy` it is counted in
    /// the DESTROY dedup table (ADR-19510 D4), so the object's DESTROY fires
    /// once, at its last node's death. A node whose id was minted for it uses
    /// [`Self::new_fresh`]; one with a stable or sentinel id no live object
    /// need carry, [`Self::new_with_stable_id`].
    pub fn new(class_name: Symbol, attributes: AttrMap, id: u64, queue_destroy: bool) -> Self {
        Self::build(class_name, attributes, id, queue_destroy, Some(true))
    }

    /// A node with a caller-chosen `id` that need not belong to any live
    /// object yet: a stable synthetic identity (an `Attribute` or `Method`
    /// meta-object), a sentinel, a deserialized object.
    pub fn new_with_stable_id(
        class_name: Symbol,
        attributes: AttrMap,
        id: u64,
        queue_destroy: bool,
    ) -> Self {
        Self::build(class_name, attributes, id, queue_destroy, Some(false))
    }

    /// An object node whose `id` was minted for it (`next_instance_id`), so
    /// no other node carries it: it stays out of the DESTROY dedup table
    /// (ADR-19510 D4).
    // Cost: O(1) plus the map move.
    #[inline]
    pub fn new_fresh(class_name: Symbol, attributes: AttrMap, id: u64) -> Self {
        Self::build(class_name, attributes, id, true, None)
    }

    /// The one constructor of an owner node. Whether the node takes part in
    /// DESTROY is decided here, once (#19516, `destroy_applies_at_birth`);
    /// `shared` is `Some(rebuild)` for a node whose caller-supplied id another
    /// node may carry, which then registers in the DESTROY dedup table
    /// (ADR-19510 D4), and `None` for a freshly minted id.
    #[inline]
    fn build(
        class_name: Symbol,
        attributes: AttrMap,
        id: u64,
        queue_destroy: bool,
        shared: Option<bool>,
    ) -> Self {
        let queue_destroy = destroy_applies_at_birth(queue_destroy);
        let registered = queue_destroy && shared.is_some();
        if let Some(rebuild) = shared
            && queue_destroy
        {
            register_shared_id(id, rebuild);
        }
        if class_name == crate::symbol::wk::signature() {
            super::signature::sig_instance_born(id);
        }
        Self {
            class_name: std::sync::atomic::AtomicU32::new(class_name.raw()),
            home: InstanceHome::Own(ObjectCore {
                attributes: RwLock::new(attributes),
                side: std::sync::OnceLock::new(),
            }),
            id,
            queue_destroy,
            registered,
            lazy_pending: std::sync::atomic::AtomicBool::new(false),
            finalized: std::sync::atomic::AtomicBool::new(false),
        }
    }

    /// [`Self::new_fresh`] for an object whose `source` attributes are
    /// computed on first access (see `lazy_attrs.rs`).
    pub fn new_lazy(
        class_name: Symbol,
        attributes: AttrMap,
        id: u64,
        source: Arc<dyn super::lazy_attrs::LazyAttrSource>,
    ) -> Self {
        let attrs = Self::new_fresh(class_name, attributes, id);
        let _ = attrs
            .core()
            .side
            .set(Box::new(RwLock::new(super::lazy_attrs::InstanceSide {
                which: None,
                rakuast_base: None,
                lazy: Some(source),
                pending_attr_initializers: Default::default(),
            })));
        attrs
            .lazy_pending
            .store(true, std::sync::atomic::Ordering::Release);
        attrs
    }

    /// The node that owns this object's storage: this one, or the node an
    /// alias views.
    // Cost: O(1).
    ///
    /// An alias always points at an owner node (`with_class` resolves an
    /// alias of an alias to its owner), so this is one hop, never a walk --
    /// and not recursive, so it inlines into every attribute access.
    #[inline(always)]
    fn owner(&self) -> &InstanceAttrs {
        match &self.home {
            InstanceHome::Own(_) => self,
            InstanceHome::Alias(owner) => owner,
        }
    }

    /// The object's storage.
    // Cost: O(1).
    #[inline(always)]
    fn core(&self) -> &ObjectCore {
        match &self.owner().home {
            InstanceHome::Own(core) => core,
            // An owner is never an alias (see `owner`); a severed alias
            // became an `Own` placeholder. Kept out of line so this stays a
            // non-recursive, inlinable hop.
            InstanceHome::Alias(owner) => Self::core_out_of_line(owner),
        }
    }

    #[cold]
    #[inline(never)]
    fn core_out_of_line(owner: &crate::gc::Gc<InstanceAttrs>) -> &ObjectCore {
        owner.core()
    }

    /// The side state, if anything has created it.
    // Cost: O(1).
    #[inline]
    fn side(&self) -> Option<&RwLock<super::lazy_attrs::InstanceSide>> {
        self.core().side.get().map(|side| &**side)
    }

    /// The side state, created empty on first use.
    // Cost: O(1); the first call allocates it.
    fn side_or_init(&self) -> &RwLock<super::lazy_attrs::InstanceSide> {
        self.core()
            .side
            .get_or_init(|| Box::new(RwLock::new(Default::default())))
    }

    /// The attribute cell, with any lazy attributes materialized into it. Every
    /// access to the attribute map goes through here, so the deferred
    /// attributes are indistinguishable from eagerly built ones.
    // Cost: O(1) once materialized; the first access costs the source's
    // `materialize`.
    #[inline(always)]
    fn cell(&self) -> &AttrCell {
        let owner = self.owner();
        if owner
            .lazy_pending
            .load(std::sync::atomic::Ordering::Acquire)
        {
            owner.materialize_lazy();
        }
        &owner.core().attributes
    }

    /// Move the lazy source's attributes into the cell. The side lock is held
    /// across the insertion, so a concurrent reader that finds the flag still
    /// set waits here instead of reading the map half-filled.
    #[cold]
    fn materialize_lazy(&self) {
        let Some(side) = self.side() else {
            return;
        };
        let Ok(mut side) = side.write() else {
            return;
        };
        if let Some(source) = side.lazy.take() {
            let entries = source.materialize();
            let mut map = write_attrs(&self.core().attributes);
            for (key, value) in entries {
                map.entry(key).or_insert(value);
            }
        }
        self.lazy_pending
            .store(false, std::sync::atomic::Ordering::Release);
    }

    /// The attribute map as it stands, WITHOUT materializing lazy attributes:
    /// for the GC, which must not allocate while it traces. A pending source
    /// holds no `Value`, so the map is the object's whole edge set.
    pub fn as_map_raw(&self) -> AttrReadGuard<'_> {
        read_attrs(&self.core().attributes)
    }

    /// The node this one is an alias of, if it is one (for the GC, which
    /// traces that edge instead of the shared attributes).
    // Cost: O(1).
    pub(super) fn alias_owner(&self) -> Option<&crate::gc::Gc<InstanceAttrs>> {
        match &self.home {
            InstanceHome::Own(_) => None,
            InstanceHome::Alias(owner) => Some(owner),
        }
    }

    /// Sever an alias node's edge to its owner (the GC's `drop_gc_edges` for
    /// an alias), leaving the owner untouched: the owner may still be live.
    /// The alias is left viewing an empty placeholder object.
    pub(super) fn sever_alias_edge(&mut self) {
        if matches!(self.home, InstanceHome::Alias(_)) {
            self.home = InstanceHome::Own(ObjectCore {
                attributes: RwLock::new(AttrMap::new()),
                side: std::sync::OnceLock::new(),
            });
        }
    }

    /// The cached user-`WHICH` identity of this object, if the interpreter has
    /// deposited one (see [`ObjectCore::side`]).
    pub fn which_memo(&self) -> Option<Arc<str>> {
        self.side()?.read().ok().and_then(|m| m.which.clone())
    }

    /// Deposit (or refresh) this object's user-`WHICH` identity. Called only by
    /// the interpreter, which is the only layer that can run the user's method.
    pub fn set_which_memo(&self, which: Arc<str>) {
        if let Ok(mut slot) = self.side_or_init().write() {
            slot.which = Some(which);
        }
    }

    /// Whether this object holds no `Gc` edge right now: every attribute is
    /// an edgeless value and it carries no RakuAST base. Conservatively
    /// `false` for an alias (it holds an edge to its owner), while lazy
    /// attributes are pending (materializing allocates) or when either lock
    /// is busy -- this runs inside `Gc::drop`, possibly while the caller
    /// holds one of them, so it never blocks.
    // Cost: O(a), a = attributes.
    pub fn currently_edgeless(&self) -> bool {
        let InstanceHome::Own(core) = &self.home else {
            return false;
        };
        if self.lazy_pending.load(std::sync::atomic::Ordering::Acquire) {
            return false;
        }
        if let Some(side) = core.side.get()
            && !matches!(side.try_read(), Ok(side) if side.rakuast_base.is_none())
        {
            return false;
        }
        let Ok(map) = core.attributes.try_read() else {
            return false;
        };
        map.values()
            .all(|v| super::nanbox::word_has_no_gc_edge(v.nanbox_bits()))
    }

    /// The native RakuAST node whose model fields a user subclass inherits.
    // Cost: O(1).
    pub fn rakuast_base(&self) -> Option<Value> {
        self.side()?
            .read()
            .ok()
            .and_then(|side| side.rakuast_base.clone())
    }

    /// Attach the parent node once the native parent constructor has built it.
    // Cost: O(1).
    pub fn set_rakuast_base(&self, node: Value) {
        if let Ok(mut side) = self.side_or_init().write() {
            side.rakuast_base = Some(node);
        }
    }

    /// The object's current type. Reads the interior-mutable slot that
    /// [`InstanceAttrs::rebless`] writes.
    pub fn class_name(&self) -> Symbol {
        Symbol::from_raw(self.class_name.load(std::sync::atomic::Ordering::Relaxed))
    }

    /// Retag this object's type in place. Every alias shares this node, so the
    /// new type is immediately visible everywhere — that is what makes Raku's
    /// `does` a mutation of the object rather than of one variable.
    pub fn rebless(&self, class_name: Symbol) {
        self.class_name
            .store(class_name.raw(), std::sync::atomic::Ordering::Relaxed);
    }

    // --- Attribute access API (Phase 3 — encapsulation boundary) ---
    //
    // The storage is a shared mutable cell (`Arc<RwLock<HashMap>>`). A locked
    // cell cannot `Deref` to `&HashMap` (guard lifetime), so all access goes
    // through these inherent methods. Reads take a read lock; mutations take a
    // write lock and happen in place (visible to every alias).

    /// Take a read lock over the attribute map. The guard derefs to `&HashMap`.
    #[inline]
    pub fn as_map(&self) -> AttrReadGuard<'_> {
        read_attrs(self.cell())
    }

    /// Read an attribute for the MOP's lazy-initialization idiom.  The side
    /// state and attribute cell are locked in this order so a concurrent
    /// `set_attribute_value` can atomically decide whether it is completing
    /// an absent read or replacing an already-present value.
    pub fn get_attribute_value(&self, key: Symbol) -> Value {
        let cell = self.cell();
        let thread_id = std::thread::current().id();
        let mut side = self
            .side_or_init()
            .write()
            .expect("instance side lock poisoned");
        // `Attribute.get_value` is a user-level read: it vivifies the slot
        // (`nqp::attrinited` turns true), like MoarVM's `getattr` (#11003).
        let value = read_attrs(cell).get_vivify(key).cloned();
        if value.is_none() {
            *side
                .pending_attr_initializers
                .entry((thread_id, key))
                .or_insert(0) += 1;
        }
        value.unwrap_or(Value::NIL)
    }

    /// Store an attribute for the MOP's lazy-initialization idiom, returning
    /// the value that won an absent-slot race.  Direct setters that did not
    /// observe an absent slot retain ordinary replacement semantics.
    pub fn set_attribute_value(&self, key: Symbol, value: Value) -> Value {
        let cell = self.cell();
        let thread_id = std::thread::current().id();
        let mut side = self
            .side_or_init()
            .write()
            .expect("instance side lock poisoned");
        let mut attrs = write_attrs(cell);
        let pending_key = (thread_id, key);
        let completes_absent_read =
            if let Some(count) = side.pending_attr_initializers.get_mut(&pending_key) {
                *count -= 1;
                if *count == 0 {
                    side.pending_attr_initializers.remove(&pending_key);
                }
                true
            } else {
                false
            };
        if completes_absent_read && let Some(current) = attrs.get(key) {
            return current.clone();
        }
        attrs.insert(key, value.clone());
        value
    }

    /// An owned clone of the backing map.
    pub fn to_map(&self) -> AttrMap {
        self.as_map().clone()
    }

    /// The attributes a `clone` of this instance starts from: an owned copy
    /// of the map in which a slot promoted to a `ContainerRef` cell (a
    /// `:=`-bound attribute) holds a snapshot of its value, so a write to the
    /// clone's attribute stays invisible to the original (Rakudo's clones get
    /// fresh containers). The one copy `Mu.clone`'s row and the interpreter's
    /// clone with `:attr(v)` twiddles share.
    ///
    /// `initialized(name)` says the attribute
    /// `name` has a default initializer (`has @!stack = ( )`). Rakudo binds
    /// such a container at construction, so an empty one is already vivified
    /// and the clone shares it, as it shares a filled one.
    // Cost: O(a), a = attributes.
    pub fn to_clone_map(&self, initialized: &dyn Fn(&str) -> bool) -> AttrMap {
        let mut attrs = self.to_map();
        let names: Vec<_> = attrs.keys().copied().collect();
        for name in names {
            // Private attribute reads already clear the seed bit (ADR-0121
            // D4). Inspect it before get_mut initializes the clone's slot.
            let was_inited = attrs.is_inited(name);
            let Some(v) = attrs.get_mut(name) else {
                continue;
            };
            if matches!(v.view(), ValueView::ContainerRef(_)) {
                let taken = std::mem::replace(v, Value::NIL);
                let inner = taken.deref_container();
                // A slot bound to a Scalar around an Array/Hash
                // (`Attribute.set_value` of a `$`-variable, #17418) keeps a
                // Scalar of its own in the clone, as rakudo's clone gives every
                // container slot a fresh one; a plain value needs no cell.
                *v = if matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(_)) {
                    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                        inner,
                    )))
                } else {
                    inner
                };
            }
            // An `@`/`%` attribute nobody has given or filled yet is not vivified in
            // Rakudo, so the clone and the original each vivify their own on
            // first use (Data::Dump::Tree's `self.clone` followed by
            // `@.kb_colors.append` leaves the original's list empty); a filled
            // one is shared. A scalar holding an array is itemized and stays
            // shared.
            let unfilled = match v.view() {
                ValueView::Array(arc, kind) => {
                    !kind.is_itemized() && arc.items().is_empty() && !arc.which_id.is_vivified()
                }
                ValueView::Hash(arc) => {
                    !v.hash_is_itemized() && arc.is_empty() && !arc.which_id.is_vivified()
                }
                _ => false,
            };
            if unfilled
                && !was_inited
                && !initialized(name.as_str())
                && let Some(fresh) = v.detached_container_copy()
            {
                *v = fresh;
            }
        }
        attrs
    }

    /// This instance's stable identity id.
    pub fn instance_id(&self) -> u64 {
        self.id
    }

    // Cost: O(1).
    pub fn contains_key<K: AttrKey>(&self, key: K) -> bool {
        self.peek(|map| map.contains_key(key))
    }

    /// Run a leaf query `f` over the attribute map under a plain read lock,
    /// without registering the guard in `HELD_READ_CELLS`.
    ///
    /// The registry exists so that a write this thread makes *while* holding
    /// a read guard is deferred instead of self-deadlocking. `f` gets only a
    /// `&AttrMap` and cannot reach the instance, so it cannot write through
    /// it while the lock is held; nothing can need deferring, and the
    /// registration -- two thread-local round trips per read -- is skipped.
    /// Use [`Self::as_map`] for anything that can run user code or write.
    // Cost: O(1) plus `f`.
    #[inline]
    pub fn peek<R>(&self, f: impl FnOnce(&AttrMap) -> R) -> R {
        let guard = self.cell().read().unwrap_or_else(|e| e.into_inner());
        f(&guard)
    }

    /// In-place insert through the shared cell (visible to all aliases).
    pub fn insert<K: AttrKey>(&self, key: K, value: Value) -> Option<Value> {
        write_attrs(self.cell()).insert(key, value)
    }

    /// Run `f` over the attribute map under the write lock, in place (visible
    /// to every alias). For a caller that must change several things *and*
    /// something outside the map as one step that a reader holding
    /// [`Self::as_map`] cannot observe half-done.
    // Cost: O(1) plus `f`.
    pub fn with_map_mut<R>(&self, f: impl FnOnce(&mut AttrMap) -> R) -> R {
        f(&mut write_attrs(self.cell()))
    }

    /// In-place [`AttrMap::insert_seed`] through the shared cell.
    pub fn insert_seed<K: AttrKey>(&self, key: K, value: Value) {
        write_attrs(self.cell()).insert_seed(key, value);
    }

    /// Store (`Some`) or remove (`None`) several keys under one write lock.
    /// When this thread holds a read guard on the cell the write is queued, as
    /// [`Self::commit_attrs`] queues one, rather than self-deadlocking.
    // Cost: O(k), k = keys written.
    pub fn write_keys(&self, ops: Vec<(Symbol, Option<Value>)>) {
        write_cell_respecting_reads(self.cell(), PendingWrite::Delta(ops));
    }

    /// Drop every attribute (breaking any `Gc` edge out of this object) — the
    /// GC collector's cycle-sever for a proven-garbage `Instance` node (§11
    /// step 8/9). The attribute cell is interior-mutable, so this is a plain
    /// (Stacked-Borrows-sound) write.
    pub fn clear_gc_edges(&self) {
        let owner = self.owner();
        write_attrs(&owner.core().attributes).clear();
        // A pending source holds no edges; dropping it keeps a severed object
        // from growing attributes back.
        if let Some(side) = owner.side()
            && let Ok(mut side) = side.write()
        {
            side.lazy = None;
            side.rakuast_base = None;
        }
        owner
            .lazy_pending
            .store(false, std::sync::atomic::Ordering::Release);
    }

    /// Mutate one attribute in place under the write lock, returning the
    /// closure's result. Returns `None` if the key is absent. Replaces the old
    /// `get_mut` (which cannot hand out a `&mut` past the guard).
    pub fn with_attr_mut<K: AttrKey, R>(
        &self,
        key: K,
        f: impl FnOnce(&mut Value) -> R,
    ) -> Option<R> {
        let mut guard = write_attrs(self.cell());
        guard.get_mut(key).map(f)
    }

    /// Insert `value` only if `key` is absent (the `entry(..).or_insert(..)`
    /// idiom), in place under the write lock.
    pub fn insert_if_absent<K: AttrKey>(&self, key: K, value: Value) {
        write_attrs(self.cell()).entry(key).or_insert(value);
    }

    /// Assign `value` at `key` the way [`AttrMap::insert_through`] does (through
    /// a `:=`-bound `ContainerRef` slot), in place under one write lock. When
    /// this thread holds a read guard on the cell, the write is queued exactly
    /// as [`Self::commit_attrs`] queues one, rather than self-deadlocking.
    ///
    /// `nqp::bindattr` used to clone the whole map, insert, and commit the clone
    /// back -- O(attributes) per bind for a one-key write (#9134).
    // Cost: O(1).
    pub fn bind_attr_through<K: AttrKey + Copy>(&self, key: K, value: Value) {
        let addr = cell_addr(self.cell());
        if HELD_READ_CELLS.with(|c| c.borrow().contains(&addr)) {
            let mut map = self.to_map();
            map.insert_through(key, value);
            self.commit_attrs(map);
            return;
        }
        write_attrs(self.cell()).insert_through(key, value);
    }

    /// Replace the attribute `key` with `value` (a bind: the value is the
    /// container itself), in place under one write lock, queued the way
    /// [`Self::bind_attr_through`] queues one when this thread holds a read
    /// guard on the cell.
    // Cost: O(1).
    pub fn bind_attr_replace<K: AttrKey + Copy>(&self, key: K, value: Value) {
        let addr = cell_addr(self.cell());
        if HELD_READ_CELLS.with(|c| c.borrow().contains(&addr)) {
            let mut map = self.to_map();
            map.insert(key, value);
            self.commit_attrs(map);
            return;
        }
        write_attrs(self.cell()).insert(key, value);
    }

    /// Store `value` in declared slot `slot` of an instance laid out by layout
    /// `layout_id`, the way [`Self::store_through_container`] stores by key --
    /// the write half of a per-site attribute cache hit (ADR-0121 D3). Returns
    /// the slot's storage key, or hands `value` back when the instance is not
    /// (or no longer) in that shape: another layout, an undeclared attribute
    /// that could outrank the slot, or an absent slot.
    // Cost: O(1).
    pub fn store_slot_through(
        &self,
        layout_id: u32,
        slot: usize,
        value: Value,
    ) -> Result<Symbol, Value> {
        let mut guard = write_attrs(self.cell());
        let Some(key) = guard
            .layout()
            .filter(|l| l.id() == layout_id)
            .map(|l| l.key_at(slot))
        else {
            return Err(value);
        };
        if guard.has_undeclared() {
            return Err(value);
        }
        match guard.slot_mut(slot) {
            Some(held) => {
                if let ValueView::ContainerRef(cell) = held.view()
                    && !held.container_ref_is_itemized()
                {
                    let mut content = cell.lock().unwrap_or_else(|e| e.into_inner());
                    if content.is_hash_entry_ref_value() {
                        drop(content);
                        let cell = cell.clone();
                        drop(guard);
                        Value::store_through_cell(&cell, &value);
                    } else {
                        *content = value;
                    }
                } else {
                    *held = value;
                }
                Ok(key)
            }
            None => Err(value),
        }
    }

    /// What the declaration behind `slot` of the layout `layout_id` lets a
    /// store skip; `None` when this object has another layout.
    // Cost: O(1).
    pub fn slot_store_kind(&self, layout_id: u32, slot: usize) -> Option<super::AttrStoreKind> {
        self.as_map()
            .layout()
            .filter(|l| l.id() == layout_id)
            .map(|l| l.store_kind(slot))
    }

    /// `$!x := ...`: `slot` of the layout `layout_id` holds the container
    /// `cell` from now on, and `marker` says whether the attribute is bound to
    /// a value (`by_value`) and so has no container. Answers the storage key
    /// and what the slot held, for the caller to drop outside the lock; `None`
    /// with nothing written when this object has another layout.
    // Cost: O(1) expected.
    pub fn bind_slot(
        &self,
        layout_id: u32,
        slot: usize,
        cell: Value,
        marker: Symbol,
        by_value: bool,
    ) -> Option<(Symbol, Value)> {
        let mut guard = write_attrs(self.cell());
        let key = guard
            .layout()
            .filter(|l| l.id() == layout_id)
            .map(|l| l.key_at(slot))?;
        let replaced = std::mem::replace(guard.slot_mut(slot)?, cell);
        if by_value {
            guard.insert(marker, Value::TRUE);
        } else if guard.has_undeclared() {
            guard.remove(marker);
        }
        Some((key, replaced))
    }

    /// [`Self::store_slot_through`] for the `$!x = <inert scalar>` lane: the
    /// store happens only when the layout's declaration of the slot settles
    /// every check the general store would run ([`super::AttrStoreKind`]) and
    /// the slot holds a plain scalar or a container that takes `value` as it
    /// is ([`super::attr_cell_store`]). Anything else hands `value` back untouched for the general path. A typed declaration is
    /// honoured only when `allow_typed` (no user `subset` can have redirected
    /// the constraint's name).
    // Cost: O(1).
    pub fn store_slot_checked(
        &self,
        layout_id: u32,
        slot: usize,
        value: Value,
        allow_typed: bool,
    ) -> Result<Symbol, Value> {
        let mut guard = write_attrs(self.cell());
        let Some((key, kind)) = guard
            .layout()
            .filter(|l| l.id() == layout_id)
            .map(|l| (l.key_at(slot), l.store_kind(slot)))
        else {
            return Err(value);
        };
        if (kind.is_typed() && !allow_typed) || !kind.accepts(&value) || guard.has_undeclared() {
            return Err(value);
        }
        match guard.slot_mut(slot) {
            Some(held) if super::attr_cell_store::takes(held, &value, allow_typed) => {
                super::attr_cell_store::put(held, value);
                Ok(key)
            }
            _ => Err(value),
        }
    }

    /// [`Self::store_slot_checked`] for several slots of one instance as one
    /// step: every `(slot, value)` is checked first under the write lock, and
    /// only when all pass are they all stored. On any refusal nothing is
    /// written and the values are handed back (a phase-step kernel's commit,
    /// ADR-22710 D3). The storage keys, in order, on success. Bit `i` of
    /// `admitted` says the caller checked item `i` against its declared type.
    // Cost: O(k), k = slots.
    pub fn store_slots_checked(
        &self,
        layout_id: u32,
        items: Vec<(usize, Value)>,
        allow_typed: bool,
        admitted: u64,
    ) -> Result<Vec<Symbol>, Vec<(usize, Value)>> {
        let mut guard = write_attrs(self.cell());
        let Some(layout) = guard.layout().filter(|l| l.id() == layout_id).cloned() else {
            return Err(items);
        };
        if guard.has_undeclared() {
            return Err(items);
        }
        let ok = items.iter().enumerate().all(|(i, (slot, value))| {
            let kind = layout.store_kind(*slot);
            ((i < 64 && admitted >> i & 1 == 1)
                || (!kind.is_typed() || allow_typed) && kind.accepts(value))
                && guard
                    .slot_mut(*slot)
                    .is_some_and(|held| super::attr_cell_store::takes(held, value, allow_typed))
        });
        if !ok {
            return Err(items);
        }
        let mut keys = Vec::with_capacity(items.len());
        for (slot, value) in items {
            keys.push(layout.key_at(slot));
            if let Some(held) = guard.slot_mut(slot) {
                super::attr_cell_store::put(held, value);
            }
        }
        Ok(keys)
    }

    /// Store `value` at `key`, writing *through* a promoted `ContainerRef` cell
    /// when the slot holds one instead of replacing it.
    ///
    /// An ITEMIZED cell is not such a promotion: it is a `$obj.w = @src` value
    /// share (Slice 2e, `vm/vm_attr_share.rs`) whose cell the source variable
    /// also holds, so `$!w = v` rebinds the Scalar and leaves `@src` alone.
    ///
    /// A slot promoted by [`Self::promote_attr_to_container`] is the attribute's
    /// Scalar: `$!x = v` assigns into it, so every alias handed out
    /// (a `:=`-bound name, an `is rw` method result, an `is rw` argument) keeps
    /// observing the attribute. Replacing the slot instead would silently
    /// disconnect every one of them at the first internal write.
    pub fn store_through_container<K: AttrKey + Copy>(&self, key: K, value: Value) {
        let mut guard = write_attrs(self.cell());
        match guard.get_mut(key) {
            Some(slot) => {
                if let ValueView::ContainerRef(cell) = slot.view()
                    && !slot.container_ref_is_itemized()
                {
                    if cell.lock().is_ok_and(|held| held.is_hash_entry_ref_value()) {
                        // Bound to an element that does not exist yet
                        // (`$!x := %h<new>`): the store makes it.
                        let cell = cell.clone();
                        drop(guard);
                        Value::store_through_cell(&cell, &value);
                    } else {
                        cell.store(value);
                    }
                } else {
                    *slot = value;
                }
            }
            None => {
                guard.insert(key, value);
            }
        }
    }

    /// Promote the attribute at `key` to a shared `ContainerRef` cell (in place,
    /// under a single write lock) and return the cell value. If the slot already
    /// holds a `ContainerRef`, the existing cell is returned — repeated `:=`
    /// binds / `.VAR` chains on the same attribute alias one container. An
    /// absent key materializes as a fresh cell holding `Nil`. This gives an
    /// accessor result container identity: writes through the accessor and reads
    /// through the bound alias observe the same slot.
    pub fn promote_attr_to_container<K: AttrKey + Copy>(&self, key: K) -> Value {
        self.promote_attr_inner(key, false)
    }

    /// [`Self::promote_attr_to_container`] for an `is rw` accessor result: a
    /// `Proxy`-bound attribute (`$!a := Proxy.new(...)`) IS its own container,
    /// so it is handed back as is -- a Scalar cell around it would hide its STORE.
    pub fn promote_attr_to_rw_result<K: AttrKey + Copy>(&self, key: K) -> Value {
        self.promote_attr_inner(key, true)
    }

    fn promote_attr_inner<K: AttrKey + Copy>(&self, key: K, keep_proxy: bool) -> Value {
        let mut guard = write_attrs(self.cell());
        match guard.get_mut(key) {
            Some(slot) => {
                if keep_proxy && slot.is_proxy_value() {
                    return slot.clone();
                }
                // An itemized cell is a `$obj.w = @src` VALUE share (Slice 2e,
                // `vm/vm_attr_share.rs`) that the source variable holds too, not
                // the attribute's own Scalar. Give the attribute a Scalar cell
                // of its own around it, so a bound alias (`my $x := $o.w; $x =
                // 5`) rebinds the attribute instead of overwriting `@src`, while
                // reads still collapse through to the shared, itemized value.
                if slot.container_ref_is_itemized() {
                    let share = std::mem::replace(slot, Value::Nil);
                    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(share));
                    *slot = Value::ContainerRef(cell.clone());
                    return Value::ContainerRef(cell);
                }
                if let ValueView::ContainerRef(cell) = slot.view() {
                    return Value::ContainerRef(cell.clone());
                }
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(std::mem::replace(
                    slot,
                    Value::Nil,
                )));
                *slot = Value::ContainerRef(cell.clone());
                Value::ContainerRef(cell)
            }
            None => {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::Nil));
                guard.insert(key, Value::ContainerRef(cell.clone()));
                Value::ContainerRef(cell)
            }
        }
    }

    /// Phase 3 registry-removal: replace the whole attribute map in place through
    /// this instance's shared cell, deadlock-safe with respect to a same-thread
    /// read guard (see [`write_cell_respecting_reads`]). Because every alias of the
    /// instance shares this `crate::gc::Gc<InstanceAttrs>` cell, the new map is visible
    /// everywhere — in this frame, any caller frame, a `ContainerRef`-boxed
    /// capture, a role `Mixin`, or a nested attribute of another instance. This is
    /// the in-place replacement for the legacy id→cell registry writeback
    /// (`overwrite_instance_bindings_by_identity` / `update_instance_cell`), which
    /// computed an updated `HashMap` and looked the cell up by id.
    pub fn commit_attrs(&self, map: AttrMap) {
        write_cell_respecting_reads(self.cell(), PendingWrite::Replace(map));
    }

    /// Commit only what actually changed, instead of replacing the whole map.
    ///
    /// `before` is the [`AttrMap::bits_image`] of the map as it was read, and
    /// `updated` is the map the caller produced from it. Keys whose boxed word is
    /// unchanged are left alone; keys that were added or rewritten are stored;
    /// keys that were in `before` and are gone from `updated` are removed. The
    /// whole delta goes in under **one** write lock.
    ///
    /// This is what makes a read-modify-write over the attribute map safe to run
    /// concurrently on one instance. [`Self::commit_attrs`] replaces the map, so
    /// the snapshot-dispatch-commit shape every mutable *native* method goes
    /// through (`Interpreter::call_native_instance_method_mut_in_place`) silently threw
    /// away any key another thread committed in between: two threads on one
    /// `Proc::Async` would lose `.start`'s `started`/`pid` to a concurrent
    /// `.ready`, and `.kill` would then throw `X::Proc::Async::MustBeStarted`
    /// (tokuhirom/mutsu#7923). A key *neither* side touched is not in the delta at
    /// all, so the other thread's write survives.
    ///
    /// Tie-break when both threads rewrote the same key: last commit wins. There
    /// is no happens-before between them to prefer, and it matches what a single
    /// write lock per key would have given.
    pub fn commit_attrs_delta(&self, before: &AttrBits, updated: &AttrMap) {
        let mut ops: Vec<(Symbol, Option<Value>)> = Vec::new();
        // How many of `updated`'s keys were also in `before`. Removals exist iff
        // that overlap is smaller than `before` — so the usual case (a method that
        // only inserts or rewrites) never scans `before` at all.
        let mut overlap = 0usize;
        for (key, value) in updated.iter() {
            match before.bits(*key) {
                Some(bits) => {
                    overlap += 1;
                    if bits != value.nanbox_bits() {
                        ops.push((*key, Some(value.clone())));
                    }
                }
                None => ops.push((*key, Some(value.clone()))),
            }
        }
        if overlap < before.len() {
            for key in before.keys() {
                if !updated.contains_key(*key) {
                    ops.push((*key, None));
                }
            }
        }
        if ops.is_empty() {
            return;
        }
        write_cell_respecting_reads(self.cell(), PendingWrite::Delta(ops));
    }

    /// Phase 3 cell-CAS: atomically compare-and-swap one attribute under a
    /// single write lock. When `matches(current)` returns true the new value is
    /// stored; returns `(current, swapped)`. The cell's write lock is the
    /// atomic primitive for cross-thread `cas`/atomic ops on instance
    /// attributes — every alias of the instance shares this cell, so the swap
    /// is immediately visible everywhere (no shared_vars side channel).
    pub fn compare_and_swap<K: AttrKey + Copy>(
        &self,
        key: K,
        matches: impl FnOnce(&Value) -> bool,
        new: Value,
    ) -> (Value, bool) {
        let mut guard = write_attrs(self.cell());
        let current = guard.get(key).cloned().unwrap_or(Value::Nil);
        let swapped = matches(&current);
        if swapped {
            guard.insert(key, new);
        }
        (current, swapped)
    }

    /// Replaces the machine integer that the first of `keys` the instance has
    /// holds by what `f` makes of it, under a single write lock, and answers
    /// what was there and what `f` gave. `f` may answer `None` to leave it.
    /// `None`, with nothing changed, when it holds anything else.
    // Cost: O(1), one lock.
    pub fn update_int(
        &self,
        keys: [Symbol; 2],
        f: impl FnOnce(i64) -> Option<i64>,
    ) -> Option<(i64, Option<i64>)> {
        let mut guard = write_attrs(self.cell());
        let key = keys.into_iter().find(|key| guard.contains_key(*key))?;
        let held = guard.get(key)?.as_int()?;
        let next = f(held);
        if let Some(next) = next {
            guard.insert(key, Value::int(next));
        }
        Some((held, next))
    }

    /// Phase 3 cell-CAS: atomically read-modify-write one attribute under a
    /// single write lock (atomic add / increment / decrement). Returns
    /// `(old, new)`; an error from `f` leaves the attribute unchanged.
    pub fn fetch_update<K: AttrKey + Copy>(
        &self,
        key: K,
        f: impl FnOnce(&Value) -> Result<Value, RuntimeError>,
    ) -> Result<(Value, Value), RuntimeError> {
        let mut guard = write_attrs(self.cell());
        let current = guard.get(key).cloned().unwrap_or(Value::Nil);
        let next = f(&current)?;
        guard.insert(key, next.clone());
        Ok((current, next))
    }

    /// Build an alias node of `this`'s object that carries a different
    /// `class_name` (rebless / role mixin): it forwards every access to the
    /// owning node, which it keeps alive (ADR-19510 D1). Only the class tag
    /// differs. The alias never queues a DESTROY of its own: the owner, which
    /// always outlives it, does.
    // Cost: O(1).
    pub(super) fn with_class(this: &crate::gc::Gc<InstanceAttrs>, class_name: Symbol) -> Self {
        let owner = match &this.home {
            InstanceHome::Own(_) => crate::gc::Gc::clone(this),
            InstanceHome::Alias(owner) => crate::gc::Gc::clone(owner),
        };
        if class_name == crate::symbol::wk::signature() {
            super::signature::sig_instance_born(this.id);
        }
        Self {
            class_name: std::sync::atomic::AtomicU32::new(class_name.raw()),
            home: InstanceHome::Alias(owner),
            id: this.id,
            queue_destroy: false,
            registered: false,
            lazy_pending: std::sync::atomic::AtomicBool::new(false),
            finalized: std::sync::atomic::AtomicBool::new(false),
        }
    }
}

impl PartialEq for InstanceAttrs {
    fn eq(&self, other: &Self) -> bool {
        if std::ptr::eq(self.cell(), other.cell()) {
            return true;
        }
        *read_attrs(self.cell()) == *read_attrs(other.cell())
    }
}

impl InstanceAttrs {
    /// Queue this instance's Raku `DESTROY` (once). Shared by Rust `Drop`
    /// (GC-off: fires at refcount death; GC-on: fires at the node's eventual
    /// memory drop) and `Trace::finalize` (GC-on: fires at last-live-handle
    /// drop or at cycle reclaim, while the attributes are still intact) —
    /// whichever runs first wins via the `finalized` once-flag, which also
    /// guards the `live_instance_refcounts` bookkeeping from double-decrement.
    // Cost: O(1) for an instance born with no DESTROY to run (inline test);
    // otherwise O(1) plus queueing a copy of the attributes.
    #[inline]
    pub fn finalize_destroy(&self) {
        if self.queue_destroy {
            self.finalize_destroy_queued();
        }
    }

    /// [`Self::finalize_destroy`] for an instance born with DESTROY applying.
    #[inline(never)]
    fn finalize_destroy_queued(&self) {
        if self
            .finalized
            .swap(true, std::sync::atomic::Ordering::SeqCst)
        {
            return;
        }
        // Suppress recursive DESTROY queuing when we're already inside a DESTROY handler
        if is_in_destroy_handler() {
            return;
        }
        if !node_death_queues_destroy(self.id, self.registered) {
            return;
        }
        // Nothing in this program declares a user `DESTROY`, so the queued item
        // could only be walked and thrown away. Checked AFTER the refcount
        // bookkeeping above (skipping that would leak `live_instance_refcounts`
        // entries). With `queue_destroy` decided at birth
        // (`destroy_applies_at_birth`) this cannot fail for an instance that
        // got this far; it stays as a guard.
        if !super::any_destroy_method_declared() {
            return;
        }
        let _ = PENDING_INSTANCE_DESTROYS.try_with(|pending| {
            pending.borrow_mut().push(PendingInstanceDestroy {
                class_name: self.class_name(),
                attributes: read_attrs(&self.core().attributes).clone(),
                id: self.id,
            });
        });
    }
}

impl Drop for InstanceAttrs {
    fn drop(&mut self) {
        if self.class_name() == crate::symbol::wk::signature() {
            super::signature::sig_instance_died(self.id);
        }
        self.finalize_destroy();
    }
}

mod native_store;

#[cfg(test)]
mod tests;
