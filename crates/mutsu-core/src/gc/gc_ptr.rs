//! GC Level 1a managed-pointer primitive: [`Gc<T>`], its Bacon-Rajan node
//! header, the [`Trace`] trait, and the process-global cycle-candidate buffer
//! (ADR-0001 / ADR-0002, `docs/gc-level1-detailed-design.md` §5.1 / §9.1 /
//! §11 step 4).
//!
//! The *type machinery* the Bacon-Rajan synchronous cycle collector
//! (`gc::collect`) runs on:
//!
//! - [`Gc<T>`] — an `Arc`-backed managed pointer. `Arc` supplies allocation,
//!   `Send + Sync`, and the unsizing coercion to the type-erased [`ErasedGc`];
//!   the added [`GcHeader`] carries the Bacon-Rajan node state (the trial
//!   deletion's scratch count, a color, and a `buffered` flag). The `Arc`'s
//!   strong count is the node's only reference count (ADR-19599 D3).
//! - [`Trace`] — a node's ability to hand its direct `Gc` children to the
//!   collector. Object-safe so `GcBox<dyn Trace>` can be buffered type-erased.
//! - the process-global candidate buffer — where a drop that leaves the node
//!   with surviving handles records it as a possible cycle root (§4.2 / §5.2).
//!   The buffer holds **`Weak` handles** ([`ErasedWeakGc`]), so buffering never
//!   extends a node's lifetime: a candidate that later dies a plain refcount
//!   death is freed inline at that drop (exactly like `MUTSU_GC=off`), and its
//!   dead buffer entry simply fails to upgrade at the next drain. Only genuine
//!   cycle garbage — which keeps itself alive by definition — survives to be
//!   trial-deleted. (A strong-`Arc` buffer retained every dead acyclic
//!   container until the next collect: grammar-parse workloads held ~3.6x RSS
//!   in dead `Match` trees — `docs/grammar-parse-gc-churn.md`.)
//!
//! State of the migration (§11 step 5 — COMPLETE, layer 3a shipped):
//! - Every container-kind variant is `Gc<_>`: `Hash`/`Array`/`ContainerRef`
//!   (first wave), `Set`/`Bag`/`Mix` (#4117), `Sub`/`Instance` attributes
//!   (#4123), `Promise`/`Channel` (#4127), `LazyList` (#4125). Scalar variants
//!   stay GC-free per the ADR-0001 type filter. The [`ContainerMakeMut`] bridge
//!   remains for shared macros generic over `Arc` (immutable wrappers) and `Gc`.
//! - The synchronous trial-deletion collector (`gc::collect`) runs at VM
//!   safepoints (`gc::safepoint`) under the ADR-0003 adaptive threshold.
//!   **`MUTSU_GC` defaults to on** (ADR-0003 §5, 2026-07-05); `MUTSU_GC=off`
//!   disarms safepoints and leaves the candidate buffer empty, so a run pays
//!   just an atomic refcount op per container clone/drop.

use std::cell::UnsafeCell;
use std::mem::ManuallyDrop;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU32, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use super::stats::{record_gc_candidate_dedup_hit, record_gc_candidate_push};

/// Bacon-Rajan node color (design doc §5.1's "color / state").
///
/// Only `Black`/`Purple` are set outside a collection: a live node is `Black`,
/// and a node flagged as a possible cycle root when a `Gc` handle to it is
/// dropped is `Purple`. `Gray`/`White` are the transient trial-deletion states
/// the collector (`gc::collect`) uses while scanning a candidate subgraph.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(u8)]
pub enum Color {
    /// In use / live.
    Black = 0,
    /// Possible member of a cycle — buffered as a collection candidate.
    Purple = 1,
    /// Being scanned by trial-deletion.
    Gray = 2,
    /// Provisionally garbage during trial-deletion.
    White = 3,
}

impl Color {
    fn from_u8(v: u8) -> Color {
        match v {
            1 => Color::Purple,
            2 => Color::Gray,
            3 => Color::White,
            _ => Color::Black,
        }
    }
}

/// A GC-managed node's ability to expose its direct `Gc` children.
///
/// Object-safe (`&mut dyn FnMut` visitor, no generic method) so that
/// `GcBox<dyn Trace>` is a valid type — the candidate buffer stores nodes
/// type-erased as [`ErasedGc`]. A leaf node with no `Gc` children implements
/// this as an empty body. `Send + Sync` supertraits keep [`ErasedGc`]
/// (`Arc<GcBox<dyn Trace>>`) thread-shareable, matching the `Arc`-based
/// cross-thread `Value` model (ADR-0001 §3-4).
pub trait Trace: Send + Sync {
    /// Invoke `visit` once per direct `Gc` child of this node.
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc));

    /// Drop this node's outgoing `Gc` edges, breaking any cycle it is part of.
    ///
    /// Called by the collector (`gc::collect`) ONLY on a node it has proven to
    /// be unreachable garbage, and ONLY inside a `CollectGuard` window (so the
    /// resulting `Gc::drop`s are inert — see `Gc`'s `Drop`). The `&mut self` is
    /// obtained by the collector through the backing `Arc` (see
    /// [`gc_drop_edges`]). The default clears nothing (scalar leaves have no
    /// `Gc` edges); container nodes override it to clear their `Value`-holding
    /// collections.
    fn drop_gc_edges(&mut self) {}

    /// Called on the node every time a `&mut` to it is handed out for an
    /// in-place write ([`gc_contents_mut`], [`Gc::make_mut`]'s in-place path),
    /// before the write. A node that a lock-free reader validates against a
    /// version bumps it here (ADR-18637 S1, `ArrayData`); the default does
    /// nothing.
    // Cost: O(1).
    #[inline]
    fn note_mutable_access(&self) {}

    /// Run this node's *value-level* finalizer (Raku `DESTROY` queueing), once
    /// per node death. Decouples language-level finalization from Rust `Drop`:
    /// with GC on, a node's memory drop can be deferred onto the collector
    /// thread (a mid-collect upgraded handle, or a reclaimed cycle member), so
    /// waiting for `Drop` would run `DESTROY` at the wrong place or not at all.
    ///
    /// Called from exactly two places, both on an interpreter thread:
    /// - `Gc::drop`, when the *last live handle* goes away (GC on; the memory
    ///   may live on in the candidate buffer) — the prompt refcount-death path.
    /// - the collector's reclaim pass, on proven cycle garbage, BEFORE
    ///   `drop_gc_edges` clears the node (so a `DESTROY` submethod still sees
    ///   the attributes).
    ///
    /// Implementations must be idempotent (guard with an internal once-flag):
    /// the eventual Rust `Drop` of the value typically funnels into the same
    /// logic for the GC-off path. The default does nothing (only `Instance`
    /// attributes carry a Raku destructor).
    fn finalize(&self) {}

    /// Whether [`finalize`](Trace::finalize) would do work that clones this
    /// node's edges (an `Instance` queuing a `DESTROY` snapshot of its
    /// attributes). The collector uses it to rebalance the strong counts around
    /// the finalizer in `reclaim`; the default `false` costs nothing.
    fn finalize_clones_edges(&self) -> bool {
        false
    }

    /// Whether this node has no outgoing `Gc` edge *right now*, so that it
    /// cannot be on any cycle at this moment. `Gc::drop` does not buffer such
    /// a node as a cycle-root candidate (Bacon-Rajan's "green", acyclic
    /// nodes, decided per drop rather than per type).
    ///
    /// Why skipping is sound: a cycle becomes garbage only when the last
    /// reference into it from outside is dropped, and that drop leaves the
    /// dropped member's count above zero (the cycle still holds it), so it is
    /// a survivor-drop of a node that, being on the cycle, has an outgoing
    /// edge at that moment -- a drop this method answers `false` for. A node
    /// that gains an edge after an earlier skipped drop is decided again at
    /// its next drop. An answer that races a concurrent store (unsynchronized
    /// code writing a container another thread drops) can at worst defer a
    /// collection, never free a live node.
    ///
    /// Must be cheap and must not block: it runs inside `Gc::drop`, possibly
    /// while the caller holds this node's own lock. The default `false`
    /// (always buffer) is right for every node that does not override it.
    fn currently_acyclic(&self) -> bool {
        false
    }

    /// [`currently_acyclic`](Trace::currently_acyclic) as the collector asks
    /// it of a drained candidate, before trial deletion: a candidate with no
    /// outgoing edge cannot be on a cycle and is dropped from the scan (the
    /// same soundness argument; a later edge is decided again at the node's
    /// next survivor-drop). A node whose check is too costly to run on every
    /// drop of a reused handle answers it only here and leaves
    /// `currently_acyclic` at its conservative default. Defaults to
    /// `currently_acyclic`.
    fn acyclic_at_collect(&self) -> bool {
        self.currently_acyclic()
    }
}

/// Bacon-Rajan node header stored alongside the value inside a [`GcBox`].
struct GcHeader {
    /// Trial deletion's scratch count, meaningful only inside a collect's
    /// stop-the-world (ADR-19599 D3). The mutators never touch it: the node's
    /// one reference count is the backing `Arc`'s strong count. A collect
    /// seeds it for every node it reaches as that count net of the collector's
    /// own handles (`gc::collect::seed_scratch_counts`), then decrements and
    /// restores it while scanning — so scanning never frees live memory.
    strong: AtomicUsize,
    /// Current [`Color`], stored as its `u8` discriminant.
    color: AtomicU8,
    /// Whether this node is currently sitting in the candidate buffer. Prevents
    /// the same node being buffered twice (design doc §5.2 allows duplicates,
    /// but deduping keeps the buffer bounded and the dedup counter meaningful).
    buffered: AtomicBool,
    /// Where the node's candidate entry sits while it is buffered
    /// (`candidate_slot`, ADR-22946 D3): its index in its address's young
    /// shard, or in the old pool with `OLD_SLOT` set; `NO_SLOT` otherwise. A
    /// hint, checked against the entry before use: a drain leaves it stale.
    slot: AtomicU32,
}

impl GcHeader {
    /// Header for a brand-new live node (`Black`, unbuffered; the scratch
    /// count is written by the next collect that reaches it). Shared by `Gc::new` and the copy-on-write clone in
    /// `Gc::make_mut`.
    fn fresh() -> GcHeader {
        GcHeader {
            strong: AtomicUsize::new(0),
            color: AtomicU8::new(Color::Black as u8),
            buffered: AtomicBool::new(false),
            slot: AtomicU32::new(super::candidate_slot::NO_SLOT),
        }
    }
}

/// Heap allocation backing a [`Gc<T>`]: the node header plus the value. `T` is
/// `?Sized` so `GcBox<dyn Trace>` (the erased form) is nameable.
///
/// The payload lives in an [`UnsafeCell`] so the aliased, identity-preserving
/// in-place container write ([`gc_contents_mut`]) can hand out a `&mut` with
/// **valid provenance** even while shared `&` reads (via [`Gc`]'s [`Deref`](std::ops::Deref)) into
/// the same node are live — the one thing the pre-ADR-0013 `Gc::as_ptr as *mut`
/// cast could not give (a Stacked/Tree Borrows violation). This is the
/// UnsafeCell-at-GcBox realization of ADR-0013's mechanism 2b: it makes **every**
/// `Gc<T>` interior-mutable at the primitive, so the ~51 `gc_contents_mut` sites
/// become sound with no change to the `Value` representation. `UnsafeCell` is
/// `#[repr(transparent)]`, so the box layout and `size_of` are unchanged, and it
/// coerce-unsizes (`GcBox<T>` → `GcBox<dyn Trace>`) exactly as the bare `T` did.
///
/// The residual cross-thread data race (a genuinely-shared node mutated from two
/// OS threads) is unchanged — still governed by the `__mutsu_atomic_arr::` /
/// `shared_vars` lane discipline and deferred to ADR-0001 layer 3c.
pub struct GcBox<T: ?Sized> {
    header: GcHeader,
    value: UnsafeCell<T>,
}

// `UnsafeCell<T>` is `!Sync`, which would strip `GcBox` (and thus `ErasedGc =
// Arc<GcBox<dyn Trace>>`) of the `Sync` the cross-thread `Value` model needs.
// SAFETY: this restores the exact `Sync` posture the pre-UnsafeCell `GcBox<T>`
// (with a bare `T: Trace: Sync` payload) already had; the interior mutability
// does not add any cross-thread mutation that was not already reachable through
// the old raw-pointer `gc_contents_mut`, whose cross-thread writes remain routed
// through the synchronized shared-store lanes (ADR-0013 §1.3-2). `Send` is left
// to auto-derive (`UnsafeCell<T>: Send` when `T: Send`).
unsafe impl<T: ?Sized + Sync> Sync for GcBox<T> {}

impl<T: ?Sized> GcBox<T> {
    /// Shared read of the payload. For read/trace/finalize access; the returned
    /// `&T` shares provenance with the `UnsafeCell`, compatible with a concurrent
    /// aliased `&mut` from [`raw_value_ptr`](GcBox::raw_value_ptr) (Raku container
    /// identity) under the UnsafeCell contract.
    #[inline]
    fn val(&self) -> &T {
        // SAFETY: a shared borrow of the cell's contents; see the type docs.
        unsafe { &*self.value.get() }
    }

    /// Raw `*mut T` to the payload, provenance-valid for an aliased in-place
    /// write (via `UnsafeCell::raw_get`, no intermediate reference). Backs
    /// `Gc::as_ptr` / `gc_contents_mut` and the collector's `&mut` paths.
    #[inline]
    fn raw_value_ptr(this: *const GcBox<T>) -> *mut T {
        // SAFETY: `this` points at a live `GcBox`; projecting to `value` and
        // calling `raw_get` forms no reference, so it composes with the
        // aliased `*mut` write without a Stacked-Borrows conflict.
        unsafe { UnsafeCell::raw_get(std::ptr::addr_of!((*this).value)) }
    }
}

/// Type-erased managed node, as handled by the collector.
pub type ErasedGc = Arc<GcBox<dyn Trace>>;

/// Non-owning candidate-buffer entry. The buffer deliberately holds `Weak`
/// handles so a buffered node's lifetime is governed by refcounting alone:
/// acyclic garbage is freed the moment its last live handle drops, and only
/// self-sustaining cycle garbage is still upgradeable at drain time.
pub type ErasedWeakGc = std::sync::Weak<GcBox<dyn Trace>>;

/// A garbage-collected managed pointer (Bacon-Rajan level-1, ADR-0001).
///
/// Cloneable and `Send + Sync` (both inherited from the backing `Arc`). The
/// `Arc`'s strong count is the node's only reference count (ADR-19599 D3):
/// cloning is one increment, and dropping is one decrement. The last-handle
/// drop finalizes the value and lets the `Arc` free the allocation, while a
/// drop-with-survivors flags the node as a possible cycle root.
///
/// `ManuallyDrop` so that `Drop` can take the `Arc` by value and release it
/// with `Arc::into_inner`, whose answer (was this the last handle?) is the
/// atomic decrement's own.
pub struct Gc<T: Trace + 'static> {
    inner: ManuallyDrop<Arc<GcBox<T>>>,
}

/// A non-owning handle to a `Gc` node — the `Gc` analogue of `std::sync::Weak`,
/// backing `WeakSub`. Does not keep the node alive; `upgrade` returns a
/// live [`Gc`] handle (a new strong reference) only while the node still exists.
pub struct WeakGc<T: Trace + 'static> {
    inner: std::sync::Weak<GcBox<T>>,
}

impl<T: Trace + 'static> WeakGc<T> {
    /// A permanently-dangling weak handle (`Weak::new()`) whose [`upgrade`]
    /// always returns `None`. For initializing a weak slot that starts empty —
    /// e.g. a not-yet-set back-reference in a cycle-breaking design, where the
    /// forward link is a strong [`Gc`] and the back link is a `WeakGc` so the
    /// cycle never keeps itself alive.
    ///
    /// [`upgrade`]: WeakGc::upgrade
    #[cfg(test)]
    pub fn new() -> WeakGc<T> {
        WeakGc {
            inner: std::sync::Weak::new(),
        }
    }

    /// Whether two weak handles point at the same node (`Weak::ptr_eq`), for
    /// `WeakSub` identity comparison.
    pub fn ptr_eq(a: &WeakGc<T>, b: &WeakGc<T>) -> bool {
        std::sync::Weak::ptr_eq(&a.inner, &b.inner)
    }

    /// Backing-`Arc` strong count of the node (0 if it has been freed). Used by
    /// the consumed-LazyList registry to prune dead weak entries.
    pub fn strong_count(&self) -> usize {
        self.inner.strong_count()
    }

    /// Raw `*const T` to the pointee for identity comparison, or null if the node
    /// is gone. (`Weak::as_ptr` yields the `GcBox`; project the value.)
    pub fn as_ptr(&self) -> *const T {
        let box_ptr = self.inner.as_ptr();
        if box_ptr.is_null() {
            std::ptr::null()
        } else {
            // Identity address of the payload (through the `UnsafeCell`, which is
            // `repr(transparent)`, so the address is the value's).
            GcBox::raw_value_ptr(box_ptr)
        }
    }

    /// Consume the weak handle and return the raw `GcBox` address (the
    /// `Weak::into_raw` analogue), for the NaN-boxed `Value` payload
    /// (layer 3b-1). The address owns this handle's weak-count contribution
    /// until [`WeakGc::from_raw`] reconstitutes it.
    pub fn into_raw(this: WeakGc<T>) -> *const GcBox<T> {
        std::sync::Weak::into_raw(this.inner)
    }

    /// Reconstitute a weak handle from [`WeakGc::into_raw`] output.
    ///
    /// # Safety
    ///
    /// `ptr` must come from `WeakGc::into_raw` and carry exactly one
    /// outstanding weak ownership.
    pub unsafe fn from_raw(ptr: *const GcBox<T>) -> WeakGc<T> {
        WeakGc {
            inner: unsafe { std::sync::Weak::from_raw(ptr) },
        }
    }

    /// Reconstitute a strong [`Gc`] handle if the node is still alive.
    pub fn upgrade(&self) -> Option<Gc<T>> {
        self.inner.upgrade().map(|arc| Gc {
            inner: ManuallyDrop::new(arc),
        })
    }
}

#[cfg(test)]
impl<T: Trace + 'static> Default for WeakGc<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: Trace + 'static> Clone for WeakGc<T> {
    fn clone(&self) -> Self {
        WeakGc {
            inner: self.inner.clone(),
        }
    }
}

impl<T: Trace + std::fmt::Debug + 'static> std::fmt::Debug for WeakGc<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "WeakGc(..)")
    }
}

// A weak handle carries no `T` by value, so it is `Send + Sync` on the backing
// `Weak`'s own guarantees (mirroring `WeakSub`'s old `Weak<SubData>`).
unsafe impl<T: Trace + 'static> Send for WeakGc<T> {}
unsafe impl<T: Trace + 'static> Sync for WeakGc<T> {}

impl<T: Trace + 'static> Gc<T> {
    /// Allocate a new managed node holding `value`, with one live handle.
    #[inline]
    pub fn new(value: T) -> Gc<T> {
        Gc {
            inner: ManuallyDrop::new(Arc::new(GcBox {
                header: GcHeader::fresh(),
                value: UnsafeCell::new(value),
            })),
        }
    }

    /// [`Self::new`] for a value that `init` builds: the node is allocated
    /// first and `init`'s result is written into it, so a large value (an
    /// object with its slots inline) is built where it will live instead of
    /// on the stack and then copied in (#22816).
    // Cost: one allocation plus `init`.
    #[inline]
    pub fn new_with(init: impl FnOnce() -> T) -> Gc<T> {
        let node = Arc::<GcBox<T>>::new_uninit();
        let value = init();
        // SAFETY: `new_uninit` just made `node` the only handle, so nothing
        // else can observe the box while it is written; it is fully written
        // before `assume_init`.
        let node = unsafe {
            (Arc::as_ptr(&node) as *mut GcBox<T>).write(GcBox {
                header: GcHeader::fresh(),
                value: UnsafeCell::new(value),
            });
            node.assume_init()
        };
        Gc {
            inner: ManuallyDrop::new(node),
        }
    }

    /// Keep this node for reuse instead of freeing it (ADR-22816): when this
    /// is the node's only handle, no weak handle exists, no collect is in
    /// progress and `retire` accepts the payload (and has released what it
    /// must not keep), the node comes back as a [`SpareNode`]. Otherwise the
    /// handle comes back untouched, for the caller to drop as usual.
    ///
    /// With no other handle and no weak handle nothing can observe the node
    /// any more, so skipping `finalize` is sound for a payload whose
    /// finalizer would do nothing; `retire` must refuse any other.
    // Cost: O(1) (a relaxed load; a CAS when the node is unique) plus `retire`.
    #[inline]
    pub fn try_into_spare(
        self,
        retire: impl FnOnce(&mut T) -> bool,
    ) -> Result<SpareNode<T>, Gc<T>> {
        let mut this = ManuallyDrop::new(self);
        // SAFETY: `this.inner` is taken exactly once, here, and `this` is
        // never dropped (it is `ManuallyDrop`), so the `Arc` has one owner.
        let mut inner = unsafe { ManuallyDrop::take(&mut this.inner) };
        // A buffered node's entry is a weak handle, which `get_mut` refuses:
        // take it out first (ADR-22946 D3).
        if Arc::strong_count(&inner) == 1
            && !collecting()
            && inner.header.buffered.load(Ordering::Relaxed)
        {
            super::candidate_slot::unlink_dying(node_addr(&inner), &inner.header.slot);
        }
        if Arc::strong_count(&inner) == 1
            && !collecting()
            && let Some(node) = Arc::get_mut(&mut inner)
            && retire(node.value.get_mut())
        {
            return Ok(SpareNode(inner));
        }
        Err(Gc {
            inner: ManuallyDrop::new(inner),
        })
    }

    /// A non-owning [`WeakGc`] handle to this node (the `Gc` analogue of
    /// `Arc::downgrade`), for `WeakSub`. A weak handle does not count
    /// toward the node staying alive, so a reference made weak (rather than a
    /// [`Gc`] clone) breaks any cycle it would otherwise close.
    pub fn downgrade(this: &Gc<T>) -> WeakGc<T> {
        WeakGc {
            inner: std::sync::Arc::downgrade(&this.inner),
        }
    }

    /// Number of live [`WeakGc`] handles observing this node. A node with weak
    /// observers but no strong handle keeps only its *allocation* alive (its
    /// value is dropped when the strong count hits 0), so an outstanding weak
    /// reference never resurrects reclaimed data — `upgrade` returns `None`.
    #[cfg(test)]
    pub fn weak_count(this: &Gc<T>) -> usize {
        Arc::weak_count(&this.inner)
    }

    /// Two handles point at the same node (`Arc::ptr_eq`). The GC container
    /// migration (§11 step 5) needs this to preserve mutsu's container identity
    /// checks that currently use `Arc::ptr_eq` on the backing `Arc`.
    pub fn ptr_eq(a: &Gc<T>, b: &Gc<T>) -> bool {
        Arc::ptr_eq(&a.inner, &b.inner)
    }

    /// Mutable access to the pointee IFF this is the only *live* handle to the
    /// node, judged by the node's one count. The collector holds no strong
    /// handle outside its stop-the-world (ADR-19599 D3), so a count of 1 is
    /// this handle. Returns `None` when shared.
    ///
    /// Production container mutation goes through [`gc_contents_mut`] /
    /// [`Gc::make_mut`]; this `Arc::get_mut` mirror is exercised by unit tests
    /// only (it documents the uniqueness contract `make_mut` shares).
    #[cfg(test)]
    pub fn get_mut(&mut self) -> Option<&mut T> {
        // Mutators never take `&mut` inside a collect's reclaim window: the
        // collector runs at a safepoint (no interpreter frame is mid-mutation)
        // and only its own `drop_gc_edges` runs under `CollectGuard`.
        debug_assert!(!collecting(), "Gc::get_mut during a collect reclaim window");
        if Arc::strong_count(&self.inner) == 1 {
            // SAFETY: sole live handle, so no other live-handle borrow into the
            // value exists. The `&mut` is derived from the payload's `UnsafeCell`
            // (`raw_value_ptr`), so it has valid provenance (ADR-0013).
            let p = GcBox::raw_value_ptr(Arc::as_ptr(&self.inner));
            Some(unsafe { &mut *p })
        } else {
            None
        }
    }

    /// The node's strong count (live `Gc` handles to it).
    pub fn strong_count(&self) -> usize {
        Arc::strong_count(&self.inner)
    }

    /// Raw `*const T` to the pointee, mirroring `Arc::as_ptr`. Used by
    /// `gc_contents_mut` for the
    /// deliberate aliased in-place container mutation the migration preserves.
    pub fn as_ptr(this: &Gc<T>) -> *const T {
        // Reach the payload through the backing Arc's stable address and the
        // value `UnsafeCell` (`raw_get`, no intermediate reference), so the
        // pointer carries interior-mutable provenance and the `*mut`-write in
        // `gc_contents_mut` is sound (ADR-0013), not a Stacked-Borrows conflict.
        GcBox::raw_value_ptr(Arc::as_ptr(&this.inner))
    }

    /// This node's current [`Color`]. Production code reads colors through the
    /// type-erased [`GcBox<dyn Trace>::gc_color`]; this typed mirror is for tests.
    #[cfg(test)]
    pub fn color(&self) -> Color {
        Color::from_u8(self.inner.header.color.load(Ordering::Relaxed))
    }

    /// Hand each direct `Gc` child of the pointee to `visit` (delegates to the
    /// value's [`Trace`] impl). Named to avoid clashing with `Trace::trace`.
    /// The collector traverses via the type-erased
    /// [`GcBox<dyn Trace>::gc_visit_children`]; this typed mirror is for tests.
    #[cfg(test)]
    pub fn trace_children(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        self.inner.val().trace(visit);
    }

    /// A type-erased [`ErasedGc`] handle to this node (a fresh `Arc` clone
    /// coerced to `dyn Trace`). This is how a parent node exposes a `Gc` child
    /// to the collector's tracer, and how a drained candidate is held during a
    /// collect. It counts as a handle like any other; the collector takes
    /// erased handles only under its stop-the-world and subtracts its own when
    /// it seeds the scratch counts (ADR-19599 D3).
    pub fn erased(&self) -> ErasedGc {
        let node: Arc<GcBox<T>> = Arc::clone(&self.inner);
        node
    }

    // ---- `Arc<T>` drop-in API (supplements the `ptr_eq`/`get_mut`/`make_mut`
    // added in #4112) --------------------------------------------------------
    //
    // The container migration (§11 step 5) rewrites the pre-GC `Arc::` calls on
    // `ArrayData`/`HashData` to their `Gc` equivalents. #4112 landed
    // `ptr_eq`/`get_mut`/`make_mut`; these two add the remaining `Arc::`
    // associated fns the migration's call sites use.

    /// `Arc::strong_count` analog in associated-fn form (the method
    /// [`Gc::strong_count`] returns the same value). Live GC handles only.
    pub fn strong_count_of(this: &Gc<T>) -> usize {
        Arc::strong_count(&this.inner)
    }

    // (`as_ptr` is defined once above, in raw-`addr_of` form — the earlier
    // reference-forming variant from the parallel #4113 branch was dropped in
    // the #4113/#4114 merge-dedup so `gc_contents_mut`'s `*mut` write stays
    // Stacked-Borrows clean.)

    /// Offer this node to the candidate buffer as a possible cycle root,
    /// bypassing the `MUTSU_GC` gate, so tests can seed a collect directly.
    #[cfg(test)]
    pub fn buffer_as_candidate(&self) {
        buffer_candidate(self.erased());
    }

    // ---- raw-pointer round-trip (NaN-boxing, layer 3b-1) --------------------
    //
    // The packed 8-byte `Value` representation stores a `Gc<T>` as the raw
    // address of its backing `GcBox<T>` allocation inside the box payload
    // (`src/value/nanbox`). These are the `Arc::into_raw`/`from_raw` analogues
    // that carry the handle's ownership (its GC-visible strong-count
    // contribution) across the integer round-trip. All Bacon-Rajan bookkeeping
    // stays in `Gc::clone`/`Gc::drop`, which the nanbox reconstructs and calls.

    /// Consume the handle and return the raw `GcBox` address, WITHOUT touching
    /// any refcount: the returned pointer owns this handle's strong-count
    /// contribution until [`Gc::from_raw`] reconstitutes it.
    pub fn into_raw(this: Gc<T>) -> *const GcBox<T> {
        // `Gc` has a `Drop` impl, so the field cannot be moved out directly;
        // suppress the drop and read the inner `Arc` out raw.
        let this = std::mem::ManuallyDrop::new(this);
        // SAFETY: `this` is never dropped, so the inner `Arc`'s ownership
        // transfers uniquely to the returned pointer.
        let inner = unsafe { std::ptr::read(&this.inner) };
        Arc::into_raw(ManuallyDrop::into_inner(inner))
    }

    /// Reconstitute a handle from [`Gc::into_raw`] output.
    ///
    /// # Safety
    ///
    /// `ptr` must come from `Gc::into_raw` and carry exactly one outstanding
    /// ownership (each `into_raw` result may be passed here at most once).
    pub unsafe fn from_raw(ptr: *const GcBox<T>) -> Gc<T> {
        Gc {
            inner: ManuallyDrop::new(unsafe { Arc::from_raw(ptr) }),
        }
    }
}

impl<T: Trace + Clone + 'static> Gc<T> {
    /// Copy-on-write mutable access, mirroring `Arc::make_mut` (which the
    /// container migration, §11 step 5, replaces at every `Arc::make_mut`
    /// site on `ArrayData`/`HashData`/...).
    ///
    /// If this is the only live handle, returns `&mut` to the existing value.
    /// Otherwise the value is cloned into a *fresh single-handle node* and this
    /// handle is retargeted to it — so the write is private to this handle and
    /// the previously-shared node is untouched.
    ///
    /// The old node simply loses this handle (a plain `Arc` release: it stays
    /// alive for the other handles, so there is nothing to finalize or buffer
    /// beyond what their own drops do).
    pub fn make_mut(&mut self) -> &mut T {
        // See `Gc::get_mut`: no `&mut` inside a collect's reclaim window.
        debug_assert!(
            !collecting(),
            "Gc::make_mut during a collect reclaim window"
        );
        // Uniqueness by the node's one count. The candidate buffer holds only
        // `Weak` entries, and the collector takes strong handles only under its
        // stop-the-world (ADR-19599 D3), so no collector handle can make a
        // unique container read as shared and sever its identity.
        //
        // When the count reads 1, this thread holds the sole handle (`&mut
        // self`), so no other thread can clone it (cloning needs a handle) —
        // the in-place write is private. When it reads more, other threads may
        // be dropping their handles concurrently; that only makes the copy
        // below occasionally unnecessary, never unsound. The one theoretical
        // gap is a cross-thread `WeakGc::upgrade` racing the `== 1` fast path
        // (a check-then-act window `Arc::get_mut` closes with its weak-lock
        // protocol); mutsu's only `WeakGc` user is `WeakSub`, whose upgrades
        // happen on the thread that owns the sub's env, so the race is not
        // reachable today. If `WeakGc` grows a cross-thread consumer, port
        // the weak-lock (see ADR-0001 §3-8).
        if Arc::strong_count(&self.inner) != 1 {
            let cloned = self.inner.val().clone();
            let fresh = Arc::new(GcBox {
                header: GcHeader::fresh(),
                value: UnsafeCell::new(cloned),
            });
            drop(std::mem::replace(&mut *self.inner, fresh));
        } else {
            self.inner.val().note_mutable_access();
        }
        // Sole live handle. SAFETY: `&mut` from the payload `UnsafeCell` (valid
        // provenance, ADR-0013); see `Gc::get_mut`.
        let p = GcBox::raw_value_ptr(Arc::as_ptr(&self.inner));
        unsafe { &mut *p }
    }
}

impl<T: Trace + 'static> std::ops::Deref for Gc<T> {
    type Target = T;
    fn deref(&self) -> &T {
        self.inner.val()
    }
}

// `Eq`/`Hash` delegate to the pointee, mirroring `Arc<T>`'s blanket impls, so
// `Gc<T>` is a drop-in for `Arc<T>` inside a `#[derive(...)]`d `Value`. (`Debug`
// and `PartialEq` are defined once below — the #4113/#4114 merge kept both
// copies; the duplicate delegating versions were removed here.)
impl<T: Trace + Eq + 'static> Eq for Gc<T> {}

impl<T: Trace + std::hash::Hash + 'static> std::hash::Hash for Gc<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.inner.val().hash(state);
    }
}

impl<T: Trace + 'static> Clone for Gc<T> {
    fn clone(&self) -> Self {
        // One increment of the node's one count (ADR-19599 D3). No recolor: a
        // stale `Purple` on a node that gained a handle costs one wasted trial
        // deletion (the scan finds the external count and restores it), never
        // a wrong reclaim.
        Gc {
            inner: ManuallyDrop::new(Arc::clone(&self.inner)),
        }
    }
}

/// A dead node kept for reuse (ADR-22816): its allocation, with no handle
/// and no weak handle left, so nothing but its holder can reach it. Dropping
/// it frees the node as the last `Gc` drop would have.
pub struct SpareNode<T: Trace + 'static>(Arc<GcBox<T>>);

impl<T: Trace + 'static> SpareNode<T> {
    /// Bring the node back to life as a new object: the header is reset to a
    /// fresh node's and `revive` rewrites the payload in place.
    // Cost: O(1) plus `revive`.
    #[inline]
    pub fn revive(self, revive: impl FnOnce(&mut T)) -> Gc<T> {
        let ptr = Arc::as_ptr(&self.0) as *mut GcBox<T>;
        // SAFETY: a `SpareNode` is the node's only owner and no weak handle
        // exists (`try_into_spare` checked both with `Arc::get_mut`, and
        // neither can be created without a handle), so this `&mut` is unique.
        let node = unsafe { &mut *ptr };
        node.header = GcHeader::fresh();
        revive(node.value.get_mut());
        Gc {
            inner: ManuallyDrop::new(self.0),
        }
    }
}

impl<T: Trace + 'static> Drop for Gc<T> {
    fn drop(&mut self) {
        // SAFETY: `self.inner` is taken exactly once, here, and `self` is not
        // used again: `drop` is the handle's last use.
        let inner = unsafe { ManuallyDrop::take(&mut self.inner) };
        // During a collect's reclaim phase, the collector is deliberately
        // dropping a garbage node's internal `Gc` edges. Those drops must NOT
        // re-buffer (the collector owns that bookkeeping and the scratch counts
        // are mid-scan) — just let the `Arc` drop. See `gc::collect`. With the
        // collector off there is nothing to buffer or finalize either.
        if collecting() || !gc_enabled() {
            drop(inner);
            return;
        }
        // A count of 1 is exact: this handle is the only one, and no other can
        // appear (cloning needs a handle; the collector takes handles only
        // under its stop-the-world, which waits for this thread). The value's
        // finalizer runs now, on the dropping (interpreter) thread, exactly
        // when refcount death occurs, then the `Arc` frees the node.
        if Arc::strong_count(&inner) == 1 {
            // A buffered node leaves the candidate buffer as it dies, so the
            // buffer's weak handle does not keep its allocation (ADR-22946 D3).
            if inner.header.buffered.load(Ordering::Relaxed) {
                super::candidate_slot::unlink_dying(node_addr(&inner), &inner.header.slot);
            }
            inner.val().finalize();
            drop(inner);
            return;
        }
        // Other handles were live a moment ago, so after this drop the node
        // may be reachable only through a cycle that outlives every stack
        // root: record it as a candidate. A concurrent drop can still make
        // this the last handle, which `Arc::into_inner` below answers from the
        // decrement itself; buffering a node that then dies is harmless (the
        // buffer holds a `Weak` that fails to upgrade).
        //
        // Already-buffered fast path (Bacon-Rajan's Decrement does this same
        // test): a hot loop cloning and dropping the same handle — a recursive
        // sub's `Sub` node, a reused instance — hits this on every call, so it
        // must cost one relaxed load, not the `Arc` round-trip that
        // `buffer_candidate`'s authoritative dedup would spend. The swap inside
        // `buffer_candidate` still decides races; a load that reads `true` just
        // as a concurrent drain clears the flag skips one re-buffering, which
        // the next survivor-drop (or the program-end collect) re-offers —
        // deferral, never unsoundness.
        if inner.header.buffered.load(Ordering::Relaxed) {
            record_gc_candidate_dedup_hit();
        } else if !inner.val().currently_acyclic() {
            let node: Arc<GcBox<T>> = Arc::clone(&inner);
            buffer_candidate(node);
        }
        if let Some(last) = Arc::into_inner(inner) {
            last.val().finalize();
        }
    }
}

impl<T: Trace + 'static> From<T> for Gc<T> {
    fn from(value: T) -> Gc<T> {
        Gc::new(value)
    }
}

impl<T: Trace + 'static> AsRef<T> for Gc<T> {
    fn as_ref(&self) -> &T {
        self.inner.val()
    }
}

impl<T: Trace + PartialEq + 'static> PartialEq for Gc<T> {
    /// Value equality, matching `Arc<T>`'s `PartialEq` (compares pointees, with
    /// a same-node fast path) — NOT pointer identity. Use [`Gc::ptr_eq`] for
    /// identity.
    fn eq(&self, other: &Self) -> bool {
        Gc::ptr_eq(self, other) || self.inner.val() == other.inner.val()
    }
}

impl<T: Trace + std::fmt::Debug + 'static> std::fmt::Debug for Gc<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Forward to the pointee so `Value`'s derived `Debug` prints a migrated
        // `Gc<ArrayData>` exactly like the old `crate::gc::Gc<ArrayData>` did.
        std::fmt::Debug::fmt(self.inner.val(), f)
    }
}

/// Copy-on-write `make_mut` bridged over both `Arc<T>` and `Gc<T>`, so a shared
/// macro/generic that mutates a container works while only *some* container
/// variants have migrated from `Arc` to `Gc` (§11 step 5 lands one type at a
/// time). Once every container variant is `Gc`, call sites can use `Gc::make_mut`
/// directly and this bridge can be retired.
pub trait ContainerMakeMut {
    type Inner;
    fn container_make_mut(&mut self) -> &mut Self::Inner;
}

impl<T: Clone> ContainerMakeMut for Arc<T> {
    type Inner = T;
    fn container_make_mut(&mut self) -> &mut T {
        Arc::make_mut(self)
    }
}

impl<T: Trace + Clone + 'static> ContainerMakeMut for Gc<T> {
    type Inner = T;
    fn container_make_mut(&mut self) -> &mut T {
        Gc::make_mut(self)
    }
}

/// The codebase's single aliased-container-write primitive: a `&mut T`
/// aliasing a shared node's value for a deliberate aliased in-place mutation of
/// a container (Raku container identity — a push through one alias must be
/// visible through every holder of the same node).
///
/// Since ADR-0013 the payload lives in the [`GcBox`]'s `UnsafeCell`, so
/// [`Gc::as_ptr`] derives this pointer with `UnsafeCell::raw_get` — no
/// intermediate reference — rather than casting a `&T` away.
///
/// **That is about how the pointer is derived, not about what callers may hold
/// across the write.** [`Gc`]'s [`Deref`](std::ops::Deref) hands out a real `&T`, and a write
/// through this `&mut` invalidates it exactly as it would for an `Arc`:
/// measured on the gate's pinned nightly, a `&T` taken *before* the write and
/// used *after* it is UB under both Stacked and Tree Borrows. An earlier
/// revision of this comment claimed the `&mut` stays valid "even while shared
/// `&` reads are live"; it did not, and the `# Safety` clause below is the
/// accurate statement. See ADR-0013 §8 for the measurements and
/// `src/gc/borrow_shapes.rs` for the shapes that ARE sound
/// across the write (`Gc::clone`, `Gc::as_ptr`, the counts, and a raw pointer
/// derived *before* a later `Deref` read) — those are pinned by Miri, so this
/// paragraph cannot rot again without a test failing.
///
/// # Safety
///
/// The caller must ensure that, on this thread, no other `&`/`&mut` into this
/// value is *dereferenced* for the lifetime of the returned borrow (the aliasing
/// is logical — visible through the container's other `Gc` holders — not two live
/// Rust borrows at once), and that concurrent structural mutation from another
/// thread is excluded. The name-keyed shared-store lanes
/// (`runtime/runtime_shared_vars.rs`) cover the common case, but they are NOT a
/// blanket guarantee: they decline for a container reached through a
/// `ContainerRef` cell, for an attribute or twigil'd name, and for a write that
/// is not name-keyed at all. ADR-0068 §2/§3 measured that gap corrupting the
/// heap (`double free or corruption`) through `.tap` / `Promise.then` /
/// `Thread.start` captures, and supplies the store-side exclusion in
/// `value::container_lock`. A NEW aliased-write site reached from more than one
/// thread must take `ContainerStructGuard` (or a lane) itself; do not read this
/// clause as "the lanes already handle it". The candidate buffer's
/// retained `Weak` adds no hazard — a buffered node's value is read only at a
/// collect safepoint, never concurrently with a live mutation.
#[allow(clippy::mut_from_ref)]
pub unsafe fn gc_contents_mut<T: Trace + 'static>(gc: &Gc<T>) -> &mut T {
    // Announce the write while only a shared borrow exists (ADR-18637 S1).
    gc.note_mutable_access();
    // SAFETY: `Gc::as_ptr` projects through the payload `UnsafeCell` (valid
    // interior-mutable provenance); the aliasing contract is delegated to the
    // caller per the docs above.
    unsafe { &mut *(Gc::as_ptr(gc) as *mut T) }
}

/// Process-global cycle-candidate buffer (design doc §5.2: "buffer は
/// `Vec<GcId>` でよい"). Holds a `Weak` handle per candidate — see
/// [`ErasedWeakGc`] — so buffering never delays a refcount death; the
/// collector upgrades at drain time and skips entries that already died.
/// SHARDED by node address: candidates are pushed from every thread
/// (`start`/`Promise`/`hyper`/`race` *and* reclaim drop cascades), and one
/// global `Mutex` measured ~250µs per push under thread churn
/// (S17-lowlevel/thread.t: 16k-node sweeps went from 40ms to 3.5-4.7s purely
/// on lock ping-pong). Dedup correctness does not live here — the per-node
/// `buffered` bit is the authority — so a drain simply concatenates the
/// shards.
const CANDIDATE_SHARDS: usize = 64;

/// Approximate total buffered count, maintained alongside the shards so the
/// ADR-0003 size-threshold check needs no locks. Push/drain/requeue keep it
/// paired; transient over/undershoot only skews the *trigger point* by a few
/// entries, never correctness.
static APPROX_BUFFERED: AtomicUsize = AtomicUsize::new(0);

/// The young buffer's approximate count, for `candidate_slot`'s removals.
pub(super) fn approx_buffered() -> &'static AtomicUsize {
    &APPROX_BUFFERED
}

pub(super) fn candidate_shards() -> &'static Vec<Mutex<Vec<ErasedWeakGc>>> {
    static BUF: OnceLock<Vec<Mutex<Vec<ErasedWeakGc>>>> = OnceLock::new();
    BUF.get_or_init(|| {
        (0..CANDIDATE_SHARDS)
            .map(|_| Mutex::new(Vec::new()))
            .collect()
    })
}

/// The young shard that holds the entry of the node at address `addr`.
pub(super) fn shard_index(addr: usize) -> usize {
    // Node addresses are allocator-aligned; drop the low bits before sharding.
    (addr >> 6) & (CANDIDATE_SHARDS - 1)
}

/// The address a node's entries and shard are keyed by (`erased_id`).
fn node_addr<T: ?Sized>(inner: &Arc<GcBox<T>>) -> usize {
    Arc::as_ptr(inner) as *const () as usize
}

/// The `slot` word of the node a candidate entry names. The entry's weak
/// handle keeps the node's allocation, so the header can be read and written
/// for as long as the entry is borrowed, live node or not.
pub(super) fn entry_slot(weak: &ErasedWeakGc) -> &AtomicU32 {
    // SAFETY: a `Weak` keeps its `ArcInner` allocated, so the pointer is valid
    // for the borrow of `weak`. Only the header is borrowed (never the value,
    // which may already have been dropped), and the header's fields are
    // atomics without drop glue, so they stay initialized after the value's
    // drop.
    unsafe { &(*weak.as_ptr()).header.slot }
}

/// The `buffered` flag of the node a candidate entry names (see
/// [`entry_slot`] for why the header outlives the value).
pub(super) fn entry_buffered(weak: &ErasedWeakGc) -> &AtomicBool {
    // SAFETY: as in `entry_slot`.
    unsafe { &(*weak.as_ptr()).header.buffered }
}

fn candidate_shard_for(node: &ErasedGc) -> &'static Mutex<Vec<ErasedWeakGc>> {
    // Node addresses are allocator-aligned; drop the low bits before sharding.
    let id = erased_id(node) >> 6;
    &candidate_shards()[id & (CANDIDATE_SHARDS - 1)]
}

/// Drop the entries of a full shard whose node already died a refcount death,
/// before the push that would grow it.
///
/// Such an entry is no cycle suspect (see [`upgrade_candidates`]), but its
/// `Weak` keeps the dead node's allocation until a collect drains the shard.
/// A thread that never reaches a safepoint -- a non-executing parse
/// (`--dump-ast`, the analysis API), or an embedder parsing many units in one
/// process -- never collects, so those allocations piled up without bound.
///
/// Runs only when the shard is full, and leaves room for as many entries
/// again as survive, so a shard is rescanned only after its live count
/// doubles: amortized O(1) per push, like the `Vec` growth it stands in for.
fn prune_dead_candidates(buf: &mut Vec<ErasedWeakGc>) {
    let before = buf.len();
    buf.retain(|weak| weak.strong_count() > 0);
    super::candidate_slot::reindex(buf, 0);
    let removed = before - buf.len();
    let _ = APPROX_BUFFERED.try_update(Ordering::Relaxed, Ordering::Relaxed, |v| {
        Some(v.saturating_sub(removed))
    });
    buf.reserve(buf.len());
}

/// Record `node` as a possible cycle root: mark it `Purple` and push a `Weak`
/// handle to it, unless it is already buffered (deduped). Wires the design doc
/// §8 candidate counters. The `node` argument is a transient strong clone made
/// by the caller for header access; dropping it here is a plain `Arc` release
/// (no `Gc` bookkeeping), so it cannot recurse into candidate registration.
fn buffer_candidate(node: ErasedGc) {
    if node.header.buffered.swap(true, Ordering::Relaxed) {
        record_gc_candidate_dedup_hit();
        return;
    }
    node.header
        .color
        .store(Color::Purple as u8, Ordering::Relaxed);
    // Count BEFORE pushing: a concurrent drain that takes the shard between
    // the push and a later count would subtract a node it drained but we had
    // not yet added, wrapping APPROX_BUFFERED below zero — after which the
    // debug-build `+ 1` on the wrapped usize::MAX panicked with "attempt to
    // add with overflow" (intermittent under threaded churn: gc_stress
    // spawn_churn / threaded_cycle_churn). Counting first only ever leaves a
    // transient OVERSHOOT (a counted node the drain hasn't seen), which the
    // saturating drain-side update absorbs.
    let len = APPROX_BUFFERED
        .fetch_add(1, Ordering::Relaxed)
        .saturating_add(1);
    if let Ok(mut buf) = candidate_shard_for(&node).lock() {
        if buf.len() == buf.capacity() {
            prune_dead_candidates(&mut buf);
        }
        node.header.slot.store(
            super::candidate_slot::slot_at(buf.len(), 0),
            Ordering::Relaxed,
        );
        buf.push(Arc::downgrade(&node));
    }
    record_gc_candidate_push();
    // May arm a pending collect (the MUTSU_GC_EVERY_CANDIDATE stress period,
    // or the ADR-0003 production size threshold); never collects inline here —
    // this runs from `Gc::drop`, which can hold a borrow (design §1.2).
    super::safepoint::note_candidate_push();
    super::safepoint::note_buffer_len(len);
}

/// Number of user worker threads (`start`/`Promise`/`hyper`/`race`/Supply
/// callbacks) that may be concurrently mutating the `Gc` graph.
///
/// The level-1a collector's trial deletion (`mark_gray` decrements each node's
/// strong count, `scan_black` restores it) is **not** safe against concurrent
/// mutation, so a collect first brings every other mutator to quiescence via
/// the cooperative stop-the-world (`gc::stw`, design doc §6.1). This count is
/// the STW's quiescence target: `stw` waits until this many threads (minus the
/// collecting one, if it is itself a worker) are parked at a safepoint or
/// inside a registered blocking wait.
static MUTATOR_WORKER_THREADS: AtomicUsize = AtomicUsize::new(0);

/// Register that a user worker thread is about to start (or is running). Called
/// on the *parent* thread before the worker is spawned so the count is raised
/// the instant `spawn_user_thread` returns, closing the window in which the
/// parent could reach a safepoint and collect while the worker comes up.
pub fn enter_mutator_worker() {
    MUTATOR_WORKER_THREADS.fetch_add(1, Ordering::AcqRel);
}

/// Register that a user worker thread has finished. Balanced against
/// `enter_mutator_worker`; run from the worker via an RAII guard so a panic in
/// user code still decrements. Wakes any collector waiting for quiescence —
/// an exit *lowers* the quiescence target, which is just as satisfying as a
/// park (see `stw::notify_worker_exit`).
pub fn exit_mutator_worker() {
    MUTATOR_WORKER_THREADS.fetch_sub(1, Ordering::AcqRel);
    super::stw::notify_worker_exit();
}

/// Current number of registered user worker threads. With exactly one
/// additional mutator (the main thread), this is also the number of *other*
/// mutators a stopping collector must see quiescent, whichever thread it runs
/// on (see `gc::stw`).
pub fn mutator_worker_count() -> usize {
    MUTATOR_WORKER_THREADS.load(Ordering::Acquire)
}

/// Take every entry out of the candidate buffer without upgrading it. The
/// entries' nodes keep their `buffered` flag set, so a mutator does not buffer
/// them a second time while the collector holds them; [`upgrade_candidates`]
/// clears it once the world is stopped.
///
/// The upgrade waits for the stop-the-world because a strong handle held by
/// the collector is an ordinary count on the node's one count (ADR-19599 D3):
/// held while another mutator runs, it would make a unique container read as
/// shared to that mutator's `Gc::make_mut`, which would copy it and sever its
/// identity.
pub fn take_candidate_entries() -> Vec<ErasedWeakGc> {
    let mut entries: Vec<ErasedWeakGc> = Vec::new();
    for shard in candidate_shards() {
        if let Ok(mut buf) = shard.lock() {
            entries.append(&mut buf);
        }
    }
    // Saturating: with count-before-push on the producer side the counter can
    // only overshoot, never undershoot — but keep the subtraction saturating
    // so no interleaving can ever wrap it (the counter is an approximation
    // that only steers the ADR-0003 trigger point). Dead entries count too:
    // they occupied buffer slots until this drain.
    let removed = entries.len();
    let _ = APPROX_BUFFERED.try_update(Ordering::Relaxed, Ordering::Relaxed, |v| {
        Some(v.saturating_sub(removed))
    });
    entries
}

/// Upgrade taken entries to strong handles, clearing each live node's
/// `buffered` flag. A `Weak` entry whose node already died a refcount death
/// fails to upgrade and is silently discarded — its memory was freed at that
/// drop, so it was never a cycle suspect (there is no header left to clear;
/// the flag died with the node). Called with the world stopped (or with no
/// other mutator running), see [`take_candidate_entries`].
pub fn upgrade_candidates(entries: Vec<ErasedWeakGc>) -> Vec<ErasedGc> {
    let mut drained = Vec::with_capacity(entries.len());
    for weak in entries {
        if let Some(node) = weak.upgrade() {
            node.header.buffered.store(false, Ordering::Relaxed);
            drained.push(node);
        }
    }
    drained
}

/// Drain the candidate buffer and return the still-live nodes as strong
/// handles ([`take_candidate_entries`] then [`upgrade_candidates`]), for
/// tests that run on one thread.
#[cfg(test)]
pub fn drain_candidates() -> Vec<ErasedGc> {
    let mut entries = take_candidate_entries();
    entries.append(&mut super::generations::take_old_pool());
    upgrade_candidates(entries)
}

/// Put taken, not yet upgraded entries back (the collector could not stop the
/// world). Their nodes' `buffered` flags were never cleared, so no mutator
/// buffered them again meanwhile and the buffer holds no duplicates.
pub fn requeue_candidate_entries(entries: Vec<ErasedWeakGc>) {
    for weak in entries {
        if weak.strong_count() == 0 {
            continue;
        }
        APPROX_BUFFERED.fetch_add(1, Ordering::Relaxed);
        // The same shard `candidate_shard_for` picks for the node.
        let id = (weak.as_ptr() as *const () as usize) >> 6;
        if let Ok(mut buf) = candidate_shards()[id & (CANDIDATE_SHARDS - 1)].lock() {
            entry_slot(&weak).store(
                super::candidate_slot::slot_at(buf.len(), 0),
                Ordering::Relaxed,
            );
            buf.push(weak);
        }
    }
}

// ---- Collector-facing internals (used by `gc::collect`) --------------------

/// Set while the collector is dropping a garbage node's edges, so `Gc::drop`
/// stays inert (see `Gc`'s `Drop`). A plain relaxed flag: the level-1a
/// collector is single-threaded / cooperative-STW, so no ordering is needed.
static COLLECTING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether a collect's reclaim phase is currently in progress on this process.
#[inline]
pub fn collecting() -> bool {
    COLLECTING.load(Ordering::Relaxed)
}

/// RAII guard that marks the reclaim window: `Gc::drop`s inside it skip their
/// refcount/candidate bookkeeping (the collector owns it). Held only around the
/// edge-clearing in `gc::collect`, never across a re-entry into the VM.
pub struct CollectGuard;

impl CollectGuard {
    pub fn new() -> CollectGuard {
        let was = COLLECTING.swap(true, Ordering::Relaxed);
        // Nested reclaim windows would let an inner guard's drop re-enable
        // `Gc::drop` bookkeeping while the outer reclaim is still clearing
        // edges — the counts are mid-scan scratch at that point.
        debug_assert!(!was, "nested CollectGuard (re-entrant reclaim window)");
        CollectGuard
    }
}

impl Drop for CollectGuard {
    fn drop(&mut self) {
        COLLECTING.store(false, Ordering::Relaxed);
    }
}

/// A stable per-node identity (the backing allocation's address), for the
/// collector's visited-set / dedup. Two `ErasedGc`s designate the same node iff
/// their ids are equal.
pub fn erased_id(node: &ErasedGc) -> usize {
    Arc::as_ptr(node) as *const () as usize
}

/// Header/edge accessors the collector needs on a type-erased node. Kept here
/// (rather than in `gc::collect`) because `GcHeader`'s fields are private to
/// this module.
impl GcBox<dyn Trace> {
    pub fn gc_color(&self) -> Color {
        Color::from_u8(self.header.color.load(Ordering::Relaxed))
    }
    pub fn gc_set_color(&self, c: Color) {
        self.header.color.store(c as u8, Ordering::Relaxed);
    }
    /// Keep (or stop keeping) the node flagged as buffered. The old pool
    /// (ADR-22946 D1) holds drained survivors with the flag set, so their
    /// later releases dedup against the pool entry.
    pub fn gc_set_buffered(&self, buffered: bool) {
        self.header.buffered.store(buffered, Ordering::Relaxed);
    }
    /// Whether the node sits in the candidate buffer.
    pub fn gc_buffered(&self) -> bool {
        self.header.buffered.load(Ordering::Relaxed)
    }
    /// See [`Trace::acyclic_at_collect`].
    pub fn gc_acyclic_at_collect(&self) -> bool {
        self.val().acyclic_at_collect()
    }
    pub fn gc_strong(&self) -> usize {
        self.header.strong.load(Ordering::Relaxed)
    }
    pub fn gc_strong_dec(&self) {
        let prev = self.header.strong.fetch_sub(1, Ordering::Relaxed);
        // Trial deletion removes each internal edge once, so the scratch count
        // can reach 0 but never go below it. Underflow means the tracer
        // reported a phantom edge (e.g. the shared-Arc-wrapper over-trace
        // fixed in #4135) — the earliest observable point of that bug class.
        debug_assert!(prev >= 1, "trial-deletion strong-count underflow");
    }
    /// Seed the scratch count (see `gc::collect::seed_scratch_counts`).
    pub fn gc_set_strong(&self, n: usize) {
        self.header.strong.store(n, Ordering::Relaxed);
    }
    pub fn gc_strong_inc(&self) {
        self.header.strong.fetch_add(1, Ordering::Relaxed);
    }
    /// See [`Trace::finalize_clones_edges`].
    pub fn gc_finalize_clones_edges(&self) -> bool {
        self.val().finalize_clones_edges()
    }
    /// Visit each direct `Gc` child (delegates to the node's [`Trace`] impl).
    pub fn gc_visit_children(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        self.val().trace(visit);
    }
}

/// Drop `node`'s outgoing `Gc` edges (collector reclaim; delegates to
/// [`Trace::drop_gc_edges`]).
///
/// # Safety
///
/// Collector-only. The `&mut` to the node's value is taken through the backing
/// `Arc`'s pointer (not a `&`-to-`&mut` cast), so the caller must guarantee — as
/// the collector does inside a [`CollectGuard`] on a proven-garbage node — that
/// no other reference into the value is live for the duration.
pub fn gc_drop_edges(node: &ErasedGc) {
    // SAFETY: as above. `Arc::as_ptr` yields the box's genuine heap pointer.
    let boxed = Arc::as_ptr(node) as *mut GcBox<dyn Trace>;
    unsafe { (*GcBox::raw_value_ptr(boxed)).drop_gc_edges() };
}

/// Run a type-erased node's value-level finalizer (see [`Trace::finalize`]).
/// Shared-reference access — no aliasing concerns.
pub fn gc_finalize(node: &ErasedGc) {
    node.val().finalize();
}

/// Whether GC candidate registration is active. **Default ON** since the
/// ADR-0003 acceptance gates passed (2026-07-05): a Raku interpreter that
/// leaks reference cycles is defective (ADR-0001 "GC is table stakes"), so
/// cycle collection is part of normal execution — `MUTSU_GC=off` is the
/// explicit opt-out (perf comparisons, debugging the collector itself).
///
/// Resolved once from `MUTSU_GC` (`off`/`0` = off; `on`/`1` = on; an
/// unrecognized value warns once and keeps the default). Unset = the default:
/// ON in production builds, OFF in the crate's own unit-test build
/// (`cfg!(test)`) — `cargo test` runs tests on parallel threads that share
/// the process-global collector state, so in-process safepoint collects
/// cross-talk between tests (see `gc::test_support`). CI's `test-check` job and
/// `make test` run the unit tests GC-on by setting `MUTSU_GC=on` explicitly and
/// running single-threaded, which removes that cross-talk (ADR-10738). Subprocess-based integration tests
/// (`tests/gc_stress.rs`) spawn the real (default-on) binary.
///
/// Cached in a tri-state atomic rather than the `OnceLock` alone: this sits on
/// `Gc::drop`'s survivor path (once per handle drop, millions of times on
/// class-heavy programs), where the `OnceLock` fast path's state-check +
/// cell-read double load is measurable; the cache makes it one relaxed load.
#[inline]
pub fn gc_enabled() -> bool {
    // 0 = uninitialized, 1 = off, 2 = on.
    static CACHE: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);
    match CACHE.load(Ordering::Relaxed) {
        2 => true,
        1 => false,
        _ => {
            let on = gc_enabled_slow();
            CACHE.store(if on { 2 } else { 1 }, Ordering::Relaxed);
            on
        }
    }
}

#[cold]
fn gc_enabled_slow() -> bool {
    static ENABLED: OnceLock<bool> = OnceLock::new();
    *ENABLED.get_or_init(|| match std::env::var("MUTSU_GC").ok().as_deref() {
        Some("off") | Some("0") => false,
        Some("on") | Some("1") => true,
        None => !cfg!(test),
        Some(other) => {
            let default = !cfg!(test);
            eprintln!(
                "[mutsu gc] warning: unrecognized MUTSU_GC={other:?}, defaulting to {}",
                if default { "on" } else { "off" }
            );
            default
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Serializes all `gc_ptr` tests because the harness runs them on multiple
    /// threads while the collector tests share process-global candidate,
    /// reclaim-window, and stop-the-world state. Poison-tolerant so a panicking
    /// test does not cascade into the rest.
    fn lock_buffer_tests() -> std::sync::MutexGuard<'static, ()> {
        crate::gc::test_support::serial_lock()
    }

    /// Leaf test node: no `Gc` children.
    struct Leaf;
    impl Trace for Leaf {
        fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}
    }

    /// Node holding one optional `Gc<Leaf>` child, so `trace` has an edge to
    /// hand to a visitor.
    struct Node {
        child: Mutex<Option<Gc<Leaf>>>,
    }
    impl Trace for Node {
        fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
            if let Ok(guard) = self.child.lock()
                && let Some(child) = guard.as_ref()
            {
                visit(&child.erased());
            }
        }
    }

    /// Clonable leaf node carrying a payload, for COW / mutation tests.
    #[derive(Clone, Debug, PartialEq)]
    struct Cell(i64);
    impl Trace for Cell {
        fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}
    }

    #[test]
    fn new_node_is_black_with_one_handle() {
        let _serial = lock_buffer_tests();
        let gc = Gc::new(Leaf);
        assert_eq!(gc.strong_count(), 1);
        assert_eq!(gc.color(), Color::Black);
    }

    #[test]
    fn clone_bumps_strong_count_and_drop_lowers_it() {
        let _serial = lock_buffer_tests();
        let gc = Gc::new(Leaf);
        let clone = gc.clone();
        assert_eq!(gc.strong_count(), 2);
        drop(clone);
        assert_eq!(gc.strong_count(), 1);
    }

    #[test]
    fn trace_visits_the_single_child() {
        let _serial = lock_buffer_tests();
        let child = Gc::new(Leaf);
        let node = Gc::new(Node {
            child: Mutex::new(Some(child)),
        });
        let mut seen = 0;
        node.trace_children(&mut |_erased| seen += 1);
        assert_eq!(seen, 1);
    }

    #[test]
    fn trace_of_a_leaf_visits_nothing() {
        let _serial = lock_buffer_tests();
        let gc = Gc::new(Leaf);
        let mut seen = 0;
        gc.trace_children(&mut |_erased| seen += 1);
        assert_eq!(seen, 0);
    }

    #[test]
    fn ptr_eq_distinguishes_shared_from_independent() {
        let _serial = lock_buffer_tests();
        let a = Gc::new(Cell(1));
        let shared = a.clone();
        let b = Gc::new(Cell(1));
        assert!(Gc::ptr_eq(&a, &shared), "clones share the node");
        assert!(!Gc::ptr_eq(&a, &b), "independent nodes differ");
    }

    #[test]
    fn make_mut_shares_when_unique_and_cows_when_aliased() {
        let _serial = lock_buffer_tests();
        // Unique: make_mut writes in place, both this handle and any later
        // clone observe it.
        let mut a = Gc::new(Cell(1));
        *Gc::make_mut(&mut a) = Cell(2);
        assert_eq!(*a, Cell(2));

        // Aliased: make_mut clones, so the write is NOT visible through the
        // pre-existing alias (Arc::make_mut COW semantics).
        let alias = a.clone();
        assert_eq!(Gc::strong_count_of(&a), 2);
        *Gc::make_mut(&mut a) = Cell(9);
        assert_eq!(*a, Cell(9));
        assert_eq!(
            *alias,
            Cell(2),
            "the alias must not see the post-clone write"
        );
        assert_eq!(Gc::strong_count_of(&a), 1, "a is a fresh unique node");
    }

    #[test]
    fn get_mut_is_some_only_when_unique() {
        let _serial = lock_buffer_tests();
        let mut a = Gc::new(Cell(1));
        assert!(Gc::get_mut(&mut a).is_some());
        let alias = a.clone();
        assert!(Gc::get_mut(&mut a).is_none(), "aliased => no unique &mut");
        drop(alias);
        assert!(
            Gc::get_mut(&mut a).is_some(),
            "unique again after alias drops"
        );
    }

    #[test]
    fn gc_contents_mut_writes_through_a_shared_node() {
        let _serial = lock_buffer_tests();
        // Unlike make_mut, gc_contents_mut mutates the shared node in place, so
        // an alias DOES observe the write (Raku shared-container identity).
        let a = Gc::new(Cell(1));
        let alias = a.clone();
        // SAFETY: no other borrow into the value is live across this write.
        unsafe { *gc_contents_mut(&a) = Cell(7) };
        assert_eq!(*a, Cell(7));
        assert_eq!(
            *alias,
            Cell(7),
            "the shared write is visible through the alias"
        );
    }

    #[test]
    fn a_buffered_node_stays_unique_to_make_mut() {
        let _serial = lock_buffer_tests();
        // The node's one count is the `Arc`'s (ADR-19599 D3). The candidate
        // buffer holds a `Weak`, and a collector that took the entries but has
        // not stopped the world holds `Weak`s too, so neither makes a unique
        // node read as shared: `make_mut` writes in place and keeps identity.
        drain_candidates();
        let mut a = Gc::new(Cell(1));
        a.buffer_as_candidate();
        assert_eq!(a.strong_count(), 1, "the buffer entry is not a handle");
        let entries = take_candidate_entries();
        assert_eq!(entries.len(), 1);
        assert_eq!(a.strong_count(), 1, "taken entries are not handles");
        let before = Gc::as_ptr(&a);
        *Gc::make_mut(&mut a) = Cell(2);
        assert_eq!(Gc::as_ptr(&a), before, "written in place, not copied");
        requeue_candidate_entries(entries);
        assert_eq!(drain_candidates().len(), 1, "the requeued entry is back");
    }

    #[test]
    fn an_erased_handle_counts_like_any_other() {
        let _serial = lock_buffer_tests();
        // With one count, an erased handle is an ordinary handle; the
        // collector takes them only with the world stopped and subtracts its
        // own when it seeds the scratch counts.
        let a = Gc::new(Cell(1));
        let erased = a.erased();
        assert_eq!(a.strong_count(), 2);
        drop(erased);
        assert_eq!(a.strong_count(), 1);
    }

    #[test]
    fn from_and_debug_forward_to_the_value() {
        let _serial = lock_buffer_tests();
        let gc: Gc<Cell> = Cell(5).into();
        assert_eq!(*gc, Cell(5));
        assert_eq!(format!("{gc:?}"), format!("{:?}", Cell(5)));
    }

    #[test]
    fn buffering_marks_purple_and_dedupes() {
        let _serial = lock_buffer_tests();
        drain_candidates(); // start from an empty buffer
        let gc = Gc::new(Leaf);
        gc.buffer_as_candidate();
        assert_eq!(gc.color(), Color::Purple);

        // Second offer of the same node must dedup (buffered flag already set).
        gc.buffer_as_candidate();

        let drained = drain_candidates();
        assert_eq!(drained.len(), 1, "the same node must be buffered only once");
        // After draining, the buffered flag is cleared so it can be re-buffered.
        gc.buffer_as_candidate();
        assert_eq!(drain_candidates().len(), 1);
    }

    #[test]
    fn a_full_shard_drops_dead_entries_before_it_grows() {
        let _serial = lock_buffer_tests();
        // Nodes that die after being buffered, with no collect in between (a
        // non-executing parse never reaches one): without pruning, every
        // entry would stay and pin its node's allocation.
        drain_candidates();
        // A drain keeps each shard's capacity, and pruning runs only when a
        // shard is full, so capacity left by earlier tests in this process
        // would hold dead entries past the bound below. Start from empty
        // shards.
        for shard in candidate_shards() {
            shard.lock().unwrap().shrink_to_fit();
        }
        const DEAD: usize = 10_000;
        for _ in 0..DEAD {
            Gc::new(Leaf).buffer_as_candidate();
        }
        let kept = take_candidate_entries();
        assert!(
            kept.len() < DEAD / 10,
            "{} of {DEAD} dead entries were kept",
            kept.len()
        );
        assert!(kept.iter().all(|weak| weak.strong_count() == 0));

        // A live node survives the pruning and still drains.
        let live = Gc::new(Leaf);
        live.buffer_as_candidate();
        for _ in 0..DEAD {
            Gc::new(Leaf).buffer_as_candidate();
        }
        let drained = drain_candidates();
        assert_eq!(drained.len(), 1, "only the live node upgrades");
        assert!(std::ptr::addr_eq(
            Arc::as_ptr(&drained[0]),
            Arc::as_ptr(&live.erased())
        ));
    }

    #[test]
    fn drop_does_not_buffer_when_gc_disabled() {
        let _serial = lock_buffer_tests();
        // Default (MUTSU_GC unset) => gc_enabled() is false, so a
        // drop-with-survivors must NOT push a candidate. Under the GC=on CI
        // stress run the opposite is the point (it DOES buffer), so skip.
        if gc_enabled() {
            return;
        }
        drain_candidates();
        let gc = Gc::new(Leaf);
        let clone = gc.clone();
        drop(clone); // survivor drop; would buffer if GC were enabled
        assert_eq!(drain_candidates().len(), 0);
        drop(gc);
    }

    #[test]
    fn gc_is_send_and_sync() {
        let _serial = lock_buffer_tests();
        fn assert_send_sync<T: Send + Sync>() {}
        assert_send_sync::<Gc<Leaf>>();
        assert_send_sync::<ErasedGc>();
    }

    /// A `Clone` leaf carrying an integer payload, for the mutation-API tests.
    #[derive(Clone)]
    struct IntLeaf(i64);
    impl Trace for IntLeaf {
        fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}
    }

    #[test]
    fn get_mut_is_some_when_unique_none_when_shared() {
        let _serial = lock_buffer_tests();
        let mut gc = Gc::new(IntLeaf(1));
        assert!(gc.get_mut().is_some(), "unique handle is mutable");
        gc.get_mut().unwrap().0 = 42;
        assert_eq!(gc.0, 42);

        let shared = gc.clone();
        assert!(gc.get_mut().is_none(), "shared handle is not mutable");
        drop(shared);
        assert!(gc.get_mut().is_some(), "unique again after the clone drops");
    }

    #[test]
    fn make_mut_copies_on_write_and_leaves_sharers_untouched() {
        let _serial = lock_buffer_tests();
        let mut a = Gc::new(IntLeaf(10));
        let b = a.clone(); // shared: a,b same node
        assert!(Gc::ptr_eq(&a, &b));
        *a.make_mut() = IntLeaf(20); // COW
        assert!(!Gc::ptr_eq(&a, &b), "writer got a private copy");
        assert_eq!(a.0, 20);
        assert_eq!(b.0, 10, "the other sharer is unchanged");
        // The fresh node is a single-handle live node.
        assert_eq!(a.strong_count(), 1);
        assert_eq!(a.color(), Color::Black);
        // `b` retained its handle to the old node.
        assert_eq!(b.strong_count(), 1);
    }

    #[test]
    fn make_mut_is_in_place_for_a_truly_unique_handle() {
        let _serial = lock_buffer_tests();
        let mut a = Gc::new(IntLeaf(5));
        let ptr_before = a.inner.as_ref() as *const GcBox<IntLeaf>;
        *a.make_mut() = IntLeaf(6);
        let ptr_after = a.inner.as_ref() as *const GcBox<IntLeaf>;
        assert_eq!(
            ptr_before, ptr_after,
            "unique handle mutates in place, no COW"
        );
        assert_eq!(a.0, 6);
    }

    // --- Arc-drop-in trait impls (needed for the container-variant flip, §11
    //     step 5c). A `#[derive(Debug/PartialEq/Eq/Hash)]`d `Value` requires its
    //     `Gc<_>` field to provide these, so they delegate to the pointee.

    #[derive(Clone, Debug, PartialEq, Eq, Hash)]
    struct KeyLeaf(i64);
    impl Trace for KeyLeaf {
        fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}
    }

    #[test]
    fn debug_delegates_to_the_pointee() {
        let _serial = lock_buffer_tests();
        let gc = Gc::new(KeyLeaf(7));
        assert_eq!(format!("{gc:?}"), format!("{:?}", KeyLeaf(7)));
    }

    #[test]
    fn eq_compares_values_not_pointers() {
        let _serial = lock_buffer_tests();
        let a = Gc::new(KeyLeaf(1));
        let b = Gc::new(KeyLeaf(1)); // distinct node, same value
        let c = Gc::new(KeyLeaf(2));
        assert!(!Gc::ptr_eq(&a, &b), "distinct nodes");
        assert_eq!(a, b, "value equality, like Arc<T>");
        assert_ne!(a, c);
    }

    #[test]
    // `Gc`'s header carries atomics (interior mutability), so clippy flags it as
    // a "mutable key type"; that is a false positive here because `Hash`/`Eq`
    // delegate to the immutable pointee value, not the header. (The eventual
    // container flip will need the same allow wherever a `Gc`-backed `Value` is
    // used as a hash key — an object hash, e.g. — since `Value` already is.)
    #[allow(clippy::mutable_key_type)]
    fn hash_uses_the_pointee_so_equal_values_collide_in_a_set() {
        let _serial = lock_buffer_tests();
        use std::collections::HashSet;
        let mut set: HashSet<Gc<KeyLeaf>> = HashSet::new();
        set.insert(Gc::new(KeyLeaf(1)));
        set.insert(Gc::new(KeyLeaf(1))); // equal value -> dedup
        set.insert(Gc::new(KeyLeaf(2)));
        assert_eq!(set.len(), 2);
    }

    #[test]
    fn as_ptr_and_erased_reference_the_same_node() {
        let _serial = lock_buffer_tests();
        let gc = Gc::new(IntLeaf(9));
        // as_ptr points at the value inside the node.
        let p = Gc::as_ptr(&gc);
        assert_eq!(unsafe { (*p).0 }, 9);
        // erased shares the node (one count: it is a handle like any other).
        let erased = gc.erased();
        assert_eq!(
            erased_id(&erased),
            Arc::as_ptr(&*gc.inner) as *const () as usize
        );
        assert_eq!(gc.strong_count(), 2);
        drop(erased);
        assert_eq!(gc.strong_count(), 1);
    }

    // ---- Weak references (cycle breaking) ----------------------------------

    static WEAK_DROPS: AtomicUsize = AtomicUsize::new(0);

    /// A node with a strong forward link and a weak back link, so a two-node
    /// cycle can be closed with the back edge made weak. `trace` yields ONLY the
    /// strong child — a `WeakGc` is not a GC edge, which is exactly what lets it
    /// break the cycle. Bumps `WEAK_DROPS` when freed.
    struct WNode {
        strong: Mutex<Option<Gc<WNode>>>,
        weak: Mutex<Option<WeakGc<WNode>>>,
    }
    impl WNode {
        fn new() -> Gc<WNode> {
            Gc::new(WNode {
                strong: Mutex::new(None),
                weak: Mutex::new(None),
            })
        }
    }
    impl Trace for WNode {
        fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
            if let Ok(g) = self.strong.lock()
                && let Some(child) = g.as_ref()
            {
                visit(&child.erased());
            }
            // `self.weak` is deliberately NOT traced.
        }
        fn drop_gc_edges(&mut self) {
            *self.strong.get_mut().unwrap() = None;
            *self.weak.get_mut().unwrap() = None;
        }
    }
    impl Drop for WNode {
        fn drop(&mut self) {
            WEAK_DROPS.fetch_add(1, Ordering::Relaxed);
        }
    }

    #[test]
    fn dangling_weak_upgrades_to_none() {
        let _serial = lock_buffer_tests();
        let w: WeakGc<Cell> = WeakGc::new();
        assert!(w.upgrade().is_none());
    }

    #[test]
    fn upgrade_is_some_while_alive_none_after_drop() {
        // Serialize + start clean: under `MUTSU_GC=on` the transient strong
        // handle that `upgrade().is_some()` creates is a survivor-drop
        // (prev-strong == 2), so `Gc::drop` conservatively buffers the node as a
        // cycle candidate — the buffer then holds an `Arc` clone that keeps the
        // allocation alive. Draining that buffer (what a safepoint collect does)
        // restores the plain refcount semantics this test asserts.
        let _serial = lock_buffer_tests();
        drain_candidates();

        let a = Gc::new(Cell(7));
        let w = Gc::downgrade(&a);
        assert_eq!(Gc::weak_count(&a), 1);
        assert!(w.upgrade().is_some(), "alive => upgradeable");
        drop(a);
        drain_candidates(); // release any conservatively-buffered `Arc` clone
        assert!(w.upgrade().is_none(), "dropped => not upgradeable");
    }

    #[test]
    fn weak_back_edge_breaks_a_cycle_without_the_collector() {
        let _serial = lock_buffer_tests();
        drain_candidates();
        let before = WEAK_DROPS.load(Ordering::Relaxed);

        // A --strong--> B --weak--> A : the back edge is weak, so the cycle
        // never keeps itself alive; plain refcounting frees both.
        let a = WNode::new();
        let b = WNode::new();
        *a.strong.lock().unwrap() = Some(b.clone());
        *b.weak.lock().unwrap() = Some(Gc::downgrade(&a));
        assert_eq!(a.strong_count(), 1, "the weak back-edge does not count");

        drop(a);
        drop(b);

        // Under `MUTSU_GC=on`, dropping `a`'s strong edge to `b` while `b` still
        // has the local handle is a survivor-drop, so `b` is conservatively
        // buffered as a cycle candidate — an `Arc` clone in the buffer keeps its
        // allocation alive. Draining the buffer (NOT running the collector)
        // releases that clone; the weak back-edge means plain refcounting then
        // frees both nodes. With `MUTSU_GC=off` the buffer is empty and this is a
        // no-op. Either way, no *collector* pass is needed — the point of the test.
        drop(drain_candidates());

        assert_eq!(
            WEAK_DROPS.load(Ordering::Relaxed) - before,
            2,
            "both nodes freed by refcounting alone — the weak edge broke the cycle"
        );
        // Nothing remains buffered as a cycle candidate.
        assert!(drain_candidates().is_empty());
    }

    #[test]
    fn weak_observer_of_a_collected_strong_cycle_sees_none() {
        let _serial = lock_buffer_tests();
        drain_candidates();

        // A <--strong--> B strong cycle, plus a weak observer of A.
        let a = WNode::new();
        let b = WNode::new();
        *a.strong.lock().unwrap() = Some(b.clone());
        *b.strong.lock().unwrap() = Some(a.clone());
        let observer = Gc::downgrade(&a);
        assert!(observer.upgrade().is_some());

        // Make them collectable garbage: buffer, then drop the external handles.
        a.buffer_as_candidate();
        b.buffer_as_candidate();
        drop(a);
        drop(b);

        let stats = super::super::collect::collect_cycles();
        assert_eq!(stats.reclaimed_nodes, 2, "the strong cycle is reclaimed");
        assert!(
            observer.upgrade().is_none(),
            "a weak observer never resurrects a reclaimed node"
        );
    }

    /// Regression (gc_stress `spawn_churn_does_not_starve_stop_the_world` /
    /// `threaded_cycle_churn_is_collected_soundly`, intermittent): when
    /// `buffer_candidate` incremented `APPROX_BUFFERED` *after* pushing into
    /// the shard, a concurrent `drain_candidates` could drain the node and
    /// subtract it before the producer's add — wrapping the counter to
    /// `usize::MAX` and panicking on the debug-build `+ 1` ("attempt to add
    /// with overflow"). Hammer push against a concurrent drainer: no thread
    /// may panic, and once quiescent the count must return exactly to zero.
    #[test]
    // Not under Miri: 200k allocations across four threads against a spinning
    // drainer is a race *hammer*, and Miri interprets every one of those steps
    // — it does not finish in any useful time. The property it defends
    // (counter ordering) is also not the one the Miri gate is for (aliased-write
    // provenance, ADR-0013), and `cargo test` still runs it natively on every PR.
    #[cfg_attr(miri, ignore)]
    fn concurrent_buffer_and_drain_never_wraps_the_approx_count() {
        let _serial = lock_buffer_tests();
        // Clear any leftover candidates so the final assertion is exact.
        drop(drain_candidates());
        assert_eq!(APPROX_BUFFERED.load(Ordering::Relaxed), 0);

        let stop = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let drainer = {
            let stop = Arc::clone(&stop);
            std::thread::spawn(move || {
                while !stop.load(Ordering::Relaxed) {
                    drop(drain_candidates());
                }
            })
        };
        let producers: Vec<_> = (0..4)
            .map(|_| {
                std::thread::spawn(|| {
                    for _ in 0..50_000 {
                        Gc::new(Leaf).buffer_as_candidate();
                    }
                })
            })
            .collect();
        for p in producers {
            p.join()
                .expect("producer must not panic (APPROX_BUFFERED underflow wrap)");
        }
        stop.store(true, Ordering::Relaxed);
        drainer.join().expect("drainer must not panic");

        drop(drain_candidates());
        assert_eq!(
            APPROX_BUFFERED.load(Ordering::Relaxed),
            0,
            "count-before-push accounting must settle back to exactly zero"
        );
    }
}
