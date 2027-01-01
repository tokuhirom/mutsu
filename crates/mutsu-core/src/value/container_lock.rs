//! Mutual exclusion for the *structural* mutation of an aliased container
//! (ADR-0068).
//!
//! `crate::gc::gc_contents_mut` is the codebase's single aliased-container-write
//! primitive: given a `Gc<T>` whose strong count is greater than one it hands
//! out a `&mut T`, so a write through one alias is visible through every holder
//! of the node. That is how mutsu implements Raku container identity, and it is
//! correct on one thread. Across threads it is a data race on a `Vec<Value>` /
//! `HashMap`: two `Vec::resize` calls on the same allocation reallocate under
//! each other, which shows up as `free(): double free detected in tcache 2`,
//! `double free or corruption (out)`, or a silently lost update.
//!
//! The name-keyed cross-thread lanes in `runtime/runtime_shared_vars.rs`
//! (`__mutsu_atomic_arr::`, `shared_array_elem_set`) cover the common case, but
//! they *decline* for a container that has been boxed into a shared
//! `ContainerRef` cell, on the recorded premise that such a container "is
//! already shared through the Mutex". It is not: `descend_container_ref` takes
//! `ContainerCell`'s `Mutex<Value>` only long enough to derive a raw pointer
//! into the cell's slot, then releases it and lets the rest of the statement
//! mutate through `gc_contents_mut` with nothing held. The store therefore
//! excludes neither another writer nor a *reader* — and the reader is the
//! dominant hazard, because `Value::with_deref` / `into_deref` clone the inner
//! `Value` out under that same (already released) lock and can take a refcount
//! on a node the writer has just dropped.
//!
//! This module supplies the missing edge, as a small table of striped mutexes
//! that both sides take. The key is the address of the shared
//! **`ContainerCell`**, not of the container node: measured, twenty threads
//! writing one celled array reach *thirteen* distinct `Gc<ArrayData>` addresses
//! (`Gc::make_mut` copies an aliased node), so a node-keyed lock excludes
//! nothing, while the cell is the one thing every alias genuinely shares. The
//! node address is the fallback for an uncelled root. It is deliberately not
//! `ContainerCell`'s own `Mutex`: `descend_container_ref` must take that to
//! produce the pointer it returns, so holding it across the mutation would
//! self-deadlock on the next read of the same cell. See ADR-0068 §7.
//!
//! Three properties keep it affordable and deadlock-free:
//!
//! - **Single-threaded programs pay one relaxed atomic load.** Nothing is
//!   locked until a thread that can run user VM code has actually been spawned
//!   ([`note_mutator_thread_spawned`], ADR-0068 §4 step 1).
//! - **A thread holds at most one of these locks at a time.** A nested
//!   acquisition is a no-op, so no lock-ordering cycle can exist between two
//!   threads and a re-entrant store (`@a[0] = ...` reaching another container
//!   store while the first is in flight) cannot self-deadlock.
//! - **The guarded region is a leaf.** Callers take it around the structural
//!   mutation itself, not around a region that can call back into user Raku
//!   code, so a holder never blocks on another thread while holding it.
//!
//! Measured (2026-09-09, ADR-0068 §14, [#7613]): "affordable" holds in both
//! directions. A program that never spawns a mutator thread is within noise
//! over 6.4M reads that would each have locked; a program that spawns one and
//! then reads a bound container single-threaded pays +5-7% on a loop that does
//! nothing else; and a genuinely concurrent one runs 12-13% FASTER with these
//! locks than without, because serializing readers on a stripe is cheaper than
//! letting several cores contend on the cell's own `Mutex<Value>` and on the
//! inner node's refcount atomics. `STRIPES` is not a lever either: four
//! independent cells measure -0.6% / +3.2%, and where the cost concentrates
//! (one hot cell) more stripes cannot help, since excluding on that cell is
//! what correctness requires.
//!
//! [#7613]: https://github.com/tokuhirom/mutsu/issues/7613
//!
//! The at-most-one rule leaves a known hole — a read of a *different* cell,
//! reached from inside a guarded store, is unprotected. ADR-0068 §6 question 1
//! anticipated exactly this and set the stress harness rather than the argument
//! as the acceptance gate; it is at 0/240 where the unfixed build was 93/96.

use std::cell::Cell;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{RwLock, RwLockReadGuard, RwLockWriteGuard};

/// Set once a thread that can run user VM code has been spawned; never
/// cleared. A program that never spawns one skips every lock below.
// Process flag: a container does not know which threads can reach it. A lane that
// declines for this flag leaves the access to one that takes the container's
// lock (ADR-0068), not to the general path.
static MULTI_MUTATOR_THREADS: AtomicBool = AtomicBool::new(false);

/// Record that a second VM mutator thread now exists. Called from the
/// registered-spawn helpers in `runtime::builtins_system`.
pub fn note_mutator_thread_spawned() {
    MULTI_MUTATOR_THREADS.store(true, Ordering::Relaxed);
}

/// Whether more than one VM mutator thread has ever been live. This is the
/// ADR-0068 §4 step 1 gate: it is deliberately sticky (never cleared when a
/// thread finishes), because a container written by a thread that has since
/// exited can still be aliased by one that has not.
#[inline]
pub fn multi_mutator_threads_live() -> bool {
    MULTI_MUTATOR_THREADS.load(Ordering::Relaxed)
}

/// Number of striped mutexes. A power of two so the index is a mask.
const STRIPES: usize = 64;

/// One stripe on a cache line of its own. A bare `Mutex<()>` is four bytes,
/// so the 64 stripes packed into four cache lines: every cell read on every
/// thread took one of them with an atomic read-modify-write, and threads
/// working on unrelated cells bounced the same four lines between cores
/// (false sharing). Measured on ParaSeq's degree-3 `.max(:p)` loop, the
/// three workers' combined CPU time was ~2x a single worker's for the same
/// instruction count (#17337).
#[repr(align(128))]
pub(super) struct Stripe(pub(super) RwLock<()>);

pub(super) static STRIPE_LOCKS: [Stripe; STRIPES] = [const { Stripe(RwLock::new(())) }; STRIPES];

fn stripe_for(addr: usize) -> &'static RwLock<()> {
    &STRIPE_LOCKS[stripe_index(addr)].0
}

pub(super) fn stripe_index(addr: usize) -> usize {
    // Container nodes are heap allocations, so the low bits are alignment
    // padding; shift them out before masking or every node lands in a handful
    // of stripes.
    (addr >> 4) & (STRIPES - 1)
}

thread_local! {
    /// Whether this thread already holds a container-structure lock. See the
    /// module docs: at most one per thread is what makes the scheme
    /// deadlock-free without a re-entrant mutex.
    pub(super) static HOLDS_STRUCT_LOCK: Cell<bool> = const { Cell::new(false) };
    /// The stripe indices this thread's guard holds (`NO_STRIPE` for none),
    /// so a caller nested inside a guard can ask whether it already covers a
    /// key ([`ContainerStructGuard::held_covers`]).
    pub(super) static HELD_STRIPES: Cell<(usize, usize)> = const { Cell::new((NO_STRIPE, NO_STRIPE)) };
    /// Whether this thread's guard holds its stripes on the shared side
    /// (ADR-18752 D1: an in-range element store).
    static HOLDS_SHARED_SIDE: Cell<bool> = const { Cell::new(false) };
}

const NO_STRIPE: usize = usize::MAX;

/// Held for the duration of an aliased container's structural mutation.
///
/// Obtain it with [`ContainerStructGuard::acquire_for`] and keep it in a local
/// so it is released when the mutation region ends.
pub struct ContainerStructGuard {
    _guard: StripeGuard,
    /// The node's stripe, for a celled container whose node hashes to a
    /// different stripe than its cell. See [`Self::acquire_for`].
    pub(super) node_guard: Option<StripeGuard>,
}

impl ContainerStructGuard {
    /// Lock the stripe covering a container the caller is about to mutate
    /// structurally, if a lock is needed at all.
    ///
    /// `cell_addr` is the address of the shared `ContainerRef` cell the
    /// container was reached through, when there was one; it takes precedence
    /// over the container node, because two threads writing one celled
    /// container share the cell but NOT the node — measured, they reach 13
    /// distinct node addresses, since `Gc::make_mut` copies an aliased node.
    /// The node address is the fallback for an uncelled root.
    ///
    /// Returns `None` — and locks nothing — when the process has never spawned
    /// a second VM mutator thread, when this thread already holds one of these
    /// locks, or when there is nothing shared to key on.
    pub fn acquire_for(cell_addr: Option<usize>, container: &crate::value::Value) -> Option<Self> {
        if !multi_mutator_threads_live() {
            return None;
        }
        let node = container_node_addr(container);
        match (cell_addr, node) {
            // A container reached through a cell is keyed on BOTH: the cell is
            // what two threads writing through it share (they can hold
            // different nodes once `Gc::make_mut` copies an aliased one), and
            // the node is what a reader that was handed the container itself
            // (an argument, a `.map` source) keys on, since it never saw the
            // cell. A writer that mutates the node in place
            // (`gc_contents_mut`) must exclude both (#13016).
            (Some(cell), Some(node)) => Self::acquire_pair(cell, node),
            (Some(addr), None) | (None, Some(addr)) => Self::acquire(addr),
            (None, None) => None,
        }
    }

    /// [`Self::acquire_for`] for a writer that holds the cell itself: keyed on
    /// the cell and on the node the cell holds while the stripes are held. The
    /// node is read before the stripes are taken, so a writer that re-seats
    /// the cell in between would leave the wrong node stripe held; the read is
    /// repeated under the stripes and the pair re-taken until they agree.
    // Cost: O(1) expected; one retry per concurrent re-seat of the cell.
    pub fn acquire_for_celled(cell: &crate::value::ContainerCell) -> Option<Self> {
        Self::acquire_for_cell_holding(std::ptr::from_ref(cell) as usize, || cell.load())
    }

    /// [`Self::acquire_for_celled`] for a caller that reaches the cell's value
    /// through its own path (`load`, run before and under the stripes, returns
    /// what the cell at `cell_addr` holds now; under the stripes it must not
    /// block on one).
    // Cost: O(1) expected, plus two calls of `load`; one retry per concurrent
    // re-seat of the cell.
    pub fn acquire_for_cell_holding(
        cell_addr: usize,
        mut load: impl FnMut() -> crate::value::Value,
    ) -> Option<Self> {
        if !multi_mutator_threads_live() {
            return None;
        }
        loop {
            let node = container_node_addr(&load());
            let guard = match node {
                Some(node) => Self::acquire_pair(cell_addr, node),
                None => Self::acquire(cell_addr),
            }?;
            if container_node_addr(&load()) == node {
                return Some(guard);
            }
        }
    }

    /// [`Self::acquire_for`] for a pure read that walks two containers
    /// together (`eqv`): keyed on both nodes, taken in stripe order like
    /// every pair (#13079).
    // Cost: O(1).
    pub fn acquire_for_both(a: &crate::value::Value, b: &crate::value::Value) -> Option<Self> {
        if !multi_mutator_threads_live() {
            return None;
        }
        match (container_node_addr(a), container_node_addr(b)) {
            (Some(x), Some(y)) => Self::acquire_pair(x, y),
            (Some(x), None) | (None, Some(x)) => Self::acquire(x),
            (None, None) => None,
        }
    }

    /// Lock the stripes of two keys. They are taken in stripe order, which is
    /// the one order every pair acquisition uses, so two threads cannot wait
    /// on each other; a single-key acquisition holds one stripe and waits for
    /// none, which keeps the scheme deadlock-free.
    pub(super) fn acquire_pair(a: usize, b: usize) -> Option<Self> {
        let (ia, ib) = (stripe_index(a), stripe_index(b));
        if ia == ib {
            return Self::acquire(a);
        }
        if HOLDS_STRUCT_LOCK.with(Cell::get) {
            return None;
        }
        HOLDS_STRUCT_LOCK.with(|held| held.set(true));
        let lock = |i: usize| StripeGuard::Exclusive {
            _held: STRIPE_LOCKS[i]
                .0
                .write()
                .unwrap_or_else(|poisoned| poisoned.into_inner()),
        };
        let first = lock(ia.min(ib));
        let second = lock(ia.max(ib));
        HELD_STRIPES.with(|held| held.set((ia, ib)));
        Some(Self {
            _guard: first,
            node_guard: Some(second),
        })
    }

    /// Exclude concurrent access to what a shared `ContainerRef`/`ContainerView`
    /// cell points at.
    ///
    /// The cell's own `Mutex<Value>` is NOT enough on its own: a reader takes it
    /// to clone the inner `Value` out, while the element store derives a raw
    /// pointer into the same slot, releases the lock, and mutates for the rest
    /// of the statement (see `Interpreter::descend_container_ref`). The two
    /// therefore never exclude each other, and a reader can clone a `Value`
    /// mid-overwrite — which increments the refcount of a node the writer has
    /// already dropped. Both sides take this instead.
    pub fn acquire_for_cell(cell: &crate::gc::Gc<crate::value::ContainerCell>) -> Option<Self> {
        if !multi_mutator_threads_live() {
            return None;
        }
        Self::acquire(crate::gc::Gc::as_ptr(cell) as usize)
    }

    /// The address-keyed half of [`Self::acquire_for`], for a caller that
    /// already knows the node address.
    pub fn acquire(addr: usize) -> Option<Self> {
        if !multi_mutator_threads_live() || HOLDS_STRUCT_LOCK.with(Cell::get) {
            return None;
        }
        HOLDS_STRUCT_LOCK.with(|held| held.set(true));
        // A panic inside a guarded region poisons the stripe, and every
        // unrelated container that hashes to it would then panic too. The
        // invariant this lock protects is "one writer at a time", which a
        // previous panic does not invalidate, so recover rather than propagate.
        let guard = StripeGuard::Exclusive {
            _held: stripe_for(addr)
                .write()
                .unwrap_or_else(|poisoned| poisoned.into_inner()),
        };
        HELD_STRIPES.with(|held| held.set((stripe_index(addr), NO_STRIPE)));
        Some(Self {
            _guard: guard,
            node_guard: None,
        })
    }
}

impl ContainerStructGuard {
    /// Whether the guard this thread already holds covers every key in
    /// `addrs`: each one hashes to a stripe the guard holds, so this thread
    /// already excludes every other reader and writer keyed on it. For a
    /// caller nested inside a guarded region, where [`Self::acquire_for`]
    /// returns `None` because the thread holds one already. `false` when this
    /// thread holds none.
    // Cost: O(k), k = keys.
    pub fn held_covers(addrs: &[usize]) -> bool {
        let (a, b) = HELD_STRIPES.with(Cell::get);
        // The shared side excludes no other store, so it covers nothing.
        !HOLDS_SHARED_SIDE.with(Cell::get)
            && a != NO_STRIPE
            && addrs.iter().all(|&addr| {
                let i = stripe_index(addr);
                i == a || i == b
            })
    }
}

/// A [`ContainerStructGuard`] over a container, and the stripes of the rows a
/// chained store (`@a[$i][$j] = v`) passes below it. A lane that writes a row
/// alone (an element store, `@a[$i].push(v)`) holds only the row's stripe, so
/// the container's own stripes do not keep it out while the row is resized in
/// place.
///
/// [`ContainerStructGuard::held_covers`] does not know the rows' stripes: a lane
/// nested in this guard declines a row and leaves it to the holder.
pub struct ContainerRowGuard {
    _rows: Vec<StripeGuard>,
    _container: ContainerStructGuard,
}

/// What the guards over one row are keyed on: its cell, when it has one, and
/// its node (`ContainerStructGuard::acquire_for`).
pub type RowKeys = [Option<usize>; 2];

impl ContainerRowGuard {
    /// Take `container`, then the stripes of each row that `row_keys` finds: it
    /// is asked for the rows 0, 1, ... levels below the container (one
    /// [`RowKeys`], or the keys of all rows that a slice reaches there) while the
    /// stripes of all the levels above are held, until it answers `None`.
    /// `None` when `container` gives none (no second mutator thread, or this
    /// thread already holds a guard).
    // Cost: O(r^2) expected, r = rows, plus 2r + 1 calls of `row_keys` per try;
    // one more try each time another thread holds a row or re-seats its cell.
    pub fn acquire<K>(
        mut container: impl FnMut() -> Option<ContainerStructGuard>,
        row_keys: impl Fn(usize) -> Option<K>,
    ) -> Option<Self>
    where
        K: AsRef<[Option<usize>]> + PartialEq,
    {
        'retry: loop {
            let held = container()?;
            let (a, b) = HELD_STRIPES.with(Cell::get);
            let mut stripes = vec![a];
            stripes.extend((b != NO_STRIPE).then_some(b));
            let mut rows = Vec::new();
            for level in 0.. {
                let Some(keys) = row_keys(level) else {
                    break;
                };
                for row in keys.as_ref().iter().flatten().copied().map(stripe_index) {
                    if stripes.contains(&row) {
                        continue;
                    }
                    let Some(guard) = Self::take_row(row, &stripes) else {
                        // Let go of everything, wait until the row is free,
                        // start over.
                        drop(rows);
                        drop(held);
                        drop(
                            STRIPE_LOCKS[row]
                                .0
                                .write()
                                .unwrap_or_else(|p| p.into_inner()),
                        );
                        continue 'retry;
                    };
                    stripes.push(row);
                    rows.push(guard);
                }
                // The node was read before its stripe was held.
                if row_keys(level).as_ref() != Some(&keys) {
                    continue 'retry;
                }
            }
            return Some(Self {
                _rows: rows,
                _container: held,
            });
        }
    }

    /// The stripe `row`, beside the `held` ones: waiting for it is safe in
    /// stripe order only, like for every pair, so `None` when another thread
    /// has it and it comes before one of them.
    // Cost: O(h), h = `held`.
    fn take_row(row: usize, held: &[usize]) -> Option<StripeGuard> {
        let lock = &STRIPE_LOCKS[row].0;
        let guard = if held.iter().all(|held| row > *held) {
            lock.write().unwrap_or_else(|p| p.into_inner())
        } else {
            match lock.try_write() {
                Ok(guard) => guard,
                Err(std::sync::TryLockError::Poisoned(p)) => p.into_inner(),
                Err(std::sync::TryLockError::WouldBlock) => return None,
            }
        };
        Some(StripeGuard::Exclusive { _held: guard })
    }
}

/// One held stripe, on either side of ADR-18752 D1's reader/writer lock.
/// The roles are inverted from the usual read/write meaning: the *shared*
/// side is an in-range element store, which excludes no other such store; the
/// *exclusive* side is everything else that holds a stripe (every structural
/// write and every live-node read), as under ADR-0068.
pub(super) enum StripeGuard {
    Exclusive {
        _held: RwLockWriteGuard<'static, ()>,
    },
    Shared {
        _held: RwLockReadGuard<'static, ()>,
    },
}

impl ContainerStructGuard {
    /// Take the stripes of a celled array's `cell` and `node` on the SHARED
    /// side, for an in-range element store (ADR-18752 D1). The keys are the
    /// ones every exclusive holder of this container takes, so the store still
    /// excludes every structural write and live-node read; it excludes no
    /// other in-range store.
    ///
    /// `None` when no second mutator thread exists (nothing to exclude) or
    /// when this thread already holds a stripe: the at-most-one rule holds for
    /// both sides, and the caller then takes the ordinary path.
    // Cost: O(1).
    pub fn acquire_shared_pair(cell: usize, node: usize) -> Option<Self> {
        if !multi_mutator_threads_live() || HOLDS_STRUCT_LOCK.with(Cell::get) {
            return None;
        }
        let (ia, ib) = (stripe_index(cell), stripe_index(node));
        let shared = |i: usize| StripeGuard::Shared {
            _held: STRIPE_LOCKS[i]
                .0
                .read()
                .unwrap_or_else(|poisoned| poisoned.into_inner()),
        };
        HOLDS_STRUCT_LOCK.with(|held| held.set(true));
        HOLDS_SHARED_SIDE.with(|held| held.set(true));
        // Stripe order, like every pair, so no two threads wait on each other.
        let first = shared(ia.min(ib));
        let second = (ia != ib).then(|| shared(ia.max(ib)));
        HELD_STRIPES.with(|held| held.set((ia, if ia == ib { NO_STRIPE } else { ib })));
        Some(Self {
            _guard: first,
            node_guard: second,
        })
    }
}

impl Drop for ContainerStructGuard {
    fn drop(&mut self) {
        HOLDS_STRUCT_LOCK.with(|held| held.set(false));
        HOLDS_SHARED_SIDE.with(|held| held.set(false));
        HELD_STRIPES.with(|held| held.set((NO_STRIPE, NO_STRIPE)));
    }
}

impl crate::value::ContainerCell {
    /// Replace the value this cell holds, under the cell's stripe as well as
    /// its own mutex, and return the value it held before.
    ///
    /// The mutex alone excludes only the other holders of the mutex. A writer
    /// that mutates through the pointer `descend_container_ref` derives (a
    /// `Mut` method row, `push_to_shared_var`, an element store) holds the
    /// cell's stripe instead and has released the mutex, so a bare
    /// `*cell.lock() = v` replaced the slot under it: the two dropped the old
    /// node twice, and the main thread later died on `Gc::drop strong-count
    /// underflow` (#13016, a callee's `@x` writeback racing a worker's
    /// `@x.splice`). Every store that replaces a cell's whole value goes
    /// through here. A no-op beyond the mutex until a second VM mutator thread
    /// exists, and when this thread already holds a stripe.
    ///
    /// The old value is returned rather than dropped inside the locks, so a
    /// caller that does not want it drops it with nothing held.
    // Cost: O(1).
    pub fn store(&self, value: crate::value::Value) -> crate::value::Value {
        let _structure = ContainerStructGuard::acquire(std::ptr::from_ref(self) as usize);
        let mut slot = self
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        std::mem::replace(&mut *slot, value)
    }

    /// A clone of the value this cell holds, taken under the cell's stripe as
    /// well as its mutex: the read half of [`Self::store`]. Cloning under the
    /// mutex alone can take a refcount on a node that a writer holding the
    /// stripe (and not the mutex) is dropping at that moment (#13016). A
    /// reader that only inspects the value in place uses `Value::with_deref`,
    /// which takes the same pair.
    // Cost: O(1).
    pub fn load(&self) -> crate::value::Value {
        if let Some(published) = self.published_value() {
            return published;
        }
        let _structure = ContainerStructGuard::acquire(std::ptr::from_ref(self) as usize);
        self.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Whether this cell holds exactly `current` -- the same word, as
    /// [`crate::value::Value::same_binding`] compares -- read under the same
    /// locks as [`Self::load`]. A caller that keeps a loaded copy can skip a
    /// reload (a clone plus a release of the copy it replaces) when the cell
    /// still holds the value it already has.
    ///
    /// The cell's `published` word answers most asks without a lock
    /// (`cell_bound`); only a cell whose word it cannot vouch for takes the
    /// locks.
    // Cost: O(1).
    #[inline]
    pub fn holds_binding(&self, current: &crate::value::Value) -> bool {
        match self.bound_holds(current) {
            Some(answer) => answer,
            None => self.holds_binding_locked(current),
        }
    }

    /// [`Self::holds_binding`] under the cell's locks.
    // Cost: O(1).
    #[inline(never)]
    fn holds_binding_locked(&self, current: &crate::value::Value) -> bool {
        if let Some(published) = self.published_value() {
            return published.same_binding(current);
        }
        let _structure = ContainerStructGuard::acquire(std::ptr::from_ref(self) as usize);
        self.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .same_binding(current)
    }
}

/// The address of `container`'s backing GC node. This is the FALLBACK key, used
/// only when the container was not reached through a cell -- two threads that
/// share a cell do not reliably share a node (see `acquire_for`). `None` for
/// anything without shared structure.
pub fn container_node_addr(container: &crate::value::Value) -> Option<usize> {
    match container.view() {
        crate::value::ValueView::Array(items, ..) => Some(crate::gc::Gc::as_ptr(&items) as usize),
        crate::value::ValueView::Hash(map) => Some(crate::gc::Gc::as_ptr(&map) as usize),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_row_guard_keeps_others_out_of_both_containers() {
        note_mutator_thread_spawned();
        // Every order of the stripes, and one stripe for all.
        for keys in [
            [0x10, 0x20, 0x30],
            [0x30, 0x20, 0x10],
            [0x20, 0x30, 0x10],
            [0x10, 0x10, 0x10],
        ] {
            let [outer, cell, node] = keys;
            let guard = ContainerRowGuard::acquire(
                || ContainerStructGuard::acquire(outer),
                |level| match level {
                    0 => Some([Some(cell), None]),
                    1 => Some([Some(cell), Some(node)]),
                    _ => None,
                },
            );
            assert!(guard.is_some());
            for key in keys {
                let free = std::thread::spawn(move || stripe_for(key).try_write().is_ok());
                assert!(!free.join().expect("the probe ends"));
            }
            assert!(ContainerStructGuard::acquire(0x40).is_none());
            drop(guard);
            for key in keys {
                assert!(stripe_for(key).try_write().is_ok());
            }
        }
    }

    #[test]
    fn a_thread_takes_at_most_one_structure_lock() {
        note_mutator_thread_spawned();
        let outer = ContainerStructGuard::acquire(0x1000);
        assert!(outer.is_some(), "first acquisition locks");
        let inner = ContainerStructGuard::acquire(0x2000);
        assert!(
            inner.is_none(),
            "a nested acquisition must be a no-op, or two threads could take \
             two stripes in opposite orders and deadlock"
        );
        drop(inner);
        drop(outer);
        assert!(
            ContainerStructGuard::acquire(0x2000).is_some(),
            "the thread-local flag must be cleared on drop"
        );
    }

    #[test]
    fn a_celled_container_locks_both_its_cell_and_its_node() {
        // A writer through a `:=` cell and a reader handed the container
        // itself must exclude each other (#13016): the writer holds the cell's
        // stripe AND the node's, the reader only knows the node.
        note_mutator_thread_spawned();
        let (cell, node) = (0x7020, 0x7030);
        assert_ne!(stripe_index(cell), stripe_index(node));
        let writer = ContainerStructGuard::acquire_pair(cell, node);
        assert!(writer.is_some());
        let (cell_free, node_free) = std::thread::spawn(move || {
            (
                stripe_for(cell).try_write().is_ok(),
                stripe_for(node).try_write().is_ok(),
            )
        })
        .join()
        .unwrap();
        assert!(!cell_free, "the cell's stripe is held");
        assert!(!node_free, "the node's stripe is held");
        drop(writer);
        assert!(stripe_for(node).try_write().is_ok());
        // One key, or two keys on one stripe, takes a single lock.
        assert!(ContainerStructGuard::acquire_pair(0x8040, 0x8040 + (STRIPES << 4)).is_some());
    }

    #[test]
    fn stripes_are_stable_and_spread() {
        assert!(std::ptr::eq(stripe_for(0x5550), stripe_for(0x5550)));
        let distinct = (0..STRIPES)
            .map(|i| stripe_for(0x1000 + (i << 4)) as *const _)
            .collect::<std::collections::HashSet<_>>();
        assert_eq!(
            distinct.len(),
            STRIPES,
            "consecutive nodes must not collide"
        );
    }
}
