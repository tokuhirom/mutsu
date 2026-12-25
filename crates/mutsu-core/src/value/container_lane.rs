//! What a fast container lane holds around one access (ADR-23783 D3).
//!
//! A lane that reads or writes an `Array` / `Hash` node in place used to step
//! aside for the rest of the process once a second thread had existed. It
//! takes the container's ADR-0068 stripes instead: the node's for a container
//! the frame's slot holds itself, the binding cell's and the node's for one
//! held in a cell. The guarded access is a leaf: it runs no user code, and it
//! reaches no safepoint with the guard held.
//!
//! A program with one thread pays one relaxed load per access.

use std::cell::Cell;
use std::marker::PhantomData;
use std::mem::ManuallyDrop;

use super::container_lock::{
    ContainerStructGuard, STRIPE_LOCKS, StripeGuard, container_node_addr,
    multi_mutator_threads_live, stripe_index,
};
use super::{ContainerCell, Value};

/// The exclusion a lane holds: empty while no second mutator thread has
/// existed, or when a guard this thread already holds covers the container.
///
/// It is one flag: the stripes themselves wait in [`PARKED`], so a lane of a
/// program with one thread moves no lock guards around and drops nothing.
#[must_use]
pub struct LaneGuard {
    locked: bool,
    /// The stripes belong to the thread that took them.
    _thread: PhantomData<*const ()>,
}

thread_local! {
    /// The stripes of this thread's live [`LaneGuard`]. A thread holds at most
    /// one [`ContainerStructGuard`], so one place is enough. `ManuallyDrop`
    /// keeps the thread-local free of a destructor.
    static PARKED: Cell<Option<ManuallyDrop<ContainerStructGuard>>> = const { Cell::new(None) };
}

impl Drop for LaneGuard {
    // Cost: O(1), one test when nothing is held.
    #[inline(always)]
    fn drop(&mut self) {
        if self.locked {
            release_parked();
        }
    }
}

// Cost: O(1).
#[inline(never)]
fn release_parked() {
    drop(PARKED.take().map(ManuallyDrop::into_inner));
}

impl LaneGuard {
    /// No exclusion: nothing to exclude, or an enclosing guard does it.
    pub const FREE: LaneGuard = LaneGuard {
        locked: false,
        _thread: PhantomData,
    };

    /// Whether this thread holds stripes for a lane.
    // Cost: O(1).
    pub fn parked() -> bool {
        PARKED.with(|parked| {
            let guard = parked.take();
            let held = guard.is_some();
            parked.set(guard);
            held
        })
    }

    // Cost: O(1).
    fn park(guard: ContainerStructGuard) -> LaneGuard {
        let before = PARKED.replace(Some(ManuallyDrop::new(guard)));
        debug_assert!(before.is_none(), "a thread holds one container guard");
        LaneGuard {
            locked: true,
            _thread: PhantomData,
        }
    }

    /// Exclude every other thread from the node at `node`. `None` when this
    /// thread already holds a guard that does not cover it (a thread holds
    /// one guard at a time): the caller declines.
    // Cost: O(1), one relaxed load until a second mutator thread exists.
    #[inline(always)]
    pub fn node(node: usize) -> Option<LaneGuard> {
        if !multi_mutator_threads_live() {
            return Some(Self::FREE);
        }
        Self::node_locked(node)
    }

    // Cost: O(1), one stripe.
    #[inline(never)]
    fn node_locked(node: usize) -> Option<LaneGuard> {
        match ContainerStructGuard::acquire(node) {
            Some(guard) => Some(Self::park(guard)),
            None => ContainerStructGuard::held_covers(&[node]).then_some(Self::FREE),
        }
    }

    /// Exclude every other thread from `cell` and from the container `bound`,
    /// which the caller loaded from the cell earlier. `None` when the cell no
    /// longer holds that very value, or as for [`Self::node`].
    // Cost: O(1), one relaxed load until a second mutator thread exists; then
    // the pair of stripes and one atomic load.
    #[inline(always)]
    pub fn cell_holding(cell: &ContainerCell, bound: &Value) -> Option<LaneGuard> {
        if !multi_mutator_threads_live() {
            return Some(Self::FREE);
        }
        Self::cell_holding_locked(cell, bound)
    }

    // Cost: O(1), a pair of stripes.
    #[inline(never)]
    fn cell_holding_locked(cell: &ContainerCell, bound: &Value) -> Option<LaneGuard> {
        let node = container_node_addr(bound)?;
        let addr = std::ptr::from_ref(cell) as usize;
        let guard = match ContainerStructGuard::acquire_pair(addr, node) {
            Some(guard) => Self::park(guard),
            None => ContainerStructGuard::held_covers(&[addr, node]).then_some(Self::FREE)?,
        };
        cell.holds_binding(bound).then_some(guard)
    }

    /// [`Self::cell_holding`] on the shared side, for a run of in-range word
    /// stores (`array_shared_store::store_word_in_range`): it excludes what
    /// that store must exclude, and no other such store. `None` also when this
    /// thread already holds a guard.
    // Cost: O(1), a pair of stripes.
    #[inline(never)]
    pub fn cell_holding_shared(cell: &ContainerCell, bound: &Value) -> Option<LaneGuard> {
        let node = container_node_addr(bound)?;
        let addr = std::ptr::from_ref(cell) as usize;
        let guard = ContainerStructGuard::acquire_shared_pair(addr, node)?;
        cell.holds_binding(bound).then(|| Self::park(guard))
    }

    /// The container `cell` holds now, with every other thread excluded from
    /// the cell and from that container's node. `None` when the cell holds no
    /// container, or as for [`Self::node`].
    // Cost: O(1): the cell's mutex, plus a pair of stripes once a second
    // mutator thread exists.
    #[inline]
    pub fn load_cell(cell: &ContainerCell) -> Option<(Value, LaneGuard)> {
        if multi_mutator_threads_live() {
            return Self::load_cell_locked(cell);
        }
        let value = cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        Some((value, Self::FREE))
    }

    // Cost: O(1) expected; one retry per concurrent re-seat of the cell.
    #[inline(never)]
    fn load_cell_locked(cell: &ContainerCell) -> Option<(Value, LaneGuard)> {
        let load = || {
            cell.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone()
        };
        let addr = std::ptr::from_ref(cell) as usize;
        if ContainerStructGuard::held() {
            if !ContainerStructGuard::held_covers(&[addr]) {
                return None;
            }
            let value = load();
            let node = container_node_addr(&value)?;
            return ContainerStructGuard::held_covers(&[node]).then_some((value, Self::FREE));
        }
        loop {
            // The value is cloned under the cell's stripe, which every writer
            // that re-seats the cell holds.
            let guard = ContainerStructGuard::acquire(addr)?;
            let value = load();
            let node = container_node_addr(&value)?;
            // The node's stripe is added when that keeps the stripe order,
            // or when it is free: a thread never waits out of order.
            match guard.with_second(node) {
                Ok(guard) => return Some((value, Self::park(guard))),
                Err(released) => drop(released),
            }
            let guard = ContainerStructGuard::acquire_pair(addr, node)?;
            if cell.holds_binding(&value) {
                return Some((value, Self::park(guard)));
            }
        }
    }
}

impl ContainerStructGuard {
    /// Whether this thread holds a container guard.
    // Cost: O(1).
    #[inline]
    pub fn held() -> bool {
        super::container_lock::HOLDS_STRUCT_LOCK.with(std::cell::Cell::get)
    }

    /// Add the stripe of `node` to a guard that holds one stripe exclusively,
    /// if that needs no waiting out of stripe order; `Err` hands the guard
    /// back otherwise.
    // Cost: O(1).
    fn with_second(mut self, node: usize) -> Result<Self, Self> {
        let first = super::container_lock::HELD_STRIPES
            .with(std::cell::Cell::get)
            .0;
        let second = stripe_index(node);
        if first == second {
            return Ok(self);
        }
        let lock = &STRIPE_LOCKS[second].0;
        let held = if second > first {
            lock.write()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        } else {
            match lock.try_write() {
                Ok(held) => held,
                Err(std::sync::TryLockError::Poisoned(p)) => p.into_inner(),
                Err(std::sync::TryLockError::WouldBlock) => return Err(self),
            }
        };
        self.node_guard = Some(StripeGuard::Exclusive { _held: held });
        super::container_lock::HELD_STRIPES.with(|h| h.set((first, second)));
        Ok(self)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::container_lock::note_mutator_thread_spawned;

    #[test]
    fn a_lane_guard_covers_the_container_and_nothing_else() {
        note_mutator_thread_spawned();
        let a = Value::real_array(vec![Value::int(1)]);
        let node = container_node_addr(&a).expect("an array has a node");
        let guard = LaneGuard::node(node);
        assert!(guard.is_some() && ContainerStructGuard::held());
        // A nested access of the same container runs under the same guard; one
        // of a container on another stripe declines.
        assert!(LaneGuard::node(node).is_some());
        assert!(LaneGuard::node(node + (1 << 4)).is_none());
        drop(guard);
        assert!(!ContainerStructGuard::held());
    }

    #[test]
    fn a_reseated_cell_declines() {
        note_mutator_thread_spawned();
        let a = Value::real_array(vec![Value::int(1)]);
        let cell = ContainerCell::new(a.clone());
        assert!(LaneGuard::cell_holding(&cell, &a).is_some());
        cell.store(Value::real_array(vec![Value::int(2)]));
        assert!(LaneGuard::cell_holding(&cell, &a).is_none());
        assert!(!ContainerStructGuard::held());
    }

    #[test]
    fn a_cell_load_holds_the_cell_and_the_node() {
        note_mutator_thread_spawned();
        // Enough cells and nodes to meet both stripe orders.
        for _ in 0..200 {
            let cell = Box::new(ContainerCell::new(Value::real_array(vec![Value::int(1)])));
            let (value, guard) = LaneGuard::load_cell(&cell).expect("a container");
            let node = container_node_addr(&value).expect("a node");
            let addr = std::ptr::from_ref(&*cell) as usize;
            assert!(ContainerStructGuard::held_covers(&[addr, node]));
            drop(guard);
            assert!(!ContainerStructGuard::held());
        }
        let scalar = ContainerCell::new(Value::int(1));
        assert!(LaneGuard::load_cell(&scalar).is_none());
        assert!(!ContainerStructGuard::held());
    }

    /// Writers through a cell and a thread that re-seats it: no store is
    /// made to a node another thread is restructuring (Miri checks the rest).
    #[test]
    fn lanes_race_a_reseating_thread() {
        note_mutator_thread_spawned();
        let cell = ContainerCell::new(Value::real_array(vec![Value::int(0)]));
        let rounds = if cfg!(miri) { 5 } else { 500 };
        std::thread::scope(|s| {
            for _ in 0..2 {
                s.spawn(|| {
                    for i in 0..rounds {
                        let Some((value, _guard)) = LaneGuard::load_cell(&cell) else {
                            panic!("the cell always holds an array");
                        };
                        let crate::value::ValueView::Array(items, _) = value.view() else {
                            panic!("the cell always holds an array");
                        };
                        // SAFETY: the guard excludes every other reader and
                        // writer of the node, and no borrow into it is live.
                        let data = unsafe { crate::value::gc_contents_mut(&items) };
                        data.push(Value::str(format!("{i}")));
                    }
                });
            }
            s.spawn(|| {
                for _ in 0..rounds {
                    drop(cell.store(Value::real_array(vec![Value::int(0)])));
                }
            });
        });
        assert!(!ContainerStructGuard::held());
    }
}
