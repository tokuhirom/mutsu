//! A `for @a` loop keeps iterating the elements it started with when the
//! body assigns `@a` wholesale (#22125).
//!
//! Rakudo's Array iterator holds the array's reified storage; `@a = 7, 8`
//! gives the array new storage, so the remaining iterations still bind the
//! old element containers (writes through `$_` reach containers nothing else
//! holds). mutsu's whole-container assignment instead refills the SAME node
//! in place (`array_inplace_reassign`, which keeps the container's identity),
//! and a live `for` reads that node by index, so the remaining iterations saw
//! the new contents.
//!
//! The cost stays with the assignment. A live array loop counts itself in a
//! thread-local counter for its extent; a refill while any such loop runs
//! moves the old contents into a fresh node and posts it, keyed by the
//! refilled node, with a sequence number, when one of the loops may be reading
//! that node (a refill of any other array has no reader to tell, and posting
//! it would keep its old contents until the outermost loop ends). Each loop compares the sequence
//! counter with the one it last saw once per iteration (one relaxed
//! atomic load); when it moved, the loop picks up a node posted for the node it is
//! reading, and from then on reads, and aliases into, that detached node.
//! With no live loop running, the refill pays one counter check. The posts
//! are dropped when the last live loop ends.
//!
//! A refill from another thread is not seen: the registry is per thread, as
//! a concurrent wholesale assignment to an array a loop is iterating is a
//! data race in rakudo too.

use super::*;
use crate::value::MapGrepItems;
use std::cell::{Cell, RefCell};
use std::sync::atomic::{AtomicU64, Ordering};

/// Sequence number of the last hand-over, on any thread. A process-wide
/// atomic rather than a thread-local, as the per-iteration check is one
/// relaxed load of it; a hand-over on another thread only costs this
/// thread's loops a look at their (empty) posts.
static HANDOVERS: AtomicU64 = AtomicU64::new(0);

/// The current hand-over sequence number.
// Cost: O(1).
#[inline]
fn handovers() -> u64 {
    HANDOVERS.load(Ordering::Relaxed)
}

thread_local! {
    /// Live array `for` loops running on this thread.
    static LIVE_LOOPS: Cell<u32> = const { Cell::new(0) };
    /// How many live loops read a node of each [`reader_slot`].
    static READERS: [Cell<u32>; READER_SLOTS] = const { [const { Cell::new(0) }; READER_SLOTS] };
    /// `HANDOVERS` when `POSTED` was last cleared.
    static CLEARED_AT: Cell<u64> = const { Cell::new(0) };
    /// The hand-overs since the outermost live loop began: (refilled node,
    /// sequence number, node holding its old contents).
    static POSTED: RefCell<Vec<(usize, u64, Value)>> = const { RefCell::new(Vec::new()) };
}

/// How many counters `READERS` has.
const READER_SLOTS: usize = 256;

/// The `READERS` counter for the node at `node`: nodes may share one.
// Cost: O(1).
#[inline]
fn reader_slot(node: usize) -> usize {
    ((node >> 4) ^ (node >> 12)) % READER_SLOTS
}

/// Count one more (or one less) live loop reading `node`.
// Cost: O(1).
#[inline]
fn count_reader(node: usize, step: impl Fn(u32) -> u32) {
    READERS.with(|slots| {
        let slot = &slots[reader_slot(node)];
        slot.set(step(slot.get()));
    });
}

/// A live array `for` loop's registration, removed when the loop ends
/// (however it ends).
pub(crate) struct ForSourceRegistration {
    /// The node the loop reads, the key of a hand-over meant for it.
    node: Cell<usize>,
    /// `HANDOVERS` as this loop last saw it.
    seen: Cell<u64>,
}

impl ForSourceRegistration {
    /// Count a loop over `array`'s node for its extent; `None` when
    /// `array` is not an Array.
    // Cost: O(1).
    #[inline]
    pub(super) fn register(array: &Value) -> Option<Self> {
        let node = array_node_addr(array)?;
        LIVE_LOOPS.with(|n| n.set(n.get() + 1));
        count_reader(node, |n| n + 1);
        Some(Self {
            node: Cell::new(node),
            seen: Cell::new(handovers()),
        })
    }

    /// The address of the node the loop reads.
    // Cost: O(1).
    pub(super) fn node(&self) -> usize {
        self.node.get()
    }

    /// The node holding the elements the loop started with, once the node
    /// it reads was refilled wholesale since the last call.
    // Cost: O(1) unless a hand-over happened since the last call; then
    // O(p), p = hand-overs posted while live loops run.
    #[inline]
    pub(super) fn take_detached(&self) -> Option<Value> {
        let now = handovers();
        if now == self.seen.get() {
            return None;
        }
        let seen = self.seen.replace(now);
        let node = self.node.get();
        // The first refill after `seen` holds the elements the loop started
        // with; a later one holds the first refill's contents.
        let detached = POSTED.with(|p| {
            p.borrow()
                .iter()
                .find(|(n, seq, _)| *n == node && *seq > seen)
                .map(|(_, _, v)| v.clone())
        })?;
        // The loop reads the detached node from now on, so a later
        // assignment to the variable is no longer its business.
        let moved_to = array_node_addr(&detached)?;
        count_reader(moved_to, |n| n + 1);
        count_reader(self.node.replace(moved_to), |n| n.saturating_sub(1));
        Some(detached)
    }
}

impl Drop for ForSourceRegistration {
    fn drop(&mut self) {
        count_reader(self.node.get(), |n| n.saturating_sub(1));
        let left = LIVE_LOOPS.with(|n| {
            let left = n.get().saturating_sub(1);
            n.set(left);
            left
        });
        let now = handovers();
        if left == 0 && CLEARED_AT.with(|c| c.replace(now)) != now {
            POSTED.with(|p| p.borrow_mut().clear());
        }
    }
}

/// The elements of a `.map`/`.grep` source or an Array, read one at a time by
/// a builtin that runs user code in between. As a live `for` loop does, it
/// goes on with the elements it started with once that code assigns the array
/// wholesale (#23222), and sees a push or an element store.
pub(crate) struct LiveItems {
    items: RefCell<MapGrepItems>,
    registration: Option<ForSourceRegistration>,
}

impl LiveItems {
    // Cost: O(1).
    pub(crate) fn new(items: &MapGrepItems) -> Self {
        let registration = match items {
            MapGrepItems::Live(array) => ForSourceRegistration::register(array),
            _ => None,
        };
        Self {
            items: RefCell::new(items.clone()),
            registration,
        }
    }

    /// A reader of the Array or List behind `node`.
    // Cost: O(1).
    pub(crate) fn of_node(
        node: &crate::gc::Gc<crate::value::ArrayData>,
        kind: crate::value::ArrayKind,
    ) -> Self {
        Self::new(&MapGrepItems::Live(Value::array_with_kind(
            node.clone(),
            kind,
        )))
    }

    // Cost: as `ForSourceRegistration::take_detached`.
    fn follow(&self) {
        if let Some(detached) = self
            .registration
            .as_ref()
            .and_then(ForSourceRegistration::take_detached)
        {
            *self.items.borrow_mut() = MapGrepItems::Live(detached);
        }
    }

    /// The element at `index` as it is now, `None` past the end.
    // Cost: O(1).
    pub(crate) fn get(&self, index: usize) -> Option<Value> {
        self.follow();
        self.items.borrow().get(index)
    }

    /// How many elements there are now.
    // Cost: O(1).
    pub(crate) fn len(&self) -> usize {
        self.follow();
        self.items.borrow().len()
    }

    /// The Array the elements live in now, where a write to one belongs;
    /// `source` when the items are not read from an Array.
    // Cost: O(1).
    pub(crate) fn array_or(&self, source: &Value) -> Value {
        self.follow();
        match &*self.items.borrow() {
            MapGrepItems::Live(array) => array.clone(),
            _ => source.clone(),
        }
    }

    /// Replace the element at `index` where it lives now.
    // Cost: O(1).
    pub(crate) fn replace(&self, index: usize, value: Value) {
        if let ValueView::Array(node, _) = self.array_or(&Value::NIL).view()
            && index < node.len()
        {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the items is live here.
            unsafe { crate::value::gc_contents_mut(&node) }.replace_elem_raw(index, value);
        }
    }
}

/// The address of `array`'s backing node, the hand-over key.
// Cost: O(1).
fn array_node_addr(array: &Value) -> Option<usize> {
    match array.view() {
        ValueView::Array(items, _) => Some(crate::gc::Gc::as_ptr(&items) as usize),
        _ => None,
    }
}

/// Whether a live array loop on this thread may be reading `node`: a refill of
/// it must then hand its old contents over (see [`hand_over_old_contents`]).
/// `false` means none does.
// Cost: O(1).
#[inline]
pub(crate) fn live_loop_may_read(node: &crate::gc::Gc<crate::value::ArrayData>) -> bool {
    LIVE_LOOPS.with(Cell::get) != 0
        && READERS.with(|slots| slots[reader_slot(crate::gc::Gc::as_ptr(node) as usize)].get() != 0)
}

/// Post `detached`, a fresh Array of the contents a wholesale assignment took
/// out of `node`, for the live loops iterating `node`.
// Cost: O(1) amortized.
pub(crate) fn hand_over_old_contents(
    node: &crate::gc::Gc<crate::value::ArrayData>,
    detached: Value,
) {
    let addr = crate::gc::Gc::as_ptr(node) as usize;
    let seq = HANDOVERS.fetch_add(1, Ordering::Relaxed) + 1;
    POSTED.with(|p| p.borrow_mut().push((addr, seq, detached)));
}

/// Hand a copy of `node`'s elements to the live loops and the unread Seqs
/// reading it, for a caller about to empty the array as a whole (`undefine
/// @a`, `@a.splice`), which gives rakudo's array new storage.
// Cost: O(1) when no loop is running and no Seq reads `node`; else O(r + e),
// r = registered Seqs, e = elements.
pub(crate) fn hand_over_before_clear(node: &crate::gc::Gc<crate::value::ArrayData>) {
    crate::value::live_lists::hand_over_copy(node);
    if live_loop_may_read(node) && node.native_element_refusal().is_none() {
        let copy = Value::array_with_kind(
            crate::gc::Gc::new((**node).clone()),
            crate::value::ArrayKind::Array,
        );
        hand_over_old_contents(node, copy);
    }
}
