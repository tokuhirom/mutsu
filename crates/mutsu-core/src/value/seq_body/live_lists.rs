//! An unread `@a.map(...).List` keeps the elements `@a` held when `@a` is
//! assigned wholesale before the List is read (#23156).
//!
//! Rakudo's Array iterator holds the array's reified storage: `@a.push(4)` is
//! seen by a List that still has to pull, but `@a = 7, 8` gives the array new
//! storage and the List goes on reading the old one. mutsu's assignment
//! refills the same node in place, so the refill hands the old contents, as a
//! fresh Array, to each unread List over that node, which reads that Array
//! from then on.
//!
//! The registry is per thread, as the one for live `for` loops is
//! (`vm_for_source_detach`): a concurrent wholesale assignment to an array
//! another thread is reading is a data race in rakudo too. It holds the
//! Lists weakly, and dead entries are swept when the registry doubles.

use super::{MapGrepMode, SeqBody, SeqCore, SeqSource, SeqState};
use crate::gc::Gc;
use crate::value::{ArrayData, MapGrepItems, Value, ValueView};
use std::cell::{Cell, RefCell};
use std::sync::{Arc, MutexGuard, PoisonError, Weak};

/// The registry is swept when it reaches this many entries, or twice what
/// the last sweep left.
const SWEEP_MIN: usize = 64;

thread_local! {
    /// Unread Lists over a live Array: (the Array's node address, the state
    /// every handle of the List shares).
    static LISTS: RefCell<Vec<(usize, Weak<SeqCore>)>> = const { RefCell::new(Vec::new()) };
    /// `LISTS.len()`.
    static COUNT: Cell<usize> = const { Cell::new(0) };
    /// The length at which the next sweep runs.
    static SWEEP_AT: Cell<usize> = const { Cell::new(SWEEP_MIN) };
}

/// The state of `core` as it is. While a pull runs its source is `Taken`,
/// and the pull goes on with what it holds: a callback that assigns the very
/// array it maps must not wait for itself here.
// Cost: O(1).
fn state(core: &SeqCore) -> MutexGuard<'_, SeqState> {
    core.state.lock().unwrap_or_else(PoisonError::into_inner)
}

/// The address of `array`'s node.
// Cost: O(1).
fn node_addr(array: &Value) -> Option<usize> {
    match array.view() {
        ValueView::Array(items, _) => Some(Gc::as_ptr(&items) as usize),
        _ => None,
    }
}

/// Put `detached` in the place of each `array` that `source` still has to
/// read at node `addr`.
// Cost: O(1) per stage of a chained source.
fn redirect(source: &mut SeqSource, addr: usize, detached: &Value) {
    let SeqSource::MapGrep { items, mode, .. } = source else {
        return;
    };
    match items {
        MapGrepItems::Live(array) if node_addr(array) == Some(addr) => *array = detached.clone(),
        MapGrepItems::Chain(chain) => {
            chain.with_source(|upstream| redirect(upstream, addr, detached));
        }
        _ => {}
    }
    if let MapGrepMode::MapRw(array)
    | MapGrepMode::GrepArray(array)
    | MapGrepMode::GrepArrayValues(array) = mode
        && node_addr(array) == Some(addr)
    {
        *array = detached.clone();
    }
}

/// The node of the live Array `source` reads, through its chained stages.
// Cost: O(1) per stage.
fn live_node(source: &mut SeqSource) -> Option<usize> {
    let SeqSource::MapGrep { items, .. } = source else {
        return None;
    };
    match items {
        MapGrepItems::Live(array) => node_addr(array),
        MapGrepItems::Chain(chain) => chain.with_source(live_node),
        MapGrepItems::Snapshot(_) => None,
    }
}

/// Register the List `list` when it still has to pull from a live Array.
// Cost: O(1) amortized.
pub fn register(list: &SeqBody) {
    let Some(addr) = live_node(&mut state(&list.core).source) else {
        return;
    };
    LISTS.with(|lists| {
        let mut lists = lists.borrow_mut();
        if lists.len() >= SWEEP_AT.with(Cell::get) {
            lists.retain(|(_, list)| list.strong_count() > 0);
            SWEEP_AT.with(|at| at.set((lists.len() * 2).max(SWEEP_MIN)));
        }
        lists.push((addr, Arc::downgrade(&list.core)));
        COUNT.with(|n| n.set(lists.len()));
    });
}

/// Whether a List is registered: a wholesale assignment must then hand its
/// old contents over ([`hand_over`]).
// Cost: O(1).
#[inline]
pub fn any_registered() -> bool {
    COUNT.with(Cell::get) != 0
}

/// Give `detached`, an Array of the contents a wholesale assignment took out
/// of `node`, to the unread Lists over `node`.
// Cost: O(r), r = registered Lists.
pub fn hand_over(node: &Gc<ArrayData>, detached: &Value) {
    let addr = Gc::as_ptr(node) as usize;
    let mut readers = Vec::new();
    LISTS.with(|lists| {
        let mut lists = lists.borrow_mut();
        lists.retain(|(at, list)| {
            if *at != addr {
                return true;
            }
            readers.extend(list.upgrade());
            false
        });
        COUNT.with(|n| n.set(lists.len()));
    });
    for list in readers {
        redirect(&mut state(&list).source, addr, detached);
    }
}

/// [`hand_over`] for a caller about to replace `node`'s elements itself: hands
/// over a copy of them.
// Cost: O(1) when no List reads `node`; else O(r + e), r = registered Lists,
// e = elements.
pub fn hand_over_copy(node: &Gc<ArrayData>) {
    if !any_registered() {
        return;
    }
    let addr = Gc::as_ptr(node) as usize;
    if LISTS.with(|lists| lists.borrow().iter().any(|(at, _)| *at == addr)) {
        let copy =
            Value::array_with_kind(Gc::new((**node).clone()), crate::value::ArrayKind::Array);
        hand_over(node, &copy);
    }
}
