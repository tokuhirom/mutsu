//! An unread `@a.map(...)`, `@a.kv`, `@a.map(...).List` and the like keeps the
//! elements `@a` held when `@a` is assigned wholesale before it is read
//! (#23156, #23201).
//!
//! Rakudo's Array iterator holds the array's reified storage: `@a.push(4)` is
//! seen by a Seq that still has to pull, but `@a = 7, 8` gives the array new
//! storage and the Seq goes on reading the old one. mutsu's assignment
//! refills the same node in place, so the refill hands the old contents, as a
//! fresh Array, to each unread Seq or List over that node, which reads that Array
//! from then on.
//!
//! The registry is per thread, as the one for live `for` loops is
//! (`vm_for_source_detach`): a concurrent wholesale assignment to an array
//! another thread is reading is a data race in rakudo too. It holds the
//! Seqs weakly, and dead entries are swept when the registry doubles.

use super::{MapGrepMode, SeqCore, SeqSource, SeqState};
use crate::gc::Gc;
use crate::value::{ArrayData, ListGen, MapGrepItems, PureCursor, Value, ValueView};
use std::cell::{Cell, RefCell};
use std::sync::{Arc, MutexGuard, PoisonError, Weak};

/// The registry is swept when it reaches this many entries, or twice what
/// the last sweep left.
const SWEEP_MIN: usize = 64;

thread_local! {
    /// Unread Seqs and Lists over a live Array: (the Array's node address,
    /// the state every handle of one shares).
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

/// The Array a mode writes back into or aliases.
// Cost: O(1).
fn mode_array(mode: &mut MapGrepMode) -> Option<&mut Value> {
    match mode {
        MapGrepMode::MapRw(array)
        | MapGrepMode::GrepArray(array)
        | MapGrepMode::GrepArrayValues(array) => Some(array),
        _ => None,
    }
}

/// Call `f` with each Array `source` still has to read, through its chained
/// stages.
// Cost: O(1) per stage.
fn each_live_array(source: &mut SeqSource, f: &mut dyn FnMut(&mut Value)) {
    match source {
        SeqSource::MapGrep { items, mode, .. } => {
            each_live_item_array(items, f);
            if let Some(array) = mode_array(mode) {
                f(array);
            }
        }
        SeqSource::Pure(PureCursor::List(list)) => match list {
            ListGen::Positional { array, .. }
            | ListGen::Batch { array, .. }
            | ListGen::Flat { array, .. }
            | ListGen::Tree { array, .. } => f(array),
            ListGen::Rotor { items, .. } => each_live_item_array(items, f),
            ListGen::Combinations { .. } | ListGen::Mappy { .. } | ListGen::Permutations { .. } => {
            }
        },
        SeqSource::HyperMapGrep(stage) => f(&mut stage.source),
        _ => {}
    }
}

/// [`each_live_array`] for the items a stage reads.
// Cost: O(1) per stage.
fn each_live_item_array(items: &mut MapGrepItems, f: &mut dyn FnMut(&mut Value)) {
    match items {
        MapGrepItems::Live(array) => f(array),
        MapGrepItems::Chain(chain) => chain.with_source(|upstream| each_live_array(upstream, f)),
        MapGrepItems::Snapshot(_) => {}
    }
}

/// The live Array `source` reads first.
// Cost: O(1) per stage.
pub fn live_array(source: &mut SeqSource) -> Option<Value> {
    let mut first = None;
    each_live_array(source, &mut |array| {
        if first.is_none() && node_addr(array).is_some() {
            first = Some(array.clone());
        }
    });
    first
}

/// [`live_array`] for the items of a stage.
// Cost: O(1) per stage.
pub fn live_item_array(items: &mut MapGrepItems) -> Option<Value> {
    let mut first = None;
    each_live_item_array(items, &mut |array| {
        if first.is_none() && node_addr(array).is_some() {
            first = Some(array.clone());
        }
    });
    first
}

/// Make `source` read `detached` where it still has to read the Array node at
/// `addr`.
// Cost: O(1) per stage.
pub fn redirect(source: &mut SeqSource, addr: usize, detached: &Value) {
    each_live_array(source, &mut |array| {
        if node_addr(array) == Some(addr) {
            *array = detached.clone();
        }
    });
}

/// [`redirect`] for the `items` and `mode` of a `.map`/`.grep` source a pull
/// has taken apart.
// Cost: O(1) per stage.
pub fn redirect_map_grep(
    items: &mut MapGrepItems,
    mode: &mut MapGrepMode,
    addr: usize,
    detached: &Value,
) {
    let mut follow = |array: &mut Value| {
        if node_addr(array) == Some(addr) {
            *array = detached.clone();
        }
    };
    each_live_item_array(items, &mut follow);
    if let Some(array) = mode_array(mode) {
        follow(array);
    }
}

/// Register the Seq or List whose state is `core` when it still has to pull
/// from a live Array.
// Cost: O(1) amortized.
pub(super) fn register(core: &Arc<SeqCore>) {
    let mut node = None;
    each_live_array(&mut state(core).source, &mut |array| {
        node = node.or_else(|| node_addr(array));
    });
    let Some(addr) = node else {
        return;
    };
    LISTS.with(|lists| {
        let mut lists = lists.borrow_mut();
        if lists.len() >= SWEEP_AT.with(Cell::get) {
            lists.retain(|(_, list)| list.strong_count() > 0);
            SWEEP_AT.with(|at| at.set((lists.len() * 2).max(SWEEP_MIN)));
        }
        lists.push((addr, Arc::downgrade(core)));
        COUNT.with(|n| n.set(lists.len()));
    });
}

/// Whether an unread Seq or List may read `node`: a wholesale assignment must
/// then hand its old contents over ([`hand_over`]). An assignment to a native
/// array refills its storage in rakudo too, so its readers see the new
/// contents.
// Cost: O(r), r = registered Seqs and Lists; O(1) when there are none.
#[inline]
pub fn has_readers(node: &Gc<ArrayData>) -> bool {
    COUNT.with(Cell::get) != 0
        && is_registered(Gc::as_ptr(node) as usize)
        && node.native_element_refusal().is_none()
}

/// Whether a registered entry names the node at `addr`.
// Cost: O(r), r = registered Seqs and Lists.
fn is_registered(addr: usize) -> bool {
    LISTS.with(|lists| lists.borrow().iter().any(|(at, _)| *at == addr))
}

/// Give `detached`, an Array of the contents a wholesale assignment took out
/// of `node`, to the unread Seqs and Lists over
/// `node`.
// Cost: O(r), r = registered Seqs and Lists.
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
// Cost: O(1) when no Seq reads `node`; else O(r + e), r = registered Seqs and Lists,
// e = elements.
pub fn hand_over_copy(node: &Gc<ArrayData>) {
    if has_readers(node) {
        let copy =
            Value::array_with_kind(Gc::new((**node).clone()), crate::value::ArrayKind::Array);
        hand_over(node, &copy);
    }
}
