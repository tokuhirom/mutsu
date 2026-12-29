//! Array element stores for loop kernels, through the stored arrays' nodes
//! resolved once per kernel run (#19848).
//!
//! A store used to find its array from the interpreter on every write: the
//! slot's word, its view, the `:=` binding cell's lock, the node's view and
//! the cell guard's drop -- about half of a store's cost, all re-deriving an
//! answer that cannot change during the run. The entry now resolves each
//! stored array's node once ([`StoreTable::resolve`]), as it resolves the
//! views of the arrays the region only reads (`kernel_elem_view`), and the
//! store helpers write through it.
//!
//! With one thread the node stays the one the slot holds for the whole run:
//! re-seating the slot or its cell, or changing the node's metadata
//! (`array_node_served`), takes code, and a kernel runs none; a poll only
//! reaches the cycle collector, which neither moves nor mutates a reachable
//! node. The run's handles are owned by the entry's frame, so the node
//! outlives the run whatever happens to the slot.
//!
//! # Other threads (ADR-23783 D3, D4)
//!
//! Once a second mutator thread has existed, every access takes the
//! container's guard (`LaneGuard`), and under it checks again what another
//! thread may have changed: that the binding cell still holds the node, and
//! that the node is still one the lane serves. An access that finds otherwise
//! declines, and the generic path answers. The arrays a region only reads go
//! through the same table then, instead of a view.
//!
//! A region that touches one array and calls nothing else out may keep the
//! guard for a **stretch**: from one access to the next poll, which such a run
//! takes every [`STRETCH_ITERATIONS`] iterations. The poll and the end of the
//! run release it ([`StoreTable::release`]).

use super::vm_element_cell::array_node_served;
use super::vm_element_type::ElementType;
use super::vm_kernel_elem::{ELEM_VIEWS, KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_kernel_elem_node::{ArrayLane, array_lane};
use super::vm_loop_kernel_undo::UndoLog;
use super::*;
use crate::gc::Gc;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::multi_mutator_threads_live;
use crate::value::{ArrayData, ContainerCell};

/// The iterations a run may hold a stretch's guard for (ADR-23783 D4): a
/// `push` from another thread waits for all of them.
pub(super) const STRETCH_ITERATIONS: u32 = 256;

/// Marks a [`named_key`].
const NAMED: u32 = 1 << 31;

/// The key of a by-name (captured) stored array in the table: its name
/// constant, set apart from the local slots.
// Cost: O(1).
pub(super) fn named_key(name_idx: u32) -> u32 {
    name_idx | NAMED
}

/// An array one kernel run writes, or reads while other threads exist: its
/// key (a local slot, or a [`named_key`]), its node, and the binding cell it
/// was reached through with the word the cell held.
pub(super) struct Held {
    key: u32,
    pub(super) items: Gc<ArrayData>,
    kind: ArrayKind,
    /// What a store may put into it; `None` = the run only reads it.
    element: Option<ElementType>,
    bound: Option<(Gc<ContainerCell>, Value)>,
}

impl Held {
    fn of(key: u32, lane: ArrayLane) -> Held {
        Held {
            key,
            items: lane.items.clone(),
            kind: lane.kind,
            element: ElementType::of(&lane.items),
            bound: lane.bound.clone(),
        }
    }

    /// Whether storing `value` is a plain slot write for the element type.
    // Cost: O(1).
    #[inline(always)]
    pub(super) fn takes(&self, value: &Value) -> bool {
        self.element.is_some_and(|element| element.takes(value))
    }

    /// Exclude every other thread from the array, still the one the entry
    /// resolved; for a by-name store, every other access but in-range stores. `None` when its cell was re-seated or its node is no longer
    /// one the lane serves.
    // Cost: O(1), one relaxed load until a second mutator thread exists.
    #[inline(always)]
    fn guard(&self) -> Option<LaneGuard> {
        if !multi_mutator_threads_live() {
            return Some(LaneGuard::FREE);
        }
        self.guard_locked()
    }

    // Cost: O(1), one or two stripes.
    #[inline(never)]
    fn guard_locked(&self) -> Option<LaneGuard> {
        let guard = match &self.bound {
            // A by-name store only swaps words in range (ADR-18752), so it
            // excludes structural writes and live readers, not its own kind.
            Some((cell, word)) if self.key & NAMED != 0 => {
                LaneGuard::cell_holding_shared(cell, word)?
            }
            Some((cell, word)) => LaneGuard::cell_holding(cell, word)?,
            None => LaneGuard::node(Gc::as_ptr(&self.items) as usize)?,
        };
        (array_node_served(&self.items) && ElementType::of(&self.items) == self.element)
            .then_some(guard)
    }
}

/// The arrays one kernel run stores into, and those it reads while other
/// threads exist, resolved at entry and owned by the entry's frame.
#[derive(Default)]
pub(super) struct StoreTable {
    holds: [Option<Held>; ELEM_VIEWS],
    /// Whether the run may keep a guard between accesses (D4): the table
    /// holds one array, and nothing else in the region calls out.
    stretches: bool,
    /// The guard of the current stretch.
    stretch: Option<LaneGuard>,
}

impl StoreTable {
    /// The table of the local array slots `slots` and the captured arrays
    /// `named` (`(name constant, the binding's word)`), or `None` when one is
    /// not a node the lane serves or there are too many.
    // Cost: O(s), s <= ELEM_VIEWS = arrays.
    pub(super) fn resolve<'a>(
        interp: &Interpreter,
        slots: impl Iterator<Item = u32>,
        named: impl Iterator<Item = (u32, &'a Value)>,
    ) -> Option<StoreTable> {
        let mut table = StoreTable::default();
        let mut free = table.holds.iter_mut();
        for slot in slots {
            *free.next()? = Some(Held::of(slot, array_lane(interp, slot)?));
        }
        for (name_idx, word) in named {
            let held = Held::of(named_key(name_idx), ArrayLane::of_word(word)?);
            // The shared in-range store asks no element type.
            if held.element != Some(ElementType::Any) {
                return None;
            }
            *free.next()? = Some(held);
        }
        Some(table)
    }

    /// Let the run hold its one array's guard across accesses, when the table
    /// has one array and another thread may exist: the run then polls every
    /// [`STRETCH_ITERATIONS`]. Returns whether it does.
    // Cost: O(1).
    pub(super) fn allow_stretches(&mut self) -> bool {
        self.stretches =
            multi_mutator_threads_live() && self.holds[0].is_some() && self.holds[1].is_none();
        self.stretches
    }

    /// End the current stretch: before a poll, and at the end of the run.
    // Cost: O(1).
    #[inline]
    pub(super) fn release(&mut self) {
        self.stretch = None;
    }

    /// Run `f` on the array under `key`, with every other thread excluded
    /// from it. The value `f` hands back is dropped with no guard held.
    /// `None` when the array is not in the table or its guard declines.
    // Cost: O(v) plus `f`, v <= ELEM_VIEWS = entries scanned.
    #[inline(always)]
    pub(super) fn with<R>(&mut self, key: u32, f: impl FnOnce(&Held) -> R) -> Option<R> {
        let held = self.holds.iter().flatten().find(|h| h.key == key)?;
        if self.stretch.is_some() {
            return Some(f(held));
        }
        let guard = held.guard()?;
        if self.stretches {
            self.stretch = Some(guard);
            return Some(f(held));
        }
        let r = f(held);
        drop(guard);
        Some(r)
    }

    /// Take back `count` elements a bailed iteration pushed onto the array
    /// under `key`, the first at index `at`. A guard that declines leaves them:
    /// the array the binding held is out of the loop's reach then.
    // Cost: O(count), plus the elements after them (another thread's pushes).
    pub(super) fn unpush(&mut self, key: u32, at: usize, count: usize) {
        self.with(key, |held| {
            // SAFETY: as in `push_element`.
            let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(&held.items) };
            if data.len() == at + count {
                data.truncate(at);
            } else {
                for _ in 0..count.min(data.len().saturating_sub(at)) {
                    data.remove(at);
                }
            }
        });
    }

    /// Drop a value a store displaced, never under a guard.
    // Cost: O(1), plus the value's own drop.
    #[inline(always)]
    fn discard(&mut self, displaced: Value) {
        if self.stretch.is_some() && !displaced.is_payload_free_word() {
            self.release();
        }
        drop(displaced);
    }
}

/// Write `value` at `index` of the slot's array when the slot takes a plain
/// store there (in range, or exactly one past the end), as the lean
/// `IndexAssignLocal` store does. Nothing is written on a decline.
///
/// # Safety
/// `table` points to the run's [`StoreTable`], which the entry's frame owns;
/// no other reference to it is live.
// Cost: O(v) amortized, v <= ELEM_VIEWS = entries scanned.
#[inline(always)]
unsafe fn store_element(table: *mut StoreTable, slot: u32, index: i64, value: Value) -> u32 {
    let Ok(i) = usize::try_from(index) else {
        return KERNEL_ELEM_DECLINE;
    };
    // SAFETY: per this function's contract.
    let table = unsafe { &mut *table };
    let displaced = table.with(slot, |held| {
        let items = &held.items;
        if !held.takes(&value) {
            return None;
        }
        if !crate::vm::vm_var_assign_element_fast_shared::element_slot_takes_plain_store(items, i) {
            return None;
        }
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the one the lean `IndexAssignLocal` store
        // makes. No borrow into this node's contents is live across the write:
        // the check above has ended its borrows, and a read view never covers
        // an array the region stores into (the entry compares node
        // identities). The table's guard excludes every other thread.
        let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(items) };
        Some(data.replace_element(i, value))
    });
    match displaced.flatten() {
        Some(displaced) => {
            table.discard(displaced);
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// Append `value` to the slot's array when the lean push
/// (`vm_data_push_lean`) would: an ordinary `Array` (not an itemized one),
/// not a row view or a bound slice. Nothing is written on a decline.
///
/// # Safety
/// As [`store_element`]; `undo` points to the run's log, another field of the
/// same context.
// Cost: O(1) amortized.
#[inline(always)]
unsafe fn push_element(table: *mut StoreTable, undo: *mut UndoLog, slot: u32, value: Value) -> u32 {
    // SAFETY: per this function's contract.
    let (table, undo) = unsafe { (&mut *table, &mut *undo) };
    if !undo.has_room() {
        return KERNEL_ELEM_DECLINE;
    }
    let pushed = table.with(slot, |held| {
        let items = &held.items;
        if held.kind != ArrayKind::Array
            || items.row_view
            || items.bound_slice
            || !held.takes(&value)
        {
            return None;
        }
        // SAFETY: as in `store_element`; the append the lean push makes.
        let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(items) };
        let at = data.len();
        data.push(value);
        Some(at)
    });
    let Some(at) = pushed.flatten() else {
        return KERNEL_ELEM_DECLINE;
    };
    undo.pushed(slot, at);
    KERNEL_ELEM_OK
}

/// `@a.push($v)` for an `Int` value. The index argument is unused: the
/// helper shares the store signature.
///
/// # Safety
/// As [`push_element`].
// Cost: O(1) amortized.
pub(super) unsafe extern "C" fn kernel_elem_push_int(
    table: *mut StoreTable,
    undo: *mut UndoLog,
    slot: u32,
    _index: i64,
    value: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { push_element(table, undo, slot, Value::int(value)) }
}

/// `@a.push($v)` for a `Num` value.
///
/// # Safety
/// As [`push_element`].
// Cost: O(1) amortized.
pub(super) unsafe extern "C" fn kernel_elem_push_num(
    table: *mut StoreTable,
    undo: *mut UndoLog,
    slot: u32,
    _index: i64,
    value: f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { push_element(table, undo, slot, Value::num(value)) }
}

/// `@name[$index] = $value` (`IndexAssignExprNamed`) for a plain `Int`, `key`
/// the array's [`named_key`]: the shared in-range store the op itself tries
/// first (`try_shared_in_range_store`, ADR-18752), on the node the entry
/// resolved. That store either writes or leaves everything as it was.
///
/// # Safety
/// As [`store_element`].
// Cost: O(1).
pub(super) unsafe extern "C" fn kernel_named_store_int(
    table: *mut StoreTable,
    _unused: *const u8,
    key: u32,
    index: i64,
    value: i64,
) -> u32 {
    let Ok(index) = usize::try_from(index) else {
        return KERNEL_ELEM_DECLINE;
    };
    // SAFETY: see the function's safety contract.
    let table = unsafe { &mut *table };
    let stored = table.with(key, |held| {
        crate::value::array_shared_store::store_word_in_range(
            &held.items,
            held.kind,
            index,
            &Value::int(value),
        )
    });
    if stored == Some(true) {
        KERNEL_ELEM_OK
    } else {
        KERNEL_ELEM_DECLINE
    }
}

/// `@a.elems` for an array the run reads while other threads exist: its
/// length now.
///
/// # Safety
/// As [`store_element`]; `out` points to a writable `i64`.
// Cost: O(1).
pub(super) unsafe extern "C" fn kernel_elem_len_live(
    table: *mut StoreTable,
    _unused: *const u8,
    slot: u32,
    _index: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let len = unsafe { &mut *table }.with(slot, |held| held.items.len());
    match len.and_then(|n| i64::try_from(n).ok()) {
        Some(n) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `@a[$i] = $v` for an `Int` value. The second argument is unused (the
/// helper shares the store signature).
///
/// # Safety
/// As [`store_element`].
// Cost: O(v) amortized, v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_store_int(
    table: *mut StoreTable,
    _unused: *const u8,
    slot: u32,
    index: i64,
    value: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { store_element(table, slot, index, Value::int(value)) }
}

/// `@a[$i] = $v` for a `Num` value.
///
/// # Safety
/// As [`store_element`].
// Cost: O(v) amortized, v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_store_num(
    table: *mut StoreTable,
    _unused: *const u8,
    slot: u32,
    index: i64,
    value: f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    unsafe { store_element(table, slot, index, Value::num(value)) }
}

/// What `read` answers for the element at `index` of the slot's array as it
/// is now, when it is in range: a read of an array the region also stores
/// (`ElemSlot::live`), or of any array while other threads exist. Neither has
/// a view, because a store may grow the array.
///
/// # Safety
/// As [`store_element`].
// Cost: O(v), v <= ELEM_VIEWS = entries scanned.
#[inline(always)]
unsafe fn live_element<R>(
    table: *mut StoreTable,
    slot: u32,
    index: i64,
    read: impl FnOnce(&Value) -> Option<R>,
) -> Option<R> {
    let i = usize::try_from(index).ok()?;
    // SAFETY: per this function's contract.
    unsafe { &mut *table }
        .with(slot, |held| held.items.as_slice().get(i).and_then(read))
        .flatten()
}

/// `@a[$i]` for a plain `Int` element of an array the region also stores.
///
/// # Safety
/// As [`live_element`]; `out` points to a writable `i64`.
// Cost: O(v), v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_read_int_live(
    table: *mut StoreTable,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { live_element(table, slot, index, Value::as_int) } {
        Some(n) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `@a[$i]` for a plain `Num` element of an array the region also stores.
///
/// # Safety
/// As [`live_element`]; `out` points to a writable `f64`.
// Cost: O(v), v <= ELEM_VIEWS.
pub(super) unsafe extern "C" fn kernel_elem_read_num_live(
    table: *mut StoreTable,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { live_element(table, slot, index, Value::as_num) } {
        Some(f) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = f };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}
