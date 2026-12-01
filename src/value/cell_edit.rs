//! Writing a container through a `:=`-bound cell without handing out its slot
//! (#18667).
//!
//! An element store, `push`, key store or `:delete` on a variable that holds a
//! `ContainerCell` mutates the container the cell holds. It used to do that
//! through a raw pointer to the cell's slot, taken under the cell's mutex and
//! used after the mutex was released (`CellGuard::escape_slot`). A thread
//! reading the slot under the mutex could then read it while the writer
//! edited it. `Value::with_repr_mut` vacates and restores the word, so that
//! reader saw `Nil`. Worse, if the edit re-seated the slot, the reader could
//! clone a word whose payload the edit had just freed. ThreadSanitizer
//! reported it on `concurrent-nested-subscript-store.t`.
//!
//! [`PlaceMut`] replaces that pointer. Once a second mutator thread exists, a
//! celled root is edited as a [`CellEdit`]:
//!
//! - the edit starts from a clone of the slot's value, taken under the
//!   mutex. It holds its own reference, so the container stays alive
//!   whatever happens to the slot;
//! - a write into the container goes through the shared node, as before
//!   (`gc_data_mut` / `gc_contents_mut`, under ADR-0068's stripes): the
//!   clone shares the node, so every holder sees it;
//! - when the edit is dropped and its word differs from the slot's (an
//!   autovivified or re-seated container), the new word is stored under the
//!   mutex, and the displaced one is dropped after the mutex is released.
//!
//! The slot is therefore only ever written under its mutex. A reader that
//! clones it under the mutex gets the old word or the new one. Each comes
//! with a reference the reader then holds, so nothing it can see is freed. No
//! pointer into the slot outlives the mutex, so the cell is never escaped, and
//! ADR-8069's lock-free published read keeps working for it.
//!
//! Before the second mutator thread exists, nothing can read the slot
//! concurrently, so the edit goes straight to the slot ([`PlaceMut::Direct`]),
//! as it always did. That path takes no refcount, so a uniquely held node is
//! still mutated by `Gc::make_mut` without a copy.

use std::marker::PhantomData;
use std::sync::PoisonError;

use crate::gc::Gc;

use super::{ContainerCell, Value};

/// An edit of the value a cell holds, published back under the cell's mutex
/// when it is dropped. See the module docs.
pub(crate) struct CellEdit {
    cell: Gc<ContainerCell>,
    /// The slot's word when the edit started.
    before: u64,
    /// The value being edited: a clone of the slot's, holding its own
    /// reference.
    value: Value,
}

impl CellEdit {
    /// Start editing what `cell` holds.
    // Cost: O(1): one mutex acquisition and one refcount increment.
    pub(crate) fn begin(cell: Gc<ContainerCell>) -> Self {
        let value = cell.lock().unwrap_or_else(PoisonError::into_inner).clone();
        let before = value.nanbox_bits();
        Self {
            cell,
            before,
            value,
        }
    }
}

impl Drop for CellEdit {
    // Cost: O(1), plus one mutex acquisition when the edit changed the word.
    fn drop(&mut self) {
        let value = std::mem::replace(&mut self.value, Value::NIL);
        if value.nanbox_bits() == self.before {
            // Edited through the shared node, or not at all: the slot already
            // holds this word. Release the edit's own reference.
            return;
        }
        let displaced = {
            let mut slot = self.cell.lock().unwrap_or_else(PoisonError::into_inner);
            std::mem::replace(&mut *slot, value)
        };
        // Dropped after the mutex is released: a reader that cloned it took
        // its own reference under the mutex, before this store.
        drop(displaced);
    }
}

/// The value a store mutates: a variable's own slot, or the value a cell it
/// holds is being edited to. Derefs to that value.
pub(crate) enum PlaceMut<'a> {
    /// A slot nothing else can read concurrently.
    Direct(&'a mut Value),
    /// A cell's value, published when this is dropped.
    Held(CellEdit, PhantomData<&'a mut Value>),
}

impl<'a> PlaceMut<'a> {
    /// The place for the value a variable's slot holds, or the cell it ends
    /// at. `cell` is the last cell the variable's `:=` chain leads to; `root`
    /// is the variable's own slot, used when there is no cell.
    ///
    /// # Safety
    ///
    /// `root` must be valid for `'a`, and no other reference into it may be
    /// used while the returned place is. When `cell` is given, `root` must
    /// keep it alive for `'a` (it holds the chain that leads to it).
    // Cost: O(1), plus [`CellEdit::begin`] once a second mutator exists.
    pub(crate) unsafe fn new(root: *mut Value, cell: Option<Gc<ContainerCell>>) -> Self {
        let Some(cell) = cell else {
            // SAFETY: per this function's contract.
            return PlaceMut::Direct(unsafe { &mut *root });
        };
        if super::container_lock::multi_mutator_threads_live() {
            return PlaceMut::Held(CellEdit::begin(cell), PhantomData);
        }
        // One mutator thread: no other thread can read the slot, so the edit
        // writes it in place, as a single-threaded program always has.
        let slot = cell
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .escape_slot();
        // SAFETY: the slot lives inside the cell, which `root` keeps alive for
        // `'a` (this function's contract), and only this thread runs Raku code
        // that could reach it: no second mutator thread exists, and a store
        // never starts one.
        PlaceMut::Direct(unsafe { &mut *slot })
    }

    /// The slot a direct place writes, or the cell edit a held one is, for a
    /// caller that keeps the edit for longer than this borrow.
    // Cost: O(1).
    pub(crate) fn into_edit(self) -> Result<CellEdit, &'a mut Value> {
        match self {
            PlaceMut::Direct(value) => Err(value),
            PlaceMut::Held(edit, _) => Ok(edit),
        }
    }
}

impl std::ops::Deref for CellEdit {
    type Target = Value;
    #[inline]
    fn deref(&self) -> &Value {
        &self.value
    }
}

impl std::ops::DerefMut for CellEdit {
    #[inline]
    fn deref_mut(&mut self) -> &mut Value {
        &mut self.value
    }
}

impl std::ops::Deref for PlaceMut<'_> {
    type Target = Value;
    #[inline]
    fn deref(&self) -> &Value {
        match self {
            PlaceMut::Direct(value) => value,
            PlaceMut::Held(edit, _) => &edit.value,
        }
    }
}

impl std::ops::DerefMut for PlaceMut<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut Value {
        match self {
            PlaceMut::Direct(value) => value,
            PlaceMut::Held(edit, _) => &mut edit.value,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::{ArrayData, ArrayKind, ValueView};

    fn array_cell() -> (Gc<ContainerCell>, Gc<ArrayData>) {
        let node = Gc::new(ArrayData::default());
        let value = Value::from_repr(crate::value::ValueRepr::Array(
            node.clone(),
            ArrayKind::Array,
        ));
        (Gc::new(ContainerCell::new(value)), node)
    }

    fn slot_bits(cell: &Gc<ContainerCell>) -> u64 {
        cell.lock().unwrap().nanbox_bits()
    }

    #[test]
    fn an_edit_through_the_node_never_writes_the_slot() {
        let (cell, node) = array_cell();
        let before = slot_bits(&cell);
        {
            let edit = CellEdit::begin(cell.clone());
            // The edit holds its own reference: the slot's, the edit's, ours.
            assert_eq!(node.strong_count(), 3);
            assert_eq!(edit.nanbox_bits(), before);
        }
        assert_eq!(slot_bits(&cell), before);
        assert_eq!(node.strong_count(), 2, "the edit released only its own");
    }

    #[test]
    fn a_reader_mid_edit_sees_the_old_value_alive_and_then_the_new_one() {
        let (cell, old) = array_cell();
        let new = Gc::new(ArrayData::default());
        let mut edit = CellEdit::begin(cell.clone());
        *edit = Value::from_repr(crate::value::ValueRepr::Array(
            new.clone(),
            ArrayKind::Array,
        ));
        // A reader cloning the slot during the edit gets the old container,
        // with a reference of its own.
        let seen = cell.lock().unwrap().clone();
        drop(edit);
        assert!(matches!(seen.view(), ValueView::Array(n, _) if Gc::ptr_eq(&n, &old)));
        assert_eq!(
            old.strong_count(),
            2,
            "ours and the reader's: the slot let go"
        );
        drop(seen);
        assert_eq!(old.strong_count(), 1);
        let now = cell.lock().unwrap().clone();
        assert!(matches!(now.view(), ValueView::Array(n, _) if Gc::ptr_eq(&n, &new)));
    }
}
