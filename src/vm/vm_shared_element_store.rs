//! ADR-18752: `@a[$i] = $v` into a celled array that several threads share,
//! as a shared-side store (D1 + D2) instead of an exclusive one.
//!
//! Every store used to hold the cell's and the node's ADR-0068 stripes
//! exclusively for the whole store, so writers of disjoint slots of one shared
//! array handed the locks to one another on every store (`bench-threads`'
//! write section, #8069). An in-range store of a refcount-free word into a
//! plain `Array` excludes nothing but structural writes and live-node readers.
//! It takes the same two stripes on the shared side and swaps the slot word
//! (`value::array_shared_store`). Any other shape declines, and the caller
//! takes the ordinary path, which keeps its exclusive locking.

use super::*;
use crate::value::container_lock::{ContainerStructGuard, multi_mutator_threads_live};

impl Interpreter {
    /// Try the shared-side store for `IndexAssignExprNamed` on a positional
    /// `@name` target. On success the value and index are popped and the
    /// expression's result is pushed, exactly as the ordinary store does;
    /// `false` leaves the stack untouched.
    ///
    /// Taken only once a second mutator thread exists (before that no stripe
    /// is taken at all, ADR-18752 §3's pre-latch row), and only when the
    /// variable is a celled `Array` (a `:=`-bound or captured `@a` that
    /// threads share), the index is a non-negative `Int` and the value is a
    /// refcount-free word other than `Nil`.
    // Cost: O(1).
    pub(super) fn try_shared_in_range_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> bool {
        let n = self.stack.len();
        if n < 2 {
            return false;
        }
        let ValueView::Int(index) = self.stack[n - 1].view() else {
            return false;
        };
        let Ok(index) = usize::try_from(index) else {
            return false;
        };
        if !self.shared_in_range_store_word(code, name_idx, target_slot, index, &self.stack[n - 2])
        {
            return false;
        }
        self.stack.pop();
        let value = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.push(Self::itemize_value(value));
        true
    }

    /// The store of [`Self::try_shared_in_range_store`] with the index and
    /// value given directly (the op's half of the store a loop kernel makes on a node its entry
    /// resolved, `vm_kernel_elem_store::kernel_named_store_int`):
    /// `true` = `value` was written at `index`; `false` = nothing changed.
    /// The one implementation of the store's conditions and the store.
    // Cost: O(1).
    pub(super) fn shared_in_range_store_word(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        index: usize,
        value: &Value,
    ) -> bool {
        if !multi_mutator_threads_live() {
            return false;
        }
        let Some(ValueView::ContainerRef(cell)) = self
            .shared_store_root(code, name_idx, target_slot)
            .map(Value::view)
        else {
            return false;
        };
        // The node the cell holds now. A reference is kept for the store, so
        // the node outlives it even if another path re-seats the cell
        // meanwhile; such a store lands in the detached node, which is one
        // ordering of that unsynchronized race (ADR-12814).
        let (node, kind) = match cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .view()
        {
            ValueView::Array(node, kind) => (node.clone(), kind),
            _ => return false,
        };
        let cell_addr = crate::gc::Gc::as_ptr(&cell) as usize;
        let node_addr = crate::gc::Gc::as_ptr(&node) as usize;
        let Some(_shared) = ContainerStructGuard::acquire_shared_pair(cell_addr, node_addr) else {
            return false;
        };
        crate::value::array_shared_store::store_word_in_range(&node, kind, index, value)
    }

    /// The binding a by-name store of the plain `@name` at constant
    /// `name_idx` writes through, when it is held in a cell: this frame's
    /// slot, else the env (a captured `@a` a `start` block closes over), as
    /// `named_root_struct_guard` finds it. `None` for any other name.
    // Cost: O(1) expected, plus the env probe.
    pub(super) fn shared_store_root(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Option<&Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // A plain `@name` only: an attribute or dynamic twigil resolves
        // elsewhere, and a `$`-sigil target itemizes differently.
        if !name.starts_with('@')
            || name
                .as_bytes()
                .get(1)
                .is_none_or(|c| matches!(c, b'!' | b'.' | b'*' | b'?' | b'^'))
        {
            return None;
        }
        // Asked through the constant's pre-interned symbol: by name, the slot
        // probe re-hashed the text into the interner and the env read
        // interned it again, on every store.
        let sym = code.const_sym(name_idx);
        let slot = match target_slot {
            Some(s) if (s as usize) < self.locals.len() => Some(s as usize),
            Some(_) => None,
            None => code.local_slots_of(sym).first().map(|&s| s as usize),
        };
        slot.filter(|&slot| code.is_plain_local(slot))
            .and_then(|slot| self.locals.get(slot))
            .filter(|v| !v.is_nil())
            .or_else(|| self.env().get_sym(sym))
            .filter(|v| v.is_container_ref())
    }
}
