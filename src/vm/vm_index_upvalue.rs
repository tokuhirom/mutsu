//! `OpCode::IndexUpvalue`: a captured array's element read, `@a[$i]` in a
//! closure, without cloning the array or taking a lock when another thread
//! shares it (ADR-18637).
//!
//! The unfused pair -- `GetUpvalue` then `Index` -- clones the captured
//! array's node out of its cell (a refcount increment and decrement on the
//! node's header) and reads it under ADR-0068's stripe. With several threads
//! reading one shared array, every one of those writes bounces the same cache
//! lines between cores, so reads got slower the more threads read
//! (ADR-8069 §1). The fused op first asks the cell for its published snapshot
//! (`ContainerCell::snapshot_element`), which touches no shared line; when
//! there is none, or the node has changed since, it runs exactly the unfused
//! pair and counts the slow read, so a read-mostly array earns a snapshot.
//!
//! `OpCode::KeyUpvalue` is the hash twin, `%h{$k}` in a closure (ADR-18637's
//! S4 extended to hashes, #19975): a present `Str`/`Int` key is read from the
//! cell's hash snapshot (`ContainerCell::snapshot_key`).
//!
//! `OpCode::KeyUpvalueAt` is `KeyUpvalue` with a one-op key (`%h{$k}`,
//! `%h<k>`) folded in, read where it lives (#21212): pushing a `Str` key
//! clones it, and the clone of a constant's string -- or of a local that holds
//! one -- bumps a reference count every thread running the code shares, which
//! serialized the threads reading one hash on that count's cache line.

use super::*;

impl Interpreter {
    /// Execute `IndexUpvalue { index, name_idx }` with the subscript on top of
    /// the stack.
    // Cost: O(1) for a snapshot hit; otherwise as `GetUpvalue` then `Index`.
    pub(super) fn exec_index_upvalue_op(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if let Some(elem) = self.index_upvalue_snapshot_element(index)
            && let Some(top) = self.stack.last_mut()
        {
            *top = elem;
            return Ok(());
        }
        self.index_upvalue_unfused(code, index, name_idx, true)
    }

    /// Execute `KeyUpvalue { index, name_idx }` with the key on top of the
    /// stack.
    // Cost: O(1) expected for a snapshot hit; otherwise as `GetUpvalue` then
    // `Index`.
    pub(super) fn exec_key_upvalue_op(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if let Some(value) = self.key_upvalue_snapshot_value(index)
            && let Some(top) = self.stack.last_mut()
        {
            *top = value;
            return Ok(());
        }
        self.index_upvalue_unfused(code, index, name_idx, false)
    }

    /// Execute `KeyUpvalueAt { index, name_idx, key }`.
    // Cost: O(1) expected for a snapshot hit; otherwise as the skipped
    // `GetLocal` / `LoadConst`, then `GetUpvalue` and `Index`.
    pub(super) fn exec_key_upvalue_at_op(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
        key: crate::opcode::UpvalueKey,
    ) -> Result<(), RuntimeError> {
        if let Some(value) = self.key_upvalue_at_snapshot_value(code, index, key) {
            self.stack.push(value);
            return Ok(());
        }
        match key {
            crate::opcode::UpvalueKey::Local(slot) => self.exec_get_local_op(code, slot)?,
            crate::opcode::UpvalueKey::Const(idx) => {
                self.stack.push(code.constants[idx as usize].clone());
            }
        }
        self.index_upvalue_unfused(code, index, name_idx, false)
    }

    /// The unfused pair: push the upvalue's value under the subscript, index
    /// it exactly as `Index { is_positional }` does, and count the slow read,
    /// so a read-mostly container earns a snapshot.
    // Cost: as `GetUpvalue` then `Index`.
    fn index_upvalue_unfused(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let Some(subscript) = self.stack.pop() else {
            return Err(RuntimeError::new(if is_positional {
                "Interpreter stack underflow in IndexUpvalue"
            } else {
                "Interpreter stack underflow in KeyUpvalue"
            }));
        };
        let mut get_ip = 0usize;
        self.exec_get_upvalue_op(code, index, name_idx, &mut get_ip)?;
        self.stack.push(subscript);
        if self.rw_return_context {
            self.exec_index_autovivify_lazy_op(true, is_positional)?;
        } else {
            self.exec_index_op_with_positional(is_positional)?;
            self.decont_native_pos_ref_on_top()?;
        }
        self.with_shared_upvalue_cell(index, |cell| {
            cell.note_slow_indexed_read(if is_positional {
                crate::value::cell_snapshot_stats::Kind::Array
            } else {
                crate::value::cell_snapshot_stats::Kind::Hash
            });
            Some(())
        });
        Ok(())
    }

    /// The captured cell behind upvalue `index`, when it is one a snapshot
    /// read can serve: a plain (not itemized) `ContainerRef`, read while a
    /// second mutator thread exists, outside the escaping-`our` capture shape
    /// whose upvalue slot `exec_get_upvalue_op` ignores.
    // Cost: O(1).
    #[inline]
    pub(super) fn with_shared_upvalue_cell<R>(
        &self,
        index: u32,
        f: impl FnOnce(&crate::value::ContainerCell) -> Option<R>,
    ) -> Option<R> {
        if !crate::value::container_lock::multi_mutator_threads_live()
            || !self.lexicals.escaping_our_lexical_names.is_empty()
        {
            return None;
        }
        let value = self.upvalues.get(index as usize)?.as_ref()?;
        if value.container_ref_is_itemized() {
            return None;
        }
        let ValueView::ContainerRef(cell) = value.view() else {
            return None;
        };
        f(&cell)
    }

    /// The element the subscript on top of the stack selects, read from the
    /// captured cell's snapshot, or `None` for the unfused path.
    // Cost: O(1).
    #[inline]
    fn index_upvalue_snapshot_element(&self, index: u32) -> Option<Value> {
        if self.rw_return_context || self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let ValueView::Int(i) = self.stack.last()?.view() else {
            return None;
        };
        let elem = self.with_shared_upvalue_cell(index, |cell| cell.snapshot_element(i))?;
        // A user `postcircumfix:<[ ]>` candidate outranks the core subscript
        // for the arrays it accepts: leave the read to the general path.
        if self.user_subscript_routine_may_answer(true) {
            return None;
        }
        Some(elem)
    }

    /// The value the key on top of the stack selects, read from the captured
    /// cell's hash snapshot, or `None` for the unfused path.
    // Cost: O(1) expected.
    #[inline]
    fn key_upvalue_snapshot_value(&self, index: u32) -> Option<Value> {
        if self.rw_return_context || self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let key = self.stack.last()?;
        let value = self.with_shared_upvalue_cell(index, |cell| {
            super::vm_decimal_key::with_plain_key_text(key, |text| cell.snapshot_key(text))
        })?;
        // A user `postcircumfix:<{ }>` candidate outranks the core subscript
        // for the hashes it accepts: leave the read to the general path.
        if self.user_subscript_routine_may_answer(false) {
            return None;
        }
        Some(value)
    }

    /// [`Self::key_upvalue_snapshot_value`] for a key read in place: a
    /// constant, or a local whose `GetLocal` would push a plain clone of its
    /// slot (`get_local_fast_slot`), so the borrowed word is exactly the key
    /// the unfused read would index with.
    // Cost: O(1) expected.
    #[inline]
    fn key_upvalue_at_snapshot_value(
        &self,
        code: &CompiledCode,
        index: u32,
        key: crate::opcode::UpvalueKey,
    ) -> Option<Value> {
        if self.rw_return_context || self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let key = match key {
            crate::opcode::UpvalueKey::Local(slot) => self
                .get_local_fast_slot(code, slot as usize)
                .filter(|v| v.is_plain_local_read())?,
            crate::opcode::UpvalueKey::Const(idx) => code.constants.get(idx as usize)?,
        };
        let value = self.with_shared_upvalue_cell(index, |cell| {
            super::vm_decimal_key::with_plain_key_text(key, |text| cell.snapshot_key(text))
        })?;
        if self.user_subscript_routine_may_answer(false) {
            return None;
        }
        Some(value)
    }
}
