//! The array twin of `vm_var_assign_hash_cell.rs`: `@next[$i] = $v` in a
//! `my sub` whose `@next` is a variable of the enclosing routine, or in a
//! routine that stores into an array of its file.
//!
//! The running code reaches such an array through its variable's cell and not
//! through a binding of its own, so [`Interpreter::try_fast_array_element_assign_early`],
//! which reads env, declines it. The store then seeded the array into env, ran
//! the full cascade on it (each step of which looked the name up again) and
//! wrote it back through the cell: ~32k instructions for one store, twelve
//! times Rakudo's cost. Markdown::Lex keeps its inline tokens in arrays linked
//! that way (#16874).
//!
//! The cell is the variable's container and its array the store's target, so a
//! plain store into a plain array is a slot write there. Whatever the full
//! path treats differently declines (`None`, nothing touched), by the same
//! rules as the lane for a frame's own array.

use super::*;

impl Interpreter {
    /// `@name[$i] = $value` where `@name` is reached through the cell of an
    /// enclosing routine's or the file's variable; see the module comment.
    // Cost: O(1) amortized (a fixed number of name probes, a slot write or an
    // append).
    pub(crate) fn try_fast_captured_array_element_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        if !is_positional {
            return None;
        }
        let at = self.stack.len().checked_sub(2)?;
        let ValueView::Int(index) = self.stack[at + 1].view() else {
            return None;
        };
        let index = usize::try_from(index).ok()?;
        // The value is one an element holds as it is: no aggregate to
        // itemize, no `Nil`, no container and no `:=` marker.
        if !matches!(
            self.stack[at].view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Enum { .. }
                | ValueView::Instance { .. }
                | ValueView::Version { .. }
        ) || self.stack[at].is_proxy_value()
        {
            return None;
        }
        // Cross-thread stores have their own name-keyed lanes and guards.
        if self.threads.shared_vars_active
            || crate::value::container_lock::multi_mutator_threads_live()
            || !self.local_bind_pairs.is_empty()
        {
            return None;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let symbol = code.const_sym(name_idx);
        // A plain `@` lexical: not a dynamic or twigilled name.
        let bytes = name.as_bytes();
        if bytes.first() != Some(&b'@') || matches!(bytes.get(1), Some(b'*' | b'!' | b'.' | b'?')) {
            return None;
        }
        let cell = self.unit_lexical_container_cell_at(name, target_slot)?;
        if cell.is_readonly()
            || self.var_default(name).is_some()
            || self.lexicals.is_readonly_sym(symbol)
        {
            return None;
        }
        let (items, kind) = match cell.lock().ok()?.view() {
            ValueView::Array(items, kind) => (items.clone(), kind),
            _ => return None,
        };
        // A gap is sized by the full path, and an immutable, shaped or lazy
        // array has its own rules, as has one with a default or native
        // elements.
        if !matches!(
            kind,
            crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray
        ) || items.shape.is_some()
            || index > items.len()
            || !crate::vm::vm_var_assign_element_fast_shared::element_slot_takes_plain_store(
                &items, index,
            )
        {
            return None;
        }
        let element_type = if items.has_type_meta() {
            if items.has_native_backing() || items.default.is_some() {
                return None;
            }
            Some(super::vm_var_assign_element_fast::typed_element_admits(
                &items,
                &self.stack[at],
            )?)
        } else {
            None
        };
        // What the declaration recorded has to say the same as the array.
        let decl = self.store_decl(code, target_slot, false);
        if self.decl_type_constraint(decl, name).as_deref() != element_type {
            return None;
        }
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        let value = self.stack.pop().unwrap_or(Value::NIL);
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the one `try_fast_array_element_assign` makes
        // for an array reached through a cell: every holder of the node
        // observes the store. `items` is a `Gc` handle, no borrow into the
        // node is live across the write, and no other thread runs.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        let displaced = data.items().get(index).cloned();
        data.store_element(index, value.clone());
        drop(displaced);
        self.stack.push(Self::itemize_value(value));
        Some(Ok(()))
    }
}
