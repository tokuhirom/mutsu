//! `.sort`, `.reverse`, `.unique`, `.squish` and `.repeated` over the element
//! containers of an Array.
//!
//! `$k = @a.sort` keeps the items, so the compiler has the method run on the
//! containers of the elements (`OpCode::HeldCells`): a lazy `Seq` of them, which
//! the call pulled, consumed and copied through the by-name dispatcher. Nobody
//! else holds that `Seq`, so the call is answered from the Array itself, by the
//! producer a `for @a.sort` uses (`vm_element_producers`).
//!
//! The answer is the dispatcher's: the receiver is a `Seq` nothing has read,
//! no user code replaces the method, and a sorted element is a plain value
//! (which orders without a call).

use super::*;
use crate::value::DistinctMode;

impl Interpreter {
    /// The lane for a `CallMethod` at `code.ops[ip]`.
    // Cost: O(1) to decline; else as `held_cells_answer`.
    #[inline]
    pub(super) fn try_held_cells_site_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } = code.ops[ip]
        else {
            return None;
        };
        let name = code.const_sym(name_idx);
        if !reads_held_cells(name) || !self.stack.last()?.is_seq_value() {
            return None;
        }
        let target = self.stack.pop()?;
        let answer = self.held_cells_answer(name, &target);
        match answer {
            Some(Ok(value)) => {
                self.stack.push(value);
                Some(Ok(()))
            }
            Some(Err(error)) => Some(Err(error)),
            None => {
                self.stack.push(target);
                None
            }
        }
    }

    /// `name` (see [`reads_held_cells`]) of `target`, when that is the unread `Seq`
    /// of an Array's element containers and the caller holds the only handle.
    // Cost: O(1) to decline a value of another kind; else O(n) for `reverse`,
    // O(n log n) comparisons for `sort`, n = elements.
    pub(super) fn held_cells_answer(
        &mut self,
        name: Symbol,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        // One handle is the caller's, one the view's.
        let array = match target.view() {
            ValueView::Seq(body) => body.unread_array_cells(1)?,
            _ => return None,
        };
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.accessor_ref().get()
            || self.dispatch.native_base_bypass.is_some()
            || self.types.wrap_chains_may_reach(target)
            || self.types.find_method_for(target)
            || self.native_lever_a_user_override_sym(target, name)
        {
            return None;
        }
        if name != crate::sym!("reverse") && !holds_plain_scalars(&array) {
            return None;
        }
        let answer = if crate::sym_in!(name, "sort" | "reverse") {
            self.try_element_container_producer(&array, name.as_str(), &[])
                .transpose()?
        } else {
            self.distinct_cells(&array, name)?
        };
        crate::vm::vm_stats::record_dispatch_entry_outcome("held-cells", name.as_str());
        Some(answer)
    }

    /// Whether the built-in `method` runs on the Array or List `target`: no role
    /// or class adds to it, and no user code replaces or wraps the method.
    // Cost: O(1) expected (memoized probes).
    pub(crate) fn is_plain_array_for(&mut self, target: &Value, method: &str) -> bool {
        let composed = match target.view() {
            ValueView::Array(node, _) => node.composition.is_composed(),
            _ => return false,
        };
        !composed
            && !crate::builtins::method_table::native_array_result::is_native_array(target)
            && !crate::runtime::utils::is_shaped_array(target)
            && !self.types.wrap_chains_may_reach(target)
            && !self.native_lever_a_user_override_sym(target, crate::symbol::Symbol::intern(method))
    }

    /// [`Self::is_plain_array_for`] a list of plain scalars.
    // Cost: O(n), n = elements.
    pub(crate) fn is_plain_list_for(&mut self, target: &Value, method: &str) -> bool {
        self.is_plain_array_for(target, method) && holds_plain_scalars(target)
    }

    /// `unique`, `squish` or `repeated` over the element containers of `array`,
    /// whose elements are plain values.
    // Cost: O(n) average, n = elements; `squish` compares when it is read.
    fn distinct_cells(
        &mut self,
        array: &Value,
        name: Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        let cells = {
            // Promoting the slots must exclude another thread's change of them.
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
            Self::array_element_cells(array)?
        };
        let cells = Value::array(cells);
        Some(match name.as_str() {
            "unique" => self.dispatch_unique(cells, &[]),
            // Compared as they are read: a loop writes one before it asks for
            // the next (`.++ for @a.squish`).
            "squish" => Ok(Self::distinct_seq(&cells, DistinctMode::Squish, &[])),
            _ => self.dispatch_repeated(cells, &[]),
        })
    }
}

/// The methods answered from the Array behind a `Seq` of its containers.
// Cost: O(1).
pub(super) fn reads_held_cells(name: Symbol) -> bool {
    crate::sym_in!(name, "sort" | "reverse" | "unique" | "squish" | "repeated")
}

/// Whether every element of the Array `array` is a plain value, whose order
/// asks no user code.
// Cost: O(n), n = elements.
fn holds_plain_scalars(array: &Value) -> bool {
    // Another thread may be changing the Array.
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    let plain = super::vm_native_call_site::is_plain_scalar_arg;
    match array.view() {
        ValueView::Array(items, _) => items
            .iter()
            .all(|item| plain(item) || (item.is_container_ref() && item.with_deref(plain))),
        _ => false,
    }
}
