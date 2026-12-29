//! Lanes for the everyday operations on a built-in `Buf`/`Blob` held in a
//! variable: `$b[$i]`, `$b[$i] = $n`, `$b.push($n)`, `$b.pop`.
//!
//! The general paths classify the receiver among every kind of container
//! before they reach the buffer's storage, which cost several times the
//! operation itself. Each lane here admits only a buffer of a built-in class
//! and plain `Int` operands, and leaves the stack untouched when it declines,
//! so the general path stays the definition of every other case.

use super::*;
use crate::value::value_buf::{
    BufEnd, buf_elem_at, extend_buf_elems, has_buf_elems, pop_buf_elem, shift_buf_elem,
};

/// Whether `class` is a built-in buffer class, and then whether it is mutable
/// (`Buf`). A user's subclass or alias is neither: its methods may differ.
// Cost: O(1).
fn core_buffer(class: Symbol) -> Option<bool> {
    let name = class.as_str();
    match name {
        "Buf" | "buf8" | "buf16" | "buf32" | "buf64" => Some(true),
        "Blob" | "blob8" | "blob16" | "blob32" | "blob64" | "utf8" => Some(false),
        _ if name.starts_with("Buf[") => Some(true),
        _ if name.starts_with("Blob[") => Some(false),
        _ => None,
    }
}

impl Interpreter {
    /// `$buffer[$i]` for an `$i` inside the buffer. Pops both operands and
    /// answers the element, or `None` with the stack as it was.
    // Cost: O(1) expected.
    pub(super) fn buffer_element_lane(&mut self) -> Option<Value> {
        let n = self.stack.len();
        if n < 2 || self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let index = usize::try_from(self.stack[n - 1].as_int()?).ok()?;
        let (class, element) = {
            let instance = self.stack[n - 2].as_instance()?;
            core_buffer(instance.class_name)?;
            (
                instance.class_name,
                buf_elem_at(&instance.attributes, index)?,
            )
        };
        if self.user_subscript_routine_may_answer(true)
            || self.has_user_method_memo(class, crate::sym!("AT-POS"))
        {
            return None;
        }
        self.stack.truncate(n - 2);
        Some(element)
    }

    /// `$buffer[$i] = $n` on the buffer the scalar in `slot` holds. `false`
    /// with the stack untouched when the lane does not apply.
    // Cost: O(1) amortized, plus the elements the buffer grows by.
    pub(super) fn try_lean_buffer_store(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name_idx: u32,
        index_first: bool,
    ) -> bool {
        let n = self.stack.len();
        if n < 2 {
            return false;
        }
        let (value_at, index_at) = if index_first {
            (n - 1, n - 2)
        } else {
            (n - 2, n - 1)
        };
        let Some(index) = self.stack[index_at]
            .as_int()
            .and_then(|i| usize::try_from(i).ok())
        else {
            return false;
        };
        if self.stack[value_at].as_int().is_none() {
            return false;
        }
        let Some((class, attributes)) = self.locals[slot].with_deref(|held| {
            let instance = held.as_instance()?;
            (core_buffer(instance.class_name) == Some(true))
                .then(|| (instance.class_name, (*instance.attributes).clone()))
        }) else {
            return false;
        };
        if self.user_subscript_routine_may_answer(true)
            || self.has_user_method_memo(class, crate::sym!("ASSIGN-POS"))
            || self.has_user_method_memo(class, crate::sym!("AT-POS"))
            || !self.lean_buffer_name_agrees(code, name_idx, &attributes)
        {
            return false;
        }
        if crate::value::value_buf::try_set_buf_elem(&attributes, index, &self.stack[value_at])
            != Some(true)
        {
            return false;
        }
        let value = self.stack.swap_remove(value_at);
        self.stack.truncate(n - 2);
        self.stack.push(value);
        true
    }

    /// `$buffer.push($n)`, `.append($n)`, `.pop` and `.shift` on the buffer on
    /// top of the stack (below the argument). `None` with the stack untouched
    /// when the lane does not apply.
    // Cost: O(1) amortized.
    #[inline]
    pub(super) fn try_buffer_edit_lane(&mut self, method: Symbol, arity: u32) -> Option<Value> {
        let adds = method == crate::sym!("push") || method == crate::sym!("append");
        let pops = method == crate::sym!("pop");
        if !(adds && arity == 1 || arity == 0 && (pops || method == crate::sym!("shift"))) {
            return None;
        }
        self.buffer_edit(method, adds, pops)
    }

    /// [`Self::try_buffer_edit_lane`] once the method and its arity fit.
    // Cost: O(1) amortized.
    fn buffer_edit(&mut self, method: Symbol, adds: bool, pops: bool) -> Option<Value> {
        let at = self.stack.len().checked_sub(1 + usize::from(adds))?;
        let (class, attributes) = {
            let instance = self.stack[at].as_instance()?;
            (core_buffer(instance.class_name) == Some(true))
                .then(|| (instance.class_name, (*instance.attributes).clone()))?
        };
        if !has_buf_elems(&attributes) || adds && self.stack[at + 1].as_int().is_none() {
            return None;
        }
        let target = self.stack[at].clone();
        if self.accessor_ref().get()
            || self.types.find_method_for(&target)
            || self.types.wrap_chains_may_reach(&target)
            || self.native_lever_a_user_override_sym(&target, method)
        {
            return None;
        }
        let answer = if adds {
            extend_buf_elems(
                &attributes,
                class,
                std::slice::from_ref(&self.stack[at + 1]),
                BufEnd::Back,
            );
            Value::instance_sharing_cell(&attributes, class, attributes.instance_id())
        } else if pops {
            pop_buf_elem(&attributes)??
        } else {
            shift_buf_elem(&attributes)??
        };
        self.stack.truncate(at);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "buffer");
        Some(answer)
    }
}
