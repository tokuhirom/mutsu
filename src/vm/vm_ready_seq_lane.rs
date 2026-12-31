//! `.head`, `.first`, `.tail` and `.elems` of a `Seq` that has all its
//! elements and that nothing but this call holds: `@l.sort.head`,
//! `@l.sort(*.chars).elems`; and the `.elems` of a string's pieces
//! (`$s.words.elems`), which are cut here.
//!
//! The by-name dispatcher takes the elements out of the `Seq`, makes a List of
//! them and asks that. Nobody can read this `Seq` again, so one element, or
//! their number, is read from it directly.

use super::*;

impl Interpreter {
    /// The lane for a `CallMethod` at `code.ops[ip]`; `false` leaves the stack
    /// as it was.
    // Cost: O(1), plus dropping the elements.
    #[inline]
    pub(super) fn try_ready_seq_site_front(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } = code.ops[ip]
        else {
            return false;
        };
        let name = code.const_sym(name_idx);
        if !crate::sym_in!(name, "head" | "first" | "tail" | "elems")
            || !self.stack.last().is_some_and(Value::is_seq_value)
        {
            return false;
        }
        let Some(target) = self.stack.pop() else {
            return false;
        };
        let answer = self.ready_seq_answer(name, &target);
        let answered = answer.is_some();
        self.stack.push(answer.unwrap_or(target));
        answered
    }

    /// `target.name` for one of the lane's four methods; `None` when `target`
    /// is not such a `Seq` or a user's code could answer.
    // Cost: O(1); O(n) for the `.elems` of `$s.words`, n = bytes of `$s`.
    pub(super) fn ready_seq_answer(&mut self, name: Symbol, target: &Value) -> Option<Value> {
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
        // One handle is the caller's, one the view's.
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        if name == crate::sym!("elems") {
            let n = i64::try_from(body.unread_count(1)?).ok()?;
            crate::vm::vm_stats::record_dispatch_entry_outcome("ready-seq", name.as_str());
            return Some(Value::int(n));
        }
        let items = body.unread_ready_items(1)?;
        crate::vm::vm_stats::record_dispatch_entry_outcome("ready-seq", name.as_str());
        let item = if name == crate::sym!("tail") {
            items.last()
        } else {
            items.first()
        };
        Some(item.cloned().unwrap_or(Value::NIL))
    }
}
