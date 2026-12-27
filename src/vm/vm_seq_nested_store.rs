//! A chained element store that passes through a Seq: `$seq[0][1] = v`,
//! `%h<seq>[0][1] = v` (#23418).
//!
//! A Seq has no element slot to walk into: its element is read, which settles
//! the Seq that far, and the rest of the chain is a store into that element.

use super::*;

impl Interpreter {
    /// Store `value` through the chain `root[indices[0]][indices[1]]...` when a
    /// container on the way to the last subscript is a Seq or a lazy list.
    /// `None` when none is; else the stored value is left on the stack.
    // Cost: O(d), d = subscripts, plus the pulls that settle the Seq.
    pub(super) fn store_below_seq(
        &mut self,
        code: &CompiledCode,
        root: Value,
        indices: &[&Value],
        positional: &[bool],
        value: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        let last = indices.len().checked_sub(1)?;
        if positional.len() != indices.len() {
            return None;
        }
        let mut container = root.deref_container();
        for level in 0..last {
            if positional[level]
                && matches!(container.view(), ValueView::Seq(_) | ValueView::LazyList(_))
            {
                return Some(self.store_in_seq_element(
                    code,
                    container,
                    &indices[level..],
                    &positional[level..],
                    value,
                ));
            }
            let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(&root);
            container =
                Self::existing_element_container(&container, indices[level], positional[level])?;
        }
        None
    }

    /// [`Self::store_below_seq`] from the Seq `seq` on.
    // Cost: O(d), d = subscripts, plus the pulls that settle the Seq.
    fn store_in_seq_element(
        &mut self,
        code: &CompiledCode,
        seq: Value,
        indices: &[&Value],
        positional: &[bool],
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let last = indices.len() - 1;
        self.stack.push(seq);
        self.stack.push(indices[0].clone());
        self.exec_index_op_with_positional(true)?;
        if self.stack.last().is_none_or(Value::is_nil) {
            self.stack.pop();
            return Err(RuntimeError::assignment_ro_value(Value::NIL));
        }
        // A value answers itself at index 0, and has no element to store into.
        if let Some(element) = self.stack.last().map(Value::deref_container)
            && matches!(
                element.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
            )
        {
            self.stack.pop();
            return Err(self.assignment_ro_error_for(element));
        }
        for level in 1..last {
            self.stack.push(indices[level].clone());
            self.exec_index_autovivify_lazy_op_raw_list_elem(false, positional[level], true)?;
        }
        self.stack.push(indices[last].clone());
        self.stack.push(value.clone());
        self.exec_index_assign_generic_op(code, positional[last])
    }
}
