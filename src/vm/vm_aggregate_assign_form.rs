//! `@a[$i] = $v` and `%h{$k} = $v` through a user `postcircumfix:<[ ]>` /
//! `postcircumfix:<{ }>` candidate that takes the assigned value (#23903).
//!
//! An object with such a candidate is served inside the store ops
//! (`try_user_assign_form_postcircumfix`); this is the same call for an array
//! or a hash, made before CORE's store looks at the element. A
//! read-modify-write (`@a[0] += 1`) assigns to the container the read form
//! answered, so its store never asks here.

use super::*;
use crate::value::container_lock::ContainerStructGuard;

impl Interpreter {
    /// Answer the store `target[index] = value` by a user assignment form.
    /// `None` for a bind (`:=`), for a target that is no array or hash, and
    /// when no candidate takes the operands.
    // Cost: O(1) when no such routine is registered or every one rejects a
    // plain list by type; otherwise one candidate resolution plus the call.
    fn aggregate_assign_form(
        &mut self,
        target: &Value,
        index: &Value,
        value: &Value,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if Self::is_bind_index_value(value) {
            return None;
        }
        let target = target.deref_container().descalarize().clone();
        match target.view() {
            // CORE's candidates for a native array are narrower than `@t`.
            ValueView::Array(items, _)
                if items.has_native_backing()
                    || items.value_type.as_deref().is_some_and(
                        crate::vm::vm_var_assign_local_get::is_native_element_type,
                    ) =>
            {
                return None;
            }
            ValueView::Array(..) | ValueView::Hash(_) => {}
            _ => return None,
        }
        if is_positional && self.plain_list_skips_user_subscript_filled(&target) {
            return None;
        }
        self.try_user_assign_form_postcircumfix(&target, index, value, is_positional)
    }

    /// The store op at `ip` into the variable `name_idx`, answered by a user
    /// assignment form: the stack is `[value, outermost index, ..., innermost
    /// index]`, one index per entry of `positional` (innermost first), and
    /// becomes `[result]`. `false` leaves the stack alone.
    // Cost: O(1) without a user subscript routine; otherwise O(d) plus
    // `aggregate_assign_form`, d = subscripts.
    pub(super) fn store_by_assign_form(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        positional: &[bool],
    ) -> Result<bool, RuntimeError> {
        let Some((&last_positional, path)) = positional.split_last() else {
            return Ok(false);
        };
        let depth = positional.len();
        if !self.user_subscript_routine_may_answer(last_positional)
            || code.compound_store_at(ip).is_some()
            || self.stack.len() <= depth
        {
            return Ok(false);
        }
        let Some(root) = target_slot
            .and_then(|slot| self.locals.get(slot as usize))
            .or_else(|| self.env().get_sym(code.const_sym(name_idx)))
            .cloned()
        else {
            return Ok(false);
        };
        let top = self.stack.len();
        let mut target = root;
        {
            let guarded = target.deref_container();
            let _structure = ContainerStructGuard::acquire_for(None, &guarded);
            for (level, &is_positional) in path.iter().enumerate() {
                let index = &self.stack[top - 1 - level];
                match Self::existing_element_container(&target, index, is_positional) {
                    Some(inner) => target = inner,
                    None => return Ok(false),
                }
            }
        }
        let index = self.stack[top - depth].clone();
        let value = self.stack[top - depth - 1].clone();
        let Some(result) = self.aggregate_assign_form(&target, &index, &value, last_positional)
        else {
            return Ok(false);
        };
        let result = result?;
        self.stack.truncate(top - depth - 1);
        self.stack.push(result);
        Ok(true)
    }

    /// [`Self::store_by_assign_form`] for a computed target: the stack is
    /// `[target, index, value]`.
    // Cost: as `store_by_assign_form` with one subscript.
    pub(super) fn computed_store_by_assign_form(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        is_positional: bool,
    ) -> Result<bool, RuntimeError> {
        if !self.user_subscript_routine_may_answer(is_positional)
            || code.compound_store_at(ip).is_some()
        {
            return Ok(false);
        }
        let [.., target, index, value] = &self.stack[..] else {
            return Ok(false);
        };
        let (target, index, value) = (target.clone(), index.clone(), value.clone());
        let Some(result) = self.aggregate_assign_form(&target, &index, &value, is_positional)
        else {
            return Ok(false);
        };
        let result = result?;
        self.stack.truncate(self.stack.len() - 3);
        self.stack.push(result);
        Ok(true)
    }
}
