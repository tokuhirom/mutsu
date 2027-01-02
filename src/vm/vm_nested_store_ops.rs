//! The element stores through more than one subscript of a variable
//! (`$s[0][1] = 5`, `%h<a><b><c> = 1`).

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::RuntimeError;

impl Interpreter {
    /// The `IndexAssignExprNested` store. `flags` tells whether each subscript
    /// is positional, the one applied to the variable first.
    // Cost: O(1) (two single-key/index levels).
    pub(super) fn exec_index_assign_nested_store(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        flags: [bool; 2],
    ) -> Result<(), RuntimeError> {
        let vivified = self.vivify_typed_scalar_at_top(code, name_idx, target_slot, flags[0])?;
        let stored = self.nested_store_into_container(code, ip, name_idx, target_slot, flags);
        self.settle_vivified(code, name_idx, target_slot, vivified, stored)
    }

    // Cost: as `exec_index_assign_nested_store`.
    fn nested_store_into_container(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        flags: [bool; 2],
    ) -> Result<(), RuntimeError> {
        let [inner_positional, outer_positional] = flags;
        self.refuse_type_object_attribute(code.const_sym(name_idx))?;
        let pre = self.attr_elem_env_snapshot(code, name_idx);
        if self.store_by_assign_form(code, ip, name_idx, target_slot, &flags)? {
            self.mirror_attr_elem_env_to_cell(code, name_idx, pre);
            return Ok(());
        }
        if self.chained_store_index_is_odd(2) {
            self.check_chained_store_indices(
                crate::vm::vm_value_helpers::const_str(code, name_idx),
                &flags,
            )?;
        }
        let bound = self.nested_bind_expression_value(2);
        let stored = self.with_own_lexical_seeded(code, (name_idx, target_slot), |vm| {
            vm.with_slip_root_as_list(code, name_idx, target_slot, |vm| {
                vm.sync_source_line(code, ip);
                vm.exec_index_assign_expr_nested_op(
                    code,
                    name_idx,
                    outer_positional,
                    inner_positional,
                    target_slot,
                )
            })
        });
        self.worded_store_result(code, ip, stored)?;
        self.mirror_attr_elem_env_to_cell(code, name_idx, pre);
        self.answer_bind_expression_value(bound);
        Ok(())
    }

    /// The `IndexAssignDeepNested` store.
    // Cost: O(p), p = subscript depth.
    pub(super) fn exec_index_assign_deep_store(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        depth: u32,
        positional_flags_idx: u32,
    ) -> Result<(), RuntimeError> {
        let positional =
            crate::vm::vm_typed_scalar_vivify::first_subscript_flag(code, positional_flags_idx);
        let vivified = self.vivify_typed_scalar_at_top(code, name_idx, target_slot, positional)?;
        let stored = self.deep_store_into_container(
            code,
            ip,
            name_idx,
            target_slot,
            depth,
            positional_flags_idx,
        );
        self.settle_vivified(code, name_idx, target_slot, vivified, stored)
    }

    // Cost: as `exec_index_assign_deep_store`.
    fn deep_store_into_container(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        depth: u32,
        positional_flags_idx: u32,
    ) -> Result<(), RuntimeError> {
        self.refuse_type_object_attribute(code.const_sym(name_idx))?;
        let pre = self.attr_elem_env_snapshot(code, name_idx);
        if self.user_subscript_routine_may_answer(true)
            || self.user_subscript_routine_may_answer(false)
        {
            let flags =
                crate::vm::vm_typed_scalar_vivify::subscript_flags(code, positional_flags_idx);
            if self.store_by_assign_form(code, ip, name_idx, target_slot, &flags)? {
                self.mirror_attr_elem_env_to_cell(code, name_idx, pre);
                return Ok(());
            }
        }
        if self.chained_store_index_is_odd(depth as usize) {
            self.check_chained_store_indices(
                crate::vm::vm_value_helpers::const_str(code, name_idx),
                &crate::vm::vm_typed_scalar_vivify::subscript_flags(code, positional_flags_idx),
            )?;
        }
        let bound = self.nested_bind_expression_value(depth as usize);
        let stored = self.with_own_lexical_seeded(code, (name_idx, target_slot), |vm| {
            vm.with_slip_root_as_list(code, name_idx, target_slot, |vm| {
                vm.exec_index_assign_deep_nested_op(
                    code,
                    name_idx,
                    depth,
                    positional_flags_idx,
                    target_slot,
                )
            })
        });
        self.worded_store_result(code, ip, stored)?;
        self.mirror_attr_elem_env_to_cell(code, name_idx, pre);
        self.answer_bind_expression_value(bound);
        Ok(())
    }
}
