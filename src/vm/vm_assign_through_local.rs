//! `OpCode::AssignThroughLocal`: the store half of `call() OP= v` (#23584).
//!
//! The call ran once and its result was bound to a temporary
//! (`mutsu_syntax::ast::call_result`), so the store goes to whatever the
//! temporary's slot holds: a `Scalar` cell, a `Proxy`, a hash entry still to be
//! created, or an `Array`/`Hash`, whose `STORE` replaces its contents. This is
//! not a plain assignment to a `:=`-bound variable, which rakudo refuses for an
//! aggregate (`my $t := @a; $t = 3`) while `METAOP_ASSIGN` calls its `STORE`.

use super::*;

impl Interpreter {
    /// What the call whose result the local `slot` is bound to returned,
    /// without the cell the bind made in front of a container.
    // Cost: O(c), c = binding cells in front of the container.
    pub(super) fn bound_call_result(&self, slot: u32) -> Value {
        let mut held = self
            .locals
            .get(slot as usize)
            .cloned()
            .unwrap_or(Value::NIL);
        while let ValueView::ContainerRef(cell) = held.view() {
            let inner = cell.load();
            // `my $s = @a` holds the container of `@a` as its value.
            if !inner.is_container_ref() || inner.is_element_share_word() {
                break;
            }
            held = inner;
        }
        held
    }

    /// See [`crate::opcode::OpCode::StepThroughLocal`].
    // Cost: O(c) plus the step and the store, c = binding cells in front of the
    // container.
    pub(super) fn exec_step_through_local_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        label_idx: u32,
    ) -> Result<(), RuntimeError> {
        let mut operand = self.bound_call_result(slot);
        if let Some(Some(_)) = Self::binding_chain_readonly_kind(&operand) {
            operand = operand.into_deref();
        }
        let label = code.constants[label_idx as usize].clone();
        let answer = self.builtin_incdec_operand(&[label, operand])?;
        self.stack.push(answer);
        Ok(())
    }

    /// See [`crate::opcode::OpCode::AssignThroughLocal`].
    // Cost: O(c + e), c = binding cells in front of the container, e = elements
    // stored into an aggregate; plus a `Proxy`'s `STORE`.
    pub(super) fn exec_assign_through_local_op(&mut self, slot: u32) -> Result<(), RuntimeError> {
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let container = self.bound_call_result(slot);
        let container = if let Some(Some(_)) = Self::binding_chain_readonly_kind(&container) {
            let held = container.into_deref();
            // The name of an Array or a Hash is assigned like the aggregate.
            if !Self::is_sigilless_assignable_aggregate(&held) {
                return Err(RuntimeError::assignment_ro_value(held));
            }
            held
        } else {
            container
        };
        let value = self.read_before_aggregate_store(&container, value)?;
        let stored = self.assign_through_rw_result(container, value)?;
        self.stack.push(stored);
        Ok(())
    }

    /// `value`, about to replace the elements of `target`: an unread list may
    /// take them from that very Array (`@.xs .= map(...)`), so it is read
    /// first. A `target` that is no aggregate leaves the value as it is.
    // Cost: O(1) for a value that is no unread list, else O(n), n = its elements.
    pub(crate) fn read_before_aggregate_store(
        &mut self,
        target: &Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let sigil = match target.view() {
            ValueView::Array(..) => "@",
            ValueView::Hash(_) => "%",
            _ => return Ok(value),
        };
        let value = self.reify_seq_for_aggregate_assign(sigil, value)?;
        match value.view() {
            ValueView::LazyList(list) if !list.preserve_lazy_on_array_assign() => {
                self.force_lazy_if_needed(value)
            }
            _ => Ok(value),
        }
    }

    /// See [`crate::opcode::OpCode::LocalHoldsContainer`].
    // Cost: O(c), c = binding cells in front of the container.
    pub(super) fn local_holds_container(&self, slot: u32) -> bool {
        let Some(held) = self.locals.get(slot as usize) else {
            return false;
        };
        match held.view() {
            ValueView::ContainerRef(_) => {
                !matches!(Self::binding_chain_readonly_kind(held), Some(Some(_)))
            }
            ValueView::Proxy { .. } | ValueView::HashEntryRef { .. } | ValueView::Hash(_) => true,
            ValueView::Array(_, kind) => kind.is_real_array() || kind.is_shaped(),
            _ => false,
        }
    }

    /// See [`crate::opcode::OpCode::LocalHasElementContainers`].
    // Cost: O(1).
    pub(super) fn local_has_element_containers(&self, slot: u32) -> bool {
        self.locals.get(slot as usize).is_none_or(|held| {
            !held.with_deref(crate::builtins::method_table::native_array_result::is_native_array)
        })
    }
}
