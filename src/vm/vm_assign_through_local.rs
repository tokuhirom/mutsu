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
            if !inner.is_container_ref() {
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
        if let Some(Some(_)) = Self::binding_chain_readonly_kind(&container) {
            return Err(RuntimeError::assignment_ro_value(container.into_deref()));
        }
        // `@.xs .= map(...)`: the elements come from the Array the store is about
        // to empty, so they are read first.
        let sigil = match container.view() {
            ValueView::Array(..) => Some("@"),
            ValueView::Hash(_) => Some("%"),
            _ => None,
        };
        let value = match sigil {
            Some(sigil) => {
                let value = self.reify_seq_for_aggregate_assign(sigil, value)?;
                match value.view() {
                    ValueView::LazyList(list) if !list.preserve_lazy_on_array_assign() => {
                        self.force_lazy_if_needed(value)?
                    }
                    _ => value,
                }
            }
            None => value,
        };
        let stored = self.assign_through_rw_result(container, value)?;
        self.stack.push(stored);
        Ok(())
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
            ValueView::Array(_, kind) => {
                kind.is_real_array() || kind == crate::value::ArrayKind::Shaped
            }
            _ => false,
        }
    }
}
