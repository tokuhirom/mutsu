//! `$x.VAR` on a scalar variable goes straight to the reflection of its
//! container (#15829).
//!
//! The call is a `CallMethodMut` like `$x.push(...)`, and its full path asks
//! every question a method that changes its receiver needs answered: shaped
//! arrays, lazy sequences, tied variables, accessor rows, the receiver's
//! rebinding. For a variable holding a plain scalar each of them declines, and
//! the call ends in the `VAR` branch of `call_method_mut_with_values`, which
//! reads the variable's binding by name. The lane publishes that binding as
//! the full path does and enters the same branch.
//!
//! It takes a named scalar variable that holds a defined value of a core type
//! or a type object. Objects, containers, proxies and code keep the full path,
//! as does every name a user declaration of `VAR` could answer.

use super::*;

impl Interpreter {
    /// Answer the `.VAR` of the `CallMethodMut` at `ip`, replacing the
    /// receiver on the stack. `None`: the call keeps the full path, and
    /// nothing was changed.
    // Cost: O(1) to decline; otherwise the reflection's own cost, O(n) in the
    // length of the variable's name.
    pub(super) fn try_var_reflection_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            target_slot: target_slot @ Some(_),
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        let method = code.const_sym(name_idx);
        if method != crate::sym!("VAR") {
            return None;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, target_name_idx);
        if name.is_empty() || name.starts_with(['@', '%', '&', '\\']) {
            return None;
        }
        if self.container_test_follows(code, ip)
            && target_slot.is_some_and(|slot| self.slot_is_a_cell(code, slot, name))
        {
            // `nqp::iscont($slot)`: the test asks this object only whether it
            // is a container, which the variable's own cell answers.
            let cell = self.locals.get(target_slot? as usize)?.clone();
            *self.stack.last_mut()? = cell;
            return Some(Ok(()));
        }
        let target = self.stack.last()?;
        if !(crate::vm::vm_multidim_level_read::is_core_scalar(target)
            || matches!(target.view(), ValueView::Package(_)))
            || self.accessor_ref().get()
            || self.types.pending_proxy_subclass_attr.is_some()
            || self.types.wrap_chains_may_reach(target)
        {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override_sym(&target, method) {
            return None;
        }
        self.sync_source_line(code, ip);
        let publication = self.publish_reflected_binding(code, target_name_idx, target_slot);
        let reflected = self.call_method_mut_with_values(name, target, "VAR", Vec::new());
        self.unpublish_reflected_binding(publication);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        Some(match reflected {
            Ok(container) => {
                self.stack.pop();
                self.stack.push(container);
                Ok(())
            }
            Err(e) => Err(e),
        })
    }

    /// Whether the `.VAR` at `ip` is the operand of a compiled
    /// `nqp::iscont($name)` (`compiler/nqp_container_test.rs`).
    // Cost: O(1).
    fn container_test_follows(&self, code: &CompiledCode, ip: usize) -> bool {
        matches!(code.ops.get(ip + 1), Some(OpCode::LoadConst(_)))
            && matches!(code.ops.get(ip + 2), Some(OpCode::NqpOp { id, arity: 2 })
                if crate::runtime::nqp_op_ids::nqp_op_name(*id) == "iscont")
    }

    /// Whether local `slot` is a variable held in a Scalar of its own or bound
    /// to one: not a term or a topic bound to a value, nor a variable `name`
    /// whose `:=` to a value made a cell for the binding (`my $x := 5` that is
    /// bound again later).
    // Cost: O(n + c), n = name length, c = the bounded binding-cell chain.
    fn slot_is_a_cell(&self, code: &CompiledCode, slot: u32, name: &str) -> bool {
        use crate::ast::ReadonlyKind;
        let Some(held) = self.locals.get(slot as usize) else {
            return false;
        };
        let Some(cell) = held.as_container_ref() else {
            return false;
        };
        let bound_to_value =
            |kind: Option<ReadonlyKind>| kind.is_some_and(|kind| kind != ReadonlyKind::Alias);
        !Self::cell_binds_a_non_scalar(&cell)
            && !bound_to_value(Self::binding_chain_readonly_kind(held).flatten())
            && !bound_to_value(self.lexicals.readonly_kind(name))
            && !cell.load().is_proxy_value()
            && !self.readonly_term_holds_value(code, slot)
            && !self.given_topic_slot_holds_value(code, slot)
            && !self.term_slot_has_no_container(code, slot)
    }
}
