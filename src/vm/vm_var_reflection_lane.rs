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
}
