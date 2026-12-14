//! Native owner rows reached from the VM's instance method carrier.

use super::*;

impl Interpreter {
    /// A method with a shape row can use the VM native entry from an internal
    /// call that did not pass through a CallMethod opcode.
    // Cost: O(a) before dispatch, a = the number of arguments.
    pub(super) fn try_internal_shape_row(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table;
        let shape = target.receiver_shape()?;
        let positional_arity = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .count();
        method_table::resolve(
            method_table::Receiver::instance(shape),
            method,
            positional_arity,
        )?;
        self.try_native_method(target, method, args)
    }

    /// Answer a built-in instance, or a subclass carrying its native state,
    /// from the same owner rows its by-name native handler uses. The caller has
    /// already rejected a user method; this entry also preserves wraps and
    /// augments before taking a row.
    // Cost: O(m*c + a) plus the handler, m = MRO depth, c = candidates per
    // level in the user-override check, a = arguments.
    pub(super) fn try_instance_native_owner_row(
        &mut self,
        target: &Value,
        class: &str,
        method: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if self.native_lever_a_user_override_sym(target, method) {
            return None;
        }
        let owners = self.carried_state_owners_of(target).or_else(|| {
            if target.receiver_shape().is_some() {
                return None;
            }
            let owners: &'static [&'static str] = match class {
                "IO::Special" => &["IO::Special", "Mu"],
                "Semaphore" => &["Semaphore"],
                "Thread" => &["Thread"],
                _ if self.class_mro(class).contains(&crate::sym!("IO::Path")) => &["IO::Path"],
                _ => return None,
            };
            Some(owners)
        })?;
        let result = crate::builtins::method_table::invoke_owner(
            self,
            owners,
            method.as_str(),
            args,
            || target.clone(),
        )?;
        Some(self.settle_native_warning(result))
    }
}
