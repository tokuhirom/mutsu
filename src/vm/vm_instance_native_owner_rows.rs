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
    /// using its existing owner implementation. The caller has already
    /// rejected a user method, and this entry preserves wraps and augments.
    // Cost: O(m*c + a) plus the handler, m = MRO depth, c = candidates per
    // level in the user-override check, a = arguments.
    pub(super) fn try_internal_native_owner_method(
        &mut self,
        target: &Value,
        class: &str,
        method: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if self.native_lever_a_user_override_sym(target, method) {
            return None;
        }
        // Process pipes inherit the IO::Handle protocol, but own their stream
        // state outside the file-handle table. The native owner handles the
        // inherited operations on that state.
        if class == "IO::Pipe"
            && crate::sym_in!(method, "slurp" | "slurp-rest" | "get" | "print" | "close")
        {
            return self.native_owner_call(target, method.as_str(), args.to_vec(), false);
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
