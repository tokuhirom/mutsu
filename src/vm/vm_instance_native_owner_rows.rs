//! Native owner rows reached from the VM's instance method carrier.

use super::*;

impl Interpreter {
    /// Answer an unshaped built-in instance, or an IO::Path subclass, from
    /// the same owner rows its by-name native handler uses. The caller has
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
        if target.receiver_shape().is_some()
            || self.native_lever_a_user_override_sym(target, method)
        {
            return None;
        }
        let owners: &[&str] = match class {
            "IO::Special" => &["IO::Special", "Mu"],
            "Semaphore" => &["Semaphore"],
            "Thread" => &["Thread"],
            _ if self.class_mro(class).contains(&crate::sym!("IO::Path")) => &["IO::Path"],
            _ => return None,
        };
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
