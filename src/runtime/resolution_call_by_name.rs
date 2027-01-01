//! Calling a user routine family by name from a first-class code value.

use super::*;

impl Interpreter {
    /// Calls `name` as the user routine family a code value stands for.
    ///
    /// [`Interpreter::call_function`] is the builtin funnel: its arms run a
    /// core routine (`reverse`, `sort`, ...) before any user declaration is
    /// looked at. A code value captured from a user `proto`/`multi` named like
    /// a core routine -- `&reverse` imported from P5reverse -- must reach the
    /// user family instead, so a builtin name goes to
    /// `call_function_fallback`, which ranks user candidates ahead of the
    /// native table, exactly as a direct `reverse(...)` call does.
    // Cost: O(n) beyond the dispatched routine's own cost, n = native arguments.
    pub(crate) fn call_user_family_by_name(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::call_site::{CallSite, native_sources_mask};
        let mut site = CallSite::with_static(crate::runtime::StaticCallSite {
            bare_args: std::mem::take(&mut self.dispatch.value_call_bare_args),
            ..Default::default()
        });
        // A native argument picks another candidate than a boxed one, so the
        // caches this call consults have to see it.
        site.literal_native_args = self
            .dispatch
            .pending_call_arg_sources_handle()
            .map_or(0, |sources| native_sources_mask(&sources));
        if let Some(threaded) = self.autothread_family_call_by_name(name, &args)? {
            return Ok(threaded);
        }
        if let Some(result) = self.try_family_value_call(name, &args, &site) {
            return result;
        }
        if !Self::is_builtin_function(name) && !Self::is_core_code_ref_function(name) {
            return self.call_function_at(name, args, &site);
        }
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        self.test_pending_callsite_line = callsite_line;
        self.call_function_fallback_with(name, &args, None, &site)
    }
}
