//! Native owner rows reached from the VM's instance method carrier.

use super::*;

impl Interpreter {
    /// Reach a grammar token from the compiled method tail after an ordinary
    /// method declined. A custom lookup must see the original call.
    // Cost: receiver and method guards, plus token resolution and the parse.
    pub(super) fn try_internal_grammar_token(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(class_name) = target
            .match_lazy_class_sym()
            .or_else(|| target.plain_instance_class())
        else {
            return Ok(None);
        };
        if crate::runtime::find_method_intercept::any_user_find_method()
            || self.has_any_wrap_chains()
            || args.iter().any(Value::is_junction_value)
            || self.has_user_method_of(class_name, method)
        {
            return Ok(None);
        }
        self.call_grammar_token_as_method(target, method, args)
    }

    /// A code object carries its state independently of the receiver binding.
    /// Both internal method entries can use its owner rows.
    // Cost: O(1) to check the receiver, O(a) to check a arguments, plus the row.
    pub(super) fn try_internal_code_row(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if target.is_lazy_match_value() || args.iter().any(Value::is_junction_value) {
            return None;
        }
        let setting_sub;
        let target = match target.view() {
            ValueView::Routine { .. } => {
                setting_sub = match self.setting_sub_of_handle(target.clone()) {
                    Ok(value) => value,
                    Err(error) => return Some(Err(error)),
                };
                &setting_sub
            }
            ValueView::Sub(_) if Self::routine_current_view(target).is_none() => target,
            ValueView::WeakSub(_) | ValueView::Regex(_) | ValueView::RegexWithAdverbs(..) => target,
            ValueView::Instance { class_name, .. }
                if method == crate::sym!("signature")
                    || (crate::sym_in!(class_name, "Method" | "Submethod")
                        && crate::sym_in!(method, "name" | "Str")) =>
            {
                // Other Method metadata can come from the instance's stored
                // accessors before Code's inherited rows (for example, of and
                // package).
                target
            }
            _ => return None,
        };
        if self.native_lever_a_user_override_sym(target, method) {
            return None;
        }
        let result =
            crate::builtins::method_table::code::answer(self, target, method.as_str(), args)?;
        Some(self.settle_native_warning(result))
    }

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
