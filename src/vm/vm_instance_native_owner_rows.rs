//! Native owner rows reached from the VM's instance method carrier.

use super::*;

impl Interpreter {
    /// Reuse the opcode's native entry for argumentless built-in Iterator
    /// calls that reach the compiled resolver.
    // Cost: O(1) to select the row, plus the iterator operation.
    pub(super) fn try_internal_iterator_row(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !args.is_empty()
            || !crate::vm::vm_native_dispatch::native_iterator_row_available(target, method, args)
            || self.accessor_ref().get()
            || self.types.wrap_chains_may_reach(target)
            || crate::runtime::find_method_intercept::any_user_find_method()
        {
            return None;
        }
        self.try_native_method(target, method, args)
    }

    /// The Match rows used by internal calls, including grammar cursors.
    // Cost: row lookup, plus the Match-family check and the handler's cost.
    pub(super) fn try_internal_match_row(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table;
        // Match inherits associative capture lookup from Any. A string key
        // needs no user-key coercion before it reaches these rows.
        if crate::sym_in!(method, "AT-KEY" | "EXISTS-KEY")
            && matches!(args, [key] if key.is_str_value())
            && target.is_match_instance()
        {
            return method_table::invoke_mro_late_syms(
                self,
                &[crate::sym!("Any")],
                method,
                args,
                target,
            );
        }
        if !method_table::owner_declares_sym(crate::sym!("Match"), method) {
            return None;
        }
        let answer =
            method_table::regex_match::late_answer(self, target, method, args).or_else(|| {
                if !target.is_match_instance() {
                    return None;
                }
                method_table::invoke_owner(self, &["Match"], method.as_str(), args, || {
                    target.clone()
                })
            })?;
        Some(self.settle_native_warning(answer))
    }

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
        if method.as_str().starts_with('!')
            || crate::qualified::is_qualified(method)
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.types.has_any_wrap_chains()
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
    /// call. For a named receiver, leave calls that need the receiver place
    /// or argument containers to the writeback dispatcher.
    // Cost: O(a), a = arguments, plus any named-receiver shadow check and the row.
    pub(super) fn try_internal_shape_row(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
        target_name: Option<&str>,
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table;
        let shape = target.receiver_shape()?;
        let positional_arity = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .count();
        let row = method_table::resolve(
            method_table::Receiver::instance(shape),
            method,
            positional_arity,
        )?;
        if let Some(target_name) = target_name {
            let row = method_table::row(row);
            if row.flags.contains(method_table::RowFlags::EFFECTS)
                || !matches!(
                    row.handler,
                    method_table::Handler::Pure(_)
                        | method_table::Handler::Narrow(_)
                        | method_table::Handler::Named(_)
                )
                || args.iter().any(|arg| {
                    arg.is_proxy_value()
                        || arg.is_container_ref()
                        || arg.is_varref()
                        || arg.is_junction_value()
                        || arg.is_instance_value()
                })
            {
                return None;
            }
            match self.mut_call_skips_rows(target_name, target, method, args, false) {
                Ok(true) => return None,
                Ok(false) => {}
                Err(error) => return Some(Err(error)),
            }
        }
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
        if class == "IO::Pipe"
            && method == crate::sym!("encoding")
            && let Some(result) = self.set_pipe_encoding(target, args)
        {
            return Some(result);
        }
        let owners = self.carried_state_owners_of(target).or_else(|| {
            if target.receiver_shape().is_some() {
                return None;
            }
            let owners: &'static [&'static str] = match class {
                "IO::Special" => &["IO::Special", "Mu"],
                "Semaphore" => &["Semaphore"],
                "Thread" => &["Thread"],
                _ if self
                    .types
                    .class_mro(class)
                    .contains(&crate::sym!("IO::Path")) =>
                {
                    &["IO::Path"]
                }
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
    /// A method of one of the runtime's own Supply pipeline classes
    /// (`__SupplyDerive`, `__SupplyCollector`, ...), which its shims call by
    /// name: the class's native handler, run directly. No user code can
    /// subclass, augment or wrap these classes, so the by-name dispatcher
    /// would reach the same handler (#20195).
    // Cost: O(1) to classify, plus the handler's cost.
    pub(super) fn try_internal_pipeline_method(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !crate::sym_in!(
            class_name,
            "__ScheduledTapPump"
                | "__SupplyCollector"
                | "__SupplyQuitForwarder"
                | "__SupplyDerive"
                | "__SupplyDeriveMulti"
                | "__ChannelSupply"
                | "__PromiseSupply"
        ) || !self.is_native_method(class_name.as_str(), method.as_str())
        {
            return None;
        }
        self.native_owner_call(target, method.as_str(), args.to_vec(), false)
    }
}
