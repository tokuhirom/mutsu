use super::*;

impl Interpreter {
    pub(super) fn mark_failure_handled_on_stack(stack: &mut [Value]) {
        // A lazy Match can be tested for truthiness without materializing its
        // capture map. Do not inspect it as an Instance just to determine
        // whether it is a Failure.
        // The class is read by a tag probe first: the operand is almost never
        // a Failure, and `view()` would decode whatever it is.
        // `is_some_and`: the symbol is looked up only for an Instance.
        if !stack
            .last()
            .and_then(Value::plain_instance_class)
            .is_some_and(crate::value::failure_class::is_failure_class)
        {
            return;
        }
        if let Some(ValueView::Instance {
            class_name,
            id,
            attributes,
        }) = stack.last().map(Value::view)
            && crate::value::failure_class::is_failure_class(class_name)
        {
            attributes.insert("handled".to_string(), Value::TRUE);
            crate::value::mark_failure_handled(id);
        }
    }

    /// The error `die VALUE` (or, with `is_fail`, `fail VALUE`) raises: `value`
    /// itself when it is an exception, an `X::AdHoc` around it otherwise.
    // Cost: O(m + n), m = MRO length of the value's class, n = the value's text.
    pub(crate) fn runtime_error_from_exception_value(
        &mut self,
        value: Value,
        is_fail: bool,
    ) -> RuntimeError {
        // `die $failure` re-throws the exception the Failure already carries
        // (raku: `open(...) or die $fh`), not a fresh X::AdHoc wrapping the
        // Failure itself -- which would stringify as the type repr
        // `Failure()` instead of the wrapped exception's message.
        let value = if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && crate::value::failure_class::is_failure_class(class_name)
            && let Some(exc) = attributes.as_map().get(crate::sym!("exception")).cloned()
        {
            exc
        } else {
            value
        };

        // The type object of an exception class is no exception, and rakudo's
        // message says so.
        let value = match value.view() {
            ValueView::Package(class)
                if self
                    .types
                    .class_mro(class.as_str())
                    .iter()
                    .any(|p| *p == crate::sym!("Exception")) =>
            {
                Value::str(format!(
                    "{} with undefined {}",
                    if is_fail { "Failed" } else { "Died" },
                    class.as_str()
                ))
            }
            _ => value,
        };

        // See through a `but role` mixin (`X::Foo.new but role { … }`) to the
        // wrapped instance so a mixed-in exception is still recognized as an
        // exception (and matched by `CATCH { when X::Foo }`) instead of being
        // wrapped in X::AdHoc. Walk nested mixins to the innermost instance.
        let underlying_class: Option<Symbol> = {
            let mut cur = value.clone();
            loop {
                match cur.view() {
                    ValueView::Instance { class_name, .. } => break Some(class_name),
                    ValueView::Mixin(inner, _) => cur = inner.as_ref().clone(),
                    _ => break None,
                }
            }
        };

        // Rakudo evaluates `.message` lazily: `die X::Foo.new` never runs a user
        // `method message` unless something asks for the text (a `CATCH` that
        // reads it, the top-level handler, `.message`). Running it here
        // surfaced side effects -- and crashes, when the method makes a native
        // call -- in code that only does `dies-ok { die X::Foo.new }` (#12625).
        // The exception object travels in `err.exception` and every consumer
        // asks it for the text; this string is only the fallback rendering.
        let defer_user_message =
            underlying_class.is_some_and(|cn| {
                let cn = cn.resolve();
                self.has_user_method(&cn, "message")
                    && !value.is_match_instance()
                    && (value.instance_is_exception_by_name()
                        || self.types.mro_readonly(&cn).iter().any(|p| {
                            p == "Exception" || p.starts_with("X::") || p.starts_with("CX::")
                        }))
            }) && matches!(value.view(), ValueView::Instance { .. });
        let is_exception = underlying_class.is_some_and(|class_name| {
            !value.is_match_instance()
                && (value.instance_is_exception_by_name()
                    || self
                        .types
                        .mro_readonly(&class_name.resolve())
                        .iter()
                        .any(|p| p == "Exception" || p.starts_with("X::") || p.starts_with("CX::")))
        });
        let message = if defer_user_message {
            format!(
                "Died with {}",
                underlying_class.map(|c| c.resolve()).unwrap_or_default()
            )
        } else if matches!(value.view(), ValueView::Instance { .. }) {
            // Only an exception is asked for its `message`: another object is
            // the payload of an `X::AdHoc`, whose message is its `Str`.
            let message = if is_exception {
                self.exception_message_text(&value)
            } else {
                None
            };
            message.unwrap_or_else(|| {
                // A non-exception instance, or an exception without a message,
                // may still supply its own .Str method.
                self.try_compiled_method_or_interpret(value.clone(), "Str", vec![])
                    .map(|v| v.to_string_value())
                    .unwrap_or_else(|_| value.to_string_value())
            })
        } else if matches!(value.view(), ValueView::Mixin(..)) {
            // A mixed-in exception may override `.message`/`.Str`; dispatch through
            // the mixin so the override is honored, falling back to stringification.
            self.try_compiled_method_or_interpret(value.clone(), "message", vec![])
                .or_else(|_| self.try_compiled_method_or_interpret(value.clone(), "Str", vec![]))
                .map(|v| v.to_string_value())
                .unwrap_or_else(|_| value.to_string_value())
        } else if let ValueView::Array(items, _) = value.view() {
            // Multi-arg die: concatenate .Str of each element
            let mut parts = Vec::new();
            for item in items.iter() {
                let s = if item.is_nil() || matches!(item.view(), ValueView::Package(_)) {
                    self.type_object_text(item)
                } else {
                    self.try_compiled_method_or_interpret(item.clone(), "Str", vec![])
                        .map(|v| v.to_string_value())
                        .unwrap_or_else(|_| item.to_string_value())
                };
                parts.push(s);
            }
            parts.join("")
        } else if value.is_nil() || matches!(value.view(), ValueView::Package(_)) {
            self.type_object_text(&value)
        } else {
            value.to_string_value()
        };

        let mut err = RuntimeError::new(message.to_string());
        if is_fail {
            err.control = Some(crate::value::Control::Fail);
        }
        if underlying_class.is_some() {
            if is_exception {
                // Preserve the value verbatim (including a `but role` mixin) so its
                // type still matches `when X::Foo` and any overridden `.message`
                // dispatches through the mixin.
                err.exception = Some(Box::new(value));
            } else {
                // Non-exception instance: wrap in X::AdHoc with payload
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("payload".to_string(), value);
                attrs.insert("message".to_string(), Value::str(message));
                err.exception = Some(Box::new(Value::make_instance(
                    crate::sym!("X::AdHoc"),
                    attrs,
                )));
            }
        } else {
            // Non-instance value (Str, Int, etc.): wrap in X::AdHoc with payload
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("payload".to_string(), value);
            attrs.insert("message".to_string(), Value::str(message));
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::AdHoc"),
                attrs,
            )));
        }
        err
    }

    /// The `.Str` of a type object or `Nil` in an exception's message: empty,
    /// unless its class has a `Str` of its own.
    // Cost: O(m), m = MRO length, plus the user's method.
    pub(crate) fn type_object_text(&mut self, value: &Value) -> String {
        match value.view() {
            ValueView::Package(class) if self.has_user_method(class.as_str(), "Str") => self
                .try_compiled_method_or_interpret(value.clone(), "Str", vec![])
                .map(|v| v.to_string_value())
                .unwrap_or_default(),
            _ => String::new(),
        }
    }

    /// Execute the op at `ip`, for a loop that runs ops in sequence: an arm
    /// may answer a run of ops starting at `ip` and leave `ip` after the run
    /// (`vm_istype_branch.rs`). A caller that must run exactly one op uses
    /// [`Self::exec_one_single`].
    ///
    /// `_polls` is the entry of the loop that runs `code`: only
    /// `DispatchPolls::enter(code)` builds one, so no op runs in a loop that
    /// did not report its code (ADR-18012 S1's code watch). `exec_one` and
    /// [`Self::exec_one_single`] are the only callers of the per-op dispatch.
    // Cost: O(1) wrapper around `exec_one_dispatch` (a pending-where probe); the error
    // path attaches a backtrace, O(s), s = routine-stack depth.
    pub(crate) fn exec_one(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
        _polls: crate::vm::vm_poll::DispatchPolls,
    ) -> Result<(), RuntimeError> {
        let at = *ip;
        let result = self.exec_one_dispatch(code, ip, compiled_fns);
        // `finish_op_result` returns an `Ok` unchanged, and moving the (large)
        // `Result` through its by-value parameter and back was ~36
        // instructions per executed op (#12151). The success path decides it
        // here and moves nothing.
        if result.is_ok() {
            return Ok(());
        }
        self.exec_one_failed(code, at, ip, result)
    }

    /// [`Self::exec_one`] for a caller that runs exactly the op at `ip`: a
    /// JIT shim (`step`, `step_run`), whose generated code goes on to the op
    /// after it, and a lexical-import prefix that runs the op it guards. An
    /// interpreter loop may let one op's arm answer a run of the ops after it
    /// (`vm_istype_branch.rs`); these callers must not, so here every arm
    /// runs its own op only and leaves `ip` where that op does.
    // Cost: as [`Self::exec_one`].
    #[inline(always)]
    pub(crate) fn exec_one_single(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
        _polls: crate::vm::vm_poll::DispatchPolls,
    ) -> Result<(), RuntimeError> {
        let at = *ip;
        // The arms that look ahead, told not to. Every other arm runs its own
        // op only; with the per-op diagnostics on, an arm declines by itself
        // and the diagnosed path below runs it.
        let result = match &code.ops[*ip] {
            OpCode::NqpIsTypeC(site) if crate::vm::vm_op_diag::per_op_diagnostics_known_off() => {
                crate::alloc_scope_dyn!(crate::alloc_stats::opcode_label(&code.ops[*ip]));
                // As `exec_one_front` does for every op.
                self.current_code = code as *const CompiledCode as usize;
                self.exec_nqp_istype_c_at(code, site, ip, false)
            }
            OpCode::GetLexFree { .. } if crate::vm::vm_op_diag::per_op_diagnostics_known_off() => {
                crate::alloc_scope_dyn!(crate::alloc_stats::opcode_label(&code.ops[*ip]));
                self.current_code = code as *const CompiledCode as usize;
                self.exec_get_lex_free_at(code, ip, false)
            }
            _ => self.exec_one_dispatch(code, ip, compiled_fns),
        };
        if result.is_ok() {
            return Ok(());
        }
        self.exec_one_failed(code, at, ip, result)
    }

    /// The not-`Ok` tail of [`Self::exec_one`], kept out of line so the
    /// per-op wrapper stays a probe and a return (#14287: inlining it cost
    /// ~9% of `bench-mandelbrot`).
    // Cost: as [`Self::finish_op_result`], plus O(h) for the handlers offered
    // a resumable exception ([`Self::resume_op_raise`]).
    #[cold]
    #[inline(never)]
    pub(crate) fn exec_one_failed(
        &mut self,
        code: &CompiledCode,
        at: usize,
        ip: &mut usize,
        result: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        match self.finish_op_result(code, *ip, result) {
            // Only an op that raised without moving `ip` resumes in place;
            // a control-flow signal may leave `ip` anywhere, even past the end.
            Err(err)
                if *ip == at
                    && crate::vm::vm_resume_op_raise::op_raise_resumes_in_place(
                        code,
                        &code.ops[at],
                    ) =>
            {
                let raised_at = *ip;
                self.resume_op_raise(code, ip, err)?;
                self.suspend_after_region(code, raised_at, ip)
            }
            result => result,
        }
    }

    /// What [`Self::exec_one`] does with an instruction's result, for a JIT
    /// shim that runs the instruction's handler directly (`check_read_only`):
    /// a backtrace located at `ip` on a genuine runtime error.
    // Cost: O(1) on success; the error path attaches a backtrace, O(s),
    // s = routine-stack depth.
    pub(crate) fn finish_op_result(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        mut result: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        // Only genuine runtime errors get a backtrace here: control-flow
        // signals (return/next/warn/fail/...) and parse errors (which carry
        // their own line/column and render as ===SORRY!===) are excluded.
        // The innermost exec_one frame observes the error first, while the
        // routine stack is still intact; outer frames see backtrace()
        // already set and skip. die/throw attach theirs at the throw site.
        if let Err(ref mut e) = result
            // A control signal nothing can consume (`next` with no loop, `take`
            // with no gather) is an error in all but its routing flag, so it
            // gets the same backtrace an ordinary runtime error does — rakudo
            // reports the frames for those too.
            && (e.control.is_none() || e.is_illegal_control())
            && !e.has_backtrace()
            && !e.code().is_some_and(|c| c.is_parse())
        {
            // Most opcodes do not refresh the observable source line on the
            // successful path. An error can still arise from any of them, so
            // locate the failing instruction before capturing its backtrace.
            self.sync_source_line(code, ip);
            self.attach_backtrace_to_error(e);
        }
        result
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_00(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // ADR-0110 §3.3: a statically resolved call into a typed routine.
            // First arm because it is the whole of a hot call site.
            // Cost: O(a), a = arguments bound into the statically linked TRIR frame (the
            // callee body is its own cost); the by-name fallback also clones the call site, O(a).
            OpCode::CallTrir { site: site_idx, .. } => {
                let site = &code.trir_call_sites[*site_idx as usize];
                let ran = (|| -> Result<Value, RuntimeError> {
                    Ok(match self.exec_call_trir_site(site, compiled_fns, code) {
                        Some(r) => r?,
                        None => {
                            // A refused argument is reported at this line.
                            self.sync_source_line(code, *ip);
                            let site = code.trir_call_sites[*site_idx as usize].clone();
                            match self.exec_call_trir_fallback_frame_lexical(
                                code,
                                &site,
                                compiled_fns,
                            )? {
                                Some(v) => v,
                                None => self.exec_call_trir_fallback(&site, code, compiled_fns)?,
                            }
                        }
                    })
                })();
                // Same resume point as `CallFunc`: an exception raised by the
                // call (a parameter-binding failure) can be `.resume`d after it.
                let result = match ran {
                    Ok(v) => v,
                    Err(e) => {
                        self.record_call_resume_point(code, *ip, &e);
                        return Err(e);
                    }
                };
                self.stack.push(result);
                *ip += 1;
            }
            // -- Constants (`LoadConst` is answered by `exec_one_front`) --
            // Cost: O(c + p), c = captured names, p = declaring package length;
            // O(1) for a literal with no embedded code or captures.
            // What the pattern text says is settled once per chunk
            // (`regex_literal_facts`).
            OpCode::LoadRegexClosure {
                const_idx,
                topic,
                captures,
            } => {
                let facts =
                    crate::vm::vm_regex_literal_facts::regex_literal_facts(code, *const_idx);
                let v = self.capture_regex_closure(
                    code,
                    &code.constants[*const_idx as usize],
                    *topic,
                    captures,
                    facts,
                );
                self.stack.push(v);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LoadNil => {
                self.stack.push(Value::NIL);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LoadTrue => {
                self.stack.push(Value::TRUE);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LoadFalse => {
                self.stack.push(Value::FALSE);
                *ip += 1;
            }
            // Cost: O(1) (the `RegexAdverbs` payload's fields are shared handles).
            OpCode::PatchRegexAdverbPos => {
                let pos_val = self.stack.pop().unwrap_or(Value::NIL);
                let regex_val = self.stack.pop().unwrap_or(Value::NIL);
                let pos = pos_val
                    .as_int()
                    .map(|_| crate::builtins::grapheme_index::search_start(&pos_val));
                self.stack.push(regex_val.with_regex_pos_value(pos));
                *ip += 1;
            }
            // Cost: O(1) (as PatchRegexAdverbPos).
            OpCode::PatchRegexAdverbContinue => {
                let pos_val = self.stack.pop().unwrap_or(Value::NIL);
                let regex_val = self.stack.pop().unwrap_or(Value::NIL);
                let pos = pos_val
                    .as_int()
                    .map(|_| crate::builtins::grapheme_index::search_start(&pos_val));
                self.stack.push(regex_val.with_regex_continue_value(pos));
                *ip += 1;
            }
            // Cost: O(1) (as PatchRegexAdverbPos).
            OpCode::PatchRegexAdverbNth => {
                let nth = self.stack.pop().unwrap_or(Value::NIL);
                let regex_val = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.push(regex_val.with_regex_nth_value(nth));
                *ip += 1;
            }
            // Cost: O(1) (as PatchRegexAdverbPos).
            OpCode::PatchRegexAdverbX => {
                let repeat = self.stack.pop().unwrap_or(Value::NIL);
                let regex_val = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.push(regex_val.with_regex_repeat_value(repeat));
                *ip += 1;
            }

            // -- Variables --
            // Cost: O(1) upvalue slot read; the by-name env fallback is O(d), d = env tiers.
            OpCode::GetUpvalue { index, name_idx } => {
                self.exec_get_upvalue_op(code, *index, *name_idx, ip)?;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_01(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(d), one env probe for `self`.
            OpCode::GetSelfOrNoSelf(name_idx) => {
                // Load `self` for a `$.attr` accessor from the captured env.
                if let Some(self_val) = self.get_env_self() {
                    self.stack.push(self_val);
                    *ip += 1;
                } else {
                    // No enclosing method/submethod: X::Syntax::NoSelf.
                    let variable =
                        crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                    let message =
                        format!("Variable {} used where no 'self' is available", variable);
                    let mut err = RuntimeError::new(message.clone());
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("variable".to_string(), Value::str(variable));
                    attrs.insert("message".to_string(), Value::str(message));
                    err.exception = Some(Box::new(Value::make_instance(
                        crate::sym!("X::Syntax::NoSelf"),
                        attrs,
                    )));
                    return Err(err);
                }
            }
            // Cost: O(d) env probe; O(e) when the name holds a Hash (a pair list is built),
            // e = entries.
            OpCode::GetArrayVar(name_idx) => self.exec_get_array_var_op(code, *name_idx, ip)?,
            // Cost: O(d) env probe, or O(p + r) for `%?RESOURCES` where p is
            // source-path depth and r is the distribution's resource count.
            OpCode::GetHashVar(name_idx) => self.exec_get_hash_var_op(code, *name_idx, ip)?,
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_02(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(1) on a type-object memo hit (ADR-0121 D3); otherwise O(p*|name|),
            // p = packages on the bare-name search path (each probe formats a qualified key);
            // independent of the registry size (measured).
            OpCode::GetBareWord(name_idx, _) => {
                // A bare word may resolve to a zero-arg routine call, whose
                // frame records this line as its call-site. A callsite line
                // left pending by an earlier call must not override it.
                self.sync_source_line(code, *ip);
                self.test_pending_callsite_line = None;
                self.exec_get_bare_word_op(code, *name_idx, compiled_fns)?;
                // Slice F: a bareword that resolved to a qualified/`our` sub call
                // (`M::foo`) may have recorded captured-outer writes; drain them
                // through to this caller frame's local slots.
                self.apply_pending_rw_writeback(code);
                *ip += 1;
            }
            // Cost: O(d), d = env tiers walked by the two read-only probes.
            OpCode::VarHasContainer(name_idx) => {
                let has_container =
                    self.var_has_container(crate::vm::vm_value_helpers::const_str(code, *name_idx));
                self.stack.push(Value::truth(has_container));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::IsSlip => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let is_slip = super::vm_spec_exec_guard::holds_slip(&value);
                self.stack.push(Value::truth(is_slip));
                *ip += 1;
            }
            // Cost: O(d) on a live capture, d = env tiers walked (two probes);
            // otherwise the `GetBareWord` resolution.
            OpCode::GetTypeCapture(name_idx) => {
                if !self.exec_get_type_capture_op(code, *name_idx) {
                    self.sync_source_line(code, *ip);
                    self.test_pending_callsite_line = None;
                    self.exec_get_bare_word_op(code, *name_idx, compiled_fns)?;
                    self.apply_pending_rw_writeback(code);
                }
                *ip += 1;
            }
            // Cost: O(p*|name|), p = packages on the bare-name search path (the
            // `GetBareWord` resolution without its type-object memo or its
            // `env[name]` read); independent of the registry size.
            OpCode::GetBareWordOverScalar(name_idx, _) => {
                self.sync_source_line(code, *ip);
                self.test_pending_callsite_line = None;
                self.exec_get_bare_word_over_scalar_op(code, *name_idx, compiled_fns)?;
                self.apply_pending_rw_writeback(code);
                *ip += 1;
            }
            // Cost: O(1) -- one set probe and one env lookup; the call it falls
            // through to is costed by its own op.
            OpCode::GetExportTermOrJump { name_idx, end } => {
                if let Some(value) = self
                    .export_installed_term(crate::vm::vm_value_helpers::const_str(code, *name_idx))
                {
                    self.stack.push(value);
                    *ip = *end as usize;
                } else {
                    *ip += 1;
                }
            }
            // Cost: O(1).
            OpCode::GetShadowableTerm {
                name_idx,
                fallback_idx,
            } => {
                let value = self
                    .export_installed_term(crate::vm::vm_value_helpers::const_str(code, *name_idx))
                    .unwrap_or_else(|| code.constants[*fallback_idx as usize].clone());
                self.stack.push(value);
                *ip += 1;
            }
            // Cost: a named package's `Pkg::` is O(k + t), k = interned names under the
            // package (the package index), t = registered types, plus each routine member's code
            // value; `GLOBAL::`/`OUTER::`/`MY::`/`DYNAMIC::` are O(v), v = entries of the whole
            // env (plus `our_vars` for GLOBAL). Every read builds a fresh stash map (see
            // exec_get_pseudo_stash_op); a one-key read compiles to GetPseudoStashKeyed instead.
            // Rakudo: O(1) -- see #9171.
            OpCode::GetPseudoStash(name_idx) => {
                self.exec_get_pseudo_stash_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(k), k = interned qualified names ending in the key's bare name, for a
            // sigiled key of an ordinary package, O(1) for a `$`/`@`/`%` key of GLOBAL::; any
            // other key or stash is built whole as GetPseudoStash, O(v), v = env entries
            // (-- see #9171); plus the one-key Index.
            // Rakudo: O(1).
            OpCode::GetPseudoStashKeyed(name_idx) => {
                self.exec_get_pseudo_stash_keyed_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(k), k = the names the key asks for; with one to add also O(v), v = the
            // entries of the stash. Rakudo: O(k).
            OpCode::CompletePseudoStash(name_idx) => {
                self.exec_complete_pseudo_stash_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(s + v + r), s = compiler-selected lexicals, v = env overlay entries
            // (scanned for package aliases), r = registered routines at a unit/routine
            // root (a nested block reads only its own imports). Rakudo's MY:: measured
            // the same order.
            OpCode::GetLexicalStash { spec_idx, routines } => {
                self.exec_get_lexical_stash_op(code, *spec_idx, *routines);
                *ip += 1;
            }
            // Cost: O(1) (one registry probe).
            OpCode::RoleGroupToCandidate => {
                self.exec_role_group_to_candidate_op();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PushLastRegisteredClass => {
                self.exec_push_last_registered_class_op();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PushLastRegisteredRole => {
                self.exec_push_last_registered_role_op();
                *ip += 1;
            }
            // Cost: O(1) (`our_vars` hash probe; O(d) env fallback).
            OpCode::GetOurVar(name_idx) => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                let val = self
                    .get_our_var(name)
                    .or_else(|| self.get_env_with_main_alias(name))
                    .unwrap_or_else(|| {
                        // A never-stored `our` variable falls back to its
                        // sigil's empty container, not `Nil`. A bare container
                        // declaration (`our @a;` / `our %h;`) compiles to this
                        // opcode so that an EARLIER write — a `BEGIN` phaser
                        // body runs before the declaration statement does —
                        // is preserved rather than reset (#7953); on the very
                        // first declaration there is nothing stored yet and
                        // the declaration must still install an empty
                        // container of the right type.
                        match name.chars().next() {
                            Some('@') => Value::array(Vec::new()),
                            Some('%') => Value::hash(crate::value::HashData::default()),
                            // `our &f;` is the package's routine, if it has one.
                            Some('&') => match self.resolve_code_var(&name[1..]) {
                                code if code.is_nil() => Value::package(crate::sym!("Callable")),
                                code => code,
                            },
                            // A scalar's package-qualified storage key drops
                            // its sigil (`Foo::x`), so any other spelling is
                            // a scalar: bare `our $x;` holds the `Any` type
                            // object, not `Nil` (#10393).
                            _ => Value::package(crate::symbol::wk::any()),
                        }
                    });
                // Auto-deref ContainerRef for stack use (ContainerRef axis of
                // the decont family — mirrors GetGlobal). `our_vars` can now
                // hold a `ContainerRef` cell for a plain scalar `our`
                // (`OpCode::DeclareOurScalar`); without this, an `our`
                // REDECLARATION with no initializer (`our $foo;` after `our
                // $foo = 3`, e.g. roast S04-declarations/our.t) — which reads
                // via GetOurVar and re-stores what it read — would push the
                // raw cell and re-store IT INTO ITSELF, making the cell hold a
                // `ContainerRef` pointing at itself: any later deref of that
                // cell locks its own Mutex twice on the same thread and hangs
                // forever.
                let val = val.into_deref();
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(d), one env membership probe plus two hash-set probes.
            OpCode::CheckDynamicVarDeclared(name_idx) => {
                // A genuine assignment to a dynamic variable (`$*x = ...`) that is
                // not present in the dynamic scope throws X::Dynamic::NotFound
                // (Raku semantics — a dynamic var must be declared with `my $*x`
                // first). Built-in dynamic vars (`$*OUT`, `$*CWD`, ...) are seeded
                // into env and a caller's `my $*x` propagates into the callee env,
                // so this only fires for a never-declared dynamic variable.
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                // The mark `is_var_dynamic` reads outlives the scope of the
                // declaration, so it says nothing here: ask the stores a read
                // asks (`get_global_chain_value`).
                //
                // A LAZY builtin dynamic (`$*TOLERANCE`, `$*RAT-OVERFLOW`, ...) is
                // "declared" by the setting exactly like an eagerly-seeded one, but
                // `lazy_magic_dynamic_var` only materializes it on a READ miss
                // (`Interpreter::get_env_with_main_alias_inner`) — it is never
                // written into `env`/`process_dynamics` just by being read, so a
                // bare `$*TOLERANCE = 0` (no prior `my`) tripped this guard despite
                // being exactly the documented usage. `is_builtin_dynamic_var` is
                // the same whitelist the read-side `GetGlobal` fallback and the
                // compiler's `X::Dynamic::Postdeclaration` check already exempt.
                self.bring_in_global_dynamic(name);
                if !self.env().contains_key(name)
                    && !self.lexicals.process_dynamics_contains(name)
                    && !runtime::utils::is_builtin_dynamic_var(name)
                    && self
                        .get_env_with_main_alias_sym(name, code.const_sym(*name_idx))
                        .is_none()
                    && self
                        .package_chain_var_fallback(code.const_sym(*name_idx))
                        .is_none()
                    && self.module_scope_lexical(name).is_none()
                {
                    let display = if name.starts_with(['@', '%', '&']) {
                        name.to_string()
                    } else {
                        format!("${}", name)
                    };
                    // One that `$*PROMISE` brings along is there: the store
                    // that follows writes it (`exec_on_promise_dynamic`).
                    if self.promise_dynamic(&display).is_none() {
                        return Err(runtime::utils::dynamic_not_found_error(&display));
                    }
                }
                *ip += 1;
            }
            // Cost: O(1) amortized, one env insert under the pre-interned temp name.
            OpCode::SetCallTemp(name_idx) => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.env_mut().insert_sym(code.const_sym(*name_idx), val);
                *ip += 1;
            }
            // Cost: O(1) amortized, one env lookup under the pre-interned temp name.
            OpCode::GetCallTempRaw(name_idx) => {
                let val = self
                    .env()
                    .get_sym(code.const_sym(*name_idx))
                    .cloned()
                    .unwrap_or(Value::NIL);
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(n) + O(a) per store, n = a qualified package name's
            // length (0 for other names), a = aliases recorded for this variable (the
            // reverse-alias propagation probes each candidate from
            // `sigilless_alias_index`; 0 in a program that never binds one); plus O(e)
            // when an `@`/`%` target copies its container. `SetUpvalue`'s
            // cell store is O(1).
            OpCode::SetGlobalRaw { name_idx, .. }
            | OpCode::SetGlobal(name_idx, _)
            | OpCode::SetUpvalue { name_idx, .. } => {
                self.settle_resumed_error();
                if matches!(code.ops[*ip], OpCode::SetGlobal(..))
                    && let Some(done) =
                        self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                // A captured scalar's store through its cell (ADR-18244 stage
                // B); anything that lane declines is the by-name store below.
                if let OpCode::SetUpvalue { index, .. } = code.ops[*ip]
                    && self.exec_set_upvalue_cell_store(code, index, *name_idx)?
                {
                    *ip += 1;
                    return Ok(());
                }
                // A routine-nested sub's `$x = <scalar>` to a variable of its
                // declaring routine, see `vm_lexsub_free_store`.
                if matches!(code.ops[*ip], OpCode::SetGlobal(..))
                    && self.exec_lexsub_free_store(code, *name_idx, false)?
                {
                    *ip += 1;
                    return Ok(());
                }
                // `@!x = <list>` of an untyped attribute, see
                // `vm_attr_array_store_lane`.
                if matches!(code.ops[*ip], OpCode::SetGlobal(..))
                    && self.exec_set_global_attr_array_fast(code, *name_idx, false)?
                {
                    *ip += 1;
                    return Ok(());
                }
                let (raw_mode, constant_decl) = match code.ops[*ip] {
                    OpCode::SetGlobalRaw { constant, .. } => (true, constant),
                    _ => (false, false),
                };
                let is_bind_ctx = self.bind_context().get();
                let is_rebind = self.rebind_context().get();
                self.bind_context().set(false);
                // A type-named trait's `StashVarDeclInit` mark belongs to this
                // store alone.
                let trait_init = self.trait_init_context().get();
                self.trait_init_context().set(false);
                // Consume the scalar-bind marker here too: a topic bind
                // (`$_ := $d`) compiles MarkScalarBindContext + SetGlobal, so
                // without this the flag leaks into the NEXT SetLocal (e.g. a
                // following `my $a = 0`), which would spuriously treat it as a
                // value-bind and mark it readonly.
                let was_scalar_bind = self.scalar_bind_context().get();
                self.scalar_bind_context().set(false);
                // A sigilless-target bind (`-> \v` loop-param bind stmts):
                // skip itemization only, no other bind semantics.
                let was_param_raw_bind = self.param_raw_bind_context().get();
                self.param_raw_bind_context().set(false);
                // Slice 2a: `our $n = @z` / a global scalar target reaches SetGlobal,
                // not SetLocal/AssignExpr. Consume the array-share flag here (the
                // global copies for now — reference sharing for globals is Slice 2d)
                // so it cannot leak into the next SetLocal.
                self.array_share_context().set(false);
                self.array_share_source().set(None);
                // Only clear rebind_context if this is actually a binding operation
                if is_rebind {
                    self.rebind_context().set(false);
                    crate::runtime::note_rebound_scalar(code.const_sym(*name_idx));
                }
                let name_str = match code.constants[*name_idx as usize].as_str() {
                    Some(s) => s,
                    None => unreachable!("SetGlobal name must be a string constant"),
                };
                if matches!(name_str.as_bytes(), [b'@' | b'%' | b'&', b'!', _, ..]) {
                    self.refuse_private_attr_of_type_object(name_str, is_bind_ctx || is_rebind)?;
                }
                // `&!f = ...`: the private code attribute of `self`, stored in
                // its own slot so a same-named `$!f` is not overwritten
                // (#17272).
                if name_str.starts_with("&!")
                    && !is_bind_ctx
                    && !is_rebind
                    && Self::attr_twigil_base(name_str).is_some()
                    && let Some(val) = self.stack.pop()
                {
                    self.write_self_attr_cell(name_str, val.into_descalarized());
                    *ip += 1;
                    return Ok(());
                }
                self.record_foreign_dynamic_write(code, code.const_sym(*name_idx));
                // `$_ = (1, 2)`: a topic that holds a Scalar is assigned as one,
                // so the list is itemized there (`$_.raku` is `$(1, 2)`). A
                // topic aliasing a whole container (`given @a`) is left to the
                // write-back, as `itemize_scalar_assign_result` leaves it
                // (#20034).
                if name_str == "_"
                    && !is_bind_ctx
                    && !is_rebind
                    && !was_scalar_bind
                    && !was_param_raw_bind
                    && !raw_mode
                    && self
                        .get_env_with_main_alias("_")
                        .is_none_or(|current| crate::vm::vm_run_loop::topic_holds_scalar(&current))
                    && let Some(top) = self.stack.pop()
                {
                    self.stack.push(Self::itemize_scalar_store_value(top));
                }
                // An `EVAL`'s store into a caller's `my &h` outlives the EVAL.
                if name_str.starts_with('&') {
                    crate::runtime::registration_sub::note_eval_outer_amp_write(name_str);
                }
                // ADR-0058: assigning a Seq to an `@`/`%` target reifies it
                // (raku list semantics) -- the same rule `exec_set_local_op_inner`
                // applies. An anonymous `my @ = EXPR` inside a nested block
                // compiles to SetGlobal, not SetLocal, so without this a
                // deferred `.map` initializer stored an empty array.
                if !is_bind_ctx
                    && !is_rebind
                    && let Some(sigil @ ('@' | '%')) = name_str.chars().next()
                {
                    self.own_stack_top_seq_for_store(sigil)?;
                    self.hint_stack_top_seq_copied(sigil);
                }
                if !is_bind_ctx
                    && !is_rebind
                    && (name_str.starts_with('@') || name_str.starts_with('%'))
                    && let Some(top) = self.stack.last().cloned()
                {
                    self.reify_map_grep_seq(&top)?;
                    // A plain gather too (ADR-11678): `@!crange = gather {...}`.
                    self.reify_gather_seq(&top)?;
                }
                // A lazy list stored into an `@` global (`our @A = 0, 1, {...}
                // ... *`) is that array's list: flag it so a later sink of the
                // declaration's value (a module body's last statement) does not
                // drain it (#17035), exactly as the local slot's copy is.
                if !is_bind_ctx
                    && !is_rebind
                    && name_str.starts_with('@')
                    && let Some(top) = self.stack.last().cloned()
                    && let ValueView::LazyList(list) = top.view()
                    && !list.is_itemized()
                    && !list.is_cached_no_sink()
                    // Only a list the array keeps lazy becomes its tail; any other
                    // is stored eagerly by the assignment itself (ADR-19760).
                    && list.preserve_lazy_on_array_assign()
                {
                    let flagged = self.lazy_array_value(&list, name_str);
                    if let Some(slot) = self.stack.last_mut() {
                        *slot = flagged;
                    }
                }
                // `@GLOBAL::u = 1, 2` on a slot no `our` declared is an item
                // assignment into rakudo's auto-created Scalar (#11000).
                if !is_bind_ctx
                    && !is_rebind
                    && !raw_mode
                    && self.package_container_item_assign(code, code.const_sym(*name_idx))?
                {
                    *ip += 1;
                    return Ok(());
                }
                // Fast path for the anonymous state scalar (`$` and `$.` desugaring).
                // `__ANON_STATE#` is a synthetic internal name that can never be a
                // private attribute, package/class, sigilless-bound alias, or strict-
                // undeclared symbol, so the heavy general store path below (including
                // the O(env) reverse-alias scan, shared-var sync, and our-var store)
                // is unnecessary. This is extremely hot in tight loops assigning to `$`.
                // The remaining special cases (typed/readonly anon scalar, fatal-mode
                // Failure explosion, `:=` container write-through, capture RHS) are
                // excluded by the guards and fall through to the general path.
                // ADR-0042 slice 1: route the constraint check through
                // `element_constraint_for` (container-embedded metadata
                // first, name-keyed map as fallback) like the other mutation
                // chokepoints in this ADR's table, for mechanical
                // consistency. `__ANON_STATE#` is always a scalar, so this
                // falls straight through to the name-keyed lookup — the
                // scalar cell-carried `of` is ADR-0042 slice 2. The name
                // comparison stays first so a non-`__ANON_STATE#` SetGlobal
                // (the overwhelming majority) never pays the env lookup.
                if name_str == "__ANON_STATE#"
                    && !raw_mode
                    && !is_rebind
                    && !self.module.lexical_fatal_mode
                    && {
                        let anon_state_val =
                            self.env().get(name_str).cloned().unwrap_or(Value::NIL);
                        self.element_constraint_for(name_str, &anon_state_val)
                            .is_none()
                    }
                    && !self.lexicals.is_readonly(name_str)
                    // A `VarRef` RHS (a `:=` bind of `$` to a variable) must reach
                    // the general path, which is where the wrapper is unwrapped and
                    // its `bind_source` recorded; storing the wrapper itself into the
                    // env slot would corrupt `$`. It used to be caught by the
                    // `Capture` arm here, back when a varref *was* a `Capture`.
                    && !matches!(
                        self.stack.last().map(Value::view),
                        Some(ValueView::Capture { .. } | ValueView::VarRef { .. })
                    )
                    && !matches!(
                        self.env().get(name_str).map(Value::view),
                        Some(ValueView::ContainerRef(_))
                    )
                {
                    let val = self.stack.pop().unwrap_or(Value::NIL);
                    // Preserve `$` state persistence across closure calls.
                    self.sync_anon_state_value("__ANON_STATE#", &val);
                    let sym = crate::sym!("__ANON_STATE#");
                    if let Some(slot) = self.env_mut().get_mut_sym(sym) {
                        *slot = val;
                    } else {
                        self.env_mut().insert_sym(sym, val);
                    }
                    *ip += 1;
                    return Ok(());
                }
                // `@GLOBAL::d = ...` / `%OUR::e = ...` on a container a bare
                // `our @d` / `our %e` declared stores into THAT container (its
                // `our_vars` key is the bare spelling), instead of minting a
                // second one under the qualified key that `@d` never sees (#11031).
                let mut name = self.package_container_store_name(code.const_sym(*name_idx));
                if !is_bind_ctx
                    && !is_rebind
                    && let Some(bare) = self.pseudo_package_scalar_store_name(&name)
                {
                    name = bare;
                }
                // A qualified variable of a package not merged here stores
                // into its own, autovivified store (#13942).
                if let Some(key) = self
                    .unmerged_package_var_key(code.const_sym(*name_idx))
                    .or_else(|| self.nested_package_var_key(code.const_sym(*name_idx)))
                {
                    name = key.as_str().to_string();
                }
                // Outer-lexical write fallback (symmetric with the GetGlobal read
                // fallback above): the compiler auto-qualifies a bare free variable
                // with the current package (`$x` inside `grammar G { ... }` compiles
                // to `SetGlobal("G::x")`). When that qualified name is NOT a real
                // package/`our` variable but the BARE name IS a captured lexical in
                // env (an outer `my $x` the block closes over — e.g. an embedded
                // `regex TOP { x { $x = 42 } }` mutating a top-level lexical),
                // redirect the write to the bare lexical so the outer variable is
                // updated in place instead of stranding a stray `G::x` package var.
                // Confined to embedded regex code blocks so ordinary `our`/
                // package-qualified writes are never redirected.
                //
                // A class/role body statement takes the same redirect when the
                // bare name holds a shared `ContainerRef` cell (#11086):
                // `class F { $z = 4 }` compiles to `SetGlobal("F::z")`, and a
                // write to `F::z` would leave the outer `$z`'s cell — which a
                // method of another class captured — at its old value, and the
                // class-body copy-back would then replace the cell in env with
                // the plain value, severing the capture. Redirected, the store
                // reaches the generic cell write-through below. Gated on the
                // cell so a bare name that is not a shared container keeps the
                // old qualified store, and on a class/role body being walked
                // (`nested_capture_owners`) so a routine's explicit `$Pkg::x`
                // store is never redirected.
                if !is_rebind
                    && (self.regex_state.in_regex_code_block
                        || (!self.lexicals.nested_capture_owners.is_empty()
                            && !is_bind_ctx
                            && !raw_mode
                            && !self.vardecl_context().get()))
                    && let name_sym = Symbol::intern(&name)
                    && let Some(split) = crate::qualified::split_qualified_var(name_sym)
                {
                    // An optional leading sigil, then `Qualifier::tail`.
                    if !split.pkg.is_empty() && !split.bare.is_empty() {
                        let cur = self.current_package_sym();
                        // The bare name keeps the sigil: `$F::z` -> `$z`.
                        let bare = crate::qualified::unqualified_part(name_sym)
                            .as_str()
                            .to_string();
                        if !crate::qualified::is_global_package(cur)
                            && split.pkg == cur.as_str()
                            && !self.has_our_var(&name)
                            && !self.env().contains_key(&name)
                            // The declaration of the class's own `our @v`.
                            && !code.our_locals.iter().any(|(_, ours)| *ours == name)
                            && (if self.regex_state.in_regex_code_block {
                                self.env().contains_key(&bare)
                            } else {
                                matches!(
                                    self.env().get(&bare).map(Value::view),
                                    Some(ValueView::ContainerRef(_))
                                )
                            })
                        {
                            name = bare;
                        }
                    }
                }
                // A sigil-less write the compiler could not resolve to a binding
                // it knows (`EVAL 'b = 3'`) is emitted against the TERM key
                // (#9962): it is an in-scope constant's binding when there is
                // one — whose readonly mark then refuses the write — and the
                // plain sigil-less name (an outer `my \x`) otherwise.
                if !raw_mode
                    && let Some(spelled) = crate::runtime::term_names::term_spelling(&name)
                    && (self
                        .free_scalar_binding(&name, crate::symbol::Symbol::intern(&name))
                        .is_none()
                        // A type name keeps meaning the type here, exactly as
                        // it does for a run-time bareword read.
                        || self.has_type_direct(spelled)
                        || Self::is_builtin_type(spelled))
                {
                    name = spelled.to_string();
                }
                // Interned once: the typed-lexical probes below run several
                // times per store and each `&str` probe re-hashed the name.
                let name_sym = if name == name_str {
                    code.const_sym(*name_idx)
                } else {
                    crate::symbol::Symbol::intern(&name)
                };
                // An `@!x` / `%!x` store has no local slot; the chunk caches
                // where the attribute lives per `SetGlobal` operand. Only the
                // spelling the operand names is cached. A plain `=` resolves
                // the attribute's cell and declared type once for the helpers
                // below.
                let attr_site =
                    if crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(&name)
                        && name == name_str
                    {
                        let site = code.global_attr_site(*name_idx);
                        Some(if is_bind_ctx || is_rebind || raw_mode {
                            GlobalAttrSite::bare(code, site)
                        } else {
                            self.prefetch_global_attr_site(code, site, &name, name_sym)
                        })
                    } else {
                        None
                    };
                // A rebind of a captured lexical that the declaring frame gave a
                // binding cell (#9307): note the cell before the store replaces
                // the env entry, so the new binding can be seated inside it.
                let binding_cell = if is_rebind && !self.vardecl_context().get() {
                    self.env()
                        .get_sym(name_sym)
                        .and_then(Self::binding_cell_of)
                        .or_else(|| self.eval_caller_rebind_cell(code, name_sym))
                } else {
                    None
                };
                // A `%h = ...` / `@a = ...` where the env slot holds a *tied*
                // instance (`my %h is Foo` closed over into a block, so the store
                // reaches SetGlobal instead of a local slot) must route through the
                // class's STORE, exactly like the local-slot path. Statement context
                // — `maybe_tied_store_reassign_named` leaves the bound instance on
                // the stack, so discard it after routing.
                // A sigilless name bound to an object with a user `STORE`
                // (`CheckReadOnly` marked it) takes the same route (#9551).
                let sigilless_store = self.sigilless_store_context().get();
                if (sigilless_store
                    || (!raw_mode
                        && !is_bind_ctx
                        && !is_rebind
                        && (name.starts_with('%') || name.starts_with('@'))))
                    && self
                        .maybe_tied_store_reassign_named(&name, attr_site.as_ref())?
                        .is_some()
                {
                    self.stack.pop();
                    *ip += 1;
                    return Ok(());
                }
                // The mark belongs to this store alone.
                self.sigilless_store_context().set(false);
                // Reject private attribute twigil (!) assignment when no self is available
                {
                    let bare = name.trim_start_matches(['$', '@', '%', '&']);
                    if bare.starts_with('!')
                        && bare.len() > 1
                        && bare.as_bytes()[1].is_ascii_alphabetic()
                        && attr_site
                            .as_ref()
                            .and_then(GlobalAttrSite::lacks_self)
                            .unwrap_or_else(|| self.get_env_self().is_none())
                    {
                        // Reconstruct the display name with sigil
                        let display = if name.starts_with('!') {
                            format!("${}", name)
                        } else {
                            name.clone()
                        };
                        return Err(RuntimeError::new(format!(
                            "X::Syntax::NoSelf: Variable {} used where no 'self' is available",
                            display
                        )));
                    }
                }
                // Attribute twigils (`$!x`/`@!x`/`%!x`/`$.x`/`@.x`/`%.x`) are not
                // lexical variables — they are attribute accesses declared by the
                // enclosing class and stored through the self-attribute cell, not
                // `env`. `use strict` must not flag them as undeclared (it would
                // wrongly reject e.g. `%!types := %types.Map` in a class method
                // whenever strict was switched on by an outer module — MIME::Types
                // loaded transitively under Humming-Bird's `use strict`).
                let bare_no_sigil = name.trim_start_matches(['$', '@', '%', '&']);
                let is_attr_twigil = (bare_no_sigil.starts_with('!')
                    || bare_no_sigil.starts_with('.'))
                    && bare_no_sigil.len() > 1
                    && bare_no_sigil.as_bytes()[1].is_ascii_alphabetic();
                // Attribute SetGlobal names may omit the sigil (`!data`) even
                // though the declaring local slot is an array/hash attribute.
                // Preserve that declaration shape for the write-through path;
                // the slot metadata is the authoritative way to distinguish it
                // from a scalar attribute read mirror (`!head`).
                let is_array_hash_attr_twigil =
                    crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(&name)
                        || code.local_slots_of(name_sym).iter().any(|&idx| {
                            code.local_attr_key(idx as usize)
                                .is_some_and(|(_, _, sigil)| matches!(sigil, '@' | '%'))
                        });
                // Synthetic compiler temporaries (rw index/argument desugaring,
                // `with`/`without` topic temps `__with_tmp_*`, for-loop element
                // sources, constant hoists, `__mutsu_*`, ...) are all named with a
                // leading `__` and are stored straight into env at runtime — they
                // are never user-declared, so `use strict` must skip them too.
                let is_internal_temp = bare_no_sigil.starts_with("__");
                // A store arriving with `vardecl_context` set IS the declaration
                // (an expression-position `my` — `ok my $x = 7, 'desc'` — compiles
                // to MarkVarDeclContext + SetGlobal when no local slot exists), so
                // `use strict` must not reject it as an undeclared write.
                // A file-scope `my` of the running routine's own compunit lives in
                // `unit_lexicals`, not `env` (that is the store's purpose — see
                // `unit_scope_lexical`), so an `env`-only test reports a module
                // writing its own module-level lexical as undeclared. It is
                // declared; the write below goes to the same store.
                if self.under_use_strict()
                    && !self.vardecl_context().get()
                    && !is_attr_twigil
                    && !is_internal_temp
                    && !crate::qualified::is_qualified(name_sym)
                    && !self.env().contains_key(&name)
                    && !self.has_unit_scope_lexical(&name, Some(name_sym))
                    && !code.param_bind_names.iter().any(|n| n == &name)
                {
                    return Err(self.strict_undeclared_error(&name));
                }
                // Check readonly variables (e.g., $*USAGE).
                // Skip readonly check for SetGlobalRaw which is used for constant
                // declarations — the constant will be re-marked readonly after this.
                // Also skip during a `:=` bind: an `our` container bind (`our %g := %h`)
                // marks the var readonly as a bind signal, not a true RO restriction.
                // A store with `vardecl_context` set IS a declaration (an
                // expression-position `my` — `if (my $str = ...)` — compiles to
                // MarkVarDeclContext + SetGlobal): it creates a FRESH variable,
                // so a readonly marker left by a same-named CALLER binding (a
                // method's readonly parameter `$str`) must not reject it, and
                // the new variable is writable — unmark (journaled, so the
                // caller's mark is restored when this frame exits).
                // (Text::IO::String's `print` declaring `my Str $str` while
                // called from `new (Str $str!)`.)
                // A `:=` rebind replaces the binding itself, so no mark of what
                // the name was bound to can reject it: an immutable value
                // (`my $x := 42`, #9238), a type object (#9730), a read-only
                // parameter (`my $x := $param`, #24345). The names that cannot
                // be rebound (a constant, a term, a parameter itself) are
                // refused when the `:=` is compiled.
                if !raw_mode && !is_bind_ctx && !is_rebind {
                    if self.vardecl_context().get() {
                        self.lexicals.unmark_readonly_sym(name_sym);
                    } else {
                        // The binding a free-variable store resolves to answers
                        // first, as in `CheckReadOnly` (ADR-11142, #11165).
                        let decision = if crate::value::readonly_binding_cells_possible() {
                            self.free_var_binding_decision(code, &name, name_sym)
                        } else {
                            None
                        };
                        match decision {
                            Some(crate::vm::vm_check_read_only::FreeVarBinding::Readonly(
                                kind,
                                bound,
                            )) => {
                                return Err(crate::vm::vm_check_read_only::readonly_binding_error(
                                    kind, &bound,
                                ));
                            }
                            Some(crate::vm::vm_check_read_only::FreeVarBinding::Writable) => {}
                            None => self.check_whole_store_readonly(&name, name_sym)?,
                        }
                    }
                } else if raw_mode {
                    // Clear any previous readonly marking so this constant
                    // redeclaration can proceed (e.g., `constant sym` followed
                    // by `constant $sym` which share the same env name).
                    let bare = crate::qualified::last_segment(name_sym)
                        .as_str()
                        .trim_start_matches(['$', '@', '%', '&']);
                    self.lexicals.unmark_readonly(bare);
                }
                // An immutable associative (Map, Set, Bag, Mix) a `:=` bind or
                // an `is Map`/`is Bag` declaration put in a `%` variable is not
                // reassigned. Read through a capture cell: an escaping
                // closure's `%h is Bag` is a shared `ContainerRef` (#9488).
                if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !self.vardecl_context().get()
                    && name.starts_with('%')
                    && let Some(existing) = self.get_env_with_main_alias_sym(&name, name_sym)
                    && let Some(err) =
                        crate::vm::vm_check_read_only::immutable_associative_assignment(
                            &name, &existing,
                        )
                {
                    return Err(err);
                }
                self.check_bareword_store(&name, name_sym, name_str, raw_mode)?;
                let raw_val = self.stack.pop().unwrap_or(Value::NIL);
                // The compiler's own resolution of a `:=` bind source (see
                // `bind_source_is_own_frame_lexical`), kept before the wrapper
                // is stripped.
                let bind_source_slot = raw_val.varref_slot();
                let (raw_val, bind_source) = match raw_val.as_varref() {
                    // `$x := my $ = 4` binds the anonymous container itself, as
                    // `SetLocal` does.
                    Some((source_name, inner, _))
                        if source_name.as_str().starts_with("__ANON_STATE") =>
                    {
                        let held = inner.clone();
                        (self.anon_state_cell(source_name.as_str(), held), None)
                    }
                    Some((source_name, inner, _)) => (inner.clone(), Some(source_name.resolve())),
                    None => (raw_val, None),
                };
                // `$_ := v` of a value: a List, a Range or a Seq is put in a
                // cell below, which does not say that it is no container.
                let topic_value_kind = (is_rebind && name == "_")
                    .then(|| {
                        crate::vm::vm_value_binding::value_declaration_readonly_kind(
                            &raw_val,
                            bind_source.as_deref(),
                        )
                    })
                    .flatten();
                // ADR-0040's store boundary, Proxy half, as `SetLocal` applies it:
                // `=` reads its RHS in value context, so a `Proxy` assigned into
                // a variable is FETCHed before the typed-scalar check and the
                // store. This arm is the writer when the variable is captured
                // (`run({ $typed = $p })`), where it has no local slot. A `:=`
                // bind installs the Proxy itself and stays exempt, and so does a
                // compiler temporary (`__with_tmp_N`, ...): it is the slot a
                // control construct parks its once-evaluated value in, not a
                // user's `=`, and `with lv() { $_ = 'a' }` must bind the topic to
                // the Proxy itself so the store reaches `STORE`.
                let raw_val = if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !was_scalar_bind
                    && !was_param_raw_bind
                    && !name
                        .trim_start_matches(['$', '@', '%', '&'])
                        .starts_with("__")
                {
                    let raw_val = self.fetch_proxy_for_store(raw_val)?;
                    if name.starts_with('@') {
                        // Other threads may restructure the source (ADR-0068).
                        crate::value::container_read::assigned_list(raw_val)
                    } else {
                        raw_val
                    }
                } else {
                    raw_val
                };
                // A sigilless `\target` bound to a multi-dim slice lvalue
                // distributes a statement assignment through its cells, as
                // `SetLocal` does in the declaring frame: here a closure that
                // captured `target` makes it (`{ target = values }()`, #13730).
                if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !was_scalar_bind
                    && !self.vardecl_context().get()
                    && name.starts_with('\\')
                    && let Some(holder) = self.env().get_sym(name_sym).map(Value::deref_container)
                    && let Some(res) =
                        self.distribute_bound_multidim_slice(&name, &holder, &raw_val)
                {
                    res?;
                    *ip += 1;
                    return Ok(());
                }
                // The `@` twin: a closure or routine assigning to a captured
                // name bound to a List, a Range or a Blob (`my @s := @a[1, 2];
                // { @s = 8, 9 }()`) stores into the bound value, as the
                // declaring frame's `SetLocal` does (`vm_bound_list_store`).
                if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !self.vardecl_context().get()
                    && let Some(holder) = self.bound_positional_store_holder(code, &name, name_sym)
                {
                    self.store_into_bound_positional(&holder, &raw_val)?;
                    *ip += 1;
                    return Ok(());
                }
                // A slot-less declaration records the same binding kind as
                // SetLocal, rather than a second container-identity marker. So
                // does `$_ := 5`: a topic bound to a value is no variable.
                let decl_readonly_kind = if (self.vardecl_context().get()
                    || is_rebind && name == "_")
                    && was_scalar_bind
                    && !name.starts_with(['@', '%', '&'])
                {
                    crate::vm::vm_value_binding::value_declaration_readonly_kind(
                        &raw_val,
                        bind_source.as_deref(),
                    )
                } else {
                    None
                };
                if is_rebind && name_str.starts_with("&OUR::") {
                    self.register_our_code_alias(name_str, &raw_val);
                }
                if is_rebind {
                    self.register_manual_export_var(name_str, &raw_val);
                    // `OUR::` names the current package, so the binding is also
                    // that package's own symbol (and its module's export, in an
                    // `EXPORT::<tag>` stash). A non-`OUR::` name is ignored.
                    self.publish_our_pseudo_stash_symbol(name_str, &raw_val);
                }
                let explicit_attr_bind = if !raw_mode && (is_bind_ctx || is_rebind) {
                    attr_site
                        .as_ref()
                        .and_then(|at| self.bind_explicit_container_attr(at, &name, &raw_val))
                        .transpose()?
                } else {
                    None
                };
                let mut val = if let Some(bound) = explicit_attr_bind {
                    bound
                } else if raw_mode && name.starts_with('@') {
                    // Constants with @ sigil coerce to List (not Array).
                    // `constant @x = 42` gives `(42,)`, not `[42]`.
                    // Explicit Arrays ([1,2,3]) are preserved.
                    // Instance objects that do Positional are kept as-is
                    // (they already went through CoerceToList).
                    match raw_val.view() {
                        ValueView::Array(_, kind) if kind.is_real_array() => raw_val,
                        ValueView::Array(items, _) => {
                            Value::array_with_kind(items.clone(), crate::value::ArrayKind::List)
                        }
                        ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. } => raw_val,
                        ValueView::Instance { class_name, .. } => {
                            let cn = class_name.resolve();
                            let does_positional = matches!(
                                cn.as_str(),
                                "Array"
                                    | "List"
                                    | "Slip"
                                    | "Seq"
                                    | "Range"
                                    | "Buf"
                                    | "Blob"
                                    | "utf8"
                                    | "buf8"
                                    | "buf16"
                                    | "buf32"
                            ) || self
                                .types
                                .class_composed_roles(&cn)
                                .is_some_and(|roles| roles.iter().any(|r| r == "Positional"));
                            if does_positional {
                                raw_val
                            } else {
                                Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(vec![raw_val])),
                                    crate::value::ArrayKind::List,
                                )
                            }
                        }
                        // `CoerceToList` already decided a lazy list stays lazy
                        // (an infinite `constant @primes = grep …` cannot be
                        // reified); re-wrapping it here would undo that.
                        ValueView::LazyList(_) | ValueView::Seq(_) => raw_val,
                        _ => Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(vec![raw_val])),
                            crate::value::ArrayKind::List,
                        ),
                    }
                } else if raw_mode && name.starts_with('%') {
                    // `constant %x` coerces non-Associative values to Map.
                    self.coerce_constant_hash_value(&name, raw_val)?
                } else if raw_mode {
                    raw_val
                } else if name.starts_with('%')
                    && (is_bind_ctx || is_rebind)
                    && raw_val.is_proxy_value()
                {
                    // `%!attr := Proxy.new(...)`: the Proxy is the container.
                    // Its FETCHed value passed the Associative bind check
                    // already (`check_hash_bind_value`); coercing it here would
                    // replace the Proxy with a Hash of its parts.
                    raw_val
                } else if name.starts_with('%')
                    && (is_bind_ctx || is_rebind)
                    && matches!(
                        raw_val.deref_container().view(),
                        ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Hash(..))
                    )
                {
                    // `%!cache := $hash-with-a-role` (Memoize's `my %h does
                    // Flush`): the bind aliases the mixed-in Hash itself, so
                    // the role's methods stay; coercing it took a plain copy.
                    let raw_val = raw_val.into_deref();
                    self.check_associative_bind_value(None, &name, &raw_val, trait_init)?;
                    raw_val
                } else if name.starts_with('%')
                    && (is_bind_ctx || is_rebind)
                    && matches!(raw_val.view(), ValueView::Instance { .. })
                {
                    // `%!attr := Subclass-of-Map.new(...)`: a bind aliases the
                    // Associative instance itself, as `SetLocal` does; coercing
                    // it to a Hash would drop the subclass and its methods.
                    self.check_associative_bind_value(None, &name, &raw_val, trait_init)?;
                    raw_val
                } else if name.starts_with('%') && (is_bind_ctx || is_rebind) && {
                    let bound = raw_val.deref_container();
                    matches!(bound.view(), ValueView::Hash(..)) || bound.is_quanthash()
                } {
                    // `%h := $hash` binds the Hash (or the Set, Bag or Mix)
                    // itself, exactly as the
                    // `SetLocal` twin does (`vm_var_assign_set_local.rs`, its
                    // `is_bind` arm). Coercing it like an assignment took a
                    // snapshot of a shared node, so a by-name bind (a closure
                    // whose `%h` is not a slot of its own frame, e.g. EEL's
                    // RakuAST-built `%state := $_` restore block) held a
                    // copy that later writes through the source never reached.
                    let raw_val = raw_val.into_deref().deitemize_for_sigil_bind();
                    self.check_associative_bind_value(None, &name, &raw_val, trait_init)?;
                    self.with_assigned_container_seeded(code, *name_idx, |vm| {
                        vm.check_hash_bind_value_type(None, &name, &raw_val)
                    })?;
                    raw_val
                } else if name.starts_with('%') {
                    // Apply quant-hash (SetHash/BagHash/MixHash) coercion first
                    // so that typed container assignment sees a Set/Bag/Mix,
                    // not a Hash with element-level type errors.
                    self.with_assigned_container_seeded(code, *name_idx, |vm| {
                        vm.coerce_hash_var_value(None, &name, raw_val, attr_site.as_ref())
                    })?
                } else if name.starts_with('@') {
                    if is_bind_ctx || is_rebind {
                        // `:=` bind (e.g. `@!attr := @x.List`, `our @a := ...`)
                        // preserves the container type instead of copying into
                        // a fresh Array — same semantics as the SetLocal path.
                        let container = self.get_env_with_main_alias(&name);
                        if !self.vardecl_context().get()
                            && let Some(expected) = container
                                .as_ref()
                                .and_then(|v| self.array_quanthash_constraint(&name, v))
                        {
                            self.bind_declared_container_value(&expected, &raw_val)?
                        } else {
                            self.bind_positional_value(&name, &raw_val)?
                        }
                    } else if raw_val.is_nil() {
                        // `@!attr = Nil` (a private attribute twigil reaches
                        // the store by name, not by slot) resets to the
                        // outgoing container's own `is default(...)` -- see
                        // `array_assign_nil_container_default`.
                        let old = self
                            .get_env_with_main_alias_sym(&name, name_sym)
                            .unwrap_or(Value::NIL);
                        self.array_assign_nil_by_name(&name, &old)?
                    } else if let Some(elements) = {
                        // `@!x` lives in the invocant's attribute cell.
                        let current = self
                            .get_env_with_main_alias_sym(&name, name_sym)
                            .or_else(|| self.read_self_attr_cell(&name))
                            .unwrap_or(Value::NIL);
                        self.native_array_buffer_elements(None, &name, &current, &raw_val)
                    } {
                        elements
                    } else if let Some(decomposed) =
                        self.decomposed_instance_for(&name, &raw_val)?
                    {
                        // An assignment written where its RESULT is consumed
                        // (`say (my @b = @a).raku`) compiles to this store
                        // rather than SetLocal, and had none of its rule.
                        decomposed
                    } else if let Some(refilled) = {
                        // `@!x` lives in the invocant's attribute cell.
                        let current = self
                            .get_env_with_main_alias_sym(&name, name_sym)
                            .or_else(|| self.read_self_attr_cell(&name));
                        match current {
                            Some(cur) => self.refill_shaped_array(&cur, &raw_val)?,
                            None => None,
                        }
                    } {
                        refilled
                    } else if let ValueView::Slip(items) = raw_val.view()
                        && items.len() == 1
                        && let ValueView::LazyList(list) = items[0].view()
                        && list.preserve_lazy_on_array_assign()
                    {
                        // `our @a = |(1..*)`: `|` rides an unreifiable lazy list
                        // in a one-item Slip, which the array keeps lazy exactly
                        // as `my @a = |(1..*)` does (`SetLocal`).
                        self.lazy_array_value(&list, &name)
                    } else {
                        self.refuse_native_nil_list_assign(&name, &raw_val)?;
                        runtime::coerce_to_array(raw_val)
                    }
                } else if !is_bind_ctx
                    && !is_rebind
                    && !was_scalar_bind
                    && !was_param_raw_bind
                    && bind_source.is_none()
                    && !is_internal_temp
                {
                    // A plain `=` into a `$` scalar reached by name (for-loop
                    // multi-param binds, `our $x`, closure-captured scalars)
                    // installs a Scalar container, exactly like the SetLocal
                    // path: itemize the stored aggregate so `.raku` shows
                    // `$[...]` and list context sees ONE element. Binds (`:=`),
                    // rebinds, and internal `__*` temporaries (for-loop element
                    // sources, `with` topic temps) keep the raw value — an
                    // itemized loop source would iterate as a single item.
                    //
                    // The same plain `=` stores a VALUE, never the container an
                    // rw routine handed back (`(my $t = f())` where `f` is
                    // `is rw` lands here, not on SetLocal): a `ContainerRef`
                    // cell or a deferred `HashEntryRef` token is read through,
                    // as `exec_set_local_op_inner` does, so a later `$t = 7`
                    // cannot write the routine's source.
                    let raw_val = if raw_val.is_container_ref()
                        || matches!(raw_val.view(), ValueView::HashEntryRef { .. })
                    {
                        raw_val.deref_container()
                    } else {
                        raw_val
                    };
                    if &*name == "_"
                        && self
                            .get_env_with_main_alias("_")
                            .is_some_and(|cur| crate::vm::vm_run_loop::topic_holds_scalar(&cur))
                    {
                        // The topic aliasing a `Scalar` itemizes like any `$` store.
                        Self::itemize_scalar_store_value(raw_val)
                    } else {
                        Self::itemize_scalar_store(&name, raw_val)
                    }
                } else {
                    raw_val
                };
                if raw_mode {
                    // `constant @x = ...` / `constant %x = ...` already applied
                    // their own List/Map coercion above (raw_mode's own `@`/`%`
                    // branches) — a fresh `constant` declaration is never a
                    // write into an existing container, so neither the typed
                    // re-coercion nor the writethrough metadata preservation
                    // below apply. Running them anyway (verified 2026-08-15)
                    // called `array_container_writethrough_value` on an
                    // already-correct `does Positional` instance, whose
                    // non-Array input falls through to a generic
                    // `coerce_to_array` wrap and loses the custom class.
                } else if (is_bind_ctx || is_rebind)
                    && (name.starts_with('@') || name.starts_with('%'))
                    && name.len() > 1
                    && !name.contains("__")
                    && !is_attr_twigil
                {
                    // `@a := ...` / `%h := ...` reached by name (a closure or
                    // nested sub rebinding a captured free var): a bind aliases
                    // the RHS container, so check it against the DECLARED
                    // element type and make the bound container's own type the
                    // one in effect — the same as the SetLocal bind path.
                    self.with_assigned_container_seeded(code, *name_idx, |vm| {
                        vm.bind_container_by_name(&name, &val)
                    })?;
                } else if name.starts_with('%') && !is_attr_twigil {
                    val = self.with_assigned_container_seeded(code, *name_idx, |vm| {
                        vm.hash_stored_by_name(&name, name_sym, val)
                    })?;
                } else if name.starts_with('%')
                    && !(is_bind_ctx || is_rebind)
                    && (loan_env!(self, var_type_constraint_sym(name_sym)).is_some()
                        || match &attr_site {
                            // The attribute's declared type was read once above.
                            Some(at) if at.has_prefetched_type() => self
                                .var_hash_key_constraint_with_attr(
                                    name_sym,
                                    at.type_constraint.as_deref(),
                                )
                                .is_some(),
                            _ => loan_env!(self, var_hash_key_constraint(&name)).is_some(),
                        })
                {
                    val = self.coerce_typed_container_assignment(None, &name, val, false)?;
                } else if name.starts_with('@')
                    && name.len() > 1
                    && !name.contains("__")
                    && !is_attr_twigil
                {
                    // `@a = list` reached by name (a closure/nested-sub write to
                    // a captured free var, `our @a`, a for-loop multi-param
                    // bind, ...): the assignment writes INTO whatever container
                    // `@a` already is, so its declared/inherited element type
                    // (`array[int]`, `Array[Int]`) must survive rather than
                    // collapsing to a plain `Array`. `array_container_writethrough_value`
                    // is the same helper the SetLocal ContainerRef writethrough
                    // path uses for the identical scenario (`my @b := @a; @a =
                    // ...`): it re-coerces elements to the declared/inherited
                    // element type and stamps the result with the matching
                    // `value_type`/`declared_type` metadata, whether that type
                    // comes from a `var_type_constraint` (`my int @a`) or from
                    // the container currently bound to the name (a bare `for
                    // @src -> @a { }` alias, no declared constraint of its
                    // own). Internal/anonymous names (`@__ANON_ARRAY__`,
                    // `@__mutsu_*`) are excluded: they are fresh per use and
                    // must not inherit a stale slot's type.
                    let old = self.get_env_with_main_alias(&name);
                    val = self.decay_nil_elements_for_store_into(&name, old.as_ref(), val)?;
                    let old = old.unwrap_or(Value::NIL);
                    val = self.array_container_writethrough_value(None, &name, val, &old)?;
                } else if name == "@__ANON_ARRAY__" && !raw_mode && !is_bind_ctx && !is_rebind {
                    // `(my @ = Nil, 1)` is a new array.
                    val = self.decay_nil_elements_for_store_into(&name, None, val)?;
                }
                // `@!a = @e` / `%!h = %e` has copy semantics: the attribute gets
                // its own container. The name-keyed `@` path above copies through
                // `array_container_writethrough_value`, which attribute twigils
                // skip, and an attribute's container is mutated in place through
                // its shared cell -- so without detaching here `@!a.push` also
                // grew `@e` (#10638).
                if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && is_attr_twigil
                    && (name.starts_with('@') || name.starts_with('%'))
                {
                    val = val.detach_shared_container();
                }
                // An attribute twigil (`@!c = ...` as a statement lands on
                // SetGlobal): the element type lives in the class registry,
                // which none of the name-keyed lookups above can see.
                val = match &attr_site {
                    Some(at) if at.has_prefetched_type() => self
                        .apply_attr_container_element_type_with(
                            &name,
                            val,
                            is_bind_ctx || is_rebind,
                            at.type_constraint.clone(),
                        )?,
                    _ => self.apply_attr_container_element_type(
                        &name,
                        val,
                        is_bind_ctx || is_rebind,
                    )?,
                };
                val = match &attr_site {
                    Some(at) if at.has_prefetched_type() => {
                        self.keep_attr_container_default(&name, val, is_bind_ctx || is_rebind)?
                    }
                    _ => val,
                };
                // ... and that copy lands IN the container the attribute holds
                // (rakudo's `Array.STORE`/`Hash.STORE`), so a holder of the
                // attribute's container (`my $y = @!a`, an accessor's result,
                // a `:=` alias) observes the store; the SetLocal form does the
                // same through its `inplace_old_array` (#19399).
                if !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && (name.starts_with(['@', '%']) && name[1..].starts_with(['!', '.']))
                    // After a twiddled `clone` the slot shares its container
                    // with the other object: this store detaches it (#19617).
                    && !self.self_attr_store_detaches(&name)
                    && let Some(current) = self.read_self_attr_cell(&name)
                    && let Some(stored) = Self::container_rebuild_in_place(&current, &val)
                {
                    val = stored;
                }
                if let Some(kind) = decl_readonly_kind {
                    self.lexicals.mark_readonly_sym_with(name_sym, kind);
                    val = Self::readonly_value_binding(val, kind);
                } else if is_rebind && name == "_" {
                    // The verdict of the topic's previous binding ends here; a
                    // read-only source marks the name again below.
                    self.lexicals.unmark_readonly_topic();
                }
                // Seat the `:=`-bound non-Scalar holder exactly as the
                // SetLocal path does: an expression-position bind with no local
                // slot (`(my $p := (1,2))` in the mainline) lands here, and
                // without it `@a = $p` itemized it (#9262). The rebind arms
                // below ask what was bound, not the holder seated for it.
                if !is_internal_temp {
                    let binds = was_scalar_bind || is_bind_ctx;
                    if binds && name.starts_with('!') {
                        self.note_bound_private_attr(&name, &val);
                    }
                    if binds
                        && crate::vm::vm_bound_decont::name_takes_bound_decont_holder(&name)
                        && self.binds_without_scalar(&val)
                    {
                        val = crate::vm::vm_bound_decont::bound_decont_holder(val);
                    }
                    // `$!attr := $var` seats the variable's own container, so
                    // the attribute stays a writable one (`nqp::isrwcont`)
                    // even though the stack carries only its value.
                    if is_bind_ctx && name.starts_with('!') {
                        self.note_bound_private_attr_source(&name, bind_source.as_deref());
                    }
                }
                // SetGlobal is also used for an attribute assignment inside a
                // nested `given`/`when` body.  The by-name env mirror can then
                // be shadowed by the topic's same-named attribute (for example
                // `@!data` on a Series topic), but the assignment still belongs
                // to the enclosing method's invocant.  Update the invocant's
                // shared attribute cell directly, just as the local-slot path
                // does, so topic selection cannot retarget the write.
                // A Proxy bound to `@!attr`/`%!attr` (`:=`) is the attribute's
                // container, so it is seated in the cell like any other bind
                // (AttrX::Mooish's `AttrProxy`); only a plain store of one is
                // left to the Proxy arm below.
                let seats_bound_proxy = (is_bind_ctx || is_rebind) && val.is_proxy_value();
                if is_array_hash_attr_twigil
                    && (seats_bound_proxy || !Self::is_non_mirrorable_attr_value(&val))
                {
                    match &attr_site {
                        Some(at) => {
                            self.write_self_attr_cell_at(at.code, at.site, &name, val.clone())
                        }
                        None => self.write_self_attr_cell(&name, val.clone()),
                    }
                    // Attribute assignments have no lexical/global store to
                    // reconcile.  Finish them here so a stale by-name mirror
                    // left by a nested accessor call cannot be routed through
                    // a topic-owned ContainerRef by any later generic store
                    // path.
                    if !is_bind_ctx && !is_rebind && bind_source.is_none() {
                        // The cell is the store of record: a frame that holds
                        // no by-name mirror of the attribute does not grow one
                        // (its merge back into the caller would only drop it).
                        if self.env().get_sym(name_sym).is_some() {
                            self.env_mut().insert_sym_noting(name_sym, val);
                        }
                        *ip += 1;
                        return Ok(());
                    }
                }
                // A Proxy's STORE gets an assigned `Nil` as written (see the
                // Proxy arm below); the decays that follow are for containers.
                let assigned_nil = val.is_nil();
                // A Nil ASSIGNED to an `is default(...)` scalar stores the
                // default, as `exec_set_local_op`'s STORE does. A write from a
                // closure (or named sub) that captured the variable lands here
                // with no local slot, so without this the raw Nil went into the
                // shared cell (#9488: `lives-ok { $a = Nil }`).
                if val.is_nil()
                    && !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !self.vardecl_context().get()
                    && !name.starts_with(['@', '%', '&'])
                    && let Some(decayed) = self.sigilless_alias_nil_decay_by_name(&name)
                {
                    // A sigilless alias of another variable: the Nil decays
                    // against that variable's container (#11110).
                    val = decayed;
                } else if val.is_nil()
                    && !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !name.starts_with(['@', '%', '&'])
                    && let Some(def) = self.var_default(&name)
                {
                    val = def.clone();
                } else if val.is_nil()
                    && !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !name.starts_with(['@', '%', '&'])
                    && let Some(def) = self
                        .env()
                        .get_sym(name_sym)
                        .and_then(crate::vm::vm_helpers::container_cell_default)
                {
                    // The name is an alias of another container (a `for`
                    // parameter or topic bound to an element or a variable):
                    // the Nil decays to that container's default (#9831).
                    val = def;
                } else if !val.is_nil() && name == "_" && !raw_mode && !is_bind_ctx && !is_rebind {
                    self.check_topic_attribute_type(&val)?;
                } else if val.is_nil()
                    && name == "_"
                    && !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && let Some(ty) = self.topic_cell_type()
                {
                    // `$_` is a typed variable's container: the Nil resets that
                    // variable to its type object.
                    val = self.typed_scalar_nil_seed_value_with_base(&ty, Some(&ty));
                }
                // Hoisted from the write-throughs below, which read it too: an
                // expression-position `my` declares a NEW variable, so it is
                // never a store to a captured free variable.
                let fresh_binding_decl =
                    self.vardecl_context().get() && code.expr_declared_syms.contains(&name_sym);
                // #10049: a routine's plain assignment to its own free variable
                // is checked against the cell it lands in, not against a
                // same-named typed `my` of the caller inherited through env.
                let (scalar_constraint, constraint_from_cell) = if name.starts_with(['%', '@']) {
                    (None, false)
                } else {
                    self.by_name_store_scalar_constraint(
                        &name,
                        name_sym,
                        !raw_mode && !is_bind_ctx && !is_rebind && !fresh_binding_decl,
                    )
                };
                let scalar_constraint = scalar_constraint.or_else(|| {
                    ((is_bind_ctx || is_rebind) && !self.vardecl_context().get())
                        .then(|| self.rebound_declared_type(&name))
                        .flatten()
                });
                // `$v = "abc"` of a `my Int() $v` stores the Failure that the
                // conversion answered; the cell's own check would throw it.
                let mut converted_to_failure = false;
                if let Some(constraint) = scalar_constraint {
                    // A native scalar holds no type object: a `Nil` or type
                    // object stored from a closure fails the unbox, as the
                    // SetLocal store does (#21396), and any other value is
                    // stored unboxed or refused (#23382).
                    if !is_bind_ctx
                        && !is_rebind
                        && !self.vardecl_context().get()
                        && let Some(stored) = self.types.native_store_value(&constraint, &val)
                    {
                        val = stored?;
                    }
                    // A Nil ASSIGNED to a typed scalar resets it to its type
                    // object (`my Str $x = "a"; $x = Nil` leaves `$x === Str`),
                    // mirroring `exec_set_local_op`'s STORE-time reset. This
                    // SetGlobal path is reached when the writer has no local
                    // slot for the name (a closure/embedded-regex-code-block
                    // write to a captured typed scalar, `$Foo::x = Nil`, ...):
                    // without the reset here, the raw Nil got stored as-is,
                    // and the GetGlobal read path deliberately does NOT
                    // convert a Nil read into the type object via an
                    // env-scoped constraint (a genuine `Mu $b = Nil` parameter
                    // default must stay Nil) — so the value never became the
                    // type object at all (roast S02-types/nil.t,
                    // S02-types/subset-6e.t "assigns to subset type object").
                    if val.is_nil()
                        && !is_bind_ctx
                        && !is_rebind
                        && constraint != "Nil"
                        && self.var_default(&name).is_none()
                    {
                        if !self.vardecl_context().get() && self.constraint_refuses_nil(&constraint)
                        {
                            let nominal = loan_env!(
                                self,
                                nominal_type_object_name_for_constraint(&constraint)
                            );
                            let reset_value = Value::package(Symbol::intern(&nominal));
                            return Err(self.type_check_assignment_failure(
                                &name,
                                &constraint,
                                &reset_value,
                            ));
                        }
                        val = if constraint_from_cell {
                            self.typed_scalar_nil_seed_value_with_base(
                                &constraint,
                                Some(&constraint),
                            )
                        } else {
                            self.typed_scalar_nil_seed_value(&name, &constraint)
                        };
                    } else {
                        // A bind to a variable of a coercion type converts nothing.
                        let binds = if is_bind_ctx || is_rebind {
                            self.coercion_type_binds(&constraint, &val.deref_container())?
                        } else {
                            None
                        };
                        let accepts = match binds {
                            Some(binds) => binds,
                            None => {
                                val.is_nil() || self.declared_type_accepts(&constraint, &val)?
                            }
                        };
                        if !accepts {
                            if is_bind_ctx || is_rebind {
                                return Err(self.type_check_binding_failure(&constraint, &val));
                            }
                            return Err(self.type_check_assignment_failure(
                                &name,
                                &constraint,
                                &val,
                            ));
                        }
                        if !val.is_nil() && binds.is_none() {
                            val = self.coerced_item(&constraint, val)?;
                            converted_to_failure =
                                crate::value::failure_class::is_failure_value(&val)
                                    && self.types.coercion_of(&constraint).is_some();
                        }
                        // Wrap native integer values on assignment (overflow wrapping)
                        val = Self::wrap_native_int_by_constraint(&constraint, val)?;
                    }
                } else if val.is_nil()
                    && !raw_mode
                    && !is_bind_ctx
                    && !is_rebind
                    && !was_scalar_bind
                    && !was_param_raw_bind
                    && bind_source.is_none()
                    && !is_internal_temp
                    && !self.vardecl_context().get()
                {
                    // An untyped scalar reached by name (a routine or closure
                    // writing a captured `$x`, `our $x`, the run-time half of a
                    // package body the BEGIN prologue split, #10608): assigning
                    // Nil resets it to Any, as the SetLocal store does. Binds,
                    // raw parameter stores and declarations keep their value.
                    val = match self.env().get(&name).cloned() {
                        Some(bound) => match self.missing_element_nil(&bound)? {
                            // An alias of another container, or a variable
                            // whose type another one of its name hides: the
                            // default and the type are carried on the cell.
                            None => super::vm_var_assign_set_local::held_value_cell(&bound)
                                .filter(|cell| {
                                    cell.default_value().is_some()
                                        || crate::value::lookup_container_constraint(cell).is_some()
                                })
                                .map(|cell| self.cell_nil_reset_value(&cell)),
                            default => default,
                        },
                        None => None,
                    }
                    .unwrap_or_else(|| self.reset_nil_untyped_scalar(&name, val));
                    // `given $x { $_ = Nil }` / `for $x { $_ = Nil }` assigns the
                    // topic's SOURCE container, so the Nil decays to that
                    // variable's default (`my $x is default(Nil)` stays Nil,
                    // `is default(42)` becomes 42), not to `$_`'s own `Any`.
                    if &*name == "_"
                        && let Some(def) = self
                            .topic_state
                            .topic_source_var
                            .as_deref()
                            .and_then(|source| self.var_default(source))
                    {
                        val = def.clone();
                    }
                }
                // Both keys are memoized per name symbol, so a store neither
                // allocates the `format!` string nor re-hashes it (#7736).
                let readonly_key =
                    crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(name_sym);
                let alias_key =
                    crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name_sym);
                // A `:=` replaces the binding, so what the name was bound to
                // does not matter (#24345). Neither does it for a constant a
                // second body declares by the same name.
                if !is_rebind
                    && !constant_decl
                    && self.free_term_is_value(&name).unwrap_or_else(|| {
                        matches!(
                            self.env().get_sym(readonly_key).map(Value::view),
                            Some(ValueView::Bool(true))
                        )
                    })
                    && !matches!(
                        self.env().get_sym(alias_key).map(Value::view),
                        Some(ValueView::Str(_))
                    )
                {
                    return Err(RuntimeError::assignment_ro(None));
                }
                // A rebind to a value re-points this name and leaves whatever it
                // was bound to: drop its FORWARD alias, or the alias-chain walk
                // below writes the new binding into the old source (`sub f {
                // $*D := 0 }` turned the caller's `my $*D := $x` source `$x`
                // into 0, #9357). A rebind to a variable re-records it below.
                // The key is overwritten with `Nil` rather than removed: this
                // store may run in a callee's env overlay, and only an entry --
                // not a removal -- is merged back into the declaring frame's
                // tier on return, where the stale alias would otherwise send
                // the frame's next `$D = v` into the old source.
                if is_rebind
                    && bind_source.is_none()
                    && crate::env::closure_meta_keys_possible()
                    && self.env().get_sym(alias_key).is_some_and(|v| !v.is_nil())
                {
                    self.env_mut().insert_sym(alias_key, Value::NIL);
                }
                // The captured source of the bind came as its cell
                // (`hidden_bind_source`).
                if is_rebind
                    && (bind_source.is_none() && val.is_container_ref()
                        // An `@`/`%` variable holds the aggregate itself.
                        || name.starts_with(['@', '%']))
                {
                    self.bind_our_var_of_method_class(name_sym, &val);
                    if name.starts_with(['@', '%']) {
                        self.bind_our_var_of_package(name_sym, &val);
                    }
                }
                if let Some(source_name) = bind_source.as_ref() {
                    let mut resolved_source = source_name.clone();
                    let mut seen = std::collections::HashSet::new();
                    // A source slot that holds a cell is bound by that cell. The
                    // alias record names the variable it was bound FROM, which may
                    // have been rebound since: `my $old := $x; $x := 5; $x := $old`
                    // would bind `$x` to itself (#24704).
                    let source_slot_holds_cell =
                        crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                            code,
                            bind_source_slot,
                            source_name,
                        )
                        .and_then(|idx| self.locals.get(idx))
                        .is_some_and(Value::is_container_ref);
                    while !source_slot_holds_cell && seen.insert(resolved_source.clone()) {
                        let key = crate::runtime::sigilless_alias_key(&resolved_source);
                        let Some(ValueView::Str(next)) = self.env().get_sym(key).map(Value::view)
                        else {
                            break;
                        };
                        resolved_source = next.to_string();
                    }
                    // Frame-ownership gate for the ancestor-frame splice below.
                    // MUST be read here, before the container is written into
                    // the env under the source's name — that write would make
                    // the own-tier half of the test trivially true. See
                    // `bind_source_is_own_frame_lexical`.
                    let resolved_source_is_own_lexical = self.bind_source_is_own_frame_lexical(
                        code,
                        source_name,
                        &resolved_source,
                        bind_source_slot,
                    );
                    // The topic of a `given` ends with its block, and a record by
                    // name would outlive it.
                    if name != "_" || self.topic_state.given_topic_depth == 0 {
                        self.env_mut()
                            .insert_sym_noting(alias_key, Value::str(resolved_source.clone()));
                        self.lexicals.mark_sigilless_alias_seen();
                    }
                    // Propagate readonly status from the source variable.
                    // Binding to a readonly parameter should make the target
                    // readonly as well (persisted in env for cross-scope survival).
                    let source_kind = self.source_readonly_kind(source_name);
                    let source_readonly = source_kind.is_some();
                    self.env_mut()
                        .insert_sym_noting(readonly_key, Value::truth(source_readonly));
                    if let Some(kind) = source_kind {
                        self.lexicals.mark_readonly_with(&name, kind);
                    }
                    // A whole-container `:=` against an `@`/`%` name takes the
                    // shared cell too, exactly as its `SetLocal` twin does
                    // (`vm_var_assign_set_local.rs`, the `val_is_container`
                    // branch). It used to be excluded here alongside `&`, and
                    // fell through to `pending_alias_bind_names` instead --
                    // which `resolve_pending_alias_binds` turns into a one-shot
                    // value copy plus a bidirectional `local_bind_pairs` entry.
                    // But a pair is a *scalar* propagation mechanism: its only
                    // consumers copy a value between two local slots on a
                    // WHOLE-variable store, and an element store writes no slot
                    // at all. So `sub f() { @dst := @src }` handed `@dst` a
                    // second `Gc` handle that the next COW mutation detached,
                    // and the two names drifted apart permanently
                    // ([#8759](https://github.com/tokuhirom/mutsu/issues/8759)).
                    // The cell IS the alias, so nothing needs to be recorded for
                    // the caller to fix up afterwards.
                    //
                    // `&` stays excluded (a sub bind is not a container), and so
                    // does an `@`/`%` bind whose value is not a container -- the
                    // `SetLocal` twin gates on the same `val_is_container` test,
                    // and a non-container value under an `@` name means the bind
                    // is something else (a `&`-ish or a not-yet-materialized
                    // source) that the pending-alias route still owns.
                    let container_sigil = name.starts_with('@') || name.starts_with('%');
                    let val_is_container = matches!(
                        val.view(),
                        ValueView::Array(..) | ValueView::Hash(..) | ValueView::ContainerRef(_)
                    );
                    let sigil_takes_cell = if container_sigil {
                        val_is_container
                    } else {
                        !name.starts_with('&')
                    };
                    // Create a shared ContainerRef for cross-scope binding persistence.
                    if sigil_takes_cell && !source_readonly {
                        // Reuse the source's existing cell when it already has
                        // one, so the bind joins the LIVE cell instead of
                        // minting a disconnected snapshot: the source read that
                        // produced `val` derefs its cell, so `val` is the plain
                        // value and the `ContainerRef` arm below cannot catch
                        // this. Without the reuse, `sub bindit { $alias := $var }`
                        // (a free-var `:=` inside a named sub, routed through
                        // SetGlobal) bound `$alias` to a fresh cell holding the
                        // bind-time value, while every later `$var = ...` write
                        // went through `$var`'s own authoritative cell (its env
                        // entry or its ADR-0024 mainline capture cell) — so
                        // `$alias` never tracked the source again. Mirrors the
                        // cell-reuse the SetLocal `bind_source` twin already
                        // does (`vm_var_assign_set_local.rs`, both the
                        // whole-container and the scalar branch).
                        let source_container = match val.view() {
                            ValueView::ContainerRef(arc) => Value::container_ref(arc.clone()),
                            _ => {
                                // A `__mutsu_bind_index_ref_N` source (a subscript
                                // RHS) names no variable: its temp is numbered per
                                // compilation unit, so a cell found under it is an
                                // earlier bind's. Reusing it makes `$*p := $*p<k>`
                                // revisit the previous step of a walk instead of
                                // advancing (the SetLocal twin excludes it as
                                // `synthetic_index_source`).
                                let existing = if source_name.starts_with("__mutsu_bind_index_ref_")
                                    || crate::vm::vm_local_cell_adoption::bind_source_is_attr_slot(
                                        code,
                                        bind_source_slot,
                                        &resolved_source,
                                    ) {
                                    None
                                } else if let Some(arc) =
                                    crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                                        code,
                                        bind_source_slot,
                                        &resolved_source,
                                    )
                                    .and_then(|idx| match self
                                        .locals
                                        .get(idx)
                                        .map(Value::view)
                                    {
                                        Some(ValueView::ContainerRef(arc)) => Some(arc.clone()),
                                        _ => None,
                                    })
                                {
                                    // The source is a slot of this frame already holding
                                    // a shared cell: an `is rw` parameter a light call
                                    // aliased to its argument's container (ADR-0109), whose
                                    // env mirror holds no cell. Join that cell, so the bind
                                    // reaches the caller's variable as the general binder's
                                    // source-name relay does.
                                    Some(arc)
                                } else {
                                    match self.env().get(&resolved_source).map(Value::view) {
                                        Some(ValueView::ContainerRef(arc)) => Some(arc.clone()),
                                        _ => None,
                                    }
                                    // ADR-0024: an intervening frame can shadow the
                                    // source in the plain env chain; fall back to the
                                    // mainline capture store before minting a
                                    // disconnected cell (see `mainline_lexical_cell`).
                                    .or_else(|| self.mainline_lexical_cell(&resolved_source))
                                };
                                match existing {
                                    Some(arc) => Value::container_ref(arc),
                                    None => val.clone().into_container_ref(),
                                }
                            }
                        };
                        // A source that holds a binding cell is bound through
                        // to its container, as in the `SetLocal` twin: a later
                        // `:=` of the source reseats the binding cell and
                        // leaves this name alone (#25162). The source's own
                        // stores below keep the binding cell.
                        let container = Self::bound_container(source_container.clone());
                        // `my Int $x; my $f = { $q := $x }`: `$q = "a"` is
                        // checked as `$x = "a"` is, as the `SetLocal` twin
                        // does.
                        if let ValueView::ContainerRef(cell) = container.view()
                            && !resolved_source.starts_with(['@', '%', '&'])
                            && !resolved_source.starts_with("__mutsu_")
                            && crate::value::attr_twigil_base(&resolved_source).is_none()
                            && crate::value::lookup_container_constraint(&cell).is_none()
                            && let Some(ty) = self.bind_source_scalar_type(
                                code,
                                bind_source_slot,
                                &resolved_source,
                            )
                        {
                            let display = format!("${}", resolved_source.trim_start_matches('$'));
                            crate::value::register_container_constraint_named(&cell, &ty, &display);
                        }
                        // A bound `@`/`%` variable adopts the *source*
                        // container's declared element/key type, not its own
                        // (`my Int %a; my Cool %b := %a` ⇒ `%b.of` is `Int`).
                        // Same propagation the `SetLocal` twin performs; this
                        // branch returns early, so nothing downstream would do
                        // it for us.
                        if container_sigil {
                            let constraint = container.with_deref(|inner| {
                                self.types
                                    .container_type_metadata(inner)
                                    .filter(|info| !info.value_type.is_empty())
                                    .map(|info| {
                                        if name.starts_with('%')
                                            && let Some(ref kt) = info.key_type
                                        {
                                            format!("{}{{{}}}", info.value_type, kt)
                                        } else {
                                            info.value_type
                                        }
                                    })
                            });
                            // `None` deliberately CLEARS any constraint this
                            // variable's own declaration left behind, so it
                            // cannot over-constrain the container it now shares.
                            self.vm_set_var_type_constraint(&name, constraint);
                        }
                        // Store ContainerRef in target and source env.
                        //
                        // The SOURCE side is skipped when its home is the
                        // compunit / mainline file-scope lexical store, which
                        // owns the name outright while one of its routines
                        // runs: `unit_scope_lexical_bind` rebinds it there
                        // instead. Writing the bare `env` key would put this
                        // cell in the CALLEE's own overlay, from which the
                        // call-return merge copies it into an intervening
                        // caller's tier -- where a same-named `my` of the
                        // caller's, a genuinely independent variable, adopts it
                        // through `exec_get_local_op_inner`'s lazy-sync and the
                        // two become one container. Same reasoning, and the
                        // same gate, as the `SetLocal` scalar-bind twin in
                        // `vm_var_assign_set_local.rs`; see
                        // `t/free-var-bind-does-not-alias-caller-lexical.t`.
                        //
                        // The TARGET side is a plain by-name write, which for a
                        // name the compunit / mainline lexical store owns means
                        // the new cell is stored THROUGH the cell that store
                        // already holds for it (`unit_scope_lexical_write`).
                        // That is how the holders of the old cell -- a caller
                        // frame's own local slot above all, which this routine
                        // cannot reach -- follow the rebind, and it is why
                        // `Value::with_deref` collapses a chain of cells rather
                        // than stopping at the first.
                        //
                        // A `my` of a class body or a package block has its
                        // store: the routine gives it the container there, with
                        // the decision that it is writable now.
                        // So has a file-scope variable: writing through its cell
                        // would reach what it was bound to before (#26029).
                        let in_package_store = is_rebind
                            && (self.package_scope_lexical_rebind(&name, &container, source_kind)
                                || self.unit_scope_lexical_rebind(&name, &container, source_kind));
                        if !in_package_store {
                            if is_rebind {
                                self.bind_our_var_of_package(name_sym, &container);
                            }
                            self.set_env_with_main_alias(&name, container.clone());
                        }
                        if let Some(cell) = binding_cell.clone().filter(|_| !in_package_store) {
                            self.reseat_env_binding_cell(name_sym, cell, source_kind);
                        }
                        let source_is_unit_lexical =
                            self.unit_scope_lexical_bind(&resolved_source, &source_container);
                        if !source_is_unit_lexical {
                            self.env_mut()
                                .insert(resolved_source.clone(), source_container.clone());
                        }
                        // When rebinding to a new source, the old alias target
                        // keeps its existing value/ContainerRef — we only break
                        // the alias, we do NOT propagate the new ContainerRef to
                        // the old target.
                        // Prefer the compiler's source slot. A later nested
                        // package can declare the same name, making a by-name
                        // last match point at a sibling slot instead.
                        if let Some(source_idx) =
                            crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                                code,
                                bind_source_slot,
                                &resolved_source,
                            )
                        {
                            self.locals[source_idx] = source_container.clone();
                            self.flush_local_to_env(code, source_idx);
                        }
                        // Propagate to saved call frame envs so the binding
                        // survives method returns (env restore) instead of
                        // reverting to a stale value. See
                        // `propagate_bind_to_ancestor_frames`'s doc comment
                        // for what actually carries the binding across the
                        // call chain. Skipped for a unit lexical for the reason
                        // above, and for one more of its own: the splice picks
                        // the innermost ancestor frame whose `saved_env` owns
                        // the name in its OWN tier, and a caller that
                        // re-declared it has exactly such an entry -- the `Nil`
                        // marker `exec_set_local_op_inner`'s redeclaration
                        // guard leaves to say "this is a FRESH binding, do not
                        // inherit the outer cell", which is the opposite of
                        // what the splice reads it as.
                        if !source_is_unit_lexical {
                            self.propagate_bind_to_ancestor_frames(
                                &resolved_source,
                                resolved_source_is_own_lexical,
                                &source_container,
                            );
                        }
                        // Persist ContainerRef in our_vars for `our` variables.
                        // Store under both the bare name and any existing
                        // package-qualified variants (e.g., "K::x" for bare "x")
                        // so GetGlobal fallback (which uses qualified keys) can
                        // find the binding.
                        self.set_our_var(name.clone(), container.clone());
                        // `$OUR::x := $y` binds the current package's `our`
                        // variable, which an `OUR::` read and a `$Pkg::x` read
                        // find under the resolved key (#10859). Only the store
                        // entry is rebound: a lexical `$x` aliasing the old
                        // `our` container keeps it, as in Rakudo.
                        if let Some(qkey) = self.our_pseudo_var_key(&name) {
                            // Inside `package Pkg` the key is the qualified
                            // `Pkg::x`, which env may also hold (never a
                            // lexical alias); the bare file-scope key is left
                            // alone in env for the reason above.
                            if crate::qualified::is_qualified(Symbol::intern(&qkey))
                                && self.env().contains_key(&qkey)
                            {
                                self.env_mut().insert(qkey.clone(), container.clone());
                            }
                            if self.root_stash_scalar(&qkey).is_some() {
                                self.env_mut()
                                    .insert(format!("GLOBAL::{qkey}"), container.clone());
                            }
                            self.set_our_var(qkey, container.clone());
                        }
                        // Update the package-qualified our_var key (e.g., "K::x"
                        // for bare "x" in class K) so GetGlobal fallback can find
                        // the binding. Only match the exact class from the method
                        // class stack to avoid clobbering unrelated package vars.
                        self.bind_our_var_of_method_class(name_sym, &container);
                        if is_rebind && name == "_" && self.topic_state.given_topic_depth > 0 {
                            match topic_value_kind {
                                Some(kind) => self.lexicals.mark_readonly_sym_with(name_sym, kind),
                                None => {
                                    self.lexicals.unmark_readonly_sym(name_sym);
                                }
                            }
                            self.show_rebound_topic_in_slot(code, &container);
                            self.topic_state.given_topic_rebound = true;
                            self.topic_state.topic_source_var = None;
                            self.topic_state.topic_owner = None;
                            self.topic_state.topic_element = None;
                            self.topic_state.topic_container_source = None;
                        } else if is_rebind && name == "_" {
                            self.topic_state.note_topic_rebound();
                        }
                        *ip += 1;
                        return Ok(());
                    }
                    // Record pending alias bind for the caller to create
                    // local_bind_pairs after the closure returns.
                    if !source_readonly {
                        self.coherence
                            .pending_alias_bind_names
                            .push((name.clone(), resolved_source));
                    }
                }
                // A name that currently denotes a `Proxy` takes a plain `=`
                // through its STORE instead of being rebound — the same rule
                // `exec_set_local_op_inner` applies to a slot-held `Proxy`. A
                // closure or a named sub that captured a `:=`-bound `Proxy`
                // reaches its assignment HERE, by name, never through a local
                // slot, so without this the write silently vanished: `my $p :=
                // Proxy.new(...); my $b = { $p = 2 }; $b()` left the backing
                // store untouched and still reported success (#7748).
                //
                // It has to run before BOTH write-throughs below — the
                // compunit-lexical store and the generic `ContainerRef` one —
                // since each would replace the boxed `Proxy` with the plain
                // value, which is exactly the rebinding a `=` must not do. The
                // captured lexical can sit in either store, so both are asked.
                // `fresh_binding_decl` (computed above, before the type check;
                // the write-throughs read it too) is the exclusion they state: an
                // expression-position `my` of the same name declares a NEW
                // variable rather than writing the captured `Proxy`.
                //
                // Tag probes first (`is_proxy_value` / `is_container_ref`), so
                // an ordinary store pays no clone and cannot materialize a lazy
                // `Match` merely to learn it is not a `Proxy`.
                if !is_rebind && !raw_mode && !is_bind_ctx && !fresh_binding_decl {
                    let proxy_val = match self.unit_lexical_slot(&name, None).or_else(|| {
                        // A `PROCESS::<$name> := Proxy.new(...)` install lives
                        // only in the process stash, never in a frame's env
                        // (#8682, ADR-11318) — without the redirect, a
                        // `$*name = value` reaching this opcode would fall
                        // through to a plain rebind below instead of firing
                        // the Proxy's `STORE`.
                        self.resolve_process_dynamic(&name, self.env().get(&name).cloned())
                    }) {
                        Some(v) if v.is_proxy_value() => Some(v.clone()),
                        Some(v) if v.is_container_ref() => {
                            let inner = v.deref_container();
                            inner.is_proxy_value().then_some(inner)
                        }
                        _ => None,
                    };
                    if let Some(proxy_val) = proxy_val
                        && let ValueView::Proxy { storer, .. } = proxy_val.view()
                        && !storer.is_nil()
                    {
                        // The Proxy object `.VAR` hands back has no container to
                        // assign into (#16299).
                        if proxy_val.is_proxy_var_object() {
                            return Err(RuntimeError::readonly_variable());
                        }
                        let val = if assigned_nil { Value::NIL } else { val };
                        // A statement-form store: STORE only, no FETCH (#18337).
                        loan_env!(self, store_proxy_lvalue(&proxy_val, val))?;
                        // The STORE wrote a caller lexical by name (a Proxy in the
                        // process stash, `PROCESS::<$P> := Proxy.new(...)`): drain the
                        // recorded names so the owner's slot refreshes, as the other
                        // Proxy-STORE assign sites do.
                        self.apply_pending_rw_writeback(code);
                        *ip += 1;
                        return Ok(());
                    }
                }
                // A `$*name = ...` whose binding is the process one (no `my
                // $*name` in scope) is published to the process stash, which
                // every thread reads (ADR-11318). Done here, ahead of the
                // `ContainerRef` write-through below, which returns without
                // reaching `set_env_with_main_alias`'s own publish.
                if !is_rebind
                    && !raw_mode
                    && !is_bind_ctx
                    && !fresh_binding_decl
                    && name.starts_with('*')
                {
                    self.publish_process_dynamic_write(&name, &val);
                }
                // ADR-0024: a mainline named sub's write to one of its OWN
                // captured lexicals must route through the shared cell in
                // `unit_lexicals[MAINLINE_UNIT_KEY]`, checked BEFORE the
                // generic "any ContainerRef in env" write-through right below
                // — that shortcut reads `env` by the SAME bare name, and for
                // a call made inside a shadowing block, env currently holds
                // the SHADOW's own boxed cell (`box_decl_local_cell` rewrote
                // the env key when the shadow's `my` declared it), not the
                // sub's captured mainline cell. Writing through whichever
                // cell env happens to hold would clobber the shadow instead
                // of the real lexical (row 2a) and lose the write entirely
                // once the shadow's scope ends (row 2b). No-op (and falls
                // through to the checks below) for every other name — this is
                // the same resolver `unit_scope_lexical_write` calls again,
                // unconditionally, further down for the general `unit`
                // compunit case.
                if is_rebind && {
                    // A value rebound from a readonly binding (`$m := $p`,
                    // `$p` a parameter) keeps that binding's kind.
                    let source_kind = self.bind_source_kind(bind_source.as_deref(), &val);
                    self.unit_scope_lexical_rebind(&name, &val, source_kind)
                } {
                    *ip += 1;
                    return Ok(());
                }
                // A `:=` of a package-block / class-body `my` lexical reached
                // by bare name from a routine replaces the store's container
                // rather than writing through it (#12129).
                if is_rebind && {
                    let source_kind = self.bind_source_kind(bind_source.as_deref(), &val);
                    self.package_scope_lexical_rebind(&name, &val, source_kind)
                } {
                    *ip += 1;
                    return Ok(());
                }
                // A plain assignment to a package-block lexical whose store
                // holds a readonly binding (`our sub f { $r := 7 }; f(); $r = 2`
                // in a body a `BEGIN` split): the body's own slot for the name
                // is stale, so the `CheckReadOnly` before this store found
                // nothing to refuse (#22353).
                if !is_rebind
                    && !is_bind_ctx
                    && let Some(err) = self.package_scope_lexical_readonly_error(&name)
                {
                    return Err(err);
                }
                // A `:=` of an outer lexical this code captured (not one of its
                // own locals) whose binding cell it shares with the declaring
                // frame: a method rebinding a class-body `my $b := 42` while the
                // body is still running (#21494). Seating the new binding in
                // the shared cell is what the declaring frame's later reads
                // see; replacing the env entry would change only this code's
                // copy of the binding.
                if is_rebind
                    && !code.locals.iter().any(|l| l.as_str() == name)
                    && let Some(cell) = self.env().get(&name).and_then(|v| match v.view() {
                        // A binding cell, or the cell a `:=` of an immutable
                        // value seated: it carries the bind's readonly
                        // decision. A writable decided cell is another
                        // variable's own container (`my $D := $x`), which a
                        // rebind of `$D` must leave alone.
                        ValueView::ContainerRef(cell)
                            if matches!(cell.binding_decision(), Some(Some(_))) =>
                        {
                            Some(cell.clone())
                        }
                        _ => Self::binding_cell_of(v),
                    })
                {
                    let source_kind = self.bind_source_kind(bind_source.as_deref(), &val);
                    let scalar = !name.starts_with(['@', '%', '&']);
                    crate::vm::vm_var_assign_set_local::seat_in_binding_cell(
                        val.clone(),
                        cell,
                        scalar,
                        source_kind,
                    );
                    *ip += 1;
                    return Ok(());
                }
                // A `:=` of a block/mainline `my` lexical captured by an escaped
                // `our` sub: reads resolve through the persisted binding cell
                // (`escaping_our_read`), so seat the new binding in it (#12130).
                if is_rebind
                    && let Some(cell_val) = self.escaping_our_write_cell(code, &name)
                    && let Some(cell) = Self::binding_cell_of(&cell_val)
                {
                    let source_kind = self.bind_source_kind(bind_source.as_deref(), &val);
                    let scalar = !name.starts_with(['@', '%', '&']);
                    crate::vm::vm_var_assign_set_local::seat_in_binding_cell(
                        val.clone(),
                        cell,
                        scalar,
                        source_kind,
                    );
                    *ip += 1;
                    return Ok(());
                }
                // A statement of a class body rebinds a variable of the body that
                // no routine shares yet (`my $x; $x := 5`): the name is as
                // writable as what it is bound to now, as after a `my $x := 5`.
                if is_rebind
                    && bind_source.is_none()
                    && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
                    && name != "_"
                {
                    match Self::rebound_value_kind(&val) {
                        Some(kind) => {
                            self.lexicals.mark_readonly_sym_with(name_sym, kind);
                            val = Self::readonly_value_binding(val, kind);
                        }
                        None => self.lexicals.unmark_readonly_sym(name_sym),
                    }
                }
                // A bare package alias has its own canonical cell. Resolve it
                // before a generic env-cell store can reach the caller's
                // unrelated same-named lexical.
                if !is_bind_ctx
                    && !is_rebind
                    && !fresh_binding_decl
                    && bind_source.is_none()
                    && (self.our_package_scalar_write(&name, &val)
                        || self.our_container_write_over_my(code, &name, name_sym, &val)
                        || self.root_container_out_of_sight_write(&name, name_sym, &val))
                {
                    *ip += 1;
                    return Ok(());
                }
                // (A constant that a routine or its pattern code declares is not
                // the mainline variable of the name, #25706.)
                // Nor is the variable of a package body.
                if !constant_decl
                    && code.package_home(name_sym).is_none()
                    && self.unit_scope_lexical_checked_write(
                        &name,
                        name_sym,
                        &val,
                        is_rebind || converted_to_failure,
                    )?
                {
                    *ip += 1;
                    return Ok(());
                }
                // A genuinely fresh binding (an expression-position `my`, e.g.
                // `if (my $a = 0) {...}`) whose bare name happens to collide
                // with an outer captured lexical's shared `ContainerRef` cell
                // must NOT write through that cell — it is a new variable, not
                // a write to the outer one. `expr_declared_syms` is the
                // compile-time discriminator recorded for exactly this case
                // (deliberately excluding the synthesized `WhateverCode`
                // "promoted" declaration, which DOES belong to the enclosing
                // block and must keep writing through — see
                // `roast/S02-types/whatever.t` #45 /
                // `t/expression-position-my-scope.t` #8). Method bodies are the
                // main beneficiary: a class/role method's `CompiledCode` is
                // registered separately from its enclosing frame, so it never
                // appears in that frame's `closure_compiled_codes` and none of
                // the OTHER `expr_declared_syms`-based protections (capture
                // filter, free-var-write drain) ever run for it — this check is
                // the one that does.
                // Write through ContainerRef: update inner value for env-based variables.
                // Return early to avoid overwriting the ContainerRef in env with a plain value.
                // None of these write-throughs applies to a fresh declaration:
                // the cell, the escaped-`our` binding or the sigilless alias they
                // find by bare name belongs to another binding of the name --
                // possibly a caller frame's, reached through the dynamic chain
                // (a caller's `Str $str is rw` parameter aliases `$str` to its
                // argument's variable, #13007).
                if !is_rebind && !raw_mode && !fresh_binding_decl {
                    // A package block's own `my`, which a read finds in the
                    // package's store ahead of the env: a statement of the body
                    // or a caller may hold its own variable of the name there
                    // (#24036).
                    if !is_bind_ctx
                        && bind_source.is_none()
                        && let Some(arc) = self
                            .package_lexical_store_cell(code, name_sym)
                            .or_else(|| self.package_container_store_cell(code, name_sym))
                    {
                        let val = if converted_to_failure {
                            val
                        } else {
                            self.coerce_container_cell_store(&arc, val)?
                        };
                        crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                            &name, &arc, &val,
                        );
                        *ip += 1;
                        return Ok(());
                    }
                    // A block `my` lexical captured by an escaped `our` sub: reads
                    // resolve through the persisted shared cell (`escaping_our_read`
                    // short-circuits env), so a plain assignment must reach the SAME
                    // cell — a by-name env write would land only on this call's env
                    // copy (or a stale leaked entry) and be dropped on return.
                    if let Some(cell_val) = self.escaping_our_write_cell(code, &name)
                        && let ValueView::ContainerRef(arc) = cell_val.view()
                    {
                        let val = if converted_to_failure {
                            val
                        } else {
                            self.coerce_container_cell_store(&arc, val)?
                        };
                        crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                            &name, &arc, &val,
                        );
                        *ip += 1;
                        return Ok(());
                    }
                    // Check env directly (not through alias resolution to avoid circular lookups)
                    if !is_attr_twigil
                        && let Some(cell_val) = self.env().get(&name).cloned()
                        && let ValueView::ContainerRef(arc) = cell_val.view()
                    {
                        // The cell an escaping closure's capture promoted the
                        // variable to may still hold a deferred `HashEntryRef`
                        // token (`my $r := @a[2]`): the first write
                        // materializes the element -- type-checked against the
                        // container -- and the cell then aliases it (#9488).
                        let inner = arc.load();
                        if !name.starts_with(['@', '%'])
                            && matches!(inner.view(), ValueView::HashEntryRef { .. })
                            && let Some(terminal) = self.entry_terminal(&inner)?
                        {
                            if !self.materialize_entry_in_cell(&arc, &terminal, val.clone())? {
                                let cell = self.materialize_entry_cell(&terminal, val.clone())?;
                                arc.store(Value::container_ref(cell));
                            }
                            *ip += 1;
                            return Ok(());
                        }
                        let val = if converted_to_failure {
                            val
                        } else {
                            self.coerce_container_cell_store(&arc, val)?
                        };
                        // Preserve the inner container's identity (§3): a boxed
                        // captured `@a`/`%h` whole-reassigned here must keep its
                        // backing `Gc` so by-value holders observe the update.
                        if name == "_" {
                            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                                &name, &arc, &val,
                            );
                            // A `$_` boxed for a regex literal's topic capture
                            // (`topic_container_cell`, #9396) is still the topic:
                            // keep its assignment side effects.
                            self.note_rw_map_topic(&val);
                            self.write_topic_to_source_var(code, &val);
                        } else {
                            crate::vm::vm_var_assign_ops::cell_store_giving_up(&name, &arc, val);
                        }
                        // A unit-level `our @a`/`our %h` that a closure captured
                        // is written through its cell, but it is a package
                        // variable too: the store the block-exit refresh of
                        // `our_locals` reads must see the write, or the refresh
                        // puts the stale container back over the live slot.
                        if name.starts_with(['@', '%'])
                            && code.our_locals.iter().any(|(_, q)| q.as_str() == name)
                            && !self.container_of_package_body(name_sym, false)
                        {
                            self.set_our_var(name.clone(), arc.load().into_deref());
                        }
                        *ip += 1;
                        return Ok(());
                    }
                    // Also check alias target for sigilless attributes
                    let alias_key_check = crate::runtime::sigilless_alias_key(&name);
                    if let Some(alias_val) = self.env().get_sym(alias_key_check).cloned()
                        && let ValueView::Str(alias_target) = alias_val.view()
                        && let Some(cell_val) = self.env().get(alias_target.as_str()).cloned()
                        && let ValueView::ContainerRef(arc) = cell_val.view()
                    {
                        let val = if converted_to_failure {
                            val
                        } else {
                            self.coerce_container_cell_store(&arc, val)?
                        };
                        crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                            &name, &arc, &val,
                        );
                        // A dynamic bound `is rw` to the target (`$*a is rw`)
                        // is also a binding of its own, which the parameter's
                        // writeback copies to the target when its routine
                        // returns: it must hold the value too, or that copy
                        // puts the old value back (#13701).
                        if name.starts_with('*') || name.starts_with("$*") {
                            self.set_env_with_main_alias(&name, val);
                        }
                        *ip += 1;
                        return Ok(());
                    }
                    // First write through a missing-key bind reached as a captured
                    // free variable (an env entry holding a `HashEntryRef` deferred
                    // token, e.g. a `\target` bound to `%h{$a;$b;$c}` written from
                    // a closure invoked by name): materialize the path into a
                    // shared `ContainerRef` cell — the SetGlobal counterpart of the
                    // SetLocal / AssignExpr materialization.
                    if !name.starts_with('@')
                        && !name.starts_with('%')
                        && let Some(token) = self.env().get(&name).cloned()
                        && matches!(token.view(), ValueView::HashEntryRef { .. })
                        && let Some(terminal) = self.entry_terminal(&token)?
                    {
                        if !self.materialize_entry_in_captured_cell(
                            &name,
                            name_sym,
                            &terminal,
                            val.clone(),
                        )? {
                            let cell = self.materialize_entry_cell(&terminal, val.clone())?;
                            self.set_env_with_main_alias(&name, Value::container_ref(cell));
                        }
                        *ip += 1;
                        return Ok(());
                    }
                }
                // A plain assignment to an atomic scalar de-registers its shared
                // cell so the next atomic op re-seeds from the freshly-stored
                // value. SetLocal does this at its own store site; SetGlobal is
                // the path taken when the atomic is a captured free variable
                // written from a nested closure frame (e.g. `$r = 0` inside a
                // `subtest {...}` block), and must reset the shared cell too, or
                // a later atomic-fetch-add reads the stale shared value instead
                // of the freshly-assigned one (roast S03-metaops/hyper.t #408).
                if !is_bind_ctx
                    && !is_rebind
                    && self.lexicals.atomic_var_seen()
                    && crate::runtime::atomic_names::atomic_name_possible(&name)
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                    && !name.starts_with('&')
                {
                    let atomic_name = name.strip_prefix('$').unwrap_or(&name).to_string();
                    loan_env!(self, reset_atomic_var_key(&atomic_name));
                }
                // Container identity (§3, splice.t): a plain whole-container
                // *reassignment* of a free/outer `@`/`%` variable reached through
                // SetGlobal (e.g. `@a = ...` inside a nested sub where `@a` is a
                // top-level lexical) must mutate the EXISTING backing container in
                // place, so any by-value holder of the same `Gc` (an `@a` captured
                // into a list `(0, @a)` / a `\param`) observes the update — Raku's
                // stable container identity. Gate on the env already holding a
                // matching container (so a fresh declaration, whose env slot is
                // absent/Nil, keeps fresh identity) and on a plain assignment.
                // A `my @a = …` *declaration* reaching SetGlobal in expression
                // position (`push @a2, my @o = $_`) must NOT reuse the previous
                // iteration's container — each `my` is a fresh array, so a value
                // captured by an earlier iteration keeps its own contents.
                let sg_is_vardecl = self.vardecl_context().get();
                self.vardecl_context().set(false);
                if sg_is_vardecl
                    && !is_bind_ctx
                    && !is_rebind
                    && bind_source.is_none()
                    && (name.starts_with('@') || name.starts_with('%'))
                    && matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
                {
                    // Fresh `my @a`/`my %h` declaration: own a DISTINCT container
                    // (Raku `=` copy semantics), never reuse the prior iteration's
                    // backing `Gc`. Detaching a shared source (`my @o = @b`) also
                    // preserves copy independence.
                    val = crate::vm::vm_var_assign_ops::detach_shared_container(val);
                    // Container-descriptor naming: the declaration names its
                    // fresh container (`@kh.VAR.name` reports "@kh" through any
                    // later pass-by-binding chain). Safe to stamp: the detach
                    // above guarantees an unshared node.
                    if !crate::runtime::utils::has_anon_marker(&name) {
                        val.stamp_descriptor_name(&name);
                    }
                }
                if !is_bind_ctx
                    && !is_rebind
                    && !raw_mode
                    && !sg_is_vardecl
                    && bind_source.is_none()
                    && !crate::runtime::utils::has_anon_marker(&name)
                    && (name.starts_with('@') || name.starts_with('%'))
                {
                    match (self.env().get(&name).map(Value::view), val.view()) {
                        (Some(ValueView::Array(old_gc, _)), ValueView::Array(new_gc, kind))
                            if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) =>
                        {
                            let (old_gc, new_gc, kind) = (old_gc.clone(), new_gc.clone(), kind);
                            val = crate::vm::vm_var_assign_ops::array_inplace_reassign(
                                &old_gc, &new_gc, kind,
                            );
                        }
                        (Some(ValueView::Hash(old_gc)), ValueView::Hash(new_gc))
                            if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) =>
                        {
                            let old_gc = old_gc.clone();
                            val = crate::vm::vm_var_assign_ops::hash_inplace_refill(&old_gc, val);
                        }
                        // No reusable same-typed container already stored under this
                        // name (a first assignment): the `@`/`%` var must own a
                        // DISTINCT container per Raku `=` copy semantics, so detach
                        // from any shared backing `Gc`.
                        (existing, ValueView::Array(..) | ValueView::Hash(..))
                            if !matches!(
                                existing,
                                Some(ValueView::Array(..)) | Some(ValueView::Hash(..))
                            ) =>
                        {
                            val = crate::vm::vm_var_assign_ops::detach_shared_container(val);
                        }
                        _ => {}
                    }
                }
                // A file-scope `my` of the running routine's own compunit lives in
                // its shared cell, NOT under the bare env key: that key belongs to
                // whatever scope loaded the module (see `unit_lexicals`). Writing
                // env as well would re-create the collision the store removes, so
                // this write is exclusive — the env/`our`/shared-var stores below
                // are skipped for it.
                let unit_lexical_write =
                    !constant_decl && self.unit_scope_lexical_write(&name, Some(name_sym), &val);
                // An `our $x` of the package the running routine belongs to is
                // reached by its BARE name from inside that package's own
                // routines (the sub-body state-scope package disables
                // qualification), but the bare env key belongs to whatever
                // scope loaded the module. Writing it is what made a module's
                // `our $s = ...` land on the consumer's same-named `my $s`.
                // The variable's canonical home is the shared cell
                // `DeclareOurScalar` published under the package-qualified
                // name, so write THROUGH that cell and skip the bare-name
                // stores entirely — the same exclusivity `unit_lexical_write`
                // has, for the same reason. A `:=` bind rebinds the name
                // rather than assigning the variable, so it keeps the normal
                // path.
                let our_scalar_write = !unit_lexical_write
                    && !is_bind_ctx
                    && !is_rebind
                    && bind_source.is_none()
                    && self.our_package_scalar_write(&name, &val);
                // A DECLARATION reaching SetGlobal (an expression-position `my`,
                // e.g. `if (my $file = ...)`) creates a fresh binding — it is
                // never a write to a carrier-caller's lexical, so it must not
                // enter the carrier log: the carrier-return writeback would
                // copy the callee's env entry over a same-named caller slot
                // (Text::CSV's `method csv` clobbering the caller's `$file`).
                // Only remove what THIS write would have added: a name already
                // logged by an earlier genuine write stays logged.
                let carrier_logged_before = sg_is_vardecl
                    && self
                        .coherence
                        .carrier_writes
                        .as_ref()
                        .is_some_and(|s| s.contains(name.as_str()));
                // A module's top-level `constant` publishes a package symbol,
                // not a frame lexical: the qualified readers and the stash
                // consult that shared table after the env. Its binding never
                // changes, so the table is its only home -- the frame env and
                // the cross-thread shared store below are skipped, or every
                // frame env of the importing program (and every closure
                // capture of it) carries the qualified name again (ADR-12529
                // phase 1).
                let package_constant = constant_decl
                    && crate::qualified::is_qualified(name_sym)
                    && self.at_module_toplevel()
                    && !self.env().contains_key_sym(name_sym);
                // The bare key of the `our` store is the one of the file.
                let of_package_body = self.container_of_package_body(name_sym, sg_is_vardecl);
                // A term of a package is refused by its spelling.
                if constant_decl
                    && crate::qualified::is_qualified(name_sym)
                    && !name.contains(crate::runtime::term_names::TERM_PREFIX)
                {
                    self.lexicals.mark_package_constant(name_sym);
                }
                if unit_lexical_write || our_scalar_write {
                    // nothing further: the cell is the only home for this name
                } else if package_constant {
                    self.bind_package_symbol(name.clone(), val.clone());
                } else if raw_mode && name.starts_with('@') {
                    // For `constant @x`, bypass set_shared_var's List→Array
                    // normalization so the container type (List) is preserved.
                    self.env_mut().insert(name.clone(), val.clone());
                } else if constant_decl && self.regex_state.in_regex_code_block {
                    // The code of a pattern runs in the scope of its match, and
                    // the variable it finds there is not its constant (#25706).
                    self.set_env_pattern_constant(&name, val.clone());
                } else if constant_decl && self.in_eval_unit_code() {
                    // Nor is a file's variable the constant of an `EVAL`.
                    self.set_env_routine_own(&name, val.clone());
                } else if fresh_binding_decl {
                    // See the `fresh_binding_decl` comment above: this store
                    // must not write through a same-named outer captured
                    // lexical's `ContainerRef` cell either — this helper is
                    // reached (unlike the write-through checks above, which
                    // `vardecl_context` has already been cleared past by the
                    // time this line runs, hence capturing the flag earlier).
                    self.set_env_with_main_alias_fresh_binding(&name, val.clone());
                    // The new variable is no other binding's alias either: hide
                    // an alias the name inherits (a caller's `Str $str is rw`
                    // parameter's, #13007), so a later by-name store to it stays
                    // in this binding.
                    if self.env().contains_key_sym(alias_key) {
                        self.env_mut().remove_sym(alias_key);
                    }
                } else if is_array_hash_attr_twigil
                    && !is_bind_ctx
                    && !is_rebind
                    && bind_source.is_none()
                {
                    // An attribute-twigil env entry can be a temporary
                    // ContainerRef to the current topic's same-named
                    // attribute (for example after `when Series`).  Replace
                    // that mirror instead of writing through it: the
                    // invocant's attribute cell was updated above and is the
                    // authoritative storage for this assignment.
                    self.env_mut().insert_sym_noting(name_sym, val.clone());
                } else if is_rebind
                    && (!is_bind_ctx || name.starts_with(['@', '%']))
                    && !val.is_container_ref()
                {
                    // A rebind to a VALUE is a new binding, not a store: the
                    // by-name write below would go THROUGH the cell the name
                    // holds into the container it was bound to (`my $D := $x;
                    // { $D := 0 }` turned `$x` into 0, #9357). Replace the
                    // entry instead; when the name has a binding cell, the
                    // reseat right after seats the new value in it.
                    self.set_env_with_main_alias_fresh_binding(&name, val.clone());
                } else {
                    self.set_env_with_main_alias(&name, val.clone());
                }
                let had_binding_cell = binding_cell.is_some();
                if let Some(cell) = binding_cell {
                    // A value rebound from a readonly binding (`$m := $p`,
                    // `$p` a parameter) keps that binding's kind.
                    let source_kind = self.bind_source_kind(bind_source.as_deref(), &val);
                    self.reseat_env_binding_cell(name_sym, cell, source_kind);
                }
                if is_rebind {
                    // A rebind changes what the name resolves to, so a cached
                    // resolution of it is stale: TRIR memoizes a routine's free
                    // variable bindings under this generation, and a sibling
                    // routine that ran before the rebind would otherwise keep
                    // pushing into the old container (#11797).
                    self.lexicals.unit_lexical_gen = self.lexicals.unit_lexical_gen.wrapping_add(1);
                }
                if sg_is_vardecl
                    && !carrier_logged_before
                    && let Some(set) = self.coherence.carrier_writes.as_mut()
                {
                    set.remove(name.as_str());
                }
                // Slice F (env<->locals coherence): a callee assigning to a
                // caller-declared dynamic variable (`$*foo = v`) reaches SetGlobal
                // and writes only `env` by name; the caller's local slot was kept
                // coherent solely by the reverse `sync_locals_from_env` pull.
                // Record the dynamic name so the call-site drain writes it through
                // to the caller frame's slot (no-op when the caller has no such
                // slot, e.g. a built-in like `$*OUT` that lives only in `env`).
                if name.starts_with('*') {
                    self.coherence
                        .pending_rw_writeback_sources
                        .push(name.clone());
                }
                // Persist anonymous state variable (`$`) so it survives
                // across closure calls (e.g. `$ ~= $_` in classify block).
                self.sync_anon_state_value(&name, &val);
                // Persist `our`-scoped variables so they survive block-scope
                // restoration (which only preserves env keys that existed
                // before the block).  `::('name')` falls back to this store.
                if !unit_lexical_write && !our_scalar_write && !of_package_body {
                    self.set_our_var(name.clone(), val.clone());
                    // A package-qualified `$` write (`$GLOBAL::G = 1`,
                    // `GLOBAL::<$G> = 1`) creates the package's `$G`; its
                    // store key carries no sigil, so record that it is a
                    // scalar, or an uppercase-leading name lists as a term
                    // `G` and `GLOBAL::<$G>` misses it (#18127, #17364). A
                    // bind (`Foo::<Bar> := 42`) installs a term instead.
                    if !is_bind_ctx && !is_rebind {
                        self.lexicals.note_qualified_scalar_store(&name);
                        // So does an unqualified one: `$c` is no term `c`
                        // (#24732).
                        if !name.starts_with(['@', '%', '&', '*', '\\', '$'])
                            && !crate::qualified::is_qualified(name_sym)
                        {
                            self.lexicals.our_table_mark_term(name_sym, false);
                        }
                    }
                }
                // Eager `our`-alias sync: a package-qualified store (`$Foo::b = v`)
                // must be visible immediately through the lexical alias (`$b`)
                // inside the package, not only after block exit. If a local slot
                // is `our`-linked to this qualified name, refresh it now.
                self.sync_our_local_from_qualified(code, &name, &val);
                // A plain assignment to a package-scope free variable (`our $X`
                // or a `package { my $X }` lexical) reached by bare name from
                // inside a named sub must reach the canonical package store too,
                // otherwise the write lands only on the bare env/our key that the
                // `GetGlobal` read fallback never consults. No-op otherwise.
                if !our_scalar_write {
                    self.writeback_package_scope_var(&name, &val);
                }
                // Track topic mutations for map rw writeback
                if name == "_" && !is_rebind {
                    self.note_rw_map_topic(&val);
                }
                // Sync to shared_vars for cross-thread visibility.
                // Skip for raw_mode @-variables to preserve List kind.
                if !(unit_lexical_write
                    || our_scalar_write
                    || package_constant
                    || raw_mode && name.starts_with('@')
                    || is_attr_twigil)
                {
                    // The mirror writes the bare value over the env entry; a
                    // binding cell the rebind just seated there is what the
                    // NEXT rebind must find (`$s := 7; $s := 17` in a closure).
                    let seated = if had_binding_cell {
                        self.env().get_sym(name_sym).cloned()
                    } else {
                        None
                    };
                    loan_env!(self, set_shared_var(&name, val.clone()));
                    if let Some(seated) = seated {
                        self.env_mut().insert_sym(name_sym, seated);
                    }
                }
                // A fresh declaration is no other binding's alias (#13007).
                let mut alias_name = self
                    .env()
                    .get_sym(alias_key)
                    .filter(|_| !fresh_binding_decl)
                    .and_then(|v| {
                        if let ValueView::Str(name) = v.view() {
                            Some(name.to_string())
                        } else {
                            None
                        }
                    });
                let mut seen_aliases = std::collections::HashSet::new();
                while let Some(current_alias) = alias_name {
                    if !seen_aliases.insert(current_alias.clone()) {
                        break;
                    }
                    self.set_env_with_main_alias(&current_alias, val.clone());
                    self.update_local_if_exists(code, &current_alias, &val);
                    // Sigilless attribute write: mirror an attr-twigil alias (`!x`)
                    // into self's shared cell so a same-method cell-direct read of
                    // the sigilless attr sees the new value (Phase 3 Stage 2c (ii)).
                    // A bind seats the bound container itself (#18356).
                    if is_bind_ctx || is_rebind {
                        let bound = self
                            .env()
                            .get_sym(name_sym)
                            .cloned()
                            .unwrap_or_else(|| val.clone());
                        // A bound plain value leaves the method's own names
                        // readonly too, as the attribute is (#18365).
                        if let Some(cell) = self.bind_self_attr_through_alias(&current_alias, bound)
                        {
                            self.env_mut().insert_sym(name_sym, cell.clone());
                            self.set_env_with_main_alias(&current_alias, cell.clone());
                            self.update_local_if_exists(code, &current_alias, &cell);
                            self.update_local_if_exists(code, &name, &cell);
                        }
                    } else {
                        self.write_self_attr_cell(&current_alias, val.clone());
                    }
                    let next_key = crate::runtime::sigilless_alias_key(&current_alias);
                    alias_name = self.env().get_sym(next_key).and_then(|v| {
                        if let ValueView::Str(name) = v.view() {
                            Some(name.to_string())
                        } else {
                            None
                        }
                    });
                }
                if name == "_" {
                    if is_rebind && self.topic_state.given_topic_depth > 0 {
                        // `$_ := value` replaces this topic's binding; later
                        // writes must not reach its former given/with source.
                        let kind = topic_value_kind
                            .or_else(|| self.bind_source_kind(bind_source.as_deref(), &val));
                        if let Some(kind) = kind {
                            self.lexicals.mark_readonly_sym_with(name_sym, kind);
                        } else if val.is_container_ref() {
                            self.lexicals.unmark_readonly_sym(name_sym);
                        } else {
                            self.lexicals.mark_readonly_sym_with(
                                name_sym,
                                crate::ast::ReadonlyKind::Immutable,
                            );
                        }
                        self.show_rebound_topic_in_slot(code, &val);
                        self.topic_state.given_topic_rebound = true;
                        self.topic_state.topic_source_var = None;
                        self.topic_state.topic_owner = None;
                        self.topic_state.topic_element = None;
                        self.topic_state.topic_container_source = None;
                    } else if is_rebind {
                        // The topic of a `for` that names its source: the
                        // rebound `$_` is no longer that container.
                        self.topic_state.note_topic_rebound();
                    } else {
                        self.write_topic_to_source_var(code, &val);
                    }
                }
                // Reverse alias propagation: find all variables that are
                // bound TO this variable (i.e. `my $x := $name`) and update
                // them so the alias stays in sync.
                //
                // The candidates come from the process-wide reverse index (a
                // superset, see `sigilless_alias_index`), each re-checked
                // against this frame's env overlay -- the same entries the old
                // whole-overlay scan found, without visiting the rest.
                //
                // A rebind (`$name := ...`) installs a new binding and leaves
                // every name bound to the OLD container where it was, so it
                // propagates to none of them (#11797).
                if !is_rebind {
                    let reverse_targets: Vec<String> = crate::sigilless_alias_index::aliases_of(
                        name_sym,
                    )
                    .into_iter()
                    .filter(|var| {
                        matches!(
                            self.env()
                                .overlay_get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(*var))
                                .map(Value::view),
                            Some(ValueView::Str(target)) if target.as_str() == name
                        )
                    })
                    .map(|var| var.as_str().to_string())
                    .collect();
                    for target_var in reverse_targets {
                        // The alias table is process-global (it even reaches the
                        // cross-thread shared store), but an alias only means
                        // anything in the frame that made the binding. Propagate
                        // only to a name THIS frame owns as a slot.
                        //
                        // Without that, `given EXPR -> $y { … }` — which binds its
                        // parameter as `y := _` — left a permanent "`y` aliases the
                        // topic" entry, so *any* later `$_ = …` in *any* frame or
                        // thread overwrote `$y`. `given Cro::HTTP::Client.new ->
                        // $client { await $client.get(…) }` lost `$client` to an
                        // `Expecting` enum value the moment Cro's response parser —
                        // a supply body running `$_ = $expecting; when StatusLine {
                        // … }` — advanced its state, and the next `$client.get`
                        // died with "No such method 'get' for invocant of type
                        // 'Int'". raku keeps them separate too: in `given $v -> $y
                        // { $_ = 5 }`, `$y` is still 1.
                        //
                        // Same-frame aliasing (`my $c := $_; $_ = 5` — `$c` is 5)
                        // is unaffected: `c` is a local of the assigning frame.
                        if self.find_local_slot(code, &target_var).is_none() {
                            continue;
                        }
                        self.set_env_with_main_alias(&target_var, val.clone());
                        self.update_local_if_exists(code, &target_var, &val);
                    }
                }
                // Phase 3 Stage 2b: mirror a whole-container assign to an
                // array/hash attribute (`@!a = (...)`, `%!h = (...)`, and the
                // public `@.a`/`%.h` twigils) into self's shared cell. A scalar
                // attribute is parsed sigil-stripped to the local `!x` and mirrors
                // via the SetLocal path; an array/hash attribute keeps its `@`/`%`
                // sigil and is stored here through SetGlobal, which otherwise never
                // reaches the cell — so the write was silently lost (a same-method
                // `@!a` read goes cell-direct and saw the unchanged default). This
                // is a cheap prefix-check no-op for every non-attribute name.
                self.mirror_attr_env_to_cell(code, *name_idx, None);
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_03(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(p) (see exec_set_var_type).
            OpCode::SetVarType { name_idx, tc_idx } => {
                self.exec_set_var_type(code, ip, *name_idx, *tc_idx, false, false)?;
            }
            // Cost: O(p) (see exec_set_var_type).
            OpCode::SetVarTypeScoped { name_idx, tc_idx } => {
                self.exec_set_var_type(code, ip, *name_idx, *tc_idx, true, false)?;
            }
            // Cost: O(p) (see exec_set_var_type).
            OpCode::SetVarTypeHoisted {
                name_idx,
                tc_idx,
                scoped,
            } => {
                self.exec_set_var_type(code, ip, *name_idx, *tc_idx, *scoped, true)?;
            }
            // Cost: O(1).
            OpCode::SetTopic => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.topic_state.last_topic_value = Some(val.clone());
                // Pre-interned: `insert("_".to_string(), ..)` allocated and
                // re-interned the key on every block value.
                self.env_mut().insert_sym(crate::symbol::wk::topic(), val);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::GetGivenPointyTopic { must_hold } => {
                let topic = self.topic_state.given_pointy_topic_values.last();
                let topic = topic.cloned().unwrap_or(Value::NIL);
                if let Some(name) = must_hold
                    && !Self::holds_container(&topic)
                {
                    let param = format!("${}", crate::vm::vm_value_helpers::const_str(code, *name));
                    return Err(crate::runtime::utils::parameter_rw_not_container(
                        &param, &topic,
                    ));
                }
                self.stack.push(topic);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PushEnterResult => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.enter_result_stack.push(val);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LoadEnterResult => {
                let val = self.enter_result_stack.pop().unwrap_or(Value::NIL);
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LoadOutputResult => {
                let val = self.io.take_output_handle_result().unwrap_or(Value::TRUE);
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(1) (one env probe of `_`).
            OpCode::SaveTopic => {
                let current = self.env().get("_").cloned().unwrap_or(Value::NIL);
                self.topic_state.topic_save_stack.push(current);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::RestoreTopic => {
                if let Some(saved) = self.topic_state.topic_save_stack.pop() {
                    self.env_mut().insert("_".to_string(), saved);
                }
                *ip += 1;
            }
            // Cost: as `finalize_return_with_spec`, plus one owner walk.
            OpCode::CheckBlockReturn(spec) => {
                self.exec_check_block_return_op(code, *spec)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::EnterPointyTopic => {
                let saved_topic = self.env().get("_").cloned().unwrap_or(Value::NIL);
                let saved_source = self.topic_state.take_topic_source();
                self.topic_state
                    .topic_source_save_stack
                    .push((saved_topic, saved_source));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ExitPointyTopic => {
                if let Some((saved_topic, saved_source)) =
                    self.topic_state.topic_source_save_stack.pop()
                {
                    self.env_mut().insert("_".to_string(), saved_topic.clone());
                    if let Some(slot) = self.find_topic_local_slot(code) {
                        self.locals[slot] = saved_topic;
                    }
                    self.topic_state.restore_topic_source(saved_source);
                }
                *ip += 1;
            }

            // -- Arithmetic --
            // Cost: O(1) on Int/Num/Rat operands; O(d) on BigInt, d = digits (a Str operand is
            // numified first, O(n)); plus one `$*RAT-OVERFLOW` dynamic lookup when an operand is
            // already Rat/BigRat (`Interpreter::rat_overflow_scope_for`).
            OpCode::Add => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_add_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) on Int/Num/Rat operands; O(d) on BigInt, d = digits; plus one
            // `$*RAT-OVERFLOW` dynamic lookup when an operand is already Rat/BigRat.
            OpCode::Sub => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_sub_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) on Int/Num/Rat operands; O(d1*d2) on BigInt, d = digits of each operand;
            // plus one `$*RAT-OVERFLOW` dynamic lookup when an operand is already Rat/BigRat.
            OpCode::Mul => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_mul_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::NativeIntArithmetic { op, unsigned } => {
                self.exec_native_int_arithmetic_op(*op, *unsigned)?;
                *ip += 1;
            }
            // Cost: O(1) on Int/Num/Rat operands (plus a gcd); O(d1*d2) on BigInt operands; plus
            // one `$*RAT-OVERFLOW` dynamic lookup when an operand is already Rat/BigRat.
            OpCode::Div => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_div_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) on Int/Num/Rat operands; O(d1*d2) on BigInt operands.
            OpCode::Mod => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_mod_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) for Int ** Int with exponent <= 30 (fast path); otherwise bigint
            // exponentiation by squaring, O(M(d) log k) (measured on par with Rakudo); plus one
            // `$*RAT-OVERFLOW` dynamic lookup when an operand is already Rat/BigRat.
            OpCode::Pow => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_pow_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (O(n) to numify a Str operand, O(d) on BigInt).
            OpCode::Negate => {
                self.with_named_operand_site(code, *ip, |vm| vm.exec_negate_op())?;
                if !code.native_divisions.is_empty() {
                    self.wrap_native_negation(code, *ip);
                }
                *ip += 1;
            }
            // Cost: O(1) (O(d) on BigInt).
            OpCode::IntBitNeg => {
                self.exec_int_bit_neg_op()?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::BoolBitNeg => {
                self.exec_bool_bit_neg_op();
                *ip += 1;
            }
            // Cost: O(n), n = bytes of a Buf operand.
            OpCode::StrBitNeg => {
                self.exec_str_bit_neg_op();
                *ip += 1;
            }
            // Cost: O(e), e = elements slipped (copied into the Slip; a deferred Seq or gather
            // or a lazy list that ends is pulled first).
            OpCode::MakeSlip => {
                self.exec_make_argument_slip_op()?;
                *ip += 1;
            }
            // Cost: O(1), plus O(p) for the p positionals of a capture or match.
            OpCode::SlipPositionals => {
                self.exec_slip_positionals_op();
                *ip += 1;
            }
            // Cost: O(e + d), e = elements slipped, d = `depth` (the entries
            // above it move down and back).
            OpCode::MakeSlipAt(depth) => {
                self.exec_make_slip_at_op(*depth as usize)?;
                *ip += 1;
            }
            // Cost: O(e + d), as `MakeSlipAt`.
            OpCode::MakeListSlip(depth) => {
                self.exec_make_list_slip_op(*depth as usize)?;
                *ip += 1;
            }
            // Cost: O(e), e = elements of the Array (each one promoted to a cell the first time).
            OpCode::ArrayElementCells(depth) => {
                self.fetch_proxied_aggregate(*depth as usize)?;
                self.exec_array_element_cells_op(*depth as usize);
                *ip += 1;
            }
            // Cost: O(e), e = elements of the slipped Array or Hash.
            OpCode::CaptureSlipCells => {
                self.exec_capture_slip_cells_op()?;
                *ip += 1;
            }
            // Cost: the callee lookup of `MarkRwArgRefContextCallee`, plus O(e) as
            // `ArrayElementCells` when the callee binds containers.
            OpCode::SlipArgCells(slip) => {
                self.exec_slip_arg_cells_op(code, slip)?;
                *ip += 1;
            }
            // Cost: O(e), e = elements of a multi-item returned Slip (copied into an Array).
            OpCode::NormalizeReturnSlip => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let normalized = match val.view() {
                    ValueView::Slip(items) => match items.len() {
                        0 => val.clone(),
                        1 => items[0].clone(),
                        _ => Value::array(items.to_vec()),
                    },
                    _ => val,
                };
                self.stack.push(normalized);
                *ip += 1;
            }
            // Cost: O(e), e = elements of the list taken apart; a bind when a parameter has a condition.
            OpCode::UnpackCheck { min, max, rw } => {
                let sig = self.stack.pop().unwrap_or(Value::NIL);
                let value = self.stack.pop().unwrap_or(Value::NIL);
                self.check_unpack(&value, &sig, *min, *max, *rw)?;
                self.stack.push(Value::NIL);
                *ip += 1;
            }
            // Cost: O(e), e = elements of the list taken apart.
            OpCode::UnpackFits { min, max, rw } => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let fits = crate::runtime::unpack_check::unpack_fits(&value, *min, *max, *rw);
                self.stack.push(Value::truth(fits));
                *ip += 1;
            }
            // Cost: O(1) expected for a Pair or a Hash; else the value's `Capture`.
            OpCode::UnpackNamed { name_idx, exists } => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let name = code.constants[*name_idx as usize].as_str().unwrap_or("");
                let part = self.unpack_named_part(&value, name, *exists)?;
                self.stack.push(part);
                *ip += 1;
            }
            // Cost: O(e), e = elements of a Slip operand (copied into a Seq); O(1) otherwise.
            OpCode::DeSlip => {
                // A `.Slip`/`slip(...)` VALUE handed to a `**@`-slurpy consumer
                // (say/put/print/note) stays a single argument and gists as a
                // list `(...)`. Demote it to a Seq so the consumer's Slip-flatten
                // pass leaves it whole; `|EXPR` pipe-slips skip this op and still
                // flatten. Non-slip values pass through untouched.
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let demoted = match val.view() {
                    // A lazy-tail Slip demotes to the lazy list it reifies
                    // from (#13117).
                    ValueView::Slip(_) if val.is_lazy_tail_slip() => {
                        Self::lazy_slip_receiver(val, "list")
                    }
                    ValueView::Slip(items) => Value::seq(items.iter().cloned().collect()),
                    _ => val,
                };
                self.stack.push(demoted);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ElementReplaced => {
                let now = self.stack.pop().unwrap_or(Value::NIL);
                let result = self.stack.pop().unwrap_or(Value::NIL);
                let before = self.stack.pop().unwrap_or(Value::NIL);
                let same = match (before.view(), now.view()) {
                    (
                        ValueView::Instance { attributes: a, .. },
                        ValueView::Instance { attributes: b, .. },
                    ) => crate::gc::Gc::ptr_eq(&a, &b),
                    _ => false,
                };
                self.stack.push(result);
                self.stack.push(Value::truth(!same));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::DerefResult if self.stack.last().is_some_and(Value::is_parameter_scalar) => {
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::DerefContainer | OpCode::DerefResult => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                // An element of a `Buf` (`.value++ for $buf.pairs`) is held by
                // a reference in place of a cell.
                let val = val.into_deref();
                let held = crate::runtime::native_pos_ref::fetch_native_pos_ref(&val);
                let val = held.unwrap_or(val);
                // The location of an absent element (`method AT-KEY($k)
                // { callsame }` of a missing key) reads as its default.
                self.stack
                    .push(if matches!(val.view(), ValueView::HashEntryRef { .. }) {
                        val.hash_entry_read()
                    } else {
                        val
                    });
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::Decont => {
                self.exec_decont_op();
                *ip += 1;
            }
            // Cost: O(e), e = elements of the list-assignment RHS (snapshotted by value).
            OpCode::DecontListElems => {
                self.exec_decont_list_elems_op()?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::Itemize => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.push(Self::itemize_value(val));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ItemArgContainer(source) => {
                self.exec_item_arg_container_op(code, *source);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ItemContainer(source) => {
                self.exec_item_container_op(code, *source);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ItemizeContainer => {
                self.exec_itemize_container_op(code);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ItemizeArg => {
                let binds = self.item_arg_container().take();
                let held = self.stack.last().filter(|v| v.is_container_ref());
                // What can be iterated is an item of its own (`$(1, 2)`).
                let own_item = held
                    .map(Value::deref_container)
                    .filter(crate::vm::vm_item_arg_container::is_iterable_item);
                if let Some(item) = own_item {
                    self.stack.pop();
                    self.stack.push(Self::itemize_value(item));
                } else if held.is_none() {
                    let item = Self::itemize_value(self.stack.pop().unwrap_or(Value::NIL));
                    // `$.attr` is `$(self.attr)`: a value the accessor
                    // returned is in a container of the item's own.
                    self.stack.push(if binds {
                        Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                            item,
                        )))
                    } else {
                        item
                    });
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::IndexBindValue => {
                let sources = self.stack.pop().unwrap_or(Value::NIL);
                let sources = self.writable_bind_sources(sources);
                let value = self.stack.pop().unwrap_or(Value::NIL);
                // The cell of a captured read-only parameter stands for its
                // value, as the parameter's name does.
                let (sources, value) = if value.is_readonly_cell()
                    || Self::names_element_without_container(&sources, &value)
                {
                    (
                        Value::array(vec![Value::str(String::new())]),
                        value.into_deref(),
                    )
                } else {
                    (sources, value)
                };
                let (sources, value) = self.own_bind_source(code, sources, value);
                // The call-site `VarRef` tag is provenance; the marker carries
                // the variable's value or cell. A sigilless term (`Mu \v`)
                // names the container it was bound to, so the bind takes that
                // cell, as `key => v` does (#21067).
                let value = self.index_bind_source_value(code, value);
                self.topic_state.bound_missing_element =
                    self.missing_element_of_bind(&value, &sources);
                self.stack
                    .push(crate::vm::vm_var_assign_ops::bind_index_marker(
                        value, sources,
                    ));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::DeitemizeZen => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.push(Self::zen_slice_value(val));
                *ip += 1;
            }
            // Cost: O(1) for a typed/contained aggregate; otherwise one `.list` method call.
            OpCode::DeitemizeForBind => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let deitemized = self.deitemize_for_bind(val)?;
                self.stack.push(deitemized);
                *ip += 1;
            }
            // Cost: O(1) (one slot read or one env probe).
            OpCode::ForReboundSource {
                name_idx,
                tag_idx,
                slot,
            } => {
                if self.variable_has_no_container(code, *name_idx, *slot)
                    && let Some(ValueView::Array(items, _)) = self.stack.last().map(Value::view)
                    && let [item] = items.items()
                {
                    let held = item.deref_container().deitemize_element();
                    self.stack.pop();
                    if held.is_array_view_value() {
                        self.topic_state.container_ref_var = Some((
                            code.const_sym(*tag_idx),
                            *slot,
                            self.container_tag_frame(code),
                        ));
                    }
                    self.stack.push(held);
                }
                *ip += 1;
            }
            // Cost: O(1) (one slot read or one env probe).
            OpCode::ListInfixItem { variable, slot } => {
                let list = self.stack.pop().unwrap_or(Value::NIL);
                let operand = self.list_infix_item(code, *variable, *slot, list);
                self.stack.push(operand);
                *ip += 1;
            }
            // Cost: O(1) (one slot-tag or env probe; an Instance/Mixin operand adds a method-table probe).
            OpCode::ItemizeVar { name_idx, slot } => {
                // Itemize a scalar variable's value for `@a = $var`, UNLESS the
                // scalar was bound (`:=`) to a Positional. A bound scalar is not
                // a Scalar container, so its value must flatten on `@`-assignment.
                let val = self.stack.pop().unwrap_or(Value::NIL);
                // A slot-only local already carries the answer on its value:
                // `=` itemizes an Array/Hash, while `:=` keeps the aggregate
                // unitemized. The tag travels with snapshots and cross-frame
                // writes, so no second mutable cache can go stale. Other
                // value kinds and names still use the env marker.
                let is_bound_decont = self.variable_has_no_container(code, *name_idx, *slot);
                let result = if is_bound_decont {
                    val
                } else {
                    match val.view() {
                        // A scalar holding a Set/Bag/Mix assigned to an `@`
                        // variable stays a single item (`my $h = set(...); my @a
                        // = $h` -> `@a.elems == 1`). These have no itemized
                        // container kind, so wrap them in a Scalar — but ONLY on
                        // this `@`-assignment path, not in general `$(...)`
                        // itemization (which must not leak the wrapper into set
                        // ops). A Hash uses its `itemized` flag (no wrapper).
                        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                            Value::scalar(val)
                        }
                        // A scalar holding a Range assigned to an `@` variable
                        // stays a single item (`my $r = 1..5; my @a = $r` ->
                        // `@a.raku eq "[1..5,]"`). Like Set/Bag/Mix, a Range has
                        // no itemized container kind, so wrap it in a Scalar on
                        // this `@`-assignment path so it does not flatten.
                        ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. } => Value::scalar(val),
                        // So does one holding a lazy Seq.
                        ValueView::LazyList(_) => Value::scalar(val),
                        // A scalar holding an instance an `@`-assignment would
                        // otherwise DECOMPOSE — a `does Iterable` class with its
                        // own `iterator`, or an `is Array`/`is List` subclass —
                        // stays a single item for the same reason as the arms
                        // above: it is Positional but has no itemized container
                        // kind of its own. `my $c = SA.new(3,2,1,4); my @w = $c`
                        // is `[[3, 2, 1, 4],]` in rakudo, while the unitemized
                        // `my @u = @a` over a bound one is `[3, 2, 1, 4]`.
                        ValueView::Instance { .. }
                            if self.instance_decomposes_on_array_assign(&val)
                                // An `is Hash` one is the list of its pairs.
                                || val.instance_has_hash_storage() =>
                        {
                            Value::scalar(val)
                        }
                        // A role mixed into a list (`my $l = (1, 2) but R`)
                        // flattens on `@`-assignment like the bare list
                        // (`coerce_to_array`), so held in a scalar it stays one
                        // item, as an itemized list does.
                        ValueView::Mixin(inner, _)
                            if matches!(
                                inner.view(),
                                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
                            ) || self.types.mixin_composes_method(&val, "iterator")
                                // `Q.new but R` over an Iterable class (#15973).
                                || self.instance_decomposes_on_array_assign(inner) =>
                        {
                            Value::scalar(val)
                        }
                        _ => Self::itemize_value(val),
                    }
                };
                self.stack.push(result);
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_04(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(e), e = flattened elements (a Range operand is expanded).
            OpCode::FlattenSlurpy { bare } => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let mut items = Vec::new();
                if *bare {
                    items.push(Value::bound_element(val));
                } else if crate::runtime::utils::value_is_itemized_container(&val) {
                    items.push(val);
                } else {
                    crate::vm::vm_value_helpers::flatten_value_for_slurpy(&val, &mut items);
                }
                self.stack.push(Value::real_array(items));
                *ip += 1;
            }

            // -- Logic / coercion --
            // Cost: O(1) for most values; a not-yet-run `.map`/`.grep` Seq pulls one
            // element, one callback per source element up to its first result
            // (see eval_truthy).
            OpCode::Not => {
                self.exec_not_op()?;
                *ip += 1;
            }
            // Cost: O(k) for a Junction of k eigenstates (nested ones included),
            // otherwise as `Not`.
            OpCode::NotThreaded => {
                self.exec_not_threaded_op();
                *ip += 1;
            }
            // Cost: O(1) for most values; a not-yet-run `.map`/`.grep` Seq pulls one
            // element, one callback per source element up to its first result
            // (see eval_truthy).
            OpCode::BoolCoerce => {
                self.sync_source_line(code, *ip);
                self.exec_bool_coerce_op()?;
                *ip += 1;
            }
            // Cost: O(c), c = the chunk's container-ref capture names (a linear
            // `Vec::contains`), O(1) when it has none.
            OpCode::WrapVarRef {
                name_idx,
                slot,
                upvalue,
            } => {
                if matches!(code.ops.get(*ip + 1), Some(OpCode::CaptureVarCell))
                    && self.hand_out_light_tail_scalar(code, *ip, *name_idx, *slot, *upvalue)
                {
                    *ip += 1;
                    return Ok(());
                }
                if *slot == u32::MAX && self.hand_out_light_list_item(code, *ip, *upvalue) {
                    *ip += 1;
                    return Ok(());
                }
                if *slot == u32::MAX
                    && matches!(code.ops.get(*ip + 1), Some(OpCode::MakePair))
                    && (self.pair_takes_copied_topic(code, *ip, *name_idx)
                        || self.try_capture_env_topic_for_pair(code, *name_idx))
                {
                    *ip += 1;
                    return Ok(());
                }
                // A conditional's arm (`v => (c ?? $x !! 0)`) jumps to the op
                // that takes what it chose.
                let mut next = *ip + 1;
                while let Some(OpCode::Jump(target)) = code.ops.get(next)
                    && let Ok(target) = usize::try_from(*target)
                    && target > next
                {
                    next = target;
                }
                // `=>` below a `use` asks for an imported operator first.
                if let Some([OpCode::LexImportInfix { .. }, OpCode::MakePair]) =
                    code.ops.get(next..next + 2)
                {
                    next += 1;
                }
                // The value of a named argument `:$x`: the next op turns the
                // VarRef into the variable's cell, so no binder reads the
                // declared type it would otherwise carry (#19399).
                let named_arg = matches!(
                    code.ops.get(next),
                    Some(OpCode::MakeNamedArg {
                        readonly: false,
                        ..
                    })
                );
                let captures_topic = matches!(
                    code.ops.get(next),
                    Some(
                        OpCode::MakePair
                            | OpCode::MakeNamedArg {
                                readonly: false,
                                ..
                            }
                            | OpCode::CaptureVarCell
                            | OpCode::CaptureRwArgCell
                            | OpCode::MarkSigillessBindSource
                    )
                );
                // A scalar `:=` declaration marks the bind only after its
                // source has been evaluated. At this WrapVarRef the topic
                // still needs its element cell, even though the mark has not
                // executed yet (#19738).
                let declares_scalar_bind = matches!(
                    code.ops.get(next..next + 3),
                    Some([
                        OpCode::MarkBindContext,
                        OpCode::MarkVarDeclContext,
                        OpCode::MarkScalarBindContext
                    ])
                );
                let binds_scalar = declares_scalar_bind
                    || matches!(
                        code.ops.get(next..next + 2),
                        Some([OpCode::MarkVarDeclContext, OpCode::MarkScalarBindContext])
                    );
                if binds_scalar && self.hand_on_term_aggregate(code, *name_idx, *slot)
                    || matches!(code.ops.get(next), Some(OpCode::MakePair))
                        && self.hand_on_result_aggregate(code, *name_idx, *slot)
                {
                    *ip += 1;
                    return Ok(());
                }
                // The source of a `:=`; a call takes its arguments by name.
                let bind_source =
                    matches!(
                        code.ops.get(next),
                        Some(
                            OpCode::MarkBindContext
                                | OpCode::MarkVarDeclContext
                                | OpCode::MarkSigillessBindSource
                                | OpCode::SetLocal(_)
                                | OpCode::SetGlobal(..)
                        )
                    ) || matches!(code.ops.get(next + 1), Some(OpCode::IndexBindValue));
                if *slot == u32::MAX
                    && bind_source
                    && *ip > 0
                    && matches!(code.ops[*ip - 1], OpCode::ContainerizePair)
                    && let Some(cell) = self
                        .outer_store_bind_source(code, *name_idx)
                        .or_else(|| self.hidden_bind_source(code, *name_idx, *upvalue))
                {
                    self.stack.pop();
                    self.stack.push(cell);
                    *ip += 1;
                    return Ok(());
                }
                // `my $q := do { $x }`, `($x if 1).push(3)` in a closure: the
                // name may find no variable, or another one.
                if *slot == u32::MAX
                    && matches!(code.ops.get(next), Some(OpCode::CaptureVarCell))
                    && let Some(cell) = self.hidden_store_cell(code, *name_idx).or_else(|| {
                        (*upvalue != u32::MAX)
                            .then(|| self.hidden_bind_source(code, *name_idx, *upvalue))
                            .flatten()
                    })
                    && !cell.with_deref(Value::is_proxy_value)
                {
                    // A constant has no container: the value stays.
                    if !cell.is_readonly_cell() {
                        self.stack.pop();
                        self.stack.push(cell);
                    }
                    *ip += 1;
                    return Ok(());
                }
                let scalar_bind_source = declares_scalar_bind
                    || matches!(
                        code.ops.get(next),
                        // `my \y := $_`, `my \y := $($_)` (#24488).
                        Some(OpCode::MarkSigillessBindSource | OpCode::ItemizeContainer)
                    );
                self.exec_wrap_var_ref_op_fetching(
                    code,
                    (*name_idx, *slot, *upvalue),
                    named_arg,
                    captures_topic,
                    scalar_bind_source,
                )?;
                if *slot == u32::MAX
                    && !captures_topic
                    && !matches!(
                        code.ops.get(next),
                        Some(
                            OpCode::MakeNamedArg { .. }
                                | OpCode::MarkBindContext
                                | OpCode::MarkVarDeclContext
                                | OpCode::MarkScalarBindContext
                                | OpCode::MarkParamRawBindContext
                                | OpCode::MarkRebindContext { .. }
                                // The target of a method assignment.
                                | OpCode::ReplaceBelow(_)
                        )
                    )
                {
                    self.seal_term_value_argument(code.const_sym(*name_idx));
                }
                *ip += 1;
            }
            // Cost: O(1) with the compiler's slot hint; O(L) by-name locals fallback.
            OpCode::CaptureVarCell => {
                self.exec_capture_var_cell_op(code);
                *ip += 1;
            }
            // Cost: O(1) with the compiler's slot hint; O(L) by-name locals fallback.
            OpCode::ListOfVariable { name_idx, slot } => {
                self.exec_list_of_variable_op(code, *name_idx, *slot)?;
                *ip += 1;
            }
            // Cost: O(1) with the compiler's slot hint; O(L) by-name locals fallback.
            OpCode::CaptureRwArgCell => {
                self.exec_capture_rw_arg_cell_op(code);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkReadonlyRwTail => {
                self.exec_mark_readonly_rw_tail_op();
                *ip += 1;
            }
            // Cost: O(1) (attribute map probes).
            OpCode::AttrContainerRef(name_idx) => {
                self.exec_attr_container_ref_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(a + m), a = the class's attributes, m = its MRO length.
            OpCode::PublicRwAttrContainerRef(name_idx) => {
                self.exec_public_rw_attr_container_ref_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(a + m), a = the class's attributes, m = its MRO length.
            OpCode::ForAccessorItem(name_idx) => {
                self.exec_for_accessor_item_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) once memoized for the current registry generation.
            OpCode::BindsWithoutScalar(type_idx) => {
                let bare = self.user_type_skips_item_wrap_sym(code.const_sym(*type_idx));
                self.stack.push(Value::truth(bare));
                *ip += 1;
            }
            // Cost: O(1) (attribute map probes).
            OpCode::ResolveAttrRwCandidate(name_idx) => {
                self.exec_resolve_attr_rw_candidate_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkBindContext => {
                self.bind_context().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkParamRawBindContext => {
                self.param_raw_bind_context().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkScalarBindContext => {
                self.scalar_bind_context().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkRebindContext { .. } => {
                self.rebind_context().set(true);
                *ip += 1;
            }
            // Cost: O(n) when the invocant is a reified Seq of n elements (the
            // elements are moved into the replacement Seq), O(1) otherwise.
            OpCode::ConsumeReifiedSeq => {
                self.exec_consume_reified_seq_op()?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkAccessorRefContext => {
                self.accessor_ref().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkValuesReadContext => {
                self.mark_values_read();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkLvalueInvocantRefContext(method_name_idx) => {
                // ADR-0067's E6 producer: only a raw-invocant callee can consume
                // the container this asks for, so ask slice 3a's filter first.
                // See the opcode's doc comment.
                let raw_callee_possible = match method_name_idx {
                    Some(idx) => crate::runtime::raw_invocant::native_method_boxes_lvalue_invocant(
                        crate::vm::vm_value_helpers::const_str(code, *idx),
                    ),
                    // A dynamic method name is only knowable at run time; pass.
                    None => true,
                };
                // The user half reads slice 3b's lock-free mirror of
                // `Registry::any_raw_invocant_method` rather than the flag
                // itself: both are raised by the same writer, and this op runs
                // per `$obj.acc.m = v`, where a registry read-lock acquisition
                // is not worth paying for a question that is almost always no.
                if raw_callee_possible
                    || crate::runtime::raw_invocant::any_raw_invocant_method_possible()
                {
                    self.accessor_ref().set(true);
                }
                *ip += 1;
            }
            // Cost: O(k*q), k = registered candidates of the callee's base name (indexed
            // lookup), q = their parameters; O(1) for an ordinary single sub.
            OpCode::MarkRwArgRefContext {
                callee_idx,
                positional,
            } => {
                // ADR-0067's argument producer: only a parameter that binds the
                // caller's container can consume what this asks for, so resolve
                // the question against the callee's declaration before paying
                // for an attribute promotion. See the opcode's doc comment.
                // The callee name is a string constant, so its `Symbol` is an
                // indexed load out of `const_syms` (#7736) -- taking it here
                // drops both the per-op `String` and the re-intern the
                // `&str` entry point would do (#7766).
                let positional =
                    crate::runtime::rw_arg_container::accessor_positional(*positional) as usize;
                let callee_sym = code.const_sym(*callee_idx);
                let callee = crate::vm::vm_value_helpers::const_str(code, *callee_idx).to_string();
                // A routine declared inside a routine is in no registry
                // (ADR-0113): the chunk's own routine answers for it.
                let binds = match self.frame_lexical_call_def(code, *callee_idx) {
                    Some(def) => crate::runtime::rw_arg_container::routine_binds_container_at(
                        def, positional,
                    ),
                    None => {
                        self.named_routine_binds_container_at_sym(&callee, callee_sym, positional)
                    }
                };
                if binds {
                    self.accessor_ref().set(true);
                }
                self.item_arg_container().set(binds);
                *ip += 1;
            }
            // Cost: O(1), plus a capture per routine the code declares in the scope, and
            // with one the call at ip + 1.
            OpCode::EvalSite(scope) => {
                *ip = self.exec_eval_site(code, *ip, *scope, compiled_fns)?;
            }
            // Cost: O(1) behind the program-wide filter; a method callee then resolves the
            // method along the invocant's MRO, O(m).
            OpCode::MarkRwArgRefContextCallee(mark) => {
                // The same producer for a callee with no compile-time name: the
                // callee itself is on the stack (or is a named code variable),
                // so the gate asks its real signature. See the opcode's doc.
                let binds = self.rw_arg_callee_takes_accessor(code, mark);
                if binds {
                    self.accessor_ref().set(true);
                }
                self.item_arg_container().set(binds);
                *ip += 1;
            }
            // Cost: O(1) (plus a copy of the name when the mark is set).
            OpCode::MarkArrayShareSource(name_idx) => {
                self.exec_mark_array_share_source_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkConstantContext => {
                self.constant_context().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkExplicitInitializerContext => {
                self.explicit_initializer_context().set(true);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkVarDeclContext => {
                self.vardecl_context().set(true);
                // An unfused declaration store re-checks its value itself.
                self.decl_typechecked_context().set(false);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkShapedDeclContext => {
                self.shaped_decl_context().set(true);
                *ip += 1;
            }
            // Cost: O(1); a Seq held elsewhere too costs its pull.
            OpCode::StashVarDeclInit {
                keep_raw,
                hash,
                trait_name_idx,
            } => {
                self.trait_init_context().set(true);
                if *keep_raw {
                    self.keep_stack_top_seq_for_stores(if *hash { '%' } else { '@' })?;
                }
                // The copy goes below the value the next store pops, for the
                // `ApplyVarTrait { raw_init: true }` the compiler emitted.
                if *keep_raw && let Some(top) = self.stack.last().cloned() {
                    let tied = *hash
                        && self.trait_ties_hash(crate::vm::vm_value_helpers::const_str(
                            code,
                            *trait_name_idx,
                        ));
                    self.stack.push(if tied {
                        Value::hash(crate::value::ValueMap::default())
                    } else {
                        top
                    });
                }
                *ip += 1;
            }

            // -- String --
            // Cost: amortized O(n2) when the left Str is held by nothing else; O(1)
            // when the result is built as strands (ADR-0120); O(n1 + n2) for a
            // result under `STRAND_MIN_BYTES` (see exec_concat_op).
            OpCode::Concat => {
                self.sync_source_line(code, *ip);
                // #11217: a render truncated by a stack overflow raises.
                crate::value::render_guard::check_render(self.exec_concat_op())?;
                *ip += 1;
            }

            // -- Numeric comparison --
            // Cost: O(1) on scalars and on two Array/List/Seq operands (lengths are
            // compared in place); O(e) on a Range operand (see num_eq_values).
            OpCode::NumEq => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_eq_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: as NumEq: O(1) on scalars and Array/List/Seq operands, O(e) on a
            // Range operand.
            OpCode::NumNe => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_ne_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (native operands).
            OpCode::NumNeNative(flags) => {
                let flags = *flags;
                self.exec_num_ne_native_op(flags)?;
                *ip += 1;
            }
            // Cost: O(1) (a list operand numifies to its element count).
            OpCode::NumLt => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_lt_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (a list operand numifies to its element count).
            OpCode::NumLe => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_le_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (a list operand numifies to its element count).
            OpCode::NumGt => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_gt_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (a list operand numifies to its element count).
            OpCode::NumGe => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_num_ge_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) (plus one `$*TOLERANCE` dynamic lookup).
            OpCode::ApproxEq => {
                self.exec_approx_eq_op()?;
                *ip += 1;
            }
            // Cost: O(p + n), p = deferred index path steps, n = compared Str length.
            OpCode::ContainerEq(flags) => {
                let flags = *flags;
                self.exec_container_eq_op(flags);
                *ip += 1;
            }
            // Cost: O(a), a = length of the `:=` alias chains resolved for both names.
            OpCode::ContainerEqNamed {
                left_name_idx,
                right_name_idx,
                left_slot,
                right_slot,
            } => {
                self.exec_container_eq_named_op(
                    code,
                    (*left_name_idx, *left_slot),
                    (*right_name_idx, *right_slot),
                );
                *ip += 1;
            }
            // Cost: O(a), a = length of the name's `:=` alias chain.
            OpCode::ContainerEqDeconted { name_idx } => {
                self.exec_container_eq_deconted_op(code, *name_idx);
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_05(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(1).
            OpCode::ContainerEqRaw => {
                self.exec_container_eq_raw_op();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ContainerEqRawAggregate => {
                self.exec_container_eq_raw_aggregate_op();
                *ip += 1;
            }

            // -- String comparison --
            // Cost: O(p), p = common prefix; O(1) when the lengths differ (see
            // exec_str_eq_op).
            OpCode::StrEq => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_eq_op())?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix; O(1) when the lengths differ (see
            // exec_str_ne_op).
            OpCode::StrNe => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_ne_op())?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix; O(1) when the lengths differ, as
            // `StrEq` (see exec_str_eq_local_const_op).
            OpCode::StrEqLocalConst {
                slot,
                const_idx,
                negate,
            } => {
                self.exec_str_eq_local_const_op(code, *slot, *const_idx, *negate, *ip)?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix; O(1) for `eq`/`ne` when the
            // lengths differ (see exec_str_cmp_locals_op).
            OpCode::StrCmpLocals { left, right, kind } => {
                self.exec_str_cmp_locals_op(code, *left, *right, *kind, *ip)?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix (see str_cmp_values).
            OpCode::StrLt => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_cmp_op(StrCmp::Lt))?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix (see str_cmp_values).
            OpCode::StrGt => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_cmp_op(StrCmp::Gt))?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix (see str_cmp_values).
            OpCode::StrLe => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_cmp_op(StrCmp::Le))?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix (see str_cmp_values).
            OpCode::StrGe => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_str_cmp_op(StrCmp::Ge))?;
                *ip += 1;
            }

            // -- Three-way comparison --
            // Cost: O(1) for Int/Num operands; O(b) for BigInt/Rat, b = digits
            // (see spaceship_values).
            OpCode::Spaceship => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_spaceship_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) numeric; O(min(e1, e2)) for list operands; O(p) for Str
            // operands, p = common prefix (borrowed in spaceship_ordering).
            OpCode::Before | OpCode::After => {
                let is_before = matches!(code.ops[*ip], OpCode::Before);
                self.exec_before_after_op(is_before)?;
                *ip += 1;
            }
            // Cost: O(1) numeric; O(min(e1, e2)) for list operands (a Range
            // compared with a list is expanded, O(r)); O(p) for Str operands,
            // p = common prefix (borrowed in spaceship_ordering).
            OpCode::Cmp => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_cmp_op())?;
                *ip += 1;
            }
            // Cost: O(n1 + n2), n = chars of each operand (stringified, then
            // collation keys built), plus one `$*COLLATION` dynamic lookup.
            OpCode::Coll => {
                self.exec_coll_op()?;
                *ip += 1;
            }
            // Cost: O(n1 + n2), n = chars of each operand (stringified, then
            // collation keys built).
            OpCode::Unicmp => {
                self.exec_unicmp_op()?;
                *ip += 1;
            }
            // Cost: O(p), p = common prefix (see exec_leg_op).
            OpCode::Leg => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_leg_op())?;
                *ip += 1;
            }

            // -- Identity/value equality --
            // Cost: O(1) (see identical_values; O(k) for a Capture operand,
            // k = its elements).
            OpCode::StrictEq => {
                self.exec_strict_eq_op()?;
                *ip += 1;
            }
            // Cost: as StrictEq (see exec_strict_ne_op).
            OpCode::StrictNe => {
                self.exec_strict_ne_op()?;
                *ip += 1;
            }
            // Cost: O(1) on a length mismatch of two Array/List operands, O(i) to
            // the first differing element otherwise; O(e_l + e_r) for other operand
            // shapes (see eqv_values).
            OpCode::Eqv => {
                self.exec_eqv_op()?;
                *ip += 1;
            }
            // Cost: O(m + n + p + k) + the RHS, m = match-variable slots
            // written back, n = locals the RHS's regexes / substitutions can
            // name, p = their source length, k = elements of a container RHS
            // value. Independent of the frame's size (see
            // exec_smart_match_expr_op).
            OpCode::SmartMatchExpr {
                rhs_end,
                negate,
                lhs,
                rhs_is_match_regex,
                rhs_pure_regex,
                rhs_is_bare_topic,
            } => {
                self.sync_source_line(code, *ip);
                // A routine whose `$/` is a (readonly) parameter -- the
                // action-method idiom `method term($/) { ... when $s ~~ /.../
                // ... make ... }` -- keeps that `$/` across a regex
                // smartmatch: rakudo answers the match but leaves `$/`, and so
                // `$0` / `$<name>`, alone. The readonly registry is keyed by
                // name and follows the dynamic call stack, so a caller's `$/`
                // parameter is still marked in a routine it calls; that
                // routine owns a `$/` of its own, a parameter only when its
                // code has a `$/` slot (#20431). A block's `$/` is its scope's.
                let saved_slash = (self
                    .lexicals
                    .is_readonly_sym(crate::symbol::wk::match_var())
                    && (!self.env().running_frame_owns_routine_state()
                        || self.find_local_slot(code, "/").is_some()))
                .then(|| self.env().get("/").cloned())
                .flatten();
                let result = self.exec_smart_match_expr_op(
                    code,
                    ip,
                    *rhs_end,
                    *negate,
                    lhs.as_deref(),
                    *rhs_is_match_regex,
                    *rhs_pure_regex,
                    *rhs_is_bare_topic,
                    compiled_fns,
                );
                if let Some(slash) = saved_slash {
                    self.env_mut().insert("/".to_string(), slash.clone());
                    self.update_local_if_exists(code, "/", &slash);
                }
                result?;
            }

            // -- Divisibility --
            // Cost: O(1) for Int operands; O(b) for BigInt/Rat, b = digits.
            OpCode::DivisibleBy => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_divisible_by_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) for Int operands; O(b) for BigInt/Rat, b = digits.
            OpCode::NotDivisibleBy => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_not_divisible_by_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }

            // -- Keyword math --
            // Cost: O(1) for Int operands; O(b^2) for BigInt, b = limbs.
            OpCode::IntDiv => {
                self.exec_int_div_op()?;
                *ip += 1;
            }
            // Cost: O(1) for Int operands; O(b^2) for BigInt, b = limbs.
            OpCode::IntMod => {
                self.exec_int_mod_op()?;
                *ip += 1;
            }
            // Cost: O(1) for machine ints (through a BigInt round trip); O(b^2)
            // for BigInt, b = limbs.
            OpCode::Gcd => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_gcd_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) for machine ints (through a BigInt round trip); O(b^2)
            // for BigInt, b = limbs.
            OpCode::Lcm => {
                let saved_site = self.enter_numeric_op_site(code, *ip);
                let r = self.exec_lcm_op();
                self.numeric_op_site = saved_site;
                r?;
                *ip += 1;
            }
            // Cost: O(1) numeric; O(p) for Str operands, p = common prefix
            // (borrowed in spaceship_ordering).
            OpCode::InfixMin { chained } => {
                self.exec_min_max_op(true, *chained)?;
                *ip += 1;
            }
            // Cost: O(1) numeric; O(p) for Str operands, p = common prefix
            // (borrowed in spaceship_ordering).
            OpCode::InfixMax { chained } => {
                self.exec_min_max_op(false, *chained)?;
                *ip += 1;
            }

            // -- Repetition --
            // Cost: O(n), n = chars of the left operand (one repeat strand,
            // ADR-0120; see exec_string_repeat_op).
            OpCode::StringRepeat => {
                self.with_named_operands_site(code, *ip, |vm| vm.exec_string_repeat_op())?;
                *ip += 1;
            }
            // Cost: O(k * s), k = repeat count up to 10**6, s = Slip width
            // (materialized eagerly); for `xx *` or a larger count, O(1) and a
            // lazy stage (see exec_list_repeat_op).
            OpCode::ListRepeat { fresh, thunk } => {
                self.exec_list_repeat_op(*fresh, *thunk)?;
                *ip += 1;
            }
            // Cost: O(p), p = parameters of the right callable (its signature is
            // copied into the composed Sub).
            OpCode::FunctionCompose => {
                self.sync_source_line(code, *ip);
                self.exec_function_compose_op()?;
                *ip += 1;
            }

            // -- Mixin / Type check --
            // Cost: O(m) + role composition, m = keys of an existing mixin map
            // (cloned) (see exec_but_mixin_op).
            OpCode::ButMixin { tuple } => {
                self.exec_but_mixin_op(code, *tuple)?;
                *ip += 1;
            }
            // Cost: O(d), d = MRO depth of the left operand (plus a copy of the
            // type name).
            OpCode::Isa => {
                self.exec_isa_op();
                *ip += 1;
            }
            // Cost: role composition, plus the drain of any by-name caller write
            // a `submethod BUILD`/`TWEAK` recorded (see exec_does_op).
            OpCode::Does { tuple } => {
                self.exec_does_op(code, *tuple)?;
                *ip += 1;
            }
            // Cost: role composition plus the recorded-write drain, as Does
            // (see exec_does_var_op).
            OpCode::DoesVar {
                name_idx,
                slot,
                is_bareword,
                tuple,
            } => {
                self.exec_does_var_op(code, *name_idx, *slot, *is_bareword, *tuple)?;
                *ip += 1;
            }
            // Cost: O(p*|n|), p = packages on the bare-name search path, n = the name.
            OpCode::JumpIfNotRole(name_idx, target, enums) => {
                let name = code.const_sym(*name_idx);
                // `Int but E(v)` finds no candidate for the value of a role,
                // where `$n but E(v)` mixes the member in.
                let role = if *enums
                    || self
                        .stack
                        .last()
                        .is_some_and(super::vm_but_refusals::is_type_object_operand)
                {
                    self.mixin_role_or_enum(name)?
                } else if self.resolve_enum_type_key(name.as_str()).is_some() {
                    // An enum composed before is registered as a role too.
                    None
                } else {
                    self.mixin_role_sym(name)
                };
                match role {
                    Some(role) => {
                        self.stack.push(Value::package(role));
                        *ip += 1;
                    }
                    None => *ip = *target as usize,
                }
            }
            // Cost: O(1).
            OpCode::MakeRoleInit => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let role = self.stack.pop().unwrap_or(Value::NIL);
                let name = match role.view() {
                    ValueView::Package(sym) => sym.resolve().to_string(),
                    _ => role.to_string_value(),
                };
                self.stack
                    .push(Value::pair(name, Value::array(vec![value])));
                *ip += 1;
            }

            // -- Pair --
            // Cost: O(1); a `key => $var` value boxes the variable's slot, O(1)
            // with the compiler's slot hint, O(L) by-name scan without one.
            OpCode::MakePair => {
                self.exec_make_pair_op(code)?;
                *ip += 1;
            }
            // Cost: O(1) for a flat Str key (shared with the Pair, #19384);
            // O(m), m = chars, for a strand or slice key (copied); the value
            // is boxed as for MakePair. Rakudo: O(1) -- see #9252.
            OpCode::MakeNamedArg { readonly, lazy } => {
                self.exec_make_named_arg_op(code, *readonly, *lazy);
                *ip += 1;
            }
            // Cost: O(m), m = chars of the key (the `String` key is copied).
            // Rakudo: O(1) -- see #9252.
            OpCode::ContainerizePair => {
                let val = self.stack.pop().unwrap();
                // Tag-probed: `view()` of a non-Pair (a lazy Match from
                // `$<key>.ast => ...`) would materialize it (#12917).
                let containerized = if val.is_any_pair_value()
                    && let ValueView::Pair(k, v) = val.view()
                {
                    Value::value_pair(Value::str(k.clone()), v.clone())
                } else {
                    val
                };
                self.stack.push(containerized);
                *ip += 1;
            }

            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_06(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // -- Bitwise --
            // Cost: O(1) for Int operands; O(b) for BigInt, b = limbs.
            OpCode::BitAnd => {
                self.exec_bit_and_op()?;
                *ip += 1;
            }
            // Cost: O(1) for Int operands; O(b) for BigInt, b = limbs.
            OpCode::BitOr => {
                self.exec_bit_or_op()?;
                *ip += 1;
            }
            // Cost: O(1) for Int operands; O(b) for BigInt, b = limbs.
            OpCode::BitXor => {
                self.exec_bit_xor_op()?;
                *ip += 1;
            }
            // Cost: O(b + s/64), b = limbs of the left operand, s = shift count
            // (an Int left shift always goes through BigInt).
            OpCode::BitShiftLeft => {
                self.exec_bit_shift_left_op()?;
                *ip += 1;
            }
            // Cost: O(1) for Int operands; O(b) for BigInt, b = limbs.
            OpCode::BitShiftRight => {
                self.exec_bit_shift_right_op()?;
                *ip += 1;
            }
            // Cost: O(1), but an operand's own `Bool` or regex match.
            OpCode::BoolBitOr => {
                self.exec_bool_bitop(crate::builtins::BitOp::Or)?;
                *ip += 1;
            }
            // Cost: O(1), but an operand's own `Bool` or regex match.
            OpCode::BoolBitAnd => {
                self.exec_bool_bitop(crate::builtins::BitOp::And)?;
                *ip += 1;
            }
            // Cost: O(1), but an operand's own `Bool` or regex match.
            OpCode::BoolBitXor => {
                self.exec_bool_bitop(crate::builtins::BitOp::Xor)?;
                *ip += 1;
            }
            // Cost: O(n1 + n2), n = chars (or bytes of a Buf) of each operand.
            OpCode::StrBitAnd => {
                self.exec_str_bit_and_op()?;
                *ip += 1;
            }
            // Cost: O(n1 + n2), n = chars (or bytes of a Buf) of each operand.
            OpCode::StrBitOr => {
                self.exec_str_bit_or_op()?;
                *ip += 1;
            }
            // Cost: O(n1 + n2), n = chars (or bytes of a Buf) of each operand.
            OpCode::StrBitXor => {
                self.exec_str_bit_xor_op()?;
                *ip += 1;
            }
            // Cost: O(n + s), n = bytes of the left operand, s = shift count in
            // bits (a per-bit loop).
            OpCode::StrShiftLeft => {
                self.exec_str_shift_left_op();
                *ip += 1;
            }
            // Cost: O(n), n = bytes of the left operand (a per-bit loop).
            OpCode::StrShiftRight => {
                self.exec_str_shift_right_op();
                *ip += 1;
            }

            // -- Set operations --
            // Cost: O(e) on a list RHS, O(1) on a Set/Bag/Mix/Hash (see
            // exec_set_elem_op).
            OpCode::SetElem => {
                self.exec_set_elem_op()?;
                *ip += 1;
            }
            // Cost: O(e) on a list LHS, O(1) on a Set/Bag/Mix/Hash (see
            // exec_set_cont_op).
            OpCode::SetCont => {
                self.exec_set_cont_op()?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetUnion(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::Union, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetAddition(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::Addition, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand (both coerced).
            OpCode::SetIntersect(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::Intersect, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetMultiply(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::Multiply, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetDiff(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::Diff, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetSymDiff(unicode) => {
                self.exec_set_binary_op(crate::runtime::SetOp::SymDiff, *unicode)?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetSubset => {
                self.exec_set_subset_op()?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetSuperset => {
                self.exec_set_superset_op()?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetStrictSubset => {
                self.exec_set_strict_subset_op()?;
                *ip += 1;
            }
            // Cost: O(e1 + e2), e = elements of each operand.
            OpCode::SetStrictSuperset => {
                self.exec_set_strict_superset_op()?;
                *ip += 1;
            }
            // Cost: O(1) (a two-element junction, no flattening).
            OpCode::JunctionAny => {
                self.exec_junction_any_op();
                *ip += 1;
            }
            // Cost: O(1) (a two-element junction, no flattening).
            OpCode::JunctionAll => {
                self.exec_junction_all_op();
                *ip += 1;
            }
            // Cost: O(1) (a two-element junction, no flattening).
            OpCode::JunctionOne => {
                self.exec_junction_one_op();
                *ip += 1;
            }
            // Cost: O(k), k = operands, plus a memoized user-`infix:<|>` probe.
            OpCode::JunctionAnyN(count) => {
                self.exec_junction_n_op(*count, JunctionKind::Any, "infix:<|>")?;
                *ip += 1;
            }
            // Cost: O(k), k = operands, plus a memoized user-`infix:<&>` probe.
            OpCode::JunctionAllN(count) => {
                self.exec_junction_n_op(*count, JunctionKind::All, "infix:<&>")?;
                *ip += 1;
            }
            // Cost: O(k), k = operands, plus a memoized user-`infix:<^>` probe.
            OpCode::JunctionOneN(count) => {
                self.exec_junction_n_op(*count, JunctionKind::One, "infix:<^>")?;
                *ip += 1;
            }

            // -- Sequence --
            // Cost: O(1) when the sequence stays lazy (the common case); O(k)
            // when eval_sequence answers an eager finite Array, k = elements
            // produced (then copied once more into the Seq).
            OpCode::Sequence { exclude_end } => {
                self.sync_source_line(code, *ip);
                let (left, right) = self.pop_fetched_operands()?;
                let out = loan_env!(self, eval_sequence_values(left, right, *exclude_end))?;
                self.stack.push(out);
                *ip += 1;
            }

            // -- Control flow --
            // Cost: O(1).
            OpCode::Label(_) => {
                *ip += 1;
            }
            // Cost: O(1) amortized (the chunk's label table), plus O(n), n = chars of the label.
            OpCode::Goto => {
                let target = self.stack.pop().unwrap_or(Value::NIL).to_string_value();
                if let Some(target_ip) = self.find_label_target(code, &target) {
                    *ip = target_ip;
                } else {
                    return Err(RuntimeError::goto_signal(target));
                }
            }
            // Cost: O(1) (a user `Bool` method costs its call).
            OpCode::JumpIfTrue(target) => {
                *ip = if self.try_jump_if_true_taken()? {
                    *target as usize
                } else {
                    *ip + 1
                };
            }
            // Cost: O(1); for an instance, the `defined`-override probe
            // (has_user_method) is memoized per class, a miss O(d), d = MRO depth;
            // a Proxy operand adds its FETCH.
            OpCode::JumpIfNotNil(target) => {
                *ip = if self.jump_if_not_nil_taken()? {
                    *target as usize
                } else {
                    *ip + 1
                };
            }

            // Cost: O(1) (an instance's has_user_method probe is memoized per
            // class, a miss O(d), d = MRO depth); with a user `.defined`
            // method, plus its call and the drain of any by-name caller write
            // it recorded (O(1) when none); a Proxy operand adds its FETCH.
            OpCode::CallDefined => {
                self.sync_source_line(code, *ip);
                let (defined, user_defined) = self.call_defined_on_stack()?;
                // Stage 3: a user-defined `.defined` (dispatched above for
                // `andthen`/`notandthen`) runs interpreter code that can mutate a
                // captured-outer caller lexical (`my $calls; method defined {
                // $calls++ }`). A captured-and-mutated lexical is a shared cell
                // the slot already observes; a by-name write the method's return
                // merge recorded for this frame is drained exactly as an ordinary
                // method call drains it -- O(1) when there is none, where the
                // old whole-frame snapshot + diff cost O(L) per `andthen` (#9169).
                if user_defined {
                    self.apply_pending_caller_var_writeback(code);
                }
                self.stack.push(defined);
                *ip += 1;
            }

            // -- Stack manipulation --
            // Cost: O(1), but an operand's own `Bool` or regex match.
            OpCode::XorXor => {
                let b = self.stack.pop().unwrap();
                let a = self.stack.pop().unwrap();
                let a_truthy = self.eval_truthy_result(&a)?;
                let b_truthy = self.eval_truthy_result(&b)?;
                let result = if a_truthy && !b_truthy {
                    a
                } else if !a_truthy && b_truthy {
                    b
                } else if a_truthy && b_truthy {
                    Value::NIL
                } else {
                    // both falsy: return the last falsy value
                    b
                };
                self.stack.push(result);
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_07(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(1).
            OpCode::Dup => {
                let val = self.stack.last().unwrap().clone();
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(n).
            OpCode::ReverseTop(n) => {
                let from = self.stack.len().saturating_sub(*n as usize);
                self.stack[from..].reverse();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ReplaceBelow(n) => {
                let value = self.stack.pop();
                let entry = self.stack.iter_mut().nth_back(*n as usize - 1);
                if let (Some(value), Some(entry)) = (value, entry)
                    && !entry.is_container_ref()
                    // An element its first write creates is a container too.
                    && !entry.is_hash_entry_ref_value()
                    && !entry.is_proxy_value()
                {
                    *entry = value;
                }
                *ip += 1;
            }

            // Cost: O(1).
            OpCode::DecontBelow(n) => {
                if let Some(entry) = self.stack.iter_mut().nth_back(*n as usize)
                    && entry.is_container_ref()
                {
                    *entry = std::mem::replace(entry, Value::NIL).into_deref();
                }
                *ip += 1;
            }
            // Cost: see `Interpreter::list_assign_source`.
            OpCode::ListAssignRhs => {
                self.fetch_proxy_on_stack(0)?;
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let val = self.list_assign_source(val)?;
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: see `Interpreter::list_assign_step`.
            OpCode::ListAssignStep(step) => {
                self.list_assign_step(*step)?;
                *ip += 1;
            }
            // Cost: O(1), or O(k) for a Seq of k stored elements.
            OpCode::SeqToList => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.push(val.into_repetition());
                *ip += 1;
            }
            // Cost: O(k), k = elements (copied into a Seq); O(1) for a non-List.
            OpCode::ListToSeq => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let out = match val.as_array() {
                    Some((items, kind)) if !kind.is_real_array() => Value::seq(items.to_vec()),
                    _ => val,
                };
                self.stack.push(out);
                *ip += 1;
            }
            // Cost: one answer function (`dispatch_what`, ...), no method lookup.
            OpCode::MopMacro(kind) => {
                self.sync_source_line(code, *ip);
                let target = self.stack.pop().unwrap_or(Value::NIL);
                let answer = self.mop_macro_answer(Some(code), target, *kind)?;
                self.stack.push(answer);
                *ip += 1;
            }
            OpCode::CoerceToList => {
                self.sync_source_line(code, *ip);
                let val = self.stack.pop().unwrap_or(Value::NIL);
                // ADR-0058: `constant @x = (^5).grep(* > 2)` reaches here with a
                // not-yet-run Seq, and the `Seq` arm below reads its elements
                // through pure code -- so the constant was FROZEN as the empty
                // seed and every later `@x[0]` / `@x.List` answered nothing
                // (`roast/S04-declarations/constant.t` "constant @x caches
                // Seq"). This op is the coercion that makes the constant's
                // value, so it is where the body has to be run.
                self.reify_map_grep_seq(&val)?;
                // The same for `Seq.new($iterator)` (#23381); a lazy iterator
                // becomes the lazy list over it.
                let val = match val.view() {
                    ValueView::Seq(body) if body.unpulled_iterator().is_some() => {
                        let body = std::sync::Arc::clone(&body);
                        self.lazy_array_of_unread_iterator(&body)?.unwrap_or(val)
                    }
                    _ => val,
                };
                let list_val = match val.view() {
                    // A gather runs at the first read of its List.
                    ValueView::Seq(body) if body.is_gather_source() => {
                        self.try_compiled_method_or_interpret(val.clone(), "List", vec![])?
                    }
                    // Explicit Arrays ([1,2,3]) are preserved as-is.
                    ValueView::Array(_, kind) if kind.is_real_array() => val,
                    // Comma lists and other non-real arrays become Lists.
                    ValueView::Array(items, _) => {
                        Value::array_with_kind(items.clone(), crate::value::ArrayKind::List)
                    }
                    ValueView::Seq(items)
                    | ValueView::HyperSeq(items)
                    | ValueView::RaceSeq(items) => Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(items.to_vec())),
                        crate::value::ArrayKind::List,
                    ),
                    // A Range assigned to a constant @ variable is already
                    // the lazy Positional value, not one element of a List.
                    // Keeping the Range intact preserves finite indexing and
                    // avoids wrapping `"A"..Inf` as `("A"..Inf,)`.
                    ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. } => val,
                    // Hash values are flattened to pairs for constant @.
                    ValueView::Hash(map) => {
                        let pairs: Vec<Value> = map
                            .iter()
                            .map(|(k, v)| Value::pair(k.clone(), v.clone()))
                            .collect();
                        Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(pairs)),
                            crate::value::ArrayKind::List,
                        )
                    }
                    // Instance objects: check if Positional; if so keep as-is,
                    // otherwise call .cache for coercion (constant @ semantics).
                    ValueView::Instance { class_name, .. } => {
                        let cn = class_name.resolve();
                        let does_positional = matches!(
                            cn.as_str(),
                            "Array"
                                | "List"
                                | "Slip"
                                | "Seq"
                                | "Range"
                                | "Buf"
                                | "Blob"
                                | "utf8"
                                | "buf8"
                                | "buf16"
                                | "buf32"
                        ) || self
                            .types
                            .class_composed_roles(&cn)
                            .is_some_and(|roles| roles.iter().any(|r| r == "Positional"));
                        if does_positional {
                            val
                        } else {
                            // Call .cache on non-Positional to coerce.
                            let cached_val = self.try_compiled_method_or_interpret(
                                val.clone(),
                                "cache",
                                vec![],
                            )?;
                            // Check that .cache returned a Positional
                            let is_pos = matches!(
                                cached_val.view(),
                                ValueView::Array(..)
                                    | ValueView::Seq(_)
                                    | ValueView::Slip(_)
                                    | ValueView::LazyList(_)
                            );
                            if !is_pos {
                                let got_type = crate::runtime::utils::value_type_name(&cached_val);
                                let mut attrs = std::collections::HashMap::new();
                                attrs.insert("got".to_string(), cached_val);
                                attrs.insert(
                                    "expected".to_string(),
                                    Value::package(crate::sym!("Positional")),
                                );
                                attrs.insert(
                                    "message".to_string(),
                                    Value::str(format!(
                                        "Type check failed in assignment; expected Positional but got {}",
                                        got_type
                                    )),
                                );
                                let ex = Value::make_instance(crate::sym!("X::TypeCheck"), attrs);
                                let mut err = RuntimeError::new(format!(
                                    "Type check failed in assignment; expected Positional but got {}",
                                    got_type
                                ));
                                err.exception = Some(Box::new(ex));
                                return Err(err);
                            }
                            // Coerce cached result to List
                            match cached_val.view() {
                                ValueView::Array(items, _) => Value::array_with_kind(
                                    items.clone(),
                                    crate::value::ArrayKind::List,
                                ),
                                ValueView::Seq(items) => Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(
                                        items.to_vec(),
                                    )),
                                    crate::value::ArrayKind::List,
                                ),
                                _ => Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(vec![
                                        cached_val,
                                    ])),
                                    crate::value::ArrayKind::List,
                                ),
                            }
                        }
                    }
                    // A lazy list keeps its laziness behind `constant @x`, exactly
                    // as behind `my @x`: `constant @primes = grep *.is-prime, 2 .. *`
                    // (Digest::SHA2) is infinite, and wrapping it as a single
                    // element made `@primes[^8]` read `((...) Nil Nil …)`.
                    ValueView::LazyList(list) if list.preserve_lazy_on_array_assign() => val,
                    ValueView::LazyList(list) => Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(
                            self.force_lazy_list_vm(&list)?,
                        )),
                        crate::value::ArrayKind::List,
                    ),
                    _ => Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(vec![val])),
                        crate::value::ArrayKind::List,
                    ),
                };
                self.stack.push(list_val);
                *ip += 1;
            }
            // Cost: O(1); O(k) when a lazy list is sunk here, k = elements forced.
            OpCode::Pop => {
                if let Some(popped) = self.stack.pop()
                    && popped.is_lazy_list_value()
                    && let ValueView::LazyList(list) = popped.view()
                    // A lazy `@`-array, an itemized Seq and a `.cache`d view are
                    // not drained by `sink` (the `SinkPop` rule): a module whose
                    // last statement is `our @A = 0, 1, {...} ... *;` must load
                    // without forcing the infinite sequence (#17035).
                    && !(list.is_cached_no_sink() || list.is_itemized())
                    // Nor is one that a variable holds: `$s and 5` drops only
                    // the operand it tested.
                    && crate::gc::Gc::strong_count_of(&list) == 1
                {
                    // Sink context must realize lazy gathers for side effects.
                    self.force_lazy_list_vm(&list)?;
                }
                *ip += 1;
            }
            // Cost: O(1) (O(u) walk of the EVAL-unit parent chain once a module is
            // loaded, u = unit nesting depth).
            OpCode::PushBlockFrame => {
                let call_line = self.current_source_line();
                let call_file = self.executing_source_file_sym();
                // An inlined bare block belongs to its enclosing routine.
                self.push_inlined_block_frame(self.current_package_sym(), call_line, call_file);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PopBlockFrame => {
                self.pop_routine();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ThrowIfFailure => {
                self.sync_source_line(code, *ip);
                // Peek (do not pop): a trailing unhandled Failure must be thrown
                // so the enclosing CATCH handler (or `try`) sees it, while a
                // normal value remains on the stack as the block's return value.
                if let Some(val) = self.stack.last()
                    && crate::value::failure_class::is_failure_value(&val.deref_container())
                {
                    let val = val.clone();
                    if let Some(thrown) = self.throw_failed_control(&val, false) {
                        return thrown;
                    }
                    if let Some(err) = self.trailing_failure_error(&val) {
                        return Err(err);
                    }
                }
                // Deliberately no `unhandled_failure_in_list_for_fatal` descent
                // here: unlike a bare Failure (created directly in this frame,
                // so `self.module.fatal_mode` here really does describe the state it
                // was made under), a reified list/Seq may be the *return value*
                // of a call that crossed its own `call_compiled_closure` save/
                // restore boundary — by the time control gets back here,
                // `self.module.fatal_mode` has been restored to *this* frame's state,
                // which can differ from the state the list's elements were
                // actually produced under (e.g. `try { c() }` where `c`'s own
                // body ran with fatal off, but `try` restores fatal on for its
                // own tail-position check). Checking the restored, ambient
                // value here retroactively imposed the try's fatal-ness on a
                // Failure the callee legitimately created as soft
                // (`t/whatever-code-fixes.t`, "without fatal, a map of
                // Failures is a soft list"). `.map`/`.grep`'s own native loop
                // (`resolution_map_grep.rs`) already throws at the correct,
                // per-element time using the fatal state active while each
                // element is actually computed, so this redundant recheck can
                // only ever be *wrong*, never additionally correct.
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::WarnSuppressPush => {
                self.push_warn_suppression();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::WarnSuppressPop => {
                self.io.pop_warn_suppression();
                *ip += 1;
            }
            // Cost: O(l), l = locals synced into env for the block to capture,
            // plus the Promise creation (the block runs on another thread).
            OpCode::StartPrefix => {
                let block = self.stack.pop().unwrap_or(Value::NIL);
                // The block captures the current scope: publish the frame's
                // locals to env before it is handed to another thread.
                self.sync_env_from_locals_needed(code);
                // Catch this thread's routine memos up with the `.wrap`
                // tables before the worker shares them, as every named call
                // op does on entry: a first sync after the share would
                // copy the shared routine tables (ADR-17216 §2.3).
                self.sync_world_wraps();
                let promise = self.builtin_start(vec![block])?;
                self.stack.push(promise);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkPromiseSink => {
                // A promise its worker already broke is fatal right here: it
                // is being sunk, so nothing can observe it any more (#9767).
                // A user `uncaught_handler` replaces that default.
                // A tag probe first: the sunk value is almost never a Promise.
                let unhandled = match self
                    .stack
                    .last()
                    .filter(|v| v.is_promise_value())
                    .map(Value::view)
                {
                    Some(ValueView::Promise(shared)) => shared.mark_unhandled(),
                    _ => None,
                };
                if let Some(unhandled) = unhandled
                    && crate::runtime::native_methods::state_scheduler::get_uncaught_handler()
                        .is_none()
                {
                    self.die_of_unhandled_break(unhandled)?;
                }
                *ip += 1;
            }
            // Cost: O(m), m = the frame's match-variable slots.
            OpCode::TakeMatchVar => {
                if !self
                    .lexicals
                    .is_readonly_sym(crate::symbol::wk::match_var())
                {
                    self.writeback_match_locals(code, &std::collections::HashSet::new());
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::SinkPopAssign => {
                self.sync_source_line(code, *ip);
                // `$x .= List;` tagged its value as `$x`; the statement is over,
                // so the next `for` does not iterate `$x` (#24289).
                self.topic_state.container_ref_var = None;
                // The element holds a list now, so nothing sinks it: an endless
                // one stays lazy, a `gather` or a dying `.map` runs when it is
                // read (ADR-0058).
                self.stack.pop();
                *ip += 1;
            }

            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_08(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // -- Range creation --
            // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
            OpCode::MakeRange => {
                self.exec_make_range_op()?;
                *ip += 1;
            }
            // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
            OpCode::MakeRangeExcl => {
                self.exec_make_range_excl_op()?;
                *ip += 1;
            }
            // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
            OpCode::MakeRangeExclStart => {
                self.exec_make_range_excl_start_op()?;
                *ip += 1;
            }
            // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
            OpCode::MakeRangeExclBoth => {
                self.exec_make_range_excl_both_op()?;
                *ip += 1;
            }

            // -- Composite --
            // Cost: O(n + k), n = operands, k = elements produced (a Slip or the
            // single flattening element of `[...]` is spliced in); a `$var`
            // element boxes its slot, O(1) with the slot hint, O(L) without.
            OpCode::MakeArray(n) => {
                // A user-overloaded list-associative `infix:<,>` intercepts the
                // bare value-list before it becomes a List.
                self.fetch_element_refs_on_top(*n);
                if self.tail_item_is_ready(code, *ip) {
                    *ip += 2;
                    return Ok(());
                }
                if !self.try_comma_overload(*n)? {
                    self.exec_make_array_op(code, *n, false, &[])?;
                }
                *ip += 1;
            }
            // Cost: O(n + k + b), n = operands, k = eager elements, b = callback bytecode.
            OpCode::MakeSplicedList { count, slots } => {
                self.exec_make_spliced_list_op(code, *count, slots)?;
                *ip += 1;
            }
            // Cost: O(n + k), n = operands, k = elements produced (as MakeArray).
            OpCode::MakeArrayOfRefs(n) => {
                if !self.try_comma_overload(*n)? {
                    self.box_scalar_list_operands(code, *n);
                    self.exec_make_array_op(code, *n, false, &[])?;
                }
                *ip += 1;
            }
            // Cost: O(n + k), n = operands, k = elements produced (as MakeArray).
            OpCode::MakeRealArray(n) => {
                self.fetch_element_refs_on_top(*n);
                let n = if self.try_comma_overload(*n)? { 1 } else { *n };
                if n != 1 || !self.real_array_of_itemized_slip() {
                    self.exec_make_array_op(code, n, true, &[])?;
                }
                *ip += 1;
            }
            // Cost: O(n + k), n = operands, k = elements spliced in from Slips.
            OpCode::MakeRealArrayNoFlatten(n) => {
                self.exec_make_array_no_flatten_op(*n)?;
                *ip += 1;
            }
            // Cost: O(1), plus O(k) when the variable holds k elements without a Scalar.
            OpCode::MakeRealArrayOfVar { name_idx, slot } => {
                if self.itemize_var_reads_bound_decont(code, *name_idx, *slot) {
                    self.exec_make_array_op(code, 1, true, &[])?;
                } else if !self.real_array_of_itemized_slip() {
                    self.exec_make_array_no_flatten_op(1)?;
                }
                *ip += 1;
            }
            // Cost: O(n) amortized, n = key/value pairs (one hash insert each;
            // a Str key is encoded, O(its chars)).
            OpCode::MakeHash(n) => {
                self.exec_make_hash_op(*n)?;
                *ip += 1;
            }
            // Cost: O(n) amortized, n = pairs (a Junction key inserts once per
            // member).
            OpCode::MakeHashFromPairs(n) => {
                self.exec_make_hash_from_pairs_op(*n)?;
                *ip += 1;
            }
            // Cost: O(n + k), n = operands, k = elements spliced in from Slips; a
            // `$var` element boxes its slot as MakeArray does.
            OpCode::MakeCapture {
                count,
                slips,
                readonly,
            } => {
                self.exec_make_capture_op(code, *count, *slips, *readonly);
                *ip += 1;
            }

            // -- I/O --
            // Cost: O(t), t = rendered size (see render_output).
            OpCode::Say(n) => {
                self.sync_source_line(code, *ip);
                self.exec_output_op(OutputKind::Say, *n)?;
                *ip += 1;
            }
            // Cost: O(t), t = total `.Str` length (see render_output).
            OpCode::Put(n) => {
                self.sync_source_line(code, *ip);
                self.with_named_operand_site(code, *ip, |vm| {
                    vm.exec_output_op(OutputKind::Put, *n)
                })?;
                *ip += 1;
            }
            // Cost: O(t), t = total `.Str` length.
            OpCode::Print(n) => {
                self.sync_source_line(code, *ip);
                self.with_named_operand_site(code, *ip, |vm| {
                    vm.exec_output_op(OutputKind::Print, *n)
                })?;
                *ip += 1;
            }
            // Cost: O(t), t = rendered size (see render_output).
            OpCode::Note(n) => {
                self.sync_source_line(code, *ip);
                self.exec_output_op(OutputKind::Note, *n)?;
                *ip += 1;
            }

            // -- Calls --
            // Cost: O(a) plus the callee's body, a = arguments (name-keyed dispatch and the inline
            // caches are hash probes; see exec_call_func_op).
            OpCode::CallFunc { .. } => {
                self.exec_call_func_site(code, *ip, compiled_fns)?;
                *ip += 1;
            }
            // Cost: dispatch O(1) by op id; the op's own cost is on its implementation
            // (src/runtime/nqp_ops*.rs).
            OpCode::NqpOp { id, arity } => {
                self.sync_source_line(code, *ip);
                // `nqp::bindlex*` writes a caller lexical by name: like a
                // carrier (`EVAL`), log the write and drain it into this
                // frame's slots so a later slot read sees it.
                let lex_write = crate::vm::vm_call_nqp::nqp_op_binds_lexical(*id);
                let carrier_saved = lex_write.then(|| self.coherence.begin_carrier());
                let ran = self.exec_nqp_op(*id, *arity as usize);
                if let Some(saved) = carrier_saved {
                    let written = self.coherence.end_carrier(saved);
                    if ran.is_ok() {
                        self.writeback_carrier_writes(code, &written);
                    }
                }
                match ran {
                    Ok(()) => {}
                    Err(e) => {
                        // Same resume-point recording as CallFunc: an op can
                        // reach user code (an `AT-KEY` override) that raises a
                        // resumable control signal.
                        if !e.is_resume() && self.resume_ip.is_none() {
                            self.resume_ip =
                                Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                        }
                        return Err(e);
                    }
                }
                *ip += 1;
            }
            // Cost: O(1) for a plain-instance receiver; other receivers cost what the generic
            // op does (src/runtime/nqp_attr.rs).
            OpCode::NqpAttrC(site) => {
                self.sync_source_line(code, *ip);
                if let Err(e) = self.exec_nqp_attr_op(code, site, compiled_fns) {
                    // As for `NqpOp`: a `Proxy` operand's FETCH is user code
                    // that can raise a resumable control signal.
                    if !e.is_resume() && self.resume_ip.is_none() {
                        self.resume_ip =
                            Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                    }
                    return Err(e);
                }
                *ip += 1;
            }
            // Cost: O(a), a = attributes of the class (a cached slot template is copied; see
            // src/runtime/nqp_create.rs).
            OpCode::NqpCreateC(site) => {
                self.sync_source_line(code, *ip);
                if let Err(e) = self.exec_nqp_create_op(code, site, compiled_fns) {
                    // As for `NqpOp`: a `New` type's `.new` can reach user code
                    // that raises a resumable control signal.
                    if !e.is_resume() && self.resume_ip.is_none() {
                        self.resume_ip =
                            Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                    }
                    return Err(e);
                }
                *ip += 1;
            }
            // Cost: O(a) plus the callee's body, a = arguments including named pairs (see
            // exec_call_func_named_op).
            OpCode::CallFuncNamed { .. } => {
                self.exec_call_func_site(code, *ip, compiled_fns)?;
                *ip += 1;
            }
            // Cost: O(a) plus the method body, a = arguments: the per-`(class, method)` MRO
            // probes (`grammar_has_user_method`, the accessor race, `is_native_method`) are
            // memoized for one registry write generation (`user_method_probe_memo.rs`).
            OpCode::CallMethod { .. } => {
                // ADR-19820 §5: a method called from a parkable frame may
                // join the chain of frames a park saves.
                #[cfg(feature = "jit")]
                let recording = code.jit.spec.recording();
                #[cfg(feature = "jit")]
                if recording {
                    self.spec_record_receiver(code, *ip);
                }
                self.arm_task_root_method(code);
                let r = self.exec_call_method_site(code, *ip);
                self.async_state.disarm_task_root_call();
                if let Err(e) = r {
                    return Err(self.method_call_failed(code, *ip, e));
                }
                self.hllize_method_return();
                #[cfg(feature = "jit")]
                if recording {
                    self.spec_record_result(code, *ip);
                }
                *ip += 1;
            }
            // Cost: O(a) plus the method body, a = arguments (the MRO probes and the
            // candidate-level walk of `resolve_method_with_owner` are memoized per
            // `(class, method)`, see `user_method_probe_memo.rs`).
            OpCode::CallMethodDynamic {
                arity,
                modifier_idx,
                quoted,
                arg_sources_idx,
            } => {
                self.sync_source_line(code, *ip);
                // ADR-0067's raw-invocant arrival (`@a[0]."$name"()`) is armed
                // by the `CallMethod` body this delegates to, once the name is
                // resolved.
                // A method call, for `resolve_onlystar` (#10746).
                let result = self.with_named_operand_site(code, *ip, |vm| {
                    vm.in_method_call(|vm| {
                        vm.exec_call_method_dynamic_op(
                            code,
                            *arity,
                            *modifier_idx,
                            *quoted,
                            *arg_sources_idx,
                        )
                    })
                });
                match result {
                    Ok(()) => {}
                    Err(e) => {
                        // Record a resume point so a method that raises a
                        // control signal (e.g. a resumable `warn`) can be
                        // resumed after the call site by `.resume`.
                        if !e.is_resume() && self.resume_ip.is_none() {
                            self.resume_ip =
                                Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                        }
                        return Err(e);
                    }
                }
                // Slice F: drain any `is rw` method-param writeback into the caller's slots.
                self.apply_pending_rw_writeback(code);
                self.drain_pending_local_updates_after_call(code);
                self.hllize_method_return();
                *ip += 1;
            }
            // Cost: as CallMethodDynamic, O(a) plus the body; the attribute snapshot/mirror is
            // O(1) for a non-attribute receiver.
            OpCode::CallMethodDynamicMut { .. } => {
                self.exec_call_method_mut_site(code, *ip)?;
                self.hllize_method_return();
                *ip += 1;
            }
            // Cost: O(1) amortized (see exec_array_push_op).
            OpCode::ArrayPush {
                target_name_idx,
                target_slot,
                value_source_idx,
            } => {
                self.sync_source_line(code, *ip);
                // The plain declared-`@`-local push (`vm_data_push_lean`);
                // every other shape takes the general push below.
                let lean = value_source_idx.is_none()
                    && target_slot.is_some_and(|slot| {
                        self.try_lean_local_array_push(code, slot, *target_name_idx)
                    });
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*target_name_idx))?;
                    let pre = self.attr_container_op_prologue(code, *target_name_idx, *target_slot);
                    let push = |vm: &mut Self| {
                        vm.exec_array_push_op(
                            code,
                            *target_name_idx,
                            *target_slot,
                            *value_source_idx,
                        )
                    };
                    if target_slot.is_some() {
                        push(self)?;
                    } else {
                        self.with_own_lexical_seeded(code, (*target_name_idx, None), push)?;
                    }
                    self.attr_container_op_epilogue(code, *target_name_idx, pre);
                }
                *ip += 1;
            }
            // Cost: O(a) plus the method body, a = arguments (`push_method_dispatch_frame`'s
            // MRO probes are memoized per `(class, method)`, see `user_method_probe_memo.rs`);
            // receiver env snapshot/compare O(1).
            OpCode::CallMethodMut { .. } => {
                #[cfg(feature = "jit")]
                let recording = code.jit.spec.recording();
                #[cfg(feature = "jit")]
                if recording {
                    self.spec_record_receiver(code, *ip);
                }
                self.arm_task_root_method(code);
                let r = self.exec_call_method_mut_site(code, *ip);
                self.async_state.disarm_task_root_call();
                if let Err(e) = r {
                    return Err(self.method_call_failed(code, *ip, e));
                }
                self.hllize_method_return();
                #[cfg(feature = "jit")]
                if recording {
                    self.spec_record_result(code, *ip);
                }
                *ip += 1;
            }
            // Cost: O(a) plus the callee's body, a = arguments.
            OpCode::RunAssignedCall(form) => {
                self.sync_source_line(code, *ip);
                self.exec_run_assigned_call_op(code, compiled_fns, *form)?;
                *ip += 1;
            }
            // Cost: O(a) plus the callee's body and the store, a = arguments.
            OpCode::AssignCallOnValue => {
                self.sync_source_line(code, *ip);
                self.exec_assign_call_on_value_op(compiled_fns)?;
                *ip += 1;
            }
            // Cost: O(a) plus the callee's body, a = arguments.
            OpCode::CallOnValue {
                arity,
                arg_sources_idx,
                bare_args,
            } => {
                self.sync_source_line(code, *ip);
                // This call site has just set the current line; a pending
                // call-site line left by an earlier call (`try { g }` records
                // the line of `g`'s call) is that call's, and would overwrite
                // the line the closure's frame is entered from.
                loan_env!(self, set_pending_callsite_line(None));
                // Set a resume point before propagating a control signal so an
                // enclosing `CONTROL {}` can `.resume` after this call — e.g.
                // `my $w = &warn; $w.("x")` raises a resumable `warn` signal from
                // inside the dispatched callable, exactly like a direct `warn`
                // (which the `CallFunc` arm above already handles).
                // ADR-19820 §5: a closure called from a parkable frame may
                // join the chain of frames a park saves.
                self.arm_task_root_call(code);
                let r = self.exec_call_on_value_op(
                    (code, *ip),
                    *arity,
                    *arg_sources_idx,
                    *bare_args,
                    compiled_fns,
                );
                self.async_state.disarm_task_root_call();
                if let Err(e) = r {
                    return Err(self.closure_call_failed(code, *ip, e));
                }
                *ip += 1;
            }
            // Cost: O(a) plus the callee's body, a = arguments.
            OpCode::CallOnCodeVar {
                name_idx,
                arity,
                arg_sources_idx,
                bare_args,
                upvalue,
                local_slot,
                static_arg_types,
            } => {
                self.sync_source_line(code, *ip);
                self.arm_task_root_call(code);
                let r = self.exec_call_on_code_var_op(
                    code,
                    *name_idx,
                    *arity,
                    *arg_sources_idx,
                    super::vm_call_func_ops::CodeVarSite {
                        bare_args: *bare_args,
                        static_arg_types: *static_arg_types,
                    },
                    match (upvalue, local_slot) {
                        (Some(index), _) => {
                            super::vm_call_func_ops::CodeVarBinding::Upvalue(*index)
                        }
                        (None, Some(slot)) => super::vm_call_func_ops::CodeVarBinding::Local(*slot),
                        (None, None) => super::vm_call_func_ops::CodeVarBinding::ByName,
                    },
                    compiled_fns,
                );
                self.async_state.disarm_task_root_call();
                if let Err(e) = r {
                    return Err(self.closure_call_failed(code, *ip, e));
                }
                *ip += 1;
            }
            // Cost: O(c) probe, c = enclosing `use`-blocks; on a hit O(a) plus the callee's
            // body, a = arguments; on a miss nothing (the `CallFunc` at ip + 1 runs).
            OpCode::LexImportCall { chain_idx } => {
                if let Some(next) = self.exec_lex_import_term_site(code, *ip, *chain_idx) {
                    *ip = next;
                } else if self.exec_lex_import_call_site(code, *ip, *chain_idx, compiled_fns)? {
                    *ip += 2;
                } else {
                    *ip += 1;
                }
            }
            // Cost: O(c) probe, c = enclosing `use`-blocks; on a hit the callee's
            // body; on a miss nothing (the `InfixFunc` at ip + 1 runs).
            // Cost: O(c) probe, c = enclosing `use`-blocks; on a hit the reduction or
            // hyper at ip + 1 with the bound routine; on a miss nothing (that op runs).
            OpCode::LexImportMeta {
                chain_idx,
                name_idx,
            } => {
                if self.exec_lex_import_meta_site(code, *ip, *chain_idx, *name_idx, compiled_fns)? {
                    *ip += 2;
                } else {
                    *ip += 1;
                }
            }
            // Cost: O(1) while no import set in the process binds an operator
            // (#18211): the op at ip + 1 runs as itself.
            OpCode::LexImportBuiltinOp { .. }
                if !crate::runtime::lexical_operator_import_flag::operator_import_possible() =>
            {
                *ip += 1;
            }
            // Cost: O(c) probe, c = enclosing `use`-blocks; then the op at
            // ip + 1, run here with the bound candidates in scope on a hit.
            OpCode::LexImportBuiltinOp {
                chain_idx,
                name_idx,
            } => {
                *ip = self.exec_lex_import_builtin_op_site(
                    code,
                    *ip,
                    *chain_idx,
                    *name_idx,
                    compiled_fns,
                )?;
            }
            OpCode::LexImportInfix {
                chain_idx,
                name_idx,
            } => {
                if self.exec_lex_import_infix_site(
                    code,
                    *ip,
                    *chain_idx,
                    *name_idx,
                    compiled_fns,
                )? {
                    *ip += 2;
                } else {
                    *ip += 1;
                }
            }

            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_09(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // -- Indexing --
            // Cost: O(1) for a snapshot hit (ADR-18637); otherwise as
            // `GetUpvalue` followed by `Index`.
            OpCode::IndexUpvalue { index, name_idx } => {
                self.exec_index_upvalue_op(code, *index, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) expected for a snapshot hit (ADR-18637 for hashes,
            // #19975); otherwise as `GetUpvalue` followed by `Index`.
            OpCode::KeyUpvalue { index, name_idx } => {
                self.exec_key_upvalue_op(code, *index, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) expected for a snapshot hit (#21212); otherwise as
            // the key's `GetLocal` / `LoadConst`, then `GetUpvalue` and
            // `Index`.
            OpCode::KeyUpvalueAt {
                index,
                name_idx,
                key,
            } => {
                self.exec_key_upvalue_at_op(code, *index, *name_idx, *key)?;
                *ip += 1;
            }
            // Cost: O(1) unless the target is a type object, then as its
            // parameterization (memoized for type arguments).
            OpCode::TypeNameSubscript { grouped, name_idx } => {
                self.exec_type_name_subscript_op(code, *grouped, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice, k = indices (see
            // exec_index_op_with_positional).
            OpCode::Index { is_positional } => {
                self.view_composed_aggregate_operand(1);
                if *is_positional {
                    self.note_bare_type_object_target(code, *ip);
                }
                if !self.read_element_to_modify(code, *ip, *is_positional)? {
                    self.with_key_site(code, *ip, 0, |vm| {
                        vm.exec_index_op_with_positional(*is_positional)
                    })?;
                    self.decont_native_pos_ref_on_top()?;
                }
                *ip += 1;
            }
            // Cost: O(s + 1), s = scalar wrappers around the array.
            OpCode::IsShapedArray => {
                let holder = self.stack.pop().unwrap_or(Value::NIL);
                let shaped = crate::value::shaped_array::is_shaped_array(holder.descalarize());
                self.stack
                    .push(if shaped { Value::TRUE } else { Value::FALSE });
                *ip += 1;
            }
            // Cost: O(1) for a single index; otherwise as Index.
            OpCode::IndexVarRef { is_positional } => {
                self.view_composed_aggregate_operand(1);
                self.exec_index_var_ref_op(*is_positional)?;
                *ip += 1;
            }
            // Cost: O(1) (element cell for a single index), otherwise as Index.
            OpCode::IndexInvocantRef {
                is_positional,
                vivify,
                slice_cells,
                cell,
            } => {
                if *is_positional {
                    self.note_bare_type_object_target(code, *ip);
                }
                if !self.read_element_to_modify(code, *ip, *is_positional)? {
                    self.with_key_site(code, *ip, 0, |vm| {
                        vm.exec_index_invocant_ref_op(*is_positional, *vivify, *slice_cells, *cell)
                    })?;
                }
                *ip += 1;
            }
            // Cost: O(1) (element cell for a single index), otherwise as Index.
            OpCode::IndexArgRef(mark) => {
                self.view_composed_aggregate_operand(1);
                if mark.is_positional {
                    self.note_bare_type_object_target(code, *ip);
                }
                if self.user_subscript_routine_may_answer(mark.is_positional) {
                    let wants_container = self.index_arg_callee_binds_container(code, mark);
                    if self.answer_user_subscript_on_top(mark.is_positional, wants_container)? {
                        *ip += 1;
                        return Ok(());
                    }
                }
                self.with_key_site(code, *ip, 0, |vm| {
                    vm.exec_index_arg_ref_op(code, mark, (*ip, compiled_fns))
                })?;
                *ip += 1;
            }
            // Cost: O(c), c = registered candidates of the callee's name.
            OpCode::RwArgCalleeBindsContainer(mark) => {
                let binds = self.rw_arg_callee_takes_container(code, mark);
                self.stack.push(Value::truth(binds));
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice, k = indices.
            OpCode::IndexAutovivifyLazy { is_positional } => {
                self.with_key_site(code, *ip, 0, |vm| {
                    vm.exec_index_autovivify_lazy_op(false, *is_positional)
                })?;
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice, k = indices.
            OpCode::IndexAutovivifyLazyTerminal {
                is_positional,
                raw_list_elem,
            } => {
                self.view_composed_aggregate_operand(1);
                if self.user_subscript_routine_may_answer(*is_positional)
                    && self.answer_user_subscript_on_top(*is_positional, false)?
                {
                    *ip += 1;
                    return Ok(());
                }
                if !*is_positional && self.refuse_key_of_list_on_top() {
                    *ip += 1;
                    return Ok(());
                }
                if *is_positional
                    && let Some(index) = self.stack.last()
                    && crate::vm::vm_var_ops::is_type_object_index(index)
                {
                    let index = index.clone();
                    let target = self.stack.iter().nth_back(1).cloned();
                    // No user candidate took it, just above.
                    return Err(self.type_object_index_error(&index, target.as_ref(), None));
                }
                self.with_key_site(code, *ip, 0, |vm| {
                    vm.exec_index_autovivify_lazy_op_raw_list_elem(
                        true,
                        *is_positional,
                        *raw_list_elem,
                    )
                })?;
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice, k = indices.
            OpCode::IndexTailElem { is_positional } => {
                self.view_composed_aggregate_operand(1);
                if *is_positional {
                    self.note_bare_type_object_target(code, *ip);
                }
                self.with_key_site(code, *ip, 0, |vm| {
                    vm.exec_index_tail_elem_op(*is_positional)
                })?;
                *ip += 1;
            }
            // Cost: O(1) amortized for a single index/key; O(k) for a slice (see
            // exec_delete_index_named_op).
            OpCode::DeleteIndexNamed(name_idx, slot, kind) => {
                let slot = &Self::frame_delete_slot(code, *slot);
                let lean = slot.is_some_and(|slot| {
                    self.try_lean_local_hash_delete(code, slot, *name_idx, *kind)
                });
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                    if slot.is_none() {
                        self.settle_captured_element(code.const_sym(*name_idx));
                    }
                    let pre = self.attr_elem_env_snapshot(code, *name_idx);
                    let below = self.stack.len().saturating_sub(1);
                    let count = self
                        .stack
                        .last()
                        .and_then(super::vm_one_item_subscript::slice_length);
                    let deleted = self.with_own_lexical_seeded(code, (*name_idx, *slot), |vm| {
                        vm.with_slip_root_as_list(code, *name_idx, *slot, |vm| {
                            vm.with_key_site(code, *ip, 0, |vm| {
                                vm.exec_delete_index_named_op(code, *name_idx, *slot, *kind)
                            })
                        })
                    });
                    self.answer_refused_removal(deleted, below, count)?;
                    self.mirror_attr_elem_env_to_cell(code, *name_idx, pre);
                }
                *ip += 1;
            }
            // Cost: O(1) amortized for a single index/key; O(k) for a slice, k = indices.
            OpCode::DeleteIndexExpr(kind) => {
                let below = self.stack.len().saturating_sub(2);
                let count = self
                    .stack
                    .last()
                    .and_then(super::vm_one_item_subscript::slice_length);
                let deleted =
                    self.with_key_site(code, *ip, 0, |vm| vm.exec_delete_index_expr_op(*kind));
                self.answer_refused_removal(deleted, below, count)?;
                *ip += 1;
            }
            // Cost: O(d), d = indices (a shaped array's shape lookup is O(d) too, see array_depth).
            OpCode::MultiDimIndex {
                ndims,
                is_positional,
            } => {
                self.exec_multi_dim_index_op(*ndims, *is_positional)?;
                *ip += 1;
            }
            // Cost: O(d + E), d = dimensions, E = selected leaves for slice assignment.
            OpCode::MultiDimIndexAssign {
                name_idx,
                target_slot,
                ndims,
                is_positional,
            } => {
                // `$s[0;1] = 1` is the type object's own `ASSIGN-POS` to refuse.
                let vivified = if *is_positional {
                    None
                } else {
                    self.vivify_typed_scalar(code, *name_idx, *target_slot, false, None)?
                };
                self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                let pre = self.attr_elem_env_snapshot(code, *name_idx);
                let stored = self.with_proxy_root(code, *name_idx, *target_slot, |vm| {
                    vm.with_own_lexical_seeded(code, (*name_idx, *target_slot), |vm| {
                        vm.exec_multi_dim_index_assign_op(
                            code,
                            *name_idx,
                            *target_slot,
                            *ndims,
                            *is_positional,
                        )
                    })
                });
                self.settle_vivified(code, *name_idx, *target_slot, vivified, stored)?;
                self.mirror_attr_elem_env_to_cell(code, *name_idx, pre);
                *ip += 1;
            }
            // Cost: O(p + d + E), p = prefix depth, d = dimensions, E = selected slice leaves.
            OpCode::MultiDimIndexAssignNested {
                name_idx,
                target_slot,
                prefix_depth,
                prefix_flags_idx,
                ndims,
                is_positional,
            } => {
                let positional = crate::vm::vm_typed_scalar_vivify::first_subscript_flag(
                    code,
                    *prefix_flags_idx,
                );
                let vivified =
                    self.vivify_typed_scalar(code, *name_idx, *target_slot, positional, None)?;
                self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                let pre = self.attr_elem_env_snapshot(code, *name_idx);
                let stored = self.with_own_lexical_seeded(code, (*name_idx, *target_slot), |vm| {
                    vm.exec_multi_dim_index_assign_nested_op(
                        code,
                        (*name_idx, *target_slot),
                        *prefix_depth,
                        *prefix_flags_idx,
                        *ndims,
                        *is_positional,
                    )
                });
                self.settle_vivified(code, *name_idx, *target_slot, vivified, stored)?;
                self.mirror_attr_elem_env_to_cell(code, *name_idx, pre);
                *ip += 1;
            }
            // Cost: O(d + E), d = dimensions, E = selected leaves for slice assignment.
            OpCode::MultiDimIndexAssignGeneric {
                ndims,
                is_positional,
            } => {
                self.exec_multi_dim_index_assign_generic_op(*ndims, *is_positional)?;
                *ip += 1;
            }
            // Cost: O(d + E), d = dimensions, E = selected leaves for a slice.
            OpCode::MultiDimIndexBindRef {
                ndims,
                is_positional,
            } => {
                self.exec_multi_dim_index_bind_ref_op(*ndims, *is_positional)?;
                *ip += 1;
            }
            // Cost: O(1), O(e) for a row of a shaped array, e = its elements.
            OpCode::ForElementSource(_) => {
                let element = self.stack.pop().unwrap_or(Value::NIL);
                let source = if element.is_varref() {
                    self.sigilless_loop_source(code, &element)
                } else {
                    crate::vm::vm_for_loop_topic_source::element_loop_source(element)
                };
                self.stack.push(source);
                *ip += 1;
            }
            // Cost: O(1), O(n) for a Buf of n elements.
            OpCode::ForBufElements => {
                let source = self.stack.pop().unwrap_or(Value::NIL);
                if source.with_deref(Value::is_proxy_value) {
                    self.proxied_loop_elements()?;
                } else if let Some(elements) =
                    self.element_reference(&source, &Value::WHATEVER, true)
                {
                    self.stack.pop();
                    self.stack.push(elements);
                }
                *ip += 1;
            }
            // Cost: see `exec_has_own_method_op`.
            OpCode::HasOwnMethod(name_idx) => {
                self.exec_has_own_method_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(1); O(n) for a Buf of n elements, and for an Array
            // wanted as a List.
            OpCode::HeldCells(cells) => {
                self.exec_held_cells_op(*cells)?;
                *ip += 1;
            }
            // Cost: O(E), E = nodes of the hash tree walked (the result has one entry per node).
            OpCode::HyperSlice(adverb) => {
                self.exec_hyper_slice_op(*adverb)?;
                *ip += 1;
            }
            // -- String interpolation --
            // Cost: O(1) for a single plain-Str part (`"$s"`, shared); O(parts) plus
            // the chars of the parts that are copied (non-Str parts and Str parts
            // under 256 bytes) when the result is built as strands (ADR-0120);
            // O(n), n = total chars, for a result under `STRAND_MIN_BYTES`.
            OpCode::StringConcat(n) => {
                self.exec_string_concat_at(code, *ip, *n)?;
                *ip += 1;
            }

            // -- Loop control --
            //
            // With no construct on the dynamic chain to act on, a loop-control
            // statement is an ordinary catchable `X::ControlFlow`, not a signal
            // (`try { { next } }` in rakudo leaves `$!` holding it). The check
            // has to be dynamic: `sub f { next }` called from a loop body is
            // legal, so neither the lexical nesting nor the call boundary
            // answers it. See `runtime/loop_handler_depth.rs`.
            // Cost: O(1) (raises a control signal; the unwind is paid by the loop).
            OpCode::Last(label) => {
                self.drop_pending_marks();
                return Err(crate::runtime::loop_handler_depth::loop_control_signal(
                    crate::value::Control::Last,
                    label.clone(),
                ));
            }
            // Cost: O(1) (raises a control signal).
            OpCode::Next(label) => {
                self.drop_pending_marks();
                return Err(crate::runtime::loop_handler_depth::loop_control_signal(
                    crate::value::Control::Next,
                    label.clone(),
                ));
            }
            // Cost: O(1) (raises a control signal carrying the popped value).
            OpCode::LastValue => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                return Err(crate::builtins::label::loop_control_value_signal(
                    crate::value::Control::Last,
                    value,
                ));
            }
            // Cost: O(1) (raises a control signal carrying the popped value).
            OpCode::NextValue => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                return Err(crate::builtins::label::loop_control_value_signal(
                    crate::value::Control::Next,
                    value,
                ));
            }
            // Cost: O(1).
            OpCode::LoopControlLabelArg(is_last) => {
                if let Some(name) = self.stack.last().and_then(crate::value::label::label_name) {
                    self.stack.pop();
                    let control = if *is_last {
                        crate::value::Control::Last
                    } else {
                        crate::value::Control::Next
                    };
                    return Err(crate::runtime::loop_handler_depth::loop_control_signal(
                        control,
                        Some(name),
                    ));
                }
                *ip += 1;
            }
            // Cost: O(1) (raises a control signal).
            OpCode::Redo(label) => {
                self.drop_pending_marks();
                return Err(crate::runtime::loop_handler_depth::loop_control_signal(
                    crate::value::Control::Redo,
                    label.clone(),
                ));
            }

            // -- Given/When control --
            // Cost: O(g), g = open inline `given` scopes.
            OpCode::Proceed => {
                let signal = self.proceed_error();
                self.note_control_raise_site(code, *ip);
                return Err(signal);
            }
            // Cost: O(1).
            OpCode::Succeed => {
                let signal = self.succeed_error(None);
                self.note_control_raise_site(code, *ip);
                return Err(signal);
            }
            // Cost: O(1).
            OpCode::ReactDone => {
                // `done` outside any react/supply drive loop is an ordinary
                // catchable `X::ControlFlow`, not an escaping signal — same
                // dynamic-scope reasoning as `next`/`last`/`redo` above. See
                // `runtime::react_done_handler_depth` for why this has to be
                // a per-thread depth rather than an `Interpreter` field: a
                // `whenever` callback often runs on a scheduler worker thread
                // distinct from the one that started the react/supply.
                self.note_control_raise();
                self.note_control_raise_site(code, *ip);
                if !crate::runtime::react_done_handler_depth::react_done_handler_in_scope() {
                    return Err(RuntimeError::react_done_signal());
                }
                return Err(RuntimeError::done_signal());
            }
            // Cost: O(1).
            OpCode::SupplyBodyDone => {
                return Err(RuntimeError::supply_body_done_signal());
            }
            // Cost: O(1) once the type's answer is memoized for the registry
            // generation; O(d) role probes otherwise, d = subset nesting depth.
            OpCode::ReadonlyParamCellTyped(type_idx) => {
                self.exec_readonly_param_cell_typed_at(code, *type_idx, ip)?;
            }
            // Cost: O(1).
            OpCode::TagContainerRef(name_idx, Some(slot))
                if self.hand_on_result_aggregate(code, *name_idx, *slot) =>
            {
                self.topic_state.container_ref_var = None;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::TagContainerRef(name_idx, slot) => {
                let name = code.const_sym(*name_idx);
                self.topic_state.container_ref_var =
                    Some((name, *slot, self.container_tag_frame(code)));
                self.topic_state.container_ref_reversed = false;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ClearContainerRefTag => {
                self.topic_state.container_ref_var = None;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::TagContainerRefReversed(name_idx, slot) => {
                let name = code.const_sym(*name_idx);
                self.topic_state.container_ref_var =
                    Some((name, *slot, self.container_tag_frame(code)));
                self.topic_state.container_ref_reversed = true;
                *ip += 1;
            }
            // Cost: O(1) plus the Index read (name copy O(m), m = name bytes).
            OpCode::TagElementSource {
                container_idx,
                positional,
                observed,
            } => {
                let container =
                    crate::vm::vm_value_helpers::const_str(code, *container_idx).to_string();
                let positional = *positional;
                let index = self.stack.pop().unwrap_or(Value::NIL);
                let index = if positional {
                    self.itemized_as_single_subscript(index, true)?
                } else {
                    index
                };
                // The compiler pushed the container itself below the index, read
                // the way any other occurrence of that variable is read — a
                // by-name lookup here missed a `gather` body's captured outer
                // lexical and a nested sub's gate-authoritative local slot.
                // Read the element value `container[index]` and push it as the
                // topic, reusing the standard index op so all container shapes
                // (Array/Hash/ContainerRef/typed) are handled uniformly.
                if self.push_vivifying_element_topic(&[(index.clone(), positional)], *observed)? {
                    self.topic_state.element_source = Some((container, vec![(index, positional)]));
                    *ip += 1;
                    return Ok(());
                }
                self.topic_state.element_topic_cell = None;
                self.stack.push(index.clone());
                if *observed && self.take_bare_element_topic(positional)? {
                    self.topic_state.element_source = None;
                } else if let Some(reference) = self.take_element_reference(positional) {
                    // The topic writes the element itself.
                    self.stack.push(reference);
                    self.topic_state.element_source = None;
                } else {
                    self.exec_index_op_with_positional(positional)?;
                    self.topic_state.element_source = Some((container, vec![(index, positional)]));
                }
                *ip += 1;
            }
            // Cost: O(k + d), k = path length (one index op per level, each its own cost),
            // d = env tiers probed for the container name; plus an O(k) path copy.
            OpCode::TagElementSourcePath {
                container_idx,
                positionals,
                observed,
            } => {
                let container =
                    crate::vm::vm_value_helpers::const_str(code, *container_idx).to_string();
                let mut indices = Vec::with_capacity(positionals.len());
                for _ in positionals {
                    indices.push(self.stack.pop().unwrap_or(Value::NIL));
                }
                indices.reverse();
                for (index, positional) in indices.iter_mut().zip(positionals) {
                    if *positional {
                        *index = self.itemized_as_single_subscript(index.clone(), true)?;
                    }
                }

                let path: Vec<_> = indices
                    .iter()
                    .cloned()
                    .zip(positionals.iter().copied())
                    .collect();
                if self.push_vivifying_element_topic(&path, *observed)? {
                    self.topic_state.element_source = Some((container, path));
                    *ip += 1;
                    return Ok(());
                }
                // The root container sits below the indices (see
                // `TagElementSource`).
                let mut current = self.stack.pop().unwrap_or(Value::NIL);
                let last = indices.len().saturating_sub(1);
                let mut is_reference = false;
                self.topic_state.element_topic_cell = None;
                for (at, (index, positional)) in
                    indices.iter().zip(positionals.iter().copied()).enumerate()
                {
                    self.stack.push(current);
                    self.stack.push(index.clone());
                    if at == last && *observed && self.take_bare_element_topic(positional)? {
                        current = self.stack.pop().unwrap_or(Value::NIL);
                        is_reference = true;
                        break;
                    }
                    if at == last
                        && let Some(reference) = self.take_element_reference(positional)
                    {
                        current = reference;
                        is_reference = true;
                        break;
                    }
                    self.exec_index_op_with_positional(positional)?;
                    current = self.stack.pop().unwrap_or(Value::NIL);
                }
                self.stack.push(current);
                // A topic that is the element's own container writes it itself.
                self.topic_state.element_source = (!is_reference).then(|| {
                    (
                        container,
                        indices
                            .into_iter()
                            .zip(positionals.iter().copied())
                            .collect(),
                    )
                });
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ClearElementSource => {
                self.clear_element_source();
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ForgetSlot(slot) => {
                self.forget_slot(code, *slot as usize);
                *ip += 1;
            }
            OpCode::PublishReplayedOur(name_idx) => {
                self.publish_replayed_our(crate::vm::vm_value_helpers::const_str(code, *name_idx));
                *ip += 1;
            }

            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_10(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(e), e = elements dropped; the slot lookup is one probe of the chunk's name
            // index.
            OpCode::UndefineAggregate(name_idx) => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                // `undefine @q` assigns `Empty`, which a bound List refuses.
                if let Some(holder) =
                    self.bound_positional_store_holder(code, name, code.const_sym(*name_idx))
                {
                    self.store_into_bound_positional(&holder, &Value::slip(Vec::new()))?;
                    self.stack.push(holder);
                    *ip += 1;
                    return Ok(());
                }
                // Nor does an array with a shape take it.
                let held = self
                    .find_local_slot(code, name)
                    .map(|slot| self.locals[slot].clone())
                    .or_else(|| self.get_env_with_main_alias(name));
                // Nor a Map or a quant hash.
                if let Some(refusal) = held
                    .as_ref()
                    .and_then(|held| crate::vm::vm_check_read_only::undefine_refusal(name, held))
                {
                    return Err(refusal);
                }
                if held.is_some_and(|held| {
                    held.with_deref(crate::runtime::utils::shaped_array_shape)
                        .is_some()
                }) {
                    crate::vm::vm_var_assign_ops::shaped_store_source(Value::slip(Vec::new()))?;
                }
                if let Some(val) = self.get_env_with_main_alias(name) {
                    match val.view() {
                        ValueView::Array(arc, _) => crate::vm::vm_helpers::clear_array_node(&arc),
                        ValueView::Hash(arc) => crate::vm::vm_helpers::clear_hash_node(&arc),
                        // Slice 2a: a `=`-array-shared source (`my $r = @ary`) holds
                        // the aggregate inside a shared `ContainerRef` cell; clear it
                        // through the cell so every alias (`$r`) observes the empty.
                        ValueView::ContainerRef(cell) => {
                            crate::vm::vm_helpers::clear_aggregate_cell(&cell)
                        }
                        _ => {}
                    }
                }
                // Also update locals if present
                if let Some(slot) = self.find_local_slot(code, name) {
                    match self.locals[slot].view() {
                        ValueView::Array(arc, _) => crate::vm::vm_helpers::clear_array_node(&arc),
                        ValueView::Hash(arc) => crate::vm::vm_helpers::clear_hash_node(&arc),
                        ValueView::ContainerRef(cell) => {
                            crate::vm::vm_helpers::clear_aggregate_cell(&cell)
                        }
                        _ => {
                            self.locals[slot] = Value::NIL;
                            self.flush_local_to_env(code, slot);
                        }
                    }
                }
                // The statement's value is the emptied container.
                let emptied = match self.find_local_slot(code, name) {
                    Some(slot) => self.locals[slot].clone(),
                    None => self.get_env_with_main_alias(name).unwrap_or(Value::NIL),
                };
                self.stack.push(emptied);
                *ip += 1;
            }

            // -- Postfix operators --
            // Cost: O(1).
            OpCode::PostIncrement(name_idx, slot) => {
                if slot.is_none()
                    && let Some(done) =
                        self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                self.exec_scalar_incdec_op(
                    code,
                    *name_idx,
                    *slot,
                    IncDec {
                        increment: true,
                        prefix: false,
                    },
                )?;
                if let Some(slot) = slot {
                    self.publish_state_local(code, *slot);
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PostDecrement(name_idx, slot) => {
                if slot.is_none()
                    && let Some(done) =
                        self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                self.exec_scalar_incdec_op(
                    code,
                    *name_idx,
                    *slot,
                    IncDec {
                        increment: false,
                        prefix: false,
                    },
                )?;
                if let Some(slot) = slot {
                    self.publish_state_local(code, *slot);
                }
                *ip += 1;
            }
            // Cost: O(1) for a single index/key.
            OpCode::PostIncrementIndex(name_idx, slot, is_positional) => {
                // The plain step on a declared or captured `@` or `%`
                // (`vm_array_incdec_lean`, `vm_var_incdec_lean`).
                let lean = if *is_positional {
                    self.try_lean_array_incdec(code, *slot, *name_idx, true, false)
                } else {
                    self.try_lean_hash_incdec(code, *slot, *name_idx, true, false)
                };
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                    if slot.is_none() {
                        self.settle_captured_element(code.const_sym(*name_idx));
                    }
                    self.with_package_lexical_seeded(code, (*name_idx, *slot), |vm| {
                        vm.with_key_site(code, *ip, 0, |vm| {
                            vm.exec_inc_dec_index_dispatch(
                                code,
                                *name_idx,
                                *slot,
                                true,
                                false,
                                *is_positional,
                            )
                        })
                    })?;
                }
                *ip += 1;
            }
            // Cost: O(1) for a single index/key.
            OpCode::PostDecrementIndex(name_idx, slot, is_positional) => {
                // The plain step on a declared or captured `@` or `%`
                // (`vm_array_incdec_lean`, `vm_var_incdec_lean`).
                let lean = if *is_positional {
                    self.try_lean_array_incdec(code, *slot, *name_idx, false, false)
                } else {
                    self.try_lean_hash_incdec(code, *slot, *name_idx, false, false)
                };
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                    if slot.is_none() {
                        self.settle_captured_element(code.const_sym(*name_idx));
                    }
                    self.with_package_lexical_seeded(code, (*name_idx, *slot), |vm| {
                        vm.with_key_site(code, *ip, 0, |vm| {
                            vm.exec_inc_dec_index_dispatch(
                                code,
                                *name_idx,
                                *slot,
                                false,
                                false,
                                *is_positional,
                            )
                        })
                    })?;
                }
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice (see
            // exec_index_assign_expr_named_op). With `concat_append`, plus the
            // append: amortized O(m) in place, m = chars of the RHS, or O(n + m)
            // when the element's string is shared or a gate declines, n = chars
            // already in the element (see exec_index_concat_append_op).
            OpCode::IndexAssignExprNamed {
                name_idx,
                is_positional,
                index_first,
                concat_append,
                element_share,
                ..
            } => {
                if let Some(done) = self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                if !*concat_append
                    && !*element_share
                    && self.try_lean_captured_element_store(
                        code,
                        *name_idx,
                        *is_positional,
                        *index_first,
                    )
                {
                    *ip += 1;
                    return Ok(());
                }
                if let Some(stored) = self.compound_store_through_accessor(
                    code,
                    *ip,
                    (*name_idx, None),
                    *is_positional,
                    *index_first,
                ) {
                    self.worded_store_result(code, *ip, stored)?;
                    *ip += 1;
                    return Ok(());
                }
                if self.write_back_is_settled(code, *ip, *name_idx, None, *is_positional) {
                    // `[value, index]` → `[value]`.
                    self.stack.pop();
                    *ip += 1;
                    return Ok(());
                }
                let below = usize::from(*index_first) + usize::from(*concat_append);
                let stored = self.with_key_site(code, *ip, below, |vm| {
                    vm.exec_index_assign_store(
                        code,
                        *ip,
                        *name_idx,
                        None,
                        *is_positional,
                        *index_first,
                        *concat_append,
                        *element_share,
                    )
                });
                self.worded_store_result(code, *ip, stored)?;
                *ip += 1;
            }
            // Cost: as `IndexAssignExprNamed`'s; the store reads the slot
            // instead of resolving the name when the code declares it. O(1)
            // amortized for a plain element of a plain `@`/`%` local (#19285).
            OpCode::IndexAssignLocal {
                slot,
                name_idx,
                is_positional,
                index_first,
                concat_append,
                element_share,
                ..
            } => {
                if !*concat_append
                    && !*element_share
                    && self.try_lean_local_element_store(
                        code,
                        *slot,
                        *name_idx,
                        *is_positional,
                        *index_first,
                    )
                {
                    *ip += 1;
                    return Ok(());
                }
                if let Some(stored) = self.compound_store_through_accessor(
                    code,
                    *ip,
                    (*name_idx, Some(*slot)),
                    *is_positional,
                    *index_first,
                ) {
                    self.worded_store_result(code, *ip, stored)?;
                    *ip += 1;
                    return Ok(());
                }
                if self.write_back_is_settled(code, *ip, *name_idx, Some(*slot), *is_positional) {
                    // `[value, index]` → `[value]`.
                    self.stack.pop();
                    *ip += 1;
                    return Ok(());
                }
                let below = usize::from(*index_first) + usize::from(*concat_append);
                let stored = self.with_key_site(code, *ip, below, |vm| {
                    vm.exec_index_assign_store(
                        code,
                        *ip,
                        *name_idx,
                        Some(*slot),
                        *is_positional,
                        *index_first,
                        *concat_append,
                        *element_share,
                    )
                });
                self.worded_store_result(code, *ip, stored)?;
                *ip += 1;
            }
            // Cost: O(1) for a single index/key.
            OpCode::IndexElemAutoviv {
                name_idx,
                is_positional,
                target_slot,
                viv_hash,
            } => {
                let vivified =
                    self.vivify_typed_scalar_at_top(code, *name_idx, *target_slot, *is_positional)?;
                let pre = self.attr_elem_op_prologue(code, *name_idx, *target_slot);
                let element = self.with_proxy_root(code, *name_idx, *target_slot, |vm| {
                    vm.exec_index_elem_autoviv_op(
                        code,
                        *name_idx,
                        *is_positional,
                        *target_slot,
                        *viv_hash,
                    )
                });
                self.settle_vivified(code, *name_idx, *target_slot, vivified, element)?;
                self.attr_elem_op_epilogue(code, *name_idx, pre);
                *ip += 1;
            }
            // Cost: O(m), m = key bytes (name built by `format!`), plus an O(1) avg stash store.
            OpCode::IndexAssignPseudoStashNamed {
                stash_name_idx,
                key_name_idx,
            } => {
                self.exec_index_assign_pseudo_stash_named_op(code, *stash_name_idx, *key_name_idx)?;
                *ip += 1;
            }
            // Cost: O(m), m = key bytes (name built by `format!`), plus an O(1) avg stash store;
            // a `&` key re-aliasing a multi reads its family from the base-name key index,
            // O(k·p + c·log c) amortized, k = keys sharing the name's base name, p = enclosing
            // packages, c = candidates (see `index_assign_named_package_stash`); a named
            // package's sigiled non-`&` key reads that one stash entry, O(k) as
            // GetPseudoStashKeyed, while an unsigiled key builds the whole stash, O(v),
            // v = env entries (-- see #9171). Rakudo: O(1).
            OpCode::IndexAssignPseudoStashKeyed { stash_name_idx } => {
                self.exec_index_assign_pseudo_stash_keyed_op(code, *stash_name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) (two single-key/index levels).
            OpCode::IndexAssignExprNested {
                name_idx,
                outer_positional,
                inner_positional,
                target_slot,
            } => {
                let target_slot = &Self::frame_delete_slot(code, *target_slot);
                if let Some(done) = self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                if let Some(stored) = self.nested_store_through_accessor(
                    code,
                    *ip,
                    (*name_idx, *target_slot),
                    *outer_positional,
                    *inner_positional,
                ) {
                    self.worded_store_result(code, *ip, stored)?;
                    *ip += 1;
                    return Ok(());
                }
                self.exec_index_assign_nested_store(
                    code,
                    *ip,
                    *name_idx,
                    *target_slot,
                    [*inner_positional, *outer_positional],
                )?;
                *ip += 1;
            }
            // Cost: O(p), p = subscript depth.
            OpCode::IndexAssignDeepNested {
                name_idx,
                depth,
                positional_flags_idx,
                target_slot,
                one_subscript,
            } => {
                if *one_subscript {
                    self.refuse_bind_to_slice(code, (*name_idx, *target_slot), *depth)?;
                }
                self.exec_index_assign_deep_store(
                    code,
                    *ip,
                    *name_idx,
                    *target_slot,
                    *depth,
                    *positional_flags_idx,
                )?;
                *ip += 1;
            }

            // -- Unary coercion --
            // Cost: O(1) on a number; O(n) on a Str, n = chars (parse); O(1) `.elems` on a list.
            OpCode::NumCoerce => {
                self.sync_source_line(code, *ip);
                self.with_named_operand_site(code, *ip, |vm| vm.exec_num_coerce_op())?;
                *ip += 1;
            }
            // Cost: O(1) on a plain Str (shared); otherwise O(t), t = chars of the
            // result (a list is stringified element by element).
            OpCode::StrCoerce => {
                self.sync_source_line(code, *ip);
                // #11217: a render truncated by a stack overflow raises.
                crate::value::render_guard::check_render(self.exec_str_coerce_op(
                    code.interp_part_names_at(*ip).first().copied().flatten(),
                ))?;
                *ip += 1;
            }
            // Cost: O(s), s = string endpoint length, plus the operand's FETCH or coercion.
            OpCode::UptoRange => {
                self.exec_upto_range_op()?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MetaAssignIdentity(identity) => {
                // Only the (cold) no-zero-argument operators throw, so pay the
                // line sync on the error path rather than every `$i += 1`.
                self.exec_meta_assign_identity_op(*identity)
                    .inspect_err(|_| {
                        self.sync_source_line(code, *ip);
                    })?;
                *ip += 1;
            }

            // -- Prefix increment/decrement --
            // Cost: O(1).
            OpCode::PreIncrement(name_idx, slot) => {
                if slot.is_none()
                    && let Some(done) =
                        self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                self.exec_scalar_incdec_op(
                    code,
                    *name_idx,
                    *slot,
                    IncDec {
                        increment: true,
                        prefix: true,
                    },
                )?;
                if let Some(slot) = slot {
                    self.publish_state_local(code, *slot);
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::PreDecrement(name_idx, slot) => {
                if slot.is_none()
                    && let Some(done) =
                        self.exec_on_promise_dynamic(code, ip, compiled_fns, *name_idx)
                {
                    return done;
                }
                self.exec_scalar_incdec_op(
                    code,
                    *name_idx,
                    *slot,
                    IncDec {
                        increment: false,
                        prefix: true,
                    },
                )?;
                if let Some(slot) = slot {
                    self.publish_state_local(code, *slot);
                }
                *ip += 1;
            }
            // Cost: O(1) for a single index/key.
            OpCode::PreIncrementIndex(name_idx, slot, is_positional) => {
                // The plain step on a declared or captured `@` or `%`
                // (`vm_array_incdec_lean`, `vm_var_incdec_lean`).
                let lean = if *is_positional {
                    self.try_lean_array_incdec(code, *slot, *name_idx, true, true)
                } else {
                    self.try_lean_hash_incdec(code, *slot, *name_idx, true, true)
                };
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                    if slot.is_none() {
                        self.settle_captured_element(code.const_sym(*name_idx));
                    }
                    self.with_package_lexical_seeded(code, (*name_idx, *slot), |vm| {
                        vm.with_key_site(code, *ip, 0, |vm| {
                            vm.exec_inc_dec_index_dispatch(
                                code,
                                *name_idx,
                                *slot,
                                true,
                                true,
                                *is_positional,
                            )
                        })
                    })?;
                }
                *ip += 1;
            }
            // Cost: O(1) for a single index/key.
            OpCode::PreDecrementIndex(name_idx, slot, is_positional) => {
                // The plain step on a declared or captured `@` or `%`
                // (`vm_array_incdec_lean`, `vm_var_incdec_lean`).
                let lean = if *is_positional {
                    self.try_lean_array_incdec(code, *slot, *name_idx, false, true)
                } else {
                    self.try_lean_hash_incdec(code, *slot, *name_idx, false, true)
                };
                if !lean {
                    self.refuse_type_object_attribute(code.const_sym(*name_idx))?;
                    if slot.is_none() {
                        self.settle_captured_element(code.const_sym(*name_idx));
                    }
                    self.with_package_lexical_seeded(code, (*name_idx, *slot), |vm| {
                        vm.with_key_site(code, *ip, 0, |vm| {
                            vm.exec_inc_dec_index_dispatch(
                                code,
                                *name_idx,
                                *slot,
                                false,
                                true,
                                *is_positional,
                            )
                        })
                    })?;
                }
                *ip += 1;
            }

            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_11(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // -- Variable access --
            // Cost: O(1) (an env probe per scope tier; `$<name>` adds one hash AT-KEY).
            OpCode::GetCaptureVar(name_idx, slot) => {
                self.exec_get_capture_var_op(code, *name_idx, *slot);
                *ip += 1;
            }
            // Cost: O(s + f) for a registered routine, s = visible env names that are not plain
            // user lexicals, f = the routine's free vars (its code object's filtered capture,
            // `routine_code_object_env`); O(1) for a `&`-sigil local. Plus O(p + t) for a non-local
            // read, p/t = the chunk's own `sub` / `regex`-`token`-`rule` declaration plans.
            OpCode::GetCodeVar(name_idx) => {
                self.exec_get_code_var_op(code, *name_idx, None)?;
                *ip += 1;
            }
            // Cost: O(1) for a bound slot; else O(s + f) as `GetCodeVar`, s = visible env
            // names that are not plain user lexicals, f = the routine's free vars.
            OpCode::GetCodeVarLocal { name_idx, slot } => {
                self.exec_get_code_var_op(code, *name_idx, Some(*slot as usize))?;
                *ip += 1;
            }

            // -- Assignment as expression --
            // Cost: O(1) for a scalar; O(e) for a whole @/% assignment, e = elements assigned.
            OpCode::AssignExpr(name_idx, dot_twigil_rmw) => {
                if *dot_twigil_rmw
                    || !(self.exec_lexsub_free_store(code, *name_idx, true)?
                        || self.exec_set_global_attr_array_fast(code, *name_idx, true)?)
                {
                    self.exec_assign_expr_op(code, *name_idx, *dot_twigil_rmw)?;
                    self.note_attr_array_expr_site(code, *name_idx);
                }
                *ip += 1;
            }
            // Cost: O(1) plus the method call; a whole-container topic adds O(e) list/hash
            // coercion, e = its elements (the slot writes probe the chunk's name index).
            OpCode::TopicDotAssign(name_idx) => {
                self.exec_topic_dot_assign_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) (locked read-modify-write) plus the base op's cost; `~=` of a
            // Str appends in place, amortized O(m), m = chars of the RHS.
            OpCode::AtomicCompoundVar {
                name_idx,
                op,
                identity,
                fatal,
                native,
            } => {
                let update = super::vm_var_assign_post_incdec::CompoundUpdate {
                    op: *op,
                    fatal: *fatal,
                    native: *native,
                };
                self.exec_atomic_compound_var_op(code, *name_idx, update, *identity)?;
                *ip += 1;
            }

            // -- Loops --
            // Cost: O(1) per iteration plus the body (O(s) state-local sync when the body declares
            // `state`).
            OpCode::WhileLoop {
                cond_end,
                body_end,
                label,
                collect,
                isolate_topic,
                fresh_state,
            } => {
                self.sync_source_line(code, *ip);
                let spec = vm_control_ops::WhileLoopSpec {
                    cond_end: *cond_end,
                    body_end: *body_end,
                    label: label.clone(),
                    collect: *collect,
                    isolate_topic: *isolate_topic,
                    fresh_state: *fresh_state,
                };
                self.exec_while_loop_op(code, &spec, ip, compiled_fns)?;
            }
            // Cost: O(1) per iteration on a Range, a lazy source or a plain Array read in
            // place; O(e) at entry otherwise, e = elements copied (see
            // exec_for_loop_op_inner).
            OpCode::ForLoop(spec) => {
                self.sync_source_line(code, *ip);
                self.exec_for_loop_op(code, spec, ip, compiled_fns)?;
            }
            // Cost: O(1).
            OpCode::RestoreForParam => {
                // Restore the single named for-loop param's prior binding now
                // that the loop's LAST/post phasers (which needed the param at
                // its final value) have run. Paired with the push the ForLoop
                // opcode performs on normal completion.
                // A loop param that shares a compile-time local slot with an
                // enclosing binding of the same bare name overwrote that slot
                // each iteration; the restore writes the saved value back
                // through it too (see `ForParamRestore::colliding_slot`).
                if let Some(entry) = self.topic_state.for_param_restore_stack.pop() {
                    self.restore_saved_for_param(entry);
                }
                *ip += 1;
            }
            // Cost: O(1) per iteration plus the body.
            OpCode::CStyleLoop {
                cond_end,
                step_start,
                body_end,
                label,
                collect,
            } => {
                self.sync_source_line(code, *ip);
                let spec = vm_control_ops::CStyleLoopSpec {
                    cond_end: *cond_end,
                    step_start: *step_start,
                    body_end: *body_end,
                    label: label.clone(),
                    collect: *collect,
                };
                self.exec_cstyle_loop_op(code, &spec, ip, compiled_fns)?;
            }

            // -- Given/When/Default --
            // Cost: O(1) amortized, one topic scope record and a slot store.
            OpCode::GivenEnter {
                slot,
                topic_readonly,
                tagged_source,
                catch,
            } => {
                self.sync_source_line(code, *ip);
                if !*tagged_source {
                    self.topic_state.container_ref_var = None;
                }
                let topic_readonly = *topic_readonly
                    || (*tagged_source && self.topic_state.container_ref_var.is_none());
                self.exec_inline_given_enter(
                    code,
                    *slot,
                    topic_readonly,
                    catch.is_some().then_some(*ip as u32),
                );
                *ip = self.topic_state.given_start(*ip);
            }
            // Cost: O(1) amortized, one topic scope record and a slot clear.
            OpCode::GivenLeave => {
                self.exec_inline_given_leave();
                *ip += 1;
            }
            // Cost: O(1) plus the body.
            OpCode::Given {
                body_end,
                topic_readonly,
                pointy_param_idx,
                restore_outer_topic,
                has_pointy_topic_binding,
                pointy_rw,
                tagged_source,
                topic_slot,
            } => {
                self.sync_source_line(code, *ip);
                // A tag the topic did not set is a stale one from an earlier
                // assignment expression: drop it so the body's writeback
                // cannot target that unrelated variable.
                if !*tagged_source {
                    self.topic_state.container_ref_var = None;
                }
                // A tagged topic whose tag was cleared (a choice topic that
                // picked a value, `given $a // 2`) is a read-only value (#20102).
                let topic_readonly = *topic_readonly
                    || (*tagged_source && self.topic_state.container_ref_var.is_none());
                if let Some(slot) = topic_slot {
                    self.exec_given_slot_op(
                        code,
                        *body_end,
                        *slot,
                        topic_readonly,
                        ip,
                        compiled_fns,
                    )?;
                } else {
                    self.exec_given_op(
                        code,
                        *body_end,
                        topic_readonly,
                        *pointy_param_idx,
                        *restore_outer_topic,
                        *has_pointy_topic_binding,
                        *pointy_rw,
                        ip,
                        compiled_fns,
                    )?;
                }
            }
            // Cost: O(1) plus the smartmatch (its cost depends on the matcher).
            OpCode::WhenTest {
                slot,
                matcher_kind,
                keep_falsy,
            } => {
                self.exec_when_test_op(code, *slot, *matcher_kind, *keep_falsy)?;
                *ip += 1;
            }
            // Cost: O(1) plus the smartmatch (its cost depends on the matcher) and the body.
            OpCode::When {
                body_end,
                statement_modifier,
                matcher_kind,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_when_op(
                    code,
                    *body_end,
                    *statement_modifier,
                    *matcher_kind,
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(1) plus the body.
            OpCode::Default { body_end } => {
                self.sync_source_line(code, *ip);
                self.exec_default_op(code, *body_end, ip, compiled_fns)?;
            }

            // -- Repeat loop --
            // Cost: O(1) per iteration plus the body.
            OpCode::RepeatLoop {
                cond_end,
                body_end,
                label,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_repeat_loop_op(code, *cond_end, *body_end, label, ip, compiled_fns)?;
            }

            // -- Exception handling --
            // Cost: O(1) plus the body. A CONTROL or resume-capable CATCH region pays
            // O(c + f) once per code object / function-table version for its shared
            // handler copy, c = ops + constants, f = compiled functions.
            OpCode::TryCatch {
                catch_start,
                control_start,
                body_end,
                explicit_catch,
                catch_value,
                resume_safe,
                control_offers,
                is_bare_block,
                traps,
                failure_value,
                ..
            } => {
                self.sync_source_line(code, *ip);
                let region = *ip;
                self.exec_try_catch_op(
                    code,
                    *catch_start,
                    *control_start,
                    *body_end,
                    *explicit_catch,
                    *catch_value,
                    *resume_safe,
                    *control_offers,
                    *is_bare_block,
                    *traps,
                    *failure_value,
                    ip,
                    compiled_fns,
                )?;
                self.suspend_after_region(code, region, ip)?;
            }

            // -- Error handling --
            // Cost: O(A) for the declared-attribute check, A = attributes of the class; the error
            // path pays O(s) for the backtrace.
            OpCode::RuntimeHasDecl(spec) => {
                // A `has`-attribute declaration that reached the VM instead of
                // being installed declaratively by `register_class_decl`. Four
                // cases:
                // 1. A class body is currently being registered (`class Foo {
                //    BEGIN EVAL q[has $.x] }`) — attach the attribute to that
                //    class.
                // 2. This declaration sits inside a `sub`/`method` (or a
                //    control-flow block within either) lexically nested in a
                //    class body (`class C { method m { has $!g = 3 } }`, #8441
                //    gap 1). `collect_nested_has_decl_stmts` (opcode.rs) already
                //    surfaced it to that class's composition, so the attribute
                //    (with its default wired for per-instance construction, the
                //    same way an ordinary top-level `has` is) is already on
                //    `current_package()`'s definition by the time any method
                //    runs — rakudo treats `has` as a compile-time declarator
                //    whose runtime control-flow position is irrelevant, so
                //    reaching this statement at run time never declares it
                //    again: it only binds the default, which can read the
                //    variables of the block.
                // 3. An `EVAL` a class or role body runs (`class C { EVAL
                //    q[has $.x] }`): the class is composed already, so rakudo
                //    accepts the declaration and nothing comes of it.
                // 4. None of these: throw the pre-built X::Attribute error.
                if let Some(class_name) = self.types.defining_class.clone() {
                    self.register_runtime_attribute(&class_name, spec)?;
                    *ip += 1;
                } else if self.type_declares_attribute(&spec.enclosing_class, &spec.decl)
                    || self.type_declares_attribute(
                        self.lexical_closure_package_sym().as_str(),
                        &spec.decl,
                    )
                    || self.package_body_accepts_attributes()
                {
                    // A lexical or nested class is stored under a name of
                    // its own, which its running code knows.
                    let running = self.lexical_closure_package_sym();
                    self.bind_nested_attribute_default(
                        &[running.as_str(), &spec.enclosing_class],
                        spec,
                    );
                    *ip += 1;
                } else {
                    let val = spec.error.clone();
                    self.resume_ip = Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                    let mut err = self.runtime_error_from_exception_value(val, false);
                    self.attach_backtrace_to_error(&mut err);
                    return Err(err);
                }
            }
            // Cost: O(1) — a tag probe of the top of the stack; a Failure is
            // thrown as its own exception.
            OpCode::FatalizeCallResult => {
                if let Some(top) = self.stack.last()
                    && crate::value::failure_class::is_failure_value(&top.deref_container())
                    && let top = top.clone()
                    && let Some(thrown) = self.throw_failed_control(&top, true)
                {
                    self.sync_source_line(code, *ip);
                    thrown?;
                    *ip += 1;
                    return Ok(());
                }
                // A routine returning an outer variable hands back its
                // container; FATALIZE sees the value in it.
                let failure = self.stack.last().and_then(|top| {
                    if top.is_container_ref() {
                        self.failure_to_runtime_error(&top.deref_container(), true)
                    } else {
                        self.failure_to_runtime_error(top, true)
                    }
                });
                if let Some(mut err) = failure {
                    self.sync_source_line(code, *ip);
                    self.attach_backtrace_to_error(&mut err);
                    return Err(err);
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::NoteSliceIndex(slot) => {
                let selects_many = self
                    .stack
                    .last()
                    .is_some_and(super::vm_hyper_method_ops::hyper_subscript_index_is_slice);
                self.locals[*slot as usize] = Value::truth(selects_many);
                *ip += 1;
            }
            // Cost: O(k), k = the elements of the slice; O(1) for one element.
            OpCode::FatalizeSlice(slot) => {
                let selects_many = slot.is_none_or(|slot| self.locals[slot as usize].truthy());
                if selects_many && let Some(mut err) = self.slice_failure_error() {
                    self.sync_source_line(code, *ip);
                    self.attach_backtrace_to_error(&mut err);
                    return Err(err);
                }
                *ip += 1;
            }
            // Cost: O(1) amortized at the throw: the backtrace string and structured Backtrace
            // are captured as a shared stack snapshot and rendered only when read
            // (attach_lazy_backtrace_to_error).
            OpCode::Die {
                user_throw,
                list_arg,
            } => {
                let user_throw = *user_throw;
                let list_arg = *list_arg;
                self.sync_source_line(code, *ip);
                let val = self.stack.pop().unwrap_or(Value::NIL).into_deref();
                // Store the resume point (instruction after Die) for .resume support
                self.resume_ip = Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                // `die |@parts` with no parts is a bare `die`: `$!`, or `Died`
                // when there is no error. `die ()` has an argument, the empty
                // List.
                let val = if !list_arg
                    && matches!(val.view(), ValueView::Array(items, _) if items.is_empty())
                {
                    self.env()
                        .get("!")
                        .map(Value::deref_container)
                        .filter(|current| !current.is_nil())
                        .unwrap_or_else(|| Value::str_from("Died"))
                } else {
                    val
                };
                let val = if list_arg {
                    self.die_single_list_arg(val)
                } else {
                    val
                };
                if let Some(outcome) = self.die_with_built_control(&val) {
                    outcome?;
                    *ip += 1;
                    return Ok(());
                }
                self.types.forget_earlier_throw_site(&val);
                let mut err = self.runtime_error_from_exception_value(val, false);
                self.attach_lazy_backtrace_to_error(&mut err, &["throw", "die"]);
                // ADR-0072: a resume-capable CATCH several frames up handles this
                // INLINE, here, with every Rust frame between still live — so a
                // `.resume` continues with the next statement of THIS body. A
                // statement `die` is in sink position, so nothing is pushed.
                if !user_throw {
                    return Err(err);
                }
                match self.try_catch_inline(err) {
                    Ok(_) => {
                        let died_at = *ip;
                        *ip += 1;
                        return self.suspend_after_region(code, died_at, ip);
                    }
                    Err(e) => return Err(e),
                }
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_12(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(s), s = routine-stack depth (Failure origin capture).
            OpCode::Fail(lexically_in_routine) => {
                self.sync_source_line(code, *ip);
                let val = self.stack.pop().unwrap_or(Value::NIL).into_deref();
                // When fail() receives a Failure:D, extract the inner exception
                // and re-arm it (Raku behavior: fail(Failure:D) re-arms)
                let val = if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = val.view()
                    && crate::value::failure_class::is_failure_class(class_name)
                {
                    if let Some(exc) = attributes.as_map().get(crate::sym!("exception")) {
                        exc.clone()
                    } else {
                        val
                    }
                } else {
                    val
                };
                // With no routine to leave, the exception is thrown here.
                if !lexically_in_routine && self.throws_as_control(&val) {
                    self.exception_control(&val, "throw")?;
                    self.stack.push(Value::NIL);
                    *ip += 1;
                    return Ok(());
                }
                let mut err = self.runtime_error_from_exception_value(val, true);
                if !lexically_in_routine {
                    err.control = None;
                } else if err.is_fail() {
                    err.set_fail_in_routine_body();
                }
                self.stamp_fail_site(&mut err);
                return Err(err);
            }
            // Cost: O(1).
            OpCode::Return => {
                self.exec_return_site(code)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ReturnFromNonRoutine(lexically_in_routine, out_of_dynamic_scope) => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                if *lexically_in_routine {
                    // Closure/block lexically inside a routine: propagate a
                    // CX::Return signal up to the enclosing routine boundary.
                    // If the signal escapes all frames up to the Interpreter top-level,
                    // the lexical target routine is no longer on the dynamic
                    // call stack, so it will surface as
                    // `X::ControlFlow::Return` with `out-of-dynamic-scope`.
                    // A nested `return` hands back its own value, `Nil`
                    // included, even under a definite return value (#20539).
                    let mut err = RuntimeError::return_signal(val);
                    err.set_return_origin(crate::value::ReturnOrigin::Nested);
                    return Err(err);
                }
                // No lexical routine at all (e.g. top-level `return`), or
                // (ADR-0037 §2.3) an `EVAL ..., context => $ctx` whose `$ctx`
                // named a routine that had already exited when the EVAL ran:
                // throw X::ControlFlow::Return directly, right here.
                let _ = val;
                return Err(RuntimeError::controlflow_return(*out_of_dynamic_scope));
            }

            // -- Environment variable access --
            // Cost: O(1) avg (hash probe of %*ENV, falling back to the process env).
            OpCode::GetEnvIndex(key_idx) => {
                self.exec_get_env_index_op(code, *key_idx)?;
                *ip += 1;
            }
            // Cost: O(1) avg.
            OpCode::ExistsEnvIndex(key_idx) => {
                self.exec_exists_env_index_op(code, *key_idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ExistsExpr => {
                self.exec_exists_expr_op();
                *ip += 1;
            }
            // Cost: O(1) for a single key; O(k) for a slice, k = indices;
            // O(j) for a Junction key, j = eigenstates.
            OpCode::ExistsIndexAdv(flags) => {
                self.with_key_site(code, *ip, 0, |vm| vm.exec_exists_index_adv_op(*flags, None))?;
                *ip += 1;
            }
            // Cost: O(1) for a single index/key; O(k) for a slice (name copy O(m)).
            OpCode::ExistsIndexNamedAdv { name_idx, flags } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                self.exec_exists_index_adv_op(*flags, Some(name))?;
                *ip += 1;
            }

            // -- Reduction --
            // Cost: O(e) operator applications, e = elements; `[~]` is O(t) amortized,
            // t = result chars (see exec_reduction_op).
            OpCode::Reduction(spec_idx) => {
                self.sync_source_line(code, *ip);
                let spec = code.reduction_spec(*spec_idx);
                self.exec_reduction_op(Some(code), spec, None)?;
                *ip += 1;
            }

            // -- Magic variables --
            // Cost: O(p), p = pointy-block frames on top of the routine stack (usually O(1)).
            OpCode::RoutineMagic => {
                self.exec_routine_magic_op()?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::BlockMagic => {
                self.exec_block_magic_op()?;
                *ip += 1;
            }

            // -- Substitution --
            // Cost: O(n + r + t) plus engine work and the thunks' runs, n = chars of the
            // topic, r = matches, t = the pattern's `"..."` qq thunks (see run_subst).
            OpCode::Subst {
                pattern_idx,
                replacement_idx,
                samecase,
                sigspace,
                samemark,
                samespace,
                global,
                nth,
                x,
                start,
                replacement_thunk,
                qq_thunks,
            } => {
                self.sync_source_line(code, *ip);
                self.at_operand_site(code, *ip, |vm| {
                    vm.in_method_call(|vm| {
                        vm.exec_subst_op(
                            code,
                            *pattern_idx,
                            *replacement_idx,
                            *samecase,
                            *sigspace,
                            *samemark,
                            *samespace,
                            *global,
                            *nth,
                            *x,
                            *start,
                            *replacement_thunk,
                            qq_thunks.as_deref().map(Vec::as_slice),
                        )
                    })
                })?;
                *ip += 1;
            }
            // Cost: as Subst, O(n + r + t) plus engine work and the thunks' runs.
            OpCode::NonDestructiveSubst {
                pattern_idx,
                replacement_idx,
                samecase,
                sigspace,
                samemark,
                samespace,
                global,
                nth,
                x,
                start,
                replacement_thunk,
                qq_thunks,
            } => {
                self.sync_source_line(code, *ip);
                self.at_operand_site(code, *ip, |vm| {
                    vm.in_method_call(|vm| {
                        vm.exec_non_destructive_subst_op(
                            code,
                            *pattern_idx,
                            *replacement_idx,
                            *samecase,
                            *sigspace,
                            *samemark,
                            *samespace,
                            *global,
                            *nth,
                            *x,
                            *start,
                            *replacement_thunk,
                            qq_thunks.as_deref().map(Vec::as_slice),
                        )
                    })
                })?;
                *ip += 1;
            }
            // Cost: O(n * k), n = chars of the topic, k = expanded from-chars (linear scan per
            // char, see transliterate). Rakudo: O(n + k) -- see #9142.
            OpCode::Transliterate {
                from_idx,
                to_idx,
                delete,
                complement,
                squash,
                non_destructive,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_transliterate_op(
                    code,
                    *from_idx,
                    *to_idx,
                    *delete,
                    *complement,
                    *squash,
                    *non_destructive,
                )?;
                *ip += 1;
            }

            // -- Take --
            // Cost: O(1) amortized (see exec_take_op).
            OpCode::Take | OpCode::TakeLoopValue => {
                self.sync_source_line(code, *ip);
                let taken = if matches!(code.ops[*ip], OpCode::Take) {
                    self.exec_take_op()
                } else {
                    self.exec_take_loop_value_op()
                };
                if let Err(mut e) = taken {
                    // Stamp the take-limit suspension with this op's exact
                    // location so the innermost enclosing for-loop can resume
                    // the SAME iteration right after this take (statements
                    // after it must not be lost). Keyed by code identity so a
                    // loop in a different code object never claims it.
                    if e.message == crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL {
                        e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, *ip)));
                    }
                    // A `CX::Take` a CONTROL block may `.resume`: record where
                    // execution continues (the statement after this take), the
                    // same way every resumable call site does. Without it a
                    // `CONTROL { when CX::Take { .resume } }` silently
                    // abandoned the rest of the block.
                    if e.is_take() && self.resume_ip.is_none() {
                        self.resume_ip =
                            Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                    }
                    return Err(e);
                }
                *ip += 1;
            }

            // -- Package scope --
            // Cost: O(t + w * m + k) plus the body, all bounded by the body's own size:
            // t = local slots the body can touch (saved, restored and re-synced at exit;
            // `EnvConsumerSlots::package_scope_lists`, every local only for a chunk never
            // finalized), w = names the body wrote by name (its block tier's overlay; the
            // whole env only when no tier could be opened), m = names the body declares
            // (`decls_idx`, matched per written name), k = body lexicals re-bound for a
            // split-off run-time body (`lexicals_idx`). One-shot per `package` block.
            OpCode::PackageScope {
                name_idx,
                body_end,
                lexicals_idx,
                decls_idx,
                slots_idx,
                ..
            } => {
                self.sync_source_line(code, *ip);
                self.exec_package_scope_op(
                    code,
                    *name_idx,
                    *body_end,
                    (*lexicals_idx, *decls_idx, *slots_idx),
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(s), s = slots listed.
            OpCode::ShadowedBodySlots { slots_idx, publish } => {
                self.exec_shadowed_body_slots_op(code, *slots_idx, *publish);
                *ip += 1;
            }
            // Cost: O(c), c = names in `needs_cell_named_sub`.
            OpCode::BoxCopiedParam(slot) => {
                let idx = *slot as usize;
                if code
                    .locals_sym
                    .get(idx)
                    .is_some_and(|sym| code.needs_cell_named_sub.contains(sym))
                {
                    self.box_decl_local_cell(code, idx);
                    self.decide_declared_binding_writable(code, idx);
                }
                *ip += 1;
            }
            // Cost: O(s), s = slots listed.
            OpCode::SeedPackageBodySlots { slots_idx } => {
                for slot in code.const_int_list(*slots_idx) {
                    if let Some(value) = self.env().get(&code.locals[slot]).cloned() {
                        self.locals[slot] = value;
                    }
                }
                *ip += 1;
            }
            // Cost: O(m), m = package name bytes.
            OpCode::RegisterPackage { name_idx } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                self.types.note_declaring_package(
                    &name,
                    Symbol::intern(&name),
                    self.current_package_sym(),
                );
                self.types.shadow_suppressed_type_with_package(&name);
                let pkg_val = Value::package(Symbol::intern(&name));
                if !self.qualified_identity_binding_is_redundant(&name, &name) {
                    self.env_mut().insert(name.clone(), pkg_val.clone());
                }
                crate::runtime::cow_table_mut(&mut self.module.chain_declared_packages)
                    .insert(name.clone());
                self.update_local_if_exists(code, &name, &pkg_val);
                *ip += 1;
            }
            // Cost: O(m), m = bytes of the package name (copied and interned).
            OpCode::SetCurrentPackage { name_idx } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                self.set_current_package(name);
                *ip += 1;
            }
            // Cost: O(m + d + n) avg, m = name bytes, d = ancestor packages,
            // n = their total name bytes
            // (O(R) copy-on-write when the registry Arc is shared, R = registry
            // size; O(P) copy-on-write of the provenance table, P = attributed names, when a
            // module-attributed name is redeclared).
            OpCode::SetPackageKind {
                name_idx,
                kind,
                declare_ancestors,
            } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                if *declare_ancestors {
                    self.declare_package_ancestors(code.const_sym(*name_idx));
                }
                self.module.release_foreign_provenance(&name);
                // A child module's `unit package Parent;` runs after `Parent`
                // declared itself a class (`unit class Parent; use Parent::Child;`):
                // the package statement re-opens the namespace, it does not
                // demote the class to a bare package.
                if !(*kind == crate::ast::PackageKind::Package
                    && self.types.registry().classes.contains_key(&name))
                {
                    // A same-named earlier declaration (a `my enum Foo` in a
                    // sibling block) left its metaobject cached under the name.
                    if self.types.registry().class_how_values.contains_key(&name) {
                        self.types.registry_mut().class_how_values.remove(&name);
                    }
                    self.types.registry_mut().package_kinds.insert(name, *kind);
                }
                *ip += 1;
            }
            // Cost: O(a + c), a = trait name bytes, c = trait_mod:<is> candidates; excludes the callback body.
            OpCode::ApplyPackageTrait {
                package_idx,
                trait_idx,
                explicit_argument,
            } => {
                self.exec_apply_package_trait_op(
                    code,
                    *package_idx,
                    *trait_idx,
                    *explicit_argument,
                )?;
                *ip += 1;
            }
            // Cost: O(n + c), n = trait name bytes, c = candidates, plus the handler.
            OpCode::ApplyConstantTrait {
                symbol_idx,
                trait_idx,
            } => {
                self.exec_apply_constant_trait_op(code, *symbol_idx, *trait_idx)?;
                *ip += 1;
            }
            // Cost: O(1), plus one name lookup of the handler in a shell.
            OpCode::ClaimTypeTraits { site_idx, shell } => {
                self.exec_claim_type_traits_op(code, *site_idx, *shell);
                *ip += 1;
            }
            // Cost: O(m), m = bytes of the name (copied and interned), plus O(1) avg table inserts
            // and one probe of the chunk's name index. One-shot per declaration.
            OpCode::RegisterPackageMy { name_idx } => {
                // The declaration's storage name (`Name\0<decl_id>`, #17477) and
                // the name the program spells.
                let storage = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                let name = crate::value::user_facing_type_name(&storage).into_owned();
                // Before the binding below overwrites an enclosing same-named one:
                // a branch/loop body gives it back on exit (#10594).
                self.save_lexical_type_binding_for_scope_exit(&name);
                self.types.shadow_suppressed_type_with_package(&name);
                let pkg_val = Value::package(Symbol::intern(&storage));
                if !self.qualified_identity_binding_is_redundant(&name, &storage) {
                    self.env_mut().insert(name.clone(), pkg_val.clone());
                }
                self.bind_nested_package_short_name(&name, &pkg_val, storage != name);
                {
                    let declared =
                        crate::runtime::cow_table_mut(&mut self.module.chain_declared_packages);
                    declared.insert(name.clone());
                    if storage != name {
                        declared.insert(storage.clone());
                    }
                }
                self.update_local_if_exists(code, &name, &pkg_val);
                if storage != name {
                    self.bind_lexical_type_keys(&storage, &[name.as_str()]);
                    self.types.adopt_lexical_type_metadata(&storage);
                }
                // Mark as my-scoped so the package is hidden from global
                // lookups and package stash resolution outside its scope.
                self.types.mark_my_scoped_package_item(storage.clone());
                let name_sym = Symbol::intern(&name);
                self.record_lexical_package_unit(name_sym);
                // A module's routine names `Name::member` from wherever it is
                // called, through its unit's record of the lexical heads; a
                // package holding no type records no type key (#17720).
                if storage != name && self.module.module_load_active() {
                    let unit = self.executing_unit_sym_for_module_load();
                    self.module
                        .record_unit_lexical_types(unit, std::iter::once(&storage));
                }
                // Mark as block-declared so the name is cleaned up
                // when the enclosing block scope exits.
                if let Some(set) = self.lexicals.block_declared_vars.last_mut() {
                    set.insert(name_sym);
                }
                // A `my package`/`my module` is lexical exactly like `my class` —
                // its bare binding must die with the enclosing block/EVAL, not
                // stay visible the way a plain (non-`my`) `package Foo {}` does.
                // Reuse the same lexical-class-scope bookkeeping `my class`
                // already relies on (`register_lexical_class` /
                // `pop_lexical_class_scope`, consulted by both the bare-block
                // exit restore in `vm_misc_scope.rs` and by `EVAL`'s own
                // push/pop in `system.rs`) instead of inventing a second
                // mechanism — without this, `{ my package A { } }; A` and
                // `EVAL 'my package A { }'; A` both stayed resolvable outside
                // their scope, and a *stale* out-of-scope `my class`/`my
                // package A` un-suppressed by `shadow_suppressed_type_with_package`
                // above never got re-suppressed either.
                self.register_lexical_class(name);
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_13(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(m) plus hashed lookups, m = bytes of the name (probed, then copied and
            // interned once). A qualified name is resolved through its parent package's stash, so
            // it also pays O(s), s = members of that package. One-shot per scope entry.
            OpCode::DeclareRequireStub { name_idx } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                self.declare_require_stub(&name);
                *ip += 1;
            }
            // Cost: O(1) (one registry set insert of the name).
            OpCode::RegisterPackageStub { name_idx } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                self.types.registry_mut().package_stubs.insert(name);
                *ip += 1;
            }
            // Cost: O(1) (two registry set removals).
            OpCode::ClearPackageStub { name_idx } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                let my_stub = crate::value::my_package_stub_name(&name);
                let mut registry = self.types.registry_mut();
                for name in [&name, &my_stub] {
                    registry.package_stubs.remove(name);
                    registry.reported_stub_errors.remove(name);
                }
                drop(registry);
                *ip += 1;
            }

            // -- Phaser END --
            // Cost: O(1) (an `Arc` env snapshot into the END slot, or a once-per-site registration).
            OpCode::PhaserEnd { idx, site_id } => {
                self.sync_source_line(code, *ip);
                self.exec_phaser_end_op(code, *idx, *site_id);
                *ip += 1;
            }

            // -- CHECK Phaser scope --
            // Cost: O(1) expected.
            OpCode::CheckPhaserStart {
                is_begin,
                scope,
                end_ip,
                skip_on_restart,
            } => {
                // A unit restarted from the tree its CHECK phase rewrote has
                // already run its BEGIN and CHECK phasers in the first compile
                // (#17676/#17681): a statement-form phaser body does not run a
                // second time over the tree it rewrote. The phaser's lexical
                // effects survive through the first compile's bindings, which
                // the restart's top-level declarations adopt.
                if *skip_on_restart && crate::unit_source_text::active_unit_is_rewritten() {
                    *ip = *end_ip as usize;
                    return Ok(());
                }
                self.sync_source_line(code, *ip);
                if *is_begin && let Some(error) = self.early_value_error(code, *ip) {
                    return Err(error);
                }
                let saved_error = self.env_mut().begin_phaser_error_var();
                self.control.check_phaser_error_values.push(saved_error);
                let saved_program = self.enter_compile_time_program();
                self.control.check_phaser_program_values.push(saved_program);
                self.control.check_phaser_depth += 1;
                self.control
                    .check_phaser_kinds
                    .push(if *is_begin { "BEGIN" } else { "CHECK" });
                self.control.check_phaser_scopes.push(*scope);
                self.control
                    .check_phaser_catch_marks
                    .push(self.control.catch_handlers.len());
                self.push_catch_marker();
                // ADR-0041 §9: a name reference evaluated at BEGIN time sees
                // only declarations the program has textually reached.
                self.begin_time_enter();
                *ip += 1;
            }
            // Cost: O(1) expected.
            OpCode::CheckPhaserEnd => {
                if let Some(saved) = self.control.check_phaser_error_values.pop() {
                    self.env_mut().end_phaser_error_var(saved);
                }
                if let Some(saved) = self.control.check_phaser_program_values.pop() {
                    self.leave_compile_time_program(saved);
                }
                self.control.check_phaser_depth = self.control.check_phaser_depth.saturating_sub(1);
                self.control.check_phaser_kinds.pop();
                self.control.check_phaser_scopes.pop();
                if let Some(mark) = self.control.check_phaser_catch_marks.pop() {
                    self.control.catch_handlers.truncate(mark);
                }
                self.begin_time_leave();
                *ip += 1;
            }

            // -- HyperMethodCall --
            // Cost: O(e) method calls, e = elements (leaves) of the invocant (see exec_hyper_method_call_op).
            OpCode::HyperMethodCall {
                name_idx,
                arity,
                modifier_idx,
                quoted,
                target_var,
                arg_sources_idx,
            } => {
                self.sync_source_line(code, *ip);
                if crate::value::readonly_cells_possible() {
                    self.refuse_bare_hyper_target(code, *ip, *name_idx, *arity)?;
                }
                // A method call, for `resolve_onlystar` (#10746).
                let site = *ip;
                let result = self.run_take_deferring_op(|vm| {
                    vm.in_method_call(|vm| {
                        vm.at_operand_site(code, site, |vm| {
                            vm.exec_hyper_method_call_op(
                                code,
                                *name_idx,
                                *arity,
                                *modifier_idx,
                                *quoted,
                                *target_var,
                                *arg_sources_idx,
                            )
                        })
                    })
                });
                match result {
                    Ok(()) => self.suspend_after_take_deferring_op(code, *ip)?,
                    Err(e) => {
                        // A per-element method may raise a resumable warn (the
                        // hyper op re-raises it carrying the full result); record
                        // the resume point so `.resume` continues after the call.
                        if !e.is_resume() && self.resume_ip.is_none() {
                            self.resume_ip =
                                Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                        }
                        return Err(e);
                    }
                }
                *ip += 1;
            }
            // Cost: O(e) method calls, e = elements (leaves) of the invocant, as `HyperMethodCall`.
            OpCode::HyperMethodCallDynamic {
                arity,
                modifier_idx,
                arg_sources_idx,
            } => {
                self.sync_source_line(code, *ip);
                // A method call, for `resolve_onlystar` (#10746).
                let result = self.run_take_deferring_op(|vm| {
                    vm.in_method_call(|vm| {
                        vm.exec_hyper_method_call_dynamic_op(
                            code,
                            *arity,
                            *modifier_idx,
                            *arg_sources_idx,
                        )
                    })
                });
                match result {
                    Ok(()) => self.suspend_after_take_deferring_op(code, *ip)?,
                    Err(e) => {
                        if !e.is_resume() && self.resume_ip.is_none() {
                            self.resume_ip =
                                Some((crate::vm::vm_run_loop::resume_code_fp(code), *ip + 1));
                        }
                        return Err(e);
                    }
                }
                *ip += 1;
            }

            // -- HyperOp --
            // Cost: O(max(e_l, e_r)) operator applications, e = elements of each operand (see exec_hyper_op).
            OpCode::HyperOp {
                op,
                dwim_left,
                dwim_right,
            } => {
                self.sync_source_line(code, *ip);
                // A hyper assignment modifies its left operand's elements.
                if crate::value::readonly_cells_possible()
                    && code.compound_store_at(*ip).is_some()
                    && let Some(left) = self.stack.len().checked_sub(2).map(|at| &self.stack[at])
                    && let Some(held) = Self::first_bare_element(left)
                {
                    return Err(self.assignment_ro_error_for(held));
                }
                *ip += self.run_hyper_instruction(code, *ip, *op, *dwim_left, *dwim_right)?;
            }

            // -- HyperFuncOp --
            // Cost: O(max(e_l, e_r)) calls, e = elements of each operand (a QuantHash operand is projected to a Hash first, O(e)).
            OpCode::HyperFuncOp {
                name_idx,
                dwim_left,
                dwim_right,
                writeback,
            } => {
                self.sync_source_line(code, *ip);
                if !*writeback
                    && let Some(OpCode::AssignThroughTargets(crate::opcode::ThroughSource::Hyper)) =
                        code.ops.get(*ip + 1)
                    && self.store_each_hyper_func_pair(
                        code,
                        *name_idx,
                        (*dwim_left, *dwim_right),
                        compiled_fns,
                    )?
                {
                    *ip += 2;
                    return Ok(());
                }
                let right = match code.ops.get(*ip + 1) {
                    Some(OpCode::AssignThroughTargets(crate::opcode::ThroughSource::Hyper)) => {
                        self.stack.last().cloned()
                    }
                    _ => None,
                };
                self.run_take_deferring_op(|vm| {
                    let mutated = vm.exec_hyper_func_op(
                        code,
                        *name_idx,
                        *dwim_left,
                        *dwim_right,
                        *writeback,
                        None,
                        compiled_fns,
                    )?;
                    if *writeback {
                        vm.stack.push(Value::truth(mutated));
                    }
                    vm.topic_state.hyper_assigned = right.map(|right| (right, false));
                    Ok(())
                })?;
                self.suspend_after_take_deferring_op(code, *ip)?;
                *ip += 1;
            }

            // -- MetaOp --
            // Cost: `X` O(e_l * e_r), `Z` O(e_l + e_r) inner-op applications, e = elements of each operand (see exec_meta_op); a bare `X`/`Z` first probes the registry for a user `infix:<X>` once (O(1) when none is declared).
            OpCode::MetaOp { meta, op } => {
                self.sync_source_line(code, *ip);
                self.with_named_operands_site(code, *ip, |vm| vm.exec_meta_op(*meta, *op))?;
                *ip += 1;
            }

            // Cost: `X` O(e_l * e_r), `Z` O(e_l + e_r) inner-op applications, e = elements of each operand (both copied).
            OpCode::MetaOpAssign {
                meta,
                op,
                right_outer,
                through,
            } => {
                self.sync_source_line(code, *ip);
                if *through {
                    self.exec_meta_assign_through(*meta, *op, *right_outer)?;
                } else {
                    self.exec_meta_op_assign(*meta, *op, *right_outer)?;
                }
                *ip += 1;
            }

            // Cost: O(e), e = elements of the left side.
            OpCode::AssignTargets { hyper } => {
                self.sync_source_line(code, *ip);
                self.exec_assign_targets(*hyper)?;
                *ip += 1;
            }

            // Cost: O(r), r = leaves of the result.
            OpCode::AssignThroughTargets(source) => {
                self.sync_source_line(code, *ip);
                let sunk = matches!(
                    code.ops.get(*ip + 1),
                    Some(OpCode::Pop | OpCode::SinkPop(..) | OpCode::SinkPopAssign)
                );
                self.exec_assign_through_targets(*source, sunk)?;
                *ip += 1;
            }

            // Cost: `X` O(sum e_i + prod e_i), `Z` O(sum e_i + n * min e_i), n operands (see exec_meta_op_nary); a bare `X`/`Z` first probes the registry for a user `infix:<X>` once (O(1) when none is declared).
            OpCode::MetaOpNary { meta, op, count } => {
                self.sync_source_line(code, *ip);
                self.exec_meta_op_nary(*meta, *op, *count)?;
                *ip += 1;
            }

            // -- InfixFunc --
            // Cost: O(1) plus the called routine (a few hashed registry probes keyed by a formatted `infix:<op>`).
            OpCode::InfixFunc {
                name_idx,
                right_arity,
                modifier_idx,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_infix_func_op(code, *name_idx, *right_arity, modifier_idx, compiled_fns)?;
                *ip += 1;
            }
            // Cost: O(1) plus the operands.
            OpCode::FlipFlopExpr {
                lhs_end,
                rhs_end,
                state_slot,
                exclude_start,
                exclude_end,
                is_fff,
            } => {
                self.exec_flip_flop_expr_op(
                    code,
                    ip,
                    *lhs_end,
                    *rhs_end,
                    *state_slot,
                    *exclude_start,
                    *exclude_end,
                    *is_fff,
                    compiled_fns,
                )?;
            }

            // -- Type checking --
            // Cost: O(1) for a scalar; O(e) for a typed `@` assignment, e = elements checked (as in Rakudo).
            OpCode::TypeCheck(
                tc_idx,
                var_name_idx,
                has_explicit_initializer,
                nil_takes_default,
            ) => {
                if *nil_takes_default && self.stack.last().is_some_and(Value::is_nil) {
                    *ip += 1;
                    return Ok(());
                }
                self.sync_source_line(code, *ip);
                // The statement-form declaration store follows its check
                // directly; an expression-form one has a `Dup` in between.
                let feeds_decl_store = matches!(
                    code.ops.get(*ip + 1),
                    Some(OpCode::SetLocalDecl {
                        typechecked: true,
                        ..
                    })
                );
                self.exec_type_check_op(
                    code,
                    *tc_idx,
                    *var_name_idx,
                    *has_explicit_initializer,
                    feeds_decl_store,
                )?;
                *ip += 1;
            }
            // Cost: O(1) for a scalar; O(e) for a typed `@` bind, e = elements checked (as in Rakudo).
            OpCode::TypeCheckBind(tc_idx, var_name_idx) => {
                self.sync_source_line(code, *ip);
                self.exec_type_check_bind_op(code, *tc_idx, *var_name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) for a scalar; O(e) for a typed aggregate, e = elements checked.
            OpCode::TypeCheckParam(tc_idx, var_name_idx) => {
                self.sync_source_line(code, *ip);
                self.exec_type_check_param_op(code, *tc_idx, *var_name_idx)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::CheckCodeVarValue { name_idx, store } => {
                self.sync_source_line(code, *ip);
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                self.check_code_var_value(name, *store)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::SetPragma(name_idx) => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                if name == "attributes"
                    && let ValueView::Str(s) = value.view()
                {
                    loan_env!(self, module.set_attributes_pragma(&s));
                }
                *ip += 1;
            }
            // Cost: O(t), t = length of the message (one write to the stderr sink).
            OpCode::Trace(text_idx) => {
                let text = crate::vm::vm_value_helpers::const_str(code, *text_idx);
                self.io.output_sink_mut().emit_stderr(text);
                *ip += 1;
            }
            // Cost: O(r), r = length of the record (a hash lookup; one write the first time).
            OpCode::CoverageHit(record_idx) => {
                crate::coverage_log::hit(crate::vm::vm_value_helpers::const_str(code, *record_idx));
                *ip += 1;
            }
            // Cost: O(1) expected (a slot promotion and one hash insert).
            OpCode::PublishOuterVar {
                slot,
                file_idx,
                from,
            } => {
                self.exec_publish_outer_var(code, *slot as usize, *file_idx, *from);
                *ip += 1;
            }
            // Cost: O(n) plus hashed lookups, n = chars of the looked-up name (stringified and parsed per execution).
            OpCode::IndirectTypeLookup { types_idx } => {
                self.exec_indirect_type_lookup_op(code, *types_idx);
                *ip += 1;
            }
            // Cost: O(n) plus hashed lookups, n = chars of the qualified name (built per execution).
            OpCode::IndirectCodeLookup(name_idx) => {
                self.exec_indirect_code_lookup_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(n) plus a hashed lookup, n = chars of the name; a pseudo-package root (`::('MY::x')`) builds that stash first.
            OpCode::SymbolicDeref {
                sigil_idx,
                scopes_idx,
            } => {
                self.exec_symbolic_deref_op(code, *sigil_idx, *scopes_idx)?;
                *ip += 1;
            }
            // Cost: O(n), n = chars of the name (built and hashed); the slot/`our` syncs are
            // probes of the chunk's name index (plus O(p), p = names already pending a by-name
            // caller writeback, usually 0 or 1).
            OpCode::SymbolicDerefStore(sigil_idx) => {
                self.exec_symbolic_deref_store_op(code, *sigil_idx)?;
                *ip += 1;
            }
            // Cost: O(n), n = chars of the name (built and hashed); the slot syncs are probes of
            // the chunk's name index (plus O(p), p = names already pending a by-name caller
            // writeback, usually 0 or 1).
            OpCode::IndirectTypeLookupStore => {
                self.exec_indirect_type_lookup_store_op(code)?;
                *ip += 1;
            }
            // Cost: O(n + s), n = chars of the name (split and interned), s = the
            // package-stash publish (hashed `our`/env stores).
            OpCode::IndirectSymbolBind(sigil_idx) => {
                self.exec_indirect_symbol_bind_op(code, *sigil_idx)?;
                *ip += 1;
            }
            // Cost: O(1) (hashed state-store probe); an `@`/`%` initializer is copied, O(e), as in Rakudo.
            OpCode::StateVarInit(slot, key_idx) => {
                // ADR-0040's store boundary, Proxy half: a `state $s = $p`
                // initializer is an ordinary assignment, so it stores what the
                // Proxy FETCHes. Done here because the handler itself is
                // infallible.
                if self.stack.last().is_some_and(Value::is_proxy_value) {
                    let val = self.stack.pop().unwrap_or(Value::NIL);
                    let val = self.fetch_proxy_for_store(val)?;
                    self.stack.push(val);
                }
                self.exec_state_var_init_op(code, *slot, *key_idx)?;
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    // Large and cold next to the call/jump/local groups: kept out of the dispatcher's
    // frame, which every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    pub(super) fn exec_ops_group_14(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(1).
            OpCode::StateVarInitGuard(key_idx, jump_to) => {
                let jump_to = *jump_to as usize;
                *ip = match self.state_var_init_guard_step(code, *key_idx, jump_to, true) {
                    super::vm_call_site_ops::GUARD_TO_INIT => jump_to,
                    super::vm_call_site_ops::GUARD_PAST_INIT => jump_to + 1,
                    _ => *ip + 1,
                };
            }

            // -- Block scope --
            // Cost: amortized O(1) plus the body: a repeated call restores through the registry transition memo; a first run or a memo miss is O(R), R = routine-registry entries (see restore_routine_registry_impl).
            OpCode::RoutineScope { body_end } => {
                self.exec_routine_scope_op(code, *body_end, ip, compiled_fns)?;
            }
            // Cost: O(1) plus the body and, on an early exit, the loop's NEXT/UNDO/LEAVE queues.
            OpCode::LoopExitGuard {
                body_end,
                exit_start,
                end,
                label,
                body_handles,
                leave_first,
            } => {
                self.exec_loop_exit_guard_op(
                    code,
                    (*body_end, *exit_start, *end),
                    (label, *body_handles, *leave_first),
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(1) to open (the scope holds the copy-on-write registry tables) plus the
            // body; the close is O(1) for a table the body did not write. For the routine table
            // it did, the close is O(x), x = keys its imports installed, when only those imports
            // wrote it, else O(F), F = registered routines (the rollback filter); either way the
            // first write in the body copies the shared table, O(F). Rakudo: O(1) -- see #22227.
            OpCode::ImportScope { body_end, region } => {
                self.exec_import_scope_op(code, *body_end, *region, ip, compiled_fns)?;
            }

            // Cost: O(w + d) plus the body, w = names it wrote by name, d = names it declared; a block that declared a routine restores in amortized O(1) (the registry transition memo; O(R) on a first run or a memo miss, R = registry), and the alias sync is O(min(a, A)), a = `:=` alias keys ever bound, A = alias keys of this chunk's slots (see exec_block_scope_op).
            OpCode::BlockScope {
                pre_end,
                enter_end,
                body_end,
                keep_start,
                undo_start,
                post_start,
                end,
                is_bare_block,
                decont_result,
                routine_body,
                asks_result,
            } => {
                self.sync_source_line(code, *ip);
                let region = *ip;
                self.exec_block_scope_op(
                    code,
                    [
                        *pre_end,
                        *enter_end,
                        *body_end,
                        *keep_start,
                        *undo_start,
                        *post_start,
                        *end,
                    ],
                    crate::vm::vm_misc_scope::BlockScopeKind {
                        is_bare_block: *is_bare_block,
                        decont_result: *decont_result,
                        routine_body: *routine_body,
                        asks_result: *asks_result,
                    },
                    ip,
                    compiled_fns,
                )?;
                self.suspend_after_region(code, region, ip)?;
            }
            // Cost: O(w + d) plus the body, w = names it wrote by name, d = names it declared (see exec_block_local_scope_op).
            OpCode::BlockLocalScope {
                body_end,
                succeed_boundary,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_block_local_scope_op(
                    code,
                    *body_end,
                    *succeed_boundary,
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(c) plus the body, c = capture-shaped symbols interned so far.
            OpCode::OwnMatchVar { body_end, topic } => {
                self.sync_source_line(code, *ip);
                self.exec_own_match_var_op(code, (*body_end, *topic), ip, compiled_fns)?;
            }
            // Cost: O(1) plus the wait for the lock and the body.
            OpCode::ProtectRegion {
                body_end,
                end,
                keep_receiver,
            } => {
                self.sync_source_line(code, *ip);
                let region = (*body_end, *end, *keep_receiver);
                self.exec_protect_region_op(code, region, ip, compiled_fns)?;
            }
            // Cost: O(1) plus the body.
            OpCode::SucceedBarrier {
                body_end,
                has_value,
                reach,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_succeed_barrier_op(
                    code,
                    *body_end,
                    *has_value,
                    *reach,
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(t), t = state locals of the chunk (indexed StateVarInit lookup per state).
            OpCode::ResetStateLocals { body_end } => {
                self.reset_state_locals_in_range(code, *ip + 1, *body_end as usize);
                *ip += 1;
            }
            // Cost: O(c), c = chars of the PRE/POST condition text (copied on every execution, not only on failure).
            OpCode::CheckPhaser {
                is_pre,
                condition_idx,
            } => {
                self.sync_source_line(code, *ip);
                let condition = condition_idx
                    .map(|idx| crate::vm::vm_value_helpers::const_str(code, idx).to_string());
                self.exec_check_phaser_op(*is_pre, condition)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LeaveGuard { .. } => {
                // No-op marker; the guarded queue runner uses the `next` field
                // to find the next LEAVE phaser boundary on error.
                *ip += 1;
            }
            // Cost: O(1) plus the body; scope-isolating (`"{...}"`) adds O(w + k + s), w = names written, k = names declared, s = special local slots, and a source block (`DoBlockIsolation::Lexical`) O(w + k); `scope_routines` amortized O(1), O(R) on a first run or a memo miss (see exec_do_block_expr_op).
            OpCode::DoBlockExpr {
                body_end,
                label,
                isolation,
                isolate_decls_idx,
                scope_routines,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_do_block_expr_op(
                    code,
                    *body_end,
                    label,
                    *isolation,
                    *isolate_decls_idx,
                    *scope_routines,
                    ip,
                    compiled_fns,
                )?;
            }
            // Cost: O(1) (a hashed once-store claim keyed by a formatted scope key) plus the body on first run.
            OpCode::OnceExpr {
                body_end,
                candidate,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_once_expr_op(code, *body_end, *candidate, ip, compiled_fns)?;
            }
            // Cost: O(1) (a slot read) plus the body on the first run since the block was entered.
            OpCode::BlockOnceExpr { body_end, slot } => {
                self.sync_source_line(code, *ip);
                self.exec_block_once_expr_op(code, *body_end, *slot, ip, compiled_fns)?;
            }
            // Cost: O(1) (a hashed once-store claim keyed by the clone's state scope) plus the body on first run.
            OpCode::FirstPhaser { body_end } => {
                if !self.take_running_clone_first_flag() {
                    *ip = *body_end as usize;
                } else {
                    *ip += 1;
                }
            }
            // Cost: O(1) (a hashed once-store claim keyed by a formatted site key) plus the body on first run.
            OpCode::BeginOnceExpr { body_end, site_id } => {
                self.sync_source_line(code, *ip);
                self.exec_begin_once_expr_op(code, *body_end, *site_id, ip, compiled_fns)?;
            }
            // Cost: O(1) plus the body (the `$_` slot is one probe of the chunk's name index).
            OpCode::DoGivenExpr {
                body_end,
                restore_outer_topic,
                topic_slot,
                pointy_rw,
            } => {
                self.sync_source_line(code, *ip);
                if let Some(slot) = topic_slot {
                    // Read-only or not, the alias cell is only taken for a
                    // plain writable scalar source (`given_topic_alias_cell`).
                    self.exec_given_slot_op(code, *body_end, *slot, false, ip, compiled_fns)?;
                } else {
                    self.exec_do_given_expr_op(
                        code,
                        *body_end,
                        *restore_outer_topic,
                        *pointy_rw,
                        ip,
                        compiled_fns,
                    )?;
                }
            }

            // -- Closures and registration --
            // Cost: O(f * d + n + l), the closure-capture cost (see capture_closure_env), f = free vars, d = creating chain depth, n = entries of its narrow (< 32) top tiers, l = shared layers.
            OpCode::MakeGather(body, mode) => {
                self.sync_source_line(code, *ip);
                self.exec_make_gather_op(code, *body, *mode)?;
                *ip += 1;
            }
            // Cost: O(k + g) on a lazy list, k = elements produced, g = slots a `gather` body of this chunk names (reconciled after the force); O(k) otherwise.
            OpCode::Eager => {
                self.sync_source_line(code, *ip);
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let result = match val.view() {
                    ValueView::LazyList(ll) => {
                        // A gather body writes an outer lexical by name in env
                        // (`$was-lazy = 0`); carry THOSE writes back into this
                        // frame's slots. Only a name whose env value the force
                        // actually changed is copied: a slot-only local's env
                        // entry can be stale (the slot took writes the env never
                        // saw), and copying it unconditionally reset a loop
                        // counter every iteration (`for ^3 { eager gather {...};
                        // $t += 1 }` left `$t` at 1).
                        //
                        // A gather body can only name the slots the compiler
                        // recorded as its parent-slot dependencies
                        // (`env_consumer_slots.gather_list`, which are mirrored
                        // on every store); the frame's other locals are not
                        // visited (#9169).
                        let slots = &code.env_consumer_slots.gather_list;
                        let pre_env: Vec<Option<Value>> = slots
                            .iter()
                            .map(|&i| self.env().get(&code.locals[i as usize]).cloned())
                            .collect();
                        let items = self.force_lazy_list_vm(&ll)?;
                        for (k, &i) in slots.iter().enumerate() {
                            let i = i as usize;
                            if i >= self.locals.len() {
                                break;
                            }
                            if let Some(v) = self.env().get(&code.locals[i]) {
                                let unchanged = pre_env[k]
                                    .as_ref()
                                    .is_some_and(|pre| crate::runtime::values_identical(pre, v));
                                if !unchanged {
                                    self.locals[i] = v.clone();
                                }
                            }
                        }
                        Value::array(items)
                    }
                    ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                        // `.eager` consumes the source (ADR-0034; verified
                        // against raku), unless already reified/cache-requested.
                        let body = std::sync::Arc::clone(&body);
                        let (items, _) = self.take_seq_body(&body)?;
                        Value::array(items)
                    }
                    _ if val.is_range() => Value::array(crate::runtime::utils::value_to_list(&val)),
                    // `eager 1` is the one-element list `(1,)`: a single
                    // plain value is the list of itself (#22991).
                    ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::BigRat(..)
                    | ValueView::Complex(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
                    | ValueView::Enum { .. }
                    | ValueView::Nil => Value::array(vec![val]),
                    // `eager @lazy` is `@lazy.eager`.
                    ValueView::Array(_, crate::value::ArrayKind::Lazy) => {
                        self.lazy_tail_mut_receiver(val.clone(), "eager", &[])?
                    }
                    _ => self.eager_of_other(val)?,
                };
                self.stack.push(result);
                *ip += 1;
            }
            // Cost: O(f * d + n + l), f = free vars, d = creating chain depth, n = entries of its narrow (< 32) top tiers, l = shared system-name layers (see capture_closure_env).
            OpCode::MakeAnonSub(idx, cc_idx, is_block) => {
                self.sync_source_line(code, *ip);
                self.exec_make_anon_sub_op(code, *idx, *cc_idx, *is_block)?;
                *ip += 1;
            }
            // Cost: O(f * d + n + l + m + w), f = captures, d = env depth, n = narrow env entries, l = system layers, m = prototype metadata, w = declaration wrappers.
            OpCode::MakeAnonSubParams(idx, cc_idx, is_wc, prototype, declarator) => {
                self.sync_source_line(code, *ip);
                self.exec_make_anon_sub_params_op(
                    code,
                    *idx,
                    *cc_idx,
                    *is_wc,
                    *prototype,
                    *declarator,
                )?;
                *ip += 1;
            }
            // Cost: O(f * d + n + l), f = free vars, d = creating chain depth, n = entries of its narrow (< 32) top tiers, l = shared system-name layers (see capture_closure_env).
            // `@a[*-k]` on a plain array skips the closure (vm_index_from_end.rs).
            OpCode::MakeLambda(idx, cc_idx, is_wc) => {
                self.sync_source_line(code, *ip);
                if !(*is_wc
                    && (self.try_index_from_end(code, *ip, (*idx, *cc_idx))?
                        || self.try_reuse_site_whatever(code, *ip, *idx, *cc_idx)?))
                {
                    self.exec_make_lambda_op(code, *idx, *cc_idx, *is_wc)?;
                }
                *ip += 1;
            }
            // Cost: O(n + t), n = key/constraint text and grown array slots, t = validation/coercion cost.
            OpCode::IndexAssignGeneric { is_positional } => {
                if self.computed_store_by_assign_form(code, *ip, *is_positional)? {
                    *ip += 1;
                    return Ok(());
                }
                let stored = self
                    .computed_store_through_accessor(code, *ip, *is_positional)
                    .unwrap_or_else(|| self.exec_index_assign_generic_op(code, *is_positional));
                self.worded_store_result(code, *ip, stored)?;
                *ip += 1;
            }
            // Cost: O(f * d + n + l), f = free vars, d = creating chain depth, n = entries of its narrow (< 32) top tiers, l = shared system-name layers (see capture_closure_env).
            OpCode::MakeBlockClosure(idx, cc_idx) => {
                self.sync_source_line(code, *ip);
                self.exec_make_block_closure_op(code, *idx, *cc_idx)?;
                *ip += 1;
            }
            // Cost: O(e + f + n * r), e = the closure's env entries, f = the body's free variables, n = the enclosing blocks' routines, r = one `&name` resolution.
            OpCode::CaptureNestedMethodEnv(spec) => {
                self.exec_capture_nested_method_env_op(code, spec);
                *ip += 1;
            }
            // Cost: O(s), s = the number of suggestions copied into the error.
            OpCode::ThrowUndeclaredRoutine(call) => {
                return Err(
                    crate::runtime::undeclared_routines::undeclared_routine_error(
                        &call.name,
                        call.line,
                        call.suggestions.clone(),
                    ),
                );
            }
            // Cost: O(1).
            // When `$*CU` was read during the BEGIN prologue: O(n * d) to build it again with the prologue's imports, n = nodes of its tree, d = scope depth.
            OpCode::EndBeginPrologue => {
                self.control.begin_prologue_pending = false;
                // The tree `$*CU` handed out earlier (a `sub EXPORT` of a `-M`
                // module reads it before the unit's own `use` lines have run)
                // resolved no imported routine: build it again now that they
                // have, before the CHECK phase reads (and may rewrite) it.
                crate::unit_source_text::refresh_cu_resolution(
                    &|routine| self.unit_routine_imported(routine),
                    &|name| self.types.has_class(name) || self.slang_minted_type(name),
                );
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MainlineStart => {
                self.control.mainline_unstarted = false;
                *ip += 1;
            }
            // Cost: O(c) calls plus the closures' own cost, c = closures `add-check-code` queued; O(1) when `$*CU` was never built; O(n * d) to fill a `$*CU` still pending from a parse-time `BEGIN`, d = scope depth. Otherwise O(n) to fingerprint `$*CU`, n = nodes of its tree; a rewritten tree is lowered and run, with O(e log e) to remove the old unit's ENDs, e = registered ENDs.
            OpCode::RunCheckCode => {
                // A `$*CU` a parse-time `BEGIN` kept holds the unit's
                // statements by the time its check code runs.
                crate::unit_source_text::fill_pending_cu(
                    &|routine| self.unit_routine_imported(routine),
                    &|name| self.types.has_class(name) || self.slang_minted_type(name),
                );
                let queued = crate::unit_values::take_check_code();
                crate::unit_values::publish_late_imports(
                    queued.iter().map(|(_, cu)| cu),
                    &|routine| self.unit_routine_imported(routine),
                );
                for (closure, _cu) in queued {
                    self.vm_call_on_value(closure, Vec::new(), None)?;
                }
                // A tree the CHECK phasers or the closures rewrote makes the
                // unit continue from the rewritten tree (#17244, #17501).
                let rewritten = crate::unit_values::rewritten_cu();
                // The unit's compile phase ends after its CHECK phasers and
                // queued check code: `$*CU` is a Failure from here on.
                crate::unit_source_text::end_compile_phase();
                let (sorries, worries) = crate::unit_diagnostics::take();
                self.report_compile_diagnostics(sorries, worries)?;
                // A call the CHECK-time pass refuted fails here, after the
                // CHECK phasers, as rakudo's optimizer reports it (#18874).
                self.report_deferred_refutations()?;
                if let Some(cu) = &rewritten
                    && crate::unit_source_text::request_module_restart(
                        &<crate::rakuast::Item as crate::value::ItemValueExt>::from_value(cu),
                    )
                {
                    // A module's load restarts from the tree (`run_modules`),
                    // in the module's own env and package: its mainline ends.
                    *ip = code.ops.len();
                    return Ok(());
                }
                if let Some(cu) = rewritten {
                    // In rakudo the rewritten tree is what gets compiled, and no
                    // mainline statement has run yet: run the tree in place of
                    // the compiled program, which ends here.
                    crate::unit_source_text::mark_next_tree_rewritten();
                    // The restart does not re-run the BEGIN prologue or the
                    // CHECK phasers (#17676/#17681); its top-level `my`
                    // declarations without an initializer adopt the first
                    // compile's bindings instead. A top-level scalar lexical
                    // lives in this frame's local slots, which the restart's
                    // separate code object cannot reach by name, so publish the
                    // frame's locals into `env` first, where the restart's
                    // free-variable reads resolve them.
                    self.sync_env_from_locals(code);
                    // The main program that ends here leaves its END phasers
                    // to the tree, which declares them again (a module or
                    // `EVAL` unit runs inside a compunit frame of its own).
                    let main_unit = self.control.compunit_leave_frames.is_empty();
                    self.control.mainline_unstarted = false;
                    if main_unit {
                        self.control.drop_main_end_phasers();
                    } else {
                        self.control.drop_current_compunit_end_phasers();
                        if let Some(frame) = self.control.compunit_leave_frames.last_mut() {
                            frame.phasers.clear();
                        }
                        if let Some(scope) = self.module.import_scope_stack.last_mut() {
                            scope.leave_phasers.clear();
                        }
                    }
                    // The types the first compile declared are declared again.
                    let outer = std::mem::replace(
                        &mut self.module.suppress_cross_eval_class_redeclaration_check,
                        true,
                    );
                    // The tree declares the program's multi candidates again:
                    // each replaces the program's copy (`insert_multi_overload`).
                    let outer_candidates = self
                        .dispatch
                        .rewritten_unit_candidates
                        .replace(Default::default());
                    let result = self.eval_rakuast_node(&cu);
                    self.dispatch.rewritten_unit_candidates = outer_candidates;
                    self.module.suppress_cross_eval_class_redeclaration_check = outer;
                    // Its LEAVE phasers too (`run_unit` reads the flag).
                    self.control.mainline_superseded |= main_unit;
                    if !main_unit && let Some(frame) = self.control.compunit_leave_frames.last_mut()
                    {
                        frame.superseded = true;
                    }
                    let value = result?;
                    // An `EVAL` unit's value is its tail's, which a unit body
                    // publishes through the topic (`OpCode::SetTopic`) and
                    // this unit no longer reaches: the tree's value stands
                    // for it (#21225).
                    if !main_unit {
                        self.topic_state.last_topic_value = Some(value.clone());
                        self.env_mut().insert_sym(crate::symbol::wk::topic(), value);
                    }
                    *ip = code.ops.len();
                    return Ok(());
                }
                *ip += 1;
            }
            // Cost: O(size of the declaration) per execution (routine/class/role registration).
            OpCode::RegisterDecl(idx) => {
                self.sync_source_line(code, *ip);
                self.exec_register_decl_op(code, *idx, compiled_fns)?;
                *ip += 1;
            }
            // Cost: first load O(module); later executions re-import, O(x), x = exported symbols. Rakudo: O(1) at run time -- see #22227.
            OpCode::UseModule {
                name_idx,
                tags_idx,
                arg_count,
                lexical_set_idx,
                site,
            } => {
                self.sync_source_line(code, *ip);
                // The import below installs the hook map the parse recorded
                // for this statement; the site is this op's alone.
                let outer_site = std::mem::replace(&mut self.module.pending_use_site, *site);
                let result = self.exec_use_module_op(
                    code,
                    *name_idx,
                    *tags_idx,
                    *arg_count,
                    *lexical_set_idx,
                );
                self.module.pending_use_site = outer_site;
                result?;
                *ip += 1;
            }
            // Cost: O(1): one env read.
            OpCode::PushScalarBesideType(name_idx) => {
                let entry = self.env().get_sym(code.const_sym(*name_idx)).cloned();
                self.stack.push(entry.unwrap_or(Value::NIL));
                *ip += 1;
            }
            // Cost: O(1): one env write.
            OpCode::PopScalarBesideType {
                name_idx,
                under_value,
                outer,
            } => {
                let value = under_value.then(|| self.stack.pop()).flatten();
                let entry = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.extend(value);
                // No entry: the scalar was never written by name.
                if !entry.is_nil() {
                    let name = code.const_sym(*name_idx);
                    if *outer && let Some(set) = self.lexicals.block_declared_vars.last_mut() {
                        set.remove(&name);
                    }
                    self.env_mut().insert_sym(name, entry);
                }
                *ip += 1;
            }
            // Cost: O(1): one exported-variable lookup.
            OpCode::GetImportedVar {
                module_idx,
                name_idx,
            } => {
                self.exec_get_imported_var_op(code, *module_idx, *name_idx);
                *ip += 1;
            }
            // Cost: O(1): two hashed lookups.
            OpCode::GetHookExport { set_idx, name_idx } => {
                self.exec_get_hook_export_op(code, *set_idx, *name_idx);
                *ip += 1;
            }
            // Cost: O(x), x = exported symbols re-aliased per execution. Rakudo: O(1) at run time -- see #22227.
            OpCode::ImportModule {
                name_idx,
                tags_idx,
                names_only,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_import_module_op(code, *name_idx, *tags_idx, *names_only)?;
                *ip += 1;
            }
            // Cost: O(1) for a pragma; O(x) to unimport a module, x = its exported symbols.
            OpCode::NoModule(name_idx) => {
                self.sync_source_line(code, *ip);
                self.exec_no_module_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: first load O(module); O(1) (cached load) afterwards.
            OpCode::NeedModule(name_idx) => {
                self.sync_source_line(code, *ip);
                self.exec_need_module_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) preload-scope snapshot plus the first load and its O(F) rollback, F =
            // registered routines; runs once per site.
            OpCode::PreloadModule { name_idx, required } => {
                self.sync_source_line(code, *ip);
                self.exec_preload_module_op(code, *name_idx, *required)?;
                *ip += 1;
            }
            // Cost: O(p), p = repository specs added to the search path.
            OpCode::UseLibPath => {
                self.exec_use_lib_path_op(code)?;
                *ip += 1;
            }
            // Cost: O(k), k = enum values registered.
            OpCode::RegisterEnum {
                idx,
                scope,
                package,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_register_enum_op(code, *idx, *scope, *package)?;
                *ip += 1;
            }
            // Cost: O(k), k = enum values registered.
            OpCode::RegisterEnumShell { idx, package_idx } => {
                self.sync_source_line(code, *ip);
                self.exec_register_enum_shell_op(code, *idx, *package_idx);
                *ip += 1;
            }
            // Cost: O(size of the augment body) per execution.
            OpCode::AugmentClass {
                idx,
                site_id,
                lexical_import_chain,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_augment_class_op(code, *idx, *site_id, lexical_import_chain)?;
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_15(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(n + p + e), n = type name bytes, p = predicate AST size, e = export tags.
            OpCode::RegisterSubset {
                idx,
                with_closure,
                with_refinement,
                keep_target,
            } => {
                self.sync_source_line(code, *ip);
                let callable = if *with_closure || *with_refinement {
                    self.stack.pop()
                } else {
                    None
                };
                let closure = if *with_closure {
                    callable.clone()
                } else {
                    None
                };
                let registered = self.exec_register_subset_op(code, *idx, closure, callable)?;
                if *keep_target {
                    self.stack.push(Value::package(registered));
                }
                *ip += 1;
            }
            // Cost: O(1) plus the react block and its event loop, or the awaiter's method.
            OpCode::ReactScope => {
                self.sync_source_line(code, *ip);
                let block = self.stack.pop().unwrap_or(Value::NIL);
                // A method of the core runs the body and its `whenever` blocks.
                let hidden = self.dispatch.enter_method_call();
                let ran = self.exec_react_op(block, compiled_fns);
                self.dispatch.leave_method_call(hidden);
                ran?;
                *ip += 1;
            }
            // Cost: O(p * f), p = 1 + the body's LAST/QUIT phasers, f = captured free vars (each closure's capture), plus the subscription.
            OpCode::WheneverScope {
                body_idx,
                body_cc_idx,
                phasers,
                yields_value,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_whenever_scope_op(code, *body_idx, *body_cc_idx, phasers, *yields_value)?;
                *ip += 1;
            }

            // -- Local variables (`GetLocal` is answered by `exec_one_front`) --
            // Cost: O(1).
            OpCode::GetLocalMetaAssign { slot, identity } => {
                self.exec_get_local_op(code, *slot)?;
                self.exec_meta_assign_identity_op(*identity)
                    .inspect_err(|_| {
                        self.sync_source_line(code, *ip);
                    })?;
                *ip += 1;
            }
            // Cost: amortized O(m) in place, O(n + m) on the copying fallback (see exec_concat_assign_local_op).
            OpCode::ConcatAssignLocal(slot, seed) => {
                // The line sync the `Concat` arm performs: a `.Stringy`
                // dispatch or a failed coercion on the general path reports
                // from this statement.
                self.sync_source_line(code, *ip);
                if *seed {
                    self.exec_concat_assign_local_op(code, *slot)?;
                } else {
                    self.exec_concat_reassign_local_op(code, *slot)?;
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::GetLocalRaw(idx) => {
                self.exec_get_local_raw_op(*idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::KeepLocalCell(idx) => {
                self.exec_keep_local_cell_op(*idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::GetLocalDeferred(idx) => {
                self.exec_get_local_deferred_op(code, *idx, *ip)?;
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::GetScalarContainer {
                name_idx,
                local_idx,
            } => {
                self.exec_get_scalar_container_op(code, *name_idx, *local_idx);
                *ip += 1;
            }
            // Cost: O(1), one slot write.
            OpCode::SetLocalRaw(idx) => {
                self.exec_set_local_raw_op(*idx);
                *ip += 1;
            }
            // Cost: O(1) when both slots bind directly; otherwise the general
            // bind store's cost (`SetLocal` of a `:=`).
            OpCode::BindLocalScalar {
                target,
                source,
                name_idx,
                lex_free,
            } => {
                self.exec_bind_local_scalar_op(code, *target, *source, *name_idx, *lex_free, *ip)?;
                *ip += 1;
            }
            // Cost: O(1) when an earlier run of the bind left it settled;
            // otherwise the general bind store's cost.
            OpCode::BindLocalAggregate {
                target,
                source,
                name_idx,
                decont,
            } => {
                self.exec_bind_local_aggregate_op(code, *target, *source, (*name_idx, *decont))?;
                *ip += 1;
            }
            // Cost: O(1) when the value binds directly; otherwise the general
            // bind store's cost.
            OpCode::BindLocalValue {
                target,
                marks_folded,
            } => {
                self.exec_bind_local_value_op(code, *target, *marks_folded)?;
                *ip += 1;
            }
            // Cost: O(1) for a scalar store; O(e) for an `@`/`%` list assignment (the RHS is copied, as in Rakudo).
            OpCode::SetLocal(idx) => {
                self.exec_set_local_op(code, *idx)?;
                self.publish_state_local(code, *idx);
                *ip += 1;
            }
            // Cost: O(1) for a scalar store; O(e) for an `@`/`%` list assignment (the RHS is copied, as in Rakudo).
            OpCode::SetLocalDecl {
                slot,
                explicit_init,
                typechecked,
            } => {
                // The fused form of `MarkExplicitInitializerContext;
                // MarkVarDeclContext; SetLocal` (ADR-0006 §2.3).
                self.exec_set_local_decl_op(code, *slot, *explicit_init, *typechecked)?;
                *ip += 1;
            }
            // Cost: O(1) amortized: one env probe and one package-store probe.
            OpCode::WrapPackageVarRef { name_idx } => {
                self.exec_wrap_package_var_ref_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::DeclareOurScalar {
                slot,
                qualified_idx,
                constraint_idx,
            } => {
                self.exec_declare_our_scalar_op(code, *slot, *qualified_idx, *constraint_idx);
                *ip += 1;
            }
            // Cost: O(1), or O(e) for the list assignment of an e-element initializer.
            OpCode::RedeclareOurContainer {
                slot,
                qualified_idx,
                assign,
            } => {
                self.exec_redeclare_our_container_op(code, *slot, *qualified_idx, *assign)?;
                *ip += 1;
            }
            // Cost: O(1) amortized (name-index probes; see exec_set_var_dynamic_op), so a sub with
            // K `my` declarations pays O(K) per call.
            OpCode::SetVarDynamic { .. } => {
                self.exec_set_var_dynamic_op(code, &code.ops[*ip]);
                *ip += 1;
            }
            // Cost: O(t), t = export tags.
            OpCode::RegisterVarExport {
                name_idx,
                tags_idx,
                scalar,
            } => {
                self.exec_register_var_export_op(code, *name_idx, *tags_idx, *scalar)?;
                *ip += 1;
            }
            // Cost: O(m), m = modules on the load stack (the export mirrors in `register_exported_var`).
            OpCode::PublishExportStashVar { name_idx } => {
                self.exec_publish_export_stash_var_op(code, *name_idx);
                *ip += 1;
            }
            // Cost: O(n), n = length of the name.
            OpCode::PublishHidingConstant { name_idx } => {
                let key = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                if let Some(value) = self.stack.pop() {
                    self.our_table_insert_repeated_term(key, value);
                }
                *ip += 1;
            }
            // Cost: O(|name|).
            OpCode::BindPackageConstant { name_idx, slot } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                let bound = self.locals[*slot as usize].clone();
                self.set_our_var(name, bound);
                *ip += 1;
            }
            // Cost: O(1) (one lazy-list header clone; the generation cache is shared lazily); a Seq held elsewhere too costs its pull.
            OpCode::ShareLazyArrayInit { name_idx } => {
                self.exec_share_lazy_array_init_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1) plus the trait's own work (a tied container's STORE may copy the initializer, O(e)).
            OpCode::ApplyVarTrait {
                name_idx,
                trait_name_idx,
                has_arg,
                slot,
                raw_init,
                scope,
            } => {
                // The initializer as written sits just below the trait
                // argument (`StashVarDeclInit { keep_raw: true }`).
                let raw_init = raw_init.then(|| {
                    let at = self.stack.len().saturating_sub(1 + usize::from(*has_arg));
                    self.stack.remove(at)
                });
                self.with_trait_dynamics(&[("*SCOPE", scope.as_str())], |vm| {
                    vm.exec_apply_var_trait_op(
                        code,
                        *name_idx,
                        *trait_name_idx,
                        *has_arg,
                        (*slot, *scope),
                        raw_init,
                    )
                })?;
                *ip += 1;
            }
            // Cost: O(1) for the site and the seed steps; a replay runs the phasers filed under its site (O(p), p = phasers filed).
            OpCode::VarTraitCtl {
                name_idx,
                ctl,
                slot,
            } => {
                self.exec_var_trait_ctl_op(code, *name_idx, *ctl, *slot)?;
                *ip += 1;
            }
            // Cost: O(1) (one indexed caller frame, one hashed probe).
            OpCode::GetCallerVar { name_idx, depth } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                let depth = if *depth == crate::opcode::CLIENT_CALLER_DEPTH {
                    self.client_frame_depth()
                } else {
                    *depth as usize
                };
                let val = loan_env!(self, read_caller_var(name, depth))?;
                // An rvalue read: the frame's cell must not travel onto the
                // stack, or `our $*d = CALLERS::<$*d>` stores a cell into itself.
                self.stack.push(val.into_deref());
                *ip += 1;
            }
            // Cost: O(s) with cascade, s = caller frames walked (Rakudo's dynamic lookup walks them too); O(1) otherwise.
            OpCode::GetCallersVar {
                name_idx,
                depth,
                cascade,
            } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                self.materialize_pending_code_name(name);
                let val = loan_env!(self, get_callers_var(name, *depth as usize, *cascade))?;
                // An rvalue read: the frame's cell must not travel onto the
                // stack, or `our $*d = CALLERS::<$*d>` stores a cell into itself.
                self.stack.push(val.into_deref());
                *ip += 1;
            }
            // Cost: O(s + c), s = caller frames searched, c = live call frames.
            OpCode::CallerVarCell {
                name_idx,
                depth,
                outward,
            } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                let depth = if *depth == crate::opcode::CLIENT_CALLER_DEPTH {
                    self.client_frame_depth()
                } else {
                    *depth as usize
                };
                // `Nil` and the Failure of a variable that is not dynamic are
                // no variable's value.
                let read = self.stack.last().is_some_and(|value| {
                    !value.is_nil() && !crate::builtins::method_table::failure::is_failure(value)
                });
                if read && let Some(cell) = loan_env!(self, caller_var_cell(name, depth, *outward))
                {
                    self.stack.pop();
                    self.stack.push(cell);
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::SetCallerVar {
                name_idx,
                depth,
                callers,
            } => {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                if *callers {
                    loan_env!(self, set_callers_var(name, *depth as usize, val))?;
                } else {
                    loan_env!(self, set_caller_var(name, *depth as usize, val))?;
                }
                *ip += 1;
            }
            // Cost: O(1) amortized (baked shadow slot, chunk name index, or captured env; see
            // get_outer_var).
            OpCode::GetOuterVar {
                name_idx,
                depth,
                slot,
            } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                // A read yields the value: the binding may live in a shared
                // cell (a capture, or one a write past a shadow published,
                // #10827), and a cell on the stack would be written back into
                // itself by a mutating method call on it.
                let val = self
                    .get_outer_var(code, name, *depth as usize, *slot)
                    .into_deref();
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(1) amortized (baked shadow slot, chunk name index, or captured env; see
            // get_outer_var).
            OpCode::GetCallerOuterVar {
                name_idx,
                depth,
                slot,
            } => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                // The target scope declares the name (the compiler emits a Nil
                // constant otherwise), so a non-dynamic binding here is the
                // X::Caller::NotDynamic case, not an absent one.
                if !self.is_var_dynamic(name) || self.caller_topic_is_not_dynamic(name) {
                    return Err(crate::runtime::utils::caller_not_dynamic_error(name));
                }
                let val = self.get_outer_var(code, name, *depth as usize, *slot);
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(1) amortized (one env lookup; see exec_get_outer_capture_op).
            OpCode::GetOuterCapture {
                key_idx,
                name_idx,
                depth,
            } => {
                let val = self.exec_get_outer_capture_op(code, *key_idx, *name_idx, *depth);
                self.stack.push(val);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::BoxOuterRef {
                slot,
                key_idx,
                rebinds,
                visible,
                ahead,
            } => {
                if let Some(initialized) = *ahead {
                    self.adopt_later_decl(code, *slot, *key_idx, initialized);
                }
                self.exec_box_outer_ref_op(code, *slot, *key_idx, *rebinds, *visible);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::ShareLaterDecl {
                key_idx,
                type_idx,
                name_idx,
                rebinds,
            } => {
                self.exec_share_later_decl_op(code, *key_idx, *type_idx, *name_idx, *rebinds);
                *ip += 1;
            }
            // Cost: O(1) for a scalar store; O(e) for an `@`/`%` list assignment (the RHS is copied, as in Rakudo).
            OpCode::AssignExprLocal(idx) => {
                self.exec_assign_expr_local_op(code, *idx)?;
                self.publish_state_local(code, *idx);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::AssignReadOnly => {
                return Err(RuntimeError::assignment_ro(None));
            }
            // Cost: O(1) (gated hashed probes; the error path is cold).
            OpCode::CheckReadOnly(name_idx) => {
                self.exec_check_read_only_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(1), as `CheckReadOnly` (the error path is cold).
            OpCode::CheckReadOnlyModify(name_idx) => {
                self.exec_check_read_only_modify_op(code, *name_idx)?;
                *ip += 1;
            }
            // Cost: O(n), n = elements of the right-hand side when the name is
            // bound to a mutable aggregate (the in-place STORE); otherwise O(1)
            // (a slot read, or one env probe for a non-local name).
            OpCode::SigillessAggregateStore { name_idx, slot } => {
                self.exec_sigilless_aggregate_store_op(code, *name_idx, *slot)?;
                *ip += 1;
            }
            // Cost: O(n), n = elements stored when the name is bound to a
            // mutable aggregate; otherwise O(1).
            OpCode::BoundAggregateStore { name_idx, slot } => {
                self.exec_bound_aggregate_store_op(code, *name_idx, *slot)?;
                *ip += 1;
            }
            // Cost: O(c + e), c = binding cells in front of the container (1 in
            // practice), e = elements stored when it is an Array or a Hash;
            // plus a Proxy's STORE.
            OpCode::AssignThroughLocal(slot) => {
                self.exec_assign_through_local_op(*slot)?;
                *ip += 1;
            }
            // Cost: O(c) plus the step and the store, c = binding cells in
            // front of the container.
            OpCode::StepThroughLocal { slot, label_idx } => {
                self.exec_step_through_local_op(code, *slot, *label_idx)?;
                *ip += 1;
            }
            // Cost: O(c), c = binding cells in front of the container.
            OpCode::LocalHasElementContainers(slot) => {
                let has = self.local_has_element_containers(*slot);
                self.stack.push(Value::truth(has));
                *ip += 1;
            }
            // Cost: O(n) expected, n = subscripts, plus O(k) for the keys' bytes.
            OpCode::StepNestedElement {
                depth,
                positional,
                increment,
                return_new,
            } => {
                self.exec_step_nested_element_op(*depth, *positional, *increment, *return_new);
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::LocalHoldsContainer(slot) => {
                let holds = self.local_holds_container(*slot);
                self.stack.push(Value::truth(holds));
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkSigillessBindSource => {
                // The bind SOURCE, still on the stack: this op is emitted
                // immediately before the declaration's own store, so the value
                // about to be bound is the top of the stack.
                //
                // Only a real container can be written through. A `VarRef`
                // (the wrapper `WrapVarRef` puts on a source variable), a
                // `ContainerRef` cell (an element or an already-shared cell), a
                // whole `Array`/`Hash` and a `Proxy` all are; everything else —
                // an `Int`, a `Str`, an instance, a type object — IS the value,
                // and rakudo refuses an assignment through the name.
                // A SIGILLESS source (`my \y := $a; my \x := y`) denotes
                // whatever it was itself bound to, and its own slot already
                // holds exactly that: the shared cell when it aliases a
                // container, the bare value when it was bound to one. `GetLocal`
                // derefs the cell for the ordinary read that produced this
                // `VarRef`, so recover it here and hand the CELL to the store.
                // Without this the store falls back to resolving the source by
                // name through the `__mutsu_sigilless_alias::` chain, which only
                // records a chain to a NAMED variable — an element alias
                // (`my \e := @a[0]; my \f := e`) has no entry there, so the
                // write landed in a copy.
                if let Some(raw) = self
                    .stack
                    .last()
                    // A read-only parameter that shares its cell (`my $a :=
                    // $n`) still hands on a name that refuses assignments.
                    .filter(|bound| {
                        bound.as_varref().is_none_or(|(name, ..)| {
                            self.lexicals.readonly_kind_sym(name)
                                != Some(crate::ast::ReadonlyKind::Alias)
                        })
                    })
                    .and_then(Value::varref_slot)
                    .filter(|slot| *slot != u32::MAX)
                    .and_then(|slot| self.locals.get(slot as usize))
                    .filter(|raw| raw.is_container_ref())
                    .cloned()
                {
                    self.stack.pop();
                    // Not the cell a closure binds the source variable
                    // through (`{ $q := $x }`): a later bind of the source
                    // is no business of this name.
                    self.stack.push(Self::bound_container(raw));
                }
                // `my \r = @a[0, 1]`: the list of a slice, or a list in a List,
                // is bound without a container. The tag of the subscript names
                // no variable that a cell could stand for.
                if let Some(list) = self.stack.last().and_then(|bound| {
                    let (name, inner, _) = bound.as_varref()?;
                    (matches!(
                        inner.view(),
                        ValueView::Array(_, crate::value::ArrayKind::List)
                    ) && name.with_str(|s| s.starts_with("__mutsu_bind_index_ref_")))
                    .then(|| inner.clone())
                }) {
                    self.stack.pop();
                    self.stack.push(list);
                }
                // The topic of `given 5` is the value itself, no variable.
                if let Some(value) = self
                    .stack
                    .last()
                    .and_then(|bound| self.topic_value_of_varref(code, bound))
                {
                    self.stack.pop();
                    self.stack.push(value);
                }
                let writable = self.stack.last().is_some_and(|bound| {
                    let source = match bound.as_varref() {
                        // A `WrapVarRef` over one of the compiler's synthetic
                        // bind temps (`__mutsu_bind_index_ref_N`) denotes
                        // nothing of its own — it is a wrapper the index
                        // compile puts around the element reference it just
                        // produced, so that reference is the oracle. An
                        // immutable `List` element arrives there as a plain
                        // value (`my (\a) := (5,)`), a real array/hash element
                        // as a promoted cell.
                        Some((name, inner, _)) if name.with_str(|s| s.starts_with("__mutsu_")) => {
                            inner
                        }
                        // Over a real variable name it denotes that variable's
                        // container — unless that name is itself an immutable
                        // sigilless binding (`my \lit := 5; my \z := lit`),
                        // which has no container to hand on. A sigiled source
                        // never carries this marker.
                        Some((name, _, _)) => {
                            // A light-bound sigilless parameter answers from
                            // its frame's record (#19455).
                            if let Some(readonly) = self.light_sigilless_sym_mark(code, name) {
                                return !readonly;
                            }
                            if let Some(is_value) = name.with_str(|s| self.free_term_is_value(s)) {
                                return !is_value;
                            }
                            return !name.with_str(|s| {
                                crate::env::sigilless_readonly_keys_possible()
                                    && matches!(
                                        self.env()
                                            .get_sym(crate::runtime::sigilless_readonly_key(s))
                                            .map(Value::view),
                                        Some(ValueView::Bool(true))
                                    )
                            });
                        }
                        None => bound,
                    };
                    // An immutable `Map` is a value too: `my \m = Map.new(...);
                    // m = 3` dies in rakudo.
                    // So is the read-only Scalar of `$[1, 2]` or `$%h`.
                    let is_item =
                        crate::vm::vm_value_binding::bind_source_is_itemized_aggregate(source);
                    source.is_container_ref()
                        || !is_item
                            && (matches!(source.view(), ValueView::Hash(..))
                                && !source.is_immutable_map()
                                || matches!(source.view(), ValueView::Array(..)))
                        || matches!(
                            source.view(),
                            ValueView::Proxy { .. }
                                // A DEFERRED vivification token: the element does
                                // not exist yet, but the binding still denotes it
                                // and a write through the name creates it
                                // (`my @a; my \p := @a[5]; p = 9` gives
                                // `[Any, Any, Any, Any, Any, 9]`). The `$`-sigil
                                // spelling already resolved the token this way.
                                | ValueView::HashEntryRef { .. }
                        )
                });
                // Below the source the store pops, for the paired
                // `MarkSigillessBind { from_stack: true }`.
                let source = self.stack.pop().unwrap_or(Value::NIL);
                self.stack
                    .push(if writable { Value::TRUE } else { Value::FALSE });
                self.stack.push(source);
                if !writable {
                    self.bound_value_context().set(true);
                }
                *ip += 1;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    /// One slice of the opcode `match` (see [`Self::exec_one_dispatch`]): a debug build
    /// gives every local of every arm its own stack slot, so the single 7k-line match
    /// cost ~140 KB per executed opcode on the native stack; split into groups, a
    /// recursion only pays for the slice it passes through. Release inlines the groups
    /// back into the dispatcher.
    #[cfg_attr(debug_assertions, inline(never))]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn exec_ops_group_16(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        match &code.ops[*ip] {
            // Cost: O(1) amortized (the paired MarkSigillessBindSource verdict, else one probe of
            // the chunk's name index).
            OpCode::MarkSigillessBind {
                name_idx,
                from_stack,
                slot,
            } => {
                let name_sym = code.const_sym(*name_idx);
                self.note_shadowed_term_mark(
                    code,
                    crate::meta_ns::MetaNs::SigillessReadonly.key(name_sym),
                    *slot,
                );
                // The verdict `MarkSigillessBindSource` took from the bind
                // source, if this declaration emitted one.
                let recorded = from_stack.then(|| self.stack.pop().is_some_and(|v| v.truthy()));
                let writable = recorded.unwrap_or_else(|| {
                    // Fallback for a `MarkSigillessBind` with no paired source
                    // op: read the RAW binding (not a dereferenced value) — the
                    // local slot first, since a sigilless term normally owns
                    // one, and the env otherwise (a captured or by-name
                    // binding).
                    let name = name_sym.resolve();
                    let bound = self
                        .locals
                        .get(*slot as usize)
                        .cloned()
                        .or_else(|| self.env().get(&name).cloned())
                        .unwrap_or(Value::NIL);
                    matches!(
                        bound.view(),
                        ValueView::ContainerRef(_)
                            | ValueView::Array(..)
                            | ValueView::Proxy { .. }
                            | ValueView::HashEntryRef { .. }
                    ) || (matches!(bound.view(), ValueView::Hash(..)) && !bound.is_immutable_map())
                });
                // A lean bound term's declaration does not clear its marker
                // (`env_free_decl_slot`): a container bound now must not keep
                // the readonly mark a value bound by an earlier run left.
                if writable
                    && crate::env::sigilless_readonly_keys_possible()
                    && code.lean_bound_term_slot(*slot as usize)
                {
                    let name = name_sym.resolve();
                    let key = crate::runtime::sigilless_readonly_key(&name);
                    if self.env().get_sym(key).is_some() {
                        self.env_mut().insert_sym_noting(key, Value::FALSE);
                    }
                }
                if writable {
                    self.settle_term_cell(code, *slot as usize);
                } else {
                    let name = name_sym.resolve();
                    self.env_mut().insert_sym_noting(
                        crate::runtime::sigilless_readonly_key(&name),
                        Value::TRUE,
                    );
                    // A writer in another frame asks the binding (#11165).
                    // The name can have another slot, of a term this one hides.
                    let kind = crate::ast::ReadonlyKind::ImmutableValue;
                    if *slot == u32::MAX {
                        self.record_readonly_on_own_binding(code, &name, kind);
                    } else {
                        self.record_readonly_on_slot(*slot as usize, kind);
                    }
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::SetTermMark { key_idx, on, slot } => {
                if !code.lean_readonly_term_slot(*slot as usize) {
                    let key = code.const_sym(*key_idx);
                    if !*on {
                        self.note_shadowed_term_mark(code, key, *slot);
                    }
                    self.env_mut().insert_sym_noting(key, Value::truth(*on));
                    if *on {
                        self.settle_term_of_type_object(*slot as usize);
                    }
                }
                *ip += 1;
            }
            // Cost: O(1).
            OpCode::MarkVarReadonly(name_idx, kind, slot) => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                // Every mark belongs to a declaration, and that of
                // `my $x := 3` comes before it.
                self.note_prior_mark(code.const_sym(*name_idx));
                self.lexicals.mark_readonly_with(&name, *kind);
                // Until that declaration runs, the name's binding is another
                // scope's variable, whose cell this mark says nothing about.
                // The declaration's own store decides the new binding.
                let before_declaration = matches!(
                    code.ops.get(*ip + 1),
                    Some(OpCode::SetVarDynamic { name_idx: declared, .. }) if declared == name_idx
                );
                match slot {
                    _ if before_declaration => {}
                    Some(slot) => self.record_readonly_on_slot(*slot as usize, *kind),
                    None => self.record_readonly_on_own_binding(code, &name, *kind),
                }
                *ip += 1;
            }

            // -- Let scope management --
            // Cost: O(1) for a `$` variable; O(e) for an `@`/`%` variable, e = its elements (one-level copy).
            OpCode::LetSave {
                name_idx,
                is_temp,
                slot,
            } => {
                self.exec_let_save_op(code, *name_idx, *is_temp, *slot)?;
                *ip += 1;
            }
            // Cost: O(1) for one key; O(k) for a slice, k = its keys.
            OpCode::LetSaveElem {
                is_temp,
                is_positional,
            } => {
                self.exec_let_save_elem_op(*is_temp, *is_positional, false)?;
                *ip += 1;
            }
            // Cost: O(1) for one key; O(k) for a slice, k = its keys.
            OpCode::LetSaveElemVivified {
                is_temp,
                is_positional,
            } => {
                self.exec_let_save_elem_op(*is_temp, *is_positional, true)?;
                *ip += 1;
            }
            // Cost: O(k) plus the body, k = let/temp saves resolved at block exit.
            OpCode::LetBlock {
                body_end,
                value_on_stack,
            } => {
                self.sync_source_line(code, *ip);
                self.exec_let_block_op(code, *body_end, *value_on_stack, ip, compiled_fns)?;
            }
            _ => unreachable!("opcode routed to the wrong exec_ops group"),
        }
        Ok(())
    }

    fn exec_one_dispatch(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        #[cfg(feature = "alloc-stats")]
        let _allocation_line = crate::alloc_stats::enter_line(
            code.location_at(*ip)
                .map(|(file, line)| crate::profile::LineLocation { file, line }),
        );
        // `MUTSU_TRACE=vm` and the `MUTSU_VM_STATS` opcode histogram, behind
        // one relaxed byte: both are off in an ordinary run, and two `OnceLock`
        // probes per executed op were measurable at this frequency. A run with
        // either on (or not yet resolved) takes the out-of-line copy, so this
        // path makes no call that would need the arguments saved and the front
        // below stays frameless.
        if !crate::vm::vm_op_diag::per_op_diagnostics_known_off() {
            return self.exec_one_diagnosed(code, ip, compiled_fns);
        }
        // Per-opcode allocation accounting (`alloc-stats` builds only; expands
        // to nothing otherwise). `mfast:body` -- the bytecode execution of a
        // method -- is the largest region in the #7561 report and could not be
        // attributed any further without splitting it by opcode family.
        crate::alloc_scope_dyn!(crate::alloc_stats::opcode_label(&code.ops[*ip]));
        self.exec_one_front(code, ip, compiled_fns)
    }

    /// [`Self::exec_one_dispatch`] with the per-op diagnostics settled and,
    /// when on, run first.
    // Cost: O(1) (the diagnostics) plus the op.
    #[cold]
    #[inline(never)]
    fn exec_one_diagnosed(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if crate::vm::vm_op_diag::per_op_diagnostics_on() {
            per_op_diagnostics(code, *ip);
        }
        crate::alloc_scope_dyn!(crate::alloc_stats::opcode_label(&code.ops[*ip]));
        self.exec_one_front(code, ip, compiled_fns)
    }

    /// Adopt the source line of the instruction at `ip` as the current line.
    ///
    /// The line is static per-instruction data (`CompiledCode::op_lines`), so no
    /// dispatched instruction is needed to carry it (the former `SetSourceLine`).
    /// Instead this is called from the instructions that can *observe* a line —
    /// every call/reentry into user code, frame push, declaration registration
    /// and raise site — and from the JIT call shims, whose native code has no
    /// interpreter loop to refresh anything. Instructions that cannot observe it
    /// (arithmetic, local slots, jumps, stack shuffling) pay nothing at all,
    /// which is the point: refreshing on every op costs more than the dispatch it
    /// saves (measured: +7.8% instructions on fib).
    ///
    /// A chunk with no line information for `ip` (hand-built bytecode) leaves the
    /// current line untouched.
    #[inline]
    pub(crate) fn sync_source_line(&mut self, code: &CompiledCode, ip: usize) {
        let (line, bare_args) = code.line_and_bare_args_at(ip);
        self.dispatch.call_site_bare_args = bare_args;
        if let Some(line) = line {
            self.cur_source_line = line;
        }
    }

    /// Resolve a routine/method/closure frame's own `let`/`temp` saves at
    /// frame teardown (#7646).
    ///
    /// `let`/`temp` are resolved at the end of the enclosing *block*, and a
    /// routine body is one. The block lowerings (`OpCode::LetBlock`) only cover
    /// bare and `do` blocks; a routine body is compiled by the closure/sub-body
    /// path instead, which emits no `LetBlock`, so the frame teardown is the
    /// only place its saves can be resolved. `temp` always restores; `let`
    /// restores only when the frame exited unsuccessfully, which for a normal
    /// (non-throwing) exit means it produced an undefined value.
    ///
    /// Must be called while the callee frame's `env`/`locals` are still live —
    /// `restore_let_value` writes through the baked slot and records a
    /// caller-frame writeback, both of which need the frame that owns them.
    pub(crate) fn resolve_frame_let_saves(&mut self, mark: usize, frame_result: &Value) {
        let success = is_let_success(frame_result);
        self.resolve_let_saves_on_success(mark, success);
    }
}

/// The per-op diagnostics of [`crate::runtime::Interpreter::exec_one_dispatch`], out of line: the
/// `vm` trace line and the opcode histogram. Each checks its own switch,
/// since [`crate::vm::vm_op_diag::per_op_diagnostics_on`] is their union.
// Cost: O(1) (a trace line, a histogram bump under its mutex).
#[cold]
#[inline(never)]
fn per_op_diagnostics(code: &CompiledCode, ip: usize) {
    crate::trace::trace_log!(
        "vm",
        "exec_one[{}]: {:?}",
        ip,
        std::mem::discriminant(&code.ops[ip])
    );
    // Per-opcode execution histogram. Feeds instruction-set tuning decisions.
    crate::vm::vm_stats::record_opcode(&code.ops[ip]);
}

/// Check if a value represents a "successful" block exit for `let` purposes.
/// A block is considered successful if it returns a defined value.
/// Type objects (Package) and Nil are undefined and count as failure.
pub(crate) fn is_let_success(val: &Value) -> bool {
    crate::runtime::types::value_is_defined(val)
}
