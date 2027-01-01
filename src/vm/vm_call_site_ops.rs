//! Per-site bodies of the opcodes that both `exec_one_dispatch` and a Tier A
//! JIT shim (`vm_jit_helpers.rs`) execute.
//!
//! Each function here is the *whole* behavior of one opcode at one call site
//! (source-line sync, the `use fatal` argument check, the dispatch, the
//! resume-point recording, the `is rw` writeback), so the interpreter arm and
//! the JIT shim cannot drift: the arm only advances `ip`, and the shim only
//! adapts the result to its `extern "C"` status. Before this module the shims
//! were hand-kept copies of the arms and had already lost the `use fatal`
//! check and `Return`'s EVAL-context target stamp (#9452).
//!
//! Every function takes the opcode's own `ip` (the index of the opcode in
//! `code.ops`) and never advances it; the caller does. The per-opcode
//! `// Cost:` lines stay on the dispatch arms.

use super::*;

impl Interpreter {
    /// Record `ip + 1` as the resume point of a call that raised `e`, so a
    /// control signal (a resumable `warn`, a `.throw`) can be `.resume`d after
    /// the call site. An existing resume point is kept: when the call is
    /// itself a `.resume`/`.rethrow` re-raising a signal, the original point
    /// (e.g. after `warn`) must survive.
    #[inline]
    pub(super) fn record_call_resume_point(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        e: &RuntimeError,
    ) {
        if !e.is_resume() && self.resume_ip.is_none() {
            self.resume_ip = Some((crate::vm::vm_run_loop::resume_code_fp(code), ip + 1));
        }
    }

    /// `OpCode::CallFunc` / `OpCode::CallFuncNamed` at `code.ops[ip]`.
    pub(super) fn exec_call_func_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.sync_source_line(code, ip);
        // ADR-20111: owed arguments are settled before anything can save the
        // operand stack (the `await` arming below).
        if let OpCode::CallFunc {
            static_arg_types, ..
        } = &code.ops[ip]
            && (static_arg_types.owed_arg_consumer() || static_arg_types.owed_arg_result())
        {
            self.settle_owed_call_args(code, ip, compiled_fns);
        }
        // ADR-17790/ADR-19820: a parkable frame's `await`, or a call of a
        // routine that may join the chain of parkable frames.
        self.arm_task_root_await(code, ip);
        let writes_container = self.element_write_at(code, ip).is_some();
        if writes_container {
            self.dispatch.writes_element_container = true;
        }
        let r = match &code.ops[ip] {
            // An atomic helper the compiler emitted: nothing the program
            // declares can take its name.
            OpCode::CallFunc {
                name_idx,
                arity,
                arg_sources_idx: None,
                ..
            } if code.const_sym(*name_idx).flags() & crate::symbol::flags::NATIVE_ATOMIC_HELPER
                != 0 =>
            {
                self.exec_atomic_helper_call_op(code, *name_idx, *arity)
            }
            OpCode::CallFunc {
                name_idx,
                arity,
                arg_sources_idx,
                literal_native_args,
                static_arg_types,
            } => match self.try_plain_call_front(
                code,
                *name_idx,
                *arity,
                *arg_sources_idx,
                *static_arg_types,
                compiled_fns,
            ) {
                Some(done) => done,
                None => self.with_named_operand_site(code, ip, |vm| {
                    vm.exec_call_func_op(
                        code,
                        *name_idx,
                        *arity,
                        *arg_sources_idx,
                        *literal_native_args,
                        *static_arg_types,
                        compiled_fns,
                    )
                }),
            },
            OpCode::CallFuncNamed {
                name_idx,
                arity,
                spec_idx,
                arg_sources_idx,
                literal_native_args,
                static_arg_types,
            } => self.exec_call_func_named_op(
                code,
                *name_idx,
                *arity,
                *spec_idx,
                *arg_sources_idx,
                *literal_native_args,
                *static_arg_types,
                compiled_fns,
            ),
            _ => unreachable!("exec_call_func_site on a non-CallFunc opcode"),
        };
        self.async_state.disarm_task_root_call();
        if writes_container {
            self.dispatch.writes_element_container = false;
        }
        let r = match r {
            Err(_) => self.worded_store_result(code, ip, r),
            Ok(()) => self.suspend_after_resumed_call(code, ip),
        };
        r.map_err(|mut e| {
            if Self::is_await_park(&e) {
                // The loops and `try` regions the park unwinds through re-enter
                // at this site and run the `await` again.
                e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, ip)));
            } else {
                // A `take` call that suspends a lazy pull, as `OpCode::Take`
                // does: the iteration resumes right after this call (#19830).
                if e.message == Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL
                    && e.take_suspend_site().is_none()
                    && crate::runtime::start_task::is_take_call(code, &code.ops[ip])
                {
                    e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, ip)));
                }
                self.record_call_resume_point(code, ip, &e);
            }
            e
        })
    }

    /// Raku method call sites HLL-ize their result, including `is raw`
    /// methods. Subroutine calls deliberately keep their raw result (#14290).
    // Cost: O(1).
    pub(super) fn hllize_method_return(&mut self) {
        if let Some(value) = self.stack.pop() {
            self.stack.push(Self::hllize_value(value));
        }
    }

    /// The receiver of the method call about to run when its name is one a
    /// native array retypes (see [`Self::retype_answer`]).
    // Cost: O(1), a name scan.
    fn retype_receiver(&self, code: &CompiledCode, name_idx: u32, arity: u32) -> Option<Value> {
        if !crate::builtins::method_table::native_array_result::retypes_call(
            crate::vm::vm_value_helpers::const_str(code, name_idx),
            arity as usize,
        ) {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize + 1)?;
        Some(self.stack[base].clone())
    }

    /// Retype the answer on top of the stack to `receiver`'s native array
    /// type (`my int @a; @a.sort` is an `array[int]`).
    // Cost: O(n) for a native array receiver, n = answer elements; O(1) else.
    fn retype_answer(&mut self, code: &CompiledCode, name_idx: u32, receiver: Option<Value>) {
        let Some(receiver) = receiver else { return };
        if let Some(answer) = self.stack.pop() {
            self.stack
                .push(crate::builtins::method_table::native_array_result::retype(
                    &receiver,
                    crate::vm::vm_value_helpers::const_str(code, name_idx),
                    answer,
                ));
        }
    }

    /// `OpCode::CallMethod` at `code.ops[ip]`.
    pub(super) fn exec_call_method_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        self.with_named_operand_site(code, ip, |vm| vm.exec_call_method_site_op(code, ip))
    }

    /// The body of [`Self::exec_call_method_site`].
    fn exec_call_method_site_op(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        // Raw `IterationBuffer.push`/`.unshift` arguments (`vm_iterbuf_raw_args`).
        self.bind_iteration_buffer_args_raw(code, ip);
        // A pure built-in method with no arguments on an inert scalar the
        // receiver expression produced (`$d.bark().chars`), answered from the
        // site's memo before anything else (`vm_scalar_row_front`).
        if let Some(result) = self.try_scalar_row_front(code, ip) {
            return result;
        }
        // The same for a field of an enum member (`vm_enum_row_front`).
        if self.try_enum_row_front(code, ip) {
            return Ok(());
        }
        // A generated accessor asked for a container it does not have
        // (`vm_accessor_lane`).
        if self.try_ref_accessor_site_front(code, ip) {
            return Ok(());
        }
        // A plain `split` (`vm_split_front`).
        if self.try_split_site_front(code, ip) {
            return Ok(());
        }
        // A slot frame's `self.bless` on a class the bless lane holds
        // (`vm_bless_lane`).
        if let Some(result) = self.try_slot_frame_bless_lane(code, ip) {
            return result;
        }
        // A site whose last call the accessor lane answered replays it in
        // front of every layer below (`vm_method_site_ic`).
        if let Some(result) = self.try_method_site_ic(code, ip) {
            return result;
        }
        // `.list` of a plain Array or List is that value (`vm_list_self_lane`).
        if self.try_list_self_site_front(code, ip) {
            return Ok(());
        }
        // `.sort` / `.reverse` over an Array's element containers
        // (`vm_held_cells_lane`).
        if let Some(result) = self.try_held_cells_site_front(code, ip) {
            return result;
        }
        // `.head` / `.elems` of a `Seq` only this call holds
        // (`vm_ready_seq_lane`).
        if self.try_ready_seq_site_front(code, ip) {
            return Ok(());
        }
        // A built-in method with a row in the method table, on an inline
        // receiver of a shape the table covers (`vm_call_method_site_lane`).
        if let Some(answer) = self.try_call_method_site_lane(code, ip) {
            // Debug builds re-run a pure row through the full path and
            // compare; an interpreter row has effects and is not re-run.
            #[cfg(debug_assertions)]
            if answer.pure {
                let full = self.exec_call_method_site_full(code, ip);
                return self.check_method_site_lane(code, ip, answer, full);
            }
            return self.finish_call_method_site_lane(code, ip, answer);
        }
        self.exec_call_method_site_full(code, ip)
    }

    /// `OpCode::CallMethod` at `code.ops[ip]`, through every probe.
    pub(super) fn exec_call_method_site_full(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        } = &code.ops[ip]
        else {
            unreachable!("exec_call_method_site on a non-CallMethod opcode")
        };
        self.sync_source_line(code, ip);
        // ADR-0072: `$ex.throw` is a resumable throw site. Remember where the
        // receiver+arguments start so a handler that resumes inline -- with
        // every Rust frame still live, so `.resume` continues with the next
        // statement of the *calling* body -- can leave the call's single `Any`
        // value in their place.
        let throw_base = self
            .method_name_is_resumable_throw(code, *name_idx)
            .then(|| self.stack.len().saturating_sub(*arity as usize + 1));
        // A native array's `sort`/`reverse`/... answers a native array.
        let retype_receiver = self.retype_receiver(code, *name_idx, *arity);
        // A method has a dispatcher of its own: a `{*}` reached from inside
        // it does not see an enclosing proto body (#10746).
        let result = self.in_method_call(|vm| {
            vm.exec_call_method_op(
                code,
                *name_idx,
                *arity,
                *modifier_idx,
                *quoted,
                *arg_sources_idx,
            )
        });
        if result.is_ok() {
            self.retype_answer(code, *name_idx, retype_receiver);
        }
        match result {
            Ok(()) => {}
            Err(e) if throw_base.is_some() && !e.is_resume() => match self.try_catch_inline(e) {
                Ok(v) => {
                    self.stack.truncate(throw_base.unwrap_or(0));
                    self.stack.push(v);
                    self.suspend_after_resumed_call(code, ip)?;
                }
                Err(e) => {
                    if self.resume_ip.is_none() {
                        self.resume_ip =
                            Some((crate::vm::vm_run_loop::resume_code_fp(code), ip + 1));
                    }
                    return Err(e);
                }
            },
            Err(e) => {
                self.record_call_resume_point(code, ip, &e);
                return Err(e);
            }
        }
        // Slice F: write any `is rw` method-param writeback through to the
        // caller's local slot (no-op unless the dispatch recorded one).
        self.apply_pending_rw_writeback(code);
        // A `Grammar.parse` may run embedded regex `{ ... }` blocks that wrote
        // caller lexicals into `env`; reconcile them into slots.
        self.drain_pending_local_updates_after_call(code);
        Ok(())
    }

    /// `OpCode::CallMethodMut` / `OpCode::CallMethodDynamicMut` at
    /// `code.ops[ip]`.
    pub(super) fn exec_call_method_mut_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        self.with_named_operand_site(code, ip, |vm| vm.exec_call_method_mut_site_op(code, ip))
    }

    /// The body of [`Self::exec_call_method_mut_site`].
    fn exec_call_method_mut_site_op(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        // `self` is the decontainerized invocant, never a `Scalar`, so its
        // `.VAR` is the invocant itself (#22843).
        // A closure reads it by name (`{ self.VAR }`); a block a built-in
        // runs (`.map({ self.VAR })`) names it `\self`.
        if let OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            modifier_idx: None,
            ..
        } = code.ops[ip]
            && crate::vm::vm_value_helpers::const_str(code, name_idx) == "VAR"
            && matches!(
                crate::vm::vm_value_helpers::const_str(code, target_name_idx),
                "self" | "\\self"
            )
            // A Proxy invocant (a Proxy subclass's method on `$p.VAR`) is
            // its own `.VAR`, which the full path answers.
            && let Some(top) = self.stack.last_mut()
            && !top.is_proxy_value()
        {
            let invocant = top.clone().deref_container();
            *top = match invocant.view() {
                ValueView::Array(items, kind) if kind.is_itemized() => {
                    Value::array_with_kind(items.clone(), kind.decontainerize())
                }
                _ => invocant,
            };
            return Ok(());
        }
        // A Range with a user-object endpoint answers through its elements,
        // which only the full path's receiver hook expands: none of the
        // front lanes below may answer for the Range itself, and a `$r`
        // holding one is called on the Range (#22966).
        if let OpCode::CallMethodMut { arity, .. } = code.ops[ip]
            && let Some(base) = self.stack.len().checked_sub(arity as usize + 1)
            && let Some(range) = Self::object_endpoint_range_in(&self.stack[base])
        {
            self.stack[base] = range;
            return self.in_method_call(|vm| vm.exec_call_method_mut_site_inner(code, ip));
        }
        // Raw `IterationBuffer.push`/`.unshift` arguments (`vm_iterbuf_raw_args`).
        self.bind_iteration_buffer_args_raw(code, ip);
        // `$p.key` / `$p.value` on a plain Pair, which has no method-site
        // shape, in front of every layer: none of them answers it differently
        // (`vm_pair_accessor_lane`).
        if let Some(result) = self.try_pair_accessor_site_front(code, ip) {
            return result;
        }
        // A generated accessor asked for a container it does not have
        // (`vm_accessor_lane`).
        if self.try_ref_accessor_site_front(code, ip) {
            return Ok(());
        }
        // A pure built-in method on an inert scalar with no arguments,
        // answered from the site's memo before anything else
        // (`vm_scalar_row_front`).
        if let Some(result) = self.try_scalar_row_front(code, ip) {
            return result;
        }
        // The same for a field of an enum member (`vm_enum_row_front`).
        if self.try_enum_row_front(code, ip) {
            return Ok(());
        }
        // The same for a list held in a scalar (`$l.tail`; `vm_list_row_front`).
        if let Some(result) = self.try_list_row_front(code, ip) {
            return result;
        }
        // A plain `split`, whose adverbs need no Pair (`vm_split_front`).
        if self.try_split_site_front(code, ip) {
            return Ok(());
        }
        // Out-of-band named values take their Pairs, and lazy `:$var`
        // arguments are resolved, before anything reads the arguments
        // (`vm_method_named_args`; `vm_lazy_named_args`, #19384).
        if let Some(result) = self.try_method_site_named_ctor(code, ip) {
            return result;
        }
        // A planned method whose parameters all bind values takes the values
        // of the variables named (`vm_method_named_values`).
        if let Some(result) = self.try_method_site_named_values(code, ip) {
            return result;
        }
        self.materialize_method_site_named_args(code, ip);
        if let Some(result) = self.resolve_lazy_named_args(code, ip) {
            return result;
        }
        // A site whose last call a plan or the accessor lane answered
        // replays it in front of every layer below (`vm_method_site_ic`).
        if let Some(result) = self.try_method_site_ic(code, ip) {
            return result;
        }
        // `Type.new(...)` on a class the ctor lane holds (`vm_ctor_site_front`).
        if let Some(result) = self.try_ctor_site_front(code, ip) {
            return result;
        }
        // `.VAR` of a readonly sigilless term bound to a value is that value
        // (`my \s = 5; s.VAR.^name` is `Int`); the term keeps no env marker
        // for the by-name `.VAR` path to find (ADR-17376).
        if let OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(slot),
            modifier_idx: None,
            ..
        } = code.ops[ip]
            && crate::vm::vm_value_helpers::const_str(code, name_idx) == "VAR"
            && (self.readonly_term_holds_value(code, slot)
                || self.given_topic_slot_holds_value(code, slot)
                || self.term_slot_has_no_container(code, slot))
            // An item is a Scalar around its list (`f($%h)`).
            && !self
                .stack
                .last()
                .is_some_and(crate::vm::vm_value_binding::bind_source_is_itemized_aggregate)
        {
            return Ok(());
        }
        // `$x.VAR` on a plain scalar (`vm_var_reflection_lane`).
        if let Some(result) = self.try_var_reflection_lane(code, ip) {
            return result;
        }
        // A built-in method with a row in the method table, on a plain
        // receiver: answered by the row, past the full path's probes
        // (`vm_method_site_lane`).
        if let Some(answer) = self.try_method_site_lane(code, ip) {
            // Debug builds re-run a pure row through the full path and
            // compare; an interpreter row has effects and is not re-run.
            #[cfg(debug_assertions)]
            if answer.pure {
                let full = self.in_method_call(|vm| vm.exec_call_method_mut_site_inner(code, ip));
                return self.check_method_site_lane(code, ip, answer, full);
            }
            return self.finish_method_site_lane(code, ip, answer);
        }
        // The Iterator protocol on a built-in iterator (`vm_iterator_site_lane`).
        if let Some(row) = self.try_iterator_site_lane(code, ip) {
            #[cfg(debug_assertions)]
            return self.check_iterator_site_lane(code, ip, row);
            #[cfg(not(debug_assertions))]
            if let Some(done) = self.run_iterator_site_lane(code, ip, row) {
                return done;
            }
        }
        // A method call, for `resolve_onlystar` (#10746).
        self.in_method_call(|vm| vm.exec_call_method_mut_site_inner(code, ip))
    }

    pub(super) fn exec_call_method_mut_site_inner(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        match &code.ops[ip] {
            OpCode::CallMethodMut {
                name_idx,
                arity,
                target_name_idx,
                target_slot,
                modifier_idx,
                quoted,
                arg_sources_idx,
                ..
            } => {
                // `$proxy.VAR` / `self.VAR` is the Proxy itself, whatever the
                // variable: nothing in front of that answer looks at a Proxy.
                if *arity == 0
                    && modifier_idx.is_none()
                    && code.const_sym(*name_idx) == crate::sym!("VAR")
                    && self.stack.last().is_some_and(Value::is_proxy_value)
                    && let Some(proxy) = self.stack.pop()
                {
                    self.stack
                        .push(Value::proxy_var_object(proxy, String::new()));
                    return Ok(());
                }
                let publication = if *arity == 0
                    && crate::vm::vm_value_helpers::const_str(code, *name_idx) == "VAR"
                {
                    self.publish_reflected_binding(code, *target_name_idx, *target_slot)
                } else {
                    None
                };
                // ADR-0072: `$ex.throw` on a named receiver is a resumable throw
                // site too, exactly as in `exec_call_method_site`: a CATCH up
                // the stack handles it INLINE, before the frames between unwind,
                // so a LEAVE of the routine owning the CATCH runs after it.
                let throw_base = self
                    .method_name_is_resumable_throw(code, *name_idx)
                    .then(|| self.stack.len().saturating_sub(*arity as usize + 1));
                // A native array's `sort`/`reverse`/... answers a native array.
                let retype_receiver = self.retype_receiver(code, *name_idx, *arity);
                let result = self.call_method_mut_site_around(
                    code,
                    ip,
                    *target_name_idx,
                    *target_slot,
                    |vm| {
                        vm.exec_call_method_mut_op(
                            code,
                            *name_idx,
                            *arity,
                            *target_name_idx,
                            *target_slot,
                            *modifier_idx,
                            *quoted,
                            *arg_sources_idx,
                        )
                    },
                );
                self.unpublish_reflected_binding(publication);
                if result.is_ok() {
                    self.retype_answer(code, *name_idx, retype_receiver);
                }
                match result {
                    Err(e) if throw_base.is_some() && !e.is_resume() => {
                        match self.try_catch_inline(e) {
                            Ok(v) => {
                                self.stack.truncate(throw_base.unwrap_or(0));
                                self.stack.push(v);
                                self.suspend_after_resumed_call(code, ip)
                            }
                            Err(e) => {
                                if self.resume_ip.is_none() {
                                    self.resume_ip = Some((
                                        crate::vm::vm_run_loop::resume_code_fp(code),
                                        ip + 1,
                                    ));
                                }
                                Err(e)
                            }
                        }
                    }
                    other => other,
                }
            }
            // The run-time-named spelling (`$var."$name"(...)`) shares every
            // step around the dispatch -- above all the rebound-receiver
            // writeback, without which a delegated `push` on an `is Array`
            // instance never reached the caller's slot (#9454).
            OpCode::CallMethodDynamicMut {
                arity,
                target_name_idx,
                target_slot,
                modifier_idx,
                quoted,
                arg_sources_idx,
            } => self.exec_call_method_dynamic_mut_op(
                code,
                ip,
                *arity,
                *target_name_idx,
                *target_slot,
                *modifier_idx,
                *quoted,
                *arg_sources_idx,
            ),
            _ => unreachable!("exec_call_method_mut_site on a non-CallMethodMut opcode"),
        }
    }

    /// Everything a mutating method call on a named receiver does around its
    /// dispatch `f`: see `exec_call_method_mut_site`.
    pub(super) fn call_method_mut_site_around(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        target_name_idx: u32,
        target_slot: Option<u32>,
        f: impl FnOnce(&mut Self) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        self.sync_source_line(code, ip);
        crate::alloc_scope_named!(_sc_cmm_pre, "op:CallMethodMut:pre");
        let pre = self.attr_container_op_prologue(code, target_name_idx, target_slot);
        // The receiver's env binding before the call, so the writeback below
        // can tell whether this method actually rebound it (see there).
        // Compared with `same_binding` -- O(1), and it never walks container
        // contents the way `PartialEq` would.
        // An aggregate attribute receiver has no env binding to compare: its
        // rebind is the slot's, which the epilogue stores (ADR-18356 D2).
        let receiver_before: Option<Option<Value>> =
            (!matches!(pre, super::vm_attr_aggregate_slot::AttrOpPre::Slot { .. })
                && !crate::vm::vm_value_helpers::const_str(code, target_name_idx).is_empty())
            .then(|| self.env().get_sym(code.const_sym(target_name_idx)).cloned());
        crate::alloc_scope_end!(_sc_cmm_pre);
        crate::alloc_scope_named!(_sc_cmm_disp, "op:CallMethodMut:dispatch");
        f(self).inspect_err(|e| self.record_call_resume_point(code, ip, e))?;
        // Slice F (env<->locals coherence): a mutating method updates the
        // receiver in env by name (`$s.push` on an `is Array`-backed instance
        // reassigns `env[$s]`; the ~15 `env_mut().insert(target, ..)` branches
        // in exec_call_method_mut_op) and relied on the reverse
        // `sync_locals_from_env` pull to refresh the caller's local slot. Write
        // the receiver through to its slot here so it stays coherent without
        // the pull. (`apply_pending_rw_writeback` mirrors the reverse pull's
        // HashEntryRef-skip invariant.)
        //
        // ONLY when the call actually REBOUND `env[receiver]`. This used to
        // fire after every method call on a named receiver, and
        // `apply_pending_rw_writeback` copies `env[name]` into the local slot
        // by name -- but a frame's env also carries every same-named binding it
        // inherited from its caller (the callee env is the flattened caller
        // plus its own writes; parameters live in slots, not in env). So on an
        // unchanged receiver it copied the CALLER's variable over the callee's
        // parameter. A self-recursive routine is exactly that shape:
        //
        //     sub f($tree, $d) { ... ; f($tree[1], $d + 1) }
        //
        // Every frame has a `tree`, so *any* method call on `$tree` in the
        // callee (`.defined`, `.gist`, even inside a `say`) silently reverted
        // `$tree` to the caller's node, the descent never reached a leaf, and
        // the recursion ran until the Rust stack gave out (roast
        // integration/99problems-51-to-60.t P57 -- a stack overflow that was
        // really an infinite recursion). Under the per-store env-write the same
        // unconditional pull also froze a hot `$io .= succ` loop on a stale
        // decl-seed `env[io]` once the chunk went native.
        //
        // A method that mutates the receiver in place through its `Gc` (rather
        // than rebinding the name) leaves the bits equal, and that is correct:
        // the slot already holds the very same `Gc`.
        crate::alloc_scope_end!(_sc_cmm_disp);
        crate::alloc_scope_named!(_sc_cmm_post, "op:CallMethodMut:post");
        if let Some(before) = receiver_before {
            let after = self.env().get_sym(code.const_sym(target_name_idx));
            let rebound = match (&before, after) {
                (Some(b), Some(a)) => !b.same_binding(a),
                (None, None) => false,
                _ => true,
            };
            if rebound {
                self.coherence.pending_rw_writeback_sources.push(
                    crate::vm::vm_value_helpers::const_str(code, target_name_idx).to_string(),
                );
            }
        }
        self.apply_pending_rw_writeback(code);
        self.drain_pending_local_updates_after_call(code);
        self.attr_container_op_epilogue(code, target_name_idx, pre);
        crate::alloc_scope_end!(_sc_cmm_post);
        Ok(())
    }

    /// `OpCode::Return`. `Ok(())` means a lexically rebound `&return` ran and
    /// pushed its result, so execution continues at the next opcode; otherwise
    /// the return signal (or the rebound call's error) is returned.
    pub(super) fn exec_return_site(&mut self, code: &CompiledCode) -> Result<(), RuntimeError> {
        let val = self.pop_return_value(code);
        // Check if &return has been lexically rebound; if so, call the rebound
        // function instead of performing a built-in return. Pre-interned
        // (`wk::rebound_return`) and gated on the process-global latch
        // (`env::return_rebound_possible`): this runs on every return, and with
        // no rebinding anywhere the lookup is a miss that walks every overlay
        // tier plus the global base (~2% of `bench-fib`).
        if crate::env::return_rebound_possible()
            && let Some(rebound) = self
                .env()
                .get_sym(crate::symbol::wk::rebound_return())
                .cloned()
            && matches!(
                rebound.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            )
        {
            let result = self.vm_call_on_value(rebound, vec![val], None)?;
            self.stack.push(result);
            return Ok(());
        }
        let mut err = RuntimeError::return_signal(val);
        // ADR-0037 Slice 4: an EVAL unit whose `context => $ctx` named a live
        // routine bakes that routine's id onto its own `CompiledCode`
        // (`compile_block_value_opts`); stamp it here so the signal unwinds
        // past any intervening routine boundary to the frame this id names,
        // instead of being caught by the first one it reaches.
        if let Some(target_id) = code.eval_context_target_callable_id {
            err.set_return_target(Some(crate::routine_frame::ExitTarget::innermost(target_id)));
        }
        Err(err)
    }

    /// `OpCode::JumpIfFalse` condition: pops the tested value and reports
    /// whether the jump is taken (falsy). Failures tested for truthiness (the
    /// `&&` operator) are marked handled, and with them the original below a
    /// dup, which is the same object. Any other Failure below is an operand of
    /// a surrounding operator (`$failure + ($x ?? 1 !! 2)`). An error the
    /// tested value's own `Bool` raised unwinds the statement.
    #[inline]
    pub(super) fn try_jump_if_false_taken(&mut self) -> Result<bool, RuntimeError> {
        Self::mark_failure_handled_on_stack(&mut self.stack);
        let mut val = self.stack.pop().unwrap();
        if val.names_container() {
            val = tested_operand(&val);
        }
        Ok(!self.eval_truthy_result(&val)?)
    }

    /// `OpCode::JumpIfTrue` condition: PEEKS the tested value (it stays on the
    /// stack on both paths -- `||`-style short-circuit); true when truthy. It
    /// raises as [`Self::try_jump_if_false_taken`] does.
    #[inline]
    pub(super) fn try_jump_if_true_taken(&mut self) -> Result<bool, RuntimeError> {
        Self::mark_failure_handled_on_stack(&mut self.stack);
        let val = tested_operand(self.stack.last().unwrap());
        self.eval_truthy_result(&val)
    }

    /// `OpCode::JumpIfNotNil` condition: PEEKS the tested value (kept on the
    /// stack on both paths -- `//`-style short-circuit); true when defined.
    /// A `Proxy` is tested through its FETCH, but stays the operand: rakudo's
    /// `//` returns its left side as is, container included (#19611).
    #[inline]
    pub(super) fn jump_if_not_nil_taken(&mut self) -> Result<bool, RuntimeError> {
        Self::mark_failure_handled_on_stack(&mut self.stack);
        let val = tested_operand(self.stack.last().unwrap());
        if val.is_proxy_value() {
            let mut fetched = self.auto_fetch_proxy(&val)?;
            Self::mark_failure_handled_on_stack(std::slice::from_mut(&mut fetched));
            return Ok(self.value_is_defined_dispatch(&fetched));
        }
        Ok(self.value_is_defined_dispatch(&val))
    }

    /// `OpCode::StateVarInitGuard` condition, keyed on the opcode's state key.
    /// Returns [`GUARD_RUN_INIT`] (not initialized yet: fall through and run
    /// the RHS initializer), [`GUARD_TO_INIT`] (initialized: the `NIL`
    /// placeholder `StateVarInit` discards is pushed, jump to that op) or,
    /// when `can_skip`, [`GUARD_PAST_INIT`]: the `StateVarInit` at
    /// `jump_to` would only unmark its slot (`lean_state_steady`), which is
    /// done here, so jump past it. One store probe then serves both ops
    /// (#7573).
    // Cost: O(1) (one hashed state-store probe).
    #[inline]
    pub(super) fn state_var_init_guard_step(
        &mut self,
        code: &CompiledCode,
        base_key: crate::symbol::Symbol,
        jump_to: usize,
        can_skip: bool,
    ) -> u32 {
        let scoped_key = self.state_store_key(code, base_key);
        let Some(stored) = self.lexicals.get_state_var(scoped_key) else {
            return GUARD_RUN_INIT;
        };
        if can_skip
            && let Some(OpCode::StateVarInit(slot, key)) = code.ops.get(jump_to)
            && *key == base_key
            && self.lean_state_steady(code, *slot as usize, stored)
        {
            let name_sym = crate::vm::vm_misc_scope::state_slot_name_sym(code, *slot as usize);
            self.lexicals.unmark_readonly_sym(name_sym);
            return GUARD_PAST_INIT;
        }
        self.stack.push(Value::NIL);
        GUARD_TO_INIT
    }
}

/// What a test of the `operand` of `//`, `||` or `&&` asks: the value in an
/// element's container, or the default of one that is not there (`is default`).
// Cost: O(1) for a value or a container; O(p) for a missing element, p = its path.
#[inline]
fn tested_operand(operand: &Value) -> Value {
    if !operand.names_container() {
        return operand.clone();
    }
    let mut value = operand.deref_clone().hash_entry_read();
    // A Failure in the container is tested as one that stands for itself.
    Interpreter::mark_failure_handled_on_stack(std::slice::from_mut(&mut value));
    value
}

/// [`Interpreter::state_var_init_guard_step`]: run the initializer.
pub(super) const GUARD_RUN_INIT: u32 = 0;
/// [`Interpreter::state_var_init_guard_step`]: jump to the `StateVarInit`.
pub(super) const GUARD_TO_INIT: u32 = 1;
/// [`Interpreter::state_var_init_guard_step`]: jump past the `StateVarInit`.
pub(super) const GUARD_PAST_INIT: u32 = 2;
