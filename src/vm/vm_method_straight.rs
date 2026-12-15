//! Running a straight-line role method on a mixin without a method frame.
//!
//! `CArray[num64]`'s `ASSIGN-POS` / `AT-POS` are `nqp::bindpos_n(self, $pos,
//! $value)`-sized bodies: local reads and `nqp::` ops, nothing else
//! ([`CompiledCode::ignores_role_context`]). Such a body has no use for the
//! method frame machinery -- the scoped env, the routine frame, the attribute
//! snapshot, the parameter binder -- so once the winner is known (and the
//! winner memo has already proved every parameter's built-in type constraint)
//! it is run here: `self` and the positional arguments go straight into the
//! locals, the ops run, the locals frame is popped (#16215).
//!
//! A body may also call a no-argument method on one of its parameters
//! (`nqp::unbox_n($value.Num)`, the `Any:D` candidate of the same
//! `ASSIGN-POS`) when the argument is an immutable core scalar and the method
//! is answered natively: such a call has no effect but its result, so the
//! lane evaluates it on entry and the op takes that result
//! ([`straight_line_receiver_calls`]).

use super::*;

/// Entries of `caches.class_straight_front` kept before it is cleared.
const CLASS_STRAIGHT_FRONT_CAP: usize = 1024;

impl Interpreter {
    /// Run `method_def` -- a role multi's winner, straight-line, key-decided --
    /// on `target` with `args`. `None` when the call is not of the shape this
    /// lane handles (nothing has been touched then); the caller takes the
    /// general method path.
    ///
    /// The lane handles a method whose compiled body only reads locals that
    /// are `self` or a plain positional parameter, over positional arguments
    /// that are neither pairs nor `Proxy`s, with no return type, no `is rw`,
    /// no defaults and no `Positional` or narrow native-integer parameter (those
    /// bind through a coercion the lane does not repeat; `int` / `int64` bind
    /// an `Int` argument as it is).
    // Cost: O(n + p), n = ops of the body, p = parameters; the body's ops dominate.
    pub(crate) fn run_straight_line_method(
        &mut self,
        method_def: &crate::runtime::MethodDef,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cc = method_def.compiled_code.as_deref()?;
        if method_def.delegation.is_some()
            || method_def.return_type.is_some()
            || method_def.deprecated_message.is_some()
            || method_def.has_capture()
            || method_def.is_rw
            || method_def.is_submethod
            || cc.may_observe_named_slurpy
            || cc.uses_dispatcher
            || cc.uses_callframe
            || !cc.state_locals.is_empty()
        {
            return None;
        }
        // The positional parameters, in order, against the arguments.
        let names = method_def.param_storage_names();
        let mut positional = 0usize;
        for (idx, pd) in method_def.param_defs.iter().enumerate() {
            if pd.is_invocant {
                continue;
            }
            if pd.slurpy && pd.name == "%_" {
                continue;
            }
            // An untyped sigilless parameter (`\value`, upstream NativeCall's
            // `TypedCArray.ASSIGN-POS`) binds its argument as it is; the
            // read-only mark the general binder leaves in the frame's env is
            // for a by-name reader or an assignment, neither of which a
            // straight-line body has.
            if pd.named
                || pd.slurpy
                || (pd.sigilless && pd.type_constraint.is_some())
                || pd.optional_marker
                || pd.default.is_some()
                || !pd.traits.is_empty()
                || pd.name.starts_with(['@', '%', '&', '!', '.'])
                || names.get(idx).is_none()
            {
                return None;
            }
            if let Some(tc) = pd.type_constraint.as_deref() {
                if tc.starts_with("Positional") {
                    return None;
                }
                if let Some(native) = self.native_int_binding_type(tc) {
                    // A 64-bit signed native binds an `Int` argument as it is;
                    // every other width wraps or range-checks it, which the
                    // lane does not repeat.
                    let plain = matches!(native, "int" | "int64")
                        && args
                            .get(positional)
                            .is_some_and(|a| matches!(a.unwrap_varref().view(), ValueView::Int(_)));
                    if !plain {
                        return None;
                    }
                }
            }
            positional += 1;
        }
        if args.len() != positional
            || args.iter().any(|a| {
                let a = a.unwrap_varref();
                a.is_any_pair_value() || a.is_proxy_value() || a.is_container_ref()
            })
        {
            return None;
        }
        // Every local is `self`, a bound parameter, or a frame fixture the body
        // cannot read (`ignores_role_context`, `may_observe_named_slurpy`).
        let invocant_name = method_def
            .param_defs
            .iter()
            .position(|pd| pd.is_invocant)
            .and_then(|idx| names.get(idx));
        let local_ok = |name: &str| {
            matches!(name, "self" | "__ANON_STATE#" | "?CLASS" | "?ROLE" | "%_")
                || invocant_name.is_some_and(|n| n.as_str() == name)
                || method_def
                    .param_defs
                    .iter()
                    .zip(names.iter())
                    .any(|(pd, n)| !pd.is_invocant && !pd.slurpy && n.as_str() == name)
        };
        if !cc.locals.iter().all(|name| local_ok(name.as_str())) {
            return None;
        }
        // The body's receiver calls, answered now (see the module doc). One
        // that is not answered natively leaves the call to the general path,
        // with nothing touched.
        let receiver_calls = straight_line_receiver_calls(cc)?;
        let mut call_results: Vec<Result<Value, RuntimeError>> =
            Vec::with_capacity(receiver_calls.len());
        for (slot, method_sym) in receiver_calls {
            let local = cc.locals.get(slot as usize)?.as_str();
            let mut arg = 0usize;
            let mut receiver = None;
            for (idx, (pd, n)) in method_def.param_defs.iter().zip(names.iter()).enumerate() {
                if pd.is_invocant || pd.slurpy {
                    continue;
                }
                if n.as_str() == local {
                    receiver = Some(self.itemize_method_param(method_def, idx, args[arg].clone()));
                    break;
                }
                arg += 1;
            }
            let receiver = receiver?.unwrap_varref().deref_container();
            if !self.receiver_call_is_native_and_pure(&receiver, method_sym) {
                return None;
            }
            call_results.push(self.try_env_pure_scalar_native_dispatch(
                "straight-line",
                &receiver,
                method_sym.as_str(),
                method_sym,
                &[],
                None,
                false,
            )?);
        }
        let no_receiver_calls = call_results.is_empty();
        let mut call_results = call_results.into_iter();

        if self.stack_check_due() {
            crate::grow_and_reenter!(self.run_straight_line_method(method_def, target, args));
            if let Err(e) = crate::vm::vm_stack_guard::check_now() {
                return Some(Err(e));
            }
        }
        if no_receiver_calls
            && let Some(outcome) =
                self.run_straight_line_frameless(method_def, cc, target, args, invocant_name)
        {
            super::vm_stats_method_lanes::record_straight_line_method();
            return Some(self.finalize_method_result_fast(cc, outcome, None, None, None));
        }
        let unit = self.unit_of_source_sym(cc.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let saved_stack_depth = self.stack.len();
        let caller_frame = self.locals.push_frame(cc.locals.len());
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        for (i, local) in cc.locals.iter().enumerate() {
            let name = local.as_str();
            let value = if matches!(name, "self" | "__ANON_STATE#" | "?CLASS" | "?ROLE" | "%_")
                || invocant_name.is_some_and(|n| n.as_str() == name)
            {
                target.clone()
            } else {
                // The n-th positional parameter takes the n-th argument.
                let mut arg = 0usize;
                let mut found = Value::NIL;
                for (idx, (pd, n)) in method_def.param_defs.iter().zip(names.iter()).enumerate() {
                    if pd.is_invocant || pd.slurpy {
                        continue;
                    }
                    if n.as_str() == name {
                        found = self.itemize_method_param(method_def, idx, args[arg].clone());
                        break;
                    }
                    arg += 1;
                }
                found
            };
            self.locals[i] = value;
        }

        let compiled_fns = method_def.compiled_fns.as_deref();
        let empty_fns = crate::opcode::CompiledFns::default();
        let compiled_fns = compiled_fns.unwrap_or(&empty_fns);
        let polls = crate::vm::vm_poll::DispatchPolls::enter(cc);
        let frame_caller_code = self.current_code;
        let mut ip = 0;
        let mut raised: Option<Result<Value, RuntimeError>> = None;
        while ip < cc.ops.len() {
            let step = if matches!(cc.ops[ip], OpCode::CallMethodMut { .. }) {
                // A receiver call: its receiver read is on the stack, its
                // result was computed on entry.
                self.stack.pop();
                self.pending_call_arg_source_slots.clear();
                self.set_pending_call_arg_sources(None);
                ip += 1;
                match call_results.next() {
                    Some(Ok(value)) => {
                        self.stack.push(value);
                        Ok(())
                    }
                    Some(Err(e)) => Err(e),
                    None => Err(RuntimeError::new(
                        "straight-line method: receiver call without a result",
                    )),
                }
            } else {
                self.exec_one_backedge_polled(cc, &mut ip, compiled_fns, polls)
            };
            if let Err(e) = step {
                raised = Some(if e.is_fail() && e.fail_target_callable_id().is_none() {
                    Ok(self.fail_error_to_failure_value(&e))
                } else {
                    Err(e)
                });
                break;
            }
        }
        self.current_code = frame_caller_code;
        let outcome = raised.unwrap_or_else(|| {
            Ok(if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            })
        });
        self.unwind_inline_given_scopes(entry_given_depth);
        self.stack.truncate(saved_stack_depth);
        self.locals.pop_frame(caller_frame);
        self.current_unit = saved_unit;
        super::vm_stats_method_lanes::record_straight_line_method();
        Some(self.finalize_method_result_fast(cc, outcome, None, None, None))
    }

    /// The value [`Self::run_straight_line_method`] puts in the local
    /// `name`: the target for `self` and the frame fixtures, the n-th
    /// argument (itemized as the binder would) for the n-th positional
    /// parameter, `Nil` otherwise.
    // Cost: O(p), p = parameters.
    fn straight_line_local_value(
        &mut self,
        method_def: &crate::runtime::MethodDef,
        invocant_name: Option<&String>,
        name: &str,
        target: &Value,
        args: &[Value],
    ) -> Value {
        if matches!(name, "self" | "__ANON_STATE#" | "?CLASS" | "?ROLE" | "%_")
            || invocant_name.is_some_and(|n| n.as_str() == name)
        {
            return target.clone();
        }
        let names = method_def.param_storage_names();
        let mut arg = 0usize;
        for (idx, (pd, n)) in method_def.param_defs.iter().zip(names.iter()).enumerate() {
            if pd.is_invocant || pd.slurpy {
                continue;
            }
            if n.as_str() == name {
                return self.itemize_method_param(method_def, idx, args[arg].clone());
            }
            arg += 1;
        }
        Value::NIL
    }

    /// [`Self::run_straight_line_method`]'s body run without a locals frame,
    /// for a body of nothing but local reads, `nqp::` ops and container
    /// derefs -- NativeCall's `CArray` `ASSIGN-POS` / `AT-POS`
    /// (`nqp::bindpos(self, nqp::unbox_i($pos), nqp::decont(value))`), run
    /// once per element access. Each local read pushes the value the lane
    /// would have stored in that local; each op runs as its opcode does. The
    /// frame, the unit switch and the op loop's polls have nothing to do for
    /// such a body: it reads no local by name, opens no scope and has no
    /// back edge. `None` (nothing touched) for any other body, or when a local
    /// it reads would not be a plain slot read (a container cell), which the
    /// general `GetLocal` handles.
    // Cost: O(n + p), n = ops of the body, p = parameters; the ops dominate.
    fn run_straight_line_frameless(
        &mut self,
        method_def: &crate::runtime::MethodDef,
        cc: &crate::opcode::CompiledCode,
        target: &Value,
        args: &[Value],
        invocant_name: Option<&String>,
    ) -> Option<Result<Value, RuntimeError>> {
        const MAX_LOCALS: usize = 8;
        if cc.locals.len() > MAX_LOCALS || cc.ops.len() > 16 {
            return None;
        }
        let mut read = [false; MAX_LOCALS];
        for op in &cc.ops {
            match op {
                OpCode::GetLocal(slot) => *read.get_mut(*slot as usize)? = true,
                OpCode::NqpOp { id, .. } if !Self::nqp_op_binds_lexical(*id) => {}
                OpCode::DerefContainer => {}
                _ => return None,
            }
        }
        let mut values: [Value; MAX_LOCALS] = std::array::from_fn(|_| Value::NIL);
        for (slot, name) in cc.locals.iter().enumerate() {
            if !read[slot] {
                continue;
            }
            let v = self.straight_line_local_value(method_def, invocant_name, name, target, args);
            if !v.is_plain_local_read() {
                return None;
            }
            values[slot] = v;
        }
        let unit = self.unit_of_source_sym(cc.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let saved_stack_depth = self.stack.len();
        let mut raised = None;
        for (ip, op) in cc.ops.iter().enumerate() {
            match op {
                OpCode::GetLocal(slot) => self.stack.push(values[*slot as usize].clone()),
                OpCode::NqpOp { id, arity } => {
                    self.sync_source_line(cc, ip);
                    if let Err(e) = self.exec_nqp_op(*id, *arity as usize) {
                        raised = Some(e);
                        break;
                    }
                }
                _ => {
                    let val = self.stack.pop().unwrap_or(Value::NIL);
                    self.stack.push(val.into_deref());
                }
            }
        }
        let outcome = match raised {
            Some(e) if e.is_fail() && e.fail_target_callable_id().is_none() => {
                Ok(self.fail_error_to_failure_value(&e))
            }
            Some(e) => Err(e),
            None => Ok(if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }),
        };
        self.stack.truncate(saved_stack_depth);
        self.current_unit = saved_unit;
        Some(outcome)
    }

    /// The straight-line lane for a call whose caller has already decided
    /// that `method` is a user method of `target`'s class -- the subscript
    /// assignment that hands `@c[$i] = v` to the class's own `ASSIGN-POS`.
    /// The class's winner for these arguments runs here when it is a
    /// straight-line multi of a type-cacheable candidate set that no
    /// built-in candidate of the name outranks, ahead of the by-name probes
    /// of the general method funnel, none of which takes a call a user class
    /// declares. The verdict is a function of the class, the method, the
    /// receiver's definedness and the arguments' type keys, so it is
    /// memoized under them until the registry is next written. `None`
    /// leaves the call untouched for the general path.
    // Cost: O(a) for a memoized verdict, a = arguments, plus the lane's
    // call; the first call per key resolves and ranks the candidates.
    pub(crate) fn try_class_straight_line_method(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if self.pending_raw_invocant.is_some() || self.has_any_wrap_chains() {
            return None;
        }
        let arg_keys = self.multi_arg_type_keys_with_named(args)?;
        let defined = crate::runtime::types::value_is_concrete(target);
        let key = (class_name, method_sym, defined, arg_keys);
        let generation = self.registry_write_generation();
        let def = match self.caches.class_straight_front.get(&key) {
            Some((stamp, def)) if *stamp == generation => def.clone(),
            _ => {
                let def = self.class_straight_line_winner(class_name, method_sym, target, args);
                let memo = &mut self.caches.class_straight_front;
                if memo.len() >= CLASS_STRAIGHT_FRONT_CAP {
                    memo.clear();
                }
                memo.insert(key, (generation, def.clone()));
                def
            }
        }?;
        self.run_straight_line_method(&def, target, args)
    }

    /// The winner [`Self::try_class_straight_line_method`] runs, decided
    /// afresh: `None` unless the class's winner for `args` is a straight-line
    /// multi of a type-cacheable candidate set that no built-in candidate of
    /// the name outranks.
    // Cost: one method resolution plus the built-in candidate ranking.
    fn class_straight_line_winner(
        &mut self,
        class_sym: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        target: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<crate::runtime::MethodDef>> {
        let cn = class_sym.as_str();
        let method = method_sym.as_str();
        let (_, def) = self
            .resolve_method_cached(cn, method, class_sym, method_sym, args, target)
            .ok()??;
        let straight = !self.dispatch.dispatch_ambiguous
            && def.is_multi
            && def.compiled_code.as_deref().is_some_and(straight_line_body)
            && self.multi_dispatch_type_cacheable(class_sym, method_sym, cn, method)
            && !self
                .builtin_candidate_outranks_user(target, cn, method, args)
                .unwrap_or(true);
        straight.then_some(def)
    }

    /// Whether a no-argument call of `method_sym` on `receiver` is answered
    /// by [`Self::try_env_pure_scalar_native_dispatch`] with no effect but its
    /// result: an immutable core scalar receiver, and none of the things the
    /// `CallMethodMut` early lane refuses -- a wrapped method name, a name
    /// with a dedicated branch ahead of the native probe, a user
    /// `^find_method`, an augmented core method.
    // Cost: O(1) plus the memoized user-override probe.
    fn receiver_call_is_native_and_pure(
        &mut self,
        receiver: &Value,
        method_sym: crate::symbol::Symbol,
    ) -> bool {
        let method = method_sym.as_str();
        Self::is_pure_scalar_receiver(receiver)
            && !self.accessor_ref().get()
            && !self.registry().method_name_ever_wrapped(method)
            && !Self::scalar_early_lane_skips(method)
            && !Self::dispatch_branches_before_native_probe(method)
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.native_lever_a_user_override_sym(receiver, method_sym)
    }
}

/// Whether `cc` is a body the straight-line lane can run: one that
/// [`CompiledCode::ignores_role_context`], or one that also makes
/// [`straight_line_receiver_calls`].
// Cost: O(n), n = ops of the chunk.
pub(crate) fn straight_line_body(cc: &crate::opcode::CompiledCode) -> bool {
    cc.ignores_role_context() || straight_line_receiver_calls(cc).is_some()
}

/// The no-argument method calls a straight-line body makes on its locals, in
/// op order, as (local slot, method name): `Some(vec![])` for a body of local
/// reads and `nqp::` ops alone, `None` when an op is neither those nor such a
/// call (a modifier, an argument or a quoted name). Whether the receiver local
/// is a parameter is the lane's call to decide, per call.
// Cost: O(n), n = ops of the chunk.
pub(crate) fn straight_line_receiver_calls(
    cc: &crate::opcode::CompiledCode,
) -> Option<Vec<(u32, crate::symbol::Symbol)>> {
    if !cc.closure_compiled_codes.is_empty() {
        return None;
    }
    let mut calls = Vec::new();
    for op in &cc.ops {
        match op {
            OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                target_slot: Some(slot),
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
                named_spec_idx: None,
                ..
            } => {
                calls.push((*slot, cc.const_sym(*name_idx)));
            }
            op if cc.op_ignores_role_context(op) => {}
            _ => return None,
        }
    }
    Some(calls)
}
