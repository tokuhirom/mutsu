use super::vm_call_method_ops::MethodName;
use super::*;
use crate::symbol::Symbol;
use crate::value::types::is_stash_class_name;

impl Interpreter {
    /// A push-family call on a variable bound to a MISSING hash entry
    /// (`my $t := %h<a>; $t.push: {}`, or the dynamic `$*t := $*t<a>`) is a
    /// write THROUGH its binding: a shared cell holding the new Array is
    /// installed at the entry and the variable is rebound to it, so it reads
    /// as the new Array afterwards (a plain write would leave the deferred
    /// token reading `Any`, see `hash_entry_read`). Returns the Array the call
    /// should run on, or `None` when `name` holds no deferred entry token.
    // Cost: O(1) plus the entry lookup and, when it is missing, that of
    // `vivify_typed_levels`.
    fn vivify_bound_entry_variable(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        let local_slot = self.resolve_local_slot(code, slot, name);
        let token = match local_slot {
            Some(slot) => Some(self.locals[slot].clone()),
            None => self.env().get(name).cloned(),
        };
        let Some(token) = token else {
            return Ok(None);
        };
        // A dynamic variable's slot is a shared cell around the binding.
        let token = match token.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            _ => token,
        };
        if !matches!(token.view(), ValueView::HashEntryRef { .. }) {
            return Ok(None);
        }
        let mut held = token.clone();
        let missing = {
            let current = token.hash_entry_read();
            current.is_nil() || matches!(current.view(), ValueView::Package(_))
        };
        if missing
            && token.hash_entry_locate().and_then(|t| t.peek()).is_none()
            && let Some(terminal) = {
                self.vivify_typed_levels(&token, Some(true))?;
                self.entry_terminal(&token)?
            }
        {
            // An element type that says which Array to make has it in place.
            let array = terminal.peek().unwrap_or_else(|| {
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(Vec::new())),
                    crate::value::ArrayKind::ItemArray,
                )
            });
            let cell = array.into_container_ref();
            terminal.insert(cell.clone());
            match local_slot {
                Some(slot) => self.locals[slot] = cell.clone(),
                // A dynamic variable's cell stays the binding's identity:
                // its content becomes the new Array (shared storage).
                None => {
                    let shared = self.env().get(name).cloned();
                    match shared {
                        Some(var) if var.assign_into_container(cell.deref_container()) => {}
                        _ => self.set_env_with_main_alias(name, cell.clone()),
                    }
                }
            }
            held = cell;
        }
        Ok(Some(if held.is_container_ref() {
            held.deref_container()
        } else {
            held
        }))
    }

    /// Take the run-time method name out of a dynamic call's operands
    /// (`[.., target, name, args...]` becomes `[.., target, args...]`) and
    /// decide how it dispatches. `None` means the name is a Callable to invoke
    /// with the target as its first argument (`$obj.$code(...)`,
    /// `$obj."&f"`-style Sub values); the value is then returned in `Err`.
    ///
    /// Cost: O(a), a = arguments (the name slot is removed from under them).
    pub(super) fn take_dynamic_method_name(
        &mut self,
        arity: usize,
        quoted: bool,
        opcode: &str,
    ) -> Result<Result<String, Value>, RuntimeError> {
        let Some(name_pos) = self.stack.len().checked_sub(arity + 1).filter(|&p| p >= 1) else {
            return Err(RuntimeError::new(format!(
                "Interpreter stack underflow in {opcode}"
            )));
        };
        let name_val = self.stack.remove(name_pos);
        // An unquoted `$obj.$x` / `$obj.&(X)` invokes `X` on `$obj`. A type
        // object is invoked too: `$list.&(Array[Int])` is the coercion
        // `Array[Int]($list)`, as in rakudo, not a method named `Array[Int]`.
        let is_callable = !quoted
            || matches!(
                name_val.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            );
        Ok(if is_callable {
            Err(name_val)
        } else {
            Ok(dynamic_method_name(&name_val))
        })
    }

    /// `$obj.$code(args)` / `$obj.&code(args)`: call `callable` with the
    /// receiver as its first positional argument. Stack: `[.., target,
    /// args...]`. The `.+`/`.*` modifiers wrap the single result in an Array.
    pub(super) fn exec_dynamic_callable_method(
        &mut self,
        code: &CompiledCode,
        callable: Value,
        arity: usize,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_method_dispatch();
        // Read before anything below can make another call.
        let bare_slurpy = self.dispatch.call_site_bare_args;
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the `|EXPR` positions.
        let (args, _arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            None,
        );
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in dynamic method call target")
        })?;
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.push(invocant_as_positional(target));
        call_args.extend(args);
        let site = super::vm_closure_dispatch::TopicArgSite {
            written_call: true,
            value_decides: true,
            bare_slurpy,
            ..Default::default()
        };
        self.dispatch.call_site_bare_args = bare_slurpy;
        let hidden = self.dispatch.enter_method_call();
        let natives = self.native_call_args(code, arg_sources_idx, 1);
        let tells_natives = natives.is_some();
        if tells_natives {
            self.dispatch.call_arg_sources = natives;
        }
        let result = self.vm_call_on_value_at(callable, call_args, None, site);
        if tells_natives {
            self.dispatch.call_arg_sources = None;
        }
        self.dispatch.leave_method_call(hidden);
        let result = result?;
        match modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx)) {
            Some("+") | Some("*") => self.stack.push(Value::array(vec![result])),
            _ => self.stack.push(result),
        }
        Ok(())
    }

    /// `OpCode::CallMethodDynamic` (`$obj."$name"(...)`, `$obj.$code(...)`).
    /// Owns only the name resolution: a Callable is invoked on the receiver,
    /// and a method name dispatches through the `CallMethod` body with the
    /// run-time spelling, so the two forms cannot drift (#9454). A run-time
    /// name is never a compile-time macro, so it dispatches as a quoted name
    /// (`$obj."$m"()` with `$m = "WHAT"` calls a user `WHAT` method, as
    /// `$obj."WHAT"()` does).
    pub(super) fn exec_call_method_dynamic_op(
        &mut self,
        code: &CompiledCode,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        match self.take_dynamic_method_name(arity as usize, quoted, "CallMethodDynamic")? {
            Err(callable) => {
                // A code-object "name" is not an accessor read: drop any
                // accessor-ref request so it cannot leak to a later dispatch.
                self.accessor_ref().set(false);
                self.exec_dynamic_callable_method(
                    code,
                    callable,
                    arity as usize,
                    modifier_idx,
                    arg_sources_idx,
                )
            }
            Ok(method) => self.exec_call_method_named_op(
                code,
                MethodName::dynamic(&method),
                arity,
                modifier_idx,
                arg_sources_idx,
            ),
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_method_mut_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        target_name_idx: u32,
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_call_method_mut_named_op(
            code,
            MethodName::from_const(code, name_idx, quoted),
            arity,
            target_name_idx,
            target_slot,
            modifier_idx,
            arg_sources_idx,
        )
    }

    /// The `CallMethodMut` body for an already-resolved method name (see
    /// `exec_call_method_named_op`; `CallMethodDynamicMut` owns only the name
    /// resolution). Stack: `[.., target, args...]`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_method_mut_named_op(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        target_name_idx: u32,
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let modifier_idx = self.maybe_call_as_plain(code, name.sym, arity, modifier_idx);
        // `@outer.push($v)` on a plain Array receiver: an in-place append
        // (`vm_call_method_mut_push_lane.rs`). Scoped like this function's own
        // exit: nothing below ran, so nothing pending was set.
        if target_slot.is_none()
            && modifier_idx.is_none()
            && arity == 1
            && !name.quoted
            && name.raw == "push"
            && self.try_stack_receiver_array_push(code.const_sym(target_name_idx))
        {
            return Ok(());
        }
        // `@a.push($x, $y)`, `@a.append(@b)` and the like
        // (`vm_array_grow_lane.rs`), likewise.
        if modifier_idx.is_none()
            && arity > 0
            && !name.quoted
            && crate::sym_in!(name.sym, "push" | "append" | "unshift" | "prepend")
            && self.try_stack_receiver_array_grow(
                code,
                name.sym,
                arity,
                code.const_sym(target_name_idx),
                arg_sources_idx,
            )
        {
            return Ok(());
        }
        // A Range with a user-object endpoint answers through its elements,
        // and no Range method writes its receiver back: run the call as
        // `CallMethod` does (`$r.list` / `$r.elems` on a variable, #22966).
        if modifier_idx.is_none()
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
            && Self::is_object_endpoint_range(&self.stack[receiver_idx].deref_container())
        {
            self.stack[receiver_idx] = self.stack[receiver_idx].deref_container();
            return self.exec_call_method_named_op(code, name, arity, None, arg_sources_idx);
        }
        let name = self.perl_as_raku_name(name, modifier_idx, arity);
        let quoted = name.quoted;
        // `$c.elems` on a `CArray` (ADR-22471 amendment 2, D7): ahead of the
        // instance front, whose plain-method lane would run the method frame.
        if let Some(result) =
            self.try_carray_elems_site(name.sym, arity, modifier_idx.is_some(), quoted)
        {
            return result;
        }
        // An ordinary instance receiver whose call the accessor or plain-method
        // lane answers skips the probes below (`vm_instance_method_front`).
        let front = self.try_instance_method_front(
            code,
            &name,
            arity,
            target_name_idx,
            modifier_idx,
            arg_sources_idx,
        );
        let instance_front_missed = match front {
            super::vm_instance_method_front::InstanceFront::Done(result) => {
                // The bookkeeping this function's own exit does.
                self.dispatch.set_pending_call_arg_sources(None);
                self.dispatch.call_arg_source_slots.clear();
                self.caches.ctor_lane_candidate = None;
                return result;
            }
            super::vm_instance_method_front::InstanceFront::Missed => true,
            super::vm_instance_method_front::InstanceFront::NotTried => false,
        };
        // A parameterized role receiver whose call was re-dispatched to its
        // pun before goes to the pun directly (`parametric_role_pun_memo`).
        if modifier_idx.is_none()
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.pun_memoized_parametric_receiver(receiver_idx, name.sym);
            self.pun_memoized_role_receiver(receiver_idx, name.sym);
            self.current_routine_receiver(receiver_idx);
        } else if let Some(idx) = modifier_idx
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.current_modified_call_receiver(code, idx, receiver_idx);
        }
        // A raw `VMArray`/`VMHash` receiver has no methods (ADR-12666).
        if let Some(target_idx) = self.stack.len().checked_sub(arity as usize + 1)
            && crate::runtime::boot_collection::is_boot_collection_invocant(&self.stack[target_idx])
        {
            let method = crate::vm::vm_call_helpers::rewrite_method_name_cow(
                name.raw,
                modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx)),
            );
            if let Some(result) = crate::runtime::boot_collection::vm_collection_method(
                &self.stack[target_idx],
                &method,
            ) {
                self.stack.truncate(target_idx);
                self.stack.push(result?);
                return Ok(());
            }
            if self.stack[target_idx].is_iteration_buffer_view() {
                let target = self.stack[target_idx].clone();
                let args: Vec<Value> = self.stack[target_idx + 1..].to_vec();
                if let Some(result) = self.iteration_buffer_view_method(&target, &method, &args) {
                    self.stack.truncate(target_idx);
                    self.stack.push(result?);
                    return Ok(());
                }
            }
        }
        // Whether the receiver is `Nil`, read before the impl consumes the
        // operands (the stack is `[.., target, args...]` here, so the target is
        // `arity` slots below the top). Used for the Nil-absorb fallback below.
        let receiver_is_nil = self
            .stack
            .len()
            .checked_sub(arity as usize + 1)
            .and_then(|i| self.stack.get(i))
            .is_some_and(Value::is_nil);
        let result = self.exec_call_method_mut_op_impl(
            code,
            name,
            arity,
            target_name_idx,
            target_slot,
            modifier_idx,
            quoted,
            arg_sources_idx,
            instance_front_missed,
        );
        // Nil absorbs a method it does not define (raku's `Nil.FALLBACK`), the
        // same verdict the scalar `CallMethod` opcode and the hyper path reach.
        // This opcode -- a method call on a *named* receiver -- never applied
        // it, so `$?DISTRIBUTION.meta<ver>` outside a distribution died with
        // "No such method 'meta'" where raku answers Nil.
        //
        // Applied only *after* normal dispatch fails to find the method, not as
        // a pre-dispatch shortcut: `Nil` really does define control-flow and
        // introspection methods (`&?BLOCK.leave` on a Nil block, the exception
        // accessors), and short-circuiting those to Nil silently skipped them
        // (S04-statements/leave.t, S32-exceptions/misc.t). Falling back on the
        // not-found error is what `FALLBACK` means. `is_nil` is strictly `Nil`,
        // so an uninitialised `Any` receiver still errors as before.
        let result = match result {
            Err(e)
                if receiver_is_nil && crate::vm::vm_call_helpers::is_method_not_found_error(&e) =>
            {
                self.stack.push(Value::NIL);
                Ok(())
            }
            // `$x.item` is the container `$x`, whose default is Nil.
            Ok(())
                if receiver_is_nil
                    && name.raw == "item"
                    && self
                        .var_default(code.const_sym(target_name_idx).as_str())
                        .is_some_and(Value::is_nil) =>
            {
                if let Some(answer) = self.stack.last_mut() {
                    *answer = Value::NIL;
                }
                Ok(())
            }
            other => other,
        };
        // The pending arg-source names/slots are scoped to THIS dispatch: a
        // callee signature bind consumes them, but a native/builtin dispatch
        // never binds and would leave them behind. A later bind with no
        // interleaving call opcode (e.g. the next chunk call of a Rust-driven
        // `.map` loop) would then re-resolve its sigilless params from the
        // leftover names against stale env keys (S32-hash/multislice-6e.t:
        // `-> \k, \v { Pair.new(k,v) }` repeated the first chunk). Clear on
        // every exit, mirroring the CallFunc/CallOnCodeVar set-then-clear pair.
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        // The constructor-lane candidate is scoped to this dispatch too: one a
        // probe claimed must not be installed by a later, unrelated arrival at
        // the native constructor.
        self.caches.ctor_lane_candidate = None;
        result
    }

    #[allow(clippy::too_many_arguments)]
    fn exec_call_method_mut_op_impl(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        target_name_idx: u32,
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
        instance_front_missed: bool,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_method_dispatch();
        // A recorded argument-less `.?name` miss (#17987).
        if self.try_maybe_call_miss_lane(code, name.sym, arity, modifier_idx) {
            return Ok(());
        }
        // `$buf.push($n)` / `$buf.pop` (`vm_buf_lane`).
        if modifier_idx.is_none()
            && !quoted
            && let Some(answer) = self.try_buffer_edit_lane(name.sym, arity)
        {
            self.stack.push(answer);
            return Ok(());
        }
        // A bare-word call of a routine imported at run time (`errno.symbol`
        // for an `is raw` sub returning a `Proxy`): the receiver is the
        // routine's result, not a variable, so a read of it FETCHes exactly as
        // `CallMethod` does for a `CallFunc` receiver (#16556).
        if target_slot.is_none()
            && let Some(target_idx) = self.stack.len().checked_sub(arity as usize + 1)
            && let ValueView::Proxy {
                subclass: None,
                decontainerized: false,
                ..
            } = self.stack[target_idx].deref_container().view()
            && !vm_receiver_classify::answers_without_fetch(name.raw)
        {
            let proxy = self.stack[target_idx].deref_container();
            self.stack[target_idx] = self.auto_fetch_proxy(&proxy)?;
        }
        // `@a.map(&f)` on a plain Array (`vm_map_rw_lane`).
        if let Some(result) =
            self.try_map_rw_lane(code, name.raw, arity, target_name_idx, modifier_idx, quoted)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `self.A::m(...)` replaying its recorded resolution
        // (`vm_qualified_method_lane`).
        if let Some(result) =
            self.try_qualified_method_lane(code, name, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `$p.key` / `$p.value` on a plain Pair (`vm_pair_accessor_lane`).
        if let Some(result) = self.try_pair_accessor_lane(
            code,
            name.sym,
            arity,
            target_name_idx,
            modifier_idx,
            quoted,
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        // `.list` on a lazy Match or a plain List / Array (`vm_list_self_lane`).
        if let Some(result) = self.try_list_self_lane(
            name.sym,
            arity,
            modifier_idx,
            quoted,
            crate::vm::vm_value_helpers::const_str(code, target_name_idx),
        ) {
            self.stack.push(result);
            return Ok(());
        }
        // `.Str` on a plain Str / Int (`vm_str_coercion_lane`).
        if let Some(result) = self.try_str_coercion_lane(
            name.sym,
            arity,
            modifier_idx,
            quoted,
            Some(crate::vm::vm_value_helpers::const_str(
                code,
                target_name_idx,
            )),
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        // The lanes for `Mu` methods and metamethods (`try_mu_method_lanes`).
        if let Some(result) =
            self.try_mu_method_lanes(code, name, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // ADR-0121 D3: a generated accessor already resolved to a slot of the
        // receiver's layout reads it before the probe chain runs (see
        // `vm_accessor_lane`).
        if arity == 0
            && !instance_front_missed
            && modifier_idx.is_none()
            && !self.accessor_ref().get()
            && !self
                .stack
                .last()
                .is_some_and(|target| self.types.find_method_for(target))
            && let Some(val) = self.try_accessor_lane(name.sym)
        {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "accessor");
            self.stack.pop();
            self.stack.push(val);
            return Ok(());
        }
        // `$_.EVAL` on a plain string goes straight to `EVAL` (#22586); the
        // probes between here and the general entry all decline it.
        if name.sym == crate::sym!("EVAL")
            && arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && let Some(target) = self.stack.last()
            && target.is_str_value()
        {
            let target = target.clone();
            if let Some(result) = self.try_str_eval_method(&target, name.sym, &[]) {
                crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "str-eval");
                self.dispatch.call_arg_source_slots.clear();
                self.dispatch.set_pending_call_arg_sources(None);
                self.stack.pop();
                self.stack.push(result?);
                return Ok(());
            }
        }
        // A no-argument pure native method on an immutable scalar receiver
        // (`$chunk.chars`, `$s.defined`, `$n.Int`): the gate further down
        // (`try_env_pure_mut_dispatch`) answers exactly this shape, and every
        // branch between here and there is keyed on an argument, a modifier, a
        // `^find_method` override, a method name the gate itself refuses or
        // `scalar_early_lane_skips` lists, or a receiver kind (`Instance`,
        // `Package`, a lazy list, a Seq, a container view, ...) that a plain
        // `Str`/`Int`/`Num`/`Bool` is not. So the same verdict is reached here,
        // without the ~700 lines of probes in between, which cost more than
        // the native method itself (#9494: ~100 such calls per parsed CSV row).
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && !self.types.registry().method_name_ever_wrapped(name.raw)
            && !scalar_early_lane_skips(name.raw)
            && let Some(target) = self.stack.last()
            && crate::vm::vm_call_method_mut_prenative::is_pure_scalar_receiver(target)
        {
            let target = target.clone();
            if let Some(result) = self.try_env_pure_scalar_native_dispatch(
                "callmethodmut",
                &target,
                name.raw,
                name.sym,
                &[],
                None,
                false,
            ) {
                // The bookkeeping the full path's argument decode performs for
                // a call without argument sources.
                self.dispatch.call_arg_source_slots.clear();
                self.dispatch.set_pending_call_arg_sources(None);
                self.stack.pop();
                self.stack.push(result?);
                return Ok(());
            }
        }
        // `%h.values` / `.kv` / `.pairs` on a plain hash or array variable: the
        // element-container producer below, without the receiver probes in
        // between (`vm_collection_view_lane`).
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && let Some(result) = self.try_collection_view_lane(name)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `Pair.new(k, v)` on the built-in `Pair` (`vm_pair_new_lane`).
        if let Some(result) =
            self.try_pair_new_lane(code, name.sym, arity, modifier_idx.is_some(), quoted, true)
        {
            return result;
        }
        // `.elems` / `.end` on an array (`$i < @ch.elems` in a C-style loop
        // condition), or `.head` / `.tail` (`@!stack.tail`): the same native
        // answer the general path's probe gives,
        // without the receiver probes in between. See `try_array_count_lane`.
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && let Some(result) = self.try_array_count_lane(name.raw, name.sym)
        {
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
            self.stack.pop();
            self.stack.push(result?);
            return Ok(());
        }
        if arity == 0
            && modifier_idx.is_none()
            && !quoted
            && arg_sources_idx.is_none()
            && !self.accessor_ref().get()
            && let Some(result) = self.try_mop_reflection_lane(name.raw)
        {
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
            self.stack.pop();
            self.stack.push(result?);
            return Ok(());
        }
        // ADR-0121 D3: the ctor lane's early form for `Class.new(named...)`
        // (`vm_ctor_early_lane`).
        if let Some(result) = self.try_ctor_early_lane(
            code,
            name.sym,
            arity as usize,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // A class's own `method new(*%_)` (`vm_user_new_lane`).
        if let Some(result) = self.try_user_new_early_lane(
            code,
            crate::vm::vm_value_helpers::const_str(code, target_name_idx),
            name.sym,
            arity as usize,
            modifier_idx.is_none() && !quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // Its `bless` twin (`vm_bless_lane`).
        if let Some(result) = self.try_bless_early_lane(
            code,
            name.sym,
            arity as usize,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // #8880: the plain-method lane's early form for a call on an
        // ordinary object (`try_plain_method_early_lane`).
        if modifier_idx.is_none()
            && !instance_front_missed
            && let Some(result) = self.try_plain_method_early_lane(
                code,
                crate::vm::vm_value_helpers::const_str(code, target_name_idx),
                name,
                arity as usize,
                arg_sources_idx,
            )
        {
            return result;
        }
        // Consume (and unconditionally clear) the accessor-ref marker: it is
        // emitted immediately before this opcode and scoped to this one dispatch.
        let want_ref = self.accessor_ref().take();
        crate::alloc_scope_named!(_sc_cmm_dec, "cmm:decode-sources");
        let decoded_sources = self.decode_arg_sources_shared(code, arg_sources_idx);
        crate::alloc_scope_end!(_sc_cmm_dec);
        crate::alloc_scope_named!(_sc_cmm_names, "cmm:names");
        let method_raw = name.raw;
        let target_name: &str = crate::vm::vm_value_helpers::const_str(code, target_name_idx);
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        // `rewrite_method_name` allocated a fresh `String` for the method name on
        // EVERY method call, even the overwhelmingly common no-modifier case where
        // the name is already a `&str` in the constant pool. The `_cow` variant
        // (already used by the sibling call paths) borrows it instead; only `.^`/`.!`
        // still allocate. Together with `target_name` below this was 2.0 of the
        // ~12.6 allocations `benchmarks/bench-ctor.raku` spends per method call
        // outside the fast-path scopes (#7561).
        // The unrewritten name comes from the per-chunk constant-symbol table;
        // a `.!`/`.^` spelling is remembered per name, so no call pays a
        // `format!` or a re-intern.
        let method_sym = crate::vm::vm_call_helpers::modified_method_sym(modifier, name.sym);
        let method: &str = if modifier.is_some() {
            method_sym.as_str()
        } else {
            method_raw
        };
        crate::alloc_scope_end!(_sc_cmm_names);
        crate::alloc_scope_named!(_sc_cmm_args, "cmm:args");
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in CallMethodMut",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // A tag probe: `view()` of a lazy Match argument would materialize it.
        let has_varref = raw_args.iter().any(Value::is_varref);
        // ADR-0054 S3: spread only the positions the caller wrote as `|EXPR`
        // -- decided by call-site syntax, not by a value merely evaluating to
        // a Slip (`.method(@a.Slip)` stays one argument).
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax_shared(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let mut args = crate::vm::vm_call_helpers::hllize_call_args(args);
        // The callee reads the same names this op keeps using below: share
        // one allocation rather than cloning the vector and every name in it.
        self.dispatch
            .set_pending_call_arg_sources_shared(arg_sources.clone());
        self.note_native_method_args(&name, arity);
        self.seat_special_arguments(name.sym, &mut args);
        // Elements appended to a NATIVE integer array store through the native
        // slot, so each one wraps to the element width exactly as an assignment
        // does (`my uint8 @e; @e.push(1, 300, 2)` stores 1, 44, 2). Done here,
        // before the several push/append dispatch branches below, so every one
        // of them sees already-wrapped values.
        let args = if crate::builtins::method_table::appends_elements(method) && !args.is_empty() {
            // A scalar-held container (`my $a := array[uint8].new`) keeps its
            // live value, element-type metadata included, in its local slot only;
            // `native_int_element_constraint` reads the slot of a declared local.
            self.wrap_native_int_items(self.store_decl(code, target_slot, false), target_name, args)
        } else {
            args
        };
        // ADR-0040's store boundary, Proxy half — see
        // `Interpreter::fetch_proxy_mutator_args`.
        let mut args = self.fetch_proxy_mutator_args(method, args)?;
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in CallMethodMut target".to_string())
        })?;
        let target = self
            .types
            .mixin_lazy_inner(&target, method)
            .unwrap_or(target);
        self.prepare_attribute_set_value_arg(code, &target, method_sym, &mut args);
        // A plain gather argument of a built-in method is read the way
        // Rakudo's method reads it (ADR-11678 §8.3).
        let mut args = self.method_gather_args(&target, method, args)?;
        self.coerce_assoc_key_arg(&target, method, &mut args)?;
        // A deferred hash-entry token held by a variable that keeps the
        // container on purpose (the `with`/`without` topic temp over an rw
        // routine's result, `without f() { ... }` where `f` is
        // `sub f is rw { %h<absent><key> }`) reads as the entry's current value
        // -- `Any` while the key does not exist -- as it does on the
        // `CallMethod` path. `.VAR` is the one method that wants the token.
        // The variable read decontainerizes the token, so a push-family call
        // on a variable bound to a MISSING entry (`my $e := f('x'); $e.push: 5`
        // with `sub f($k) is rw { %h{$k} }`) reads the slot's token itself to
        // autovivify the entry (`hash_entry_invocant`).
        let target = if crate::builtins::method_table::appends_elements(method)
            && !target_name.is_empty()
            && let Some(held) = self.vivify_bound_entry_variable(code, target_slot, target_name)?
        {
            held
        } else if target.is_package_value()
            && modifier.is_none()
            && let Some(answer) = self.hash_type_object_append(&target, method, &args)
        {
            self.stack.push(answer?);
            return Ok(());
        } else if target.is_package_value()
            && crate::builtins::method_table::appends_elements(method)
            && !target_name.is_empty()
        {
            self.vivify_append_receiver(code, target_name_idx, target)?
        } else {
            target
        };
        let target = if !vm_receiver_classify::reflects_container(method)
            && matches!(target.view(), ValueView::HashEntryRef { .. })
        {
            self.missing_entry_invocant(method, &target)?
        } else {
            target
        };
        // A user `method ^find_method` answers every call on its type
        // (`find_method_intercept`). `.+`/`.*` keep the candidate walk.
        // A raw invocant (`multi method handler(Object::Trampoline:D \SELF:
        // |args)`) receives the named receiver's container, as on the
        // ordinary dispatch below.
        if matches!(modifier, None | Some("?"))
            && let Some(found) = self.user_find_method_lookup(&target, method)
        {
            let found = found?;
            let armed = self.arm_raw_invocant_for_found_method(code, target_name, &target, &found);
            let result = self.invoke_user_found_method(found, &target, &args);
            self.dispatch.disarm_raw_invocant_arrival(armed);
            self.stack.push(result?);
            return Ok(());
        }
        // A wrapped method of a built-in class whose wrapper takes the invocant
        // `is rw` (#12506): hand the variable's container to the wrapper.
        if matches!(modifier, None | Some("?"))
            && let Some(result) = self.try_builtin_wrap_with_rw_invocant(
                code,
                target_name,
                &target,
                method_sym,
                &args,
            )
        {
            self.stack.push(result?);
            return Ok(());
        }
        // Any other wrapped method of a built-in class, as the non-mutating
        // call runs it (`vm_call_method_ops`): a class method on the type
        // object (`DateTime.now`, #13626) reaches the native path otherwise.
        if matches!(modifier, None | Some("?"))
            && self.types.has_any_wrap_chains()
            && let Some(result) = self.try_builtin_value_method_wrap(&target, method_sym, &args)
        {
            self.stack.push(result?);
            return Ok(());
        }
        crate::vm::vm_render_guards::metarole_render_failure(method, &target)?;
        if super::vm_render_guards::renders_itemized_raku(method, &target) {
            let rendered = self
                .raku_repr_with_dispatch(&target)?
                .unwrap_or_else(|| crate::builtins::methods_0arg::raku_repr::raku_value(&target));
            self.stack.push(Value::str(rendered));
            return Ok(());
        }
        crate::alloc_scope_end!(_sc_cmm_args);
        // A frame-bound built-in (ADR-21132 D1): the row's frame path reads
        // this frame (`Lock.protect` runs a block literal of it inline,
        // `Stash.BIND-KEY` shares its source variable's container). A
        // `CALLER::` receiver is the caller's stash (receiver
        // classification, ADR-21132 D5), found by the receiver's spelling.
        if crate::builtins::method_table::names_a_frame_row(method_sym) {
            let bind_source = arg_sources
                .as_ref()
                .and_then(|sources| sources.get(1))
                .and_then(|source| source.as_deref())
                .filter(|source| !source.contains('\0'));
            let mut answer = self.try_frame_row(
                "callmethodmut",
                code,
                bind_source,
                method_sym,
                &target,
                &args,
            );
            if answer.is_none()
                && !matches!(target.view(), ValueView::Instance { class_name, .. }
                    if is_stash_class_name(class_name.as_str()))
                && let Some(depth) = Self::caller_stash_depth(target_name)
            {
                let stash = self.caller_stash_value(target_name, depth);
                answer = self.try_frame_row(
                    "callmethodmut",
                    code,
                    bind_source,
                    method_sym,
                    &stash,
                    &args,
                );
            }
            if let Some(result) = answer {
                self.stack.push(result?);
                return Ok(());
            }
        }
        // `Pair.new($k, $v)` compiles its value argument tagged with `WrapVarRef`
        // (see `compile_expr_method_on_var`): when the receiver is the native
        // Pair type, box the source local into a shared `ContainerRef` cell so
        // the built Pair's value aliases `$v` (write-through, the same capture
        // the fat-arrow `MakePair` path performs). Any other receiver (a
        // shadowing user class, a rebound name) unwraps to the plain value —
        // identical to an untagged compile.
        let mut args = if has_varref {
            let holds_arg_containers = self.constructs_native_container_holder(method, &target);
            args.into_iter()
                .map(|a| match a.view() {
                    ValueView::VarRef { name, value, .. } => {
                        let inner = value.clone();
                        if holds_arg_containers {
                            let slot_hint = a.varref_slot();
                            // `box_type_objects`, exactly as the fat-arrow
                            // `MakePair` path does: an UNINITIALIZED declared
                            // scalar holds a bare type object but is still a
                            // container, and raku aliases it --
                            // `my Int $x; my $p = Pair.new("k", $x);
                            // $p.value = 5` leaves `$x` at 5.
                            self.held_variable_cell(code, name.as_str(), inner, slot_hint)
                        } else {
                            inner
                        }
                    }
                    _ => a,
                })
                .collect()
        } else {
            args
        };
        // Numeric context on a built-in `IO::Path` type object (`IO::Path.Int`,
        // compiled here because the bareword target routes through
        // CallMethodMut) requires a concrete invocant.
        if let Some(err) = self.type_object_concreteness_error(method, &args, &target) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethodmut",
                "io-path-concreteness",
            );
            return Err(err);
        }
        // Reify/consume a deferred Seq (ADR-0034 §2.3) — including an
        // `IO::Handle.lines`/`.words` source (formerly the separate
        // `LazyIoLines` special case, forced here with a name-keyed env
        // writeback band-aid for `.cache` — ADR-0034 §1.3/§2.4). Reification
        // now fills the SAME `Arc<SeqBody>` every alias of the receiver
        // shares, so no writeback is needed: every alias (this frame's
        // variable, a second alias, a value passed to a sub one call frame
        // away) observes it for free.
        // `.flat` on a gather flattens it as it is pulled (ADR-11678).
        if let Some(result) = self.gather_flat_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "gather-flat");
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(slip) = self.lazy_slip_coercion(&target, method, args.len())? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "lazy-slip");
            self.stack.push(slip);
            return Ok(());
        }
        // An `Instance` is none of what the four steps below act on (a lazy-tail
        // Slip, a shaped array, a Seq or a Scalar/container holding one), so the
        // ubiquitous user-class receiver skips the whole chain.
        let target = if matches!(target.view(), ValueView::Instance { .. }) {
            target
        } else {
            if let Some(n) = crate::vm::vm_seq_count_only::unread_seq_elems(&target, method, &args)
            {
                self.stack.push(n);
                return Ok(());
            }
            let target = Self::lazy_slip_receiver(target, method);
            let target = Self::shaped_iteration_receiver(target, method);
            // A named Seq receiver takes this mutable opcode even for the
            // read-only `.first`. Pull its deferred map/grep source only up to
            // the match, as the plain CallMethod path does.
            if let Some(found) = self.first_over_map_grep_seq(&target, method, &args)? {
                self.stack.push(found);
                return Ok(());
            }
            let target = match self.take_seq_prefix(&target, method, &args)? {
                Some(prefix) if Self::is_lazy_head_result(&prefix, method, &args) => {
                    self.stack.push(prefix);
                    return Ok(());
                }
                Some(prefix) => prefix,
                None => target,
            };
            self.consume_seq_for_call(target, method, &mut args, false)?
        };
        // A `does Sequence` class with its own `iterator`: see
        // `vm_sequence_role_delegate.rs`.
        if let Some(result) = self.try_sequence_role_delegate(&target, method_sym, &args) {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
            self.stack.push(result?);
            return Ok(());
        }
        // ADR-0070 at the mutable OPCODE entry. The push/append/unshift/prepend
        // branches below (and the `call_method_mut_with_values` arms they lead
        // to) read `args` positionally, so an adverb none of them declares was
        // stored as an ELEMENT: `@a.push(:zzz)` left `[1, 2, 3, :zzz]` where
        // raku's implicit `*%_` swallows it and the array is untouched.
        // An augment can give a native container its own method of the same
        // name. Its declared named parameters must reach that method intact.
        let args = if args.iter().any(Value::is_string_pair_value)
            && (matches!(target.view(), ValueView::Array(..) | ValueView::Hash(_))
                || Self::is_buf_value(&target))
            && !self.native_lever_a_user_override_sym(&target, method_sym)
        {
            if Self::is_buf_value(&target) {
                self.without_swallowed_nameds(&target, method, &args)
            } else {
                crate::builtins::strip_undeclared_nameds(method, &args)
            }
            .unwrap_or(args)
        } else {
            args
        };
        // ADR-0058: a mutating method reads its ARGUMENTS' elements through
        // pure code (`@a.splice(1, 1, (7,8).map({...}))` flattens the Seq into
        // the array), so a still-deferred `.map` argument has to run first.
        self.reify_map_grep_seq_method_args(&target, method_sym, &args)?;
        // A reflected cell (`$x.VAR`) is a `Scalar`: its own methods (`.of`,
        // `.name`) are `Scalar`'s rows, which answer before the cell is
        // classified away below (receiver classification, ADR-21132 D5).
        if let ValueView::ContainerView(_) = target.view()
            && let Some(result) = crate::builtins::method_table::invoke_owner(
                self,
                &["Scalar"],
                method,
                &args,
                || target.clone(),
            )
        {
            self.stack.push(result?);
            return Ok(());
        }
        // Receiver classification (ADR-21132 D5): a `.VAR` view keeps its
        // cell for a mutator; an itemized `Range` reads as the `Range`.
        let target = crate::vm::vm_receiver_classify::classify_mut_call_receiver(method, target);
        // ADR-0040 §9.2: a renderer resolves its receiver's `Proxy` elements
        // first — the third entry that needs this guard, alongside the
        // `CallMethod` opcode and `call_method_with_values_inner`. A method call
        // on a *variable* compiles to `CallMethodMut` (see
        // `compile_expr_method_on_var`), so `@a.gist` and `$l.raku` arrive here
        // and nowhere else. Placed with the other receiver-deciding steps above,
        // and after them, so it sees the receiver they settled on.
        // An itemized lazy sequence (`$i = $seq.item; $i.head(2)`) answers
        // through the lazy step like the bare one, as on `CallMethod`.
        let target =
            crate::builtins::method_table::lazy_pull::itemized_lazy_receiver(&target, method)
                .unwrap_or(target);
        let target = Self::gist_receiver(method, target);
        let target = if Self::renders_receiver_elements(method) && Self::holds_nested_proxy(&target)
        {
            loan_env!(self, resolve_proxies_in_value(&target))?
        } else {
            target
        };
        let target = self.vivified_append_receiver(target, method)?;
        // A Junction argument's autothreading is decided by the receiver's
        // candidates: a Proxy receiver is FETCHed first, as on `CallMethod`.
        let target = if args.iter().any(Value::is_junction_value)
            && crate::vm::vm_call_method_ops::proxy_receiver_fetches(&target, method)
        {
            self.auto_fetch_proxy(&target)?
        } else {
            target
        };
        // The dispatch protocol steps (junction autothreading, `Failure`,
        // `Nil`) run before any method is chosen (ADR-21132 D2) -- and before
        // the plain-method lane and the accessor read, which would otherwise
        // answer a Failure's attribute without the protocol's verdict.
        if let Some(answer) = self.dispatch_protocol_steps(
            crate::vm::vm_dispatch_protocol::ProtocolEntry::CallMethodMut(code),
            &crate::vm::vm_dispatch_protocol::ProtocolCall {
                target: &target,
                method,
                method_sym,
                args: &args,
                modifier,
            },
        )? {
            self.stack.push(answer);
            return Ok(());
        }
        // Mutating a lazy `@`-array. raku rejects operations that touch the
        // (non-existent) end — push/pop/append — with `X::Cannot::Lazy`, but
        // allows front operations (unshift/prepend/shift/splice).
        // An `Array` with a lazy tail (ADR-19760): see `lazy_tail_mut_receiver`.
        let receiver = target.clone();
        let target = self.lazy_tail_mut_receiver(target, method, &args)?;
        // #8880: the plain-method lane. Everything from here to this opcode's
        // user-method dispatch is a chain of probes speculating that the
        // receiver might be something other than an ordinary object -- a proto,
        // an exception, an attribute accessor, a scalar, an `IO::Handle` -- and
        // for a plain `class C { method m() {...} }` every one of them answers
        // "no" on every call. Once the chain has been observed inert for this
        // receiver class and method name, skip it. The gate is re-evaluated (and
        // the install candidate cleared) on every dispatch, so a nested call run
        // from inside a probe cannot leave its key behind for an outer one.
        // See `vm_call_method_plain_lane` for what the key has to hold constant.
        // ADR-0121 D3: the constructor twin of the plain-method lane --
        // `Class.new(named...)` on a class whose `.new` has been observed to
        // walk the whole chain into the native default constructor goes
        // straight there. See `vm_ctor_lane`.
        // `self.bless(named...)` is nominated the same way for the bless lane
        // (`vm_bless_lane`), which installs where the chain reaches the
        // native `bless`.
        // Settle the generation before nominating: the plain-method lane's
        // gate below refreshes it, and a refresh clears the candidate, so a
        // first call after a registry change would reach the tail without its
        // nomination and never install the user-new lane once the plan memo
        // answers every later call (#21617).
        self.refresh_method_caches_for_generation();
        self.caches.ctor_lane_candidate = crate::vm::vm_ctor_lane::ctor_lane_key(
            &target, &args, modifier, quoted, want_ref, method_sym,
        )
        .or_else(|| {
            crate::vm::vm_bless_lane::bless_lane_key(
                &target, &args, modifier, quoted, want_ref, method_sym,
            )
        })
        .map(|class_sym| (class_sym, method_sym));
        if let Some((class_sym, lane_method)) = self.caches.ctor_lane_candidate
            && lane_method == crate::symbol::wk::new_method()
            && let Some(result) = self.try_ctor_lane(class_sym, &args)
        {
            self.caches.ctor_lane_candidate = None;
            self.stack.push(result?);
            return Ok(());
        }
        match self.plain_method_lane_key(&target, &args, modifier, want_ref, method_sym) {
            Some(lane_key) if self.plain_method_lane_hit(&lane_key) => {
                self.caches.plain_method_lane_candidate = None;
                // ADR-15737 D1 at the late gate (#18267 stage 4): the
                // arguments here are exactly the ones the dispatch tail
                // receives, so the tail's recorded outcome replays as on the
                // early lane. A call the early lane refuses (a `VarRef`
                // argument for an `is raw` parameter, a `|` spread) reaches
                // only this gate.
                let plan = self.method_call_plan_for_hit(&lane_key);
                if let Some(plan) = &plan {
                    self.note_late_gate_site_plan(&lane_key, &target, args.len(), want_ref, plan);
                }
                // A `where` multi's plans hold under guards.
                let plan = self.pick_or_rearm_method_call_plan(plan, &lane_key, &args);
                // Hand the key's buffer back: the next call's key reuses it.
                let mut arg_keys = lane_key.2;
                arg_keys.clear();
                self.caches.plain_method_lane_scratch = arg_keys;
                if let Some(plan) = plan {
                    return self.run_method_call_plan(
                        code,
                        target_name,
                        target,
                        method_sym,
                        &plan,
                        args,
                    );
                }
                return self.run_plain_method_lane(code, target_name, target, method_sym, args);
            }
            other => self.caches.plain_method_lane_candidate = other,
        }
        // `proto method` body dispatch (see try_proto_method_body). The proto's
        // `{*}` runs the winning candidate through the resolved-method leg, not
        // through `dispatch_compiled_method_mut_with_raw_invocant`, so the
        // ADR-0067 slice 3b arrival channel is armed around it here: a candidate
        // that binds its invocant raw (`multi method m(::?ROLE:U $self is rw:
        // ...)`) must reach the caller's variable, as it does without a proto.
        // `.*` and `.+` run the proto of each class they visit themselves.
        let one_method = !matches!(modifier, Some("*" | "+"));
        let proto_armed = one_method
            && self.proto_method_declared_for(&target, method)
            && self.arm_raw_invocant_arrival(code, target_name, &target, method_sym, &args);
        let proto_result = one_method
            .then(|| self.try_proto_method_body(&target, method, &args))
            .flatten();
        self.dispatch.disarm_raw_invocant_arrival(proto_armed);
        if let Some(result) = proto_result {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "proto");
            let v = result?;
            // Drain captured-outer writeback recorded by the dispatched multi
            // candidate (see exec_call_method_op). No-op in default builds.
            self.apply_pending_rw_writeback(code);
            self.stack.push(v);
            return Ok(());
        }
        // A lazy receiver's pull answers first, as in the `CallMethod` lane
        // (the lazy step, ADR-13891). It runs before the gather-coroutine
        // force below, which would hang on an infinite list.
        // A tailed Array read through its view answers identity questions
        // itself (ADR-19760 §6).
        if let ValueView::LazyList(ll) = target.view()
            && let Some(answer) = self.lazy_receiver_pull(
                crate::vm::vm_array_lazy_tail::lazy_step_receiver(&receiver, &target),
                &ll,
                method,
                &args,
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "lazy-pull");
            self.stack.push(answer?);
            return Ok(());
        }
        // A streaming method (`skip`, `rotor`, `pairs`, ...) on a receiver
        // that may not end: a lazy stage over it instead of forcing the
        // (possibly infinite) source (ADR-13891 §4).
        if let Some(stage) = self.lazy_stream(&target, method, &args)? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "lazy-stream");
            self.stack.push(stage);
            return Ok(());
        }
        let target = if let ValueView::LazyList(ll) = target.view()
            && let Some(env_policy) =
                crate::vm::vm_helpers_lazy::lazy_lane_reification(&ll, &target, method)
        {
            let saved_env = self.env().clone();
            // `.head(n)` only needs the first `n` elements: pull them lazily so
            // an infinite gather does not hang.
            let items = match crate::vm::vm_helpers_lazy::gather_head_bound(method, &args) {
                Some(n) => self.lazy_prefix_as_pulled(&ll, n)?,
                // A strict force of an infinite list (lazy pipeline / infinite
                // sequence / closure spec) cannot terminate: raise
                // X::Cannot::Lazy with this method's name. A pipe whose source
                // chain provably bottoms out finite (`gather {...}.map(*+1)`)
                // DOES terminate, so it forces like any other finite list --
                // raku answers `.elems` there rather than throwing.
                None if (ll.lazy_pipe.is_some() && !ll.pipe_bottoms_out_finite())
                    || ll.is_infinite_spec() =>
                {
                    return Err(
                        crate::builtins::method_table::lazy_refusal_error(method, &target)
                            .unwrap_or_else(|| {
                                crate::builtins::method_table::lazy_refusal::for_method(
                                    method, &target,
                                )
                            }),
                    );
                }
                // A list that ends, but is still `.is-lazy`, is refused too.
                None => match crate::builtins::method_table::lazy_refusal_error(method, &target) {
                    Some(err) => return Err(err),
                    None => self.force_lazy_list_vm(&ll)?,
                },
            };
            // A lazy map/grep pipeline runs its callback via `vm_call_on_value`
            // in this Interpreter, so its side effects on enclosing variables are
            // legitimate and must persist (unlike gather coroutine corruption,
            // which the env restore undoes).
            if env_policy == crate::builtins::method_table::lazy_pull::ReifyEnv::Restore
                && ll.lazy_pipe.is_none()
            {
                *self.env_mut() = saved_env;
            }
            // A list-context view (`(gather {...}).List`, `.cache`) records
            // that the finite result must render as a List, not a Seq; the
            // non-mut dispatch path already honours it (`vm_call_method_ops.rs`)
            // and this one silently did not, so whether `.raku`/`eqv` saw a
            // List or a Seq depended purely on which of the two opcodes the
            // call compiled to (`CallMethod` for an inline receiver,
            // `CallMethodMut` for a named-variable one). That made
            // `my $a = (gather {...}).List; $a.raku` render `(1, 2).Seq` while
            // the two-statement spelling rendered `$(1, 2)`.
            ll.reified_value(items)
        } else {
            target
        };
        // Fast path: 0-arg attribute accessor read on an Instance (e.g.
        // `$obj.x`). A method call on a *variable* compiles to CallMethodMut for
        // potential invocant write-back, so accessor reads land here -- without
        // this they all fell back to the interpreter. The read does not mutate
        // the invocant, so no write-back to `target_name` is needed.
        if let Some(val) =
            self.try_fast_accessor_read(&target, method_sym, &args, modifier.is_some(), want_ref)
        {
            // Pure attribute read: does not mutate the invocant (see comment
            // above), so it does not dirty the caller's locals (Slice 6.3).
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "accessor");
            let val = val?;
            match modifier.is_none() && args.is_empty() {
                true if want_ref => self.note_ref_accessor_lane(&target, method_sym, &val),
                true => self.note_accessor_lane(&target, method_sym),
                false => {}
            }
            self.stack.push(val);
            return Ok(());
        }
        // A `.wrap`ped accessor declines the fast path above (its wrappers must
        // run); when a container was asked for, run the chain with the
        // container request carried to its terminal accessor.
        if want_ref
            && args.is_empty()
            && let Some(result) = self.try_wrapped_accessor_container(&target, method)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if want_ref && let Some(element) = self.element_reference_call(&target, method, &args) {
            self.stack.push(element);
            return Ok(());
        }
        if want_ref
            && matches!(modifier, None | Some("?"))
            && let Some(element) = self.element_container_call(&target, method_sym, &args)
        {
            self.stack.push(element?);
            return Ok(());
        }
        // `my $a; my $r := $a.ASSIGN-POS(0, 6)`: the variable gets its Array.
        if want_ref
            && modifier.is_none()
            && matches!(method, "ASSIGN-POS" | "ASSIGN-KEY")
            && matches!(target.view(), ValueView::Package(_) | ValueView::Nil)
        {
            let mut place =
                crate::builtins::method_table::ReceiverPlace::var_in(target_name, &target, code)
                    .in_slot(target_slot);
            if let Some(result) =
                crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)
            {
                drop(place);
                let mut result = result?;
                let variable = match target_slot {
                    Some(slot) => self.locals.get(slot as usize).cloned(),
                    None => self.env().get(target_name).cloned(),
                };
                if let Some(variable) = variable {
                    result = self.vivified_element(&variable, method, &args, result)?;
                }
                self.stack.push(result);
                return Ok(());
            }
        }
        // `$undefined.AT-POS(3)` reads the element an assignment would create
        // (`Any.AT-POS(Any:U $SELF is rw: Int:D)`): there is nothing in it yet.
        if let ValueView::Package(class) = target.view()
            && modifier.is_none()
            && method == "AT-POS"
            && let [index] = args.as_slice()
            && matches!(index.view(), ValueView::Int(_))
            && !self.has_user_method(class.as_str(), method)
            && crate::builtins::method_table::containerless_type_object(self, target_name, &target)
                .is_none()
        {
            self.stack.push(Value::package(crate::symbol::wk::any()));
            return Ok(());
        }
        // Two more dispatch shapes that touch no env -- a pure native method on
        // an immutable scalar receiver, and text output to a native
        // `IO::Handle` -- are answered here, before the flatten below, for the
        // same reason the accessor read is. See `try_env_pure_mut_dispatch`.
        if let Some(result) =
            self.try_env_pure_mut_dispatch(&target, method, method_sym, &args, modifier, quoted)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // The plain-array mutators (`@a.push(...)`, `@!fields.push: $f`) mutate
        // the array's shared backing node in place and reach the env only by
        // name, through `env_root_descended_mut` -- whose `get_mut` promotes a
        // parent-tier entry into the overlay, so a scoped env serves it as well
        // as a flat one. Between the flatten below and this helper's usual call
        // site the only branches a plain `Array` receiver with a `push`-family
        // name can meet are the junction-argument autothreading (excluded here)
        // and the shared-array lane, which bails on exactly the condition the
        // helper itself bails on. So answer it before the flatten: one push per
        // parsed CSV field paid a whole-scope env clone for nothing (#9494).
        //
        // The array mutators are rows (ADR-11276 §9.23): the same handler answers
        // here, in front of the flatten, for the plain array receiver, and later
        // for every other shape. A thread-shared name keeps its lane further
        // down, which routes it through the atomic store.
        if modifier.is_none()
            && matches!(target.view(), ValueView::Array(..))
            && !args.iter().any(Value::is_junction_value)
            && !(self.threads.shared_vars_active && self.container_lane_applies(target_name))
        {
            let mut place =
                crate::builtins::method_table::ReceiverPlace::var_in(target_name, &target, code)
                    .in_slot(target_slot)
                    .with_arg_sources(
                        arg_sources
                            .as_ref()
                            .map_or(&[], |sources| sources.as_slice()),
                    );
            // The lane of shared arrays looks for the array's cell by name.
            let answer = if self.threads.shared_vars_active && target_slot.is_none() {
                self.with_own_lexical_seeded(code, target_name_idx, |vm| {
                    crate::builtins::method_table::invoke_mut(vm, &mut place, method_sym, &args)
                })
            } else {
                crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)
            };
            if let Some(result) = answer {
                crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
                self.stack.push(result?);
                return Ok(());
            }
        }
        // Full method dispatch runs on the frame's env as it is, scoped or not:
        // a closure built from it captures up to its frame root
        // (`layered_capture`), and the callee chains its own frame over it
        // (#12882).
        // `.new` on a bareword that named no type (it resolved to a `Str`):
        // the program tried to instantiate a nonexistent class.
        if let Some(err) = self.undeclared_type_new_error(method, &target, target_name) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethodmut",
                "undeclared-type-new",
            );
            return Err(err);
        }

        // A binding more than one thread can reach: `Array`'s rows write to its
        // one shared home (`Interpreter::shared_array_lane`, ADR-11276 §9.169).
        // Only that lane is asked here; any other call goes on to the full
        // dispatch below, as before.
        if self.shared_array_lane_applies(target_name, &target) {
            let mut place =
                crate::builtins::method_table::ReceiverPlace::var_in(target_name, &target, code)
                    .in_slot(target_slot);
            if let Some(result) =
                crate::builtins::method_table::invoke_mut(self, &mut place, method_sym, &args)
            {
                self.stack.push(result?);
                return Ok(());
            }
        }

        // Whether a call-site fact takes the call from the built-in rows: a
        // shadowing declaration, a rw callback on a named array, a hash pun's
        // role method, a typed-key hash, a carried-state owner (ADR-21132 D5).
        let skip_native =
            self.mut_call_skips_rows(target_name, &target, method_sym, &args, quoted)?;
        // HyperSeq/RaceSeq: the methods they declare are their rows
        // (ADR-11276 §9.137); the pseudo-methods are answered here, and every
        // other method reads the sequence as its `List`, below.
        if let Some(owners) = crate::builtins::method_table::hyper_seq_owners_of(&target)
            && let Some(result) =
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    target.clone()
                })
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmut", "hyperseq-row");
            self.stack.push(result?);
            return Ok(());
        }
        // Convert HyperSeq/RaceSeq to List for remaining method dispatch
        self.run_hyper_stage_for(&target, method)?;
        let target = crate::builtins::method_table::hyper_seq_invocant(
            target,
            name.hyper_read_name(method),
        )?;
        let args = if skip_native {
            args
        } else {
            self.counts_read_ahead(&target, method_sym, args)?
        };

        // For .* and .+ modifiers, skip the single-dispatch call and go
        // directly to the all-methods-in-MRO path to avoid double execution.
        match modifier {
            Some("+") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmut",
                    "modifier-plus",
                );
                let vals =
                    self.call_method_all_with_fallback(&target, method, &args, skip_native)?;
                self.stack.push(Value::array(vals));
            }
            Some("*") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmut",
                    "modifier-star",
                );
                match self.call_method_all_with_fallback(&target, method, &args, skip_native) {
                    Ok(vals) => self.stack.push(Value::array(vals)),
                    Err(e)
                        if crate::vm::vm_call_helpers::is_method_not_found_error(&e)
                            || e.is_invalid_qualifier_for(method) =>
                    {
                        self.stack.push(Value::array(vec![]))
                    }
                    Err(e) => return Err(e),
                }
            }
            _ => {
                // The class an argument-less `.?` miss is recorded for
                // (`vm_maybe_call_miss_lane`).
                let miss_class = (modifier == Some("?") && args.is_empty())
                    .then(|| crate::vm::vm_maybe_call_miss_lane::maybe_miss_class(&target))
                    .flatten();
                // A receiver-mutating built-in method answered from its row
                // (ADR-11276 §9.23): `BagHash.add`/`remove`, the QuantHash
                // mutators, `Hash.push`/`append` and `Str`'s
                // `subst-mutate`/`substr-rw` so far. The row writes through the
                // receiver's shared node (or replaces the variable's value) and
                // re-seats the dual store itself, so there is nothing to write
                // back here. By this point the receiver is settled: a lazy
                // array reified, an undefined one vivified, a user method of the
                // same name on an instance already answered.
                if modifier.is_none() {
                    // A container that is there already has nothing to vivify: the
                    // element is bound to the caller's variable, which only a
                    // place made of the binding knows.
                    let holder = if crate::builtins::method_table::binds_argument_source(method)
                        && matches!(target.view(), ValueView::Hash(..) | ValueView::Array(..))
                    {
                        None
                    } else {
                        self.receiver_to_vivify(code, target_slot, target_name, method)
                    };
                    let mut place = match &holder {
                        Some(cell) => {
                            crate::builtins::method_table::ReceiverPlace::cell(cell, &target)
                        }
                        None => crate::builtins::method_table::ReceiverPlace::var_in(
                            target_name,
                            &target,
                            code,
                        )
                        .in_slot(target_slot),
                    }
                    .with_arg_sources(
                        arg_sources
                            .as_ref()
                            .map_or(&[], |sources| sources.as_slice()),
                    );
                    if let Some(result) = crate::builtins::method_table::invoke_mut(
                        self, &mut place, method_sym, &args,
                    ) {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "callmethodmut",
                            "native",
                        );
                        self.stack.push(result?);
                        return Ok(());
                    }
                    if let Some(result) = self.assign_to_one_item(&place, method, &args) {
                        self.stack.push(result?);
                        return Ok(());
                    }
                }
                // Enter the common native dispatch early for Iterator rows;
                // an advancing pull must not pay the general method path.
                if modifier.is_none()
                    && !skip_native
                    && crate::vm::vm_native_dispatch::native_iterator_row_available(
                        &target, method_sym, &args,
                    )
                    && let Some(result) = self.try_native_method(&target, method_sym, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // Array-subclass instance delegation (mut path): when the Instance's
                // class inherits from Array, delegate mutating Array methods to the
                // backing __mutsu_array_storage attribute and write back.
                if let ValueView::Instance {
                    class_name: inst_class,
                    attributes,
                    id: inst_id,
                } = target.view()
                {
                    let cn = inst_class.as_str();
                    let is_array_method = matches!(
                        method,
                        "push"
                            | "pop"
                            | "shift"
                            | "unshift"
                            | "append"
                            | "prepend"
                            | "splice"
                            | "join"
                            | "fmt"
                            | "elems"
                            | "end"
                            | "List"
                            // `.list` is `.List`'s lower-case sibling and was
                            // missing here, so `$v.list` on an `is Array`
                            // subclass wrapped the instance in a one-element
                            // list while the non-mut `CallMethod` path (which
                            // delegates unconditionally) returned the elements.
                            | "list"
                            | "eager"
                            | "cache"
                            | "Array"
                            | "Seq"
                            | "Slip"
                            | "sort"
                            | "reverse"
                            | "rotate"
                            | "unique"
                            | "squish"
                            | "flat"
                            | "map"
                            | "grep"
                            | "first"
                            | "head"
                            | "tail"
                            | "AT-POS"
                            | "ASSIGN-POS"
                            | "EXISTS-POS"
                            | "DELETE-POS"
                            | "BIND-POS"
                            // Numeric reductions / list folds over the elements.
                            | "min"
                            | "max"
                            | "minmax"
                            | "sum"
                            | "reduce"
                            | "produce"
                            // Index/element views.
                            | "kv"
                            | "pairs"
                            | "antipairs"
                            | "keys"
                            | "values"
                            // Grouping and combinatorics.
                            | "classify"
                            | "categorize"
                            | "combinations"
                            | "permutations"
                            | "rotor"
                            | "batch"
                            // Element selection (non-mutating).
                            | "pick"
                            | "roll"
                            // Junction constructors over the elements.
                            | "all"
                            | "any"
                            | "none"
                            | "one"
                            | "Capture"
                    );
                    if is_array_method
                        && !self.has_user_method(cn, method)
                        && attributes.contains_key(crate::symbol::wk::array_storage())
                        && self
                            .types
                            .mro_readonly(cn)
                            .iter()
                            .any(|n| Self::is_positional_base(n))
                    {
                        if let Some(own) =
                            self.positional_subclass_own_answer(&target, method, &args)
                        {
                            self.stack.push(own?);
                            return Ok(());
                        }
                        if let Some(number) = self.number_by_own_elems(&target, cn, method, &args) {
                            self.stack.push(number?);
                            return Ok(());
                        }
                        // A subclass that overrides `iterator` decides every
                        // method raku defines through the Iterable protocol, so
                        // those answer from what the override yields (twins in
                        // `vm_call_method_ops.rs` and `methods_call_dispatch.rs`).
                        // Returned directly rather than by substituting
                        // `storage` below: that binding is also what the mut
                        // path WRITES BACK, and persisting a reordered view as
                        // the instance's storage would move `[0]`/`.join`/`|`
                        // too -- which rakudo keeps on the reified elements.
                        if let Some(source) =
                            self.positional_subclass_iteration_source(&target, method)
                        {
                            let r = self.try_compiled_method_or_interpret(source?, method, args);
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "user",
                            );
                            self.stack.push(r?);
                            return Ok(());
                        }
                        let mut storage = attributes
                            .as_map()
                            .get(crate::symbol::wk::array_storage())
                            .cloned()
                            .unwrap_or(Value::real_array(Vec::new()));
                        // `.values`/`.kv`/`.pairs`/`.reverse`/`.sort`/`.Seq` hand
                        // out the backing array's own element containers, as
                        // for a plain `Array` (#19736).
                        if let Some(produced) = self
                            .try_positional_subclass_element_producer(cn, &storage, method, &args)?
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "element-container-producer",
                            );
                            self.stack.push(produced);
                            return Ok(());
                        }
                        if let Some(list_source) = self
                            .types
                            .positional_subclass_list_source(cn, &storage, method)
                            && let Some(result) =
                                self.try_native_method(&list_source, method_sym, &args)
                        {
                            self.stack.push(result?);
                            return Ok(());
                        }
                        // Interpreter-native fast path: simple mutators on the plain
                        // untyped backing array are performed in Rust and the
                        // updated storage written back, with no interpreter
                        // dispatch. Richer methods fall through below.
                        // `BIND-POS` binds the element to the caller's variable
                        // (`self.BIND-POS($pos, $lval)`), so its row needs the
                        // call's argument sources, which a detached place has none of.
                        let bound = if crate::builtins::method_table::binds_argument_source(method)
                            && modifier.is_none()
                        {
                            let mut place = crate::builtins::method_table::ReceiverPlace::var_in(
                                "", &storage, code,
                            )
                            .with_arg_sources(
                                arg_sources
                                    .as_ref()
                                    .map_or(&[], |sources| sources.as_slice()),
                            );
                            crate::builtins::method_table::invoke_mut(
                                self, &mut place, method_sym, &args,
                            )
                        } else {
                            None
                        };
                        if let Some(result) = bound
                            .or_else(|| self.native_array_storage_mut(&mut storage, method, &args))
                        {
                            let result = result?;
                            let updated_instance = self.write_back_array_storage_instance(
                                target_name,
                                &target,
                                &inst_class,
                                &attributes,
                                inst_id,
                                storage,
                            );
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "native",
                            );
                            self.stack.push(
                                if crate::builtins::method_table::appends_elements(method) {
                                    updated_instance
                                } else {
                                    result
                                },
                            );
                            return Ok(());
                        }
                        // Non-mutating block list methods (`.first`/`.minmax`)
                        // dispatch through the same native helpers a *plain*
                        // array uses on the backing storage, so an `is Array`
                        // instance gets the same VM-native coverage instead of
                        // bouncing to the tree-walk interpreter (ledger §D /
                        // §C Phase-3). They borrow `&storage` and return a
                        // fresh value, so they never mutate the instance.
                        // `.grep` returns rw views into the source (a
                        // `for @s.grep { $_++ }` writes back), and
                        // `.splice`/`ASSIGN-POS`/… mutate, so those keep the
                        // fallback — they need the first-class element-cell
                        // write-back the interpreter owns. (`.map` used to be
                        // in this list; it is deferred now, and its rw loop
                        // runs from the Seq's pull — ADR-0058 §9.4.)
                        // Other non-mutating, non-rw-view list methods
                        // (`.sort`/`.reverse`/`.unique`/`.elems`/…) go through the
                        // umbrella native dispatch on the backing storage. Gated to
                        // a whitelist of methods that return fresh values (never an
                        // rw view into, nor a mutation of, the source), so the
                        // by-value `&storage` borrow is correct for the instance.
                        if is_array_storage_native_safe(method)
                            && let Some(r) = self.try_native_method(&storage, method_sym, &args)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "native",
                            );
                            self.stack.push(r?);
                            return Ok(());
                        }
                        // Dispatch the operation on the backing array.
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
                        // Seed the synthetic binding with the current storage
                        // BEFORE dispatching: methods like `ASSIGN-POS`/`BIND-POS`/
                        // `DELETE-POS` mutate by scanning `self.env` for a binding
                        // whose Array Arc pointer identity matches the receiver
                        // (`overwrite_array_bindings_by_identity`) rather than
                        // returning an updated value through `target_var`. A real
                        // named `@a.ASSIGN-POS(...)` call works because `@a` is
                        // already bound in `self.env` with that same Arc; without
                        // this seed, `"__mutsu_array_tmp"` was never in `self.env`
                        // at call time, so the identity scan found nothing and the
                        // mutation silently no-op'd.
                        self.env_mut()
                            .insert("__mutsu_array_tmp".to_string(), storage.clone());
                        let result = self
                            .try_compiled_method_mut_or_interpret_sym(
                                "__mutsu_array_tmp",
                                storage.clone(),
                                method_sym,
                                args,
                            )
                            .map_err(|err| self.name_list_subclass(err, cn, method));
                        // Read back the (potentially mutated) storage
                        if let Some(updated_storage) = self.env().get("__mutsu_array_tmp").cloned()
                        {
                            storage = updated_storage;
                        }
                        self.env_mut().remove("__mutsu_array_tmp");
                        let result = result?;
                        // Update the instance with the new storage
                        self.write_back_array_storage_instance(
                            target_name,
                            &target,
                            &inst_class,
                            &attributes,
                            inst_id,
                            storage,
                        );
                        self.stack.push(result);
                        return Ok(());
                    }
                }
                // Hash-subclass instance delegation (mut path): the Associative
                // twin of the Array-subclass delegation block just above. See
                // `vm_hash_subclass_delegate.rs` for why this reuses the
                // existing native Hash dispatch (via a synthetic env binding)
                // instead of hand-written Rust mutators.
                // QuantHash-subclass instance delegation (mut path): the
                // `Set`/`Bag`/`Mix` twin, see `vm_baggy_subclass_delegate.rs`.
                if let Some(result) =
                    self.try_baggy_storage_delegate_mut(target_name, &target, method, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                if let Some(result) =
                    self.try_hash_storage_delegate_mut(target_name, &target, method, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // NOTE: No Nil absorber here for CallMethodMut. Unlike CallMethod
                // (which handles direct Nil.method calls), CallMethodMut targets
                // are from variables. Uninitialized variables in mutsu are Nil
                // (should be Any), so absorbing here would break methods like
                // .end, .elems, etc. on uninitialized containers.
                // The CallMethod path has the Nil absorber for direct Nil.method calls.
                // Slice 6.3: assume the dispatch dirties the caller env; only a
                // proven-pure compiled method path clears this.
                self.dispatch.method_dispatch_pure = false;
                if !skip_native
                    && !self.native_lever_a_user_override_sym(&target, method_sym)
                    && let Some(produced) = self.try_quanthash_weight_pair_producer(
                        code,
                        &target,
                        target_name,
                        target_slot,
                        method,
                        &args,
                    )
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome(
                        "callmethodmut",
                        "quanthash-weight-pair-producer",
                    );
                    self.dispatch.method_dispatch_pure = true;
                    self.stack.push(produced);
                    return Ok(());
                }
                // ADR-0036 slice 3 / ADR-0045 slice 4: `.pairs`/`.kv`/
                // `.antipairs`/`.values`/`.reverse`/`.sort` on a real mutable
                // container hand out the elements' own `Scalar` containers, not
                // clones. This must run BEFORE the sentinel-resolved copy below,
                // which is a fresh Hash and therefore has no identity to
                // promote into. `try_element_container_producer` declines every
                // receiver that must keep the snapshot producer.
                if !skip_native
                    // An `augment`ed native type's own `.sort`/`.pairs`/... must
                    // still win: this routing changes how a *native* producer
                    // builds its result, and there is no native producer to
                    // change when the user has replaced the method.
                    && !self.native_lever_a_user_override_sym(&target, method_sym)
                    && let Some(produced) = self.try_element_container_producer(&target, method, &args)?
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome(
                        "callmethodmut",
                        "element-container-producer",
                    );
                    self.dispatch.method_dispatch_pure = true;
                    self.stack.push(produced);
                    return Ok(());
                }
                let target = (!skip_native)
                    .then(|| self.elements_for_storing_callback(&target, method_sym, &args))
                    .flatten()
                    .unwrap_or(target);
                let optional_receiver = (modifier == Some("?")).then(|| target.clone());
                let saved_optional_target = std::mem::replace(
                    &mut self.dispatch.optional_call_target,
                    optional_receiver.as_ref().map(|r| (method_sym, r.clone())),
                );
                let call_result = if !skip_native {
                    if let Some(native_result) = self.try_native_method(&target, method_sym, &args)
                    {
                        // A native method reaching this tail returns a value and
                        // does not write the receiver back into env (mutating
                        // array/hash natives are handled by the dedicated
                        // writeback branches above and return early). So it is
                        // env-pure w.r.t. the caller -> no per-call locals pull.
                        self.dispatch.method_dispatch_pure = true;
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "callmethodmut",
                            "native",
                        );
                        native_result
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
                        self.dispatch_compiled_method_mut_with_raw_invocant(
                            code,
                            target_name,
                            target,
                            method_sym,
                            args,
                        )
                    }
                } else {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
                    self.dispatch_compiled_method_mut_with_raw_invocant(
                        code,
                        target_name,
                        target,
                        method_sym,
                        args,
                    )
                };
                self.dispatch.optional_call_target = saved_optional_target;
                match modifier {
                    Some("?") => match call_result {
                        Ok(val) => {
                            self.stack.push(val);
                        }
                        Err(e)
                            if optional_receiver.as_ref().is_some_and(|receiver| {
                                self.optional_call_missed_receiver(&e, method, receiver)
                            }) =>
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "notfound",
                            );
                            if let Some(class) = miss_class {
                                self.note_maybe_call_miss(class, method, method_sym, &e);
                            }
                            self.stack.push(Value::NIL);
                        }
                        Err(e) => return Err(e),
                    },
                    _ => {
                        if let Err(e) = &call_result
                            && crate::vm::vm_call_helpers::is_method_not_found_error(e)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethodmut",
                                "notfound",
                            );
                        }
                        self.stack.push(call_result?);
                    }
                }
            }
        }
        Ok(())
    }

    /// Interpreter-native mutating list methods (`append`/`prepend`/`unshift`/`pop`/`shift`)
    /// on a plain, untyped `@`-array stored in env. Mirrors the interpreter's
    /// primary (`env.get_mut` + `Arc::make_mut`) branch in `methods_mut.rs`
    /// exactly for this narrow case, so the result is behavior-invariant.
    ///
    /// Returns:
    /// - `Some(Ok(v))` — handled natively (env already mutated); `v` is the
    ///   method's return value (the array for append/prepend/unshift, the removed
    ///   element for pop/shift).
    /// - `Some(Err(_))` — handled natively but errored.
    /// - `None` — not eligible; the caller must fall through to the interpreter.
    ///
    /// Intentionally conservative: bails out (returns `None`) for typed/shaped/
    /// lazy arrays, type-constrained or metadata-bearing containers, shared
    /// arrays, and any receiver that is not the exact array currently bound to
    /// `target_name` in env. Those richer semantics stay owned by the interpreter.
    /// Is `name` a plain lexical `@array` variable (sigil `@` immediately
    /// followed by an identifier char), as opposed to an attribute (`@!x` /
    /// `@.x`), a dynamic (`@*x`), or other twigil'd form? Only plain lexicals
    /// have a single shared identity across threads, so only they may be routed
    /// through the name-keyed atomic shared store.
    pub(crate) fn is_plain_lexical_array_name(name: &str) -> bool {
        let mut bytes = name.bytes();
        bytes.next() == Some(b'@')
            && matches!(bytes.next(), Some(c) if c.is_ascii_alphabetic() || c == b'_')
    }

    /// Sigil-agnostic form of `is_plain_lexical_array_name`: a plain lexical
    /// container variable (`@name` / `%name`) whose second character is an
    /// identifier start — i.e. not a twigil'd attribute (`@!`, `%.`), dynamic
    /// (`@*`), or other special form. Used to gate atomic-shared-store routing
    /// (those non-plain forms share a name across instances and must not funnel
    /// into the global name-keyed store).
    pub(crate) fn is_plain_lexical_name(name: &str) -> bool {
        let mut bytes = name.bytes();
        matches!(bytes.next(), Some(b'@') | Some(b'%'))
            && matches!(bytes.next(), Some(c) if c.is_ascii_alphabetic() || c == b'_')
    }

    /// The simple array mutators (`push`/`pop`/`shift`/`unshift`/`append`/`prepend`,
    /// and `splice`) applied directly to an `is Array`-backed instance's backing
    /// storage `Value`: the row's `ReceiverPlace::Detached` form, so the same
    /// handler that answers `@a.push` answers it (ADR-11276 §9.23). `storage` is
    /// mutated in place through its shared node and the method's result value
    /// is returned; the caller writes the instance back.
    ///
    /// `pub(crate)`: also reused by the `nextsame`/`callsame` synthesized native
    /// fallback (`native_array_storage_base` in
    /// `runtime/builtins_dispatch_next.rs`) so a deferred call from a user
    /// override reaches the same mutation as the direct `$a.push(...)` path,
    /// instead of silently no-op'ing through the non-mutating
    /// `try_native_method` dispatch.
    // Cost: see the row's handler (`method_table::mutating::array`).
    pub(crate) fn native_array_storage_mut(
        &mut self,
        storage: &mut Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let mut place = crate::builtins::method_table::ReceiverPlace::detached(storage);
        crate::builtins::method_table::invoke_mut(
            self,
            &mut place,
            crate::symbol::Symbol::intern(method),
            args,
        )
    }

    /// Rebuild an `is Array`-backed instance with its `__mutsu_array_storage`
    /// attribute replaced by `storage` and write it back into `target_name`,
    /// `$`-held as `held` was. Shared by the Interpreter-native mutator fast path and the interpreter fallback.
    fn write_back_array_storage_instance(
        &mut self,
        target_name: &str,
        held: &Value,
        inst_class: &Symbol,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        inst_id: u64,
        storage: Value,
    ) -> Value {
        let new_attrs = crate::value::InstanceAttrs::clone(attributes);
        new_attrs.insert("__mutsu_array_storage".to_string(), storage);
        let updated_instance = Value::instance_parts(
            *inst_class,
            crate::gc::Gc::new(crate::value::InstanceAttrs::new(
                *inst_class,
                new_attrs.to_map(),
                inst_id,
                true,
            )),
            inst_id,
        );
        // Through the shared cell, not over it: see `Env::insert_through`.
        let stored = updated_instance.clone().with_itemization_of(held);
        if !self.store_invocant_by_name(target_name, &stored) {
            self.env_mut()
                .insert_through(target_name.to_string(), stored);
        }
        updated_instance
    }
}

/// The invocant of a `.&sub(...)` call is always bound positionally to the
/// sub's first parameter, even when it is a literal colonpair (`:42foo.&f`).
/// A bare `Pair` in an argument list is otherwise splatted into a
/// named argument, so containerize a Pair invocant into a positional
/// `ValuePair` (the same conversion `OpCode::ContainerizePair` performs).
fn invocant_as_positional(target: Value) -> Value {
    match target.view() {
        ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
        _ => target,
    }
}

/// Derive the method name for an indirect call `$obj.$name`. A **type
/// object** used as the name specifier (`$string.$type` with `$type = Int`)
/// dispatches the method named by its short name (`.Int`), so use that name
/// rather than the type object's gist (`(Int)`). Any other value falls back
/// to its string form (mutsu treats a plain `Str` as a method name).
pub(super) fn dynamic_method_name(name_val: &Value) -> String {
    match name_val.view() {
        ValueView::Package(name) => name.resolve(),
        _ => name_val.to_string_value(),
    }
}

/// Method names a branch between the top of `exec_call_method_mut_op_impl`
/// and its env-pure gate inspects by name for receivers of every kind (or
/// whose receiver test is not obviously closed to a plain scalar), so the
/// early scalar lane leaves them to the full path. Over-listing only costs
/// a missed shortcut.
// Cost: O(1).
pub(super) fn scalar_early_lane_skips(method: &str) -> bool {
    matches!(
        method,
        "raku"
            | "gist"
            | "say"
            | "note"
            | "put"
            | "print"
            | "VAR"
            | "WHAT"
            | "^name"
            | "substr-rw"
            | "subbuf-rw"
            | "BIND-KEY"
            | "value"
            | "ACCEPTS"
            | "combinations"
            | "int-bounds"
            | "message"
            | "freeze"
            | "so"
            | "not"
            | "Bool"
            | "pairs"
            | "antipairs"
            | "kv"
            | "cache"
            | "List"
            | "list"
            | "values"
            | "skip"
            | "rotor"
            | "batch"
            | "unique"
            | "repeated"
            | "squish"
            | "produce"
            | "flat"
    )
}

/// Non-mutating, non-rw-view list methods that are safe to dispatch on an
/// `is Array` instance's backing storage via `try_native_method` (which
/// borrows the storage immutably and returns a fresh value). Excludes:
/// `map`/`first`/`minmax` (handled by their own helpers above), `grep` (its
/// result shares rw element cells with the source — `for @s.grep { $_++ }`
/// must write back), and the mutating methods (`splice`/`ASSIGN-POS`/
/// `DELETE-POS`/`BIND-POS`), which must update the instance via the fallback.
fn is_array_storage_native_safe(method: &str) -> bool {
    matches!(
        method,
        "sort"
            | "reverse"
            | "rotate"
            | "unique"
            | "squish"
            | "flat"
            | "join"
            | "fmt"
            | "elems"
            | "end"
            | "List"
            | "Array"
            | "Seq"
            | "Slip"
            | "AT-POS"
            | "EXISTS-POS"
            | "head"
            | "tail"
    )
}
