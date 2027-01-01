//! Method calls and attribute reads of a compiled body's executor
//! (`vm_spec_exec`, ADR-22739 S3).

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

impl Interpreter {
    /// The method call at body op `at` through its site's call plan, as the
    /// site's plan replay makes it (`run_method_site_ic_plan`). `None` before
    /// the callee ran: the site has no plan for these values.
    // Cost: O(a) beyond the callee, a = arguments.
    pub(super) fn spec_call(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity, method): (u16, u8, Symbol),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let n = usize::from(arity);
        let at_once = if method == crate::sym!("substr") {
            self.spec_substr(run.body, usize::from(at), stack.top(n + 1)?)
        } else if method == crate::sym!("split") {
            self.plain_split_answer(run.body, usize::from(at), stack.top(n + 1)?)
        } else {
            None
        };
        if let Some(v) = at_once {
            stack.truncate(stack.len.checked_sub(n)?);
            stack.set_top(v)?;
            return Some(Step::Next);
        }
        // What the site called last. (Stores the body still holds back may be
        // to a leaf's own receiver.)
        let site = (run.spec.id, at);
        let mut leaf_ok = stores.len == 0;
        if let Some(plan) = self.spec_call_memo_get(site, method, n, stack) {
            if leaf_ok {
                if self.spec_run_leaf(run, (&plan, method), n, stack, effected) {
                    return Some(Step::Next);
                }
                leaf_ok = false;
            }
            if super::vm_spec_call_direct::direct_callee(run, &plan) {
                self.spec_ensure_frame(run)?;
                if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
                    return None;
                }
                *effected = true;
                if let Some(step) = self.spec_call_direct(run, (&plan, method), (at, n), stack) {
                    return Some(step);
                }
            }
        }
        if n == 1
            && method == crate::sym!("isa")
            && let Some(answer) = self.spec_builtin_isa(stack.peek(1)?, stack.peek(0)?)
        {
            stack.pop()?;
            stack.set_top(answer)?;
            return Some(Step::Next);
        }
        let class_name = match stack.peek(n)?.as_instance() {
            Some(peek) => peek.class_name,
            None => match stack.peek(n)?.view() {
                ValueView::Package(name) => name,
                ValueView::Hash(_) | ValueView::Array(..) => {
                    if self
                        .spec_aggregate_row(run.body, usize::from(at), n, stack)
                        .is_some()
                    {
                        return Some(Step::Next);
                    }
                    if n > 1 {
                        return None;
                    }
                    self.spec_ensure_frame(run)?;
                    return self.spec_call_builtin_value(run, (at, n), stack, stores, effected);
                }
                // A built-in method of a string or a number: a pure row.
                _ => {
                    let v = self.spec_scalar_row_args(
                        run.body,
                        usize::from(at),
                        stack.top(n + 1)?,
                        method,
                    )?;
                    stack.truncate(stack.len.checked_sub(n)?);
                    stack.set_top(v)?;
                    return Some(Step::Next);
                }
            },
        };
        // A renderer reads through the Proxies its receiver holds, which the
        // frame's call resolves first.
        if Self::renders_receiver_elements(method.as_str())
            && Self::renders_through_full_call(stack.peek(n)?)
        {
            return None;
        }
        // The Pairs of the site's out-of-band named arguments, as the frame
        // builds them before anything reads the arguments.
        let named = Self::spec_named_args(run.body, at, stack.top(n)?)?;
        let key = (run.body as *const CompiledCode as usize, u32::from(at));
        let args = match &named {
            Some(built) => built.as_slice(),
            None => stack.top(n)?,
        };
        // `Mu.clone`. (A typed attribute's `where` may run for a twiddle.)
        if method == crate::sym!("clone") && stores.len == 0 && !run.held_back {
            self.spec_ensure_frame(run)?;
            if let Some(cloned) = self.spec_clone_object(method, stack.peek(n)?, args) {
                *effected = true;
                let v = match cloned {
                    Ok(v) => v,
                    Err(e) => return Some(Step::Err(e)),
                };
                stack.truncate(stack.len.checked_sub(n)?);
                stack.set_top(v)?;
                return Some(Step::Next);
            }
        }
        let site_plan = match self.method_site_ic_entry(key, class_name, method) {
            Some((super::vm_method_site_ic::MethodSiteIcAction::Plan { arg_keys, plan }, wg))
                if self
                    .types
                    .method_site_ic_plan_current(class_name, method, wg)
                    && arg_keys.len() == n
                    && self.spec_call_args_keyed(args, &arg_keys) =>
            {
                Some(plan)
            }
            _ => None,
        };
        // The site holds one argument tuple; another one (a recursive call
        // seeing a type object where it saw an instance) asks the plain
        // lane's table, as the call's own full path would.
        let plan = match site_plan {
            Some(plan) => Self::pick_method_call_plan(&plan, args)?,
            // A type object keys apart from its instances (`type_object_marker`).
            None => {
                let type_object = stack.peek(n)?.as_instance().is_none();
                match self.spec_call_plan_by_keys(class_name, method, args, type_object) {
                    Some(plan) => plan,
                    None => {
                        self.spec_ensure_frame(run)?;
                        let plan =
                            self.spec_call_plan_resolved(key, method, stack.peek(n)?, args)?;
                        Self::pick_method_call_plan(&plan, args)?
                    }
                }
            }
        };
        if Self::refuses_ref_call(run.body, at, &plan.def) {
            return None;
        }
        // A callee that reads its arguments' sources binds to the caller's
        // variables by name: only a frame has them.
        if n > 0 && !plan.arg_sources_unread && !self.spec_arg_sources_ok(run.body, at, &plan) {
            return None;
        }
        // A `:$var` argument hands the callee the variable's shared cell at
        // the frame's site (`capture_lazy_named_args`); its value serves only
        // a plain named parameter of that name, which binds the value.
        if named.is_some() && !Self::spec_wrapped_named_bind_values(run.body, at, &plan.def) {
            return None;
        }
        // A callee that only computes a value from its operands, or stores
        // into its receiver, or has a compiled body to enter directly.
        let leaf = named.is_none() && super::vm_spec_leaf_call::leaf_callee(&plan, true).is_some();
        if (leaf || named.is_none() && super::vm_spec_call_direct::direct_callee(run, &plan))
            && let Some(entry) =
                self.spec_call_memo_entry(site, method, stack.peek(n)?, stack.top(n)?, &plan)
        {
            self.spec_call_memo_set(entry);
        }
        if leaf_ok && leaf && self.spec_run_leaf(run, (&plan, method), n, stack, effected) {
            return Some(Step::Next);
        }
        self.spec_ensure_frame(run)?;
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let args = match named {
            Some(built) => {
                stack.truncate(stack.len.checked_sub(n)?);
                built
            }
            None => stack.pop_n(n)?,
        };
        let target = stack.pop()?;
        self.sync_source_line(run.body, usize::from(at));
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        let replay =
            self.in_method_call(|vm| vm.replay_method_call_plan(None, target, method, &plan, args));
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        self.spec_call_answer(replay, stack)
    }

    /// `SOp::AggAccessor` on a receiver whose `method` is no generated
    /// accessor the lane holds: a class-scoped attribute's value, else the
    /// call of the user's method, which never sees the request for a
    /// container (`plain_method_lane_key`). `None` before the callee ran: the
    /// body may make no call yet, or the method hands out a container
    /// (`refuses_ref_call`).
    // Cost: O(1) beyond the callee.
    pub(super) fn spec_ref_call(
        &mut self,
        run: &SpecRun<'_>,
        (at, method): (u16, Symbol),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        if let Some(v) = self.spec_class_scoped_read(stack.peek(0)?, method) {
            stack.set_top(v)?;
            return Some(Step::Next);
        }
        if !run.spec.calls() {
            run.spec
                .accessor_calls
                .store(true, std::sync::atomic::Ordering::Relaxed);
            return None;
        }
        self.spec_call(run, (at, 0, method), stack, stores, effected)
    }

    /// Whether the call at body op `at` is asked for a container that `def`
    /// may hand out: the frame makes that call.
    // Cost: O(1).
    fn refuses_ref_call(body: &CompiledCode, at: u16, def: &crate::runtime::MethodDef) -> bool {
        (def.is_rw || def.is_raw)
            && matches!(
                usize::from(at).checked_sub(1).and_then(|k| body.ops.get(k)),
                Some(OpCode::MarkAccessorRefContext)
            )
    }

    /// Run the call of `method` on the operands on top of `stack` (the
    /// receiver under `n` arguments) through `plan` as a leaf
    /// (`spec_leaf_call`), leaving its value in their place. `false`: it is
    /// not one, or gave up, and nothing changed.
    // Cost: O(n) beyond the callee.
    fn spec_run_leaf(
        &mut self,
        run: &SpecRun<'_>,
        (plan, method): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        n: usize,
        stack: &mut SpecStack,
        effected: &mut bool,
    ) -> bool {
        let (Some(target), Some(args)) = (stack.peek(n), stack.top(n)) else {
            return false;
        };
        let Some((v, stored)) = self.spec_leaf_call(run, (plan, method), target, args) else {
            return false;
        };
        *effected |= stored;
        stack.truncate(stack.len - n);
        stack.set_top(Self::hllize_value(v)).is_some()
    }

    /// `v.isa(T)` of a plain scalar, Array or Hash and an unparameterized
    /// type object, as the built-in row answers it (`mu_isa`), whose table
    /// leaves an itemized list to the interpreter. `None` for any other
    /// receiver, or when a user's `isa` may take the call.
    // Cost: O(d), d = depth of the value's type chain.
    fn spec_builtin_isa(&mut self, v: &Value, ty: &Value) -> Option<Value> {
        // A list a scalar parameter binds sits in its Scalar.
        let v = match v.view() {
            ValueView::Scalar(inner) => inner.clone(),
            _ => v.clone(),
        };
        let plain = v.is_builtin_scalar()
            || match v.view() {
                ValueView::Array(items, _) => !items.composition.is_composed(),
                ValueView::Hash(items) => !items.composition.is_composed(),
                _ => false,
            };
        let ty = ty.package_symbol()?;
        if !plain
            || ty.as_str().contains('[')
            || self.native_lever_a_user_override_sym(&v, crate::sym!("isa"))
        {
            return None;
        }
        Some(Value::truth(v.isa_check(ty.as_str())))
    }

    /// The receiver's scalar attribute behind local slot `idx` of `body`, as
    /// the slot frame reads it (`slot_frame_attr_read`): through the body's
    /// attribute-site cache, looking through the attribute's container.
    /// A site that is cold (the lean frame, which seeds attributes by key,
    /// leaves the method's own code cold) or holds another layout (an
    /// inherited method run on several subclasses) is filled from the
    /// receiver's layout first. `None` when the layout's slot cannot be
    /// cached.
    // Cost: O(1).
    pub(super) fn spec_attr_read(&self, run: &SpecRun<'_>, idx: usize) -> Option<Value> {
        let target = (run.target.def, run.cc, run.target.owner);
        self.spec_attr_read_of(target, run.body, run.receiver, idx)
    }

    /// [`Self::spec_attr_read`] of the method `def` of class `owner`, compiled
    /// as `cc`, on `receiver`.
    // Cost: O(1).
    pub(super) fn spec_attr_read_of(
        &self,
        (def, cc, owner): (&crate::runtime::MethodDef, &CompiledCode, Symbol),
        body: &CompiledCode,
        receiver: &Value,
        idx: usize,
    ) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = receiver.view() else {
            return None;
        };
        let read = || {
            let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
            attributes.peek(|map| {
                if map.layout()?.id() != layout_id || map.has_undeclared() {
                    return None;
                }
                Some(map.slot_vivify(slot)?.deref_container())
            })
        };
        if let Some(v) = read() {
            return Some(v);
        }
        super::vm_attr_site::warm_attr_site((def, cc, owner), body, idx, &attributes.as_map())?;
        read()
    }

    /// The arguments of the call at body op `at` with its out-of-band named
    /// values (`named_spec_idx`) turned into the Pairs `materialize_named_args`
    /// builds; `Some(None)` for a site with none. A value the frame's site
    /// wraps (`:$var`) goes in as the value: the caller checks the callee
    /// binds it as one (`spec_wrapped_named_bind_values`).
    // Cost: O(a), a = arguments, for a site with named arguments; O(1) else.
    fn spec_named_args(body: &CompiledCode, at: u16, args: &[Value]) -> Option<Option<Vec<Value>>> {
        let Some(OpCode::CallMethodMut {
            named_spec_idx: Some(spec_idx),
            ..
        }) = body.ops.get(usize::from(at))
        else {
            return Some(None);
        };
        let spec = body.named_arg_specs.get(*spec_idx as usize)?;
        let mut built = args.to_vec();
        for e in &spec.entries {
            let slot = built.get_mut(e.pos as usize)?;
            let val = std::mem::replace(slot, Value::NIL);
            let val = if e.readonly {
                Value::container_ref(crate::gc::Gc::new(
                    crate::value::ContainerCell::new_readonly_binding(
                        val.deref_container(),
                        crate::ast::ReadonlyKind::Alias,
                    ),
                ))
            } else {
                val
            };
            *slot = Value::pair_str_key(body.constants.get(e.key_idx as usize)?, val);
        }
        Some(Some(built))
    }

    /// Whether every `:$var` argument of the call at body op `at` meets a
    /// named parameter of `def` that binds a value: a plain scalar named
    /// parameter that takes the key (no `is rw`/`is raw`; a sub-signature only
    /// as a plain alias), in a signature with no capture that could keep the
    /// container (a `*%h` gets only what no parameter takes).
    // Cost: O(n * p), n = named arguments, p = parameters.
    fn spec_wrapped_named_bind_values(
        body: &CompiledCode,
        at: u16,
        def: &crate::runtime::MethodDef,
    ) -> bool {
        let Some(OpCode::CallMethodMut {
            named_spec_idx: Some(spec_idx),
            ..
        }) = body.ops.get(usize::from(at))
        else {
            return true;
        };
        let Some(spec) = body.named_arg_specs.get(*spec_idx as usize) else {
            return false;
        };
        if spec.entries.iter().all(|e| e.wrap.is_none()) {
            return true;
        }
        if def.param_defs.iter().any(|pd| pd.name.starts_with('|')) {
            return false;
        }
        spec.entries.iter().filter(|e| e.wrap.is_some()).all(|e| {
            def.param_defs.iter().any(|pd| {
                crate::vm::vm_named_param_keys::named_param_takes_key(pd, &e.key)
                    && (pd.sub_signature.is_none()
                        || crate::vm::vm_named_param_keys::named_alias_inner(pd).is_some())
                    && !pd.sigilless
                    && !pd.traits.iter().any(|t| t == "rw" || t == "raw")
            })
        })
    }

    /// A method call of at most one positional argument on a built-in Hash
    /// or Array (`.keys` of an accessor's Hash, `.push` of a Pair): the frame's own call-site handler
    /// (`exec_call_method_site`) runs it off the interpreter stack, as the
    /// frame would, so every dispatch layer (an augmented `Hash`, a role
    /// mixed into the value) answers as there. Only a plain `CallMethod`
    /// (no modifier, no argument sources, no target local) qualifies: such
    /// a site reads nothing of the frame but its operands.
    // Cost: the call site's own, plus O(1).
    fn spec_call_builtin_value(
        &mut self,
        run: &SpecRun<'_>,
        (at, n): (u16, usize),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let ip = usize::from(at);
        if !matches!(
            run.body.ops.get(ip)?,
            OpCode::CallMethod {
                arity,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
                ..
            } if *arity as usize == n
        ) {
            return None;
        }
        // A positional argument the frame would pass as it is: a value
        // or a positional Pair, never a named one or a container.
        if stack.top(n)?.iter().any(|a| {
            a.is_string_pair_value()
                || !(a.is_inert_scalar_store_payload()
                    || a.plain_instance_class().is_some()
                    || matches!(a.view(), ValueView::ValuePair(..)))
        }) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let base = self.stack.len();
        let args = stack.pop_n(n)?;
        self.stack.push(stack.pop()?);
        self.stack.extend(args);
        self.sync_source_line(run.body, ip);
        if let Err(e) = self.exec_call_method_site(run.body, ip) {
            self.stack.truncate(base);
            return Some(Step::Err(self.method_call_failed(run.body, ip, e)));
        }
        self.hllize_method_return();
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.truncate(base);
        stack.push(v)?;
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }
}
