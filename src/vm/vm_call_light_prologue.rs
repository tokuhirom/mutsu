//! The positional light call's prologue (ADR-23784 D2, D3): the default
//! expressions of omitted parameters and the `where` clauses, run in the
//! finished callee frame right before the body.
//!
//! `CompiledFunction::positional_prologue` decides once per routine which
//! parameters have a step here. Each step uses the general binder's own
//! functions, so the value, the check and the error are the general ones.

use super::vm_accessor_lane::accessor_lane_is_rw;
use super::vm_call_light::arg_binding_value;
use super::*;
use crate::opcode::positional_prologue::PositionalPrologue;
use crate::param_code::{DefaultRun, ParamCode};

impl Interpreter {
    /// Run `prologue` for a call of `cf` that was given `given` arguments.
    /// `wheres`: no dispatch has run the `where` clauses yet.
    // Cost: O(s) steps, plus the user code each runs (a precompiled chunk).
    pub(super) fn run_positional_prologue(
        &mut self,
        cf: &CompiledFunction,
        prologue: &PositionalPrologue,
        param_slots: &[usize],
        (given, wheres): (usize, bool),
    ) -> Result<(), RuntimeError> {
        for step in &prologue.steps {
            let i = step.param as usize;
            let pd = &cf.param_defs[i];
            let sym = cf
                .param_name_syms
                .get(i)
                .copied()
                .unwrap_or_else(|| Symbol::intern(&pd.name));
            let omitted = i >= given;
            if omitted
                && step.runs_default
                && let Some(default_expr) = pd.default.as_ref()
            {
                crate::vm::vm_stats::record_param_default_prologue();
                let value = if let Some(value) = self.take_matched_default(pd, !wheres) {
                    value
                } else {
                    self.eval_deferred_default(pd, default_expr, &cf.code)?
                };
                let value = self.checked_light_default(cf, i, value)?;
                let value = if pd.name.starts_with(['@', '%']) {
                    self.default_aggregate_value(&pd.name, sym, value)
                } else {
                    self.bind_itemize_param(cf, i, value)
                };
                self.locals[param_slots[i]] = value.clone();
                // The bind left its seed in the env too.
                self.env_mut().insert_sym(sym, value);
            }
            if step.runs_where && wheres {
                let value = self.locals[param_slots[i]].clone().into_deref();
                if let Some(cmp) = pd.code.chunks().and_then(|chunks| chunks.where_int_compare)
                    && self.topic_int_compare_holds(cmp, &value) == Some(true)
                {
                    continue;
                }
                let no_value = omitted && pd.default.is_none();
                self.check_positional_param_where_constraint(
                    pd, &pd.name, sym, &value, false, false, no_value,
                )?;
            }
        }
        Ok(())
    }

    /// What an omitted untyped `@x`/`%x` named `name` binds for the value of
    /// its default: the container itself, without its item wrapper and with
    /// no variable's name, under no constraint of an outer variable `name`.
    // Cost: O(1).
    pub(super) fn default_aggregate_value(
        &mut self,
        name: &str,
        sym: Symbol,
        value: Value,
    ) -> Value {
        if crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym) {
            self.bind_param_type_constraint_sym(name, sym, None);
        }
        let mut value = value.deitemize_for_sigil_bind();
        value.name_attribute_container(None);
        value
    }

    /// The value of `default_expr`, the default of the omitted parameter `pd`,
    /// in the finished frame of its call (`crate::param_code::DefaultRun`),
    /// which runs `frame`.
    // Cost: O(1) beyond running the default (a precompiled chunk).
    pub(super) fn eval_deferred_default(
        &mut self,
        pd: &crate::ast::ParamDef,
        default_expr: &crate::ast::Expr,
        frame: &CompiledCode,
    ) -> Result<Value, RuntimeError> {
        let chunks = pd.code.chunks();
        for &sym in chunks.map_or(&[][..], |chunks| &chunks.default_shares) {
            self.share_frame_param(frame, sym);
        }
        if chunks.is_some_and(|chunks| chunks.default_chunk.is_none()) {
            // A constant (`@a = ()`) has no chunk.
            return self.eval_param_default(pd, default_expr);
        }
        match chunks.map(|chunks| chunks.default_run) {
            Some(DefaultRun::Operator) => self.eval_operator_default(pd),
            Some(DefaultRun::Simple) => {
                let word = chunks
                    .and_then(|chunks| chunks.default_chunk.as_ref())
                    .and_then(|chunk| self.remembered_bare_word(chunk))
                    // A `Proxy` is fetched by the general run.
                    .filter(|value| !value.is_proxy_value());
                match word {
                    Some(value) => Ok(value),
                    None => self.eval_param_simple_default(pd),
                }
            }
            Some(DefaultRun::Attribute) => match self.read_attribute_default(pd) {
                Some(value) => Ok(value),
                None => self.eval_param_default_scoped(pd, default_expr),
            },
            Some(DefaultRun::Accessor) => match self.read_accessor_default(pd) {
                Some(value) => Ok(value),
                None => self.run_default_in_frame(pd, default_expr),
            },
            Some(DefaultRun::AccessorRef) => self.run_default_in_frame(pd, default_expr),
            Some(DefaultRun::Scoped) | None => self.eval_param_default_scoped(pd, default_expr),
        }
    }

    /// [`Self::share_bound_param`] for the parameter `sym` of a finished
    /// frame, which holds it in the local slots of `frame` too.
    // Cost: O(l), l = the frame's locals.
    #[cold]
    #[inline(never)]
    fn share_frame_param(&mut self, frame: &CompiledCode, sym: Symbol) {
        let slots = || {
            let named = frame.locals_sym.iter().enumerate();
            named.filter(|(_, local)| **local == sym).map(|(i, _)| i)
        };
        // The slot is the frame's own binding of the name.
        if let Some(slot) = slots().next() {
            let value = self.locals[slot].clone();
            self.env_mut().insert_sym(sym, value);
        }
        self.share_bound_param(sym);
        let Some(cell) = self.env().get_sym(sym).cloned() else {
            return;
        };
        for slot in slots() {
            self.locals[slot] = cell.clone();
        }
    }

    /// The value of `pd`'s default when it is `$!x`
    /// ([`DefaultRun::Attribute`]) and the frame's invocant holds that
    /// attribute; a type object, a CStruct or a `Pair` leaves it to the
    /// general read. So does a `Proxy`, which is fetched there.
    // Cost: O(1) for a plain instance, O(m) with m mixin layers.
    fn read_attribute_default(&self, pd: &crate::ast::ParamDef) -> Option<Value> {
        let chunk = pd.code.chunks()?.default_chunk.as_ref()?;
        self.read_self_attr_cell_slot(&chunk.code, 0)
            .filter(|value| !value.is_proxy_value())
    }

    /// The value of `pd`'s default when it is `$.x` or `self.x`
    /// ([`DefaultRun::Accessor`]) and the invocant's class answers `x` with a
    /// generated accessor that nothing wraps. An `is rw` accessor gives an
    /// `is raw` parameter its container, and a `Proxy` is fetched: those run
    /// the call.
    // Cost: O(1).
    fn read_accessor_default(&mut self, pd: &crate::ast::ParamDef) -> Option<Value> {
        let code = &pd.code.chunks()?.default_chunk.as_ref()?.code;
        let (method, itemized) = crate::param_code::accessor_call(code)?;
        let invocant = self.attr_access_self(code)?;
        let class = invocant.as_instance()?.class_name;
        let (layout, entry) = self.accessor_lane_entry_of(method, &invocant)?;
        if (pd.binds_caller_container() && accessor_lane_is_rw(entry))
            || self.types.method_wrapped_on(class, method)
        {
            return None;
        }
        let value = self
            .accessor_lane_read(&invocant, layout, entry)
            .filter(|value| !value.is_proxy_value())?;
        Some(if itemized {
            Self::itemize_value(value)
        } else {
            value
        })
    }

    /// The value of `pd`'s default when it only combines constants and
    /// variables with operators ([`DefaultRun::Operator`]).
    // Cost: as `run_default_ops`.
    fn eval_operator_default(&mut self, pd: &crate::ast::ParamDef) -> Result<Value, RuntimeError> {
        let Some(chunk) = pd.code.chunks().and_then(|c| c.default_chunk.as_ref()) else {
            return self.eval_param_simple_default(pd);
        };
        let value = self.run_default_ops(chunk)?;
        if value.is_proxy_value() {
            return self.auto_fetch_proxy(&value);
        }
        Ok(value)
    }

    /// The value of `pd`'s default when it is one method call on the invocant
    /// ([`DefaultRun::Accessor`] that no plain attribute read answers, or
    /// [`DefaultRun::AccessorRef`]): the call is made as the body would make
    /// it. A raw parameter keeps the container the method gives; any other
    /// fetches a `Proxy`.
    // Cost: as `run_default_ops`.
    fn run_default_in_frame(
        &mut self,
        pd: &crate::ast::ParamDef,
        default_expr: &crate::ast::Expr,
    ) -> Result<Value, RuntimeError> {
        let chunk = pd.code.chunks().and_then(|c| c.default_chunk.as_ref());
        // The method may read a dynamic variable that the parameter is: its
        // undefined self has to be in scope.
        let Some(chunk) = chunk.filter(|_| !pd.name.contains('*')) else {
            return self.eval_param_default_scoped(pd, default_expr);
        };
        let value = self.run_default_ops(chunk)?;
        if value.is_proxy_value() && !pd.binds_caller_container() {
            return self.auto_fetch_proxy(&value);
        }
        Ok(value)
    }

    /// Run the ops of default `chunk` on this frame's stack. The nested run
    /// that any other default gets saves and clears the state of a frame, none
    /// of which these ops reach.
    // Cost: O(n), n = the default's ops, plus the user code one runs.
    fn run_default_ops(
        &mut self,
        chunk: &crate::opcode::CompiledDeclExpr,
    ) -> Result<Value, RuntimeError> {
        let code = &*chunk.code;
        let end = code.ops.len() - usize::from(matches!(code.ops.last(), Some(OpCode::SetTopic)));
        let depth = self.stack.len();
        let caller_code = self.current_code;
        // On the declaration's line, as `eval_param_chunk` (#24260).
        let call_line = self.cur_source_line;
        if let Some(line) = code.line_at(0) {
            self.cur_source_line = line;
        }
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let ran = crate::env::with_static_links_honoured(|| {
            let mut ip = 0;
            while ip < end {
                match self.exec_one(code, &mut ip, &chunk.fns, polls) {
                    Ok(()) => {}
                    // As the nested run answers a warning nobody handles.
                    Err(e) if e.is_warn() && self.control.control_handler_depth == 0 => {
                        if !self.io.warning_suppressed() {
                            self.write_warn_to_stderr(&e.message);
                        }
                        self.stack.extend(e.return_value);
                        ip += 1;
                    }
                    Err(e) => return Err(e),
                }
            }
            Ok(())
        });
        self.current_code = caller_code;
        self.cur_source_line = call_line;
        let value = if self.stack.len() > depth {
            self.stack.pop()
        } else {
            None
        };
        self.stack.truncate(depth);
        ran?;
        Ok(value.unwrap_or(Value::NIL))
    }

    /// The arguments of a call whose prologue failed, for its error: the first
    /// `given` parameters as they were bound. The body has not run.
    // Cost: O(a), a = `given`.
    pub(super) fn bound_positional_args(&self, param_slots: &[usize], given: usize) -> Vec<Value> {
        param_slots
            .iter()
            .take(given)
            .map(|&slot| self.locals[slot].clone())
            .collect()
    }

    /// [`Self::run_positional_prologue`] in the light call. A failure leaves
    /// the call's arguments in `failed_args`, for [`Self::light_prologue_error`].
    ///
    /// Never inlined, like the functions below: a recursive Raku call holds one
    /// frame of the light call per level, so what only some calls need must not
    /// have stack slots in it (`stack-depth-release-recursion.t`).
    // Cost: as `run_positional_prologue`.
    #[inline(never)]
    pub(super) fn run_light_prologue(
        &mut self,
        cf: &CompiledFunction,
        (prologue, param_slots): (&PositionalPrologue, &[usize]),
        (given, wheres): (usize, bool),
        failed_args: &mut Option<Vec<Value>>,
    ) -> Result<(), RuntimeError> {
        let result = self.run_positional_prologue(cf, prologue, param_slots, (given, wheres));
        if result.is_err() {
            *failed_args = Some(self.bound_positional_args(param_slots, given));
        }
        result
    }

    /// The binding error of the call at `site` whose prologue failed with `e`.
    // Cost: O(a), a = arguments.
    #[cold]
    #[inline(never)]
    pub(super) fn light_prologue_error(
        &mut self,
        e: RuntimeError,
        site: &crate::runtime::call_site::CallSite,
        cf: &CompiledFunction,
        func_name: &str,
        args: Vec<Value>,
    ) -> RuntimeError {
        self.enhance_binding_error_at_site(
            e,
            site,
            cf.package_sym(),
            func_name,
            &cf.param_defs,
            &args,
        )
    }

    /// Call `cf` through the general binder with the arguments a light call
    /// left whole on the stack from `args_base`.
    // Cost: O(a + size of `cf`) plus the general call, a = arguments.
    #[cold]
    #[inline(never)]
    pub(super) fn rebind_light_call_generally(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        compiled_fns: &CompiledFns,
        func_name_sym: Symbol,
        site: &crate::runtime::call_site::CallSite,
        run_wheres: bool,
    ) -> Result<Value, RuntimeError> {
        let args = self.stack.split_off(args_base);
        self.call_compiled_function_named(
            &Arc::new(cf.clone()),
            args,
            compiled_fns,
            cf.package_sym(),
            func_name_sym,
            &site.trusting_constraints(!run_wheres),
        )
    }

    /// Replaces the argument at `slot` of the stack, which failed the check of
    /// parameter `param_idx`, by the native value it boxes. `false` when the
    /// parameter is not native or the argument boxes no value of its kind.
    // Cost: see `TypeState::native_value_in_object`.
    #[cold]
    #[inline(never)]
    pub(super) fn unbox_light_argument(
        &mut self,
        cf: &CompiledFunction,
        slot: usize,
        param_idx: usize,
    ) -> bool {
        let Some(tc) = cf.param_defs[param_idx].type_constraint.as_deref() else {
            return false;
        };
        let val = arg_binding_value(&self.stack[slot])
            .into_owned()
            .into_descalarized();
        let Some(held) = self.types.native_value_in_object(tc, &val) else {
            return false;
        };
        self.stack[slot] = held;
        true
    }

    /// The error for the parameter whose argument failed the light call's
    /// check against `tc`.
    // Cost: O(a), a = arguments.
    #[cold]
    #[inline(never)]
    pub(super) fn light_param_error(
        &mut self,
        site: &crate::runtime::call_site::CallSite,
        cf: &CompiledFunction,
        func_name: &str,
        args_base: usize,
        param_idx: usize,
        tc: &str,
    ) -> RuntimeError {
        // A sized native-int parameter only reaches this path since #9506;
        // keep the general binder's error for it (it had no light path
        // before, so its callers only ever saw that one).
        if tc == "int" || !crate::runtime::native_types::is_native_int_type(tc) {
            return self.positional_light_type_error(site, cf, func_name, args_base, param_idx, tc);
        }
        let pd = &cf.param_defs[param_idx];
        let val = arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
        match crate::runtime::types::wrap_native_int_for_binding(self, tc, val.clone()) {
            // A type object: the binder's own "Cannot unbox" error.
            Err(e) => e,
            Ok(_) => self
                .typecheck_binding_parameter_failure(
                    &crate::runtime::types::param_display_name(pd),
                    tc,
                    &val,
                )
                .with_parameter_object(pd, Some(&*self)),
        }
    }

    /// Replace every `is rw` argument on the stack by a cell shared with the
    /// caller's variable (ADR-0109). The caller's frame is still the current
    /// one; an error leaves the stack for the light call to clean up.
    // Cost: O(p + a), p = parameters, a = arguments.
    #[inline(never)]
    pub(super) fn promote_light_rw_args(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        actual_count: usize,
        caller_code: Option<&CompiledCode>,
        func_name: &str,
    ) -> Result<(), RuntimeError> {
        // Every dispatch site is required to have already refused a
        // `has_rw_positional_param` routine when it has no caller code
        // to alias with (see `caller_code`'s own doc comment and the
        // `debug_assert!` above) -- this is an internal dispatch-site
        // invariant, not a value a Raku program can trigger, so a
        // violation is reported rather than panicked on (#8186).
        let Some(caller_code) = caller_code else {
            return Err(RuntimeError::new(format!(
                "internal error: '{func_name}' has an is rw positional parameter \
                 but no caller_code was supplied for aliasing"
            )));
        };
        for (param_idx, pd) in cf.param_defs.iter().enumerate().take(actual_count) {
            if pd.named || !pd.traits.iter().any(|t| t == "rw") {
                continue;
            }
            let slot_hint = self.stack[args_base + param_idx].varref_slot();
            if let ValueView::VarRef { name, value, .. } = self.stack[args_base + param_idx].view()
            {
                let name = name.resolve();
                if self.name_is_readonly_binding(&name) {
                    let err = crate::runtime::utils::parameter_rw_not_container(
                        &crate::runtime::types::param_display_name(pd),
                        &self.stack[args_base + param_idx],
                    );
                    return Err(err);
                }
                let inner = value.clone();
                // `_boxing_type_objects`, not plain `capture_var_cell`:
                // an uninitialized `my $var;` still holds a real,
                // writable Scalar container in raku -- it just happens
                // to currently hold the `Any` type object. Plain
                // `capture_var_cell` declines to box a bare type object
                // (that guard exists for a DIFFERENT case: keeping four
                // uninitialized `my` scalars four distinct containers is
                // `_boxing_type_objects`'s own job, not this one's), so
                // it would have handed back `Any` itself with no cell at
                // all -- the callee's `$x = 5` would then write only its
                // own detached param slot, leaving the caller's variable
                // permanently `Any` (roast's own
                // `integration/advent2011-day16.t` pins exactly this
                // shape: `sub set_five($x is rw) { $x = 5 } my $var;
                // set_five $var`).
                // `capture_rw_arg_cell` also boxes a slot holding a
                // Hash/Array/object: `$h` is a Scalar whatever it
                // holds, and `$p = 5` must replace it (#11077).
                let cell = self.capture_rw_arg_cell(caller_code, &name, inner, slot_hint);
                // A variable bound to a read-only cell (`my $v := s(1)` of
                // a parameter returned bare) is no writable container
                // either (#20137).
                if matches!(cell.view(), ValueView::ContainerRef(c) if c.is_readonly()) {
                    let err = crate::runtime::utils::parameter_rw_not_container(
                        &crate::runtime::types::param_display_name(pd),
                        &self.stack[args_base + param_idx],
                    );
                    return Err(err);
                }
                // The alias writes into the CALLER's container, so the
                // caller's `of` (`my Str $t`) rides on the cell and a
                // callee store is checked against it (#10146). Resolved
                // here, while the env is still the caller's.
                self.register_slot_cell_constraint(caller_code, slot_hint, &cell, &name);
                self.stack[args_base + param_idx] = cell;
            }
            // Else: already a shared cell (`ContainerRef`/`HashEntryRef`)
            // relayed from an outer `is rw` parameter -- admission
            // guaranteed this shape, so hand it out unchanged.
        }
        Ok(())
    }
}
