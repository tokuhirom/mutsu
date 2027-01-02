//! Calls of a sub by name from a compiled body (ADR-23196 C1), and the loops
//! such a body leaves to the frame's loop kernels.
//!
//! `f($x, @a)` compiles to `CallSub`. The callee is the one the call op itself
//! would take from the name's light-call cache (`light_cache_callee`); a name
//! with no entry there, or arguments the light bind would hand to the general
//! path, stop the body before the call, and the frame makes it. A call with
//! named arguments, and one of a `multi`, is `vm_spec_sub_named`'s. The callee
//! runs as the call op runs it: its kernel, its TRIR chunk, or the light call,
//! which enters the callee's own compiled body.
//!
//! The call op settles writebacks into the *caller's* locals by slot, and a
//! compiled body has none, so a callee that leaves one ends the run after the
//! call (`Step::Drain`). An argument written as a variable reaches the op
//! wrapped (`WrapVarRef`) for an `is rw` parameter; `ValueArg` passes the value
//! once it has seen that this callee has no such parameter.

use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_loop_run::LoopRun;
use super::vm_spec_run::SpecStores;
use super::*;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;

/// The iterations from which a loop with a kernel is left to the frame, which
/// runs it natively (a compiled body's loop costs ~15 ns an iteration, going
/// to the frame ~1.5 us).
const KERNEL_LOOP_TRIPS: i64 = 128;

/// The same for a `while`, whose length shows only as it runs: fewer, since
/// the iterations before the hand-over are lost.
const KERNEL_WHILE_TRIPS: i64 = 32;

/// The built-in functions a compiled body calls directly on plain numbers:
/// each is a pure function of them.
// Cost: O(1).
fn pure_builtin(name: Symbol, arity: usize) -> bool {
    // These may answer a `Complex` in 6.e.
    if (name == crate::sym!("sqrt") || name == crate::sym!("log"))
        && crate::builtins::math_prim::negative_domain_is_complex()
    {
        return false;
    }
    match arity {
        1 => [
            crate::sym!("abs"),
            crate::sym!("floor"),
            crate::sym!("ceiling"),
            crate::sym!("sqrt"),
            crate::sym!("exp"),
            crate::sym!("log"),
            crate::sym!("sin"),
            crate::sym!("cos"),
        ]
        .contains(&name),
        2 => name == crate::sym!("max") || name == crate::sym!("min"),
        _ => false,
    }
}

/// The compiled form of the body op `at` when it calls a sub by name or wraps
/// an argument of such a call.
// Cost: O(a), a = the ops of the call's arguments after `at`.
pub(super) fn sub_call_op(body: &CompiledCode, at: usize) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::CallFunc {
            name_idx,
            arity,
            arg_sources_idx,
            static_arg_types,
            ..
        } => {
            let kinds = super::vm_call_helpers::stack_arg_kinds(body, *arg_sources_idx);
            if *arity == 0 || kinds.named || kinds.slip || static_arg_types.owed_arg_consumer() {
                return None;
            }
            let at = u16::try_from(at).ok()?;
            let arity = u8::try_from(*arity).ok()?;
            Some(
                if pure_builtin(body.const_sym(*name_idx), usize::from(arity))
                    && body.lexical_routine_at(*name_idx).is_none()
                {
                    SOp::CallPure { at, arity }
                } else {
                    SOp::CallSub {
                        at,
                        arity,
                        marked: false,
                    }
                },
            )
        }
        // Named arguments out of band; the values are bare.
        OpCode::CallFuncNamed {
            name_idx,
            arity,
            spec_idx,
            arg_sources_idx,
            static_arg_types,
            ..
        } => {
            let spec = body.named_arg_specs.get(*spec_idx as usize)?;
            if super::vm_call_helpers::stack_args_have_slip(body, *arg_sources_idx)
                || spec.entries.iter().any(|e| e.readonly)
                || static_arg_types.owed_arg_consumer()
                || body.lexical_routine_at(*name_idx).is_some()
            {
                return None;
            }
            Some(SOp::CallSub {
                at: u16::try_from(at).ok()?,
                arity: u8::try_from(*arity).ok()?,
                marked: false,
            })
        }
        // The same call under a `use` (`vm_spec_sub_import`).
        OpCode::LexImportCall { .. } => match sub_call_op(body, at + 1)? {
            SOp::CallSub { arity, .. } | SOp::CallPure { arity, .. }
                if matches!(body.ops.get(at + 1), Some(OpCode::CallFunc { .. })) =>
            {
                Some(SOp::CallImport {
                    at: u16::try_from(at).ok()?,
                    arity,
                })
            }
            _ => None,
        },
        // An argument that an `is rw` parameter would bind the variable, the
        // attribute or the element of.
        OpCode::WrapVarRef { .. } | OpCode::MarkRwArgRefContext { .. } => {
            let call = consuming_call(body, at)?;
            // The Hash of `%h{$k}:p` is read, not bound.
            if matches!(body.ops.get(at), Some(OpCode::WrapVarRef { .. }))
                && super::vm_spec_body_shape::subscript_adverb_call(body, call).is_some()
            {
                return Some(SOp::Nop);
            }
            sub_call_op(body, call)?;
            Some(SOp::ValueArg(u16::try_from(call).ok()?))
        }
        _ => None,
    }
}

/// The `CallFunc` that takes the value on top of the stack at op `at`, when
/// only plain argument expressions stand between them.
// Cost: O(a), a = the ops in between.
pub(super) fn consuming_call(body: &CompiledCode, at: usize) -> Option<usize> {
    // The values above and including this one.
    let mut held = 1usize;
    for (ip, op) in body.ops.iter().enumerate().skip(at + 1) {
        match op {
            OpCode::GetLocal(_)
            | OpCode::GetCodeVarLocal { .. }
            | OpCode::GetLexFree { .. }
            | OpCode::GetBareWord(..)
            | OpCode::LoadConst(_)
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::LoadNil => held += 1,
            OpCode::ContainerizePair
            | OpCode::Decont
            | OpCode::DerefContainer
            | OpCode::DerefResult
            | OpCode::WrapVarRef { .. }
            | OpCode::MarkRwArgRefContext { .. }
            | OpCode::ResolveAttrRwCandidate(_)
            | OpCode::LexImportBuiltinOp { .. } => {}
            // The receiver's place takes the result.
            OpCode::CallMethod { arity, .. } | OpCode::CallMethodMut { arity, .. } => {
                held = held.checked_sub(*arity as usize).filter(|h| *h > 0)?;
            }
            OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::IntDiv
            | OpCode::NativeIntArithmetic { .. }
            | OpCode::Index { .. }
            | OpCode::IndexArgRef(..) => held = held.checked_sub(1).filter(|h| *h > 0)?,
            // The prefix stands for the call it belongs to.
            OpCode::LexImportCall { .. } => match body.ops.get(ip + 1)? {
                OpCode::CallFunc { arity, .. } if *arity as usize >= held => return Some(ip),
                OpCode::CallFunc { .. } => {}
                _ => return None,
            },
            OpCode::CallFunc { arity, .. } | OpCode::CallFuncNamed { arity, .. } => {
                let arity = *arity as usize;
                if arity >= held {
                    return Some(ip);
                }
                held = held + 1 - arity;
            }
            _ => return None,
        }
    }
    None
}

impl Interpreter {
    /// The routine the `CallFunc` at body op `at` runs, as the light-call
    /// cache names it, with the name and package it resolves under.
    // Cost: O(1), the cache's probes.
    fn spec_sub_callee(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        fns: &CompiledFns,
    ) -> Option<(Arc<CompiledFunction>, Symbol, Symbol)> {
        #[cfg(feature = "jit")]
        {
            let Some(OpCode::CallFunc { name_idx, .. }) = run.body.ops.get(usize::from(at)) else {
                return None;
            };
            self.sync_world_wraps();
            self.sync_world_tokens();
            // (`sub_call_op` compiles no named or slipped argument.)
            self.light_cache_callee(run.body, *name_idx, None, fns)
        }
        #[cfg(not(feature = "jit"))]
        {
            let _ = (run, at, fns);
            None
        }
    }

    /// `ValueArg` for the call at body op `at`: `Some` when its callee binds
    /// this argument's value and not its variable.
    // Cost: O(1), the cache's probes.
    pub(super) fn spec_value_arg(&mut self, run: &SpecRun<'_>, at: u16) -> Option<()> {
        if let Some(OpCode::LexImportCall { .. }) = run.body.ops.get(usize::from(at)) {
            return self.spec_import_value_arg(run, at);
        }
        if let Some(OpCode::CallFunc { name_idx, .. }) = run.body.ops.get(usize::from(at)) {
            if let Some(r) = run.body.lexical_routine_at(*name_idx) {
                return self.spec_lexical_binds_values(r);
            }
            if self.spec_name_is_builtin(run.body, *name_idx)
                || self.site_is_plain_builtin(run.body, *name_idx)
            {
                return Some(());
            }
        }
        let no_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&no_fns);
        if let Some(OpCode::CallFuncNamed { name_idx, .. }) = run.body.ops.get(usize::from(at)) {
            let cf = self.named_light_callee(run.body.const_sym(*name_idx), fns)?;
            return (!cf
                .param_defs
                .iter()
                .any(|pd| pd.sigilless || pd.is_raw_scalar()))
            .then_some(());
        }
        let Some((cf, ..)) = self.spec_sub_callee(run, at, fns) else {
            return self.spec_named_sub_takes_values(run, at);
        };
        (!cf.has_rw_positional_param && !cf.has_raw_positional_param).then_some(())
    }

    /// The constant `name_idx` of `body` names a `pure_builtin` that no
    /// routine or `&name` binding hides here.
    // Cost: O(1), a memo per name and package under the routine table's and the
    // module world's generations; the routine probe on a miss.
    fn spec_name_is_builtin(&mut self, body: &CompiledCode, name_idx: u32) -> bool {
        let name = body.const_sym(name_idx);
        if !(pure_builtin(name, 1) || pure_builtin(name, 2))
            || self.name_caches_skipped(name)
            || name.with_str(|n| self.env().frame_activation_binds_routine(n))
            || body.may_declare_static_view_routine()
        {
            return false;
        }
        self.sync_world_wraps();
        self.sync_world_tokens();
        let generation = self
            .types
            .routines()
            .functions_version()
            .wrapping_add(self.plain_call_world_gen());
        let key = (name, self.current_package_sym());
        if let Some(known) = self.caches.spec_builtin_names.get(generation, &key) {
            return *known;
        }
        // A wrap moves the wrap tables' generation, part of the key's.
        let builtin = !self.dispatch.routine_name_ever_wrapped(name)
            && !name.with_str(|n| self.has_function(n));
        self.caches
            .spec_builtin_names
            .insert(generation, key, builtin);
        builtin
    }

    /// `CallPure`: the built-in function at body op `at` of the plain numbers
    /// `args`. `None` for any other argument, or a hidden name.
    // Cost: O(1).
    pub(super) fn spec_call_pure(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        args: &[Value],
    ) -> Option<Value> {
        let Some(OpCode::CallFunc {
            name_idx,
            literal_native_args,
            ..
        }) = run.body.ops.get(usize::from(at))
        else {
            return None;
        };
        let plain =
            |v: &Value| v.as_int().is_some() || v.as_num().is_some() || v.as_rat_parts().is_some();
        if !args.iter().all(plain) || !self.spec_name_is_builtin(run.body, *name_idx) {
            return None;
        }
        let name = run.body.const_sym(*name_idx);
        crate::vm::try_native_floor_ceiling(name, args, *literal_native_args)
            .or_else(|| crate::builtins::native_function(name, args))?
            .ok()
    }

    /// `CallSub`: the `CallFunc` at body op `at` on its `arity` arguments.
    /// `None` before the callee ran, with the stack as it was. `marked`: as
    /// `SOp::CallSub` has it.
    // Cost: O(a) beyond the callee, a = arguments.
    pub(super) fn spec_call_sub(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity, marked): (u16, u8, bool),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let op = run.body.ops.get(usize::from(at))?;
        let n = usize::from(arity);
        // As `spec_call_value`: a parkable task root and a pending writeback
        // need the calling frame.
        if !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.dispatch.any_scope_routine_prototype()
        {
            return None;
        }
        // A method without nested routines has no table, as in its frame.
        let no_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&no_fns);
        let OpCode::CallFunc {
            name_idx,
            arg_sources_idx,
            literal_native_args,
            static_arg_types,
            ..
        } = op
        else {
            return self.spec_call_by_name(run, at, fns, (stack, n), (stores, effected));
        };
        if let Some(r) = run.body.lexical_routine_at(*name_idx) {
            return self.spec_call_lexical(run, (at, r), fns, (stack, n), (stores, effected));
        }
        let Some((cf, name, package)) = self.spec_sub_callee(run, at, fns) else {
            if self.site_is_plain_builtin(run.body, *name_idx) {
                return self.spec_call_builtin(run, (at, *name_idx), (stack, n), stores, effected);
            }
            if marked {
                self.spec_named_sub_takes_values(run, at)?;
            }
            return self.spec_call_by_name(run, at, fns, (stack, n), (stores, effected));
        };
        let args = stack.top(n)?;
        if cf.param_defs.is_empty()
            || cf.has_rw_positional_param
            || cf.has_raw_positional_param
            || args.iter().any(|a| {
                a.is_any_pair_value()
                    || a.passes_junction()
                    || super::vm_call_helpers::bound_proxy(a).is_some()
            })
            || (cf.light_full_arity_only
                && !super::vm_call_eligibility::positional_light_full_arity_call(&cf, n, args))
            || !super::vm_light_aggregate_params::positional_light_aggregate_args_admitted(
                &cf, args,
            )
            || !self.light_nominal_args_admitted(&cf, args, false)
        {
            return None;
        }
        // A body that only computes on machine integers has no effect.
        #[cfg(feature = "jit")]
        if let Some(v) = self.int_leaf_sub_value(&cf, args) {
            stack.pop_n(n)?;
            stack.push(v)?;
            return Some(Step::Next);
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        // The result is read from the body's own stack, where no later call
        // settles a Scalar it still owes.
        let mut static_args = StaticCallSite::of(run.body, *static_arg_types);
        static_args.owed_arg_result = false;
        // (`sub_call_op` compiles no named or slipped argument.)
        let kinds = Default::default();
        let site = CallSite::of_op(static_args, *arg_sources_idx, kinds, *literal_native_args);
        if let Some(done) = self.spec_enter_sub((&site, &cf), name, fns, n, stack) {
            return self.spec_sub_done(done, stack);
        }
        let args = stack.pop_n(n)?;
        let base = self.stack.len();
        self.stack.extend(args);
        let done = match self.try_call_kernel(&cf, name, package, n) {
            Some(v) => Ok(v),
            None => {
                let chunk = match cf.trir {
                    Some(_) => self.try_call_trir(&cf, base, None, fns),
                    None => None,
                };
                match chunk {
                    Some(done) => done,
                    None => self.call_compiled_function_positional_light_at(
                        &cf,
                        base,
                        fns,
                        (name.as_str(), name),
                        None,
                        &site,
                    ),
                }
            }
        };
        self.stack.truncate(base);
        self.spec_sub_done(done, stack)
    }

    /// The step after a sub call that ended with `done`.
    // Cost: O(1).
    pub(super) fn spec_sub_done(
        &self,
        done: Result<Value, RuntimeError>,
        stack: &mut SpecStack,
    ) -> Option<Step> {
        match done {
            Ok(v) => stack.push(v)?,
            Err(e) => return Some(Step::Err(e)),
        }
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }

    /// Loop `l`, about to start on its source on top of `stack`, is long and
    /// has a kernel the frame's loop op enters.
    // Cost: O(1); O(s) for a long loop, s = the code's loop sites.
    pub(super) fn spec_loop_is_kernels(&self, run: &SpecRun<'_>, l: u8, stack: &SpecStack) -> bool {
        use super::vm_spec_body_loop::LoopSource;
        let Some(lp) = run.spec.loops.get(usize::from(l)) else {
            return false;
        };
        let trips = match lp.source {
            LoopSource::Upto => stack.peek(0).and_then(Value::as_int),
            LoopSource::Span { .. } => stack
                .peek(0)
                .and_then(Value::as_int)
                .zip(stack.peek(1).and_then(Value::as_int))
                .map(|(end, start)| end.saturating_sub(start)),
            LoopSource::Array
            | LoopSource::Kv
            | LoopSource::Reversed
            | LoopSource::Sorted
            | LoopSource::Values => {
                stack.peek(0).and_then(|list| {
                    // Another thread may be restructuring the Array (ADR-0068).
                    let _structure =
                        crate::value::container_lock::ContainerStructGuard::acquire_for(None, list);
                    i64::try_from(list.as_list_items()?.len()).ok()
                })
            }
            // Unknown until it runs (`spec_while_is_kernels`), or no kernel's.
            LoopSource::While { .. } | LoopSource::Keys | LoopSource::SortedKeys => None,
        };
        trips.is_some_and(|n| n >= KERNEL_LOOP_TRIPS) && loop_has_kernel(run.body, lp.loop_ip)
    }

    /// The running `while` loop `l` has turned out long, and has a kernel.
    // Cost: O(1); O(s) once per loop run, s = the code's loop sites.
    pub(super) fn spec_while_is_kernels(&self, run: &SpecRun<'_>, l: u8, lr: &LoopRun) -> bool {
        use super::vm_spec_body_loop::LoopSource;
        run.spec.loops.get(usize::from(l)).is_some_and(|lp| {
            matches!(lp.source, LoopSource::While { .. })
                && lr.counters[usize::from(l)].0 == KERNEL_WHILE_TRIPS
                && loop_has_kernel(run.body, lp.loop_ip)
        })
    }
}

/// A frame has compiled a kernel for the loop op at `loop_ip` of `body`.
// Cost: O(s), s = the code's loop sites.
fn loop_has_kernel(body: &CompiledCode, loop_ip: u32) -> bool {
    #[cfg(feature = "jit")]
    {
        super::vm_kernel::kernels_enabled()
            && body.jit.loop_kernels.sites.lock().is_ok_and(|sites| {
                sites
                    .iter()
                    .any(|s| s.ip == loop_ip && s.variants.iter().any(|(_, k)| k.is_some()))
            })
    }
    #[cfg(not(feature = "jit"))]
    {
        let _ = (body, loop_ip);
        false
    }
}
