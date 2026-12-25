//! A method-call site whose plan carries a method kernel runs the kernel
//! straight off the operand stack (#18267, O2 call plan).
//!
//! A site-cache plan hit (`run_method_site_ic_plan`) prepares a call for the
//! frame it may need: it decodes the call site's argument sources, moves the
//! arguments into a `Vec`, records the sources as pending for the binder,
//! enters the method-call depth and runs `run_method_call_plan`, which then
//! re-checks the plan's per-call gates before it tries the kernel. On
//! `method-call` that wrapping cost ~1.2k instructions around a ~2k kernel.
//!
//! A kernel needs none of it: it binds nothing, reads no argument source and
//! cannot call back into user code. So this lane checks the same gates the
//! plan replay checks before its kernel, in front of the preparation, and
//! runs the kernel on the arguments where they lie.
//!
//! # Why the lane answers exactly what the replay would
//!
//! The lane runs only where `run_method_call_plan` would have reached its
//! kernel with the same arguments:
//!
//! * the plan is lean and has neither a container parameter, a `*%h` nor a
//!   private method, so the replay's per-call checks before the kernel are
//!   `has_alias_meta`, `slot_frame_entry_ok` and `lean_args_ok`, all re-asked
//!   here;
//! * every argument is a plain instance of exactly the class its plan key
//!   names (the replay's own key comparison for such arguments), so no
//!   `VarRef`, no spread and no value that needs hllizing reaches it, and the
//!   argument-source decode the replay makes has nothing to say about them.
//!
//! A kernel bail leaves the stack untouched, and the call takes the ordinary
//! replay, which tries the kernel again before its frame: a bail costs one
//! more kernel attempt, never a different answer. On success the lane does
//! the replay's exit bookkeeping: the pending argument sources, the rw
//! writeback list and the constraint-recheck flag are cleared exactly as the
//! kernel arm and the site's exit clear them.

use super::*;

impl Interpreter {
    /// Run `plan`'s kernel for the call at `code.ops[ip]` (whose arity is
    /// `arity` and whose receiver class matched the site entry). `None`:
    /// the lane does not apply or the kernel bailed, and nothing changed.
    // Cost: O(a + k), a = arguments, k = kernel ops.
    pub(super) fn try_method_site_ic_kernel(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arity: usize,
        arg_keys: &[Symbol],
        plan: &super::vm_method_call_plan::MethodCallPlan,
    ) -> Option<()> {
        // Refuse before lending the stack out: a site whose plan has no kernel
        // to run, or a process with kernels off, costs only these reads.
        let picked = super::vm_method_call_plan_where::pick_guarded_ref(
            plan,
            self.stack.get(self.stack.len().checked_sub(arity)?..)?,
        )?;
        if picked.kernel.is_none() {
            return self.try_method_site_ic_spec(code, ip, arity, arg_keys, picked);
        }
        let (kernel, _) = Self::method_site_ic_kernel_of_any(arity, arg_keys, picked)?;
        if kernel.disabled.load(std::sync::atomic::Ordering::Relaxed)
            || !super::vm_method_kernel_run::kernels_on()
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        // The kernel reads the receiver and the arguments where they lie on
        // the operand stack. The stack is lent out for the attempt (a kernel
        // op neither pushes nor pops: it reads attribute cells and the
        // accessor lane) and put back before anything else runs.
        let stack = std::mem::take(&mut self.stack);
        let value = self.method_site_ic_kernel_value(arity, arg_keys, picked, &stack[target_idx..]);
        self.stack = stack;
        let value = value?;
        self.finish_method_site_ic_kernel(code, ip, target_idx, value);
        Some(())
    }

    /// The kernel lane for a plan whose method has a compiled body of the
    /// specializing tier instead of a kernel (ADR-22739 S2): run it on the
    /// arguments where they lie, under the conditions the kernel lane asks.
    /// Only a light body takes the lane (`SpecBody::light_ready`): like a
    /// kernel, it binds nothing, reads no argument source and runs no user
    /// code but other light bodies, so the replay's call preparation has
    /// nothing to give it. The body itself
    /// asks the replay's per-call gates (`try_planned_method_spec`). `None`:
    /// the lane does not apply or the body bailed, and nothing changed.
    // Cost: O(a + n), a = arguments, n = body ops.
    fn try_method_site_ic_spec(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arity: usize,
        arg_keys: &[Symbol],
        plan: &super::vm_method_call_plan::MethodCallPlan,
    ) -> Option<()> {
        let spec = plan.spec.get().flatten()?;
        if !spec.light_ready()
            || spec.disabled.load(std::sync::atomic::Ordering::Relaxed)
            || !plan.lean
            || plan.private
            || plan.container_params
            || plan.named_slurpy
            || arg_keys.len() != arity
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let (target, args) = self.stack.get(target_idx..)?.split_first()?;
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        if !args
            .iter()
            .zip(arg_keys)
            .all(|(arg, key)| direct_arg_keyed(arg, *key))
            || super::vm_method_call_attrs::CallAttrs::Cell(&attributes).has_alias_meta()
        {
            return None;
        }
        let method = match code.ops.get(ip)? {
            OpCode::CallMethod {
                name_idx,
                modifier_idx,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                modifier_idx,
                ..
            } => super::vm_method_site_ic_late::site_method_sym(code, *name_idx, *modifier_idx)?,
            _ => return None,
        };
        // Lent out for the attempt, as for a kernel.
        let stack = std::mem::take(&mut self.stack);
        let (target, args) = stack[target_idx..].split_first()?;
        let value = self.run_light_method_spec(
            (plan, method),
            target,
            args,
            super::vm_spec_leaf_call::LIGHT_DEPTH,
        );
        self.stack = stack;
        // A light body prepares no call, so it neither fails nor stops: its run
        // gives a value or bails with nothing changed.
        let value = value?.ok()?;
        self.finish_method_site_ic_kernel(code, ip, target_idx, value);
        Some(())
    }

    /// `plan`'s kernel and its slot body, when the kernel lane may try them
    /// for a call of arity `arity` with argument keys `arg_keys` (the plan's
    /// own conditions; `try_method_kernel` asks whether kernels may run).
    // Cost: O(1).
    #[inline]
    #[cfg(feature = "jit")]
    pub(super) fn method_site_ic_kernel_of<'p>(
        arity: usize,
        arg_keys: &[Symbol],
        plan: &'p super::vm_method_call_plan::MethodCallPlan,
    ) -> Option<(&'p super::vm_method_kernel::MethodKernel, &'p CompiledCode)> {
        // A guarded plan (`vm_method_call_plan_where`) is replayed only past
        // its guard, which a caller running the kernel on the type keys alone
        // (a loop or JIT arm) does not ask; nor does it do a plan's per-call
        // work on the arguments.
        if plan.where_guard.is_some() || plan.per_call_args {
            return None;
        }
        Self::method_site_ic_kernel_of_any(arity, arg_keys, plan)
    }

    /// [`Self::method_site_ic_kernel_of`] for a plan whose guard, if any, the
    /// caller has already found holding.
    // Cost: O(1).
    #[inline]
    fn method_site_ic_kernel_of_any<'p>(
        arity: usize,
        arg_keys: &[Symbol],
        plan: &'p super::vm_method_call_plan::MethodCallPlan,
    ) -> Option<(&'p super::vm_method_kernel::MethodKernel, &'p CompiledCode)> {
        let (Some(kernel), Some(body)) = (&plan.kernel, plan.kernel_body.as_deref()) else {
            return None;
        };
        if !plan.lean
            || plan.private
            || plan.container_params
            || plan.named_slurpy
            || arg_keys.len() != arity
        {
            return None;
        }
        Some((kernel, body))
    }

    /// The kernel lane's answer for the call of arity `arity` on `operands`
    /// (the receiver, then the arguments), wherever the caller keeps them:
    /// the operand stack here, the local slots in the borrowed call
    /// (`vm_borrowed_call`, ADR-19599 D1). `None`: the lane does not apply
    /// or the kernel bailed, and nothing changed.
    // Cost: O(a + k), a = arguments, k = kernel ops.
    pub(super) fn method_site_ic_kernel_value(
        &mut self,
        arity: usize,
        arg_keys: &[Symbol],
        plan: &super::vm_method_call_plan::MethodCallPlan,
        operands: &[Value],
    ) -> Option<Value> {
        if operands.len() != arity + 1 {
            return None;
        }
        // A guarded plan's chain answers with the plan whose guard holds.
        let plan = super::vm_method_call_plan_where::pick_guarded_ref(plan, &operands[1..])?;
        let (kernel, body) = Self::method_site_ic_kernel_of_any(arity, arg_keys, plan)?;
        self.method_site_ic_kernel_on(kernel, body, plan, operands, arg_keys)
    }

    /// A kernel answered the call at `code.ops[ip]` whose receiver is at
    /// `target_idx`: replace the receiver and the arguments with `value`, and
    /// make the exit bookkeeping of the replay the kernel stands for.
    // Cost: O(a), a = arguments dropped.
    pub(super) fn finish_method_site_ic_kernel(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        target_idx: usize,
        value: Value,
    ) {
        self.sync_source_line(code, ip);
        self.stack.truncate(target_idx);
        self.stack.push(value);
        self.method_site_ic_kernel_exit(code);
    }

    /// The exit effects of an answered kernel call in `code`: the site's
    /// entry effects (`run_method_site_ic_plan`), the kernel arm's
    /// (`run_method_call_plan`) and the site's exit. Runs once the call's
    /// value is on the stack and every operand is back where it lives.
    // Cost: O(1) unless a writeback or a pending local update is recorded.
    pub(super) fn method_site_ic_kernel_exit(&mut self, code: &CompiledCode) {
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.discard_pending_call_arg_sources();
        self.dispatch.call_arg_source_slots.clear();
        self.coherence.pending_rw_writeback_sources.clear();
        self.apply_pending_rw_writeback(code);
        self.drain_pending_local_updates_after_call(code);
    }

    /// The kernel attempt on `operands` (the receiver, then the arguments):
    /// each argument a plain instance of exactly the class its key names,
    /// the replay's gates before its kernel, then the kernel.
    // Cost: O(a + k), a = arguments, k = kernel ops.
    fn method_site_ic_kernel_on(
        &mut self,
        kernel: &super::vm_method_kernel::MethodKernel,
        body: &CompiledCode,
        plan: &super::vm_method_call_plan::MethodCallPlan,
        operands: &[Value],
        arg_keys: &[Symbol],
    ) -> Option<Value> {
        let (target, args) = operands.split_first()?;
        if !args
            .iter()
            .zip(arg_keys)
            .all(|(arg, key)| direct_arg_keyed(arg, *key))
        {
            return None;
        }
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        if super::vm_method_call_attrs::CallAttrs::Cell(&attributes).has_alias_meta()
            || !self.slot_frame_entry_ok(&plan.slot_atomic_names)
            || !self.lean_args_ok(&plan.def, args)
        {
            return None;
        }
        self.try_method_kernel(kernel, body, target, &plan.filled_args(args))
    }
}

/// Whether the argument `arg` is one the entry's argument key `key` was
/// recorded for, read on its tag alone: a plain object of exactly that
/// class, or a plain `Int`, `Num` or `Str` (no container, no allomorph, no
/// subclass instance) under its own type name, which is the key
/// `multi_arg_type_keys` gives such a value. Anything else declines the
/// direct path, and the site cache asks the full question.
// Cost: O(1).
#[inline]
pub(super) fn direct_arg_keyed(arg: &Value, key: Symbol) -> bool {
    match arg.plain_instance_class() {
        Some(class) => class == key,
        None => match arg.view() {
            ValueView::Int(_) => key == crate::sym!("Int"),
            ValueView::Num(_) => key == crate::sym!("Num"),
            ValueView::Str(_) => key == crate::sym!("Str"),
            _ => false,
        },
    }
}
