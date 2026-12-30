//! A sub call from one compiled body straight into the sub's own (ADR-23196
//! C1): the callee reads its arguments where the caller's operands lie, as
//! `vm_spec_call_direct` does for a method. The light call would copy them to
//! the VM's stack and from there into the run's vector.

use super::vm_call_eligibility::LightBindTrust;
use super::vm_call_light::arg_binding_value;
use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::vm_spec_sub_call::{consuming_call, sub_call_op};
use super::*;
use std::borrow::Cow;
use std::sync::atomic::Ordering::Relaxed;

/// `WrapVarRef` at body op `at` and the call right after it, whose last
/// argument it wraps, as one op: the call looks its callee up anyway.
// Cost: O(1).
pub(super) fn marked_call(body: &CompiledCode, at: usize) -> Option<SOp> {
    let (OpCode::WrapVarRef { .. }, OpCode::CallFunc { name_idx, .. }) =
        (body.ops.get(at)?, body.ops.get(at + 1)?)
    else {
        return None;
    };
    match sub_call_op(body, at + 1)? {
        SOp::CallSub { at, arity, .. } if body.lexical_routine_at(*name_idx).is_none() => {
            Some(SOp::CallSub {
                at,
                arity,
                marked: true,
            })
        }
        _ => None,
    }
}

/// `%h<k>` or `@a[$i]` as an argument of a sub called by name, of a private
/// code attribute or of a code parameter (`IndexArgRef` at body op `at`): the check that the callee binds its value, then the
/// read. The check leaves the operands alone, so the frame can run the op when
/// either stops.
// Cost: O(a), a = the ops of the call's arguments after `at`.
pub(super) fn sub_index_arg(
    body: &CompiledCode,
    at: usize,
    code_params: &super::vm_spec_param_code::CodeParams,
) -> Option<(SOp, SOp)> {
    let OpCode::IndexArgRef(m) = body.ops.get(at)? else {
        return None;
    };
    // The op takes two operands and leaves the argument.
    let check = match m.mark.callee {
        crate::opcode::RwArgCallee::Named { .. } => {
            let call = consuming_call(body, at)?;
            sub_call_op(body, call)?;
            SOp::ValueArg(u16::try_from(call).ok()?)
        }
        crate::opcode::RwArgCallee::CodeVar { .. } => {
            super::vm_spec_slip_call::attr_code_arg(body, at, &m.mark.callee, code_params)?
        }
        _ => return None,
    };
    let read = if m.is_positional {
        SOp::Index
    } else {
        SOp::IndexKey
    };
    Some((check, read))
}

impl Interpreter {
    /// The built-in routine the call at body op `at` of constant `name_idx`
    /// is known to reach (`site_is_plain_builtin`), on the `n` arguments on
    /// `stack`. `None` before it ran, with the stack as it was, for arguments
    /// that are no plain values.
    // Cost: O(n) beyond the routine.
    pub(super) fn spec_call_builtin(
        &mut self,
        run: &SpecRun<'_>,
        (at, name_idx): (u16, u32),
        (stack, n): (&mut SpecStack, usize),
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        use super::vm_plain_builtin_call::plain_builtin_takes;
        let name = run.body.const_sym(name_idx);
        if name == crate::sym!("defined") && n == 1 {
            let answer = self.plain_defined(&stack.peek(0)?.deref_container())?;
            stack.set_top(Value::truth(answer))?;
            return Some(Step::Next);
        }
        if !plain_builtin_takes(name, stack.top(n)?) {
            let [arg] = stack.top(n)? else {
                return None;
            };
            let arg = arg.clone();
            let answer = self.collection_routine_answer(name, &arg)?;
            stack.set_top(answer)?;
            return Some(Step::Next);
        }
        // The routine may do something (`srand`), so the body must not run
        // again from its start.
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        let done = crate::builtins::native_function(name, stack.top(n)?)?;
        stack.pop_n(n)?;
        self.spec_sub_done(done, stack)
    }

    /// Run the compiled body of `cf`, called as `name`, on the `n` arguments
    /// on top of `stack`, and take them off. `None`: the call was not made,
    /// and nothing changed; the light call makes it.
    // Cost: O(n) beyond the callee.
    pub(super) fn spec_enter_sub(
        &mut self,
        (site, cf): (&crate::runtime::call_site::CallSite, &CompiledFunction),
        name: Symbol,
        compiled_fns: &CompiledFns,
        n: usize,
        stack: &mut SpecStack,
    ) -> Option<Result<Value, RuntimeError>> {
        // A call that is due for a stack check may grow the stack, which is
        // the light call's (ADR-0100).
        if !Self::sub_spec_settled(cf)
            || cf.trir.is_some()
            || cf.param_defs.len() != n
            || cf.named_call_plan.is_some()
            || cf.positional_prologue().runs(n, true)
            || self.stack_check_countdown == 0
            || self.stack_check_due()
        {
            return None;
        }
        let sub = self.sub_spec_entry(cf);
        let entry = sub.entry()?;
        if entry.compiled_body()?.disabled.load(Relaxed) {
            return None;
        }
        let args = stack.top(n)?;
        // An argument that binds as another value is the light call's.
        if !args
            .iter()
            .all(|a| matches!(arg_binding_value(a), Cow::Borrowed(v) if std::ptr::eq(v, a)))
        {
            return None;
        }
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        let _mark_context_guard = super::vm_call_state_guard::MarkContextGuard::new(self);
        self.record_cf_deprecation(cf);
        let mut resume = None;
        let called = (compiled_fns, name, site.static_args.value_only_result);
        if let Some(done) = self.run_sub_spec(cf, entry, args, called, &mut resume) {
            stack.truncate(stack.len - n);
            return Some(done);
        }
        // The frame makes the call, from the start or from where it stopped.
        let args = stack.pop_n(n)?;
        let base = self.stack.len();
        self.stack.extend(args);
        let done = self
            .call_compiled_function_positional_light_frame::<{ LightBindTrust::None as u8 }>(
                (site, cf),
                base,
                compiled_fns,
                (name.as_str(), name),
                None,
                super::vm_call_light::LightEntry {
                    entered: true,
                    spec_resume: resume,
                    activation: None,
                },
            );
        self.stack.truncate(base);
        Some(done)
    }
}
