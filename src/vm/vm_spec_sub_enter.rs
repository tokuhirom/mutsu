//! A sub call from one compiled body straight into the sub's own (ADR-23196
//! C1): the callee reads its arguments where the caller's operands lie, as
//! `vm_spec_call_direct` does for a method. The light call would copy them to
//! the VM's stack and from there into the run's vector.

use super::vm_call_eligibility::LightBindTrust;
use super::vm_call_light::arg_binding_value;
use super::vm_spec_body::SOp;
use super::vm_spec_exec::SpecStack;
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

/// `%h<k>` or `@a[$i]` as an argument of a sub called by name (`IndexArgRef`
/// at body op `at`): the check that the callee binds its value, then the
/// read. The check leaves the operands alone, so the frame can run the op when
/// either stops.
// Cost: O(a), a = the ops of the call's arguments after `at`.
pub(super) fn sub_index_arg(body: &CompiledCode, at: usize) -> Option<(SOp, SOp)> {
    let OpCode::IndexArgRef(m) = body.ops.get(at)? else {
        return None;
    };
    if !matches!(m.mark.callee, crate::opcode::RwArgCallee::Named { .. }) {
        return None;
    }
    // The op takes two operands and leaves the argument.
    let call = consuming_call(body, at)?;
    sub_call_op(body, call)?;
    let read = if m.is_positional {
        SOp::Index
    } else {
        SOp::IndexKey
    };
    Some((SOp::ValueArg(u16::try_from(call).ok()?), read))
}

impl Interpreter {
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
