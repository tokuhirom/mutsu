//! Closures in the specializing tier (ADR-23196 C2).
//!
//! The light closure call (`vm_closure_light_call`) asks
//! [`Interpreter::try_closure_spec`] once it has admitted the call and bound
//! the arguments into the closure's slots. The compiled body belongs to the
//! closure's code, which every closure made at one place shares: a captured
//! variable is read from the closure being called ([`SOp::Upvalue`],
//! `SpecRun::upvalues`), and whatever uses it checks its kind.
//!
//! A run that stops hands its state to the light call's frame, whose slots
//! already hold the arguments.
//!
//! [`SOp::Upvalue`]: super::vm_spec_body::SOp::Upvalue

use super::vm_spec_body::MAX_SPEC_BAIL_STREAK;
use super::vm_spec_exec::{RunEnd, SpecRun};
use super::vm_spec_run::{SpecResume, SpecStores};
use super::*;
use crate::ast::ParamDef;
use crate::runtime::MethodDef;
use std::sync::atomic::Ordering::Relaxed;

/// What the tier did with a closure call.
pub(super) enum ClosureSpec {
    /// Nothing: the frame runs the body.
    Declined,
    /// The body calls other code, which must see the closure's frame: ask
    /// again once it is open.
    NeedsFrame,
    /// The body ran to its end.
    Done(Result<Value, RuntimeError>),
    /// The frame continues the body from here.
    Stopped(Box<SpecResume>),
}

/// The signature of closure code `cc` as the tier reads one: its parameters
/// are the leading slots, bound before the body starts, so their types and
/// binding forms are settled and only the names matter here.
// Cost: O(p), p = parameters.
pub(super) fn closure_def(cc: &CompiledCode, params: usize) -> MethodDef {
    let names: Vec<String> = cc.locals.iter().take(params).cloned().collect();
    let param_defs: Vec<ParamDef> = names
        .iter()
        .map(|name| ParamDef {
            name: name.clone(),
            slurpy: false,
            ..crate::runtime::implicit_named_slurpy_param()
        })
        .collect();
    super::vm_spec_sub::tier_def(Arc::new(names), Arc::new(param_defs))
}

impl Interpreter {
    /// The specialized run of the light call of the closure `data` (code
    /// `cc`, captures `upvalues`), whose `params` arguments are the leading slots of the frame
    /// just opened. `framed`: the closure's routine frame is open too.
    // Cost: O(n), n = the body ops run, plus the calls they make; the first
    // run after the feedback settles adds the O(n) compile.
    #[inline]
    pub(super) fn try_closure_spec(
        &mut self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        upvalues: &[Option<Value>],
        params: usize,
        compiled_fns: &CompiledFns,
        framed: bool,
    ) -> ClosureSpec {
        #[cfg(feature = "jit")]
        let settled = cc.jit.spec.settled();
        #[cfg(not(feature = "jit"))]
        let settled = false;
        if !settled || !super::vm_spec_tier::spec_tier_enabled() {
            return ClosureSpec::Declined;
        }
        let own = data.compiled_code.as_ref();
        let twins = own
            .into_iter()
            .flat_map(|own| {
                [
                    &own.topic_param_code,
                    &own.topic_call_code,
                    &own.topic_element_code,
                ]
            })
            .filter_map(|twin| twin.get()?.as_ref());
        let Some(cc) = own
            .into_iter()
            .chain(twins)
            .find(|code| std::ptr::eq(code.as_ref(), cc))
        else {
            return ClosureSpec::Declined;
        };
        self.try_settled_closure_spec(data, cc, upvalues, params, compiled_fns, framed)
            .unwrap_or(ClosureSpec::Declined)
    }

    fn try_settled_closure_spec(
        &mut self,
        data: &crate::value::SubData,
        cc: &Arc<CompiledCode>,
        upvalues: &[Option<Value>],
        params: usize,
        compiled_fns: &CompiledFns,
        framed: bool,
    ) -> Option<ClosureSpec> {
        let entry = self.closure_spec_entry(cc, data.package, params);
        let entry = entry.entry()?;
        let tried = entry.cell.get();
        if let Some(body) = tried {
            let spec = body?;
            if spec.disabled.load(Relaxed) {
                return None;
            }
            if !framed && (spec.calls() || !spec.kind_memos.is_empty()) {
                return Some(ClosureSpec::NeedsFrame);
            }
            if !spec
                .entry_tuple
                .iter()
                .zip(self.locals.iter())
                .all(|(kind, arg)| crate::opcode::spec_profile::observed_kind(arg) == *kind)
            {
                super::vm_spec_tier::record_tuple_miss();
                return None;
            }
        }
        if !self.spec_process_gates_ok(&entry.atomic_names) {
            return None;
        }
        let spec = entry.compiled(cc, self.locals.get(..params)?, data.name)?;
        if tried.is_none() && !framed && (spec.calls() || !spec.kind_memos.is_empty()) {
            return Some(ClosureSpec::NeedsFrame);
        }
        // The run owns the arguments; the frame gets them back when it has to
        // go on with the body.
        let mut few = [const { Value::NIL }; 4];
        let mut many = Vec::new();
        let args: &mut [Value] = if params <= few.len() {
            &mut few[..params]
        } else {
            many.resize(params, Value::NIL);
            &mut many
        };
        args.swap_with_slice(self.locals.get_mut(..params)?);
        let run = SpecRun {
            spec,
            target: entry.target(),
            cc,
            body: cc,
            fns: Some(compiled_fns),
            receiver: &Value::NIL,
            args,
            upvalues,
            frame: None,
            light: None,
        };
        // The body stores into no attribute, so nothing is ever buffered.
        let end = self.run_spec_body(&run, &mut SpecStores::new());
        let bailed = matches!(end, RunEnd::Bail);
        let done = match end {
            RunEnd::Value(v) => {
                super::vm_spec_tier::record_entry();
                ClosureSpec::Done(Ok(v))
            }
            RunEnd::Err(e) => ClosureSpec::Done(Err(e)),
            RunEnd::Bail | RunEnd::Stop(_) => {
                if let Some(slots) = self.locals.get_mut(..params) {
                    args.swap_with_slice(slots);
                }
                // Only a bail counts toward giving up, as for a method.
                if bailed
                    && !super::vm_spec_tier::spec_stress()
                    && spec.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_SPEC_BAIL_STREAK
                {
                    spec.disabled.store(true, Relaxed);
                }
                super::vm_spec_tier::record_deopt(super::vm_spec_tier::DeoptReason::Unhandled);
                return match end {
                    RunEnd::Stop(resume) => Some(ClosureSpec::Stopped(resume)),
                    _ => None,
                };
            }
        };
        spec.bail_streak.store(0, Relaxed);
        Some(done)
    }
}
