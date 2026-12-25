//! Calls of leaf methods from a compiled body, made without a call
//! (ADR-22989 N4, first slice).
//!
//! A method call of a specialized body (`SOp::Call`) replays the site's call
//! plan, which prepares for a callee that runs user code: the caller's own
//! routine frame, the argument vector, the pending-argument state, the
//! deferral frame. A callee whose plan holds a method kernel or a leaf
//! specialized body (`ops_are_leaf`) looks at none of them: it computes a
//! value from its receiver and its arguments, or gives up having changed
//! nothing. [`Interpreter::spec_leaf_call`] runs such a callee on the
//! caller's operand stack.
//!
//! The caller's routine frame is what a callee's backtrace, `callframe` and
//! private-method checks see, so a body whose only calls are such leaves
//! needs none. [`LazyFrame`] defers the push to the first call that is
//! really made.
//!
//! Such a body needs no more of its own call site than a leaf does, so it
//! runs *light* ([`SpecRun::light`]): off the caller's operands, with no call
//! prepared, and its calls run light below it, `LIGHT_DEPTH` deep. A light
//! run that meets a call it has to really make gives up. It has changed
//! nothing by then (its own stores wait for its end, and a callee that stores
//! is one of the calls to make), so the call is made again in full. A body
//! that keeps meeting such a call stops being run light
//! (`SpecBody::light_ready`).

use super::vm_method_call_plan::MethodCallPlan;
use super::vm_spec_exec::SpecRun;
use super::*;
use std::cell::Cell;
use std::sync::atomic::Ordering::Relaxed;

/// How deep light runs nest below a call site. A method that calls itself
/// gives up at this depth, and is made in full there.
pub(super) const LIGHT_DEPTH: u8 = 3;

/// The light runs in a row that may give up before a body is no longer
/// tried.
pub(super) const MAX_LIGHT_MISSES: u32 = 8;

/// The routine frame of a running method body, pushed by the first call that
/// needs it.
pub(super) struct LazyFrame<'a> {
    plan: &'a MethodCallPlan,
    method: Symbol,
    pushed: Cell<bool>,
}

impl<'a> LazyFrame<'a> {
    // Cost: O(1).
    pub(super) fn new(plan: &'a MethodCallPlan, method: Symbol) -> Self {
        Self {
            plan,
            method,
            pushed: Cell::new(false),
        }
    }

    /// Whether a call pushed the frame, which the body's end then pops.
    // Cost: O(1).
    pub(super) fn is_pushed(&self) -> bool {
        self.pushed.get()
    }
}

/// What a leaf callee does.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Leaf {
    /// Computes a value.
    Pure,
    /// Also stores into its receiver's attributes, all of them or none.
    Stores,
}

/// Whether `plan`'s callee is a leaf, and which. With `nest`, a body that may
/// run light counts as one.
// Cost: O(1).
pub(super) fn leaf_callee(plan: &MethodCallPlan, nest: bool) -> Option<Leaf> {
    if !plan.lean || plan.container_params || plan.named_slurpy || plan.array_slurpy.is_some() {
        return None;
    }
    let stores = match (&plan.kernel, &plan.kernel_body) {
        (Some(kernel), Some(_)) if !kernel.disabled.load(Relaxed) => kernel.stores,
        (Some(_), Some(_)) => return None,
        _ => {
            let spec = plan.spec.get()??;
            if !(spec.is_leaf() || nest && spec.light_ready()) || spec.disabled.load(Relaxed) {
                return None;
            }
            spec.stores
        }
    };
    Some(if stores { Leaf::Stores } else { Leaf::Pure })
}

impl Interpreter {
    /// Push the routine frame of the running body if it is still owed: every
    /// path of a body that prepares a call does this first. `None`: the run
    /// is a light one, which makes no such call.
    // Cost: O(1).
    #[inline]
    pub(super) fn spec_ensure_frame(&mut self, run: &SpecRun<'_>) -> Option<()> {
        if run.light.is_some() {
            return None;
        }
        if let Some(frame) = run.frame
            && !frame.pushed.replace(true)
        {
            self.push_spec_routine((frame.plan, frame.method), run.receiver);
        }
        Some(())
    }

    /// Run the compiled body of `plan` where no call is prepared
    /// (`SpecBody::light_ready`), with `depth` more such runs allowed below
    /// it. `None`: it met a call that has to be really made, or bailed;
    /// nothing was changed.
    // Cost: O(n), n = body ops and those of its light callees.
    #[inline]
    pub(super) fn run_light_method_spec(
        &mut self,
        (plan, method_sym): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
        depth: u8,
    ) -> Option<Result<Value, RuntimeError>> {
        self.run_planned_method_spec(
            (plan, method_sym),
            target,
            args,
            &mut None,
            (&mut None, Some(depth)),
        )
    }

    /// `target.method(args)` through `plan` when its callee is a leaf: its
    /// value, and whether it stored into the receiver. `None`: it is not
    /// one, or it gave up; nothing was changed, and the call is made as any
    /// other.
    // Cost: O(1) beyond the callee.
    pub(super) fn spec_leaf_call(
        &mut self,
        run: &SpecRun<'_>,
        (plan, method): (&MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
    ) -> Option<(Value, bool)> {
        let depth = match run.light {
            None => LIGHT_DEPTH,
            Some(left) => left.saturating_sub(1),
        };
        let stores = leaf_callee(plan, depth > 0)? == Leaf::Stores;
        // A light run has to be able to give up later on.
        if (stores && run.light.is_some())
            // The class a private method may be called from is the running
            // method's, which is on the class stack only with its frame.
            || (plan.private && !(run.target.receiver && plan.owner == run.target.owner))
        {
            return None;
        }
        let peek = target.as_instance()?;
        if super::vm_method_call_attrs::CallAttrs::Cell(&peek.attributes).has_alias_meta() {
            return None;
        }
        // The callee's own `use fatal` state, as the replay sets it.
        let fatal = plan
            .def
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.method_fatal_pragma);
        let saved = std::mem::replace(&mut self.module.lexical_fatal_mode, fatal);
        let result = if plan.kernel.is_some() && plan.kernel_body.is_some() {
            self.try_planned_method_kernel((plan, method), target, args, &mut None, &mut None)
        } else {
            self.run_light_method_spec((plan, method), target, args, depth)
        };
        self.module.lexical_fatal_mode = saved;
        // A leaf raises nothing; were it to, the call made in full raises it
        // again with its frames in place.
        Some((result?.ok()?, stores))
    }
}
