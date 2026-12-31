//! The method-call site inline cache (`vm_method_site_ic`) for private calls
//! and for plans decided at the plain-method lane's late gate.
//!
//! A private call (`self!m(...)`) carries the `!` modifier, which the site
//! cache used to refuse outright, and it never takes the early plain-method
//! lane (that lane serves bare names only). So every call of a private
//! method walked the opcode's whole probe stretch to the late gate, recomputed
//! the lane key (one type key per argument) and probed two tables before the
//! planned call ran: ~5k instructions of a ~12k empty private call. The late
//! gate now records its plan for the site, and the site's entry is keyed on
//! the `!`-prefixed name the plan and the lane key already use.
//!
//! # Why a private entry is as sound as a public one
//!
//! * A private method is not inherited: an unqualified `self!m` names the
//!   calling class's own `!m`. The plan table refuses to plan a call whose
//!   receiver MRO declares two `!m`s (`install_method_call_plan`), so a
//!   planned private call has one possible target per receiver class.
//! * Permission depends on the calling context, not on the class: the replay
//!   (`run_method_call_plan`) re-asks `can_fast_dispatch_private_method_vm`
//!   on every call and takes the full path for a caller the private
//!   dispatch arm would refuse.
//! * No method kernel or JIT arm runs a private plan (`plan.private` is
//!   refused by both), so every hit goes through that replay.

use super::*;

/// The method symbol a site's entry is keyed on: the bare name (also for an
/// optional call, the `?` modifier), or for a private call (the `!`
/// modifier) the `!`-prefixed name. Every other modifier (`.^m`, `.+m`,
/// `.*m`) takes no entry.
// Cost: O(1): one constant read and, for a private call, one memo probe.
pub(super) fn site_method_sym(
    code: &CompiledCode,
    name_idx: u32,
    modifier_idx: Option<u32>,
) -> Option<Symbol> {
    let name = code.const_sym(name_idx);
    match modifier_idx {
        None => Some(name),
        Some(idx) if code.const_sym(idx) == crate::sym!("!") => Some(
            crate::vm::vm_call_helpers::modified_method_sym(Some("!"), name),
        ),
        // `.?name` dispatches `name` itself; only a miss differs, and an
        // entry is recorded from a call that found the method
        // ([`Interpreter::try_method_site_ic`] still maps a miss to `Nil`).
        Some(idx) if code.const_sym(idx) == crate::sym!("?") => Some(name),
        Some(_) => None,
    }
}

impl Interpreter {
    /// The late gate of the plain-method lane answered this call with `plan`
    /// for `lane_key`: record it for the armed site, if the receiver is an
    /// instance and the call did not ask for a container (an entry never
    /// answers a container request).
    // Cost: O(a) to copy the argument keys, a = arguments; once per site and
    // generation (an armed site is disarmed by its install).
    pub(super) fn note_late_gate_site_plan(
        &mut self,
        lane_key: &crate::runtime::PlainMethodLaneKey,
        target: &Value,
        arity: usize,
        want_ref: bool,
        plan: &std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>,
    ) {
        if want_ref || self.caches.method_site_ic_site.is_none() {
            return;
        }
        if target.is_package_value() {
            self.note_type_object_lane_plan((lane_key.0, lane_key.1), &lane_key.2, arity, plan);
            return;
        }
        if !target.is_instance_value() {
            return;
        }
        self.install_method_site_ic(
            lane_key.0,
            lane_key.1,
            arity,
            super::vm_method_site_ic::MethodSiteIcAction::Plan {
                arg_keys: std::sync::Arc::from(lane_key.2.as_slice()),
                plan: std::sync::Arc::clone(plan),
            },
        );
    }

    /// [`Self::method_site_ic_hit`], also for a `CallMethod` whose own
    /// `MarkAccessorRefContext` asks for the callee's container
    /// (`self.w * self.w` beside a setter of `w`, in a slot frame).
    ///
    /// Such a site is marked on every run, so its entry was recorded by a call
    /// that asked too, after every probe that reads the request had declined.
    /// A user method's call never sees the request (#18267), so a `Plan` entry
    /// replays without it; any other entry, and a miss, leave it to the full
    /// path.
    // Cost: O(1) on top of `method_site_ic_hit`: a marked call probes the
    // entry twice.
    pub(super) fn method_site_ic_marked_hit(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        key: (usize, u32),
        shape: (Symbol, usize, bool),
    ) -> Option<Result<(), RuntimeError>> {
        if !self.accessor_ref().get() {
            return self.method_site_ic_hit(code, ip, key, shape);
        }
        let (_, arity, mutating) = shape;
        let marked = !mutating
            && ip
                .checked_sub(1)
                .is_some_and(|at| matches!(code.ops[at], OpCode::MarkAccessorRefContext));
        if !marked {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let class = self.stack[target_idx].as_instance()?.class_name;
        let planned = self
            .caches
            .method_site_ic
            .get(&(key.0, key.1, class))
            .is_some_and(|entry| {
                matches!(
                    entry.action,
                    super::vm_method_site_ic::MethodSiteIcAction::Plan { .. }
                )
            });
        if !planned {
            return None;
        }
        self.accessor_ref().set(false);
        let hit = self.method_site_ic_hit(code, ip, key, shape);
        if hit.is_none() {
            self.accessor_ref().set(true);
        }
        hit
    }
}
