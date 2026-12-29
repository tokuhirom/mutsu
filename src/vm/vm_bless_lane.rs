//! The bless lane: the `bless` twin of the default-constructor lane
//! (`vm_ctor_lane`, ADR-0121 D3), for #19399.
//!
//! A user constructor is almost always `method new(*%_) { self.bless(|%_) }`
//! or a variation of it. Its `self.bless(...)` compiles to `CallMethodMut`,
//! which walks the argument stretch at the top of the opcode (decode, spread,
//! hllize, gather, the lazy-`Seq` passes, the receiver rewrites) and then the
//! long chain of speculative probes before the dispatch tail reaches the
//! native `bless` (`try_native_bless`). For a plain user class every probe
//! answers "no" on every call: on `bench-ctor` that walk cost about as much as
//! `bless` itself.
//!
//! # Why the memo cannot certify something that did not happen
//!
//! As for the ctor lane: every probe *returns* when it claims a call, so a
//! dispatch that reaches the native `bless` has been declined by every probe
//! in between. Reaching it is the proof, and the memo is written exactly there
//! ([`crate::runtime::resolution_caches::ResolutionCaches::take_bless_lane_nomination`], [`Interpreter::install_bless_lane`]), for the class the dispatch's
//! own gate nominated (`ctor_lane_candidate` with method `bless`, cleared by
//! every `CallMethodMut` and site gate).
//!
//! # What the key has to hold constant
//!
//! * **the receiver** is the key: a type object, never an instance (an
//!   instance receiver's probes read its attributes);
//! * **the call shape** -- method `bless`, no `.^`/`.!` modifier, not quoted,
//!   no accessor-ref marker, and every argument after the spread a
//!   string-keyed `Pair` whose value is not a `Junction` -- is required on both
//!   the install and the replay;
//! * **the registry** (methods, wraps, MRO) is pinned by the method
//!   generation: the lane is cleared with the other method caches;
//! * **the class shape** is pinned by the identity of the `NativeCtorPlan` the
//!   install saw, which every class-shape mutation drops.
//!
//! # The early form, and the spread
//!
//! The replay runs at the top of `CallMethodMut`, before the argument
//! stretch, like the ctor lane's early form (`vm_ctor_early_lane`), and with
//! the same argument for skipping it: a call whose arguments the stretch
//! would change is refused (a `VarRef`, a value `hllize_for_binding`
//! rewrites, a gather or consumed `Seq`), the stretch's two non-probe effects
//! are reproduced (the argument sources are published, a deferred
//! `.map`/`.grep` argument is reified), and a type-object receiver is one
//! neither receiver rewrite touches. Unlike the ctor lane's early form it
//! takes a `|` spread at the call site -- `self.bless(|%_)` is the shape this
//! lane exists for -- by running the stretch's own spread
//! (`spread_call_args_by_syntax_shared`, a pure function of the arguments and
//! the call site) on a copy, and checking the spread arguments against the
//! key. A refusal leaves the stack as it was and the whole chain runs.

use super::*;

impl Interpreter {
    /// Record that the whole chain was inert for `self.bless(...)` on
    /// `class_sym`, for a dispatch that held the nomination
    /// ([`crate::runtime::resolution_caches::ResolutionCaches::take_bless_lane_nomination`]) and whose `bless` succeeded.
    // Cost: one plan fetch and the eligibility checks, once per class and
    // generation.
    pub(crate) fn install_bless_lane(&mut self, class_sym: Symbol) {
        let plan = self.native_ctor_plan(class_sym);
        if plan.has_custom_bless || !self.plain_method_lane_class_eligible(class_sym) {
            return;
        }
        self.caches.bless_lane.insert(class_sym, plan);
    }

    /// Whether the bless lane holds `class_sym` for the current registry
    /// generation and class shape.
    // Cost: O(1), two hash probes.
    pub(super) fn bless_lane_hit(&mut self, class_sym: Symbol) -> bool {
        if self.caches.bless_lane.is_empty() {
            return false;
        }
        self.refresh_method_caches_for_generation();
        match (
            self.caches.bless_lane.get(&class_sym),
            self.caches.native_ctor_plan_cache.get(&class_sym),
        ) {
            (Some(installed), Some(current)) => std::sync::Arc::ptr_eq(installed, current),
            _ => false,
        }
    }

    /// Whether `self.Mu::new(named...)` on the type object of `class_sym` may
    /// run `Mu.bless` right here. A qualified `Mu::new` never meets the
    /// probes `bless_lane` certifies: its dispatch goes on to `bless` by name,
    /// for a user class that is `try_native_bless` (asked by the caller).
    /// `Mu` has to be the core one, and no wrapper may sit on its `new`.
    // Cost: O(1) probes, one lookup of a name in the env.
    fn mu_new_lane_applies(&mut self, class_sym: Symbol) -> bool {
        self.plain_method_lane_class_eligible(class_sym)
            && !self
                .types
                .method_wrapped_on(class_sym, crate::symbol::wk::new_method())
            && self.lexical_env_remap_name("Mu") == "Mu"
    }

    /// Answer `self.bless(named...)` or `self.Mu::new(named...)` at the top of `CallMethodMut` when the
    /// bless lane holds the receiver's class (see the module doc). `None`,
    /// with the stack untouched, on a miss.
    // Cost: O(a), a = arguments (the spread and the key check); the
    // construction itself is `dispatch_bless`'s.
    pub(super) fn try_bless_early_lane(
        &mut self,
        code: &CompiledCode,
        method_sym: Symbol,
        arity: usize,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        let mu_new = method_sym == crate::sym!("Mu::new");
        if !(mu_new
            || (method_sym == crate::symbol::wk::bless_method()
                && !self.caches.bless_lane.is_empty()))
            || modifier_idx.is_some()
            || quoted
            || self.accessor_ref().get()
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let ValueView::Package(class_sym) = self.stack[target_idx].view() else {
            return None;
        };
        let answers = if mu_new {
            self.mu_new_lane_applies(class_sym)
        } else {
            self.bless_lane_hit(class_sym)
        };
        if !answers
            || self.types.find_method_on(class_sym)
            || self
                .types
                .method_wrapped_on(class_sym, crate::symbol::wk::bless_method())
        {
            return None;
        }
        if self.stack[target_idx + 1..]
            .iter()
            .any(|a| matches!(a.view(), ValueView::VarRef { .. }) || a.needs_hllize_for_binding())
        {
            return None;
        }
        // The stretch's own decode and spread (`true`: a `|` at the call site).
        let decoded = self.decode_arg_sources_shared(code, arg_sources_idx);
        // A `|` spread rebuilds the argument list from a copy; otherwise the
        // call's own arguments are the list, taken off the stack once
        // committed.
        let (spread_args, sources) = if decoded.as_ref().is_some_and(|(_, spread)| *spread) {
            let raw = self.stack[target_idx + 1..].to_vec();
            let (args, sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax_shared(
                code,
                raw,
                arg_sources_idx,
                decoded,
            );
            (Some(args), sources)
        } else {
            (None, decoded.map(|(names, _)| names))
        };
        {
            let args = spread_args
                .as_deref()
                .unwrap_or(&self.stack[target_idx + 1..]);
            if !bless_lane_args_ok(args)
                || args.iter().any(Value::needs_hllize_for_binding)
                || Self::has_builtin_seq_read(args)
            {
                return None;
            }
        }
        // The native `bless` must answer (the plan identity says it does;
        // this asks before anything is committed).
        let receiver = self.stack[target_idx].clone();
        if !self.native_bless_applies(&receiver) {
            return None;
        }
        // No scoped overlay env is collapsed: the full path does not collapse
        // one on its way to `bless` either. The env a BUILD/TWEAK body or an
        // attribute default runs over is the caller's frame env, scoped or not,
        // exactly as there (`run_plain_method_lane` has the argument).
        let plan = self.native_ctor_plan(class_sym);
        let runs_submethods = plan.has_build || plan.has_tweak;
        // Committed: the call's own arguments leave the stack.
        let raw_args = self.stack.split_off(target_idx + 1);
        let target = self.stack.pop()?;
        let args = spread_args.unwrap_or(raw_args);
        // What the stretch leaves behind for a call with these arguments.
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.set_pending_call_arg_sources_shared(sources);
        if args
            .iter()
            .any(crate::vm::vm_ctor_early_lane::ctor_arg_may_hold_lazy)
            && let Err(e) = self.reify_map_grep_seq_method_args(&target, method_sym, &args)
        {
            return Some(Err(e));
        }
        let mut result = loan_env!(self, dispatch_bless(&target, args));
        if mu_new {
            // As the by-name dispatch of `Mu::new` answers it.
            result = self.materialize_exception_message_in_result(result);
        }
        // As the chain's tail leaves it (`try_compiled_method_mut_or_interpret_sym`).
        self.dispatch.method_dispatch_pure = !runs_submethods;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "bless-lane");
        Some(result.map(|value| self.stack.push(value)))
    }

    /// The bless lane for a slot frame's `self.bless` (`vm_method_slot_frame`).
    /// A slot frame runs its method's `CallMethodMut` on a parameter, with no
    /// arguments, as the `CallMethod` on the value
    /// (`slot_frame_body_code`): the same call, minus a writeback a
    /// zero-argument call on a type object never makes. So the memo the
    /// method's own `CallMethodMut` installed answers it, through the same
    /// replay (`try_bless_early_lane`, which re-checks every gate). Any other
    /// `CallMethod` is not this rewrite and is refused.
    // Cost: O(1) to refuse; a hit is `try_bless_early_lane`'s.
    pub(super) fn try_slot_frame_bless_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        if !code.slot_frame_body || self.caches.bless_lane.is_empty() {
            return None;
        }
        let OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } = code.ops[ip]
        else {
            return None;
        };
        let method_sym = code.const_sym(name_idx);
        if method_sym != crate::symbol::wk::bless_method() {
            return None;
        }
        self.try_bless_early_lane(code, method_sym, 0, None, false, None)
    }
}

/// The class a `CallMethodMut` dispatch is eligible to install into the
/// bless lane, or `None` when the call shape is outside it. The shape check
/// is [`crate::vm::vm_ctor_lane::ctor_lane_key`]'s, for method `bless`.
// Cost: O(a), a = arguments; O(1) for any method other than `bless`.
pub(super) fn bless_lane_key(
    target: &Value,
    args: &[Value],
    modifier: Option<&str>,
    quoted: bool,
    want_ref: bool,
    method_sym: Symbol,
) -> Option<Symbol> {
    if method_sym != crate::symbol::wk::bless_method() || modifier.is_some() || quoted || want_ref {
        return None;
    }
    let ValueView::Package(class_sym) = target.view() else {
        return None;
    };
    bless_lane_args_ok(args).then_some(class_sym)
}

/// Every argument a string-keyed `Pair` whose value is not a `Junction`.
// Cost: O(a), a = arguments.
pub(crate) fn bless_lane_args_ok(args: &[Value]) -> bool {
    args.iter().all(|a| {
        a.is_string_pair_value()
            && matches!(a.view(), ValueView::Pair(_, v) if !v.is_junction_value())
    })
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// Take this dispatch's bless-lane nomination for `class_sym`: whether the
    /// gate nominated exactly this class for `self.bless(...)` on its type
    /// object. Asked where the chain reaches the native `bless`, before it
    /// runs: a BUILD/TWEAK body makes calls of its own, whose gates clear the
    /// candidate, and they are not part of the chain the memo proves.
    // Cost: O(1).
    pub(crate) fn take_bless_lane_nomination(&mut self, target: &Value, class_sym: Symbol) -> bool {
        if self.ctor_lane_candidate != Some((class_sym, crate::symbol::wk::bless_method()))
            || !matches!(target.view(), ValueView::Package(_))
        {
            return false;
        }
        self.ctor_lane_candidate = None;
        true
    }
}
