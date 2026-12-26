//! The VM half of ADR-0067 slice 3b: the invocant *arrives* as a container.
//!
//! `class C { method m(\S:) { S = 7 } }; my $c = C.new; $c.m` leaves `$c`
//! holding `7` in raku, because a raw invocant parameter binds the caller's
//! Scalar container rather than a copy of its contents. Slice 3a made an
//! lvalue *call* hand a container back; this is the mirror image, and it shares
//! no code with it: `$c.m` is an ordinary `CallMethodMut`, whose invocant
//! travels from the opcode to the parameter binder as a bare `Value`.
//!
//! The producer is the same one slice 3a uses
//! (`capture_lvalue_invocant_cell`), which is the whole point of reusing it:
//! its route order — an existing frame cell, then an existing env container,
//! then a direct slot box, and only then a freshly minted cell — is what keeps
//! a loop parameter's already-promoted element cell from being shadowed by a
//! second, disconnected one.
//!
//! Transport is a single-slot channel rather than a signature change across
//! `dispatch_compiled_method` / `call_method_with_values`: the invocant reaches
//! the two binders through two disjoint chains (an `Instance` receiver goes
//! straight to `call_compiled_method`, while an `augment`ed native receiver
//! detours through `call_method_mut_with_values` -> `call_method_with_values`
//! -> `try_dispatch_compiled_method_direct_as`), and only the *first* of those
//! carries a receiver name at all. The channel is armed immediately before the
//! dispatch, disarmed immediately after it, and is only consumed by a binder
//! that both agrees on the method name and is looking at a parameter that
//! really is a raw invocant — so a nested dispatch that happens in between
//! (a `where` clause, a multi tie-break) cannot mis-bind it.

use super::*;

/// The container staged for the invocant parameter of the method call the VM is
/// about to dispatch, and the method name that may consume it.
pub(crate) struct PendingRawInvocant {
    pub(crate) method: String,
    pub(crate) cell: Value,
    pub(crate) raw_parameter: bool,
    pub(crate) implicit_self: bool,
}

impl Interpreter {
    /// Arm the arrival channel for `target.method(args)` when the callee binds
    /// its invocant raw. Returns whether anything was armed, which the caller
    /// passes back to [`crate::runtime::dispatch_state::DispatchState::disarm_raw_invocant_arrival`].
    ///
    /// The first test is the registry's set-only pre-filter, against a
    /// *borrowed* method name and before any allocation: this runs on every
    /// `$var.method(...)` in the program, and slice 3a measured that the
    /// argument marshalling a full oracle call needs — not the MRO walk — is
    /// where such a gate's cost actually lives. A call whose method name no
    /// registered method declares a raw invocant under pays one bool load and
    /// one bit test.
    // Cost: O(1) for a name that declares no raw invocant (the bit set answers);
    // otherwise the oracle resolve of `method_binds_raw_invocant` plus the cell
    // capture.
    #[inline]
    pub(super) fn arm_raw_invocant_arrival(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> bool {
        if target_name.is_empty() {
            return false;
        }
        let aggregate_self = is_aggregate_target_name(target_name) && is_role_mixed_array(target);
        // Per method name, not per program: one module with a raw-invocant
        // method (Cro's) must not make every other method call resolve its
        // target here.
        if !crate::runtime::raw_invocant::raw_invocant_method_possible_for(method_sym)
            && !aggregate_self
        {
            return false;
        }
        self.arm_raw_invocant_arrival_slow(code, target_name, target, method_sym.as_str(), args)
    }

    /// The part of [`Self::arm_raw_invocant_arrival`] past the pre-gate, kept
    /// out of line so the gate itself is a bool load at the call site.
    fn arm_raw_invocant_arrival_slow(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> bool {
        let raw_parameter = self.method_binds_raw_invocant(target, method, args);
        // Native mixin mutators update their shared array node directly.
        // Passing a synthetic ContainerRef for their implicit `self` would
        // make the call site mistake the method's final value (`Any`, `Bool`,
        // or another expression result) for a rebinding of the array. Other
        // role methods still need the ordinary aggregate self channel.
        let implicit_self = !raw_parameter && !is_native_mixin_array_mutator(target, method);
        if !raw_parameter && !implicit_self {
            return false;
        }
        let cell = if target.is_container_ref() {
            // Already a location: whatever produced it (a `:=`-bound alias, a
            // shared state cell) owns the identity, so hand out that cell
            // rather than asking for another one — the same
            // "reuse before minting" rule the producer below encodes.
            target.clone()
        } else {
            // No storage location to hand out (an aggregate variable, an rvalue
            // receiver) leaves the channel disarmed, so the call behaves exactly
            // as it does today instead of binding a disconnected cell whose
            // writes would be silently dropped.
            let cell = if implicit_self {
                self.capture_aggregate_invocant_cell(code, target_name, target.clone())
            } else {
                self.capture_lvalue_invocant_cell(code, target_name, target.clone(), None)
            };
            let Some(cell) = cell else {
                return false;
            };
            cell
        };
        self.dispatch.raw_invocant_arrival = Some(Box::new(PendingRawInvocant {
            method: method.to_string(),
            cell,
            raw_parameter,
            implicit_self,
        }));
        true
    }

    /// `try_compiled_method_mut_or_interpret_sym` with the ADR-0067 slice 3b
    /// arrival channel armed around it. Both of `CallMethodMut`'s user-method
    /// dispatch sites go through here so the arm/disarm pair can never be
    /// split; the receiver name the opcode carries is the location the callee
    /// may write through.
    pub(super) fn dispatch_compiled_method_mut_with_raw_invocant(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: Value,
        method_sym: crate::symbol::Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let armed = self.arm_raw_invocant_arrival(code, target_name, &target, method_sym, &args);
        let result =
            self.try_compiled_method_mut_or_interpret_sym(target_name, target, method_sym, args);
        self.dispatch.disarm_raw_invocant_arrival(armed);
        result
    }

    /// `$x[i]` answered by the `AT-POS` of a role mixed into `$x`. The subscript
    /// has read the variable's value, so a method with a raw invocant is given a
    /// container of its own around that value: `method AT-POS(\SELF: $i) {
    /// SELF.substr-rw($i, 1) }` needs one even to be read.
    // Cost: the dispatch of the method, plus the oracle resolve of
    // `method_binds_raw_invocant` when some `AT-POS` has a raw invocant.
    pub(super) fn read_role_at_pos(
        &mut self,
        target: Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        let method = crate::sym!("AT-POS");
        let args = vec![index];
        let armed = crate::runtime::raw_invocant::raw_invocant_method_possible_for(method)
            && self.method_binds_raw_invocant(&target, "AT-POS", &args);
        if armed {
            self.dispatch.raw_invocant_arrival = Some(Box::new(PendingRawInvocant {
                method: "AT-POS".to_string(),
                cell: target.clone().into_container_ref(),
                raw_parameter: true,
                implicit_self: false,
            }));
        }
        let result = self.try_compiled_method_or_interpret(target, "AT-POS", args);
        self.dispatch.disarm_raw_invocant_arrival(armed);
        result
    }

    /// Arm the channel for the Method object a user `^find_method` answered
    /// for `$name.method(...)` (`find_method_intercept`), when one of its
    /// candidates binds the invocant raw. Returns whether anything was armed.
    // Cost: O(1) when no method anywhere binds its invocant raw; otherwise
    // O(c) for the candidate check plus the cell capture.
    pub(super) fn arm_raw_invocant_for_found_method(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: &Value,
        found: &Value,
    ) -> bool {
        if target_name.is_empty()
            || !crate::runtime::raw_invocant::any_raw_invocant_method_possible()
        {
            return false;
        }
        let Some(method) = self.types.found_method_raw_invocant_name(found) else {
            return false;
        };
        let cell = if target.is_container_ref() {
            target.clone()
        } else {
            match self.capture_lvalue_invocant_cell(code, target_name, target.clone(), None) {
                Some(cell) => cell,
                None => return false,
            }
        };
        self.dispatch.raw_invocant_arrival = Some(Box::new(PendingRawInvocant {
            method,
            cell,
            raw_parameter: true,
            implicit_self: false,
        }));
        true
    }
}

fn is_native_mixin_array_mutator(target: &Value, method: &str) -> bool {
    let ValueView::Mixin(inner, _) = target.view() else {
        return false;
    };
    matches!(inner.view(), ValueView::Array(..))
        && matches!(
            method,
            "push"
                | "append"
                | "prepend"
                | "unshift"
                | "pop"
                | "shift"
                | "splice"
                | "ASSIGN-POS"
                | "BIND-POS"
                | "DELETE-POS"
                | "ASSIGN-KEY"
                | "BIND-KEY"
                | "DELETE-KEY"
                | "STORE"
        )
}

fn is_aggregate_target_name(name: &str) -> bool {
    name == "self" || name.starts_with('@') || name.starts_with('%')
}

fn is_role_mixed_array(value: &Value) -> bool {
    // Only a `Mixin` can answer yes: a tag probe first (ADR-22594).
    if !value.is_mixin_value() {
        return false;
    }
    match value.view() {
        ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Array(..)),
        _ => false,
    }
}

impl Interpreter {
    /// `$var.method(args)` where `method` of a built-in class is wrapped by a
    /// wrapper whose invocant is `is rw`: run the chain with the variable's
    /// container as the invocant, so the wrapper's assignment to it reaches
    /// the caller. `None` when the call is not such a wrapped call, leaving it
    /// to the ordinary dispatch (which wraps with a value copy).
    ///
    // Cost: O(1) when nothing in the program is wrapped; otherwise O(1) to find
    // the chain, plus the cell capture and the wrappers' own calls.
    pub(super) fn try_builtin_wrap_with_rw_invocant(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if target_name.is_empty() || !self.types.has_any_wrap_chains() {
            return None;
        }
        let (class_name, chain) = self.builtin_value_wrap_chain(target, method_sym)?;
        if !Self::wrap_chain_binds_rw_invocant(&chain) {
            return None;
        }
        let cell = if target.is_container_ref() {
            target.clone()
        } else {
            self.capture_lvalue_invocant_cell(code, target_name, target.clone(), None)?
        };
        let method = method_sym.resolve();
        Some(self.run_builtin_method_wrap_in(
            &class_name,
            target,
            Some(&cell),
            &method,
            args,
            &chain,
        ))
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// The container to bind parameter zero to, for a binder that has reached
    /// the invocant parameter of `method_name`.
    ///
    /// `pd` is re-checked here rather than trusted from the arming side because
    /// multi-dispatch may land on a different candidate than the one the gate
    /// resolved: the parameter actually being bound is the authority on whether
    /// it is raw.
    pub(crate) fn take_raw_invocant_arrival(
        &mut self,
        method_name: &str,
        pd: Option<&crate::ast::ParamDef>,
    ) -> Option<Value> {
        let pending = self.raw_invocant_arrival.as_ref()?;
        if pending.method != method_name {
            return None;
        }
        if !pending.raw_parameter
            || !pd.is_some_and(crate::runtime::raw_invocant::param_is_raw_invocant)
        {
            return None;
        }
        self.raw_invocant_arrival.take().map(|p| p.cell)
    }

    /// Consume the caller's aggregate container for a synthesized implicit
    /// `self`. Explicit invocant parameters never use this channel.
    pub(crate) fn take_implicit_self_invocant_arrival(
        &mut self,
        method_name: &str,
        pd: Option<&crate::ast::ParamDef>,
    ) -> Option<Value> {
        let pending = self.raw_invocant_arrival.as_ref()?;
        if !pending.implicit_self || pending.method != method_name {
            return None;
        }
        let implicit = pd.is_some_and(|pd| pd.name == "self");
        if !implicit {
            return None;
        }
        self.raw_invocant_arrival.take().map(|p| p.cell)
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Disarm the channel after the dispatch returns. Unconditional on the
    /// `armed` path so a callee that never reached a compiled binder (a native
    /// fallback, an error) cannot leave the cell visible to the next call.
    #[inline]
    pub(super) fn disarm_raw_invocant_arrival(&mut self, armed: bool) {
        if armed {
            self.raw_invocant_arrival = None;
        }
    }

    /// [`crate::runtime::dispatch_state::DispatchState::take_implicit_self_invocant_arrival`] for a caller holding the
    /// method's symbol: the name is resolved only when an arrival is pending,
    /// so the common no-arrival call does no symbol-to-string work.
    // Cost: O(1), plus one name compare when an arrival is pending.
    #[inline]
    pub(crate) fn take_implicit_self_invocant_arrival_sym(
        &mut self,
        method_sym: crate::symbol::Symbol,
        pd: Option<&crate::ast::ParamDef>,
    ) -> Option<Value> {
        self.raw_invocant_arrival.as_ref()?;
        self.take_implicit_self_invocant_arrival(method_sym.as_str(), pd)
    }
}
