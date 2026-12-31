//! A construction phase step (`BUILD`/`TWEAK`) run in the lean method frame
//! (`vm_method_lean_frame`, `LeanShapes::PhaseStep`) instead of the general
//! fast binder (#19399).
//!
//! `submethod TWEAK(:%!meta, :@!resources --> Nil) { ... }` is called once per
//! construction through `run_resolved_method_celled` -> `call_compiled_method`
//! -> the fast-path gate -> `call_compiled_method_fast_in_unit`, which asks on
//! every call about every feature a method might use. The answers are a
//! function of the submethod and its class -- the same reasoning that lets a
//! planned method call run in the lean frame (`vm_method_call_plan`) -- so the
//! construction plan decides them once ([`Interpreter::phase_step_lean_plan`]).
//!
//! # The gate's verdict, replayed
//!
//! The lean frame needs the gate's `fast` and `can_skip_merge`. For a
//! signature of the invocant, the implicit `*%_` and optional, untyped,
//! attributive named parameters without a computed default only, the gate's reading of the
//! arguments reduces to three per-call questions, which
//! [`Interpreter::phase_step_lean_args_ok`] asks on every call: every argument
//! a string-keyed Pair (`has_unmodeled_pair_arg`, `has_arg_mismatch`) whose key
//! is no internal `__mutsu_*` one, whose value is an `Any` (`named_mu_only_arg`)
//! and no `Proxy`, and no `Seq` argument for an `@` parameter
//! (`method_binds_seq_into_array_param`). Everything else the gate reads
//! is the signature and the compiled code. `can_skip_merge` is
//! `!cc.has_env_writes && !cc.has_calls` for such a signature (no aliasable,
//! shared or rw parameter), and the merge, when kept, is the runtime-name
//! carry only, which the lean frame performs. Debug builds run the real gate
//! on every lean call and assert it agrees.

use super::*;
use crate::vm::vm_method_lean_frame::{LeanMethodCall, LeanShapes};

/// One construction's phase-step arguments (the `bless` named arguments
/// every BUILD/TWEAK step receives), with the argument half of the lean
/// frame's per-call check answered at most once for all of the steps.
pub(crate) struct PhaseStepArgs<'a> {
    pub(crate) args: &'a [Value],
    /// [`Interpreter::phase_step_args_light`], asked by the first step that
    /// needs it.
    light: std::cell::OnceCell<bool>,
}

impl<'a> PhaseStepArgs<'a> {
    pub(crate) fn new(args: &'a [Value]) -> Self {
        Self {
            args,
            light: std::cell::OnceCell::new(),
        }
    }
}

/// What a construction plan records for a phase step the lean frame runs.
#[derive(Debug, Clone, Copy)]
pub(crate) struct PhaseStepLean {
    /// The class level the step runs at (its owner and its frame's receiver).
    owner: Symbol,
    /// `BUILD` or `TWEAK`.
    method_sym: Symbol,
    /// The gate's `can_skip_merge` for every call the per-call check admits.
    can_skip_merge: bool,
    /// `method_body_package(owner, owner, def)`, answered once.
    body_package: Option<Symbol>,
}

impl Interpreter {
    /// The lean-frame plan for the pinned phase-step candidate `def` of the
    /// class `owner` (see the module doc), or `None` when its shape needs the
    /// general binder. Decided once per construction plan.
    // Cost: O(p + l), p = parameters, l = local slots.
    pub(crate) fn phase_step_lean_plan(
        &mut self,
        owner: Symbol,
        method_sym: Symbol,
        def: &crate::runtime::MethodDef,
    ) -> Option<PhaseStepLean> {
        let cc = def.compiled_code.as_ref()?;
        let shape_ok = def.param_defs.iter().enumerate().all(|(idx, pd)| {
            if pd.is_invocant {
                return pd.implicit_invocant
                    && pd.type_constraint.is_none()
                    && pd.type_capture.is_none()
                    && pd.traits.is_empty()
                    && !pd.sigilless
                    && !crate::runtime::raw_invocant::param_is_raw_invocant(pd);
            }
            (pd.slurpy && pd.name == "%_" && pd.type_constraint.is_none())
                || super::vm_method_lean_frame::lean_attributive_named_ok(def, idx, pd)
        });
        if !shape_ok
            || def.delegation.is_some()
            || def.deprecated_message.is_some()
            || self.cstruct_class_name(owner.as_str()).is_some()
            || self.types.published_mixins.may_hold(owner.as_str())
        {
            return None;
        }
        let can_skip_merge = !cc.has_env_writes && !cc.has_calls;
        // The receiver a phase step's frame sees is its own class level
        // (`run_resolved_method_celled(mro_class, ...)`).
        if !super::vm_method_lean_frame::lean_frame_eligible_with(
            self,
            def,
            cc,
            owner,
            owner,
            true,
            LeanShapes::PhaseStep,
        ) {
            return None;
        }
        Some(PhaseStepLean {
            owner,
            method_sym,
            can_skip_merge,
            body_package: self.method_body_package(owner.as_str(), owner, def),
        })
    }

    /// The per-call half of the gate's verdict for a lean phase step (see the
    /// module doc): the def's own question (no `Seq` for an `@` parameter),
    /// then the arguments' answer, shared by every step of the construction.
    // Cost: O(a), a = arguments, for the first step that asks; O(1) for
    // the arguments after that.
    pub(crate) fn phase_step_lean_args_ok(
        &mut self,
        owner: Symbol,
        def: &crate::runtime::MethodDef,
        pargs: &PhaseStepArgs<'_>,
        cell: &crate::value::InstanceAttrs,
    ) -> bool {
        if crate::vm::vm_call_eligibility::method_binds_seq_into_array_param(def, pargs.args)
            || !self.type_defaults_answer(def, pargs.args)
            || !self.attributive_args_fit(owner, def, pargs.args, cell)
        {
            return false;
        }
        *pargs
            .light
            .get_or_init(|| self.phase_step_args_light(pargs.args))
    }

    /// Whether each omitted parameter whose default is a type name has that
    /// type at hand (`Interpreter::omitted_type_default`). The lean frame runs
    /// no default, so the general binder takes the call otherwise.
    // Cost: O(d * (a + p)), d = parameters with a default, a = arguments,
    // p = parameters.
    fn type_defaults_answer(&self, def: &crate::runtime::MethodDef, args: &[Value]) -> bool {
        def.param_defs.iter().enumerate().all(|(idx, pd)| {
            pd.default.is_none()
                || def.attributive_fill(idx).is_some()
                || crate::vm::vm_call_eligibility::named_arg_value(pd, args).is_some()
                || self.omitted_type_default(def, idx).is_some()
        })
    }

    /// Whether every argument is a string-keyed Pair whose key is no internal
    /// `__mutsu_*` one and whose value is an `Any` and no `Proxy` -- the
    /// argument half of [`Self::phase_step_lean_args_ok`], which depends on
    /// no def.
    // Cost: O(a), a = arguments.
    pub(crate) fn phase_step_args_light(&mut self, args: &[Value]) -> bool {
        args.iter().all(|arg| {
            arg.is_string_pair_value()
                && match arg.as_string_pair() {
                    Some((key, value)) => {
                        !key.starts_with("__mutsu_")
                            && super::vm_call_helpers::bound_proxy(value).is_none()
                            && self.light_arg_is_any(value)
                    }
                    None => false,
                }
        })
    }

    /// Run the pinned phase-step candidate `def` of the plan's class level
    /// in the lean frame, against the object under construction `inv`, as
    /// `run_resolved_method_celled` runs it on the general binder. `None` when
    /// this call's arguments need the general binder (nothing has run).
    // Cost: O(a), a = arguments, to decide; then the frame and the body.
    pub(crate) fn run_phase_step_lean(
        &mut self,
        plan: PhaseStepLean,
        def: &crate::runtime::MethodDef,
        inv: &Value,
        pargs: &PhaseStepArgs<'_>,
        attr_slots: Option<&super::vm_attr_param_slots::AttrSlotHint>,
    ) -> Option<Result<(Value, Option<AttrMap>), RuntimeError>> {
        let PhaseStepLean {
            owner, method_sym, ..
        } = plan;
        let cc = def.compiled_code.as_ref()?;
        let args = pargs.args;
        let attrs = Self::self_instance_attrs(inv)?;
        if !self.phase_step_lean_args_ok(owner, def, pargs, &attrs) {
            return None;
        }
        #[cfg(debug_assertions)]
        {
            let gate = self.method_fast_gate(def, cc, owner.as_str(), inv, args);
            debug_assert!(
                gate.fast
                    && !gate.has_rw_params
                    && gate.can_skip_merge == plan.can_skip_merge
                    && (gate.can_skip_merge || gate.merge_is_name_carry_only),
                "phase-step lean plan disagrees with the fast-path gate: {gate:?}"
            );
        }
        // `run_resolved_method_celled`'s bracket: the sibling writes queued
        // for the caller are kept and merged with this body's own, and
        // `call_compiled_method_in_unit` starts the body's list empty.
        let saved_pending = std::mem::take(&mut self.coherence.pending_rw_writeback_sources);
        let empty_fns = CompiledFns::default();
        let fns_ref = def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        let call = LeanMethodCall {
            receiver_class: owner,
            owner_sym: owner,
            method_sym,
            method_def: def,
            cc,
            compiled_fns: fns_ref,
            body_package: Some(plan.body_package),
            // A lean step's owner is never a role (`lean_frame_eligible_with`).
            role_context: super::vm_method_call_plan::MethodFrameFacts::role_context_of(
                false, owner, def,
            ),
            can_skip_merge: plan.can_skip_merge,
            // (`lean_frame_eligible_with` refuses a phase step that sees one.)
            installs_role_bindings: false,
            slot_body: None,
            slot_overlay: false,
            runs_wheres: false,
            slot_marks_params: false,
            attr_slots,
        };
        let result = self.call_compiled_method_lean(&call, args.to_vec(), inv.clone(), None);
        let mut merged = saved_pending;
        for src in std::mem::take(&mut self.coherence.pending_rw_writeback_sources) {
            if !merged.contains(&src) {
                merged.push(src);
            }
        }
        self.coherence.pending_rw_writeback_sources = merged;
        Some(match result {
            Ok((v, reconciled)) => {
                if def.is_submethod
                    && let Some(mut err) = self.failure_to_runtime_error_if_unhandled(&v)
                {
                    err.control = Some(crate::value::Control::Fail);
                    Err(err)
                } else {
                    Ok((v, reconciled))
                }
            }
            Err(e) => Err(e),
        })
    }
}
