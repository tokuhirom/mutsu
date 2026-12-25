use super::attr_build_defaults::StagedUpTo;
use super::*;
use crate::value::AttrMap;

/// What a construction phase answers: `Ok(Err(failure))` for a `fail` in a
/// submethod that becomes the constructor's result, `Err` for an exception.
pub(crate) type PhaseResult = Result<Result<(), Value>, RuntimeError>;

/// Which construction phase a run of steps belongs to, and with it how a
/// `fail` raised inside a step reaches the caller (the modes keep the
/// historically asymmetric behavior of the separate phase loops).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ConstructionPhase {
    /// BUILD of `.new`: a role step's `fail` propagates as an error, a class
    /// step's becomes an X::AdHoc `Failure` (without the pending-failure
    /// registration).
    Build,
    /// BUILD of `bless`: every `fail` propagates.
    BlessBuild,
    /// TWEAK: a `fail` becomes the `Failure` the constructor returns.
    Tweak,
}

/// How a `fail` raised inside a construction-phase step is surfaced to the
/// caller of the phase runner (see [`ConstructionPhase`]).
enum PhaseFail {
    Propagate,
    TweakFailure,
    BuildFailure,
}

impl ConstructionPhase {
    /// The submethod the phase calls.
    // Cost: O(1).
    fn method(self) -> (&'static str, Symbol) {
        match self {
            Self::Build | Self::BlessBuild => ("BUILD", crate::symbol::wk::build_method()),
            Self::Tweak => ("TWEAK", crate::symbol::wk::tweak_method()),
        }
    }

    /// The modes of a role step and of a class step.
    // Cost: O(1).
    fn fail_modes(self) -> (PhaseFail, PhaseFail) {
        match self {
            Self::Build => (PhaseFail::Propagate, PhaseFail::BuildFailure),
            Self::BlessBuild => (PhaseFail::Propagate, PhaseFail::Propagate),
            Self::Tweak => (PhaseFail::TweakFailure, PhaseFail::TweakFailure),
        }
    }
}

impl Interpreter {
    /// Build the pre-derived step list for one construction phase (`BUILD` or
    /// `TWEAK`) of `cn`: the base-first MRO walk, the per-level registry
    /// probes, the role-submethod ordering, and the 6.c/6.e skip decisions —
    /// everything the phase loops used to re-derive on every construction and
    /// that is a pure function of the class shape. Cached on `NativeCtorPlan`
    /// (same invalidation sites as the rest of the plan).
    ///
    /// The class/role language revisions are read at plan-build time (first
    /// construction). The parser-version fallback for a class with no
    /// `language-revision` metadata is therefore frozen at that point; that
    /// matches the class's declaration context in every non-contrived case
    /// (the revision is a property of the declaration, not the construction).
    pub(super) fn build_construction_phase_steps(
        &mut self,
        cn: &str,
        method_name: &str,
    ) -> Vec<ConstructionPhaseStep> {
        let mro = self.types.class_mro(cn);
        let class_lang_rev = self
            .types
            .type_metadata
            .get(cn)
            .and_then(|m| m.get("language-revision"))
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| {
                let version = crate::parser::current_language_version();
                if let Some(rest) = version.strip_prefix("6.") {
                    rest.chars().next().unwrap_or('c').to_string()
                } else {
                    "c".to_string()
                }
            });
        // 6.c and 6.d share the pre-6.e rule (a class's own BUILD/TWEAK
        // replaces a role's); only 6.e and later run both.
        let class_is_6e = revision_is_6e(&class_lang_rev);
        let mut steps = Vec::new();
        for mro_class in mro.iter().rev().map(|s| s.as_str()) {
            if mro_class == "Any" || mro_class == "Mu" {
                continue;
            }
            // Skip role entries in MRO
            if self.types.registry().roles.contains_key(mro_class)
                && !self.types.registry().classes.contains_key(mro_class)
            {
                continue;
            }
            // Does the class itself declare the submethod (not role-composed)?
            let class_has_own = self
                .types.registry()
                .user_method_overloads(mro_class, method_name)
                .is_some_and(|overloads| overloads.iter().any(|md| md.role_origin.is_none()));
            // Role-composed submethods, with the same 6.c/6.e rules as the
            // former per-construction loops:
            // - Always call role submethods (both 6.c and 6.e classes)
            // - In 6.c: if the class has its own submethod, skip same-revision
            //   (6.c) role submethods, but still call 6.e+ ones
            // - In 6.e+: always call all role submethods
            let role_order = self.ordered_role_submethods_for_class(mro_class, method_name);
            for (role_name, mut method_def) in role_order {
                let role_base = role_name
                    .split_once('[')
                    .map(|(b, _)| b)
                    .unwrap_or(&role_name);
                let role_lang_rev = self
                    .types
                    .type_metadata
                    .get(role_base)
                    .and_then(|m| m.get("language-revision"))
                    .map(|v| v.to_string_value())
                    .unwrap_or_else(|| "c".to_string());
                if !class_is_6e && class_has_own && !revision_is_6e(&role_lang_rev) {
                    continue;
                }
                // It closes over the role body's run for this class, as the
                // role's composed methods do (`role_method_scope`).
                if method_def.role_origin.is_none() {
                    method_def.role_origin = Some(role_base.to_string());
                }
                // The candidates of one role's `multi submethod` form a single
                // step that dispatches among them, not one step per candidate.
                if method_def.is_multi
                    && let Some(ConstructionPhaseStep::Role {
                        role_name: prev_role,
                        defs,
                        ..
                    }) = steps.last_mut()
                    && *prev_role == role_name
                    && defs.first().is_some_and(|d| d.is_multi)
                {
                    defs.push(method_def);
                    continue;
                }
                steps.push(ConstructionPhaseStep::Role {
                    role_name,
                    defs: vec![method_def],
                    owner: Symbol::intern(mro_class),
                });
            }
            // The class's own candidate at this level (own submethod, or a
            // role-composed regular method) — dispatched with `mro_class` as
            // the receiver, exactly as before.
            let has_non_submethod = self
                .types.registry()
                .user_method_overloads(mro_class, method_name)
                .is_some_and(|overloads| {
                    overloads
                        .iter()
                        .any(|md| md.role_origin.is_none() || !md.is_my)
                });
            // A `BUILD`/`TWEAK` declared as a method (not a submethod) is
            // inherited: rakudo's BUILDPLAN looks it up on every class of the
            // MRO, so a class that inherits it runs it once more for itself
            // (#20791, #21182).
            let inherits_method = !has_non_submethod
                && matches!(method_name, "TWEAK" | "BUILD")
                && self.types.inherits_phase_method(&mro, mro_class, method_name);
            if has_non_submethod || inherits_method {
                let pinned = self.try_pin_phase_candidate(mro_class, method_name);
                let bind_only = pinned
                    .as_ref()
                    .is_some_and(super::ctor_phase_bind_only::phase_step_bind_only);
                let mro_sym = Symbol::intern(mro_class);
                // A bind-only step keeps a lean plan too: its replay of the
                // gate's verdict is what lets the bind-only run skip the gate
                // (`ctor_phase_bind_only`).
                let lean = match &pinned {
                    Some(def) => {
                        self.phase_step_lean_plan(mro_sym, Symbol::intern(method_name), def)
                    }
                    None => None,
                };
                let kernel = match (&pinned, &lean) {
                    (Some(def), Some(_)) if !bind_only => {
                        self.phase_step_kernel_plan(mro_sym, def)
                    }
                    _ => None,
                };
                steps.push(ConstructionPhaseStep::Class {
                    mro_class: mro_class.to_string(),
                    mro_sym,
                    pinned: pinned.map(Box::new),
                    bind_only,
                    lean,
                    kernel,
                    attr_slots: std::sync::OnceLock::new(),
                });
            }
        }
        steps
    }


    /// Pin the phase candidate for a `Class` step when full method resolution
    /// is provably equivalent to "run this one def": exactly one visible
    /// non-multi candidate declared on the class itself, with none of the
    /// features the resolver's speculative match or the dispatch wrapper
    /// machinery would act on. Mirrors the resolver's single-visible-candidate
    /// fast return (`resolve_method_with_owner_impl`) plus the
    /// `run_instance_method_celled` remaining-candidates skip
    /// (`count_visible_method_candidates <= 1`). Anything more exotic returns
    /// `None` and keeps the full resolution path.
    fn try_pin_phase_candidate(&mut self, mro_class: &str, method_name: &str) -> Option<MethodDef> {
        let overloads = self
            .types.registry()
            .get_method_overloads(mro_class, method_name)?;
        let mut visible = overloads.iter().filter(|d| !d.is_private);
        let only = visible.next()?;
        if visible.next().is_some() {
            return None;
        }
        if only.is_multi
            || !(only.is_my || only.is_submethod)
            || only.delegation.is_some()
            || only.deprecated_message.is_some()
        {
            return None;
        }
        if !only.param_defs.iter().all(|pd| {
            pd.where_constraint.is_none()
                && pd.type_constraint.is_none()
                && pd.sub_signature.is_none()
        }) {
            return None;
        }
        // A second visible candidate anywhere in the MRO (e.g. an inherited
        // non-submethod of the same name) needs the dispatch frame for
        // `nextsame` — keep the full path.
        if self.types.count_visible_method_candidates(mro_class, method_name) > 1 {
            return None;
        }
        let mut def = only.clone();
        // Compile once at plan build instead of per construction.
        if def.compiled_code.is_none() {
            let dist = self.module.resolve_package_distribution(mro_class);
            crate::runtime::accessors_resolve::compile_method_def_in_place_with_dist(&mut def, mro_class, dist);
            def.compiled_code.as_ref()?;
        }
        Some(def)
    }

    /// Run the steps `range` of one construction phase (`BUILD`/`TWEAK`), of the
    /// plan's pre-derived ones, against `inv`'s shared attribute cell (base-first MRO order —
    /// every step sees and mutates the same live object). `args` are the
    /// constructor's named arguments, passed through to each submethod.
    ///
    /// The probe map handed to the dispatch layer is the plan's shared
    /// attribute-name skeleton (names -> Nil) whenever the live cell carries no
    /// sigilless-alias metadata: every consumer on that path reads only the key
    /// set (`attr_twigil_local`, the attr-defaults key loop, the alias scans),
    /// so the per-construction whole-cell `to_map()` value clone is skipped.
    /// With alias metadata present, the live map is re-materialized before
    /// every step, exactly as the former `refresh_probe` loops did.
    pub(super) fn run_construction_phase_steps(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        args: &[Value],
        phase: ConstructionPhase,
        range: std::ops::Range<usize>,
    ) -> PhaseResult {
        if range.is_empty() {
            return Ok(Ok(()));
        }
        crate::alloc_scope!("phase-steps");
        let Some(cell) = Self::self_instance_attrs(inv) else {
            return Ok(Ok(()));
        };
        let plan = self.native_ctor_plan(class_name);
        let (method_name, method_sym) = phase.method();
        let (role_fail, class_fail) = phase.fail_modes();
        crate::alloc_scope_named!(_sc_steps, "phase-steps:clone-steps");
        let steps = if phase == ConstructionPhase::Tweak {
            plan.tweak_steps.clone()
        } else {
            plan.build_steps.clone()
        };
        crate::alloc_scope_end!(_sc_steps);
        let Some(steps) = steps.get(range) else {
            return Ok(Ok(()));
        };
        let live_has_alias = cell
            .as_map()
            .keys()
            .any(|k| k.starts_with("__mutsu_attr_alias::"));
        let mut probe_owned: Option<AttrMap> = None;
        let cn = class_name.as_str();
        // Every step receives the same arguments: their half of the lean
        // frame's per-call check is answered once (`vm_phase_step_lean`).
        let pargs = crate::vm::vm_phase_step_lean::PhaseStepArgs::new(args, live_has_alias);
        let staged = phase != ConstructionPhase::Tweak && self.types.has_staged_ancestor_attr_defaults(&cell);
        for step in steps.iter() {
            crate::alloc_scope!("phase-steps:step");
            if staged {
                let before = StagedUpTo::Before(step.owner());
                self.apply_staged_ancestor_attr_defaults(inv, &cell, before)?;
            }
            if live_has_alias {
                probe_owned = Some(cell.to_map());
            }
            let probe: &AttrMap = probe_owned.as_ref().unwrap_or(&plan.probe_skeleton);
            let (outcome, fail_mode) = match step {
                ConstructionPhaseStep::Role { role_name, defs, .. } => {
                    // A role's submethod closes over the role body's run for
                    // this class (`my %lookup = ::?CLASS.^attributes` in the
                    // body), whose `my` statics are recorded under the class,
                    // as for the role's methods composed into it.
                    let role_sym = if self.lexicals.class_has_package_lexicals(cn) {
                        class_name
                    } else {
                        Symbol::intern(role_name)
                    };
                    let outcome = match &defs[..] {
                        [def] => self.run_resolved_method_celled(
                            cn,
                            role_sym,
                            method_sym,
                            def,
                            probe,
                            args.to_vec(),
                            Some(inv.clone()),
                        ),
                        _ => self
                            .pick_role_phase_candidate(cn, role_sym, method_name, defs, args, inv)
                            .and_then(|def| {
                                self.run_resolved_method_celled(
                                    cn,
                                    role_sym,
                                    method_sym,
                                    &def,
                                    probe,
                                    args.to_vec(),
                                    Some(inv.clone()),
                                )
                            }),
                    };
                    (outcome, &role_fail)
                }
                ConstructionPhaseStep::Class {
                    mro_class,
                    mro_sym,
                    pinned,
                    bind_only,
                    lean,
                    kernel,
                    attr_slots,
                } => {
                    // A step that only computes attributes runs as a kernel
                    // (`vm_phase_step_kernel`), when the lean frame would take
                    // this call: nothing changes when it declines.
                    if let (Some(pk), Some(def)) = (kernel, pinned)
                        && !staged
                        && !live_has_alias
                        && !self.types.phase_method_wrapped(*mro_sym, method_name)
                        && self.phase_step_lean_args_ok(*mro_sym, def, &pargs, &cell)
                        && self.run_phase_step_kernel(pk, inv)
                    {
                        continue;
                    }
                    let attr_slots = match pinned {
                        Some(def) => attr_slots
                            .get_or_init(|| crate::vm::vm_attr_param_slots::attr_slot_hint(*mro_sym, def, &cell.as_map()))
                            .as_ref(),
                        None => None,
                    };
                    // An empty-bodied step binds its attributive parameters
                    // without a frame (`ctor_phase_bind_only`), unless the
                    // fast-path gate refuses this call.
                    if *bind_only
                        && !live_has_alias
                        && let Some(def) = pinned
                        && !self.types.phase_method_wrapped(*mro_sym, method_name)
                        && self.run_bind_only_phase_step(
                            *mro_sym,
                            def,
                            inv,
                            crate::vm::vm_named_param_bind::AttrTarget {
                                cell: &cell,
                                hint: attr_slots,
                            },
                            &pargs,
                            lean.is_some(),
                        )
                    {
                        continue;
                    }
                    // The pinned direct run must stay equivalent to full
                    // dispatch: a wrap chain registered after plan build
                    // re-routes through the full path (a runtime-global
                    // prefilter there too).
                    // The lean frame (`vm_phase_step_lean`), for the
                    // calls whose arguments it admits.
                    let lean_result = match (lean, pinned) {
                        (Some(lean), Some(def)) if !self.types.phase_method_wrapped(*mro_sym, method_name) => {
                            self.push_method_samewith_context_named(
                                *mro_sym,
                                std::borrow::Cow::Borrowed(method_name),
                                args,
                                Some(inv.clone()),
                            );
                            let r = self.run_phase_step_lean(
                                *lean,
                                def,
                                inv,
                                &pargs,
                                attr_slots,
                            );
                            self.dispatch.pop_method_samewith_context();
                            r
                        }
                        _ => None,
                    };
                    let r = if let Some(r) = lean_result {
                        r
                    } else if let Some(def) = pinned
                        && !self.types.phase_method_wrapped(*mro_sym, method_name)
                    {
                        // The class and method arrive interned and the name is
                        // `'static`: no per-call intern or `String` for them.
                        self.push_method_samewith_context_named(
                            *mro_sym,
                            std::borrow::Cow::Borrowed(method_name),
                            args,
                            Some(inv.clone()),
                        );
                        let r = self.run_resolved_method_celled(
                            mro_class,
                            *mro_sym,
                            method_sym,
                            def,
                            probe,
                            args.to_vec(),
                            Some(inv.clone()),
                        );
                        self.dispatch.pop_method_samewith_context();
                        r
                    } else {
                        self.run_instance_method_celled(
                            "",
                            mro_class,
                            probe,
                            method_name,
                            args.to_vec(),
                            Some(inv.clone()),
                        )
                    };
                    (r, &class_fail)
                }
            };
            match outcome {
                Ok((_v, updated)) => {
                    if let Some(m) = updated {
                        cell.commit_attrs(m);
                    }
                }
                Err(err) if err.is_fail() && !matches!(fail_mode, PhaseFail::Propagate) => {
                    let failure = match fail_mode {
                        PhaseFail::TweakFailure => self.fail_error_to_failure_value(&err),
                        PhaseFail::BuildFailure => {
                            // Historical `.new` BUILD behavior: inline X::AdHoc
                            // wrap without the pending-failure registration.
                            let ex = if let Some(exception) = err.exception {
                                *exception
                            } else {
                                let mut ex_attrs = HashMap::new();
                                ex_attrs.insert(
                                    "message".to_string(),
                                    Value::str(err.message.into_owned()),
                                );
                                Value::make_instance(crate::sym!("X::AdHoc"), ex_attrs)
                            };
                            let mut failure_attrs = HashMap::new();
                            failure_attrs.insert("exception".to_string(), ex);
                            Value::make_instance(crate::sym!("Failure"), failure_attrs)
                        }
                        PhaseFail::Propagate => unreachable!(),
                    };
                    return Ok(Err(failure));
                }
                Err(err) => return Err(err),
            }
        }
        Ok(Ok(()))
    }
}

/// Whether a language revision letter (`c`, `d`, `e`, ...) is 6.e or later.
// Cost: O(1).
fn revision_is_6e(rev: &str) -> bool {
    rev >= "e"
}

impl crate::runtime::type_state::TypeState {
    /// Whether `class` inherits a non-submethod `method_name` from a class
    /// after it in `mro` (submethods are not inherited).
    // Cost: O(m), m = MRO length, one registry probe per ancestor.
    pub(crate) fn inherits_phase_method(
        &self,
        mro: &[Symbol],
        class: &str,
        method_name: &str,
    ) -> bool {
        mro.iter()
            .skip_while(|c| c.as_str() != class)
            .skip(1)
            .filter(|c| !matches!(c.as_str(), "Any" | "Mu"))
            .any(|ancestor| {
                self.registry()
                    .user_method_overloads(ancestor.as_str(), method_name)
                    .is_some_and(|defs| defs.iter().any(|d| !d.is_submethod && !d.is_private))
            })
    }
}
