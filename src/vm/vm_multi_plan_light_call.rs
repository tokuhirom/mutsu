//! A value-dependent multi family on the light call path (ADR-12529 §2.4).
//!
//! `multi_light_cache` serves only a family whose winner is a pure function of
//! the argument types. One `where` clause withholds it from the whole family,
//! and every call then took the generic path: the resolution prologue (name
//! interning, the package search, the plan-key hash) around the family's
//! dispatch plan, then the compiled-body probes — about 18k instructions a
//! call against 10.8k for a type-only family, although the `where` itself
//! (`* > 0`) costs a few hundred.
//!
//! The plan's stage program already holds the type-keyed half of the dispatch
//! (#9967, #10107); only its value checks differ per call. So
//! `multi_plan_light_cache`, keyed like `multi_light_cache`, keeps the family's
//! plan and the compiled body of each winner the generic path has light-bound,
//! and a call with the same argument types runs the program and goes to the
//! winner's light bind.
//!
//! The value checks are user code, so they must run exactly once per call: a
//! hit that ran them and then fell back to the generic path would run them
//! again. So an entry records the light body of every candidate the program
//! can pick, and every candidate's light-bind admission for the call's
//! arguments is decided before the program runs. Only "no winner" falls back after the checks ran,
//! and the generic path then raises the dispatch failure. Only a program whose
//! checks are all inline WhateverCode `where`s or integer comparisons
//! (`StageProgram::checks_are_inline_wheres`) is taken.
//!
//! A candidate with named parameters binds through the named light bind, which
//! checks the constraints of what it binds itself (`UInt:D :degree(:$d)!`,
//! `:$knots is copy = Whatever`), whether the call passes one or omits it.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::runtime::resolution_caches::{MultiLightWinner, MultiPlanLight};

/// [`Interpreter::plan_light_prelude`]'s answer: the call's key, the family's
/// keyed plan and the candidates its program can pick.
type PlanLightPrelude = (
    crate::runtime::FuncMultiResolveKey,
    crate::runtime::multi_dispatch_plan::BareMultiPlanKey,
    Arc<crate::runtime::multi_dispatch_plan::BareMultiPlan>,
    Vec<Arc<crate::ast::FunctionDef>>,
);
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// The winner of a cached value-dependent multi call, with its compiled
    /// body, or `None` when the call is not one the cache can serve: no entry
    /// for `key`, a changed package search or proto/subset
    /// set, a wrapper or a test assertion, a candidate whose light bind does
    /// not admit these arguments, or no winner (the generic path then reports
    /// the dispatch failure, running the value checks again).
    ///
    /// Every candidate's admission is decided before the stage program runs,
    /// so a winner it picks is always taken.
    // Cost: O(c·p) admissions, c = candidates, p = their parameters, plus the
    // stage program's value checks.
    pub(super) fn multi_plan_light_winner(
        &mut self,
        code: &CompiledCode,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        key: &crate::runtime::FuncMultiResolveKey,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::CallSite,
    ) -> Option<MultiLightWinner> {
        if self.caches.multi_plan_light_cache.is_empty() {
            return None;
        }
        let entry =
            self.caches
                .multi_plan_light_cache
                .get(self.caches.fn_resolve_gen, key, || {
                    self.dispatch.fn_family_gens.of_name(name_sym)
                })?;
        if !self.light_plan_key_current(&entry.plan_key)
            || self.dispatch.empty_sig_proto_names.contains(&name_sym)
            || loan_env!(self, routine_is_test_assertion_by_name(name, args))
            || self.routine_is_wrapped(name)
        {
            return None;
        }
        // The proto's gate runs before the program, whose `where` checks are
        // user code that must run once per call.
        if let Some(guard) = &entry.proto
            && !self.proto_guard_holds(name, guard, args)
        {
            return None;
        }
        let argc = Self::positional_light_argc(args);
        let admitted = entry.winners.iter().all(|w| {
            match &w.body {
                // The caller refuses such a winner, and by then the checks
                // would have run.
                Some(body) => (w.caller_unit == self.current_unit
                    && self.unit_admits_light_body(body))
                .then_some(body),
                None => compiled_fns
                    .get(&w.key)
                    .filter(|cf| cf.fingerprint == w.fingerprint),
            }
            .is_some_and(|cf| {
                // The program checks every constraint of the candidate it
                // picks (ADR-18580 D2), except those of a parameter the call
                // omits: such a candidate, like one with a named parameter,
                // needs the bind that checks what it fills in.
                (!site.arg_kinds.named
                    && w.def.param_defs.len() == args.len()
                    && self.is_positional_light_call_eligible_where(
                        cf,
                        name,
                        argc,
                        args,
                        Some(code),
                        super::vm_call_eligibility::LightBindTrust::Constraints,
                    ))
                    || (Self::def_takes_named_light(&w.def)
                        && self.multi_named_light_bind_admits(cf, name, args, Some(code)))
            })
        });
        if !admitted {
            return None;
        }
        let Ok(Some(winner)) = self.run_light_bare_multi_plan(name, args, &entry.plan) else {
            return None;
        };
        entry
            .winners
            .iter()
            .find(|w| Arc::ptr_eq(&w.def, &winner))
            .cloned()
    }

    /// Record a value-dependent multi call the generic path is about to run
    /// through the positional light bind, for [`Self::multi_plan_light_winner`]:
    /// only when the family's keyed plan has an inline-checks program and
    /// `winner` is one of its candidates, and the compiled body of every
    /// candidate the program can pick is found.
    // Cost: O(a + c) for a winner already recorded, a = arguments,
    // c = candidates; plus O(f) to find the body's key, f = `compiled_fns`
    // entries, once per winner.
    pub(super) fn note_multi_plan_light_call(
        &mut self,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        winner: &Arc<crate::ast::FunctionDef>,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::CallSite,
    ) {
        let generation = self.caches.fn_resolve_gen;
        let Some((key, plan_key, plan, candidates)) =
            self.plan_light_prelude((name, name_sym), args, winner, site)
        else {
            return;
        };
        // The winner's body is the one this call is about to run; every other
        // candidate's is found the way `find_compiled_function_inner` finds a
        // multi winner's, by its body fingerprint, among the family's keys.
        let base = crate::runtime::dispatch_resolve::function_key_base_name(name);
        let mut winners = Vec::with_capacity(candidates.len());
        for candidate in &candidates {
            let fingerprint = candidate.body_fingerprint();
            let mut found = compiled_fns.iter().filter(|(k, f)| {
                if Arc::ptr_eq(candidate, winner) {
                    std::ptr::eq(Arc::as_ptr(f), cf)
                } else {
                    f.fingerprint == fingerprint
                        && crate::runtime::dispatch_resolve::function_key_base_sym(**k).as_str()
                            == base
                }
            });
            let (Some((body_key, body)), None) = (found.next(), found.next()) else {
                // No body yet, or two that cannot be told apart: the family
                // stays on the generic path.
                return;
            };
            winners.push(MultiLightWinner {
                def: Arc::clone(candidate),
                key: *body_key,
                fingerprint: body.fingerprint,
                body: None,
                proto: None,
                caller_unit: self.current_unit,
            });
        }
        self.caches.multi_plan_light_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(name_sym),
            key,
            Arc::new(MultiPlanLight {
                plan_key,
                plan,
                winners,
                proto: None,
            }),
        );
    }

    /// What both recorders share: the call's key, unless it is already
    /// recorded or the family is refused, and the family's keyed plan with the
    /// candidates its program can pick, which must include `winner`.
    // Cost: O(a + c), a = arguments, c = candidates; once per family the plan.
    fn plan_light_prelude(
        &mut self,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        winner: &Arc<crate::ast::FunctionDef>,
        site: &crate::runtime::CallSite,
    ) -> Option<PlanLightPrelude> {
        let pkg_sym = self.current_package_sym();
        let generation = self.caches.fn_resolve_gen;
        let named = site.arg_kinds.named;
        // A family refused once is refused for every key: its calls skip the
        // key derivation below (an allocation per call on
        // `bench-multi-dispatch`'s subset family).
        if self
            .caches
            .multi_plan_light_refused
            .get(generation, &(pkg_sym, name_sym, named), || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            })
            .is_some()
        {
            return None;
        }
        let keys = if named {
            self.multi_arg_type_keys_with_named_at(args, site)?
        } else {
            self.multi_arg_type_keys_at(args, site)?
        };
        let key = (pkg_sym, name_sym, keys);
        if self
            .caches
            .multi_plan_light_cache
            .get(generation, &key, || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            })
            .is_some()
        {
            return None;
        }
        let plan = if self.module.is_unit_scoped_routine_name(name) {
            None
        } else {
            self.light_bare_multi_plan(name, args, &key.2)
        };
        let Some((plan_key, plan)) = plan else {
            self.caches.multi_plan_light_refused.insert(
                generation,
                self.caches.fn_resolve_gen,
                || self.dispatch.fn_family_gens.of_name(name_sym),
                (pkg_sym, name_sym, named),
                (),
            );
            return None;
        };
        let candidates = crate::runtime::multi_dispatch_plan::plan_program_candidates(&plan);
        if !candidates.iter().any(|c| Arc::ptr_eq(c, winner)) {
            return None;
        }
        Some((key, plan_key, plan, candidates))
    }

    /// [`Self::note_multi_plan_light_call`] for a winner the registry
    /// resolved, which the caller's `compiled_fns` does not hold (#22600):
    /// every candidate the program can pick records its own compiled body,
    /// and the family is taken only when the light binds may enter the unit
    /// of each ([`Self::unit_admits_light_body`]).
    // Cost: as `note_multi_plan_light_call`, plus one (cached) compile per
    // candidate, once per key.
    pub(super) fn note_multi_plan_light_def_call(
        &mut self,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        winner: &Arc<crate::ast::FunctionDef>,
        proto: Option<Arc<crate::runtime::resolution_caches::ProtoGuard>>,
        site: &crate::runtime::CallSite,
    ) {
        let generation = self.caches.fn_resolve_gen;
        let Some((key, plan_key, plan, candidates)) =
            self.plan_light_prelude((name, name_sym), args, winner, site)
        else {
            return;
        };
        let mut winners = Vec::with_capacity(candidates.len());
        for candidate in &candidates {
            if candidate.dispatchee().is_some() {
                return;
            }
            let body = match candidate.compiled_fn() {
                Some(compiled) => Arc::clone(compiled),
                None => self.otf_compile_function_def(candidate),
            };
            if !self.unit_admits_light_body(&body) {
                return;
            }
            winners.push(MultiLightWinner {
                def: Arc::clone(candidate),
                key: candidate.name,
                fingerprint: body.fingerprint,
                body: Some(body),
                proto: None,
                caller_unit: self.current_unit,
            });
        }
        self.caches.multi_plan_light_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(name_sym),
            key,
            Arc::new(MultiPlanLight {
                plan_key,
                plan,
                winners,
                proto,
            }),
        );
    }
}
