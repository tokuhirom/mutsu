//! A resolved rx call site's plan (ADR-22757 R1).
//!
//! Every `<name>` call without arguments asked, per call, for its target (a
//! thread-local map keyed by name and package) and then whether the callee
//! needs a binding window: its qq thunks and the token captures of its
//! declaring scope. Each answer is a property of the callee under the current
//! token definitions, so the call site keeps them together in a per-thread
//! slot indexed by a site id the program was given when it compiled, and
//! checks the epochs they were computed under instead of asking again.
//!
//! A plan is valid while:
//!
//! - `TOKEN_DEFS_GEN` is unchanged (a rule defined or redefined, a mixin or
//!   role composed, an `augment`, an `EVAL` or a module load that declares
//!   rules);
//! - the token-capture epoch is unchanged (`TOKEN_CAPTURE_EPOCH`, bumped by
//!   every write to the capture table);
//! - the call runs for the same dispatch package.
//!
//! qq thunks are a function of the token definitions alone, so
//! `TOKEN_DEFS_GEN` covers them. Nothing read at run time (an argument, a
//! dynamic variable's value, a lexical regex) is planned: a call with
//! arguments, a `<&r>` call and a call the executing method's lexical rules
//! answer take the unplanned path.
//!
//! `MUTSU_RX_CALL_PLAN=off` turns plans off. In debug builds every plan hit
//! is checked against the unplanned answers.

use std::cell::RefCell;
use std::sync::LazyLock;
use std::sync::atomic::{AtomicU32, Ordering};

use super::rx_call::CallTarget;
use crate::runtime::Interpreter;
use crate::runtime::regex::regex_token_closure::TOKEN_CAPTURE_EPOCH;
use crate::runtime::regex::regex_dynparams::SavedDynParams;
use crate::runtime::regex_types::NamedAtom;
use crate::value::Value;
use crate::symbol::Symbol;

/// The next unallocated call-site id.
static NEXT_SITE: AtomicU32 = AtomicU32::new(0);

/// Whether plans are used (`MUTSU_RX_CALL_PLAN=off` turns them off).
static ENABLED: LazyLock<bool> =
    LazyLock::new(|| std::env::var_os("MUTSU_RX_CALL_PLAN").is_none_or(|v| v != "off"));

/// Plans per site id, beyond which a site is not planned: the table is a
/// dense vector, and a long run that compiles programs without end must not
/// grow it without bound.
const MAX_SITES: u32 = 1 << 20;

/// A program's first site id, for `n` atoms (each atom index is a potential
/// call site); `u32::MAX` when the ids ran out, which plans nothing.
// Cost: O(1).
pub(super) fn allocate_sites(n: usize) -> u32 {
    let Ok(n) = u32::try_from(n) else {
        return u32::MAX;
    };
    let base = NEXT_SITE.fetch_add(n, Ordering::Relaxed);
    if base.checked_add(n).is_none_or(|end| end > MAX_SITES) {
        return u32::MAX;
    }
    base
}

/// The site id of atom `atom` of a program whose first id is `base`.
// Cost: O(1).
pub(super) fn site_of(base: u32, atom: u32) -> Option<u32> {
    if base == u32::MAX || !*ENABLED {
        return None;
    }
    base.checked_add(atom)
}

/// The epochs a plan is computed under.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) struct Epochs {
    generation: u64,
    captures: u64,
}

impl Epochs {
    // Cost: O(1).
    pub(super) fn now() -> Self {
        Epochs {
            generation: crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(Ordering::Relaxed),
            captures: TOKEN_CAPTURE_EPOCH.load(Ordering::Relaxed),
        }
    }
}

/// One planned call site.
pub(super) struct CallPlan {
    pkg: Symbol,
    epochs: Epochs,
    pub(super) target: CallTarget,
    /// The callee has no qq thunk and no captured declaring scope, so an
    /// argument-less call installs no binding window (unless a `$*` token
    /// parameter exists anywhere, which the caller checks per call).
    pub(super) window_free: bool,
}

thread_local! {
    static PLANS: RefCell<Vec<Option<CallPlan>>> = const { RefCell::new(Vec::new()) };
}

/// The plan of `site` for `pkg`, when one was recorded under `epochs`.
// Cost: O(1).
fn lookup(site: u32, pkg: Symbol, epochs: Epochs) -> Option<(CallTarget, bool)> {
    PLANS.with(|plans| {
        let plans = plans.borrow();
        let plan = plans.get(site as usize)?.as_ref()?;
        (plan.pkg == pkg && plan.epochs == epochs).then(|| (plan.target.clone(), plan.window_free))
    })
}

/// Record the plan of `site`.
// Cost: O(1) amortized; O(s) when the table grows, s = site ids.
fn record(site: u32, pkg: Symbol, epochs: Epochs, target: CallTarget, window_free: bool) {
    PLANS.with(|plans| {
        let mut plans = plans.borrow_mut();
        let idx = site as usize;
        if plans.len() <= idx {
            plans.resize_with(idx + 1, || None);
        }
        plans[idx] = Some(CallPlan {
            pkg,
            epochs,
            target,
            window_free,
        });
    });
}

/// Whether two targets name the same callee: the same program or candidate
/// list (by identity) under the same packages. Only the planned shapes
/// compare equal.
// Cost: O(1).
fn same_target(a: &CallTarget, b: &CallTarget) -> bool {
    use std::sync::Arc;
    match (a, b) {
        (CallTarget::Plain(p, d, o), CallTarget::Plain(q, e, r)) => {
            Arc::ptr_eq(p, q) && d == e && o == r
        }
        (CallTarget::PlainMarkless(_, _, d, o, c), CallTarget::PlainMarkless(_, _, e, r, k)) => {
            Arc::ptr_eq(c, k) && d == e && o == r
        }
        (CallTarget::Proto(c), CallTarget::Proto(k)) => Arc::ptr_eq(c, k),
        _ => false,
    }
}

impl Interpreter {
    /// The planned target of the argument-less call `name` at `site` from
    /// `pkg`, and whether its callee needs no binding window, when the site
    /// holds a current plan. In debug builds a hit is checked against the
    /// unplanned answers.
    // Cost: O(1); in debug builds, plus the unplanned resolution.
    pub(super) fn rx_call_planned(
        &mut self,
        name: &NamedAtom,
        site: u32,
        pkg: Symbol,
    ) -> Option<(CallTarget, bool)> {
        let hit = lookup(site, pkg, Epochs::now())?;
        #[cfg(debug_assertions)]
        {
            let fresh = self.rx_call_target_checked(name, pkg);
            debug_assert!(
                same_target(&hit.0, &fresh),
                "call plan of <{}> from {pkg} names another callee",
                name.spec().lookup_name
            );
            debug_assert_eq!(
                hit.1,
                self.rx_rule_window_free(name, pkg),
                "call plan of <{}> from {pkg} disagrees on its window",
                name.spec().lookup_name
            );
        }
        Some(hit)
    }

    /// Plan the argument-less call `name` at `site` from `pkg`, whose target
    /// `target` was resolved under `epochs` (read before the resolution, so a
    /// resolution that defines rules leaves a stale plan). Only a target the
    /// name's memoized candidates decide is planned: not a builtin or method
    /// call, nor one the executing method's lexical rules answer.
    // Cost: O(1) expected (memoized probes), plus the window check, O(d), d =
    // the rule's candidates.
    pub(super) fn rx_call_plan_record(
        &mut self,
        name: &NamedAtom,
        site: u32,
        pkg: Symbol,
        epochs: Epochs,
        target: &CallTarget,
    ) {
        if !matches!(
            target,
            CallTarget::Plain(..) | CallTarget::PlainMarkless(..) | CallTarget::Proto(_)
        ) {
            return;
        }
        let spec = name.spec();
        if crate::runtime::regex::regex_lexical_ref::may_name_lexical_regex(spec) {
            return;
        }
        let (memo_sym, _) = crate::runtime::regex::regex_token_resolve::spec_resolution_key(spec);
        if !crate::runtime::regex::regex_token_resolve::parsed_candidates_are_memoized(memo_sym, pkg)
            || self.frame_lexical_spec(spec).is_some()
        {
            return;
        }
        let window_free = self.rx_rule_window_free(name, pkg);
        record(site, pkg, epochs, target.clone(), window_free);
    }

    /// `rx_call_resolve`'s window and target for a call no plan
    /// answers: the window first (the callee's pattern may interpolate a `$*`
    /// parameter), then the target, which an argument-less call at `site`
    /// then plans.
    // Cost: as `rx_call_resolve`.
    pub(super) fn rx_call_unplanned(
        &mut self,
        name: &NamedAtom,
        site: Option<u32>,
        pkg: Symbol,
        args: Option<&[Value]>,
    ) -> (Option<SavedDynParams>, CallTarget) {
        let spec = name.spec();
        let window = self.rx_call_window(name, pkg, args.unwrap_or(&[]));
        let verdict = match args {
            None => {
                let epochs = Epochs::now();
                let target = self.rx_call_target_checked(name, pkg);
                if let Some(site) = site {
                    self.rx_call_plan_record(name, site, pkg, epochs, &target);
                }
                target
            }
            Some(args) => {
                let (candidates, raw_empty) = self.parsed_subrule_candidates(spec, pkg, args);
                // No candidate for these arguments: a grammar method runs with
                // them. Anything else — a builtin, or a rule none of whose
                // candidates binds them (the resolution raised the type error)
                // — is matched as a call of no rule.
                if raw_empty {
                    if self.subrule_names_user_method(spec, pkg) {
                        CallTarget::Method
                    } else {
                        CallTarget::Single
                    }
                } else {
                    self.call_target_from_candidates(name, pkg, candidates)
                }
            }
        };
        (window, verdict)
    }

    /// Whether an argument-less call of `name` from `pkg` installs no binding
    /// window when no rule declares a `$*` parameter: its candidates carry no
    /// qq thunk and no captured declaring scope.
    // Cost: O(d), d = the rule's candidates (memoized lookups).
    fn rx_rule_window_free(&self, name: &NamedAtom, pkg: Symbol) -> bool {
        let rule = &name.spec().lookup_name;
        !self.subrule_has_qq_thunks(rule, pkg) && !self.subrule_has_token_captures(rule, pkg)
    }
}

#[cfg(test)]
mod tests {
    use super::{allocate_sites, site_of};

    #[test]
    fn programs_get_disjoint_site_ranges() {
        let a = allocate_sites(3);
        let b = allocate_sites(2);
        assert!(a != u32::MAX && b != u32::MAX);
        assert!(b >= a + 3 || a >= b + 2, "ranges {a}..+3 and {b}..+2 overlap");
    }

    #[test]
    fn a_program_without_sites_plans_nothing() {
        assert_eq!(site_of(u32::MAX, 0), None);
    }

    #[test]
    fn exhausted_ids_plan_nothing() {
        assert_eq!(allocate_sites(usize::MAX), u32::MAX);
    }
}
