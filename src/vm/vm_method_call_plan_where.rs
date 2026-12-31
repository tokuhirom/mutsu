//! Call plans for the winners of a multi whose dispatch also depends on
//! `where` clauses (ADR-15737 D1b, `where_plan_cache`).
//!
//! A call plan (`vm_method_call_plan`) replays the outcome of one lane key,
//! so it was refused for a multi whose winner is not a function of the
//! argument type keys alone. For a family whose only value-dependent
//! candidates are `where` clauses, the `where` plan (`where_plan_cache`, #22467)
//! already records, per type key, the decision tree of `where` checks the
//! full resolution runs and the winner each path leads to. When every check on
//! a path is a comparison `where_int_predicate` answers without running code
//! (`where_step_answer`), that path is a guard: a call whose checks come out
//! the same way reaches the same winner.
//!
//! So a winner reached by such a path is planned with the path as its guard,
//! and the plans of one lane key form a short chain, newest first. A replay
//! picks the first plan whose guard holds for the call's arguments
//! ([`Interpreter::pick_method_call_plan`]); when none holds it takes the full
//! path, which plans the new winner onto the chain.
//!
//! An only method has one path: its own `where` clauses hold
//! (`only_method_where_guard`). A call they refuse takes the full path, which
//! raises the error.
//!
//! # Why a guarded replay is the full dispatch's answer
//!
//! * The guard holds the same `where` outcomes the full resolution would
//!   compute, in the same order: the plan's lane key fixes the type keys, a
//!   recorded check is only ever of a nominally matched candidate (its nominal
//!   half is a function of those keys), and `where_step_answer` decides each
//!   clause exactly as the full check's `where_int_predicate` branch does.
//! * `where_int_predicate` refuses once any user infix operator is declared,
//!   so a guard then fails and the call takes the full path.
//! * The plan table, the `where` plans and the site cache are all dropped by
//!   the same registry writes, so a guard never outlives its family.
//! * A guarded plan's method kernel runs only past its guard: the site
//!   cache's kernel lane picks the plan first, and the loop and JIT arms,
//!   which replay on the type keys alone, refuse a guarded plan
//!   (`method_site_ic_kernel_of`).

use super::vm_method_call_plan::MethodCallPlan;
use super::*;
use crate::runtime::where_plan_cache::WhereGuard;
use std::sync::Arc;

/// The most plans one lane key chains: one per `where` path seen.
const MAX_GUARDED_PLANS: usize = 4;

/// A guarded plan's guard and the plan recorded before it for the same key.
#[derive(Debug, Clone)]
pub(crate) struct GuardedLink {
    pub(crate) guard: WhereGuard,
    pub(crate) next: Option<Arc<MethodCallPlan>>,
}

/// Whether every check of `guard` comes out for `args` as it did on the
/// recorded path.
// Cost: O(d * q), d = the path's checks, q = their candidates' parameters.
fn guard_holds(guard: &WhereGuard, args: &[Value]) -> bool {
    guard
        .iter()
        .all(|(step, bound)| step.answer(args) == Some(*bound))
}

// Cost: O(c), c = chained plans (at most MAX_GUARDED_PLANS).
fn chain_len(plan: &MethodCallPlan) -> usize {
    let mut n = 1;
    let mut cur = plan;
    while let Some(next) = cur.where_guard.as_ref().and_then(|l| l.next.as_deref()) {
        n += 1;
        cur = next;
    }
    n
}

/// [`Interpreter::pick_method_call_plan`] by reference: the plan of
/// `plan`'s chain to replay for `args`.
// Cost: as `pick_method_call_plan`.
pub(super) fn pick_guarded_ref<'p>(
    plan: &'p MethodCallPlan,
    args: &[Value],
) -> Option<&'p MethodCallPlan> {
    let mut cur = plan;
    loop {
        let Some(link) = &cur.where_guard else {
            return Some(cur);
        };
        if guard_holds(&link.guard, args) {
            return Some(cur);
        }
        cur = link.next.as_deref()?;
    }
}

impl Interpreter {
    /// The guard a plan for `def`, the winner of this call of a `where`
    /// or integer-comparison (`method_int_checks`) multi, holds under; `None`
    /// when the family is neither
    /// or a check on the path is not answerable without running code.
    // Cost: O(a) for the plan key, a = arguments, plus `WherePlan::guard_for`.
    pub(super) fn method_where_guard(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        def: &crate::runtime::MethodDef,
        target: &Value,
        args: &[Value],
    ) -> Option<WhereGuard> {
        if !self.multi_dispatch_where_plan_cacheable(
            class_sym,
            method_sym,
            class_sym.as_str(),
            method_sym.as_str(),
        ) {
            return self.int_check_guard(class_sym, method_sym, args);
        }
        let mkey = self.where_plan_key(class_sym, method_sym, args, target)?;
        let plan = self.caches.where_plan_cache.get(&mkey)?.clone();
        plan.guard_for(args, def)
    }

    /// The plan of `plan`'s chain to replay for `args`: `plan` itself when it
    /// is unguarded, else the first whose guard holds; `None` takes the full
    /// path.
    // Cost: O(c * d * q), c = chained plans, d and q as in `guard_holds`.
    pub(super) fn pick_method_call_plan(
        plan: &Arc<MethodCallPlan>,
        args: &[Value],
    ) -> Option<Arc<MethodCallPlan>> {
        let mut cur = plan;
        loop {
            let Some(link) = &cur.where_guard else {
                return Some(Arc::clone(cur));
            };
            if guard_holds(&link.guard, args) {
                return Some(Arc::clone(cur));
            }
            cur = link.next.as_ref()?;
        }
    }

    /// [`Self::pick_method_call_plan`] for a plan looked up under `key`:
    /// when no plan of the chain holds, the full path this call takes is
    /// asked to plan its winner for `key` too.
    // Cost: as `pick_method_call_plan`.
    pub(super) fn pick_or_rearm_method_call_plan(
        &mut self,
        head: Option<Arc<MethodCallPlan>>,
        key: &crate::runtime::PlainMethodLaneKey,
        args: &[Value],
    ) -> Option<Arc<MethodCallPlan>> {
        let picked = Self::pick_method_call_plan(&head?, args);
        if picked.is_none() {
            self.caches.want_method_call_plan(key);
        }
        picked
    }

    /// What to store for `key` now that its tail decided `plan`: a guarded
    /// plan goes in front of the guarded chain already stored; `None` keeps
    /// the stored chain (a path the guard cannot express is no reason to
    /// forget the ones it can), as does a chain already at its length cap.
    // Cost: O(c), c = chained plans.
    pub(super) fn chain_guarded_plan(
        &mut self,
        key: &crate::runtime::PlainMethodLaneKey,
        plan: Option<Arc<MethodCallPlan>>,
    ) -> Option<Option<Arc<MethodCallPlan>>> {
        let old = match self.method_call_plan_lookup(key) {
            Some(Some(old)) if old.where_guard.is_some() => old,
            _ => return Some(plan),
        };
        let mut plan = plan?;
        if plan.where_guard.is_none() {
            return Some(Some(plan));
        }
        if chain_len(&old) >= MAX_GUARDED_PLANS {
            return None;
        }
        let link = Arc::get_mut(&mut plan)?.where_guard.as_mut()?;
        link.next = Some(old);
        Some(Some(plan))
    }
}
