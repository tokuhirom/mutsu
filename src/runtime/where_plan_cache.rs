//! A multi method whose only value-dependent candidates are `where` clauses
//! of `multi` candidates is resolved by replaying a
//! recorded plan instead of ranking every call (#22467).
//!
//! `resolution_lazy_where` already decides such a call the way rakudo does:
//! the candidates are ranked on their nominal signatures, and a `where`
//! clause is trial-bound only when the walk reaches its candidate. Everything
//! in that walk except the `where` outcomes is a function of the receiver
//! class, the method and the argument type keys (the same key
//! `multi_resolve_cache` uses for a type-deterministic multi). So for one key
//! the walk is a decision tree: "check candidate A's `where`; if it binds,
//! check B's; ... then the winner is X". This cache stores that tree as the
//! paths seen so far. A call walks it, running exactly the `where` checks the
//! full resolution would run, in the same order, and returns the recorded
//! winner. A path not seen yet falls back to the full resolution, which is
//! told the outcomes already decided on the way down (so no `where` clause
//! runs twice) and records the rest of the path.
//!
//! An ambiguous outcome, or a resolution that threw, is not recorded: it is
//! resolved in full on every call, as `multi_resolve_cache` does.

use super::*;
use std::sync::Arc;

/// One recorded step of a `where` walk: the full (`where`-checked) match of
/// `def` was run and returned `bound`.
#[derive(Clone)]
pub(crate) struct WhereStep {
    pub(crate) def: Arc<MethodDef>,
    pub(crate) bound: bool,
}

/// The in-flight recording of one resolution (`DispatchState::where_trace`).
/// The first `prefix.len()` checks are answered from `prefix` instead of
/// being run: the replay already ran them.
#[derive(Default)]
pub(crate) struct WhereTrace {
    pub(crate) prefix: Vec<bool>,
    pub(crate) steps: Vec<WhereStep>,
}

/// The paths recorded for one `(class, method, argument type keys)`: each is
/// the sequence of `where` checks and their outcomes, and the winner it led
/// to. Two paths agree on every check up to where their outcomes differ.
#[derive(Default)]
pub(crate) struct WherePlan {
    paths: Vec<(Vec<WhereStep>, Winner)>,
}

/// A resolved method: its owner class and definition, or none.
type Winner = Option<(Symbol, Arc<MethodDef>)>;

/// What the replay found next for the outcomes decided so far.
enum Next {
    Check(Arc<MethodDef>),
    Done(Winner),
    Unknown,
}

impl WherePlan {
    // Cost: O(p * d), p = recorded paths, d = their depth (both tiny).
    fn next(&self, decided: &[bool]) -> Next {
        for (steps, winner) in &self.paths {
            if steps.len() < decided.len()
                || steps.iter().zip(decided).any(|(s, &b)| s.bound != b)
            {
                continue;
            }
            return match steps.get(decided.len()) {
                Some(step) => Next::Check(step.def.clone()),
                None => Next::Done(winner.clone()),
            };
        }
        Next::Unknown
    }
}

pub(crate) type PlanKey = (Symbol, Symbol, Vec<Symbol>);

/// The checks of one recorded path that led to a winner, each with the
/// outcome it had: a call whose checks all come out the same way reaches the
/// same winner (`vm_method_call_plan_where`).
pub(crate) type WhereGuard = Arc<[(GuardStep, bool)]>;

/// One check of a [`WhereGuard`].
#[derive(Debug, Clone)]
pub(crate) enum GuardStep {
    /// The candidate's `where` clauses.
    Where(Arc<MethodDef>),
    /// One integer comparison of a subset or literal parameter.
    Int(super::method_int_checks::IntCheck),
}

impl GuardStep {
    /// The check's outcome for `args`, or `None` when it cannot be told
    /// without running code.
    // Cost: O(q), q = the candidate's parameters, or O(a), a = arguments.
    pub(crate) fn answer(&self, args: &[Value]) -> Option<bool> {
        match self {
            GuardStep::Where(def) => where_step_answer(def, args),
            GuardStep::Int(check) => check.answer(args),
        }
    }
}

/// The guard a plan for `def`, the only candidate of its name, may be
/// replayed under: its own `where` clauses hold. `Some(None)` when they do
/// not hold for `args`, `None` when that cannot be told without running code.
// Cost: O(q), q = `def`'s parameters.
pub(crate) fn only_method_where_guard(
    def: &Arc<MethodDef>,
    args: &[Value],
) -> Option<Option<WhereGuard>> {
    let holds = where_step_answer(def, args)?;
    Some(holds.then(|| [(GuardStep::Where(Arc::clone(def)), true)].into()))
}

impl WherePlan {
    /// The path these arguments take to `winner`, when every check on it is
    /// answered by [`where_step_answer`]: the guard a plan for `winner` may
    /// be replayed under.
    // Cost: O(p * d * q), p = recorded paths, d = their depth, q = the
    // checked candidates' parameters (all tiny).
    pub(crate) fn guard_for(&self, args: &[Value], winner: &MethodDef) -> Option<WhereGuard> {
        let mut decided: Vec<bool> = Vec::new();
        let mut steps: Vec<(GuardStep, bool)> = Vec::new();
        loop {
            match self.next(&decided) {
                Next::Check(def) => {
                    let bound = where_step_answer(&def, args)?;
                    decided.push(bound);
                    steps.push((GuardStep::Where(def), bound));
                }
                Next::Done(Some((_, def)))
                    if Arc::ptr_eq(&def.param_defs, &winner.param_defs)
                        && Arc::ptr_eq(&def.body, &winner.body) =>
                {
                    return Some(steps.into());
                }
                Next::Done(_) | Next::Unknown => return None,
            }
        }
    }
}

/// The outcome of one recorded `where` check of `def` for `args`, answered
/// without running code: every `where` clause of `def` is a comparison
/// `where_predicate` answers. The nominal half of the check needs no
/// asking: a step is recorded only for a nominally matched candidate, and the
/// nominal match is a function of the argument type keys the plan is keyed
/// on. `None` when a clause or the parameter shape is outside that.
// Cost: O(q), q = `def`'s parameters.
fn where_step_answer(def: &MethodDef, args: &[Value]) -> Option<bool> {
    // The invocant is not among `args`; a named argument (a `Pair`) is not
    // matched positionally.
    let mut params = def.param_defs.iter().filter(|pd| !pd.is_invocant);
    let mut ok = true;
    for arg in args {
        if arg.is_string_pair_value() {
            return None;
        }
        let pd = params.next()?;
        if pd.named
            || pd.slurpy
            || pd.double_slurpy
            || pd.sub_signature.is_some()
            || pd.code_signature.is_some()
            || pd.literal_value.is_some()
            || pd.type_capture.is_some()
            // The clause sees the coerced value, not `arg`.
            || pd.type_constraint.as_deref().is_some_and(|tc| tc.contains('('))
        {
            return None;
        }
        if let Some(where_expr) = &pd.where_constraint {
            ok &= super::types::where_predicate::answer(where_expr, &pd.name, arg)?;
        }
    }
    // What is left takes no positional argument and checks no clause: a
    // method's implicit `*%_`, an unpassed named parameter.
    if params.any(|pd| !(pd.named || pd.slurpy) || pd.where_constraint.is_some()) {
        return None;
    }
    Some(ok)
}

/// What [`Interpreter::method_candidate_shape_split`] finds over a method's
/// candidates in a class's MRO.
pub(crate) struct CandidateShape {
    /// Some candidate is a `multi`.
    pub(crate) any_multi: bool,
    /// Some `multi` candidate has a `where` clause (not a literal parameter).
    pub(crate) multi_where: bool,
    /// Some candidate's match depends on more than the argument type keys
    /// in any other way.
    pub(crate) value_dependent: bool,
    /// Some `multi` candidate has a native positional parameter, so the
    /// winner depends on where the arguments came from (a `my int` variable
    /// or a boxed value), which only the call site tells.
    pub(crate) multi_native: bool,
}

impl Interpreter {
    /// Resolve `cn.method` for `args` through the `where` plan of `mkey`.
    /// Only for a multi [`Self::multi_dispatch_where_plan_cacheable`] says
    /// yes to.
    // Cost: one hash lookup plus the `where` checks the full resolution
    // would run; a new path costs one full resolution.
    pub(crate) fn resolve_via_where_plan(
        &mut self,
        cn: &str,
        method_sym: Symbol,
        mkey: PlanKey,
        args: &[Value],
        target: &Value,
    ) -> Result<Winner, RuntimeError> {
        let plan = self.caches.where_plan_cache.get(&mkey).cloned();
        let mut decided: Vec<bool> = Vec::new();
        if let Some(plan) = &plan {
            let role_bindings = self.types.registry().get_role_param_bindings(cn);
            loop {
                match plan.next(&decided) {
                    Next::Done(winner) => {
                        self.dispatch.dispatch_ambiguous = false;
                        return Ok(winner);
                    }
                    Next::Check(def) => {
                        let bound = self.method_args_match_for_invocant(
                            cn,
                            &def,
                            args,
                            role_bindings.as_ref(),
                            Some(target),
                        )?;
                        decided.push(bound);
                    }
                    Next::Unknown => break,
                }
            }
        }
        // A path not seen yet: resolve in full, replaying what is decided.
        let saved = self.dispatch.where_trace.replace(WhereTrace {
            prefix: decided,
            steps: Vec::new(),
        });
        let resolved = self.resolve_via_sequence_cache(cn, method_sym, args, target);
        let trace = std::mem::replace(&mut self.dispatch.where_trace, saved);
        let resolved = resolved?.map(|(o, d)| (o, Arc::new(d)));
        if let Some(trace) = trace
            && !self.dispatch.dispatch_ambiguous
            && trace.steps.len() >= trace.prefix.len()
        {
            let mut plan = plan.map(|p| WherePlan { paths: p.paths.clone() }).unwrap_or_default();
            plan.paths.push((trace.steps, resolved.clone()));
            self.caches.where_plan_cache.insert(mkey, Arc::new(plan));
        }
        Ok(resolved)
    }

    /// The full (`where`-checked) match of a nominally matched lazy-`where`
    /// candidate, recorded into an armed [`WhereTrace`] -- or answered from
    /// its prefix, when the replay already ran this check.
    // Cost: as `method_args_match_for_invocant` (O(1) for a replayed step).
    pub(super) fn method_args_match_where_checked(
        &mut self,
        call: &super::resolution_lazy_where::CallShape<'_>,
        def: &MethodDef,
    ) -> Result<bool, RuntimeError> {
        let Some(mut trace) = self.dispatch.where_trace.take() else {
            return self.method_args_match_for_invocant(
                call.class_name,
                def,
                call.arg_values,
                call.role_bindings,
                call.invocant,
            );
        };
        let i = trace.steps.len();
        let bound = match trace.prefix.get(i) {
            Some(&b) => b,
            None => {
                // The `where` clause is user code: a dispatch it makes is
                // not part of this walk, so it runs with no trace armed.
                self.method_args_match_for_invocant(
                    call.class_name,
                    def,
                    call.arg_values,
                    call.role_bindings,
                    call.invocant,
                )?
            }
        };
        trace.steps.push(WhereStep {
            def: Arc::new(def.clone()),
            bound,
        });
        self.dispatch.where_trace = Some(trace);
        Ok(bound)
    }

    /// Whether `(class, method)` is a multi whose dispatch is a function of
    /// the argument type keys apart from `where` clauses of its `multi`
    /// candidates: the shape
    /// [`Self::resolve_via_where_plan`] replays. Memoized per
    /// `(class, method)`.
    pub(crate) fn multi_dispatch_where_plan_cacheable(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        class_name: &str,
        method_name: &str,
    ) -> bool {
        if let Some(&c) = self.caches.where_plan_cacheable.get(&(class_sym, method_sym)) {
            return c;
        }
        let shape = self.method_candidate_shape_split(class_name, method_name);
        let cacheable = shape.any_multi && !shape.value_dependent && shape.multi_where;
        self.caches
            .where_plan_cacheable
            .insert((class_sym, method_sym), cacheable);
        cacheable
    }
}
