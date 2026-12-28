//! Per-type dispatch programs for value-dependent multi calls
//! ([#10107](https://github.com/tokuhirom/mutsu/issues/10107)).
//!
//! A [`BareMultiPlan`](super::multi_dispatch_plan) stage already fixes, per
//! argument-type key, which candidates are gathered and in what narrowness
//! order. Binding each of them against the arguments still re-derived, on
//! every call, everything that key already decides: arity, every nominal type
//! check, native-literal admission. Only the checks that read an argument's
//! *value* — a `subset` constraint and a `where` clause — can differ between
//! two calls with the same key.
//!
//! A [`StageProgram`] is that split made explicit, the way Rakudo's
//! dispatcher specializes a multi on the argument types and keeps only the
//! value-dependent guards: built once per stage from the first call with the
//! key, it holds each candidate's precomputed nominal verdict and the list of
//! value checks left to run. [`Interpreter::run_stage_program`] runs those
//! checks and hands the matches to the same settling code the general walk
//! uses (`settle_ranked_matches`), so ties, `is default` and ambiguity are
//! decided exactly as before.
//!
//! A stage gets a program only when every candidate in it that can take the
//! call's arity has a plain positional signature
//! (`args_match_simple_positional`'s shape) and a rank that does not read
//! argument values; any other stage keeps the general walk.

use super::multi_dispatch_plan::PlanEntry;
use super::multi_rank::MultiRank;
use crate::predicate_shape::{IntCompareOp, TopicIntCompare};
use super::*;

mod split_general;

/// A value-dependent check left for call time, against argument `arg`.
enum ValueCheck {
    /// The argument must match a type whose match reads its value (a
    /// `subset`, `UInt`); run through `type_matches_value`.
    Type { arg: usize, constraint: String },
    /// Parameter `param`'s one-argument WhateverCode `where`, precompiled
    /// inline (ADR-0133), run with `$_` bound to the argument.
    Where { arg: usize, param: usize },
    /// A `subset` (or `UInt`) whose whole value-dependent half is one integer
    /// comparison of the argument (`subset Small of Int where * < 100`,
    /// `UInt`'s `* >= 0`), its base type already answered by the key. A
    /// non-`Int` argument, or a user override of the comparison, falls back
    /// to the full `type_matches_value` check of `constraint`.
    IntCompare {
        arg: usize,
        cmp: TopicIntCompare,
        constraint: String,
    },
    /// The argument must equal the value parameter `param` is written as
    /// (`multi fact(0)`), its type already answered by the key.
    Literal { arg: usize, param: usize },
}

struct ProgramStep {
    key: MultiRank,
    def: Arc<FunctionDef>,
    /// Every check that the argument-type key decides, answered once.
    nominal_ok: bool,
    checks: Vec<ValueCheck>,
}

/// One plan stage, specialized to its argument-type key. See the module docs.
pub(crate) struct StageProgram {
    /// In narrowness order; the candidates that cannot take the call's
    /// arity are left out.
    steps: Vec<ProgramStep>,
    /// The winner, or a proven miss, when no check reads argument values.
    /// A dispatch error is never cached.
    settled: std::sync::OnceLock<Option<Arc<FunctionDef>>>,
}

impl StageProgram {
    /// The winner every call of the stage's key gets (`Some(None)`: a proven
    /// miss), when no argument value decides it and it is known.
    // Cost: O(1).
    #[cfg(debug_assertions)]
    pub(crate) fn settled(&self) -> Option<&Option<Arc<FunctionDef>>> {
        self.settled.get()
    }

    /// The candidates the program can pick, in narrowness order: not one the
    /// argument-type key already ruled out.
    // Cost: O(1) to start, O(s) to drain, s = steps.
    pub(crate) fn candidates(&self) -> impl Iterator<Item = &Arc<FunctionDef>> {
        self.steps
            .iter()
            .filter(|step| step.nominal_ok)
            .map(|step| &step.def)
    }

    /// Whether every value check is an inline WhateverCode `where`, a
    /// subset's single integer comparison ([`ValueCheck::IntCompare`]) or a
    /// comparison with a literal; no
    /// other `subset` predicate, which may be any user block. The multi light
    /// call (`vm_multi_plan_light_call`) runs such a program and may still
    /// fall back to the generic path, which runs the checks again; it takes
    /// only a program whose checks are inline expressions of the argument.
    // Cost: O(s·k), s = steps, k = checks per step.
    pub(crate) fn checks_are_inline_wheres(&self) -> bool {
        self.steps.iter().all(|step| {
            step.checks.iter().all(|check| {
                matches!(
                    check,
                    ValueCheck::Where { .. }
                        | ValueCheck::IntCompare { .. }
                        | ValueCheck::Literal { .. }
                )
            })
        })
    }
}

impl Interpreter {
    /// Build the program for `stage` from a call whose arguments carry the
    /// stage's type key, or `None` when some candidate needs the general walk.
    /// With `allow_general`, a candidate of any shape whose verdict the
    /// argument-type key decides (see [`Self::verdict_is_key_decided`]) is
    /// answered once by the general matcher instead of ending the program,
    /// and a call with named arguments may have a program.
    // Cost: O(c·p) type checks, c = candidates, p = parameters; once per key.
    pub(super) fn build_stage_program(
        &mut self,
        args: &[Value],
        stage: &[PlanEntry],
        allow_general: bool,
        site: &CallSite,
    ) -> Option<StageProgram> {
        let has_named = args
            .iter()
            .any(|arg| arg.unwrap_varref().is_string_pair_value());
        if stage.is_empty() || (has_named && !allow_general) {
            return None;
        }
        let mut steps: Vec<ProgramStep> = Vec::with_capacity(stage.len());
        for entry in stage {
            if entry.reads_value {
                return None;
            }
            let def = &entry.def;
            // The stage holds every arity of the name (its tiers are built
            // over all of them); one that cannot take this many positionals
            // never binds, so it needs no step.
            if !has_named && arity_excludes(def, args.len()) {
                continue;
            }
            // The key records every named argument's name, so a candidate
            // with a required named parameter none of them supplies never
            // binds, whatever its other constraints read (Array::Sorted::Util's
            // `inserts(\haystack, $needle, NotFound :$pos!)` beside the
            // `:&cmp`/`:$force` candidate, #15786).
            if required_named_unsupplied(def, args) {
                continue;
            }
            // A placeholder-signature block (`params` of `^a` with no
            // `param_defs`) is matched by arity alone in the general walk.
            let simple = !has_named
                && def.param_defs.len() == args.len()
                && !(def.param_defs.is_empty() && !def.params.is_empty())
                && def.param_defs.iter().all(is_simple_stage_param)
                && Self::simple_where_reads_no_parameter(&def.param_defs);
            if simple {
                let (nominal_ok, checks) =
                    self.with_candidate_package(Some(def.package), |this| {
                        this.split_candidate_checks(args, &def.param_defs, site)
                    })?;
                steps.push(ProgramStep {
                    key: entry.key,
                    def: def.clone(),
                    nominal_ok,
                    checks,
                });
            } else if allow_general && self.verdict_is_key_decided(def) {
                // A `where` that dies needs the general scan's ranking to
                // decide whether it escapes.
                let Ok(nominal_ok) = self.args_match_multi_candidate_in_scope(args, def, site) else {
                    return None;
                };
                steps.push(ProgramStep {
                    key: entry.key,
                    def: def.clone(),
                    nominal_ok,
                    checks: Vec::new(),
                });
            } else if allow_general
                && let Some((nominal_ok, checks)) = self.split_general_step(args, def, site)
            {
                steps.push(ProgramStep {
                    key: entry.key,
                    def: def.clone(),
                    nominal_ok,
                    checks,
                });
            } else {
                return None;
            }
        }
        steps.sort_by(|a, b| a.key.total_cmp(&b.key));
        Some(StageProgram {
            settled: std::sync::OnceLock::new(),
            steps,
        })
    }

    /// Whether the general matcher's verdict on `def` is a pure function of
    /// the argument-type key the stage was built for: no `where`, no `subset`
    /// or type-capture constraint, no literal value, no sub-signature and no
    /// code signature on any parameter (each reads the argument's value or
    /// identity). Defaults are evaluated at bind time, not by the match.
    // Cost: O(p), p = parameters.
    fn verdict_is_key_decided(&self, def: &FunctionDef) -> bool {
        !def.param_defs.is_empty()
            && def
                .param_defs
                .iter()
                .all(|pd| self.param_verdict_is_key_decided(pd))
    }

    /// One parameter of [`Self::verdict_is_key_decided`].
    // Cost: O(1) plus one type-constraint classification.
    fn param_verdict_is_key_decided(&self, pd: &ParamDef) -> bool {
        // An untyped slurpy (`*@pos`, `*%h`, `**@a`, `+@a`) accepts
        // whatever arguments are left, whatever their values: its
        // verdict depends only on how many there are, which the key
        // records (upstream NativeCall's `postcircumfix:<[ ]>(CArray:D
        // \array, *@pos)`).
        if (pd.slurpy || pd.double_slurpy || pd.is_variadic())
            && pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.type_constraint.is_none()
            && pd.type_capture.is_none()
            && pd.no_traits()
        {
            return true;
        }
        pd.where_constraint.is_none()
            && pd.literal_value.is_none()
            && pd.code_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && (pd.sub_signature.is_none() || pd.named_alias)
            && pd.type_capture.is_none()
            && pd.shape_constraints.is_none()
            && !pd.is_variadic()
            && !pd.slurpy
            && !pd.double_slurpy
            && match_neutral_traits(pd)
            // `Int @a` checks the array's declared element type,
            // which the type key does not record; an untyped `@a` /
            // `%h` asks only whether the argument's type does
            // Positional / Associative.
            && !(pd.name.starts_with(['@', '%']) && pd.type_constraint.is_some())
            && !(pd.name.starts_with('&') && pd.type_constraint.is_some())
            && pd.type_constraint.as_deref().is_none_or(|tc| {
                // The cache key records Array, not its element type:
                // Positional[Int] may bind for one Array and fail for
                // another with the same key. A native `array[T]` is
                // keyed by its own declared type
                // (`multi_arg_type_keys`), so its verdict is the
                // key's (Array::Sorted::Util's `array[str] $a`
                // candidates, #15786).
                (!tc.contains('[') || is_native_array_constraint(tc))
                    && !self.type_constraint_is_value_dependent(tc)
                    && self.try_resolved_type_capture_name(tc).is_none()
            })
    }




    /// Answer every key-decided check of one candidate now, and list the
    /// value checks left. `None` when a constraint still needs resolving
    /// (a type capture, a package alias), which is the general walk's job.
    fn split_candidate_checks(
        &mut self,
        args: &[Value],
        param_defs: &[ParamDef],
        site: &CallSite,
    ) -> Option<(bool, Vec<ValueCheck>)> {
        let mut nominal_ok = true;
        let mut checks = Vec::new();
        for (idx, (pd, raw)) in param_defs.iter().zip(args).enumerate() {
            let arg = crate::runtime::types::unwrap_varref_value_for_dispatch(raw);
            match pd.type_constraint.as_deref() {
                Some(tc) => {
                    if self.try_resolved_type_capture_name(tc).is_some()
                        || self.written_param_constraint(pd, tc).is_some()
                    {
                        return None;
                    }
                    // A smiley'd subset (`UInt:D`) is still a subset: its
                    // value half reads the argument, so it must not be answered
                    // once per key as a nominal type. The definedness half is
                    // key-decided (the key tells a type object from an
                    // instance), and answered here.
                    let (base, smiley) = crate::runtime::types::strip_type_smiley(tc);
                    if self.types.constraint_is_subset(base) {
                        let concrete = crate::runtime::types::value_is_concrete(&arg);
                        nominal_ok &= match smiley {
                            Some(":D") => concrete,
                            Some(":U") => !concrete,
                            _ => true,
                        };
                        match self.int_compare_subset_check(idx, base, tc, &arg) {
                            Some((base_ok, check)) => {
                                nominal_ok &= base_ok;
                                checks.push(check);
                            }
                            None => checks.push(ValueCheck::Type {
                                arg: idx,
                                constraint: tc.to_string(),
                            }),
                        }
                    } else if !self.native_dispatch_arg_matches(tc, args, Some(idx), site)
                        // A check that threw is the general walk's to raise.
                        || !self.param_constraint_accepts(tc, &arg).ok()?
                    {
                        nominal_ok = false;
                    }
                }
                None => {
                    if !self.type_matches_value("Any", &arg) {
                        nominal_ok = false;
                    }
                }
            }
            if pd.where_constraint.is_some() {
                checks.push(ValueCheck::Where {
                    arg: idx,
                    param: idx,
                });
            }
        }
        Some((nominal_ok, checks))
    }

    /// The [`ValueCheck::IntCompare`] for an argument `arg` constrained by
    /// the subset `tc` (spelled `constraint` with its smiley, which the
    /// fallback check keeps), with whether the key admits the subset's base type,
    /// or `None` when the subset's check is not that shape: its predicate is
    /// not one integer comparison of the value or closes over lexicals, its
    /// base is not a plain nominal type, or the name resolves through a
    /// lexical alias or a spelling `type_matches_value` takes apart.
    // Cost: O(1) plus one nominal type check of `arg`; once per key.
    fn int_compare_subset_check(
        &mut self,
        idx: usize,
        tc: &str,
        constraint: &str,
        arg: &Value,
    ) -> Option<(bool, ValueCheck)> {
        let check = |cmp| ValueCheck::IntCompare {
            arg: idx,
            cmp,
            constraint: constraint.to_string(),
        };
        let (base, cmp) = self.int_compare_subset(tc)?;
        Some((self.type_matches_value(&base, arg), check(cmp)))
    }

    /// The base type and integer comparison the subset `tc` (no smiley)
    /// consists of; `None` as for [`Self::int_compare_subset_check`].
    // Cost: O(1).
    pub(crate) fn int_compare_subset(&self, tc: &str) -> Option<(String, TopicIntCompare)> {
        if tc == "UInt" && !self.core_name_subset_applies(tc) {
            // `subset UInt of Int where * >= 0`, matched natively. A unit's
            // own `subset UInt` takes the general subset path below (#21450).
            let cmp = TopicIntCompare {
                op: IntCompareOp::Ge,
                rhs: 0,
            };
            return Some(("Int".to_string(), cmp));
        }
        if tc.contains([':', '[', '(', '\0']) {
            return None;
        }
        let subset = self.types.registry().subsets.get(tc).cloned()?;
        if subset.predicate_closure.is_some()
            || subset.base.contains([':', '[', '(', '\0'])
            || self.types.constraint_is_subset(&subset.base)
        {
            return None;
        }
        let cmp = subset.predicate_int_compare?;
        if let Some(bound) = self.type_name_binding(tc)
            && !matches!(bound.view(), ValueView::Package(name) if name.as_str() == tc)
        {
            return None;
        }
        Some((subset.base.clone(), cmp))
    }

    /// Run `program` against this call's arguments: the per-call half of a
    /// stage, equivalent to `choose_from_plan_stage`.
    // Cost: O(c) plus the value checks, c = candidates up to the best rank.
    pub(crate) fn run_stage_program(
        &mut self,
        name: &str,
        args: &[Value],
        program: &StageProgram,
    ) -> Resolved {
        if let Some(winner) = program.settled.get() {
            return Ok(winner.clone());
        }
        let mut matches: Vec<(MultiRank, Arc<FunctionDef>)> = Vec::new();
        let mut best_key: Option<MultiRank> = None;
        for step in &program.steps {
            // Ruled out by the argument types: asked first, since ranking it
            // against the best match walks the type hierarchy.
            if !step.nominal_ok {
                continue;
            }
            // Strictly wider than the best match and comparable with it; an
            // incomparable one is still a contender (#11943).
            if let Some(best) = best_key
                && step
                    .key
                    .scan_may_skip(&best, &|x, y| self.nominal_type_conforms(x, y))
            {
                continue;
            }
            let captures = match step
                .checks
                .iter()
                .any(|check| matches!(check, ValueCheck::Where { .. }))
            {
                true => self.candidate_where_captures(&step.def),
                false => Vec::new(),
            };
            let ok = self.with_candidate_scope(&step.def, |this| {
                this.with_candidate_captures(captures, |this| {
                    this.run_value_checks(args, &step.def.param_defs, &step.checks)
                })
            })?;
            if !ok {
                continue;
            }
            best_key.get_or_insert(step.key);
            matches.push((step.key, step.def.clone()));
        }
        if matches.is_empty() {
            if program.steps.iter().all(|step| step.checks.is_empty()) {
                let _ = program.settled.set(None);
            }
            return Ok(None);
        }
        let tier_bind_check = matches.first().is_some_and(|(rank, _)| rank.tier_bind_check);
        let matches = self.prune_incomparable_matches(name, args, matches)?;
        let key_decided = program.steps.iter().all(|s| s.checks.is_empty());
        let settled = self.settle_ranked_matches(
            name,
            args,
            matches,
            None,
            tier_bind_check,
        );
        if key_decided
            && let Ok(Some(winner)) = &settled
        {
            let _ = program.settled.set(Some(winner.clone()));
        }
        settled
    }

    fn run_value_checks(
        &mut self,
        args: &[Value],
        param_defs: &[ParamDef],
        checks: &[ValueCheck],
    ) -> Result<bool, RuntimeError> {
        for check in checks {
            match check {
                ValueCheck::Type { arg, constraint } => {
                    let value = split_general::check_operand(&args[*arg]);
                    if !self.type_matches_value_checked(constraint, &value)? {
                        return Ok(false);
                    }
                }
                ValueCheck::Where { arg, param } => {
                    let value = split_general::check_operand(&args[*arg]);
                    if !self.simple_where_holds(&param_defs[*param], value)? {
                        return Ok(false);
                    }
                }
                ValueCheck::IntCompare {
                    arg,
                    cmp,
                    constraint,
                } => {
                    let value = split_general::check_operand(&args[*arg]);
                    let holds = match self.topic_int_compare_holds(*cmp, &value) {
                        Some(holds) => holds,
                        None => self.type_matches_value_checked(constraint, &value)?,
                    };
                    if !holds {
                        return Ok(false);
                    }
                }
                ValueCheck::Literal { arg, param } => {
                    // The general matcher's own comparison.
                    let holds = param_defs[*param]
                        .literal_value
                        .as_ref()
                        .is_some_and(|literal| split_general::check_operand(&args[*arg]) == *literal);
                    if !holds {
                        return Ok(false);
                    }
                }
            }
        }
        Ok(true)
    }
}

/// A `{*}` proto's own signature gate for one argument type key, when its
/// value half is only integer comparisons (`UInt:D $k`, a `subset` of one
/// comparison): its nominal half passed for the key, and these checks run per
/// call. Pure, so a failing gate can fall back to the generic path, which
/// checks the proto again (#22600).
pub(crate) struct ProtoGate {
    checks: Vec<ValueCheck>,
}

impl Interpreter {
    /// The [`ProtoGate`] of `proto` for a call with these arguments, or `None`
    /// when its signature reads more of a value than such checks, or its
    /// nominal half refuses this key.
    // Cost: O(p) type checks, p = the proto's parameters; once per key.
    pub(crate) fn proto_gate(
        &mut self,
        args: &[Value],
        proto: &FunctionDef,
        site: &CallSite,
    ) -> Option<ProtoGate> {
        let simple = proto.param_defs.len() == args.len()
            && proto.param_defs.iter().all(is_simple_stage_param)
            && !proto.param_defs.iter().any(|pd| pd.where_constraint.is_some())
            && !args
                .iter()
                .any(|arg| arg.unwrap_varref().is_string_pair_value());
        let (nominal_ok, checks) = if simple {
            self.with_candidate_package(Some(proto.package), |this| {
                this.split_candidate_checks(args, &proto.param_defs, site)
            })?
        } else {
            // Named parameters, or a call with a named argument
            // (`proto chebyshev(UInt:D $k, $x, :$type, :$method) {*}`).
            self.split_general_step(args, proto, site)?
        };
        (nominal_ok && checks.iter().all(|c| matches!(c, ValueCheck::IntCompare { .. })))
            .then_some(ProtoGate { checks })
    }

    /// Whether `gate` admits these arguments.
    // Cost: O(c), c = the gate's comparisons.
    pub(crate) fn proto_gate_holds(&mut self, gate: &ProtoGate, args: &[Value]) -> bool {
        self.run_value_checks(args, &[], &gate.checks)
            .unwrap_or(false)
    }
}

/// Whether `tc` names a native array type, `array[T]` with a native
/// element type `T` (a `:D`/`:U` smiley allowed): an argument matches
/// it only through its own declared native-array type.
// Cost: O(n), n = the constraint's length.
fn is_native_array_constraint(tc: &str) -> bool {
    let tc = tc
        .strip_suffix(":D")
        .or_else(|| tc.strip_suffix(":U"))
        .unwrap_or(tc);
    tc.strip_prefix("array[")
        .and_then(|rest| rest.strip_suffix(']'))
        .is_some_and(crate::native_types::is_core_native_type_name)
}

/// Whether `def` has a required named parameter (a plain `:$name!`,
/// `:@name!`, `:%name!` or `:&name!`, no alias) that no named argument
/// in `args` supplies: such a candidate never binds this call.
// Cost: O(p·a), p = parameters, a = arguments.
fn required_named_unsupplied(def: &FunctionDef, args: &[Value]) -> bool {
    def.param_defs.iter().any(|pd| {
        pd.named
            && pd.required
            && !pd.slurpy
            && !pd.double_slurpy
            && !pd.named_alias
            && pd.sub_signature.is_none()
            && !args.iter().any(|arg| {
                let arg = arg.unwrap_varref();
                matches!(arg.view(), ValueView::Pair(key, _)
                    if crate::runtime::Interpreter::named_arg_consumed(std::slice::from_ref(pd), key))
            })
    })
}

/// Whether `def` cannot bind `positionals` positional arguments (and no
/// named ones): it requires more, or takes fewer and has no slurpy.
// Cost: O(p), p = parameters of `def`.
fn arity_excludes(def: &FunctionDef, positionals: usize) -> bool {
    // A placeholder-signature block is matched on `params` instead.
    if def.param_defs.is_empty() && !def.params.is_empty() {
        return false;
    }
    let mut count = 0usize;
    let mut required = 0usize;
    for p in def.param_defs.iter().filter(|p| !p.named) {
        if p.slurpy || p.double_slurpy || p.is_variadic() {
            return required > positionals;
        }
        count += 1;
        if !(p.optional_marker || p.default.is_some()) {
            required += 1;
        }
    }
    required > positionals || count < positionals
}

/// [`Interpreter::is_simple_positional_param`] that also takes a `:D`/`:U`
/// smiley on the type: the definedness half is in the argument type key,
/// and [`Interpreter::split_candidate_checks`] answers it once per key (for a
/// subset as for a nominal type). Without it a `UInt:D` or `Int:D` family
/// (`Math::Polynomial::Chebyshev`, #22600) had no program and ranked its
/// candidates on every call.
// Cost: O(1); a copy of the parameter when it has a smiley, once per key.
fn is_simple_stage_param(pd: &ParamDef) -> bool {
    match pd
        .type_constraint
        .as_deref()
        .and_then(|tc| tc.strip_suffix(":D").or_else(|| tc.strip_suffix(":U")))
    {
        Some(base) => {
            let mut plain = pd.clone();
            plain.type_constraint = Some(base.to_string());
            Interpreter::is_simple_positional_param(&plain)
        }
        None => Interpreter::is_simple_positional_param(pd),
    }
}

/// Whether `pd`'s traits leave the match alone: none, or only `is copy`,
/// which changes what the body binds, not which arguments are accepted.
// Cost: O(t), t = traits.
fn match_neutral_traits(pd: &ParamDef) -> bool {
    pd.no_traits() || (!pd.does_target && pd.traits.iter().all(|t| t == "copy"))
}
