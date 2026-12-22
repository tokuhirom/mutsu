//! General program steps for candidates whose only value-reading parameters
//! are `subset`s and positional literals (#22600).
//!
//! A candidate of a general shape (named parameters, `is copy`, defaults) gets
//! a key-decided step only when the general matcher's whole verdict is a
//! function of the argument-type key. A positional `UInt:D $k` breaks that:
//! `UInt` is a subset, so its check reads the argument's value. Quantile's
//! `multi sub chebyshev(UInt:D $k, $x, Str:D :$type = 'T', :$method is copy)`
//! and `b-spline-basis(UInt:D $d, UInt:D $i, $x, :$knots is copy)` therefore
//! re-ran the general walk, trial-binding the candidate, on every call.
//!
//! The same holds for a named `UInt:D :degree(:$d)!`, as in
//! `b-spline-basis-value(UInt:D :degree(:$d)!, ..., Numeric:D :arg(:argument(:$x))!)`.
//!
//! Such a candidate is split instead: the general matcher answers, once per
//! key, a copy of it with those subset constraints set aside, and each subset
//! becomes a per-call [`ValueCheck`] on its argument, as a plain positional
//! candidate's subset already does (`split_candidate_checks`).
//!
//! A literal (`multi fact(0)` beside `multi fact(Int $n)`) is split the same
//! way: its type is the key's to answer, and the comparison with the literal
//! runs per call.

use super::*;

impl Interpreter {
    /// The nominal verdict and per-call value checks of `def` for this key,
    /// when every parameter is key-decided except subset and literal ones
    /// (see the module docs); `None` otherwise.
    // Cost: O(p) plus one general match, p = parameters; once per key.
    pub(super) fn split_general_step(
        &mut self,
        args: &[Value],
        def: &FunctionDef,
        site: &CallSite,
    ) -> Option<(bool, Vec<ValueCheck>)> {
        if def.param_defs.is_empty() {
            return None;
        }
        // The argument index of each positional, in order: the key records
        // every argument's position, named pairs included, so this mapping is
        // the same for every call with the key.
        let positional_args: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, arg)| !arg.unwrap_varref().is_string_pair_value())
            .map(|(idx, _)| idx)
            .collect();
        let mut relaxed: Vec<(usize, Option<usize>)> = Vec::new();
        let mut ordinal = 0usize;
        for (param_idx, pd) in def.param_defs.iter().enumerate() {
            let slurpy = pd.slurpy || pd.double_slurpy || pd.is_variadic();
            let positional = !pd.named && !slurpy;
            let arg_idx = if positional {
                ordinal += 1;
                positional_args.get(ordinal - 1).copied()
            } else if pd.named && !slurpy {
                // The last pair the parameter takes binds it, as in the
                // binder; the key fixes which argument that is.
                args.iter().rposition(|arg| {
                    let arg = arg.unwrap_varref();
                    arg.is_string_pair_value()
                        && matches!(arg.view(), ValueView::Pair(key, _)
                            if Self::named_arg_consumed(std::slice::from_ref(pd), key))
                })
            } else {
                None
            };
            if self.param_verdict_is_key_decided(pd) {
                continue;
            }
            if slurpy
                || !(self.subset_only_reads_value(pd) || self.literal_only_reads_value(pd))
            {
                return None;
            }
            relaxed.push((param_idx, arg_idx));
        }
        if relaxed.is_empty() {
            return None;
        }
        let mut nominal_def = def.clone();
        let mut params = (*nominal_def.param_defs).clone();
        for &(param_idx, _) in &relaxed {
            let pd = &mut params[param_idx];
            // A literal's type stays: the key decides it.
            if pd.literal_value.take().is_none() {
                pd.type_constraint = None;
            }
        }
        nominal_def.param_defs = std::sync::Arc::new(params);
        let mut nominal_ok = self
            .args_match_multi_candidate_in_scope(args, &nominal_def, site)
            .ok()?;
        let mut checks = Vec::with_capacity(relaxed.len());
        for (param_idx, arg_idx) in relaxed {
            // An omitted required parameter already failed the nominal
            // match above. An omitted optional one binds its default (or
            // the implicit nominal type object), which the general binder
            // checks against the subset: leave such a key to it.
            let Some(arg_idx) = arg_idx else {
                let pd = &def.param_defs[param_idx];
                let required = if pd.named {
                    pd.required
                } else {
                    !pd.optional_marker && pd.default.is_none()
                };
                if required && !nominal_ok {
                    continue;
                }
                return None;
            };
            if def.param_defs[param_idx].literal_value.is_some() {
                checks.push(ValueCheck::Literal {
                    arg: arg_idx,
                    param: param_idx,
                });
                continue;
            }
            let tc = def.param_defs[param_idx].type_constraint.as_deref()?;
            let arg = check_operand(&args[arg_idx]);
            let (base, smiley) = crate::runtime::types::strip_type_smiley(tc);
            let concrete = crate::runtime::types::value_is_concrete(&arg);
            nominal_ok &= match smiley {
                Some(":D") => concrete,
                Some(":U") => !concrete,
                _ => true,
            };
            match self.int_compare_subset_check(arg_idx, base, tc, &arg) {
                Some((base_ok, check)) => {
                    nominal_ok &= base_ok;
                    checks.push(check);
                }
                None => checks.push(ValueCheck::Type {
                    arg: arg_idx,
                    constraint: tc.to_string(),
                }),
            }
        }
        Some((nominal_ok, checks))
    }

    /// Whether `pd` is a positional literal whose type the argument-type key
    /// decides, so only the comparison with the literal reads the argument's
    /// value.
    // Cost: O(1) plus one type-constraint classification.
    pub(in crate::runtime) fn literal_only_reads_value(&self, pd: &ParamDef) -> bool {
        if !pd.is_literal() || pd.named || pd.literal_value.is_none() {
            return false;
        }
        let mut plain = pd.clone();
        plain.literal_value = None;
        self.param_verdict_is_key_decided(&plain)
    }

    /// Whether `pd`'s only value-reading part is a plain `subset` type
    /// constraint (with an optional smiley), which a [`ValueCheck`] can run
    /// per call: no `where`, literal, signature (a named alias's
    /// `:degree(:$d)` aside), capture, shape or trait that changes the
    /// match, and not a container sigil.
    // Cost: O(1) plus one subset lookup.
    pub(in crate::runtime) fn subset_only_reads_value(&self, pd: &ParamDef) -> bool {
        pd.where_constraint.is_none()
            && pd.literal_value.is_none()
            && pd.code_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && (pd.sub_signature.is_none()
                || (pd.named_alias
                    && pd.sub_signature.as_deref().is_some_and(|inner| {
                        inner.iter().all(|ipd| {
                            ipd.type_constraint.is_none() && ipd.where_constraint.is_none()
                        })
                    })))
            && pd.type_capture.is_none()
            && pd.shape_constraints.is_none()
            && !pd.sigilless
            && super::match_neutral_traits(pd)
            && !pd.name.starts_with(['@', '%', '&'])
            && pd.type_constraint.as_deref().is_some_and(|tc| {
                let (base, _) = crate::runtime::types::strip_type_smiley(tc);
                !tc.contains(['[', '(']) && self.types.constraint_is_subset(base)
                    && self.try_resolved_type_capture_name(tc).is_none()
            })
    }
}

/// The value a [`ValueCheck`] tests for argument `arg`: a named argument's
/// pair value, or the positional argument itself.
// Cost: O(1).
pub(super) fn check_operand(arg: &Value) -> Value {
    let arg = crate::runtime::types::unwrap_varref_value_for_dispatch(arg);
    if arg.is_string_pair_value()
        && let ValueView::Pair(_, value) = arg.view()
    {
        return crate::runtime::types::unwrap_varref_value_for_dispatch(value);
    }
    arg
}
