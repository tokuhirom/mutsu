//! The **light `ParamDef` closure bind** (#10702).
//!
//! [`super::vm_closure_light_bind`] serves a closure
//! whose signature has no `ParamDef`s at all (a single-parameter pointy block).
//! A WhateverCode (`* + *`) or a multi-parameter pointy block (`-> $a, $b`)
//! *does* carry `ParamDef`s, so every call of one went through the general
//! signature binder's real path — which for an untyped positional `$`
//! parameter reaches one branch, and pays for the whole binder to get there:
//! two filtered argument `Vec`s, a `String` clone of each parameter name into
//! `raw_nonlvalue_params`, a `Symbol::intern` per parameter (the legacy-syms
//! entry point hands the binder no baked `ParamDef` symbols), an implicit-`Any`
//! `type_matches_value`, and the per-parameter type-constraint and readonly
//! passes. Measured on #10702's sequence-generator benchmark that was ~8k of
//! the ~19.4k instructions a `* + *` call cost.
//!
//! Like its sibling this is *not* a second binder. [`crate::param_bind_shape::light_def_params`]
//! accepts a signature only when the general binder's per-parameter answers
//! depend on the declaration alone, and settles them once per code object;
//! [`Interpreter::closure_light_def_bind`] declines (so the general binder runs
//! and keeps its diagnostics) for every argument list whose binding would
//! depend on more than that.

use super::*;

pub(crate) use crate::param_bind_shape::LightDefParam;

impl Interpreter {
    /// Bind `args` to a signature [`crate::param_bind_shape::light_def_params`] accepted, without the
    /// general signature binder, when the arguments make that faithful.
    ///
    /// Returns `true` when the parameters are bound, `false` when nothing was
    /// done and the general binder must run. Exact arity is required, and
    /// every argument must be a plain value of a kind that is always `Any`:
    ///
    /// * a `Pair` / `ValuePair` is a named (or ambiguously named) argument;
    /// * a `VarRef`, or a call-site source name in `pending_call_arg_sources`,
    ///   names a caller variable — an `is raw` parameter then aliases it (with
    ///   writeback), and a plain one takes over its type constraint;
    /// * a `ContainerRef` / `HashEntryRef` cell is a writable location an
    ///   `is raw` parameter binds as such;
    /// * a `Junction` binds whole to a block's `Mu` parameter but autothreads
    ///   a routine's; a type object or an instance binds only when the
    ///   parameter has no implicit `Any` check or the value passes it (`Mu`,
    ///   a class that `is Mu`, fail it, and the error is the binder's).
    ///
    /// For what is left, each parameter's binding is exactly the general
    /// binder's: the value with its precomputed itemization, a `&`-sigiled
    /// alias for a `Callable`, no type constraint (an untyped parameter drops
    /// any inherited one), the precomputed readonly mark, and every positional
    /// argument in `@_`.
    // Cost: O(p), p = parameter count.
    pub(super) fn closure_light_def_bind(
        &mut self,
        data: &crate::value::SubData,
        params: &[LightDefParam],
        args: &[Value],
    ) -> bool {
        if args.len() != params.len() {
            return false;
        }
        for (param, arg) in params.iter().zip(args) {
            if param
                .nominal()
                .is_some_and(|n| !self.light_nominal_admits(n.name(), n.admits(arg)))
            {
                return false;
            }
            if !light_def_arg_is_plain_value(arg)
                && !(light_def_arg_is_object(arg)
                    && (!param.implicit_any() || self.light_arg_is_any(arg)))
            {
                return false;
            }
        }
        if self
            .dispatch
            .pending_call_arg_sources()
            .is_some_and(|sources| {
                sources.len() == args.len() && sources.iter().any(Option::is_some)
            })
        {
            return false;
        }

        // The one-shot channels the general binder consumes on every call
        // (see `closure_light_bind`).
        self.dispatch.discard_pending_call_arg_sources();
        self.dispatch.call_arg_source_slots.clear();

        // The real path publishes every positional argument as `@_` (the
        // legacy path, by contrast, publishes only the unconsumed ones).
        if crate::vm::vm_closure_light_bind::call_owns_args_array(data) {
            self.env_mut().insert_sym(
                crate::symbol::wk::positional_slurpy(),
                Value::real_array(args.to_vec()),
            );
        }

        for ((param, arg), pd) in params.iter().zip(args).zip(data.param_defs.iter()) {
            let val =
                crate::vm::vm_scalar_param_bind::apply_scalar_param_bind(param.bind(), arg.clone());
            // `bind_param_value_sym`'s only branch a plain `$` name can reach
            // besides the store itself.
            // Scalars and aggregates are refused from the tag (ADR-22594).
            if !val.is_scalar_leaf()
                && !val.is_array_view_value()
                && !val.is_hash_view_value()
                && matches!(
                    val.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                )
            {
                self.env_mut().insert(format!("&{}", pd.name), val.clone());
            }
            self.env_mut().insert_sym_noting(param.sym(), val);
            // `bind_param_type_constraint_sym(.., None)`: an untyped parameter
            // shadows a same-named typed lexical, so its inherited constraint
            // entry is dropped. When no constraint was ever registered under
            // this name there is no entry to drop.
            if param.mu_typed() {
                // `bind_param_type_constraint_sym(.., Some("Mu"))`, as the
                // general binder records it for a declared `Mu $x`.
                self.bind_param_type_constraint_sym(&pd.name, param.sym(), Some("Mu"));
            } else if param.nominal().is_some() {
                // The same for `Str $x` / `Int:D $x`, as written.
                let spelling = pd.type_constraint.as_deref();
                self.bind_param_type_constraint_sym(&pd.name, param.sym(), spelling);
            } else if crate::runtime::runtime_var_meta::env_type_constraint_seen_for(param.sym()) {
                self.env_mut()
                    .remove_sym(crate::runtime::runtime_var_meta::type_meta_key_for_sym(
                        param.sym(),
                    ));
            }
            self.lexicals
                .mark_readonly_sym_with(param.sym(), param.readonly());
        }
        true
    }

    /// Whether a light bind may take an argument the parameter's core type
    /// `name` admits by its tag (`admitted`): not when the program declared a
    /// subset under that name (`subset Int of Any where ...`), whose `where`
    /// the general binder runs.
    // Cost: O(1) when no such subset was declared; else one registry probe.
    #[inline]
    pub(super) fn light_nominal_admits(&self, name: &str, admitted: bool) -> bool {
        admitted
            && !(self.types.core_scalar_name_subset
                && self.types.registry().subsets.contains_key(name))
    }
}

/// Whether an argument is an instance or a type object that is not a
/// caller variable. It binds to a light def parameter as a plain value does
/// once the parameter's implicit `Any` check, if it has one
/// ([`LightDefParam::implicit_any`]), admits it: a block parameter defaults
/// to `Mu` and a declared `Mu $x` checks nothing, so a method's `self`
/// handed to a pointy block (`-> $obj, $v { ... }`) binds here (#18267).
// Cost: O(1).
pub(super) fn light_def_arg_is_object(arg: &Value) -> bool {
    !arg.is_varref()
        && matches!(
            arg.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        )
}

/// Whether an argument is a plain value that binds to an untyped `$`
/// parameter the same way whatever the parameter's traits — see
/// [`Interpreter::closure_light_def_bind`] for each refused kind.
// Cost: O(1).
pub(super) fn light_def_arg_is_plain_value(arg: &Value) -> bool {
    // The common kinds answer from the tag (their arms below, ADR-22594).
    if arg.as_int().is_some()
        || arg.as_num().is_some()
        || arg.is_str_value()
        || arg.as_bool().is_some()
        || arg.is_array_view_value()
        || arg.is_hash_view_value()
        || arg.is_sub_value()
    {
        return true;
    }
    !arg.is_varref()
        && matches!(
            arg.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Seq(_)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
        )
}
