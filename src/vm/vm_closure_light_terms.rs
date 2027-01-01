//! The `\x` parameters of a light closure call (#17497, ADR-23784 step 5).
//!
//! A `\x` is the argument itself: the container of a variable, or a value with
//! none behind it. For a body that only computes with it the value is enough
//! ([`mutsu_core::param_capture_shape::ValueParams`]). Any other body (`-> \x { x }`,
//! `-> \x { f(x) }`) gets what a light routine call gives its own
//! (`vm_call_light_sigilless.rs`): the slot holds the shared cell of the
//! variable, or the value as a read-only term, and the frame records which.
//!
//! A call of a code value has the values on the stack and the variables in the
//! call site's descriptor, which `capture_light_element` puts together as it
//! does for a `|c`. A loop hands over the elements' cells, or bare values.

use super::vm_closure_light_def_bind::{light_def_arg_is_object, light_def_arg_is_plain_value};
use super::vm_closure_light_spread::SpreadArgs;
use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::value::SubData;

/// The parameters among `params` that bind the argument's container, one bit
/// each: every `\x` of a body that does more with it than compute.
// Cost: O(p), p = parameters.
pub(super) fn container_terms(
    params: Option<&[crate::vm::LightDefParam]>,
    shape: &LightClosureShape,
) -> u64 {
    params
        .unwrap_or_default()
        .iter()
        .enumerate()
        .filter(|(i, p)| p.sigilless() && shape.value_params.slots & (1u64 << i) == 0)
        .fold(0, |bits, (i, _)| bits | 1u64 << i)
}

/// Whether the parameter of the block `data` at `at` binds its argument's
/// container ([`container_terms`]).
// Cost: O(1) after the body's first call.
pub(super) fn is_container_term(data: &SubData, at: usize) -> bool {
    data.param_defs
        .get(at)
        .is_some_and(|pd| pd.sigilless && !pd.slurpy)
        && data.compiled_code.as_ref().is_some_and(|cc| {
            cc.light_closure_shape
                .get_or_init(|| LightClosureShape::of(cc))
                .as_ref()
                .is_some_and(|shape| at < 64 && shape.value_params.slots & (1u64 << at) == 0)
        })
}

impl Interpreter {
    /// The arguments `stack[start..end]` of the call `arg_sources_idx`
    /// describes, those of the `terms` parameters as the containers they are.
    /// `None` when the general binder has to answer.
    // Cost: O(a), a = arguments, plus one cell promotion per variable among
    // those of `terms`.
    #[inline(never)]
    pub(super) fn light_term_args(
        &mut self,
        terms: u64,
        code: &CompiledCode,
        (start, end): (usize, usize),
        arg_sources_idx: Option<u32>,
    ) -> Option<SpreadArgs> {
        let mut args = self.stack[start..end].to_vec();
        for (i, arg) in args.iter_mut().enumerate() {
            if i >= 64 || terms & (1u64 << i) == 0 {
                continue;
            }
            // The refusal of a store into a typed aggregate names the
            // caller's variable, which only the general binder records.
            if super::vm_call_light_sigilless::is_typed_aggregate(arg) {
                return None;
            }
            *arg = self.capture_light_element(code, arg_sources_idx, i, arg)?;
        }
        Some(SpreadArgs::Items(args))
    }

    /// Whether `arg`, which [`Self::light_term_args`] or a loop prepared, binds
    /// to the container term `param`.
    // Cost: O(1); O(n) for an Array, n = its elements.
    pub(super) fn light_term_admits(
        &self,
        param: &crate::vm::LightDefParam,
        arg: &Value,
        code: &CompiledCode,
    ) -> bool {
        if arg.is_varref()
            || matches!(arg.view(), ValueView::Pair(..))
            || self.light_sigilless_bind(arg, None, code).is_none()
        {
            return false;
        }
        let value = arg.deref_container();
        match param.nominal() {
            Some(n) => self.light_nominal_admits(n.name(), n.admits(&value)),
            None => {
                param.user_type().is_none()
                    && (!param.implicit_any()
                        || (light_def_arg_is_plain_value(&value)
                            || light_def_arg_is_object(&value))
                            && !super::vm_call_light::light_arg_any_needs_lookup(&value))
            }
        }
    }

    /// Whether the slots of `terms` are ones only the body's own ops can name,
    /// so that the frame's record keeps which of them is read-only.
    // Cost: O(p), p = parameters in `terms`.
    pub(super) fn light_terms_are_lean(
        cc: &CompiledCode,
        shape: &LightClosureShape,
        terms: u64,
    ) -> bool {
        !shape.makes_closures
            && (0..64)
                .filter(|i| terms & (1u64 << i) != 0)
                .all(|i| cc.lean_sigilless_param_slot(i))
    }

    /// Record in the running frame, whose env is the call's own, which of the
    /// bound `terms` is a read-only term. `named`: the frame's env holds the
    /// parameters by name.
    // Cost: O(p) env probes, p = parameters in `terms`.
    pub(super) fn mark_light_terms(&mut self, cc: &CompiledCode, terms: u64, named: bool) {
        for slot in (0..cc.locals.len().min(64)).filter(|i| terms & (1u64 << i) != 0) {
            let Some(sym) = cc.local_sym(slot) else {
                continue;
            };
            let held = &self.locals[slot];
            let writable = held.is_container_ref() || held.is_hash_entry_ref_value();
            if self.record_sigilless_slot_verdict(cc, slot, !writable) && !named {
                self.unshadow_light_sigilless_alias(sym);
            } else {
                self.mark_light_sigilless_param(sym, writable);
            }
        }
    }
}
