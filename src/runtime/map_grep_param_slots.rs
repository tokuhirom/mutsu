//! Which inline-loop callbacks take their parameters in hidden local slots
//! instead of by name in the env (#22907, ADR-22833 D4).
//!
//! An inline `.map`/`.grep` loop runs the callback's body in the consuming
//! frame's env. It used to bind each parameter there by name for every
//! element, and the body's frame setup then copied it back out into the
//! parameter's local slot (`run_reuse_seeded`). When the body cannot reach a
//! parameter by name (`Compiler::loop_params_slot_closed`), the loop-body
//! compile gives the parameters hidden slots (`Compiler::seed_param_locals`)
//! and the loop seeds them directly, with no env write.
//!
//! What still names a parameter is harmless: a mutating method call on it
//! (`CallMethodMut` with its `target_name_idx`) compares the env binding of
//! that name before and after the call (`call_method_mut_site_around`). With
//! no per-element binding it compares whatever the name holds (absent, or the
//! enclosing frame's variable) with itself, so an untouched receiver stays
//! untouched.

use crate::opcode::CompiledCode;
use crate::value::SubData;

/// Whether every one of `data`'s parameters is a plain positional `$name`
/// or `&name` that is not the topic: no type, no trait (`is rw`/`is copy`/`is raw`), no
/// default, no `where`, no sub-signature, not slurpy or optional, not
/// sigilless, and nothing supplied by `.assuming` -- and the body cannot reach
/// one by name (`Compiler::loop_params_slot_closed`). The loop-body compile
/// gives such parameters hidden slots (`Compiler::seed_param_locals`).
// Cost: O(p), p = parameters.
pub(crate) fn slot_bindable_params(data: &SubData) -> bool {
    !data.param_defs.is_empty()
        && data.param_defs.len() == data.params.len()
        && data.assumed_positional.is_empty()
        && data.assumed_named.is_empty()
        && data.param_defs.iter().all(|pd| {
            // A scalar parameter's name carries no sigil (`$p` is `p`); a
            // plain `&f` (no sub-signature) is read through its slot by the
            // body's `CallOnCodeVar` (`OpCode::CallOnCodeVar::local_slot`).
            (!pd.name.starts_with(['@', '%', '&', '\\', '$'])
                || (pd.name.starts_with('&') && pd.code_signature.is_none()))
                && pd.name != "_"
                && !pd.named
                && !pd.optional_marker
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.sigilless
                && pd.default.is_none()
                && pd.type_constraint.is_none()
                && pd.type_capture.is_none()
                && pd.literal_value.is_none()
                && pd.sub_signature.is_none()
                && pd.outer_sub_signature.is_none()
                && pd.where_constraint.is_none()
                && pd.traits.is_empty()
        })
        && crate::compiler::Compiler::loop_params_slot_closed(&data.body, &data.params)
}

/// The hidden slots the loop-body compile gave `data`'s parameters, in order
/// (see [`slot_bindable_params`]); `None` when it gave them none.
// Cost: O(l), l = the body's locals; once per plan.
pub(super) fn slot_bound_param_slots(data: &SubData, code: &CompiledCode) -> Option<Box<[usize]>> {
    let hidden = crate::symbol::wk::loop_param();
    let slots: Box<[usize]> = code
        .locals_sym
        .iter()
        .enumerate()
        .filter(|(_, sym)| **sym == hidden)
        .map(|(slot, _)| slot)
        .collect();
    if slots.is_empty() {
        return None;
    }
    // The compile seeds one per parameter or none (`seed_param_locals`).
    debug_assert_eq!(slots.len(), data.params.len());
    (slots.len() == data.params.len()).then_some(slots)
}

impl crate::runtime::Interpreter {
    /// The implicit `Callable` constraint of an untyped `&name` loop
    /// parameter, which the binder checks for a call (`(1, 2).map(-> $i, &f
    /// { ... })` dies binding `2` to `&f`). Any other parameter passes.
    // Cost: O(1) for a non-`&` parameter; one type match otherwise.
    pub(super) fn check_amp_loop_param(
        &mut self,
        pd: &crate::ast::ParamDef,
        val: &crate::value::Value,
    ) -> Result<(), crate::value::RuntimeError> {
        if !pd.name.starts_with('&')
            || pd.type_constraint.is_some()
            || pd.slurpy
            || self.type_matches_value("Callable", val)
        {
            return Ok(());
        }
        Err(self
            .typecheck_binding_parameter_failure(
                &crate::runtime::types::param_display_name(pd),
                "Callable",
                val,
            )
            .with_parameter_object(pd, Some(&*self)))
    }

    /// Seed `plan`'s slot-bound parameters (#22907) from their env bindings,
    /// for a loop that binds them by name (`.grep`, `.first`, an `is rw` map,
    /// or a short last group): the body reads them only from their hidden
    /// slots, which nothing else fills. A slot `seeds` already holds is left
    /// alone.
    // Cost: O(p^2), p = parameters (a handful).
    pub(super) fn param_seeds_from_env(
        &self,
        plan: &super::map_grep_plan::InlineLoopPlan,
        seeds: &mut Vec<(usize, crate::value::Value)>,
    ) {
        let Some(slots) = plan.param_slots.as_deref() else {
            return;
        };
        for (&slot, &sym) in slots.iter().zip(plan.param_syms.iter()) {
            if seeds.iter().any(|(s, _)| *s == slot) {
                continue;
            }
            let val = self
                .env()
                .get_sym(sym)
                .cloned()
                .unwrap_or(crate::value::Value::NIL);
            seeds.push((slot, val));
        }
    }
}
