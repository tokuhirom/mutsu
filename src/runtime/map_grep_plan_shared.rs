//! The inline map/grep plan shared by every closure of a capture-free body
//! (#22833).
//!
//! A plan (`super::map_grep_plan::InlineLoopPlan`) is keyed by the callback's
//! address and kept in the Seq that runs it, so a `.map(* * 2)` evaluated in a
//! loop built a new closure and a new plan on every evaluation. A body that
//! reads nothing through its captured env
//! (`CompiledCode::capture_free_closure`) is built with an empty env, and then
//! nothing the plan reads differs between two of its closures: the chunk keeps
//! the plan, and every closure of the body uses it.

use super::*;
use crate::map_grep_plan_data::{InlineLoopKind, InlineLoopPlan, MapGrepPlanSlot};
use crate::value::SubData;
use std::sync::Arc;

/// Whether `data`'s inline plan is the one every closure of its body shares:
/// a capture-free body built with no env but its callable-type and
/// return-type marks, no assumed arguments, no typed parameter and no
/// captures of its own.
// Cost: O(p + e), p = parameters, e = the closure's env entries (at most 2
// when it qualifies).
pub(crate) fn shares_inline_plan(data: &SubData) -> bool {
    data.compiled_code
        .as_ref()
        .is_some_and(|cc| cc.capture_free_closure())
        && data.assumed_positional.is_empty()
        && data.assumed_named.is_empty()
        && data.authoritative_captures.is_empty()
        && data.own_cell_captures.is_empty()
        && data.param_defs.iter().all(|pd| pd.type_constraint.is_none())
        && data.env.iter().all(|(k, _)| {
            *k == crate::symbol::well_known::callable_type()
                || *k == crate::symbol::well_known::return_type()
        })
}

impl Interpreter {
    /// The shared plan for `data` in loop `kind`, stored in `slot`, when
    /// [`shares_inline_plan`] holds; `None` otherwise.
    // Cost: O(p) on a hit (see `shares_inline_plan`); one plan build otherwise.
    pub(super) fn shared_inline_loop_plan(
        &mut self,
        data: &SubData,
        kind: InlineLoopKind,
        slot: &mut MapGrepPlanSlot,
        lexically_in_routine: bool,
        site_decided: bool,
    ) -> Option<Arc<InlineLoopPlan>> {
        let cc = data.compiled_code.as_ref().filter(|_| shares_inline_plan(data))?;
        let per_element = slot.immutable_source
            && !super::resolution_map_grep::block_keeps_outer_topic(data)
            && !site_decided;
        let index =
            crate::map_grep_plan_data::shared_plan_index(kind, lexically_in_routine, per_element);
        let plan = cc.shared_inline_plans.get_or_build(index, || {
            let mut plan = self.build_inline_loop_plan(data, kind, 0, lexically_in_routine);
            plan.shared_code = Arc::as_ptr(cc) as usize;
            plan.topic_per_element = per_element;
            Arc::new(plan)
        });
        slot.inline = Some(plan.clone());
        Some(plan)
    }
}
