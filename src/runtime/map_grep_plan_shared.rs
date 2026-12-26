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

use super::map_grep_plan::MapGrepPlanSlotSourceExt as _;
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
        let per_element = slot.item_decides_topic(site_decided)
            && !super::resolution_map_grep::block_keeps_outer_topic(data);
        let index =
            crate::map_grep_plan_data::shared_plan_index(
                kind,
                lexically_in_routine,
                per_element,
                slot.pair_values_copied,
            );
        let copied = slot.pair_values_copied;
        let plan = cc.shared_inline_plans.get_or_build(index, || {
            let mut plan = self.build_inline_loop_plan(data, kind, 0, lexically_in_routine, copied);
            plan.shared_code = Arc::as_ptr(cc) as usize;
            plan.topic_per_element = per_element;
            Arc::new(plan)
        });
        slot.inline = Some(plan.clone());
        Some(plan)
    }

    /// The plan for a capturing closure `data` in loop `kind`, shared with
    /// every closure of its body whose capture has the same shape (ADR-22833
    /// Amendment 1, A1), stored in `slot`; `None` when the capture is not a
    /// layered closure capture or the memo is off (`MUTSU_MAP_PLAN_SHARE=off`).
    ///
    /// A shape plan has `origin` and `shared_code` both `0`, so the slot cache
    /// never answers with it for another callback: every `.map` asks the memo.
    // Cost: O(s), s = the capture's shape size (see `Env::capture_shape`), on
    // a hit; one plan build otherwise.
    pub(super) fn shape_inline_loop_plan(
        &mut self,
        data: &SubData,
        kind: InlineLoopKind,
        slot: &mut MapGrepPlanSlot,
        lexically_in_routine: bool,
        site_decided: bool,
    ) -> Option<Arc<InlineLoopPlan>> {
        if !shape_plans_enabled()
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
        {
            return None;
        }
        let cc = data.compiled_code.as_ref()?;
        if !data.env.has_capture_shape() {
            return None;
        }
        let keeps_outer_topic = super::resolution_map_grep::block_keeps_outer_topic(data);
        let per_element = slot.item_decides_topic(site_decided) && !keeps_outer_topic;
        let index =
            crate::map_grep_plan_data::shared_plan_index(
                kind,
                lexically_in_routine,
                per_element,
                slot.pair_values_copied,
            );
        let hit = cc.shape_inline_plans.find(|key| {
            key.index == index
                && key.authoritative == data.authoritative_captures
                && key.own_cells == data.own_cell_captures
                && key.shape.matches(&data.env)
        });
        let plan = match hit {
            Some(plan) => {
                #[cfg(debug_assertions)]
                self.debug_check_shape_plan(data, kind, lexically_in_routine, &plan);
                plan
            }
            None => {
                let shape = data.env.capture_shape()?;
                let mut plan = self.build_inline_loop_plan(
                    data,
                    kind,
                    0,
                    lexically_in_routine,
                    slot.pair_values_copied,
                );
                plan.topic_per_element = per_element;
                let plan = Arc::new(plan);
                let key = crate::map_grep_plan_data::ShapePlanKey {
                    index,
                    shape,
                    authoritative: data.authoritative_captures.clone(),
                    own_cells: data.own_cell_captures.clone(),
                };
                cc.shape_inline_plans.insert(key, plan.clone());
                plan
            }
        };
        slot.inline = Some(plan.clone());
        Some(plan)
    }

    /// Build `data`'s plan afresh and check that the memoized `plan` agrees
    /// with it on everything the capture decides (A3): a missed shape input
    /// shows here, on every hit in a debug build.
    // Cost: one plan build.
    #[cfg(debug_assertions)]
    fn debug_check_shape_plan(
        &mut self,
        data: &SubData,
        kind: InlineLoopKind,
        lexically_in_routine: bool,
        plan: &InlineLoopPlan,
    ) {
        let fresh = self.build_inline_loop_plan(
            data,
            kind,
            0,
            lexically_in_routine,
            plan.pair_values_copied,
        );
        // Compared as a set: a plan lists its captures in the env's
        // iteration order, which two captures of one shape need not share
        // (#22931), and each capture is installed and restored on its own.
        let keys = |p: &InlineLoopPlan| -> Vec<(Symbol, bool, bool)> {
            let mut keys: Vec<(Symbol, bool, bool)> = p
                .captures
                .iter()
                .map(|c| (c.name, c.overwrites, c.is_temporary))
                .collect();
            keys.sort_unstable_by_key(|(name, _, _)| name.id());
            keys
        };
        debug_assert!(
            keys(&fresh) == keys(plan)
                && fresh.block_authoritative == plan.block_authoritative
                && fresh.temporaries == plan.temporaries,
            "a capture-shape plan disagrees with a fresh build (ADR-22833 A1)"
        );
    }
}

/// Whether the capture-shape plan memo is on: `MUTSU_MAP_PLAN_SHARE=off`
/// turns it off (ADR-22833 D5 / Amendment 1 A3).
// Cost: O(1) after the first call.
fn shape_plans_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_MAP_PLAN_SHARE").map_or(true, |v| v != "off"))
}
