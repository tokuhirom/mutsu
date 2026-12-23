//! A `.map` whose block runs as light closure calls, without a loop plan
//! (ADR-23196 C3).
//!
//! The map loops compile the block's body, merge its captures into the
//! consuming frame's env and open a nested register scope before the first
//! element (`runtime/map_grep_plan`), about 4 us a `.map`. A block every
//! element of which goes through the light closure call
//! (`vm_closure_light_item`) needs none of it, so the loops ask here first.
//! The first element the light call does not take hands the rest of the loop
//! back to them.

use super::*;
use crate::map_grep_plan_data::MapGrepPlanSlot;
use crate::runtime::resolution_grep_loop::LoopSource;
use crate::value::{PullOut, SubData};

impl Interpreter {
    /// Map the elements of `src` through `data` (`arity` elements a call) as
    /// light calls, into `out`. The answer: the first element the loop has to
    /// go on from, or `None` when the map has ended. The caller has already
    /// sent the callbacks that need a real call elsewhere.
    // Cost: O(s + n), s = the block's top-level statements, n = its ops, plus
    // a light call per element; O(1) once this Seq has seen the block decline.
    pub(crate) fn light_map_front(
        &mut self,
        data: &crate::gc::Gc<SubData>,
        arity: usize,
        src: &mut LoopSource<'_>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<Option<usize>, RuntimeError> {
        let origin = crate::runtime::map_grep_plan::sub_origin(data);
        if slot.light_front == Some((origin, false)) {
            return Ok(Some(0));
        }
        let Some((mut block, kernel_first)) = self.light_front_block(data, arity) else {
            slot.light_front = Some((origin, false));
            return Ok(Some(0));
        };
        if kernel_first && src.has(1) && src.buf[0].as_int().is_some() {
            return Ok(Some(0));
        }
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        let mut i = 0usize;
        while !src.satisfied(&out.produced, produced_base) && src.has(i + 1) {
            // The loop raises the error of a last group that is too short.
            if arity > 1 && !src.has(i + arity) {
                return Ok(Some(i));
            }
            // If the callback dies, the Seq resumes after this element
            // (#12048).
            out.consumed = consumed_base + i + arity;
            let items = &src.buf[i..i + arity];
            match self.light_map_item(&mut block, items, &mut out.produced) {
                Some(last) => {
                    if last? {
                        return Ok(None);
                    }
                }
                None => {
                    slot.light_front = Some((origin, false));
                    return Ok(Some(i));
                }
            }
            i += arity;
        }
        Ok(None)
    }
}
