//! A `.map` or `.grep` whose block runs as light closure calls, without a loop plan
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
use crate::runtime::resolution_grep_loop::{LoopFeed, LoopSource};
use crate::value::{PullOut, SubData};

/// How many elements make the setup of a loop with a native kernel worth it
/// for a block the kernel could run.
const KERNEL_ELEMENTS: usize = 16;

/// Whether a loop that calls `data` once per element, because its signature
/// needs the binder (`-> Int $x`, `-> ($a, $b)`, `|c`) or its value is the
/// container of a variable around it (`{ $w }`), may ask the light front
/// first: nothing else keeps the block off the loops' own body run. A `\a` is
/// the element's container, or its bare value.
// Cost: O(s + p + n), s = the block's top-level statements, p = its
// parameters, n = the ops of a block whose parameters need no binder.
pub(crate) fn signature_block_runs_light(data: &SubData) -> bool {
    use crate::runtime::resolution_map_grep as loops;
    (!data.param_defs.is_empty() || crate::runtime::callback_containers::hands_out_capture(data))
        && !data.body.is_empty()
        && data.assumed_positional.is_empty()
        && data.assumed_named.is_empty()
        && data
            .param_defs
            .iter()
            .all(|pd| !pd.named && (!pd.slurpy || pd.sigilless))
        && data.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine)
        && !loops::sub_is_call_carrier(data)
        && !loops::sub_reads_block_var(data)
        && !loops::sub_declares_named_routines(data)
}

/// What a grep loop has read and found so far, one element a call.
pub(crate) struct LightGrepRun<'a, 'f> {
    /// The source elements: all of them, or with `feed` those read so far.
    pub(crate) items: &'a mut Vec<Value>,
    pub(crate) feed: Option<&'a LoopFeed<'f>>,
    /// The matches, and the source index of each.
    pub(crate) result: &'a mut Vec<Value>,
    pub(crate) matched: &'a mut Vec<usize>,
    /// The source elements taken, the one in flight included.
    pub(crate) consumed: &'a mut usize,
}

impl Interpreter {
    /// Map the elements of `src` through `data` (`arity` elements a call) as
    /// light calls, into `out`. The answer: the first element the loop has to
    /// go on from, or `None` when the map has ended. The caller has already
    /// sent the callbacks that need a real call elsewhere. `elements`: the
    /// array `src` was read from and the index of its first element there.
    // Cost: O(s + n), s = the block's top-level statements, n = its ops, plus
    // a light call per element; O(1) once this Seq has seen the block decline.
    pub(crate) fn light_map_front(
        &mut self,
        data: &crate::gc::Gc<SubData>,
        arity: usize,
        src: &mut LoopSource<'_>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
        elements: Option<&(Value, usize)>,
    ) -> Result<Option<usize>, RuntimeError> {
        let origin = crate::runtime::map_grep_plan::sub_origin(data);
        if slot.light_front == Some((origin, false)) {
            return Ok(Some(0));
        }
        let Some((mut block, kernel_first)) = self.light_front_block(data, arity) else {
            slot.light_front = Some((origin, false));
            return Ok(Some(0));
        };
        if kernel_first
            && src.expected_len() >= KERNEL_ELEMENTS
            && src.has(1)
            // The value the loop binds: a `.grep` hands on element containers.
            && crate::runtime::resolution_map_grep::unobservable_topic(&src.buf[0])
                .as_int()
                .is_some()
        {
            return Ok(Some(0));
        }
        // So is a long run of a block that ends in its topic by the loop's own.
        if block.answers_topic() && src.expected_len() >= KERNEL_ELEMENTS {
            return Ok(Some(0));
        }
        // The element a map around this one is at.
        let outer = block
            .lists_topic()
            .then(|| self.topic_state.topic_element.take());
        let front = self.light_map_items(&mut block, arity, src, out, elements);
        if let Some(outer) = outer {
            self.topic_state.topic_element = outer;
        }
        if !block.is_live() {
            slot.light_front = Some((origin, false));
        }
        slot.light_pull = match front {
            Ok(None) if arity == 1 => block.into_pull(),
            _ => None,
        };
        front
    }

    /// The loop of [`Self::light_map_front`].
    // Cost: a light call per element.
    fn light_map_items(
        &mut self,
        block: &mut super::vm_closure_light_item::LightItemBlock,
        arity: usize,
        src: &mut LoopSource<'_>,
        out: &mut PullOut,
        elements: Option<&(Value, usize)>,
    ) -> Result<Option<usize>, RuntimeError> {
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        let mut i = 0usize;
        while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
            // The loop raises the error of a last group that is too short.
            if arity > 1 && !src.has(i + arity) {
                return Ok(Some(i));
            }
            // If the callback dies, the Seq resumes after this element
            // (#12048).
            out.consumed = consumed_base + i + arity;
            let items = &src.buf[i..i + arity];
            block.bind_element(
                &mut self.topic_state,
                elements.map(|(array, first)| (array, first + i)),
            );
            match self.light_map_item(block, items, &mut out.produced) {
                Some(last) => {
                    if last? {
                        return Ok(None);
                    }
                }
                None => return Ok(Some(i)),
            }
            i += arity;
        }
        Ok(None)
    }

    /// [`Self::light_map_front`] for a `.grep` whose block `data` takes one
    /// element a call: the elements it accepts, into `run`.
    // Cost: as `light_map_front`.
    pub(crate) fn light_grep_front(
        &mut self,
        data: &crate::gc::Gc<SubData>,
        slot: &mut MapGrepPlanSlot,
        run: &mut LightGrepRun<'_, '_>,
    ) -> Result<Option<usize>, RuntimeError> {
        let origin = crate::runtime::map_grep_plan::sub_origin(data);
        if slot.light_front == Some((origin, false)) {
            return Ok(Some(0));
        }
        let Some((mut block, kernel_first)) = self.light_front_block(data, 1) else {
            slot.light_front = Some((origin, false));
            return Ok(Some(0));
        };
        let expected = run.feed.map_or(run.items.len(), |feed| feed.limit);
        if kernel_first && expected >= KERNEL_ELEMENTS {
            return Ok(Some(0));
        }
        let consumed_base = *run.consumed;
        let result_base = run.result.len();
        let mut i = 0usize;
        loop {
            if let Some(feed) = run.feed {
                if run.result.len() - result_base >= feed.limit {
                    return Ok(None);
                }
                if run.items.len() <= i {
                    run.items.extend(feed.fetch(i));
                }
            }
            let Some(item) = run.items.get(i).cloned() else {
                return Ok(None);
            };
            // If the callback dies, the Seq resumes after this element
            // (#12048).
            *run.consumed = consumed_base + i + 1;
            let Some(called) = self.light_grep_item(&mut block, std::slice::from_ref(&item)) else {
                slot.light_front = Some((origin, false));
                return Ok(Some(i));
            };
            let (pred, last) = called?;
            if let Some(pred) = pred
                && self.grep_predicate_verdict(&pred, &item)?
            {
                run.result.push(item);
                run.matched.push(i);
            }
            if last {
                return Ok(None);
            }
            i += 1;
        }
    }
}
