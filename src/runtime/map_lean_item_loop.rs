//! The per-item loop of an rw `.map` over an env-untouched callback, and the
//! item-outcome arms it shares with the general loop (ADR-22833 Amendment 2,
//! B1).
//!
//! An env-untouched callback (`* ~ "x"`, `{ $_ * 2 }` over a plain element)
//! reads its single topic from its slot, captures nothing, binds no name and
//! has no phasers or fixtures. The general loop in
//! `resolution_map_grep_rw.rs` still pays per item for what such a body cannot
//! observe: the `frame_authoritative`/`frame_owned` clones, the write-back
//! closure and its cell, the readonly scope bookkeeping, a fresh seeds `Vec`.
//! This loop runs inside the same pull, after the same setup (package guard,
//! unit switch, `fatal`, nested registers, state scope), and settles every
//! item through [`Interpreter::settle_map_item`], the arms the general loop
//! uses too, so `next`, `last`, `succeed` and an error behave identically.
//! Nothing is re-run and nothing is handed back.

use super::*;
use crate::runtime::resolution_grep_loop::LoopSource;

/// What the loop does after one item.
pub(super) enum MapItemFlow {
    /// Go on with the next item.
    Continue,
    /// `redo`: the same item once more.
    Redo,
    /// `last` ended the map.
    Last,
}

/// The fixed inputs of one lean run.
pub(super) struct LeanMapRun<'a> {
    pub elements: Option<&'a (Value, usize)>,
    pub code: &'a CompiledCode,
    pub compiled_fns: &'a CompiledFns,
    pub declares_routines: bool,
    pub topic_slot: usize,
    /// The element to start from.
    pub start: usize,
    pub consumed_base: usize,
    pub produced_base: usize,
    /// The callback's vouched and owned captures, set on the frame once.
    pub authoritative: &'a [crate::symbol::Symbol],
    pub owned: &'a [crate::symbol::Symbol],
}

impl Interpreter {
    /// Settle one map item's body `outcome`: push its value (`Ok` and a
    /// matched `when`), end the map on `last`, skip on `next`, or propagate
    /// an error. `writeback` publishes a rw topic before the value is read
    /// and is not run on an error.
    // Cost: O(1) plus the reification of a finite lazy result
    // (`reify_finite_pipe_value`).
    pub(super) fn settle_map_item(
        &mut self,
        outcome: Result<(), RuntimeError>,
        seed_topic: Option<&Value>,
        saved_when_matched: bool,
        result: &mut Vec<Value>,
        writeback: impl FnOnce(&Interpreter),
    ) -> Result<MapItemFlow, RuntimeError> {
        match outcome {
            Ok(()) => {
                let val = self
                    .take_last_stack_value()
                    .or_else(|| seed_topic.cloned())
                    .or_else(|| self.env().get_sym(crate::symbol::wk::topic()).cloned())
                    .unwrap_or(Value::NIL);
                writeback(self);
                let val = self.reify_finite_pipe_value(val)?;
                super::resolution_map_grep::push_map_value(result, val);
                Ok(MapItemFlow::Continue)
            }
            Err(e) if e.is_own_next() => {
                writeback(self);
                Ok(MapItemFlow::Continue)
            }
            Err(e) if e.is_own_redo() => {
                writeback(self);
                Ok(MapItemFlow::Redo)
            }
            Err(e) if e.is_own_last() => {
                writeback(self);
                self.async_state.map_grep_last_depth =
                    Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                Ok(MapItemFlow::Last)
            }
            // A matched `when`/`default` escapes as a succeed signal instead
            // of returning normally: absorb it the same way the `Ok` arm does.
            Err(e) if e.is_succeed() => {
                self.topic_state.set_when_matched(saved_when_matched);
                let val = e.return_value.unwrap_or(Value::NIL);
                writeback(self);
                let val = self.reify_finite_pipe_value(val)?;
                super::resolution_map_grep::push_map_value(result, val);
                Ok(MapItemFlow::Continue)
            }
            Err(e) => Err(e),
        }
    }

    /// Run an env-untouched callback over `src` until the pull is satisfied
    /// or `last`. Returns the items taken and whether `last` ended the loop.
    /// `*consumed` names the item being run, so a callback that dies leaves
    /// the Seq to resume after it (#12401).
    // Cost: one body run per element.
    pub(super) fn run_lean_map_items(
        &mut self,
        run: &LeanMapRun<'_>,
        src: &mut LoopSource<'_>,
        result: &mut Vec<Value>,
        consumed: &mut usize,
        mut kernel: Option<crate::vm::vm_map_kernel::MapKernel>,
    ) -> Result<(usize, bool), RuntimeError> {
        // The body binds no name, so it cannot change these: set them once.
        self.frame_authoritative = run.authoritative.to_vec();
        self.frame_owned = run.owned.to_vec();
        let mut params = Vec::new();
        let mut i = run.start;
        let mut array_topic = crate::vm::vm_element_operand_name::ArrayTopic::default();
        while !src.satisfied(result, run.produced_base) && src.has(i + 1) {
            *consumed = run.consumed_base + i + 1;
            let topic = super::resolution_map_grep::unobservable_topic(&src.buf[i]);
            if let Some(k) = kernel.as_mut()
                && let Some(val) = k.call(&topic)
            {
                super::resolution_map_grep::push_map_value(result, val);
                i += 1;
                continue;
            }
            array_topic.bind(self, run.elements.map(|(a, start)| (a, start + i)), &topic);
            let saved_when_matched = self.topic_state.when_matched();
            let outcome = self.run_loop_body_seeded(
                run.code,
                run.compiled_fns,
                run.declares_routines,
                Some((run.topic_slot, topic.clone())),
                &mut params,
            );
            params.clear();
            let flow =
                self.settle_map_item(outcome, Some(&topic), saved_when_matched, result, |_| {})?;
            match flow {
                MapItemFlow::Continue => i += 1,
                MapItemFlow::Redo => {}
                MapItemFlow::Last => return Ok((i, true)),
            }
        }
        Ok((i, false))
    }
}
