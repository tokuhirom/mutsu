//! The scope a deferred `.map`/`.grep` callback runs in, and the pull of one
//! element of a `.map` whose block runs as a light closure call.
//!
//! A `for` loop over a `.map` pulls one element an iteration. The first pull
//! goes through the ordinary loops, which decide how the block runs; when they
//! ended in the light map front (`vm_light_map_front`), the plan slot keeps
//! the body it ran, and [`Interpreter::light_pull_one`] calls it for each later
//! element without asking again (#14779).

use super::vm_closure_light_item::LightItemBlock;
use super::vm_for_source_detach::ForSourceRegistration;
use super::vm_map_grep_pull::follow_detached;
use super::*;
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;
use crate::runtime::accessors_stack::CurrentPackageGuard;
use crate::runtime::loop_handler_depth::LoopHandlerGuard;
use crate::runtime::map_grep_plan::MapGrepPlanSlot;
use crate::symbol::Symbol;
use crate::value::{MapGrepItems, MapGrepMode, PullOut};

/// What [`Interpreter::enter_pull_scope`] displaced.
pub(super) struct PullScope {
    caller_code: usize,
    fatal: bool,
    /// The consuming frame's unit and the scope unit in force there.
    unit: Option<(Symbol, Option<(Symbol, usize)>)>,
    package: Option<CurrentPackageGuard>,
}

/// The parts of a `SeqSource::MapGrep` a one-element pull reads and moves on.
pub(super) struct PulledMap<'a> {
    pub(super) func: &'a Option<Value>,
    pub(super) fatal: bool,
    pub(super) mode: &'a mut MapGrepMode,
    pub(super) items: &'a mut MapGrepItems,
    pub(super) pos: &'a mut usize,
    /// Notices an assignment to the Array `items` reads.
    pub(super) live: Option<&'a ForSourceRegistration>,
}

impl Interpreter {
    /// Switch to the scope the callback `func` of a deferred `.map`/`.grep`
    /// runs in, from the frame that consumes the Seq.
    // Cost: O(1).
    pub(super) fn enter_pull_scope(
        &mut self,
        func: &Option<Value>,
        fatal: bool,
        plan: &mut MapGrepPlanSlot,
    ) -> PullScope {
        // Same contract as `force_lazy_list_vm`: this force IS the
        // effective call site for the callbacks it runs, so a
        // captured-outer lexical the callback mutated (`LAST $ran =
        // True`, `$count++`) has to be drained back into the consuming
        // frame's local slots — the reify is not a call op, so nothing
        // else would.
        let caller_code = self.current_code;
        // `use fatal` is lexical to the `.map` call site, not to
        // whoever consumes the Seq — see `SeqSource::MapGrep::fatal`.
        let saved_fatal = std::mem::replace(&mut self.module.fatal_mode, fatal);
        // Run the callback under its DECLARING package, exactly as
        // `call_compiled_closure_in_unit` does when a Sub value is
        // invoked from a foreign frame. The map loop drives the block
        // through `run_reuse`, which bypasses that guard, and the pull
        // happens wherever the Seq is consumed -- so
        // `class Outer { our sub f(@n) { @n.map({ Inner.new }) } }`
        // consumed from `GLOBAL` could no longer resolve `Inner`
        // (`t/closure-package-nested-class.t`). Eager `map` never hit
        // this because the loop ran inside the declaring routine.
        // Which package that is depends on the callback alone, so a Seq
        // pulled a chunk at a time works it out once (`plan`); only the
        // comparison with the running package is per pull.
        let callback_package = plan.callback_package(|| match func.as_ref().map(Value::view) {
            Some(ValueView::Sub(data))
                if !data.package.as_str().is_empty()
                    && !crate::runtime::utils::has_routine_scope_marker(data.package.as_str()) =>
            {
                Some(data.package)
            }
            _ => None,
        });
        let package = callback_package
            .filter(|&pkg| {
                let current = self.current_package_sym();
                // As `enter_closure_package`: a role method's block stays in
                // the composition that runs it.
                pkg != current && !self.runs_in_composition_of(pkg, current)
            })
            .map(|pkg| self.enter_package_guarded_sym(pkg));
        // And under its DECLARING compunit: the same `run_reuse` bypass skips
        // the unit switch of `call_compiled_closure_with_topic`, so a Seq
        // pulled by another unit's routine (`subtest { (1,).map: { is f() } }`
        // returns the lazy Seq to Test's `subtest`) would resolve the block's
        // imports against that routine's unit (#12161).
        // The inline loop pushes no frame for the callback either, so its
        // declaring compunit's file-scope lexicals (`my constant %keys` of a
        // module whose routine returned the lazy `.map`, Text::T9) are found
        // through the same not-yet-framed marker a multi candidate's `where`
        // uses (`candidate_scope_unit`), not through the consuming frame.
        let saved_unit = match func.as_ref().map(Value::view) {
            // A callback minted while another inline-loop callback ran (a
            // nested `.map` in a lazy `.map`'s block) may record no file of
            // its own; it is in the enclosing callback's unit.
            Some(ValueView::Sub(data)) if data.source_file.is_some() => {
                let unit = self.io.unit_of_source_sym(data.source_file);
                let depth = self.routine_stack().len();
                let saved_scope = self.lexicals.candidate_scope_unit.replace((unit, depth));
                Some((std::mem::replace(&mut self.current_unit, unit), saved_scope))
            }
            _ => None,
        };
        PullScope {
            caller_code,
            fatal: saved_fatal,
            unit: saved_unit,
            package,
        }
    }

    /// Back to the consuming frame's scope, except for the package, which the
    /// guard answered restores.
    // Cost: O(1), plus the pending write-backs of the callback.
    pub(super) fn leave_pull_scope(&mut self, scope: PullScope) -> Option<CurrentPackageGuard> {
        self.module.fatal_mode = scope.fatal;
        if let Some((unit, saved_scope)) = scope.unit {
            self.current_unit = unit;
            self.lexicals.candidate_scope_unit = saved_scope;
        }
        self.reconcile_caller_after_lazy_force(scope.caller_code);
        scope.package
    }

    /// What the callback runs of one pull come to: `result`, with the lazy
    /// lists among the elements produced since `produced_base` settled.
    // Cost: O(p), p = elements produced.
    pub(super) fn settle_pull(
        &mut self,
        result: Result<(), RuntimeError>,
        plan: &mut MapGrepPlanSlot,
        produced_base: usize,
        fatal: bool,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        // A lazy list the callback slipped that cannot be seen to end waits in
        // the plan for the next prefix pull (#14295).
        let result = result.and_then(|()| {
            let slipped =
                self.settle_map_slip_markers(&mut out.produced, produced_base, plan.stream_slips)?;
            if let Some(slipped) = slipped {
                plan.pending_slip = Some((slipped, 0));
            }
            Ok(())
        });
        // A `fail` (and `...`, which IS a `fail`) raised by the
        // callback escapes as a `Control::Fail` error, which the next
        // routine boundary would soften into a returned `Failure`.
        // Under the `use fatal` that was lexically in force at the
        // `.map` CALL — most often an enclosing `try`, which implies
        // it — rakudo throws instead, and that boundary is nowhere
        // near here: it is whichever routine encloses the CONSUMER.
        // So decide it here, where the call site's `fatal` is known,
        // by turning the soft failure into a hard throw.
        result.map_err(|mut e| {
            if fatal && e.is_fail() {
                e.control = None;
            }
            e
        })
    }

    /// Pull one element of a deferred `.map` whose block an earlier pull ran
    /// as light calls: whether the source is exhausted, or `None` when the
    /// ordinary loops have to go on from `pos`. As they do, it leaves `pos`
    /// past an element whose call died.
    // Cost: a light call per source element up to the first that produces one.
    pub(super) fn light_pull_one(
        &mut self,
        source: PulledMap<'_>,
        plan: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<Option<bool>, RuntimeError> {
        let PulledMap {
            func,
            fatal,
            mode,
            items,
            pos,
            live,
        } = source;
        let Some(body) = plan.light_pull.take() else {
            return Ok(None);
        };
        let Some(ValueView::Sub(data)) = func.as_ref().map(Value::view) else {
            return Ok(None);
        };
        if !matches!(mode, MapGrepMode::Map | MapGrepMode::MapRw(_))
            || matches!(plan.element_cells, Some((_, true)))
            || plan.pending_slip.is_some()
            || plan.first_fired
            || out.reads_values
            || self.has_wrap_chain(&data)
            || super::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0
        {
            return Ok(None);
        }
        let mut block = LightItemBlock::of_pull(data.clone(), body);
        let produced_base = out.produced.len();
        let call = self.dispatch.enter_method_call();
        let scope = self.enter_pull_scope(func, fatal, plan);
        // The element a map around this one is at.
        let outer = block
            .lists_topic()
            .then(|| self.topic_state.topic_element.take());
        let mut ended = false;
        let mut declined = false;
        let pulled = {
            let _loop_handler = LoopHandlerGuard::calling(func.as_ref());
            loop {
                if ended || out.produced.len() > produced_base {
                    break Ok(());
                }
                let Some(item) = items.get(*pos) else {
                    ended = true;
                    break Ok(());
                };
                block.bind_element(
                    &mut self.topic_state,
                    match mode {
                        MapGrepMode::MapRw(array) => Self::promotable_array_len(array)
                            .is_some()
                            .then_some((&*array, *pos)),
                        _ => None,
                    },
                );
                let called =
                    self.light_map_item(&mut block, std::slice::from_ref(&item), &mut out.produced);
                let Some(called) = called else {
                    declined = true;
                    break Ok(());
                };
                *pos += 1;
                out.consumed += 1;
                follow_detached(live, items, mode);
                match called {
                    Ok(last) => ended = last,
                    Err(e) => break Err(e),
                }
            }
        };
        if let Some(outer) = outer {
            self.topic_state.topic_element = outer;
        }
        let _package = self.leave_pull_scope(scope);
        plan.stream_slips = true;
        let settled = self.settle_pull(pulled, plan, produced_base, fatal, out);
        self.dispatch.leave_method_call(call);
        // A `last` was this loop's own; no enclosing pull is to see it.
        self.async_state.map_grep_last_depth = None;
        settled?;
        if declined {
            return Ok(None);
        }
        plan.light_pull = block.into_pull();
        // With an element in hand the end stays open: the consumer may push
        // onto the source Array before it asks again.
        Ok(Some(ended))
    }
}
