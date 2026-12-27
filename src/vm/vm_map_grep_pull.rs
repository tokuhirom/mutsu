//! Pulling a deferred `.map` / `.grep` Seq (`SeqSource::MapGrep`,
//! docs/adr/0058): the callback runs when the Seq is consumed, not at the
//! `.map` call.
//!
//! A full pull runs the callback over every source element not yet pulled.
//! A prefix pull (#9158) runs it over only as many elements as the consumer
//! needs, as Rakudo's pull-one iterator does: a consuming `.head(n)` /
//! `.first` (`take_seq_prefix`) and a boolification (`?@a.grep(...)`,
//! `eval_truthy`, which keeps the Seq and resumes it later) both go through
//! [`Interpreter::pull_map_grep_prefix`].
//!
//! The prefix pull drives the ordinary eager loops (`eval_map_over_items`,
//! `eval_grep_over_items`, the rw map, the promoting grep) over successive
//! chunks of the source. A chunk is exactly as long as the number of
//! elements still missing: every element produced needs at least one source
//! element, so the callback never runs over an element the consumer did not
//! need.

use super::vm_for_source_detach::{ForSourceRegistration, LiveItems};
use super::*;
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;
use crate::runtime::map_grep_plan::MapGrepPlanSlot;
use crate::runtime::resolution_grep_loop::{LoopFeed, LoopSource};
use crate::value::{MapGrepItems, MapGrepMode, PullOut, SeqSource};

impl Interpreter {
    /// Pull every not-yet-pulled element of a deferred `.map`/`.grep`
    /// (`source` must be a [`SeqSource::MapGrep`]).
    // Cost: one callback call per source element from `pos` on, e - pos,
    // e = source elements.
    pub(super) fn pull_map_grep_rest(
        &mut self,
        source: &SeqSource,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut out = PullOut::default();
        self.pull_map_grep_rest_into(source, &mut out)?;
        Ok(out.produced)
    }

    /// [`Self::pull_map_grep_rest`] into `out`, which holds what was produced
    /// and consumed when the callback dies (#12401).
    // Cost: as [`Self::pull_map_grep_rest`].
    pub(super) fn pull_map_grep_rest_into(
        &mut self,
        source: &SeqSource,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        let SeqSource::MapGrep {
            items,
            pos,
            func,
            fatal,
            mode,
            plan,
        } = source
        else {
            return Ok(());
        };
        // One loop run over the whole rest: the plan is built once either
        // way, so a scratch copy of the slot costs nothing.
        let mut plan = plan.clone();
        plan.stream_slips = false;
        if let Some((slipped, mut at)) = plan.pending_slip.take() {
            // What an earlier prefix pull left slipped comes before the rest.
            while let Some(elem) = self.pull_source_element(&slipped, at)? {
                out.produced.push(elem);
                at += 1;
            }
        }
        if matches!(items, MapGrepItems::Chain(_)) {
            // A scratch copy, as for the plan: the chain itself is shared.
            let mut source = source.clone();
            return self
                .pull_map_grep_chain_into(&mut source, usize::MAX, out)
                .map(|_| ());
        }
        let mut at = *pos;
        loop {
            let produced = out.produced.len();
            let last = self.pull_chunk_step(
                func,
                *fatal,
                mode,
                &mut plan,
                items,
                &mut at,
                items.len(),
                None,
                out,
            )?;
            // The loop stopped at a `Proxy`: read it before the callback runs
            // again (#24237).
            if !self.fetch_produced_proxies(out, produced)? || last {
                return Ok(());
            }
            if at >= items.len() {
                // It stopped on the last element, so `LAST` is still due.
                if plan.last_phaser_due() {
                    let end = items.len();
                    self.pull_chunk_step(
                        func, *fatal, mode, &mut plan, items, &mut at, end, None, out,
                    )?;
                }
                return Ok(());
            }
        }
    }

    /// FETCH the `Proxy` objects a pull for a consumer that reads values
    /// produced since `produced_base`. Whether there was one.
    // Cost: O(1) for a consumer that does not; else O(e), e = the elements
    // produced since, plus the FETCH bodies' own work.
    pub(super) fn fetch_produced_proxies(
        &mut self,
        out: &mut PullOut,
        produced_base: usize,
    ) -> Result<bool, RuntimeError> {
        if !out.reads_values {
            return Ok(false);
        }
        let mut fetched = false;
        for at in produced_base..out.produced.len() {
            if out.produced[at].holds_proxy() {
                let proxy = out.produced[at].deref_container();
                out.produced[at] = self.fetch_proxy_for_store(proxy)?;
                fetched = true;
            }
        }
        Ok(fetched)
    }

    /// [`Self::pull_map_grep_rest`] for a source that stays in use afterwards
    /// (an `Iterator`'s stream, #10186): advances `pos` to the end, so the
    /// source reports itself exhausted. Returns the same shape as
    /// [`Self::pull_map_grep_prefix`].
    // Cost: one callback call per source element from `pos` on.
    pub(crate) fn pull_map_grep_remaining(
        &mut self,
        source: &mut SeqSource,
    ) -> Result<(Vec<Value>, bool), RuntimeError> {
        if let SeqSource::IoLines { .. } = source {
            return self.pull_map_grep_prefix(source, usize::MAX);
        }
        let out = self.pull_map_grep_rest(source)?;
        if let SeqSource::MapGrep { items, pos, .. } = source {
            *pos = items.len();
        }
        Ok((out, true))
    }

    /// Pull at least `needed` more elements from a deferred `.map`/`.grep`
    /// `source` (a [`SeqSource::MapGrep`]), advancing its `pos`. Returns the
    /// elements produced (a `Slip` from the callback can overshoot `needed`)
    /// and whether the source is now exhausted — it ran out, or the callback
    /// said `last`.
    // Cost: as [`Self::pull_map_grep_prefix_into`].
    pub(crate) fn pull_map_grep_prefix(
        &mut self,
        source: &mut SeqSource,
        needed: usize,
    ) -> Result<(Vec<Value>, bool), RuntimeError> {
        let mut out = PullOut::default();
        let exhausted = self.pull_map_grep_prefix_into(source, needed, &mut out)?;
        Ok((out.produced, exhausted))
    }

    /// [`Self::pull_map_grep_prefix`] into `out`, returning whether the source
    /// is exhausted. When the callback dies, `pos` is already past the
    /// failing element and `out` holds what was produced before it, so the
    /// caller keeps both and the next pull resumes there (#12401).
    ///
    /// A `grep` can be run a chunk at a time only when its callback binds one
    /// element per call and has no `FIRST` / `LAST` phaser: the grep loop
    /// still fires its `FIRST` once per loop run, and its multi-parameter and
    /// slurpy shapes read a whole window. A `map`'s phasers fire once per Seq
    /// (`MapGrepPlanSlot::take_first_phaser`). Anything else, and a map over
    /// a shaped array's leaves, is pulled whole.
    // Cost: one callback call per source element up to the `needed`-th
    // element produced (for `.grep`, up to the `needed`-th match).
    pub(crate) fn pull_map_grep_prefix_into(
        &mut self,
        source: &mut SeqSource,
        needed: usize,
        out: &mut PullOut,
    ) -> Result<bool, RuntimeError> {
        if let SeqSource::MapGrep {
            items: MapGrepItems::Chain(_),
            ..
        } = source
        {
            return self.pull_map_grep_chain_into(source, needed, out);
        }
        // A handle piped into a downstream stage (#16065): read `needed`
        // lines (all of them for `usize::MAX`) and report whether the end was
        // reached, so the chain marks the upstream spent.
        if let SeqSource::IoLines {
            handle,
            words,
            kv: false,
        } = source
        {
            let (lines, exhausted) = if needed == usize::MAX {
                (
                    self.pull_io_lines_to_vec(handle.clone(), *words, false)?,
                    true,
                )
            } else {
                self.pull_io_lines_prefix_to_vec(handle, *words, needed)?
            };
            out.produced.extend(lines);
            return Ok(exhausted);
        }
        // The elements of a live Array: no user code runs in the pull itself.
        if let SeqSource::Pure(cursor) = source {
            let before = out.produced.len();
            cursor.push_up_to(&mut out.produced, needed);
            return Ok(out.produced.len() - before < needed);
        }
        let SeqSource::MapGrep {
            items,
            pos,
            func,
            fatal,
            mode,
            plan,
        } = source
        else {
            return Ok(true);
        };
        let start_pos = *pos;
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        // A callback that assigns the very array this pull reads leaves the
        // source on the elements the array held (#23222).
        let live = match items {
            MapGrepItems::Live(array) => ForSourceRegistration::register(array),
            _ => None,
        };
        if !plan.prefix_pullable(|| map_grep_pullable_by_prefix(func.as_ref(), mode)) {
            plan.stream_slips = false;
            let pulled = self.run_map_grep_chunk(
                func,
                *fatal,
                mode,
                plan,
                items,
                *pos,
                items.len(),
                None,
                out,
            );
            *pos = start_pos + (out.consumed - consumed_base);
            follow_detached(live.as_ref(), items, mode);
            pulled?;
            *pos = items.len();
            return Ok(true);
        }
        // A pure Int callback is served a batch (see `pure_int_prefix_batch`).
        let needed = self
            .dispatch
            .pure_int_prefix_batch(func.as_ref(), mode, items, *pos, needed);
        // A `$_ OP constant` map over Ints is computed by the operator itself,
        // one element per step, with no env swap or loop body (#10187). It
        // reads the source element by element, so a consumer that writes a
        // live source between pulls is still seen; the first element it
        // cannot compute (not a plain Int, or an overflow) hands over to the
        // loop below, which also owns the end-of-source handling.
        // (A map over a real Array rw-binds `$_`, but `$_ OP constant` never
        // writes it, so `MapRw` is the same loop here.)
        if matches!(mode, MapGrepMode::Map | MapGrepMode::MapRw(_))
            && plan.pending_slip.is_none()
            && self.dispatch.user_declared_infix_ops.is_empty()
            && let Some(op) = super::vm_map_grep_pure::pure_int_topic_op(func.as_ref())
        {
            while out.produced.len() - produced_base < needed {
                let Some(value) = items.get(*pos).and_then(|elem| op.apply(&elem)) else {
                    break;
                };
                out.produced.push(value);
                out.consumed += 1;
                *pos += 1;
            }
        }
        while out.produced.len() - produced_base < needed
            && (*pos < items.len() || plan.pending_slip.is_some())
        {
            let missing = needed - (out.produced.len() - produced_base);
            // A lazy list the last callback slipped is read before the
            // callback runs again (#14295).
            if let Some((slipped, at)) = plan.pending_slip.take() {
                if let Some(elem) = self.pull_source_element(&slipped, at)? {
                    plan.pending_slip = Some((slipped, at + 1));
                    out.produced.push(elem);
                }
                continue;
            }
            plan.stream_slips = true;
            // One loop run reads the source as it goes and stops itself at the
            // missing elements (a grep: matches), so no callback runs over
            // an element the consumer did not need (#11515, #14196).
            let last = self.pull_chunk_step(
                func,
                *fatal,
                mode,
                plan,
                items,
                pos,
                items.len(),
                Some(missing),
                out,
            );
            follow_detached(live.as_ref(), items, mode);
            if last? {
                return Ok(true);
            }
        }
        let at_end = *pos >= items.len() && plan.pending_slip.is_none();
        if at_end && plan.last_phaser_due() {
            if out.produced.len() - produced_base >= needed {
                // The loop that read the last element stopped on its limit,
                // so the `LAST` phaser waits for a consumer that sees the
                // end: the Seq stays open until then.
                return Ok(false);
            }
            plan.stream_slips = true;
            self.pull_chunk_step(
                func,
                *fatal,
                mode,
                plan,
                items,
                pos,
                items.len(),
                Some(1),
                out,
            )?;
            follow_detached(live.as_ref(), items, mode);
        }
        Ok(at_end)
    }

    /// One chunk of a prefix pull: run the callback over the source elements
    /// `*pos..end` and advance `*pos` past the ones consumed, also when the
    /// callback dies (#12401). Returns whether a `last` the callback's own
    /// loop did not catch ended the Seq: the loop the chunk ran in sat one
    /// handler level below this frame, so a `last` caught one level deeper
    /// than that belongs to a loop nested inside the callback.
    // Cost: as [`Self::run_map_grep_chunk`].
    #[allow(clippy::too_many_arguments)]
    pub(super) fn pull_chunk_step(
        &mut self,
        func: &Option<Value>,
        fatal: bool,
        mode: &MapGrepMode,
        plan: &mut MapGrepPlanSlot,
        items: &MapGrepItems,
        pos: &mut usize,
        end: usize,
        max_matches: Option<usize>,
        out: &mut PullOut,
    ) -> Result<bool, RuntimeError> {
        let depth = crate::runtime::loop_handler_depth::loop_handler_depth();
        self.async_state.map_grep_last_depth = None;
        let (pos_before, consumed_before) = (*pos, out.consumed);
        let pulled = self.run_map_grep_chunk(
            func,
            fatal,
            mode,
            plan,
            items,
            pos_before,
            end,
            max_matches,
            out,
        );
        *pos = pos_before + (out.consumed - consumed_before);
        pulled?;
        Ok(self.async_state.map_grep_last_depth.take() == Some(depth + 1))
    }

    /// Run a deferred `.map`/`.grep` callback over the source elements
    /// `start..end`, with the call site's `use fatal` and the callback's
    /// declaring package in force. `plan` carries what earlier chunks of the
    /// same Seq computed about the callback (`runtime/map_grep_plan.rs`).
    ///
    /// The callbacks run inside the `.map`'s iteration, which is a method
    /// call however late the Seq is forced: a `{*}` in one evaluates to `Nil`
    /// instead of reaching a proto body (#10746).
    ///
    /// A grep given `max_matches` reads the source from `start` on as it
    /// reaches each element and stops at that many matches instead of at
    /// `end` (#11515). The elements produced go into `out` as they are
    /// produced, and `out.consumed` grows by the source elements taken, so a
    /// dying callback leaves both behind for the caller (#12401). Returns the
    /// end of the source elements consumed.
    // Cost: one callback call per element of `start..end`, or per element up
    // to the `max_matches`-th match.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn run_map_grep_chunk(
        &mut self,
        func: &Option<Value>,
        fatal: bool,
        mode: &MapGrepMode,
        plan: &mut MapGrepPlanSlot,
        items: &MapGrepItems,
        start: usize,
        end: usize,
        max_matches: Option<usize>,
        out: &mut PullOut,
    ) -> Result<usize, RuntimeError> {
        self.in_method_call(|interp| {
            interp.run_map_grep_chunk_body(
                func,
                fatal,
                mode,
                plan,
                items,
                start,
                end,
                max_matches,
                out,
            )
        })
    }

    #[allow(clippy::too_many_arguments)]
    fn run_map_grep_chunk_body(
        &mut self,
        func: &Option<Value>,
        fatal: bool,
        mode: &MapGrepMode,
        plan: &mut MapGrepPlanSlot,
        items: &MapGrepItems,
        start: usize,
        end: usize,
        max_matches: Option<usize>,
        out: &mut PullOut,
    ) -> Result<usize, RuntimeError> {
        if plan.topic_owner.is_none()
            && let MapGrepMode::GrepArray(source)
            | MapGrepMode::GrepArrayValues(source)
            | MapGrepMode::MapRw(source) = mode
        {
            plan.topic_owner = array_topic_owner(source);
        }
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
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
        let _pkg_guard = callback_package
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
        // The end of the source elements consumed: `end`, unless a grep fed
        // lazily stopped at its last match first.
        let mut consumed_end = end;
        let result = match mode {
            // ADR-0058 step 3b: `@a.grep({...})` promotes every matched
            // source slot to a shared element cell and builds its result
            // out of the same cells, so a writeback loop mutates through
            // into `@a`. That whole arm runs here now instead of at the
            // `.grep` call. See `MapGrepMode::GrepArray`.
            MapGrepMode::GrepArray(source) | MapGrepMode::GrepArrayValues(source) => {
                match source.view() {
                    // A `List` literal's elements have no container of their own
                    // (`(1,2,3).grep(...)[0].VAR` is `Int`): promoting its slots would
                    // mint scratch cells and hand them out. A list whose elements
                    // ARE cells (`($x, $y).grep`) keeps the promoting path.
                    ValueView::Array(source_items, crate::value::ArrayKind::List)
                        if !source_items.iter().any(|v| v.is_container_ref()) =>
                    {
                        self.grep_map_grep_items(func, items, start, end, max_matches, plan, out)
                            .map(|grep_end| consumed_end = grep_end)
                    }
                    ValueView::Array(source_items, _) => self
                        .grep_over_array_promoting_range(
                            source_items.clone(),
                            func.clone(),
                            &crate::runtime::methods_collection_ops::GrepAdverb::V,
                            start..end,
                            max_matches,
                            matches!(mode, MapGrepMode::GrepArray(_)),
                            plan,
                            out,
                        )
                        .map(|(result, grep_end)| {
                            consumed_end = grep_end;
                            out.consumed = consumed_base + (grep_end - start);
                            out.produced.extend(match result.view() {
                                ValueView::Array(items, _) => items.to_vec(),
                                _ => crate::runtime::utils::value_to_list(&result),
                            });
                        }),
                    _ => self
                        .grep_map_grep_items(func, items, start, end, max_matches, plan, out)
                        .map(|grep_end| consumed_end = grep_end),
                }
            }
            MapGrepMode::Grep => self
                .grep_map_grep_items(func, items, start, end, max_matches, plan, out)
                .map(|grep_end| consumed_end = grep_end),
            // `@a.map({ $_++ })`: Raku rw-binds `$_` to the source
            // element, so the callback's writes have to reach `@a`.
            // See `MapGrepMode::MapRw`.
            MapGrepMode::MapRw(source) => {
                let result = self.pull_rw_map(
                    func.clone(),
                    items,
                    start..end,
                    source.clone(),
                    max_matches,
                    plan,
                    out,
                );
                consumed_end = start + (out.consumed - consumed_base);
                result
            }
            MapGrepMode::Flat => {
                let pulled = self.flat_pull_items(items, start, end, max_matches, out);
                consumed_end = start + (out.consumed - consumed_base);
                pulled
            }
            MapGrepMode::Map => match max_matches {
                Some(limit) => {
                    let items = LiveItems::new(items);
                    let fetch =
                        |i: usize| (start + i < end).then(|| items.get(start + i)).flatten();
                    let feed = crate::runtime::resolution_grep_loop::LoopFeed::new(&fetch, limit);
                    let result = self.eval_map_over_feed_into(func.clone(), feed, plan, out);
                    consumed_end = start + (out.consumed - consumed_base);
                    result
                }
                None => {
                    self.eval_map_over_items_into(func.clone(), items.slice(start, end), plan, out)
                }
            },
        };
        self.module.fatal_mode = saved_fatal;
        if let Some((unit, saved_scope)) = saved_unit {
            self.current_unit = unit;
            self.lexicals.candidate_scope_unit = saved_scope;
        }
        self.reconcile_caller_after_lazy_force(caller_code);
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
        })?;
        Ok(consumed_end)
    }

    /// Grep the source elements `start..end` of a deferred `.grep`, or with
    /// `max_matches` those `fetch` reads from `start` on, up to that many
    /// matches. Returns the result and the end of the elements consumed.
    // Cost: one callback call per element consumed.
    #[allow(clippy::too_many_arguments)]
    fn grep_map_grep_items(
        &mut self,
        func: &Option<Value>,
        items: &MapGrepItems,
        start: usize,
        end: usize,
        max_matches: Option<usize>,
        plan: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<usize, RuntimeError> {
        let (consumed, _) = match max_matches {
            Some(max_matches) => {
                let items = LiveItems::new(items);
                let fetch = |i: usize| (start + i < end).then(|| items.get(start + i)).flatten();
                let feed = crate::runtime::resolution_grep_loop::LoopFeed::new(&fetch, max_matches);
                self.eval_grep_over_feed_into(func.clone(), feed, plan, out)?
            }
            None => {
                self.eval_grep_over_items_into(func.clone(), items.slice(start, end), plan, out)?
            }
        };
        Ok(match max_matches {
            Some(_) => start + consumed.len(),
            None => end,
        })
    }

    /// Pull a deferred `.map` whose receiver was a real Array
    /// (`SeqSource::MapGrep::MapRw`): run the rw map loop over `items`, the
    /// source elements from index `start` on, into `out`, then publish any
    /// element the callback wrote back into that container.
    #[allow(clippy::too_many_arguments)]
    fn pull_rw_map(
        &mut self,
        func: Option<Value>,
        items: &MapGrepItems,
        range: std::ops::Range<usize>,
        source: Value,
        limit: Option<usize>,
        plan: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        // The narrow native rw loop first: it is the only one that captures a
        // prefix `++$_`/`--$_` or a bare `tr///` (`rw_map_topic_capture`),
        // which the shared loop's `__mutsu_rw_map_topic__` assignment mirror
        // does not see. It declines everything else, including every
        // read-only block, for which it is 4-7.6x slower (see its module doc).
        // Whether the callback's shape can take it at all is a property of
        // the callback alone, so a Seq pulled a chunk at a time asks once:
        // the answer used to cost an AST walk of the body per element.
        let start = range.start;
        // What the callback wrote belongs to the elements it was called on,
        // also after it assigned the array wholesale (#23222).
        let live = LiveItems::new(items);
        // The source elements a native pass covers: it answers exactly one
        // element per source element, so a pull's limit bounds the range.
        let native_end = limit.map_or(range.end, |l| range.end.min(start.saturating_add(l)));
        // A callback that binds the element's container (`-> \x { x = 7 }`,
        // `-> |c`), or writes an element of a declared type, is handed the
        // Array's own cells and writes through them.
        let element_cells = match func.as_ref().map(Value::view) {
            Some(ValueView::Sub(data)) => {
                let origin = crate::runtime::map_grep_plan::sub_origin(&data);
                let needs = match plan.element_cells {
                    Some((known, needs)) if known == origin => needs,
                    _ => {
                        crate::runtime::callback_containers::callback_needs_element_cells(&data)
                            || func.as_ref().is_some_and(|func| {
                                crate::runtime::callback_containers::callback_writes_typed_elements(
                                    &source, func,
                                )
                            })
                    }
                };
                plan.element_cells = Some((origin, needs));
                needs && Self::promotable_array_len(&live.array_or(&source)).is_some()
            }
            _ => false,
        };
        let native_candidate = !element_cells
            && match func.as_ref().map(Value::view) {
                Some(ValueView::Sub(data)) => plan
                    .native_rw_candidate(crate::runtime::map_grep_plan::sub_origin(&data), || {
                        super::vm_native_map::native_rw_map_block_shape(&data).is_some()
                    }),
                _ => false,
            };
        if native_candidate
            && !self.native_lever_a_user_override_sym(&source, crate::symbol::wk::map())
            && let Some(args) = func.clone().map(|f| vec![f])
            && let Some(native) =
                self.try_native_rw_map_over(&source, &args, start..native_end, out.reads_values)
        {
            let (result_items, source_after) = native?;
            let taken = source_after.len();
            let array = live.array_or(&source);
            let source_after = self.checked_map_writes(&array, source_after)?;
            self.publish_rw_map_writeback(&array, source_after, start);
            out.consumed += taken;
            out.produced.extend(result_items);
            return Ok(());
        }
        let wrote_back = std::cell::Cell::new(false);
        let fetch = |i: usize| {
            let at = start + i;
            if at >= range.end {
                None
            } else if element_cells {
                let array = live.array_or(&source);
                (at < Self::promotable_array_len(&array)?)
                    .then(|| array.array_slot_ref(at, true))
                    .flatten()
            } else {
                live.get(at)
            }
        };
        let mut src = match limit {
            Some(limit) => LoopSource::fed(LoopFeed::new(&fetch, limit)),
            None if element_cells => LoopSource::list((0..range.len()).map_while(&fetch).collect()),
            None => LoopSource::list(items.slice(start, range.end)),
        };
        let elements = live.array_or(&source);
        let elements = Self::promotable_array_len(&elements).map(|_| (elements, start));
        let mapped =
            self.eval_map_over_items_rw_into(func, &mut src, elements, plan, out, &wrote_back);
        // A read-only block wrote nothing, so leave the source container
        // ALONE. It used to be rebuilt unconditionally, which silently
        // dropped the per-slot metadata `ArrayData` carries: a `:delete`d
        // slot lost its `initialized` bit, stopped reading as a hole, and a
        // later trailing-element `:delete` could no longer truncate the array
        // (roast/S32-array/delete.t, via a read-only
        // `@a.map({ $_ // "Any()" })` in between). A callback that died part
        // way still publishes what it wrote before (#12401).
        if wrote_back.get() {
            let array = live.array_or(&source);
            let written = self.checked_map_writes(&array, src.buf)?;
            self.publish_rw_map_writeback(&array, written, start);
        }
        mapped
    }

    /// The values a `.map` callback left in the elements of `source`, as an
    /// array of its element type stores them. Only an array whose elements
    /// have no cell to hand out gets here with a type (one of several
    /// dimensions, or one held as native values): a cell checks its own writes.
    // Cost: O(1) for an untyped array; else O(e) type checks, e = `items`.
    pub(crate) fn checked_map_writes(
        &mut self,
        source: &Value,
        mut items: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let Some(ty) = self
            .types
            .container_type_metadata(source)
            .map(|info| info.value_type.clone())
            .filter(|ty| !matches!(ty.as_str(), "" | "Any" | "Mu"))
        else {
            return Ok(items);
        };
        for item in &mut items {
            // A cell has checked what it holds; a type object may stand for an
            // element nobody assigned.
            if item.is_container_ref() || matches!(item.view(), ValueView::Package(_)) {
                continue;
            }
            *item = match self.types.native_store_value(&ty, item) {
                Some(stored) => stored?,
                None if self.declared_type_accepts(&ty, item)? => {
                    self.coerced_element(&ty, item.clone())?
                }
                None => return Err(self.typecheck_assignment_failure(&ty, item, None)),
            };
        }
        Ok(items)
    }

    /// Write the mutated elements `items` of a rw `.map` back into the source
    /// container at index `start` on, by mutating its `ArrayData` IN PLACE.
    ///
    /// In place, not by rebuilding and re-binding the name: the pull runs
    /// wherever the Seq is consumed, so the frame whose `env` held `@a` may
    /// be long gone by then and `store_container_preserving_identity` would
    /// have nothing to store into. Writing through the `Gc` (ADR-0013 §7 made
    /// this sound at the primitive) reaches every alias by construction and
    /// does not depend on which frame is running — the same move that made
    /// `grep`'s element promotion frame-independent (ADR-0058 §9.2).
    // Cost: O(c) for a later chunk of a prefix-pulled map, c = elements of
    // the chunk; O(e) otherwise, e = elements of the source container.
    fn publish_rw_map_writeback(&mut self, source: &Value, items: Vec<Value>, start: usize) {
        // The source is the LIVE container even once a second mutator thread
        // exists (#12484, ADR-0068 §16.1), so the in-place store takes its
        // stripe. Nothing below runs user code.
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, source);
        // A later chunk of a prefix-pulled map (a `for` loop pulls one
        // element per iteration, #9936): write just those slots. Rebuilding
        // the whole container per chunk made the loop quadratic.
        if start > 0 && !crate::runtime::utils::is_shaped_array(source) {
            let ValueView::Array(data, _) = source.view() else {
                return;
            };
            // SAFETY: as below — no other borrow of the `Gc`'s contents is
            // live; the chunk's elements were cloned out before the map ran.
            let node = unsafe { crate::value::gc_contents_mut(&data) };
            // The mapped values are the `$_` the block left in each element
            // container: put them back, as the element's own write did.
            let len = node.len();
            for (i, v) in items.into_iter().enumerate() {
                if start + i < len {
                    node.replace_elem_raw(start + i, v);
                }
            }
            return;
        }
        // A shaped array keeps its shape/structure — only the leaf values
        // change — so rebuild the rows from the mutated leaves instead of
        // flattening it into an ordinary list, then publish the rows. A
        // shaped source is only ever pulled whole (its `MapGrepItems` is a
        // snapshot of the leaves), so `start` is 0 there.
        let new_items = if crate::runtime::utils::is_shaped_array(source) {
            let rebuilt = crate::runtime::utils::replace_shaped_leaves(source, &items);
            match rebuilt.view() {
                ValueView::Array(rows, _) => rows.to_vec(),
                _ => return,
            }
        } else {
            items
        };
        let ValueView::Array(data, _) = source.view() else {
            return;
        };
        // SAFETY: same contract as `dispatch_grep`'s in-place promotion —
        // a `&mut` to the `Gc`'s contents while no other borrow of it is
        // live (the element vector was cloned out before the map ran).
        let slots = unsafe { crate::value::gc_contents_mut(&data) };
        // The replacement vector is authoritative; an `array[int]` native
        // payload describes the OLD vector and must not decode back over it
        // (the `Value::array_data_like` rebuild this replaces dropped it too
        // -- that helper had no other caller left and is gone).
        slots.clear_native_storage();
        if start == 0 && new_items.len() < slots.len() {
            // The first chunk of a prefix-pulled map covers only a prefix:
            // keep the elements after it.
            let mut all = new_items;
            all.extend(slots.iter().skip(all.len()).cloned());
            slots.replace_items_raw(all);
        } else {
            slots.replace_items_raw(new_items);
        }
    }
}

/// Whether a deferred `.map`/`.grep` can be run a chunk of its source at a
/// time (see [`Interpreter::pull_map_grep_prefix`]): every callback shape
/// can, as the loop reads its source through a feed and cuts its groups
/// itself. Only a map over a shaped array's leaves is pulled whole.
// Cost: O(1).
pub(super) fn map_grep_pullable_by_prefix(_func: Option<&Value>, mode: &MapGrepMode) -> bool {
    !matches!(mode, MapGrepMode::MapRw(source) if crate::runtime::utils::is_shaped_array(source))
}

/// How many positional parameters `func`, a `.map`/`.grep` callback, binds
/// per call; 1 for a callable that is not a `Sub` (it takes one element).
// Cost: O(p), p = parameters.
pub(crate) fn callback_positionals(func: &Value) -> usize {
    // A role mixed into a Block (`$block but R`, ParaSeq's `BlockMapper`)
    // is called through the Block's own signature.
    if let ValueView::Mixin(inner, _) = func.view() {
        return callback_positionals(inner);
    }
    let ValueView::Sub(data) = func.view() else {
        return 1;
    };
    data.param_defs
        .iter()
        .filter(|pd| !pd.named && !pd.is_invocant)
        .count()
        .max(data.params.len())
        .saturating_sub(data.assumed_positional.len())
}

/// The source elements one call of a `.map` callback consumes, so a prefix
/// pull cuts its chunks at whole groups (`.map(-> $a, $b { ... })` takes two
/// per call, as Rakudo's iterator pulls them). A block with a slurpy
/// parameter takes its required positionals per call, at least one, as the
/// eager loop's batch does. A grep takes as many as its inline loop binds.
// Cost: O(p), p = parameters.
pub(crate) fn map_group_size(func: Option<&Value>, is_grep: bool) -> usize {
    if is_grep {
        return match func.map(Value::view) {
            Some(ValueView::Sub(data)) => crate::runtime::map_grep_plan::inline_loop_arity(&data),
            _ => 1,
        };
    }
    if let Some(func) = func
        && let ValueView::Sub(data) = func.view()
        && data.param_defs.iter().any(|pd| pd.slurpy && !pd.named)
    {
        return data
            .param_defs
            .iter()
            .filter(|pd| {
                !pd.named
                    && !pd.is_invocant
                    && !pd.slurpy
                    && !pd.optional_marker
                    && pd.default.is_none()
            })
            .count()
            .saturating_sub(data.assumed_positional.len())
            .max(1);
    }
    func.map_or(1, callback_positionals).max(1)
}

/// The name a warning gives an element of `source`: the variable the array was
/// declared as, `element` for an array of no variable, `None` for a `List`,
/// whose elements have no container.
// Cost: O(n), n = length of the name.
pub(crate) fn array_topic_owner(source: &Value) -> Option<std::sync::Arc<str>> {
    let ValueView::Array(items, kind) = source.view() else {
        return None;
    };
    kind.is_real_array()
        .then(|| items.descriptor_name.as_deref().unwrap_or("element").into())
}

/// Point a pull's `items` and `mode` at the node holding the elements the
/// source Array had, once the callback assigned it wholesale (#23222).
// Cost: O(1) unless an array was assigned since the last call; see
// `ForSourceRegistration::take_detached`.
pub(super) fn follow_detached(
    live: Option<&ForSourceRegistration>,
    items: &mut MapGrepItems,
    mode: &mut MapGrepMode,
) {
    if let Some(live) = live {
        let node = live.node();
        if let Some(detached) = live.take_detached() {
            crate::value::live_lists::redirect_map_grep(items, mode, node, &detached);
        }
    }
}
