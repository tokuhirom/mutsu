//! Chaining deferred `.map` and `.grep` Seqs while preserving callback order.

use super::vm_for_source_detach::ForSourceRegistration;
use super::vm_map_grep_pull::follow_detached;
use super::vm_map_grep_pull::map_grep_pullable_by_prefix;
use super::*;
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;
use crate::value::{MapGrepItems, PullOut, SeqSource};

impl Interpreter {
    /// The receiver of a `.map`/`.grep` that is itself a not-yet-run
    /// `.map`/`.grep` Seq (`reify_or_consume_seq_target` leaves those
    /// untouched). With `chain`, steal its source as the new stage's
    /// [`MapGrepItems::Chain`] (#11176), which consumes the receiver as any
    /// `.map` does; without, take it whole so the eager path reads its
    /// elements. `(None, target)` for every other receiver.
    // Cost: O(1), or O(p) for p elements a prefix pull already produced;
    // without `chain`, a full pull of the receiver.
    pub(crate) fn map_grep_receiver_chain(
        &mut self,
        target: Value,
        chain: bool,
    ) -> Result<(Option<MapGrepItems>, Value), RuntimeError> {
        let ValueView::Seq(body) = target.view() else {
            return Ok((None, target));
        };
        if chain
            && body.has_io_lines_pipe_source()
            && let Some(source) = body.take_io_lines_pipe_source()
        {
            let items = MapGrepItems::Chain(crate::value::MapGrepChain::new(Vec::new(), source));
            return Ok((Some(items), target));
        }
        if chain && let Some(source) = body.take_array_values_source() {
            let items = MapGrepItems::Chain(crate::value::MapGrepChain::new(Vec::new(), source));
            return Ok((Some(items), target));
        }
        if !body.has_map_grep_stream_source() && !body.has_array_values_source() {
            return Ok((None, target));
        }
        if chain && let Some((prefix, source)) = body.take_map_grep_stream_source() {
            let items = MapGrepItems::Chain(crate::value::MapGrepChain::new(prefix, source));
            return Ok((Some(items), target));
        }
        let (items, outcome) = self.take_seq_body(&body)?;
        Ok((
            None,
            if matches!(outcome, crate::value::SeqTaken::Taken) {
                Value::seq(items)
            } else {
                target
            },
        ))
    }

    /// [`Self::pull_map_grep_prefix_into`] for a `.map`/`.grep` chained onto
    /// another one (`MapGrepItems::Chain`, #11176): pull the upstream one
    /// element at a time and run this callback over each element as it
    /// arrives, so the two callbacks interleave per element as Rakudo's pull
    /// pipeline does. A callback that cannot be run a chunk at a time (see
    /// `pull_map_grep_prefix`) drains the upstream first and runs once, and so
    /// does one that has no effect over an upstream that runs no code or has
    /// none either (`chain_is_silent`), when all of it is asked for. The
    /// elements produced go into `out`; when this callback dies, `pos` is past
    /// the failing element, so the next pull resumes there (#12401).
    // Cost: one upstream pull plus one callback call per upstream element up
    // to the `needed`-th element produced.
    pub(super) fn pull_map_grep_chain_into(
        &mut self,
        source: &mut SeqSource,
        needed: usize,
        out: &mut PullOut,
    ) -> Result<bool, RuntimeError> {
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
        let MapGrepItems::Chain(chain) = items else {
            return Ok(true);
        };
        let chain = chain.clone();
        let fatal = *fatal;
        let start_pos = *pos;
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        // This callback may assign the array the chain reads (#23222); the
        // upstream's own does so inside its pull, which follows it there.
        let live = crate::value::live_lists::live_item_array(items)
            .as_ref()
            .and_then(ForSourceRegistration::register);
        if (needed == usize::MAX
            && self
                .dispatch
                .can_batch_pure_int_chain(&chain, func.as_ref(), mode))
            || (needed == usize::MAX
                && chain.upstream_only_reads()
                && func.as_ref().is_some_and(|f| self.matcher_is_silent(f)))
            || (needed == usize::MAX && self.chain_is_silent(&chain, func.as_ref()))
            || !plan.prefix_pullable(|| map_grep_pullable_by_prefix(func.as_ref(), mode))
        {
            while chain.extend(|source| self.pull_map_grep_prefix(source, usize::MAX))? > 0 {}
            let pulled = self.run_map_grep_chunk(
                func,
                fatal,
                mode,
                plan,
                items,
                *pos,
                items.len(),
                None,
                out,
            );
            *pos = start_pos + (out.consumed - consumed_base);
            pulled?;
            self.fetch_produced_proxies(out, produced_base)?;
            *pos = items.len();
            return Ok(true);
        }
        // A multi-parameter map takes `group` elements per call, so a chunk
        // ends at a whole group unless the upstream ran dry (#14196).
        let group = self.callback_group(func.as_ref(), mode.is_grep());
        while out.produced.len() - produced_base < needed {
            let available = items.len().saturating_sub(*pos);
            if available == 0 || (available < group && !chain.exhausted()) {
                if chain.exhausted() {
                    break;
                }
                chain.extend(|source| self.pull_map_grep_prefix(source, 1))?;
                continue;
            }
            let end = if chain.exhausted() {
                items.len()
            } else {
                *pos + available / group * group
            };
            let max_matches = Some(needed - (out.produced.len() - produced_base));
            plan.chunk_open = !chain.exhausted();
            let produced = out.produced.len();
            let last =
                self.pull_chunk_step(func, fatal, mode, plan, items, pos, end, max_matches, out);
            plan.chunk_open = false;
            follow_detached(live.as_ref(), items, mode);
            if last.is_ok() {
                self.fetch_produced_proxies(out, produced)?;
            }
            if last? {
                return Ok(true);
            }
        }
        let at_end = *pos >= items.len() && chain.exhausted();
        if at_end && plan.last_phaser_due() {
            if out.produced.len() - produced_base >= needed {
                // The loop that read the last element stopped on its limit:
                // `LAST` waits for a consumer that sees the end.
                return Ok(false);
            }
            plan.stream_slips = true;
            self.pull_chunk_step(
                func,
                fatal,
                mode,
                plan,
                items,
                pos,
                items.len(),
                Some(1),
                out,
            )?;
        }
        Ok(at_end)
    }
}
