//! The lazy step: what a method call does to a lazy receiver (ADR-13891).
//!
//! The twin of the `Seq` consumption step (`reify_or_consume_seq_target`): it
//! runs before the receiver's rows and decides, for one call on a `LazyList`,
//! one of three things.
//!
//! 1. The method has a *pull* on the type the receiver reports
//!    (`method_table::lazy_pull`): it answers from what it pulls (`AT-POS`,
//!    `cache`, the placeholders of `gist`/`Str`/`raku`/`join`).
//! 2. The method needs every element (`method_table::lazy_pull::reification`): the receiver is
//!    reified and the call re-dispatched on a settled `Seq` of its elements,
//!    whose rows answer it.
//! 3. Neither: the call goes on to the later steps unchanged.
//!
//! Ahead of it, [`Interpreter::lazy_stream`] answers the streaming methods
//! (`skip`, `rotor`, `pairs`, ...) with a lazy stage, for a lazy `LazyList`
//! and for an unbounded `Range` alike (`method_table::lazy_stream`).

use super::*;

impl Interpreter {
    /// The stream `method` has on `target`, run: a lazy stage over a
    /// receiver that may not end (`method_table::lazy_stream`). `None` when
    /// the receiver is not one streams serve, the method has no stream on
    /// it, or the stream declines its arguments. Every method entry (this
    /// interpreter's and the VM's two lanes) asks it first.
    // Cost: O(s) to find the stream, s = registered streams, plus O(a) to
    // build the stage, a = arguments.
    pub(crate) fn lazy_stream(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        let stage = self.lazy_stage(target, method, args)?;
        // A stage that is not lazy (over a gather or an unread `.map`) is a
        // `Seq` like its receiver: single-use, and read as one (#24307).
        if let ValueView::LazyList(list) = stage.view()
            && !list.is_genuinely_lazy()
        {
            crate::vm::vm_map_grep_silent::note_whole_call(&list, method, args);
            return Some(Value::seq_deferred(crate::value::SeqSource::Gather(
                stage.clone(),
            )));
        }
        Some(stage)
    }

    /// The stage itself, as the `LazyList` its stream builds.
    // Cost: as `lazy_stream`.
    fn lazy_stage(&mut self, target: &Value, method: &str, args: &[Value]) -> Option<Value> {
        let stream = crate::builtins::method_table::lazy_stream::stream_of(target, method)?;
        // A handle's `lines` Seq is consumed by the stage: the stage reads
        // from a fresh Seq over the same handle, and the receiver is spent.
        if let ValueView::Seq(body) = target.view() {
            if body.unpulled_iterator().is_some() {
                // `Seq.new($iterator)` (#16132): hand the iterator to a fresh
                // lazy Seq, as `.map` / `.grep` do, and spend the receiver.
                let iterator = body.take_iterator_source().ok()??;
                let lazy = body.is_lazy();
                let fresh = crate::value::SeqBody::deferred(crate::value::SeqSource::Iterator(
                    iterator.clone(),
                ));
                if lazy {
                    fresh.mark_lazy();
                }
                let staged = stream(self, &Value::seq_body(fresh), args);
                // A stream that declines its arguments (`skip(*-3)`: a
                // Callable count) pulled nothing, so the receiver is still
                // unspent for the method's ordinary dispatch (#17037).
                if staged.is_none() {
                    body.restore_iterator_source(iterator);
                }
                return staged;
            }
            let source = body.take_io_lines_pipe_source()?;
            return stream(self, &Value::seq_deferred(source), args);
        }
        stream(self, target, args)
    }

    /// Run the lazy step for `method` on the lazy receiver `target` (whose
    /// list is `list`). `None` when the call goes on unchanged (step 3).
    // Cost: O(p) to find the pull, p = registered pulls; then the pull's own
    // cost, or O(e) to reify the receiver, e = its elements, plus the
    // re-dispatched call.
    pub(super) fn lazy_receiver_step(
        &mut self,
        target: &Value,
        list: &crate::gc::Gc<crate::value::LazyList>,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(answer) = self.lazy_receiver_pull(target, list, method, args) {
            return Some(answer);
        }
        // `List.sink` is a no-op: sinking a lazy `.list` must not force it, as
        // the bare statement does not (#10846). Only a Seq runs.
        use crate::builtins::method_table::lazy_role::{LazyRole, lazy_role};
        let role = lazy_role(target, method);
        if role == Some(LazyRole::Sink) && list.in_list_context() {
            return Some(Ok(Value::NIL));
        }
        let env_policy = crate::builtins::method_table::lazy_pull::reification(method)?;
        // A streaming stage or laziness-preserving coercion leaves the
        // (possibly infinite) receiver unforced.
        if (role == Some(LazyRole::Stage) && list.map_grep_appends_stage())
            || ((list.lazy_pipe.is_some() || list.is_infinite_spec())
                && role == Some(LazyRole::Coercion))
        {
            return None;
        }
        Some(self.reify_lazy_receiver(list, method, args, env_policy))
    }

    /// Step 1 alone: the answer of `method`'s pull on the lazy receiver
    /// `target`, if it has one that answers. The VM's method lanes ask this
    /// before their own lazy handling, so a pull answers a call however it
    /// was compiled.
    // Cost: O(p) to find the pull, p = registered pulls, plus the pull's own.
    pub(crate) fn lazy_receiver_pull(
        &mut self,
        target: &Value,
        list: &crate::value::LazyList,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let pull = crate::builtins::method_table::lazy_pull::pull_of(target, method)?;
        pull(self, target, list, args)
    }

    /// Step 2: reify `list` and re-dispatch the call on a `Seq` of its elements.
    // Cost: O(e), e = elements reified, plus the re-dispatched call.
    fn reify_lazy_receiver(
        &mut self,
        list: &crate::gc::Gc<crate::value::LazyList>,
        method: &str,
        args: &[Value],
        env_policy: crate::builtins::method_table::lazy_pull::ReifyEnv,
    ) -> Result<Value, RuntimeError> {
        // A single-pass `.lazy` Seq throws on a second consuming touch
        // (`claim_lazy_seq_touch`'s doc comment, #9789); the table also names
        // non-consuming methods (`gist`, `elems`, ...) that must keep reading
        // it repeatably, so gate on the same `seq_consumes` row flag a
        // real `Value::Seq` uses.
        if crate::builtins::method_table::seq_consumes(method) {
            crate::value::claim_lazy_seq_touch(list)?;
        }
        let saved_env = self.env.clone();
        let items = self.force_lazy_list_bridge(list)?;
        // A successful `.sink` consumes the original gather Seq as well as the
        // temporary Seq used for re-dispatch. Mark only after the bridge
        // returns: a gather body that throws was not sunk.
        if method == "sink" && list.is_from_gather() {
            crate::value::lazylist_consume(list);
        }
        if env_policy == crate::builtins::method_table::lazy_pull::ReifyEnv::Restore {
            self.env = saved_env;
        }
        self.call_method_with_values(Value::seq(items), method, args.to_vec())
    }
}
