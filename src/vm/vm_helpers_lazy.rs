use super::*;
use crate::value::{PullOut, SeqBody, SeqSource, SeqTaken};
use std::sync::Arc;

impl Interpreter {
    /// Pull every element from a not-yet-reified `SeqSource` — the closure
    /// [`SeqBody::reify`]/`take`/`sink` need to actually produce elements
    /// (ADR-0034). Folds together the two flavours of "a Seq that has not
    /// read its elements yet": a user/native `Iterator` (`Seq.new($iter)`,
    /// `Seq.from-loop`) and an `IO::Handle.lines`/`.words` read (formerly the
    /// separate `ValueRepr::LazyIoLines`).
    ///
    /// The elements go into `out` as they are produced, so a non-consuming
    /// read that fails part way keeps them (#12401).
    /// [`Self::pull_seq_source`] for a read that makes the Seq a list
    /// (`reify`/`take`: `.list`, `.elems`, `.reverse`, ...): an iterator whose
    /// class writes its own `push-all` is drained by one call of it, as
    /// rakudo's `List.from-iterator` does (`push_all_user_iterator_into`).
    // Cost: as `pull_seq_source`.
    pub(crate) fn pull_seq_source_listing(
        &mut self,
        source: &SeqSource,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        self.without_pending_call_arg_sources(|this| {
            if let SeqSource::Iterator(iterator) = source
                && this.push_all_user_iterator_into(iterator, out)?
            {
                return Ok(());
            }
            this.pull_seq_source_unparked(source, out)
        })
    }

    /// Pull every element of `source` into `out`. The user code a source runs
    /// (an iterator's methods, a deferred `.map` block) belongs to no call
    /// site, so it runs with the pending call-argument names parked
    /// ([`Self::without_pending_call_arg_sources`]).
    pub(crate) fn pull_seq_source(
        &mut self,
        source: &SeqSource,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        self.without_pending_call_arg_sources(|this| this.pull_seq_source_unparked(source, out))
    }

    fn pull_seq_source_unparked(
        &mut self,
        source: &SeqSource,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        match source {
            // `reify`/`take`/`sink` only invoke `pull` for a source that
            // still needs pulling; these two arms exist only so the match is
            // exhaustive and never panics if that invariant ever slips.
            SeqSource::Reified => Ok(()),
            SeqSource::Taken => Err(crate::value::seq_consumed_error()),
            SeqSource::Iterator(iterator) => {
                self.pull_iterator_prefix_into(iterator, usize::MAX, out)
            }
            // Cost: a full pull of the cursor (O(n) for a `Str` cursor, n = bytes
            // of the string). `SeqBody` cuts this source itself (it needs no
            // interpreter); kept so the match stays total.
            SeqSource::Pure(spec) => {
                spec.clone().push_up_to(&mut out.produced, usize::MAX);
                Ok(())
            }
            SeqSource::IoLines { handle, words, kv } => {
                let lines = self.pull_io_lines_to_vec(handle.clone(), *words, *kv)?;
                out.produced.extend(lines);
                Ok(())
            }
            // Cost: the callback runs over the source elements from `pos` on
            // (see `pull_map_grep_rest`).
            SeqSource::MapGrep { .. } => self.pull_map_grep_rest_into(source, out),
            // Cost: runs the gather body to completion (ADR-11678).
            SeqSource::Gather(list) => {
                if let ValueView::LazyList(ll) = list.view() {
                    let items = self.force_lazy_list_vm(&ll)?;
                    out.produced.extend(items);
                }
                Ok(())
            }
        }
    }

    /// Drive an `Iterator`'s `pull-one` at most `limit` times, stopping early
    /// on `IterationEnd`. `.head(n)` on a `Seq.new($iterator)` pulls exactly
    /// the `n` it needs, as Rakudo's does, so an unbounded iterator that does
    /// not claim `is-lazy` still answers (#9353).
    // Cost: O(limit) `pull-one` calls.
    pub(crate) fn pull_iterator_prefix_to_vec(
        &mut self,
        iterator: &Value,
        limit: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut out = PullOut::default();
        self.pull_iterator_prefix_into(iterator, limit, &mut out)?;
        Ok(out.produced)
    }

    /// [`Self::pull_iterator_prefix_to_vec`] into `out`, which holds what was
    /// pulled before a failing `pull-one`: the iterator keeps its own
    /// position, so a non-consuming read resumes after it (#12048, #12401).
    // Cost: O(limit) `pull-one` calls.
    pub(crate) fn pull_iterator_prefix_into(
        &mut self,
        iterator: &Value,
        limit: usize,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        // `Seq.from-loop(&body, :label(...))` with no condition/step
        // (`dispatch_seq_from_loop`'s lazy-infinite branch,
        // `runtime/methods_seq_dispatch.rs`) wraps its body callable in a
        // synthetic `FromLoopIterator` instance instead of a real `Iterator`
        // role — it has no `pull-one` method to call (there is no class body
        // for it), so a genuine consuming touch (`.sink`, `.List`, ...) must
        // drive it the same way the EAGER `Seq.from-loop` loop does, not via
        // the generic `.pull-one` protocol (surfaced by
        // `roast/S04-statements/label.t`'s "nested loop with labeled last
        // (4)": sinking `L7: Seq.from-loop({ loop { last L7 } }, :label(L7))`
        // threw "No such method 'pull-one'" instead of running the body once
        // and stopping on the labeled `last`).
        if let ValueView::Instance { class_name, .. } = iterator.view()
            && class_name == crate::sym!("FromLoopIterator")
        {
            let items = self.pull_from_loop_iterator_to_vec(iterator, limit)?;
            out.produced.extend(items);
            return Ok(());
        }
        // A lazy `Seq.new($iterator).head(n)`: pull the wrapped iterator only
        // while the shared remaining-count allows, as rakudo's head iterator
        // does, so nothing is pulled before the result is consumed.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterator.view()
            && class_name == crate::sym!("HeadIterator")
        {
            let (src, left) = {
                let attrs = attributes.as_map();
                (
                    attrs.get("head_src").cloned().unwrap_or(Value::NIL),
                    attrs.get("head_left").cloned().unwrap_or(Value::NIL),
                )
            };
            let ValueView::ContainerRef(cell) = left.view() else {
                return Ok(());
            };
            let mut pulled = 0usize;
            while pulled < limit {
                let remaining = match cell.load().view() {
                    ValueView::Int(n) => n,
                    _ => 0,
                };
                if remaining <= 0 {
                    break;
                }
                cell.store(Value::int(remaining - 1));
                let mut one = PullOut::default();
                self.pull_iterator_prefix_into(&src, 1, &mut one)?;
                let Some(val) = one.produced.pop() else {
                    cell.store(Value::int(0));
                    break;
                };
                out.produced.push(val);
                pulled += 1;
            }
            return Ok(());
        }
        let mut pulled = 0usize;
        while pulled < limit {
            let val = self.call_method_with_values(iterator.clone(), "pull-one", vec![])?;
            if val.is_iteration_end() {
                break;
            }
            out.produced.push(val);
            pulled += 1;
        }
        Ok(())
    }

    /// Drive a `FromLoopIterator` instance (see `pull_iterator_prefix_into`'s doc
    /// comment) by repeatedly invoking its stored `from_loop_body` callable,
    /// mirroring `dispatch_seq_from_loop`'s own eager loop (redo/next/last
    /// with label matching) — this IS the deferred half of that same loop,
    /// just run later, on first consumption, instead of at construction.
    /// Genuinely unbounded if the body never raises a (label-matching)
    /// `last` — same as raku: `.sink`ing an infinite `Seq.from-loop` that
    /// never stops itself hangs there too.
    // Cost: O(limit) body calls (unbounded when `limit` is `usize::MAX` and
    // the body never raises `last`).
    pub(crate) fn pull_from_loop_iterator_to_vec(
        &mut self,
        iterator: &Value,
        limit: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let ValueView::Instance { attributes, .. } = iterator.view() else {
            return Ok(Vec::new());
        };
        let attrs = attributes.as_map();
        let Some(body_callable) = attrs.get("from_loop_body").cloned() else {
            return Ok(Vec::new());
        };
        // An iterator that ended (its body answered `IterationEnd` or raised
        // `last`) stays ended.
        if attrs.get("from_loop_done").is_some_and(Value::truthy) {
            return Ok(Vec::new());
        }
        let label = match attrs.get("from_loop_label").map(Value::view) {
            Some(ValueView::Str(s)) => Some(s.to_string()),
            _ => None,
        };
        let label_matches = |error_label: &Option<String>| {
            error_label.as_deref() == label.as_deref() || error_label.is_none()
        };
        // Same purpose as `dispatch_seq_from_loop`'s own guard: a loop-control
        // signal raised inside `body_callable` needs somewhere to go instead
        // of surfacing as a bare `X::ControlFlow`.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let mut items = Vec::new();
        let mut done = false;
        'from_loop: while items.len() < limit {
            'body_redo: loop {
                match self.call_sub_value(body_callable.clone(), vec![]) {
                    // A body that answers `IterationEnd` ends the iterator, as
                    // `pull-one` of any iterator does.
                    Ok(value) if value.is_iteration_end() => {
                        done = true;
                        break 'from_loop;
                    }
                    Ok(value) => {
                        if !value.is_nil() {
                            items.push(value);
                        }
                        break 'body_redo;
                    }
                    Err(e) if e.is_redo() && label_matches(&e.label) => continue 'body_redo,
                    Err(e) if e.is_next() && label_matches(&e.label) => break 'body_redo,
                    Err(e) if e.is_last() && label_matches(&e.label) => {
                        done = true;
                        break 'from_loop;
                    }
                    Err(e) => return Err(e),
                }
            }
        }
        if done {
            // The read guard on the attributes must be gone before the write.
            drop(attrs);
            attributes.insert("from_loop_done", Value::TRUE);
        }
        Ok(items)
    }

    /// Read every remaining line/word from a file handle (formerly
    /// `force_if_lazy_io_lines`'s body).
    pub(crate) fn pull_io_lines_to_vec(
        &mut self,
        handle: Value,
        words: bool,
        kv: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !kv && let Some(items) = self.drain_seq_private_handle(&handle, words)? {
            return Ok(items);
        }
        let forced = loan_env!(self, force_lazy_io_lines(&handle, words))?;
        let items = crate::runtime::utils::value_to_list(&forced);
        if kv {
            let mut kv_items = Vec::with_capacity(items.len() * 2);
            for (i, v) in items.iter().enumerate() {
                kv_items.push(Value::int(i as i64));
                kv_items.push(v.clone());
            }
            Ok(kv_items)
        } else {
            Ok(items)
        }
    }

    /// Pull up to `count` additional words/lines from `handle`, reporting
    /// whether EOF was actually reached (see
    /// [`crate::value::SeqBody::pull_prefix`]) — the bounded
    /// counterpart of `pull_io_lines_to_vec`'s full drain, used by an indexed
    /// read on a not-yet-reified `IO::Handle.lines`/`.words` Seq
    /// (`vm_var_index_ops.rs`) so a partial slice (`words($fh, :close)[1,
    /// 2]`) does not trigger `:close`'s close-on-exhaust.
    pub(crate) fn pull_io_lines_prefix_to_vec(
        &mut self,
        handle: &Value,
        words: bool,
        count: usize,
    ) -> Result<(Vec<Value>, bool), RuntimeError> {
        let mut pulled = Vec::with_capacity(count);
        let mut exhausted = false;
        for _ in 0..count {
            let next = if words {
                self.read_word_from_handle_value(handle)?
            } else {
                loan_env!(self, read_line_from_handle_value(handle))?
            };
            match next {
                Some(s) => pulled.push(Value::str(s)),
                None => {
                    exhausted = true;
                    break;
                }
            }
        }
        Ok((pulled, exhausted))
    }

    /// Indexed-read special case (ADR-0034, `vm_var_index_ops.rs`): reify
    /// only enough of `body` to serve a subscript up to `needed` — a full
    /// [`Self::reify_seq_body`] for every source EXCEPT one that can be
    /// pulled a prefix at a time: a deferred `.map`/`.grep` (its callback runs
    /// only up to the element read), a not-yet-exhausted `IoLines` read, which
    /// reads just the missing prefix so `:close`'s close-on-exhaust only
    /// fires when the read genuinely reaches EOF, or a `Str.comb` / `.lines`
    /// / `.words` cursor, which cuts just the missing prefix.
    // Cost: O(needed) pulls for a prefix source; a full reify otherwise.
    pub(crate) fn reify_seq_body_prefix(
        &mut self,
        body: &Arc<SeqBody>,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        // The private handle of an `IO::Path.lines` / `.words` Seq (#9257)
        // is read to the end instead: a Seq that is only subscripted stays
        // readable, so nothing could close a half-read handle, and mutsu has
        // no finalizer to close it when the Seq is dropped.
        // TODO: close the handle when its Seq is dropped, then pull a
        // bounded prefix here too.
        if body.is_gather_source() {
            return body.extend_gather_prefix(needed, |list, from, n| {
                self.pull_gather_window(list, from, n)
            });
        }
        // A deferred `.map`/`.grep` runs its callback over only as much of
        // its source as the subscript reaches (`$s[5]` runs it six times).
        if body.is_map_grep_source() {
            let have = body.len();
            if have < needed {
                body.extend_map_grep_prefix(|source, out| {
                    self.pull_map_grep_prefix_into(source, needed - have, out)
                })?;
            }
            return Ok(());
        }
        let private_io = body
            .peek_io_lines_parts()
            .is_some_and(|(handle, _, _)| self.is_seq_private_handle(&handle));
        if !body.has_prefix_source() || private_io {
            self.reify_seq_body(body)?;
            return Ok(());
        }
        body.pull_prefix(needed, |handle, words, count| {
            self.pull_io_lines_prefix_to_vec(handle, words, count)
        })?;
        // A partial pull that DID hit EOF (exhausted) already left `body` in
        // `SeqSource::Reified`, matching what a full `reify` would produce —
        // no further action needed either way.
        Ok(())
    }

    /// rakudo's `.cache`, and every other non-consuming touch: pull `body`'s
    /// source exactly once (idempotent — a no-op if already reified) and
    /// return the (now-retained) elements.
    pub(crate) fn reify_seq_body(
        &mut self,
        body: &Arc<SeqBody>,
    ) -> Result<Vec<Value>, RuntimeError> {
        Ok(body
            .reify(|source, out| self.pull_seq_source_listing(source, out))?
            .to_vec())
    }

    /// rakudo's `.iterator`/`.list`/...: produce the elements, consuming the
    /// source UNLESS the body is already reified or `.cache` was requested.
    pub(crate) fn take_seq_body(
        &mut self,
        body: &Arc<SeqBody>,
    ) -> Result<(Vec<Value>, SeqTaken), RuntimeError> {
        body.take(|source, out| self.pull_seq_source_listing(source, out))
    }

    /// [`crate::opcode::OpCode::ConsumeReifiedSeq`]: the invocant of an explicit
    /// `.list` call, on top of the stack, is consumed when it is a `Seq`
    /// (#9930). The method dispatch's own `"list"` arm cannot do this, since
    /// `@$s` reaches it under the same name and must keep re-reading a
    /// reified body; the compiler marks only the explicit call.
    // Cost: O(n) to move the n elements of a Seq into the replacement Seq, O(1) otherwise.
    pub(crate) fn exec_consume_reified_seq_op(&mut self) -> Result<(), RuntimeError> {
        use crate::value::SeqView;
        let Some(top) = self.stack.last() else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in ConsumeReifiedSeq",
            ));
        };
        let body = match top.view() {
            ValueView::Seq(body) if matches!(body.view(), SeqView::Seq | SeqView::ItemSeq) => {
                Arc::clone(&body)
            }
            _ => return Ok(()),
        };
        // A plain gather becomes a List that keeps pulling its coroutine.
        if let Some(view) = body.take_gather_as_list() {
            if let Some(top) = self.stack.last_mut() {
                *top = Value::seq_body(view);
            }
            return Ok(());
        }
        let (items, outcome) = self.take_seq_body(&body)?;
        if matches!(outcome, SeqTaken::Taken) {
            *self.stack.last_mut().expect("checked above") = Value::seq(items);
        }
        Ok(())
    }

    /// rakudo's `sink`: run the source for side effects and discard.
    pub(crate) fn sink_seq_body(&mut self, body: &Arc<SeqBody>) -> Result<(), RuntimeError> {
        body.sink(|source, out| self.sink_seq_source(source, out))
    }

    /// [`Self::sink_seq_body`] for the `.sink` METHOD — see
    /// [`SeqBody::sink_explicit`] for why the two differ.
    pub(crate) fn sink_seq_body_explicit(
        &mut self,
        body: &Arc<SeqBody>,
    ) -> Result<(), RuntimeError> {
        body.sink_explicit(|source, out| self.sink_seq_source(source, out))
    }

    /// Run a Seq's source for its side effects: a user iterator's own
    /// `sink-all` (rakudo's `Seq.sink` is `self.iterator.sink-all`, #17628),
    /// otherwise a pull to the end.
    // Cost: the user `sink-all`, or the pull of the source.
    fn sink_seq_source(
        &mut self,
        source: &SeqSource,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        if let SeqSource::Iterator(iterator) = source
            && self.sink_all_user_iterator(iterator)?
        {
            return Ok(());
        }
        self.pull_seq_source(source, out)
    }

    /// Reify a not-yet-run `.map`/`.grep` Seq (`SeqSource::MapGrep`,
    /// docs/adr/0058) before a **pure-value reader** touches it.
    ///
    /// ADR-0034 §2.1 deliberately made a `SeqBody` read through `Deref` return
    /// the *empty seed* for a body nobody has pulled, so a read can never
    /// re-enter the VM. That is safe while deferred bodies are rare
    /// (`IO::Handle.lines`, `Seq.new($iterator)`), but ADR-0058 makes every
    /// `.map` deferred, so the many `ValueView::Seq(items)` readers that cannot
    /// pull would silently see an empty sequence. This is the one-line guard
    /// those call sites use: it is a no-op for every other value (including
    /// every other `SeqSource`, whose streaming semantics must NOT be forced at
    /// an argument boundary), and a `MapGrep` source is always finite — its
    /// `items` were materialized at the `.map` call — so forcing it can never
    /// hang.
    ///
    /// Reification is non-consuming and idempotent: the body keeps its
    /// identity and stays readable afterwards.
    pub(crate) fn reify_map_grep_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        // Tag-probed before `view()`: this guard sits on hot operand/argument
        // paths, and `view()` on a lazy `Match` materializes every capture
        // (ADR-0016 P5).
        if !value.is_seq_value() {
            return Ok(());
        }
        if let ValueView::Seq(body) = value.view()
            && body.is_map_grep_source()
        {
            let body = Arc::clone(&body);
            self.reify_seq_body(&body)?;
        }
        Ok(())
    }

    /// [`Self::reify_map_grep_seq`] for a reader that needs only the first
    /// `needed` elements (boolification needs one): a not-yet-run
    /// `.map`/`.grep` Seq runs its callback over only as much of its source
    /// as that takes, keeps the elements in the body, and resumes from there
    /// on a later read (#9158). A no-op for every other value.
    // Cost: one callback call per source element up to the `needed`-th
    // element produced.
    pub(crate) fn reify_map_grep_prefix(
        &mut self,
        value: &Value,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        if !value.is_seq_value() {
            return Ok(());
        }
        if let ValueView::Seq(body) = value.view()
            && body.is_gather_source()
        {
            let body = Arc::clone(&body);
            return body.extend_gather_prefix(needed, |list, from, n| {
                self.pull_gather_window(list, from, n)
            });
        }
        // `Seq.new($iterator)` nothing has pulled: the first element decides
        // `Bool` (rakudo asks the iterator for one), so pull exactly that many
        // and keep the iterator for later reads -- an unbounded user iterator
        // is never drained.
        if let ValueView::Seq(body) = value.view()
            && body.unpulled_iterator().is_some()
        {
            return body.extend_from_iterator(needed, |iterator, count, out| {
                self.pull_iterator_prefix_into(iterator, count, out)
            });
        }
        if let ValueView::Seq(body) = value.view()
            && body.is_map_grep_source()
        {
            let body = Arc::clone(&body);
            let have = body.len();
            if have >= needed {
                return Ok(());
            }
            body.extend_map_grep_prefix(|source, out| {
                self.pull_map_grep_prefix_into(source, needed - have, out)
            })?;
        }
        Ok(())
    }

    /// rakudo's sink of a *discarded* value, for the handful of native
    /// handlers that call a user block and throw its result away
    /// (`dies-ok`/`lives-ok`, whose `Test.rakumod` originals write `$code();`
    /// as a STATEMENT, so rakudo sinks the block's Seq and the callback's
    /// exception escapes). A no-op for every value that is not a not-yet-run
    /// `.map`/`.grep` Seq (docs/adr/0058).
    pub(crate) fn sink_map_grep_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if !value.is_seq_value() {
            return Ok(());
        }
        if let ValueView::Seq(body) = value.view()
            && body.is_map_grep_source()
        {
            let body = Arc::clone(&body);
            self.sink_seq_body(&body)?;
        }
        Ok(())
    }

    /// Reify a not-yet-finished closure-based `...` sequence
    /// (`(1, *+1 ... 4)`) before a **pure-value reader** touches it.
    ///
    /// `eval_sequence` defers a closure (`WhateverCode`-generated) sequence
    /// whose value endpoint it has not yet reached to a `LazyList` carrying
    /// only its eager prefix, because reaching the endpoint needs incremental
    /// evaluation (see `Self::eval_sequence`'s "Defer an unfinished finite
    /// closure sequence" comment) — that cache therefore starts out holding
    /// FEWER elements than the finished sequence, not none, so the generic
    /// "cache is empty -> not ready" guards `join_flat`/`flat_val` use for an
    /// ordinary deferred `LazyList` silently treat the partial prefix as the
    /// whole answer. `has_finite_closure_endpoint()` marks exactly this case
    /// as safe to force to completion (unlike `... *`, which never reaches
    /// this guard because it is genuinely infinite). A no-op for every other
    /// value, including every other lazy flavour, whose streaming semantics
    /// must not be forced at an argument boundary.
    pub(crate) fn reify_closure_seq_endpoint(&mut self, value: &Value) -> Result<(), RuntimeError> {
        // Tag-probed before `view()`, as `reify_map_grep_seq` is: it runs on
        // every argument of a by-name method call.
        if !value.is_lazy_list_value() {
            return Ok(());
        }
        if let ValueView::LazyList(ll) = value.view()
            && ll.has_finite_closure_endpoint()
        {
            self.force_lazy_list_vm(&ll)?;
        }
        Ok(())
    }

    /// [`Self::reify_map_grep_seq`] and [`Self::reify_closure_seq_endpoint`]
    /// over a whole argument list.
    ///
    /// Looks through a `Pair`, because a NAMED argument's value is an argument
    /// too: zef's `Any.new(:specs($spec.values[0].map: {...}))` binds the
    /// mapped Seq to an `@.specs` attribute, and the binder reads its elements
    /// through pure code.
    /// [`Self::reify_map_grep_seq_args`] at a METHOD call's argument boundary.
    ///
    /// A method a user class declares binds its arguments through its own
    /// signature, and the binder pulls a Seq only as far as the parameter needs
    /// (a slurpy flattens it, a `$x` keeps it whole) -- exactly as a sub call
    /// does, which never forced here. Forcing it at the boundary instead ran a
    /// `.map` over its whole source before the method's body had pulled one
    /// element: Rakuish's `Stream.exec` hands `self!chunk-seq($rows)` a
    /// 200 000-row `.map` and feeds the child as it pulls, so the child that
    /// stops reading early never got its first line. Native methods
    /// (`@a.splice(1, 1, SEQ)`) still read the elements through pure code and
    /// keep the pull.
    // Cost: O(1) amortized for a user method (one memoized MRO probe), else
    // as `reify_map_grep_seq_args`.
    pub(crate) fn reify_map_grep_seq_method_args(
        &mut self,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if args.is_empty() {
            return Ok(());
        }
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Package(name) => Some(name),
            _ => None,
        };
        // A private method (`self!m`, named `!m` here) is always one a class
        // or role declared, so it binds through a signature too.
        if let Some(class) = class
            && (method_sym.as_str().starts_with('!') || self.has_user_method_of(class, method_sym))
        {
            return Ok(());
        }
        self.reify_map_grep_seq_args(args)
    }

    // Cost: O(a), a = arguments; tag probes only, unless an argument (or a
    // named argument's value) is a Seq or a LazyList.
    pub(crate) fn reify_map_grep_seq_args(&mut self, args: &[Value]) -> Result<(), RuntimeError> {
        for arg in args {
            self.reify_map_grep_seq(arg)?;
            self.reify_closure_seq_endpoint(arg)?;
            if !arg.is_any_pair_value() {
                continue;
            }
            match arg.view() {
                ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => {
                    // Every step below is a no-op unless the value (through
                    // its container) is a Seq or a lazy list: ask the tags
                    // before copying the value out of its container.
                    if !v.with_deref(|inner| inner.is_seq_value() || inner.is_lazy_list_value()) {
                        continue;
                    }
                    let v = v.deref_container();
                    self.reify_map_grep_seq(&v)?;
                    // A named argument's gather fills what it is bound to
                    // (`C.new(c => gather {...})`, ADR-11678). Its List view
                    // (`(gather {...}).List`) is a List that keeps pulling as
                    // it is read (§2.4): the callee pulls what it reads.
                    let list_view = matches!(v.view(),
                    ValueView::Seq(body) if matches!(
                        body.view(),
                        crate::value::SeqView::List | crate::value::SeqView::ItemList
                    ));
                    if !list_view {
                        self.reify_gather_seq(&v)?;
                    }
                    self.reify_closure_seq_endpoint(&v)?;
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// Pre-dispatch guard (ADR-0034 §2.3): if `target` is a `Seq` whose body
    /// needs touching before `method` can run — a deferred source
    /// (`Seq.new($iterator)`, `IO::Handle.lines` — formerly the separate
    /// `force_if_lazy_io_lines`/`LazyIoLines` special case) or a body already
    /// taken by an earlier consuming method — reify or consume it as
    /// `method` requires, and return the value dispatch should actually
    /// operate on. Reification fills the SAME body in place, so the common
    /// non-consuming case returns `target` unchanged; a genuinely consuming
    /// method returns a fresh, already-reified `Seq` built from what it just
    /// pulled (the original `target` is left `Taken`). Passes every non-Seq
    /// value, and an already-reified Seq, straight through (`needs_touch` is
    /// a cheap state check, no clone).
    ///
    /// **`.iterator` is deliberately handled by this call, not by the
    /// authoritative one below** — see
    /// [`Self::reify_or_consume_seq_target_authoritative`]'s doc comment for
    /// why `.iterator` needs its own, narrower entry point.
    pub(crate) fn reify_or_consume_seq_target(
        &mut self,
        target: Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        let target = self.reify_or_consume_seq_target_inner(target, method, false)?;
        // A long `List`'s `.flat` reifies each element as its pull reaches
        // it (#15962), so it skips this O(n) walk.
        if matches!(method, "raku" | "gist" | "Str" | "Stringy")
            || (method == "flat" && !crate::builtins::method_table::flat_defers_long_list(&target))
        {
            self.reify_nested_map_grep_for_read(&target)?;
        }
        Ok(target)
    }

    /// [`Self::reify_or_consume_seq_target`] (or its `authoritative` twin) for
    /// a whole call. `Seq.ACCEPTS` against a list-like topic walks both sides,
    /// so it consumes the receiver and a `Seq` topic like `.List`; against any
    /// other topic it is an identity test and touches nothing (measured
    /// against raku: `$s.ACCEPTS(5)` twice answers `False` twice, while
    /// `$s.ACCEPTS((1,2,3))` leaves `$s` consumed).
    // Cost: O(1) unless the call consumes the Seq, then O(n), n = its length.
    pub(crate) fn consume_seq_for_call(
        &mut self,
        target: Value,
        method: &str,
        args: &mut [Value],
        authoritative: bool,
    ) -> Result<Value, RuntimeError> {
        let mut consume_as = method;
        if method == "ACCEPTS"
            && matches!(target.view(), ValueView::Seq(_))
            && let [topic] = args
            && matches!(
                topic.view(),
                ValueView::Seq(_) | ValueView::Array(..) | ValueView::LazyList(_)
            )
        {
            if matches!(topic.view(), ValueView::Seq(_)) {
                *topic = self.reify_or_consume_seq_target_inner(topic.clone(), "List", false)?;
            }
            consume_as = "List";
        }
        if authoritative {
            self.reify_or_consume_seq_target_authoritative(target, consume_as)
        } else {
            self.reify_or_consume_seq_target(target, consume_as)
        }
    }

    /// The ONE call site allowed to actually consume `.iterator` — see
    /// [`Self::reify_or_consume_seq_target_inner`]'s `.iterator` arm for the
    /// full reasoning. Only `methods_call_dispatch::call_method_with_values`
    /// calls this; every other `reify_or_consume_seq_target` call site
    /// (`vm_call_method_ops.rs`, `vm_call_method_mut_ops.rs` ×2,
    /// `vm_call_method_compiled_interpret.rs`, `vm_for_loop_dispatch.rs`) is
    /// an OUTER pre-check layer that the VM's own fallback chain may run
    /// MORE THAN ONCE for a single logical method call before reaching the
    /// true dispatch — verified with `rust-gdb` for both the non-mut and the
    /// mut (named-variable-receiver) call chains. `call_method_with_values`
    /// is the one layer every chain funnels through exactly once no matter
    /// which of those outer layers it came from (it has no native `.iterator`
    /// row of its own to short-circuit on — see
    /// `builtins/methods_0arg/mod.rs`'s "Do NOT pre-check... iterator"
    /// comment), so it is the correct place for the one-time,
    /// side-effecting steal to live.
    pub(crate) fn reify_or_consume_seq_target_authoritative(
        &mut self,
        target: Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        self.reify_or_consume_seq_target_inner(target, method, true)
    }

    fn reify_or_consume_seq_target_inner(
        &mut self,
        target: Value,
        method: &str,
        handle_iterator: bool,
    ) -> Result<Value, RuntimeError> {
        // A metamethod (`$s.^isa(Junction)`, `.^name`) describes the type,
        // not the elements: it pulls nothing from a lazy List or Seq.
        // A scalar leaf or a lazy Match holds no Seq; a `view()` of the Match
        // would materialize it (#12917).
        if method.starts_with('^') || target.is_scalar_leaf() || target.is_lazy_match_value() {
            return Ok(target);
        }
        let ValueView::Seq(body) = target.view() else {
            // A Seq read out of a container (`%h<k>`, `@a[0]`, a `$`-bound
            // element) arrives wrapped in its Scalar cell, so the match above
            // misses it and the method would read the body's empty seed. Reify
            // THROUGH the cell: reification is in place on the shared
            // `Arc<SeqBody>`, so the container keeps holding the same value and
            // only the (previously unpulled) elements change. A genuinely
            // CONSUMING method still has to see the stolen elements, so hand it
            // the unwrapped replacement — matching what the direct-Seq path
            // returns (docs/adr/0058).
            let unwrapped = match target.view() {
                // ADR-0040: a Seq stored into an `@`/`%` element is itemized
                // into a `Scalar` box by `itemize_for_element_store`, so
                // `%h<k>.elems` arrives here wrapped.
                ValueView::Scalar(inner) if matches!(inner.view(), ValueView::Seq(_)) => {
                    Some(inner.clone())
                }
                _ if target.is_container_ref()
                    && matches!(target.deref_container().view(), ValueView::Seq(_)) =>
                {
                    Some(target.deref_container())
                }
                _ => None,
            };
            if let Some(inner) = unwrapped {
                let inner_body = match inner.view() {
                    ValueView::Seq(b) => Arc::as_ptr(&b) as usize,
                    _ => 0,
                };
                let replaced =
                    self.reify_or_consume_seq_target_inner(inner, method, handle_iterator)?;
                let same_body = matches!(replaced.view(),
                    ValueView::Seq(b) if Arc::as_ptr(&b) as usize == inner_body);
                return Ok(if same_body { target } else { replaced });
            }
            return Ok(target);
        };
        if matches!(method, "is-lazy" | "gist" | "map" | "grep") {
            self.resolve_seq_iterator_laziness(&body)?;
        }
        // `.map`/`.grep` on a lazy, untouched iterator Seq consumes the Seq
        // but must not drain the (possibly infinite) iterator: hand the
        // iterator to a fresh lazy Seq, which `is_lazy_pipe_source` turns into
        // a pull-on-demand stage (#10891).
        if matches!(method, "map" | "grep")
            && body.is_empty()
            && let Some(iterator) = body.take_iterator_source()?
        {
            let lazy = body.is_lazy();
            let fresh = SeqBody::deferred(SeqSource::Iterator(iterator));
            if lazy {
                fresh.mark_lazy();
            }
            return Ok(Value::seq_body(fresh));
        }
        // `.lazy`, `.map`, `.grep` and `.first` on a plain gather consume the
        // Seq, as Rakudo's do, and stream it: the `LazyList` paths drive a
        // pipe that pulls the Seq one element at a time (ADR-11678 §2.3). On a
        // cached Seq `.map`/`.grep`/`.first` pipe over it, leaving it readable.
        if matches!(method, "lazy" | "map" | "grep" | "first")
            && body.is_gather_source()
            && (method != "lazy" || body.shared_gather_source().is_none())
        {
            let stream = self.gather_stream(target.clone());
            if matches!(stream.view(), ValueView::LazyList(_)) {
                return Ok(stream);
            }
        }
        // `.map`/`.grep` on a not-yet-run `.map`/`.grep` Seq chains onto its
        // source (`MapGrepItems::Chain`, #11176) instead of running the
        // upstream callback over everything first: `dispatch_map_method` /
        // `dispatch_grep` steal the source themselves.
        if matches!(method, "map" | "grep")
            && (body.has_map_grep_stream_source() || body.has_io_lines_pipe_source())
        {
            return Ok(target);
        }
        // `.pairs` / `.rotor` / ... on an untouched `IO::Handle.lines` Seq are
        // lazy stages over it (`lazy_stream`, #16065): the stage takes the
        // handle, so the receiver is left alone here.
        if body.has_io_lines_pipe_source()
            && crate::builtins::method_table::lazy_stream::stream_of(&target, method).is_some()
        {
            return Ok(target);
        }
        // `.pairs` / `.antipairs` / `.rotor` / ... on a `Seq.new($iterator)`
        // nothing has pulled are lazy stages over it as well (#16132): the
        // iterator is pulled by the stage's consumer, not by the call.
        if body.unpulled_iterator().is_some()
            && crate::builtins::method_table::lazy_stream::stream_of(&target, method).is_some()
        {
            return Ok(target);
        }
        // `.lazy` on a `Seq.new($iterator)` nothing has pulled hands the
        // iterator to a Seq that is lazy by definition (`collections::lazy::lazy`)
        // instead of draining a possibly unbounded one first.
        if method == "lazy" && body.unpulled_iterator().is_some() {
            return Ok(target);
        }
        // `.Bool` on a `Seq.new($iterator)` nothing has pulled asks the
        // iterator for one element only (as `so $seq` does) and leaves the
        // rest for later reads, instead of draining an unbounded iterator.
        if method == "Bool" && body.unpulled_iterator().is_some() {
            self.reify_map_grep_prefix(&target, 1)?;
            return Ok(target);
        }
        // `.elems` on a `Seq.new($iterator)` nothing has pulled asks the
        // iterator for its `count-only` (`seq_elems_late`) and leaves the
        // Seq and the iterator unpulled.
        if method == "elems" && self.seq_unpulled_count_only(&target).is_some() {
            return Ok(target);
        }
        if !body.needs_touch() || crate::value::seq_method_never_touches(method) {
            return Ok(target);
        }
        // A lazy, not-yet-pulled iterator Seq gists as `(...)` without being
        // pulled (`gist_value`), as Rakudo's does.
        if method == "gist" && body.gists_as_lazy_placeholder() {
            return Ok(target);
        }
        let body = Arc::clone(&body);
        // `Seq.new($predictiveIterator)` (`try_native_seq_construct`) builds
        // an EMPTY already-`Reified` body and tracks its iterator out of
        // band, in `self.types.predictive_seq_iters` keyed by this sequence's
        // identity (`SeqBody::identity`, the shared reification core's
        // address) — so `.tail`/`.Numeric` can use the count-only path
        // instead of eagerly draining. A `seq_method_consumes` touch (e.g.
        // `.tail` is one) must NOT steal this placeholder: `take` returning
        // `SeqTaken::Taken` would rebuild the result as a FRESH `Value::seq`
        // with a NEW `Arc` address, permanently orphaning the
        // `predictive_seq_iters` association (the lookup key no longer
        // matches anything). Leave it completely untouched here; the
        // specific dispatch handlers (`dispatch_tail`, `.Numeric`) do their
        // own `predictive_seq_iter_for` lookup against the UNCHANGED body.
        // ... but only for the two methods that actually TAKE the shortcut.
        // A predictive-iterator Seq is an ordinary deferred body now (so that
        // consuming it pulls — `Seq.new($predictive).list` used to answer `()`),
        // and the out-of-band association is a count-only shortcut on top of
        // that rather than the body's only contents. Skipping the touch for
        // every method would make every consumption answer empty; not skipping
        // it for these two lets the touch rebuild the body under a new
        // identity and orphan the association, which is what the paragraph
        // above describes.
        if body.is_empty()
            && matches!(method, "tail" | "Numeric")
            && self.predictive_seq_iter_for(body.identity()).is_some()
        {
            return Ok(target);
        }
        if method == "sink" {
            self.sink_seq_body_explicit(&body)?;
            return Ok(target);
        }
        if method == "cache" {
            return Ok(target);
        }
        // `.kv` on a not-yet-touched `IO::Handle.lines`/`.words` Seq still
        // CONSUMES the original (measured against raku: `$s.kv; $s.List`
        // throws `X::Seq::Consumed`, matching every other `seq_method_consumes`
        // entry — this is not an exemption), but must not eagerly PULL
        // anything: the returned replacement is a NEW deferred Seq over the
        // SAME handle with the `IoLines` source's own `kv` flag flipped on,
        // so a following `for $fh.lines.kv -> \k, \v {}` still finds a
        // claimable `IoLines` source on THAT value and streams one line at a
        // time (`vm_for_loop_dispatch.rs`'s `claim_io_lines_for_streaming`,
        // keyed on `$fh.tell` reflecting the current read position —
        // `roast/S16-filehandles/io_in_for_loops.t`). `claim_io_lines_for_streaming`
        // (not the non-destructive peek) is what marks the ORIGINAL body
        // `Taken` here, so `$s.kv` outside a `for`-loop still consumes `$s`
        // correctly (`t/seq-consumption-matrix.t`) even though the value it
        // returns stays lazy. Every other shape (already reified, already
        // taken, cache-requested, or a non-IoLines deferred source) falls
        // through to the ordinary handling below.
        if method == "kv"
            && let Some((handle, words, _kv)) = body.claim_io_lines_for_streaming()?
        {
            return Ok(Value::seq_deferred(crate::value::SeqSource::IoLines {
                handle,
                words,
                kv: true,
            }));
        }
        if matches!(method, "raku") {
            // Pulls if the source is still available (needed to render real
            // elements); an already-`Taken` source must NOT throw here — the
            // renderer shows the `Seq.new()` placeholder instead (verified
            // against raku: `.raku` on an already-consumed Seq does not
            // throw, unlike `.Str`/`.gist`). Only that `Consumed` is
            // swallowed: an exception the pull itself dies with is the
            // caller's, as it is for `.gist` (#12048).
            match self.reify_seq_body(&body) {
                Err(err) if !crate::value::is_seq_consumed_error(&err) => return Err(err),
                _ => {}
            }
            return Ok(target);
        }
        if method == "list" {
            // `@$s` and an explicit `.list` reach this arm under the same name.
            // The explicit call is consumed before dispatch by
            // `OpCode::ConsumeReifiedSeq` (#9930), so what arrives here is the
            // re-readable contextualizer (or an internal caller): steal a
            // genuinely deferred source (`IO::Handle.lines`, pinned by
            // `t/io-handle-lines-words-seq.t`) but never a body already
            // `Reified`, which `@$s` must keep re-reading
            // (`t/seq-array-context-reiterate.t`). A bare `@$s` on a deferred
            // source is thus over-strict relative to raku (unpinned).
            // A gather stays a lazily pulled list: `for $g.list` interleaves
            // with its body, and `(gather { loop {...} }).list[2]` answers.
            if body.is_gather_source() && body.is_cached() {
                return Ok(target);
            }
            // A not-yet-run `.map`/`.grep` becomes a List view over the same
            // pipeline (the handle `.cache` returns), reified as it is read:
            // `@.sources.head` runs the callback up to the first result only,
            // as rakudo's lazily reified List does (#17773).
            if body.is_map_grep_source() && body.is_empty() {
                body.mark_cache_requested();
                return Ok(Value::seq_list_view(&body));
            }
            if body.has_deferred_source() {
                let (items, outcome) = self.take_seq_body(&body)?;
                return Ok(if matches!(outcome, SeqTaken::Taken) {
                    Value::seq(items)
                } else {
                    target
                });
            }
            self.reify_seq_body(&body)?;
            return Ok(target);
        }
        if method == "iterator" && !handle_iterator {
            // An OUTER pre-check layer (see
            // `reify_or_consume_seq_target_authoritative`'s doc comment):
            // `.iterator` must NOT be consumed here. Pass `target` through
            // completely untouched — not even a non-destructive peek — and
            // let the call chain's single authoritative layer
            // (`call_method_with_values`) do the real work exactly once.
            // Touching it here too (even non-destructively) would race two
            // different notions of "first touch" between this layer and the
            // authoritative one for no benefit, since this layer's own
            // result is discarded once the chain reaches the real one.
            return Ok(target);
        }
        // `Seq.Seq` is the receiver itself: converting a Seq to a Seq runs and
        // consumes nothing, so an unpulled map/grep/gather stays unpulled.
        if method == "Seq" {
            return Ok(target);
        }
        if method == "iterator" {
            if let Some(iterator) = body.take_iterator_source()? {
                return Ok(iterator);
            }
            // A plain gather: the iterator resumes the coroutine per
            // `pull-one` (ADR-11678 §2.4).
            if body.is_gather_source() {
                let stream = self.gather_stream(target.clone());
                if matches!(stream.view(), ValueView::LazyList(_)) {
                    return self.dispatch_iterator_method(stream);
                }
            }
            // A not-yet-finished `.map`/`.grep`: the iterator streams the
            // source, running the callback once per element it hands out
            // (#10186). A `.squish(:as, :with)` replay is keyed by this
            // body's identity, so leave that one to the path below.
            if !self
                .types
                .squish_iterator_meta
                .contains_key(&body.identity())
                && let Some((prefix, source)) = body.take_map_grep_stream_source()
            {
                return Ok(
                    crate::runtime::iterator_map_grep_stream::map_grep_stream_iterator(
                        prefix,
                        source,
                        body.is_lazy(),
                    ),
                );
            }
            // `.iterator` builds its FINAL result (an `Iterator` instance)
            // here, in place of returning a still-`ValueView::Seq` target
            // for a LATER dispatch layer to call `.iterator` on again. Two
            // reasons, both required together:
            //
            // 1. **Redundant dispatch layers.** The VM's own call chain
            //    invokes `reify_or_consume_seq_target` through more than one
            //    fallback layer for a SINGLE logical `.iterator()` call
            //    (`vm_call_method_ops.rs`'s outer native-dispatch guard,
            //    then `vm_call_method_compiled_interpret.rs`'s inner one,
            //    when no native row exists — verified with `rust-gdb`).
            //    Returning a still-`Seq` target from the outer call lets the
            //    inner layer's OWN `reify_or_consume_seq_target` call see the
            //    body already `Taken` by the FIRST call and throw
            //    `X::Seq::Consumed` on what is, from the user's code, the
            //    FIRST and only `.iterator()` call. Building the final
            //    Instance here means the redundant inner call sees a
            //    non-`Seq` `target` and no-ops (this function's very first
            //    line), so it is naturally idempotent no matter how many
            //    layers re-run it. This is why the outer layers must not
            //    even PEEK at `.iterator` (the arm just above this one) —
            //    only the ONE authoritative call
            //    (`reify_or_consume_seq_target_authoritative`, `handle_iterator
            //    == true`) reaches here.
            // 2. **Arc identity for side-table lookups.** `take_seq_body`'s
            //    `Taken` outcome would otherwise get wrapped in a FRESH
            //    `Value::seq(items)` (a new Arc) by the generic branch
            //    below. `dispatch_iterator_method` looks up
            //    `squish_iterator_meta` (a lazy-replay `.squish(:as, :with)`
            //    iterator) keyed by the body's ORIGINAL `Arc::as_ptr`
            //    address — a fresh Arc orphans that lookup, and `.iterator`
            //    silently falls back to a plain, already-fully-drained array
            //    iterator (surfaced by `roast/S32-list/squish.t`'s
            //    ":as + :with, iterator use" subtest: every callback fired
            //    upfront instead of one per `.pull-one`).
            //
            // `take_seq_body` still runs first (unchanged): it fills `gens`
            // for a genuinely deferred source, or marks an already-`Reified`
            // body `Taken` in place — `dispatch_iterator_method` then reads
            // the SAME body (identity preserved either way) to build the
            // instance, so its `squish_iterator_meta`/`Deref`-based fallback
            // both see the correct, final data.
            let (items, _) = self.take_seq_body(&body)?;
            // A genuinely deferred source (`SeqSource::MapGrep`,
            // `IoLines`, `Iterator`) hands its elements to the caller rather
            // than storing them, but `dispatch_iterator_method` reads THIS
            // body back through `Deref` — see `SeqBody::store_taken_elements`.
            body.store_taken_elements(items);
            return self.dispatch_iterator_method(target);
        }
        // `.List` on a plain gather: a List that keeps pulling its coroutine
        // (ADR-11678 §2.4).
        // `.AT-POS` / `.EXISTS-POS` on a gather pull only the prefix the index
        // needs, as `[i]` does: `pos_method_seq_target` already did that where
        // the index is known. Non-consuming.
        if matches!(method, "AT-POS" | "EXISTS-POS") && body.is_gather_source() {
            return Ok(target);
        }
        // `.Bool` / `.so` / `.not` on a gather run its body to the first `take`
        // only, as Rakudo's do (and as `?$g` does).
        if matches!(method, "Bool" | "so" | "not") && body.is_gather_source() {
            let body = Arc::clone(&body);
            body.extend_gather_prefix(1, |list, from, n| self.pull_gather_window(list, from, n))?;
            return Ok(target);
        }
        // Rakudo's `Seq.values` is `.list`.
        if matches!(method, "List" | "values") {
            if let Some(view) = body.take_gather_as_list() {
                return Ok(Value::seq_body(view));
            }
            // A cached gather (`.cache`, a subscript, `?`) stays readable: its
            // List is a List view over the same core, which keeps pulling as
            // it is read. A List view is already that List (an outer dispatch
            // layer converted it).
            if body.is_gather_source() && body.is_cached() {
                return Ok(match body.view() {
                    crate::value::SeqView::List | crate::value::SeqView::ItemList => target,
                    _ => Value::seq_body(body.as_list_view()),
                });
            }
        }
        // Rakudo implements these by iterating with `pull-one`, not by
        // reifying a List (which calls a user iterator's own `push-all`):
        // an iterator whose methods have side effects can tell (#17628).
        let pull_one = crate::value::seq_method_pulls_one(method);
        if crate::value::seq_method_consumes(method) {
            let (items, outcome) = if pull_one {
                body.take(|source, out| self.pull_seq_source(source, out))?
            } else {
                self.take_seq_body(&body)?
            };
            return Ok(if matches!(outcome, SeqTaken::Taken) {
                // A Map's values stay values for the consuming method (#19839).
                if body.has_bare_values() {
                    Value::seq_bare_values(items)
                } else {
                    Value::seq(items)
                }
            } else {
                target
            });
        }
        if pull_one {
            body.reify(|source, out| self.pull_seq_source(source, out))?;
        } else {
            self.reify_seq_body(&body)?;
        }
        Ok(target)
    }

    pub(super) fn thread_right_first(
        left: &crate::value::JunctionKind,
        right: &crate::value::JunctionKind,
    ) -> bool {
        use crate::value::JunctionKind::{All, Any, None, One};
        matches!(left, Any | One) && matches!(right, All | None)
    }

    pub(super) fn label_matches(error_label: &Option<String>, loop_label: &Option<String>) -> bool {
        error_label.as_deref() == loop_label.as_deref() || error_label.is_none()
    }

    /// Check if a method on LazyList requires forcing the list first.
    /// Methods that coerce a lazy `Seq` to another lazy view and so must
    /// preserve the laziness of a map/grep pipeline (return it unchanged)
    /// instead of forcing it. `.eager`/`.elems`/`.sort`/… are NOT here — those
    /// genuinely need the whole list and correctly raise X::Cannot::Lazy.
    pub(crate) fn lazy_pipe_preserving_coercion(method: &str) -> bool {
        matches!(
            method,
            "Seq" | "List" | "list" | "Array" | "cache" | "values" | "lazy"
        )
    }

    /// If the variable `name` holds a lazy `@`-array backed by a cache-bearing
    /// spec (infinite sequence/closure/scan), reify enough of its prefix into a
    /// temporary real Array and write it back, so a subsequent element mutation
    /// (`@a[i] = v`, `:delete`) can run the existing (LazyList-unaware)
    /// element-assign/delete machinery unchanged. `touched_index`, when the
    /// caller can cheaply determine it (a plain non-negative Int subscript on
    /// top of the stack), bounds the reify to exactly the elements that
    /// mutation needs -- matching raku, which reifies only up to the touched
    /// index and keeps the rest of an infinite source live. Without a concrete
    /// index (a slice assign, a WhateverCode delete index, ...) this falls back
    /// to the historical capped prefix so a genuinely infinite source cannot
    /// hang or blow memory.
    ///
    /// Returns the original `LazyList`'s `Gc` handle when it reified one, so
    /// the caller can hand it to [`Self::restore_lazy_array_slot`] afterwards
    /// and rebuild a still-lazy value around the mutated prefix and the SAME
    /// live source -- an element write/delete on a lazy array must not
    /// collapse it into a finite Array (raku: `@a.is-lazy` stays `True`,
    /// `@a.elems` keeps throwing `X::Cannot::Lazy`, and a later out-of-range
    /// read keeps pulling from the live source). (L2, bounded reify follow-up)
    ///
    /// `sym` is `name`'s interned form, passed in rather than re-interned: this
    /// probe runs on EVERY element store and delete, and a lazy `@`-array is
    /// rare, so the probe itself must not cost a string hash.
    pub(super) fn reify_lazy_array_slot(
        &mut self,
        name: &str,
        sym: crate::symbol::Symbol,
        touched_index: Option<i64>,
    ) -> Result<Option<crate::gc::Gc<LazyList>>, RuntimeError> {
        let lazy = match self.env().get_sym(sym).map(Value::view) {
            // Any `@`-array-context lazy list must materialize before an element
            // mutation, not just the cache-backed infinite specs: a finite
            // `(1..10).lazy` / `lazy gather {...}` is also a `LazyList` value with
            // no backing Array, so a bare elem-assign would autovivify a fresh
            // empty Array (losing the elements) instead of writing through.
            Some(ValueView::LazyList(ll)) if ll.in_array_context() => Some(ll.clone()),
            _ => None,
        };
        let Some(ll) = lazy else {
            return Ok(None);
        };
        // A `.lazy`-on-a-finite-list is a pure cache-only `LazyList` (no source
        // that can extend it). Its cache IS the complete data, so use it
        // directly: `force_lazy_list_vm_n(cap)` would return an empty prefix
        // (its cache-hit path needs `cache.len() >= needed`, which a short
        // finite cache never satisfies) and drop the elements.
        let has_extendable_source = ll.sequence_spec.is_some()
            || ll.closure_seq.is_some()
            || ll.scan_spec.is_some()
            || ll.lazy_pipe.is_some()
            || ll.coroutine.is_some()
            || ll.walk_pending.is_some()
            || ll.cat_pull.is_some()
            || ll.compiled_code.is_some();
        let items = if has_extendable_source {
            const MAX_ARRAY_EXPAND: usize = 100_000;
            let needed = match touched_index {
                Some(i) if i >= 0 => (i as usize).saturating_add(1),
                _ => MAX_ARRAY_EXPAND,
            };
            self.force_lazy_list_vm_n(&ll, needed)?
        } else {
            ll.cache.lock().unwrap().clone().unwrap_or_default()
        };
        self.env_mut()
            .insert(name.to_string(), Value::real_array(items));
        Ok(Some(ll))
    }

    /// Counterpart to [`Self::reify_lazy_array_slot`]: once the generic
    /// element-assign/delete machinery has finished mutating the temporary
    /// real Array that function installed, rebuild a still-lazy `LazyList`
    /// around the mutated prefix and `source` (the SAME live sequence
    /// spec/closure/gather coroutine/... the array was reified from), and
    /// write it back over the temporary Array. No-op if the slot no longer
    /// holds a plain Array (e.g. the mutation deleted the variable, or wrapped
    /// it in a container the reify step did not anticipate) -- in that rare
    /// case the array simply stays the finite prefix, no worse than before
    /// this bounded-reify change.
    ///
    /// Also refreshes the caller's local slot (`code`/`slot`), not just env:
    /// the element-assign/delete machinery this wraps writes its result
    /// through the dual store's local-slot fast paths, so leaving the slot
    /// holding the stale temporary Array would let a later per-statement
    /// `locals`->`env` reconcile clobber the LazyList this function just
    /// installed (surfaced by a `@a.is-lazy`/`.gist` touch between the
    /// mutation and a later out-of-range read silently losing laziness).
    pub(super) fn restore_lazy_array_slot(
        &mut self,
        code: &CompiledCode,
        name: &str,
        source: crate::gc::Gc<LazyList>,
    ) {
        let Some(current) = self.env().get(name).cloned() else {
            return;
        };
        let ValueView::Array(items, _) = current.view() else {
            return;
        };
        // A plain Array applies its `is default(...)` value to a hole
        // transparently at READ time, via the embedded `ArrayData::default`
        // field (`typed_container_default`) -- `LazyList` has no equivalent
        // field, and the general lazy-array index-read path
        // (`vm_var_index_ops.rs`) rebuilds a bare `Vec<Value>` from `cache`
        // with no default metadata at all. So bake the default into a hole
        // HERE, once, while the mutated prefix is still a real Array that
        // knows its own default. Only a genuine hole (untracked by the
        // array's `initialized` set) is substituted -- an explicit
        // `@a[i] = Any` write stays `Any`, matching raku
        // (`my @a is default(99) = 1,2,3; @a[1] = Any; @a[1]` is `Any`, not
        // `99`, while `@a[1]:delete; @a[1]` IS `99`).
        let initialized = items.initialized.clone();
        // The prefix's holes are what `:delete` emptied, and they stay with
        // the list for `:exists` (`LazyList::deleted_indices`).
        for i in 0..items.len() {
            if items.hole_at(i) {
                source.mark_deleted_index(i);
            } else {
                source.clear_deleted_index(i);
            }
        }
        // `typed_container_default` only reads the embedded `container_default`
        // (plus type metadata); fall back to the name-keyed `var_default`
        // table too, matching `exec_delete_index_named_op_inner`'s own
        // `saved_default` computation -- a container that arrived here
        // without ever having its embedded default re-tagged (e.g. an
        // `is default(...)` declared before the array was ever reified)
        // must still find it by name.
        let default = self
            .container_default(&current)
            .or_else(|| self.var_default(name).cloned())
            .unwrap_or_else(|| self.typed_container_default(&current));
        let items: Vec<Value> = items
            .iter()
            .enumerate()
            .map(|(i, v)| {
                let is_hole = match v.view() {
                    ValueView::Nil => true,
                    ValueView::Package(_) => !initialized.as_ref().is_some_and(|s| s.contains(&i)),
                    _ => false,
                };
                if is_hole { default.clone() } else { v.clone() }
            })
            .collect();
        {
            let mut cache = source.cache.lock().unwrap();
            let cached = cache.get_or_insert_with(Vec::new);
            // Overwrite only the mutated prefix (`items`). A longer tail the
            // cache already held -- from an earlier out-of-range read, or an
            // earlier `@a[j] = v` override at some `j` beyond this prefix --
            // must survive untouched; replacing the whole cache would both
            // discard that already-pulled tail (forcing a wasted re-pull)
            // and silently revert any such earlier override.
            if cached.len() < items.len() {
                cached.resize(items.len(), Value::NIL);
            }
            for (i, v) in items.iter().enumerate() {
                cached[i] = v.clone();
            }
        }
        let restored = Value::lazy_list(source);
        self.env_mut().insert(name.to_string(), restored.clone());
        self.locals_set_by_name(code, name, restored);
    }

    /// Whether `method` forces the LazyList whole first: the lazy step's
    /// reify table (`method_table::lazy_pull::reifies`, ADR-13891 §3), which
    /// the VM's lanes share. On an infinite pipe/sequence the caller throws
    /// X::Cannot::Lazy instead. `skip`, `rotor`, `batch`, `unique`,
    /// `repeated`, `squish`, `flat` and `produce` over an infinite list never
    /// get here: `lazy_stream` streams them first (#9159).
    // Cost: O(n), n = names in the table; the force itself is O(p) for p
    // elements the source produces.
    /// Whether a VM method lane reifies the lazy receiver `list` (`target`)
    /// before it dispatches `method` natively on the elements: the one
    /// decision both `CallMethod` and `CallMethodMut` read, so an expression
    /// receiver and a variable receiver answer alike. The pulls ran first
    /// (`lazy_receiver_pull`), so a refused count or a placeholder never
    /// gets here.
    ///
    /// A `.map`/`.grep` on a pipe, an infinite spec or a gather appends a
    /// lazy stage instead (`gather { … }.grep(…)[^3]` must not run the whole
    /// body); a laziness-preserving coercion (`.List`, `.Array`, `.cache`, …)
    /// keeps a pipe that must stay lazy unchanged, but an unmarked finite
    /// pipe (over a `gather` or a finite source) reifies, or `.List` would
    /// answer its unpulled cache.
    // Cost: O(n), n = names in the reify table.
    pub(super) fn lazy_lane_reifies(
        list: &crate::value::LazyList,
        target: &Value,
        method: &str,
    ) -> bool {
        list.needs_vm_lazy_dispatch()
            && Self::lazy_list_needs_forcing(method)
            && !(method == "join" && crate::builtins::is_join_lazy(target))
            && !(matches!(method, "map" | "grep") && list.map_grep_appends_stage())
            && !((list.lazy_pipe.is_some() || list.is_infinite_spec())
                && Self::lazy_pipe_preserving_coercion(method)
                && list.coercion_keeps_pipe_lazy())
    }

    pub(super) fn lazy_list_needs_forcing(method: &str) -> bool {
        // `sink` reifies in the lazy step, which also marks a sunk gather
        // consumed (`reify_lazy_receiver`); this lane's force does not, so
        // it leaves `sink` to the step.
        method != "sink" && crate::builtins::method_table::lazy_pull::reifies(method)
    }

    /// `.AT-POS($i)` / `.EXISTS-POS($i)` on a plain gather pull only the
    /// prefix the index needs, as `$g[$i]` does (the same bound,
    /// `seq_subscript_needed_count`), and cache the Seq; an index with no
    /// static bound pulls the whole gather. The method then reads the body's
    /// stored elements. A no-op for any other call (ADR-11678 §8.4).
    // Cost: running the gather body to its `needed`-th `take`, plus a copy of
    // that prefix.
    pub(crate) fn pull_pos_method_gather_prefix(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if !matches!(method, "AT-POS" | "EXISTS-POS") || !Self::is_gather_seq(target) {
            return Ok(());
        }
        let ValueView::Seq(body) = target.view() else {
            return Ok(());
        };
        let body = Arc::clone(&body);
        match args.first().and_then(Self::seq_subscript_needed_count) {
            Some(needed) => self.reify_seq_body_prefix(&body, needed),
            None => self.reify_seq_body(&body).map(|_| ()),
        }
    }

    /// `.Bool` / `.so` / `.not` on a lazy `.map`/`.grep` pipe: its truth is
    /// whether the stage yields a first element, not whether its source has
    /// one, so pull exactly one result (as rakudo's `Seq.Bool` asks its
    /// iterator for one). `None` for any other receiver or method.
    // Cost: the pipe's work up to its first result.
    pub(crate) fn lazy_pipe_truth_answer(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if !args.is_empty() || !matches!(method, "Bool" | "so" | "not") {
            return Ok(None);
        }
        let ValueView::LazyList(ll) = target.descalarize().view() else {
            return Ok(None);
        };
        if ll.lazy_pipe.is_none() || ll.coroutine.is_some() {
            return Ok(None);
        }
        let truth = !self.force_lazy_list_vm_n(&ll, 1)?.is_empty();
        Ok(Some(Value::truth(if method == "not" {
            !truth
        } else {
            truth
        })))
    }

    /// For `.head` on a gather-sourced `LazyList`, return how many leading
    /// elements need to be produced (so an infinite gather is pulled lazily via
    /// [`Self::force_lazy_list_vm_n`] instead of forced to completion).
    /// Returns `None` for forms that need the whole list (e.g. `.head(*-3)`).
    /// `.head(n)` / `.head` / `.first` (no matcher) on a Seq nobody has read
    /// yet whose source can be pulled one element at a time — a `Str.comb` /
    /// `.lines` / `.words` cursor, a `Seq.new($iterator)`, a not-yet-run
    /// `.map`/`.grep`, or an `IO::Handle.lines` / `.words` read
    /// ([`SeqBody::take_prefix_source`]): pull only the `n` elements the
    /// call needs and hand back a Seq of just those, which the ordinary
    /// dispatch then answers from. The original Seq is consumed, as Rakudo's
    /// `.head` consumes it. `Ok(None)` when the call is anything else, and
    /// the caller reifies or consumes the target as usual.
    // Cost: O(n) pulls (for a `Str` cursor, the bytes up to the n-th element).
    pub(crate) fn take_seq_prefix(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        self.pull_pos_method_gather_prefix(target, method, args)?;
        let n = match method {
            "first" if args.is_empty() => 1,
            _ => match Self::gather_head_bound(method, args) {
                Some(n) => n,
                None => return Ok(None),
            },
        };
        // A Seq in a Scalar cell (`.tree`'s `$(...)`, a Seq read out of an
        // element) is taken through the cell, as `reify_or_consume_seq_target`
        // does for every other method.
        let inner = match target.view() {
            ValueView::Scalar(inner) if matches!(inner.view(), ValueView::Seq(_)) => inner.clone(),
            _ => target.clone(),
        };
        let ValueView::Seq(body) = inner.view() else {
            return Ok(None);
        };
        let prefix_source = body.take_prefix_source();
        // A `Seq.new($iterator)` whose first element a boolification already
        // pulled keeps that element in its body, so it has no prefix source to
        // steal: top the body up to `n` and answer from it, rather than falling
        // through to the consuming path that drains the (possibly unbounded)
        // iterator.
        if prefix_source.is_none() && body.unpulled_iterator().is_some() {
            let body = Arc::clone(&body);
            body.extend_from_iterator(n, |iterator, count, out| {
                self.pull_iterator_prefix_into(iterator, count, out)
            })?;
            let items: Vec<Value> = body.iter().take(n).cloned().collect();
            return Ok(Some(Value::seq(items)));
        }
        let items = match prefix_source {
            Some(crate::value::PrefixSource::Pure(mut spec)) => {
                let mut items = Vec::new();
                spec.push_up_to(&mut items, n);
                items
            }
            Some(crate::value::PrefixSource::IoLines { handle, words }) => {
                let items = self.pull_io_lines_prefix_to_vec(&handle, words, n);
                // The Seq is consumed, so the private handle `IO::Path.lines` /
                // `.words` opened (#9257) can never be read again: close it
                // now rather than leak its fd. A user's own handle stays open.
                self.close_if_seq_private_handle(&handle);
                items?.0
            }
            // `.head(n)` is a lazy Seq over the iterator: rakudo pulls nothing
            // until the result is consumed (BinaryHeap `extract(n)`).
            Some(crate::value::PrefixSource::Iterator(iterator))
                if method == "head" && args.len() == 1 =>
            {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("head_src".to_string(), iterator);
                attrs.insert(
                    "head_left".to_string(),
                    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                        Value::int(n as i64),
                    ))),
                );
                let head = Value::make_instance(Symbol::intern("HeadIterator"), attrs);
                return Ok(Some(Value::seq_deferred(
                    crate::value::SeqSource::Iterator(head),
                )));
            }
            Some(crate::value::PrefixSource::Iterator(iterator)) => {
                self.pull_iterator_prefix_to_vec(&iterator, n)?
            }
            // A not-yet-run `.map`/`.grep`: the callback runs over only the
            // source elements the prefix needs (#9158).
            Some(crate::value::PrefixSource::MapGrep(mut source)) => {
                let (mut items, _) = self.pull_map_grep_prefix(&mut source, n)?;
                items.truncate(n);
                items
            }
            // A plain gather runs its body only to the `n`-th `take`.
            Some(crate::value::PrefixSource::Gather(list)) => self.pull_gather_prefix(&list, n)?,
            // A cached gather (`.cache`, a subscript read) is re-readable:
            // pull only the prefix into its body and leave it in place, so
            // `$g.cache.head(3)` answers on an infinite gather.
            None if body.is_gather_source() => {
                let body = Arc::clone(&body);
                self.reify_seq_body_prefix(&body, n)?;
                body.iter().take(n).cloned().collect()
            }
            // A cached `.map`/`.grep` (`.cache`, `.List`, `@$s`, `@.meth`)
            // is a re-readable List over the same pipeline: run the
            // callback only up to the `n`-th result and keep the rest of
            // the source for later reads, as rakudo's lazily reified List
            // does (`@.sources.head` stops at the first match, #17773).
            None if body.is_map_grep_source()
                && (body.is_cached() || body.view() != crate::value::SeqView::Seq) =>
            {
                self.reify_map_grep_prefix(&inner, n)?;
                body.iter().take(n).cloned().collect()
            }
            None => return Ok(None),
        };
        Ok(Some(Value::seq(items)))
    }

    /// Whether `result` is the lazy Seq `take_seq_prefix` answers
    /// `.head(n)` with on a `Seq.new($iterator)`: it is the method's final
    /// answer, so the caller must not dispatch `head` on it a second time.
    // Cost: O(1).
    pub(crate) fn is_lazy_head_result(result: &Value, method: &str, args: &[Value]) -> bool {
        if method != "head" || args.len() != 1 {
            return false;
        }
        let ValueView::Seq(body) = result.view() else {
            return false;
        };
        matches!(
            body.unpulled_iterator().as_ref().map(Value::view),
            Some(ValueView::Instance { class_name, .. }) if class_name == crate::sym!("HeadIterator")
        )
    }

    pub(super) fn gather_head_bound(method: &str, args: &[Value]) -> Option<usize> {
        if method != "head" {
            return None;
        }
        match args {
            [] => Some(1),
            [v] => match v.view() {
                ValueView::Int(n) => Some(n.max(0) as usize),
                ValueView::Num(f) => Some((f as i64).max(0) as usize),
                _ => None,
            },
            _ => None,
        }
    }

    /// A gather body runs in the dynamic scope of whoever pulls it, not of
    /// whoever created it: the dynamic variables (`$*DB`) the pulling frame
    /// sees replace the captured ones in the body's env (#15112).
    // Cost: O(1) while no env tier holds a dynamic variable; otherwise O(e), e = entries in the
    // pulling frame's env tiers (a key scan, no value copies).
    pub(crate) fn inherit_puller_dynamics(&mut self, puller: &crate::env::Env) {
        if !crate::symbol::dynamic_tier_key_seen() {
            return;
        }
        for (key, value) in puller.tier_dynamic_entries() {
            self.env_mut().insert_sym(key, value);
        }
    }

    /// Force a LazyList by running its compiled bytecode in the Interpreter.
    /// Falls back to interpreter if no compiled code is available.
    pub(crate) fn force_lazy_list_vm(
        &mut self,
        list: &LazyList,
    ) -> Result<Vec<Value>, RuntimeError> {
        // GC safepoint (§9.2a `lazy_force`): the strict-force entry boundary.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::LazyForce, 0);
        let caller_code = self.current_code;
        // The body runs under its OWN readonly context, not the consumer
        // frame's (see take_readonly_state).
        let saved_readonly = self.take_readonly_state();
        // A `samewith` in the body means the routine the gather was WRITTEN in,
        // not whichever routine is forcing it now — re-push the context the
        // gather captured at creation.
        let pushed_samewith = self.push_captured_samewith_context(&list.env);
        // Private compunit routines are resolved from the executing unit, not
        // the consuming caller's unit.
        let saved_unit = list
            .env
            .get("__mutsu_gather_unit")
            .and_then(|value| match value.view() {
                ValueView::Str(unit) => Some(std::mem::replace(
                    &mut self.current_unit,
                    crate::symbol::Symbol::intern(unit.as_str()),
                )),
                _ => None,
            });
        // A bare (unqualified) call in the body resolves against
        // `current_package` at run time — restore it to the package the
        // gather was WRITTEN in, not the consuming caller's (see
        // `exec_make_gather_op`'s capture).
        let gather_scope = self.enter_gather_scope(list);
        // A lazy gather body runs in its own captured env, not the forcing
        // frame's, so it blocks the inline CATCH chain (ADR-0072).
        // The body runs inside the list's iteration, which is a method call
        // however late it is forced: a `{*}` in it is `Nil` (#10746).
        let mut r = self.with_catch_marker(|this| {
            this.in_method_call(|this| this.force_lazy_list_vm_inner(list))
        });
        self.leave_gather_scope(gather_scope);
        if let Some(unit) = saved_unit {
            self.current_unit = unit;
        }
        // A `return` inside the gather body (`gather { ...; return }`) is
        // lexically inside whatever routine WROTE the gather, and its target
        // must be resolved from THAT env — not left untargeted — the exact
        // same rule `call_compiled_closure_with_topic` applies to an
        // ordinary non-routine closure's own captured `return`
        // (`vm_closure_dispatch.rs`). Without this, forcing a gather whose
        // routine has already exited produced an UNTARGETED `CX::Return`,
        // which the first enclosing routine call frame unconditionally
        // "catches" as if it were ITS OWN return (raku: the return targets
        // the routine that wrote the gather, not whoever is forcing it) —
        // silently truncating that caller instead of surfacing
        // `X::ControlFlow::Return` to the nearest real `CATCH`.
        if let Err(e) = &mut r
            && e.is_return()
            && e.return_target_callable_id().is_none()
            && let Some(id) = crate::runtime::return_target::return_target_in_env(&list.env)
        {
            e.set_return_target_callable_id(Some(id));
        }
        self.pop_captured_samewith_context(pushed_samewith);
        self.restore_readonly_state(saved_readonly);
        self.reconcile_caller_after_lazy_force(caller_code);
        // A full force read the source to its end (#17908).
        if r.is_ok() {
            list.mark_exhausted();
        }
        // An array-context lazy list IS the array's element store: a Nil the
        // pipe produced resets its fresh element container to Any, like any
        // other store into an untyped array element (ADR-0049 slice 3:
        // `decay_nil_vec_elements`, sharing the same store-time decay
        // authority as every other construction/assignment site instead of
        // hardcoding `Any` here independently).
        // ...and, by the same token, it itemizes each element it hands out
        // (ADR-0040 slices 1-2): the lazy source is the only construction path
        // whose elements never pass a store-side hook, because the assignment
        // stored ONE lazy value and the elements first exist here.
        if list.in_array_context() {
            return match r {
                Ok(items) => Ok(Self::itemize_lazy_array_elements(
                    self.decay_nil_vec_elements(items),
                )),
                err => err,
            };
        }
        r
    }

    /// The element-store itemization (ADR-0040) for the elements an
    /// ARRAY-CONTEXT lazy list hands out.
    ///
    /// A real `Array` stores every element in a container, which is why
    /// `my @a = 1, (2, 3); @a[1].raku` is `$(2, 3)`. A lazy source assigned to
    /// an `@` variable (`my @a = lazy gather {...}`) reaches none of the
    /// store-side hooks -- the assignment stored a single `LazyList`, and the
    /// elements are first materialized by the force -- so the itemization has
    /// to happen here instead. `array_context` is what makes this sound: the
    /// SAME `LazyList` shape backs a bare lazy `Seq`, whose elements are
    /// values and must stay bare (`my $s = lazy gather {...}; $s[1].raku` is
    /// `(2, 3)`).
    ///
    /// Pre-scanned with `needs_element_itemization` so the overwhelmingly
    /// common case -- a flat sequence of scalars -- keeps the vector it was
    /// handed, with no rebuild (ADR-0040 §5.2).
    pub(super) fn itemize_lazy_array_elements(items: Vec<Value>) -> Vec<Value> {
        if !items.iter().any(Value::needs_element_itemization) {
            return items;
        }
        items
            .into_iter()
            .map(Value::itemize_for_element_store)
            .collect()
    }

    fn force_lazy_list_vm_inner(&mut self, list: &LazyList) -> Result<Vec<Value>, RuntimeError> {
        // A lazy `WALK(method)()` list is finite (one element per MRO-level
        // candidate): force them all by invoking every remaining candidate.
        if let Some(ref wp) = list.walk_pending {
            let total = wp.lock().unwrap().targets.len();
            return self.force_walk_pending(list, total);
        }
        // A triangle reduce scans its strictly forced source; an infinite
        // source answers X::Cannot::Lazy rather than a capped prefix (#10861).
        if let Some(forced) = self.strict_force_scan(list) {
            return forced;
        }

        // A lazy map/grep pipeline is rooted at an infinite source. It can still
        // be forced when the callback runs `last` (which ends the sequence) —
        // e.g. `(^Inf).grep({ last if $_ > 5; True }).eager`. So attempt a
        // bounded force: if the pipe terminates within the cap (via `last` or a
        // finite source), return it; otherwise it is genuinely infinite and we
        // throw X::Cannot::Lazy, matching raku. Methods that know their own name
        // (e.g. `.elems`/`.sort`) raise a more specific message at the dispatch
        // site before reaching here.
        if list.lazy_pipe.is_some() {
            // A pipe over a provably finite source runs to its end, however
            // long; only a possibly-infinite one gets the bounded attempt.
            const EAGER_FORCE_CAP: usize = 1_000_000;
            let cap = if list.pipe_bottoms_out_finite() {
                usize::MAX
            } else {
                EAGER_FORCE_CAP
            };
            let forced = self.force_lazy_pipe(list, cap)?;
            let done = list
                .lazy_pipe
                .as_ref()
                .map(|p| p.lock().unwrap().done)
                .unwrap_or(true);
            if done {
                return Ok(forced);
            }
            return Err(RuntimeError::typed_msg(
                "X::Cannot::Lazy",
                "Cannot coerce an infinite lazy list to a strict list",
            ));
        }

        // Every sequence-spec lazy list (arithmetic/geometric `...`, `.roll(*)`,
        // an unbounded `.succ` Range) is infinite: none of the specs has an
        // endpoint. A strict force therefore cannot complete, and returning a
        // bounded prefix as the whole list is a wrong answer (#10846). Throw
        // X::Cannot::Lazy, the same verdict a strict force of an infinite
        // map/grep pipe reaches above. Lazy *read* paths (index, head, first,
        // map/grep pipes, `@`-array element reify) use `force_lazy_list_vm_n`
        // / pull and stay bounded.
        if list.sequence_spec.is_some() {
            return Err(RuntimeError::typed_msg(
                "X::Cannot::Lazy",
                "Cannot coerce an infinite lazy list to a strict list",
            ));
        }

        // A lazy `IO::CatHandle.lines` / `.handles` list is finite (it reads to
        // the end of the cat's handles): force it fully by pulling until the cat
        // is exhausted.
        if list.cat_pull.is_some() {
            return self.force_cat_pull(list, usize::MAX);
        }

        // A closure sequence with a concrete endpoint is finite, even though
        // we deferred its tail to avoid speculating about recurrence.  Strict
        // consumers must drive it to that endpoint; unbounded closure
        // sequences are rejected by their callers before reaching this path.
        if list
            .closure_seq
            .as_ref()
            .is_some_and(|state| state.lock().unwrap().endpoint.is_some())
        {
            return self.extend_closure_sequence(list, usize::MAX);
        }
        // An endpoint-less closure sequence is complete only once its
        // generator ends it; its cache is otherwise just the prefix generated
        // so far, never the whole list (#10861).
        if let Some(forced) = self.strict_force_unbounded_closure_seq(list) {
            return forced;
        }

        // A prior BOUNDED pull (`force_lazy_list_vm_n`, e.g. a single-element
        // index read) can leave the gather coroutine suspended mid-body, with
        // the cache holding only a prefix. The bounded/resumable pull path
        // already knows how to resume from that suspended state; delegate to
        // it (with an effectively unbounded `needed`) instead of treating the
        // partial cache as complete, or restarting the body from `ip = 0`
        // below and losing every element already taken past it (#8512).
        if let Some(ref coro_mutex) = list.coroutine {
            let pending = {
                let coro = coro_mutex.lock().unwrap();
                !coro.finished && (coro.ip > 0 || coro.started)
            };
            if pending {
                return self.force_lazy_list_vm_n_inner(list, usize::MAX);
            }
        }

        // A full force from inside this gather's own running body.
        if let Some(prefix) = self.reentrant_gather_pull(list, usize::MAX) {
            return prefix;
        }

        // Check cache first
        if let Some(cached) = list.cache.lock().unwrap().clone() {
            return Ok(cached);
        }

        // If no compiled code, fall back to interpreter
        let (cc, fns) = match (&list.compiled_code, &list.compiled_fns) {
            (Some(cc), Some(fns)) => (cc.clone(), fns.clone()),
            _ => return self.force_lazy_list_bridge(list),
        };

        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // this inline exec is another call boundary that runs a callee's
        // compiled body without going through `vm_run_loop.rs`'s nested-run
        // save/restore -- isolate the "mark context" one-shot flag family so
        // a caller's pending `:=` mark (e.g. `@x := $lazy-list.eager`) does
        // not leak into the gather body's own vardecl/store opcodes.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        // Save current Interpreter state. Locals are kept coherent with env by
        // write-through (`flush_local_to_env`), so no explicit flush is needed
        // here; we restore locals directly on return.
        // The puller's env is restored exactly as it was (plus the body's
        // merged-back writes), so it is saved as its chain -- an `Arc` clone --
        // not flattened: `clone_env` collapsed a scoped chain into one fresh
        // map, which then became the puller's env. Every pull copied the whole
        // program/module scope and left every per-tier memo (the closure
        // capture's `Tier::capture_sys`) cold, so a closure made after a pull
        // rebuilt it over every name in scope (#19352).
        crate::vm::vm_stats::record_clone_env();
        let saved_env = self.env().clone();
        let saved_locals_base = self.locals.push_frame(0);
        let saved_stack = std::mem::take(&mut self.stack);
        // `LazyList` has no upvalue array of its own (its captures live in
        // `list.env`, installed as the scoped env below) -- this inline exec
        // bypasses closure dispatch, so without resetting `self.upvalues` a
        // `GetUpvalue` in the gather body would index whatever array the
        // ENCLOSING frame installed, silently reading an unrelated capture
        // on an index collision. Empty is always safe here: `exec_get_upvalue_op`
        // falls back to a by-name env read on any out-of-range index, which is
        // correct since the gather body's captures are reachable through the
        // scoped env installed just below. See
        // todo/tickets/inline-closure-exec-sites-skip-upvalue-array-install.md.
        let saved_upvalues = std::mem::take(&mut self.upvalues);

        // Each `gather` expression evaluation creates a fresh block clone, so
        // its `state` variables need the coroutine's per-instance scope even
        // when a finite gather is forced to completion in this strict path.
        // The bounded pull/resume sibling installs the same scope around every
        // coroutine run; without it, strict `my @a = gather { state ... }`
        // forces use the raw, compile-position-only key and sibling gathers
        // share a state cell.
        let saved_state_scope = self.lexicals.state_scope_id.get();
        let gather_scope_id = list
            .coroutine
            .as_ref()
            .map(|m| m.lock().unwrap().state_scope_id)
            .unwrap_or(0);
        if gather_scope_id != 0 {
            self.lexicals
                .state_scope_id
                .set(Some(crate::state_scope::StateScopeId::Block(
                    gather_scope_id,
                )));
        }

        // Set up the lazy list's environment as a scoped overlay's parent: the
        // gather body reads its captured lexicals through to `list.env` and its
        // own writes land in a fresh born-owned overlay (no fork of `list.env`).
        // The merge below iterates the overlay (overlay-only) = the body's writes.
        // See docs/vm-dual-store.md (Slice 6).
        let puller = self.env().clone();
        *self.env_mut() = crate::env::Env::scoped_child(list.env.flattened());
        self.inherit_puller_dynamics(&puller);

        // Push gather items collector
        let saved_gather_len = self.gather_items_len();
        self.push_gather_items(Vec::new());
        self.push_gather_take_limit(None);
        Self::set_gather_running_collector(list, Some(saved_gather_len));

        // Initialize locals for the compiled code
        self.locals.refill_slots(cc.locals.len());
        for (i, name) in cc.locals.iter().enumerate() {
            if let Some(val) = self.env().get(name) {
                self.locals[i] = val.clone();
            }
        }
        self.stack = Vec::new();

        // Run the compiled code using the lazy list's own compiled_fns.
        // Outer scope subs are available via the env as Sub values.
        let run_fns = fns.as_ref();

        let gather_scope = self.enter_gather_defining_unit(list);
        let mut ip = 0;
        let mut run_result = Ok(());
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cc);
        while ip < cc.ops.len() {
            match self.exec_one_backedge_polled(&cc, &mut ip, run_fns, polls) {
                Ok(()) => {}
                Err(e) if e.is_warn() => {
                    if !self.warning_suppressed() {
                        self.write_warn_to_stderr(&e.message);
                    }
                    if let Some(v) = e.return_value {
                        self.stack.push(v);
                    }
                    ip += 1;
                    continue;
                }
                Err(e) => {
                    run_result = Err(e);
                    break;
                }
            }
            if self.is_halted() {
                break;
            }
        }

        self.leave_gather_defining_unit(gather_scope);
        // Collect gather items
        let items = self.pop_gather_items().unwrap_or_default();
        self.pop_gather_take_limit();
        Self::set_gather_running_collector(list, None);

        // Clean up extra gather items if needed
        while self.gather_items_len() > saved_gather_len {
            self.pop_gather_items();
            self.pop_gather_take_limit();
        }

        // Sync locals back to env before reading the result environment.
        // During Interpreter execution, variable assignments go to self.locals, not
        // to the interpreter env. We must flush them so the merge logic below
        // can see the changes made by the gather body.
        for (i, name) in cc.locals.iter().enumerate() {
            {
                let __v = self.locals[i].clone();
                self.env_mut().insert(name.clone(), __v);
            }
        }

        // Restore the outer environment, selectively merging changes from
        // the gather body. Only propagate variables that:
        // 1. Existed in the outer scope, AND
        // 2. Were actually modified during gather body execution
        //    (i.e., their value changed from the gather body's initial env).
        // This prevents nested gather closures from corrupting each other's
        // captured variables (e.g., `$n` in nested grep-div calls), while
        // still propagating genuine side effects (e.g., `$x += 1`).
        let gather_result_env = self.env().clone();
        let mut merged_env = saved_env.clone();
        // The body's OWN declarations (`my`, `for`-loop params) never merge
        // back: a body loop var shadowing a same-named consumer lexical would
        // otherwise clobber it (see CompiledCode::self_declared_names).
        let body_declared = cc.self_declared_names();
        // The body's writes are all in the env's own overlay: a layered capture
        // (`Env::layered_capture`) keeps its shared system-name layers in a
        // fallback no write reaches, so walking those too would only compare
        // every unchanged system name in scope on every force (#9170).
        for (k, v) in gather_result_env.overlay_iter() {
            if !saved_env.contains_key_sym(*k) {
                continue;
            }
            if body_declared.contains(k) {
                continue;
            }
            if let Some(initial) = list.env.get_sym(*k) {
                // Variable existed in both outer and gather env.
                // Only propagate if the value actually changed during execution.
                // Compare string representations as a proxy for value equality,
                // except a newly-promoted scalar cell: it deliberately has the
                // same visible value as its source while changing the storage
                // identity (`take-rw $x` must not lose that cell on gather exit).
                // A name the body never rebound (the same heap allocation)
                // stringifies the same: skip rendering a large captured
                // Hash/Array on every force.
                if (!v.same_binding(initial) && v.to_string_value() != initial.to_string_value())
                    || (v.is_container_ref() && !initial.is_container_ref())
                {
                    merged_env.insert_sym(*k, v.clone());
                }
            } else {
                // Variable existed in outer scope but not in gather's initial env;
                // always propagate changes.
                merged_env.insert_sym(*k, v.clone());
            }
        }
        *self.env_mut() = merged_env;
        // Precise (env_dirty-independent) writeback: record the gather body's
        // captured-outer writes so `apply_pending_rw_writeback` (called from
        // `reconcile_caller_after_lazy_force`) drains them into the caller's local
        // slots, exactly like a `map`/`grep` callback. Without this the gather
        // case relied solely on the blanket `env_dirty` reconcile (the surface
        // docs/captured-outer-cell-sharing.md is retiring).
        self.record_eager_block_free_var_writeback(cc.as_ref(), &[]);

        // Restore Interpreter state
        self.lexicals.state_scope_id.set(saved_state_scope);
        self.locals.pop_frame(saved_locals_base);
        self.stack = saved_stack;
        self.upvalues = saved_upvalues;

        // Check for errors
        run_result?;

        // Cache the result
        *list.cache.lock().unwrap() = Some(items.clone());
        Ok(items)
    }

    /// Force a gather-based LazyList to produce at least `needed` elements
    /// and answer the first `needed` (fewer when it runs out). See
    /// [`Self::force_lazy_list_vm_window`].
    // Cost: O(needed) for the copy, plus whatever producing the missing
    // elements costs.
    pub(crate) fn force_lazy_list_vm_n(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.force_lazy_list_vm_window(list, 0, needed)
    }

    /// Elements a single integer index `i` needs: `i + 1`, or none for a
    /// negative index, which the subscript refuses ("Index out of range")
    /// without reading any element.
    // Cost: O(1).
    fn index_leaf_needed(i: i64) -> usize {
        usize::try_from(i).map_or(0, |i| i.saturating_add(1))
    }

    /// Number of leading elements a list-shaped subscript needs: largest
    /// non-negative index + 1, looking through nested lists and finite
    /// integer ranges. `None` when any leaf has no known finite bound.
    // Cost: O(n), n = total leaves of the (nested) index list.
    pub(super) fn index_list_needed(index: &Value) -> Option<usize> {
        match index.view() {
            ValueView::Int(i) => Some(Self::index_leaf_needed(i)),
            // A positional subscript truncates a numeric index toward zero
            // (`@a[1.5]` is `@a[1]`), so a Rat/FatRat/Num has the bound of its
            // integer part. Treating it as unbounded would force an infinite
            // lazy array whole (Math::Sequences' A002083 reads
            // `@A002083[($n - 1) / 2 - 1]` inside its own generator, #20142).
            ValueView::Rat(n, d) if d != 0 => n.checked_div(d).map(Self::index_leaf_needed),
            ValueView::FatRat(n, d) if d != 0 => n.checked_div(d).map(Self::index_leaf_needed),
            ValueView::Num(f) if f.is_finite() => Some(Self::index_leaf_needed(f.trunc() as i64)),
            ValueView::Range(_, end) if end >= 0 => Some((end as usize).saturating_add(1)),
            ValueView::RangeExcl(_, end) if end > 0 => Some(end as usize),
            _ => {
                let items = index.as_list_items()?;
                let mut max = 0usize;
                for item in items.iter() {
                    max = max.max(Self::index_list_needed(item)?);
                }
                Some(max)
            }
        }
    }

    /// Force a `LazyList` to produce enough elements to answer a single
    /// positional-style index read, computing the minimal bound from the
    /// index shape instead of forcing the whole (possibly infinite)
    /// sequence. Shared by the `$l[$i]` subscript read
    /// (`exec_index_op_with_positional`, `vm_var_index_ops.rs`) and the
    /// explicit `.AT-POS($i)` / `.EXISTS-POS($i)` method-call dispatch
    /// (`runtime/methods_call_dispatch.rs`) — `[$i]` compiles down to the
    /// same `postcircumfix:<[ ]>` protocol `AT-POS` implements
    /// (`Language/subscripts.rakudoc`), so both syntaxes must pull the same
    /// amount.
    pub(crate) fn force_lazy_list_for_index(
        &mut self,
        list: &LazyList,
        index: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        if list.scan_spec.is_some() {
            // Scan-based lazy list: compute only as many elements as needed
            let needed = match index.view() {
                ValueView::Int(i) if i >= 0 => Some((i as usize).saturating_add(1)),
                // `AT-POS` numifies a positional index before reading it. An
                // integral Rat therefore has the same finite bound as its Int
                // counterpart; treating it as unknown would force an infinite
                // lazy source to completion (Math::SpecialFunctions' Bernoulli
                // sequence exposed this through `($n + 2) / 2`).
                ValueView::Rat(n, d) if d != 0 => n
                    .checked_div(d)
                    .filter(|i| *i >= 0)
                    .map(|i| (i as usize).saturating_add(1)),
                ValueView::FatRat(n, d) if d != 0 => n
                    .checked_div(d)
                    .filter(|i| *i >= 0)
                    .map(|i| (i as usize).saturating_add(1)),
                ValueView::Range(_, end) if end >= 0 => Some((end as usize).saturating_add(1)),
                ValueView::RangeExcl(_, end) if end > 0 => Some(end as usize),
                _ => None,
            };
            match needed {
                Some(n) => self.force_scan_lazy_list(list, n),
                None => self.force_lazy_list_vm(list),
            }
        } else if list.coroutine.is_some()
            || list.lazy_pipe.is_some()
            || list.sequence_spec.is_some()
            || list.closure_seq.is_some()
            || list.cat_pull.is_some()
        {
            // Gather-based lazy list / lazy map-grep pipeline / infinite
            // arithmetic-or-closure sequence: force only as many elements as
            // needed via bounded incremental pull.
            match index.view() {
                ValueView::Int(i) if i >= 0 => {
                    self.force_lazy_list_vm_n(list, (i as usize).saturating_add(1))
                }
                // Positional indexing truncates numeric indices toward zero,
                // just as the ordinary Array/Seq paths do. Keep this read
                // bounded when the numeric value is an exact Rat/FatRat rather
                // than falling through to an unbounded full force.
                ValueView::Rat(n, d) if d != 0 => {
                    match n.checked_div(d).filter(|i| *i >= 0).map(|i| i as usize) {
                        Some(i) => self.force_lazy_list_vm_n(list, i.saturating_add(1)),
                        None => self.force_lazy_list_vm(list),
                    }
                }
                ValueView::FatRat(n, d) if d != 0 => {
                    match n.checked_div(d).filter(|i| *i >= 0).map(|i| i as usize) {
                        Some(i) => self.force_lazy_list_vm_n(list, i.saturating_add(1)),
                        None => self.force_lazy_list_vm(list),
                    }
                }
                ValueView::Range(_, end) if end >= 0 => {
                    self.force_lazy_list_vm_n(list, (end as usize).saturating_add(1))
                }
                ValueView::RangeExcl(_, end) if end > 0 => {
                    self.force_lazy_list_vm_n(list, end as usize)
                }
                // A list of non-negative integer indices (`$s[2, 3]`), possibly
                // nesting ranges / sublists (`$s[^2, 20]`): force only up to
                // the largest index + 1, keeping the tail lazy so later pulls
                // still see mid-iteration changes.
                _ if index.as_list_items().is_some_and(|items| !items.is_empty())
                    && Self::index_list_needed(index).is_some() =>
                {
                    let needed = Self::index_list_needed(index).unwrap_or(0);
                    self.force_lazy_list_vm_n(list, needed)
                }
                _ => self.force_lazy_list_vm(list),
            }
        } else {
            self.force_lazy_list_vm(list)
        }
    }

    /// Reconcile the caller frame's local slots after a lazy force, so a
    /// captured-outer lexical mutated at reify time (e.g. `map({$c++})`,
    /// `gather`) is visible in the caller's slots even when the blanket reverse
    /// pull (`sync_locals_from_env`) is disabled (Slice F campaign). Two reify
    /// shapes record their writes differently and both must be drained here —
    /// the force machinery is the effective "call site" for the callbacks it
    /// runs, but unlike a real call op it never drains them:
    ///
    /// - a `map`/`grep` callback runs via `call_compiled_closure`, which logs
    ///   the changed caller free-vars into `pending_rw_writeback_sources`
    ///   (drained by `apply_pending_rw_writeback`, as every call op does);
    /// - a `gather` body merges its env changes and sets `env_dirty`, mirrored
    ///   by `reconcile_locals_from_env_at_site` (the #3331 helper).
    ///
    /// Both are byte-identical to the work reverse-sync ON would do (the call-op
    /// drain + the barrier pull), so ON behavior is unchanged.
    ///
    /// Also used by op handlers that run user code without a `code` parameter in
    /// hand (`say`/`note`, which dispatch a `.gist`/`.Str` closure that can
    /// mutate a captured-outer lexical): they capture `self.current_code` before
    /// the dispatch and pass it here afterwards. `caller_code` is the address of
    /// the caller frame's `CompiledCode`, captured before the inner `exec_one`
    /// runs clobbered `current_code`.
    pub(super) fn reconcile_caller_after_lazy_force(&mut self, caller_code: usize) {
        // The force body's own `exec_one` runs reset `current_code` to the lazy
        // body; restore it to the caller so a subsequent force in the same op
        // handler reconciles the right frame.
        self.current_code = caller_code;
        if caller_code == 0 {
            return;
        }
        if !self.pending_rw_writeback_sources.is_empty() {
            // SAFETY: `caller_code` is the address of the `CompiledCode` of the
            // bytecode frame that invoked this force. That frame is an ancestor
            // on the call stack (the op handler driving the force) and is alive
            // for the whole synchronous duration of the force, so the pointer is
            // valid here.
            let code = unsafe { &*(caller_code as *const CompiledCode) };
            self.apply_pending_rw_writeback(code);
        }
    }

    /// Reconcile after an *internal redispatch* (a user coercion/render method run
    /// mid-opcode without a surrounding CallMethod op: `+$obj`/`~$obj`/`if $obj`,
    /// string interpolation, `put`/`print`, …). Like
    /// [`Self::reconcile_caller_after_lazy_force`] it drains the captured-outer
    /// writeback into the caller frame's local slots, BUT it **retains** any
    /// `pending_rw_writeback_sources` entry whose name is not a slot of
    /// `caller_code` instead of dropping it.
    ///
    /// The retain matters because an internal redispatch can fire *inside another
    /// method body that has not yet returned* — e.g. a `submethod BUILD`'s
    /// `$gather ~= "($a)"` interpolation runs while a *sibling* `BUILD`'s
    /// captured-outer write (`$parent-counter++`) is still sitting in
    /// `pending_rw_writeback_sources`, queued for the outer `.new` call site to
    /// drain. The drop-on-miss `apply_pending_rw_writeback` would consume and
    /// discard that sibling write here (its slot lives in the outer frame, not the
    /// BUILD frame), so the outer `.new` drain finds nothing and the caller's slot
    /// stays stale. Retaining the miss leaves it for the frame that actually owns
    /// the slot.
    pub(crate) fn reconcile_caller_after_internal_dispatch(&mut self, caller_code: usize) {
        self.current_code = caller_code;
        if caller_code == 0 {
            return;
        }
        // SAFETY: see `reconcile_caller_after_lazy_force` — `caller_code` is the
        // live ancestor frame's `CompiledCode` address.
        let code = unsafe { &*(caller_code as *const CompiledCode) };
        if !self.pending_rw_writeback_sources.is_empty() {
            let sources = std::mem::take(&mut self.pending_rw_writeback_sources);
            let mut retained = Vec::new();
            for source in sources {
                if let Some(slot) = self.find_local_slot(code, &source) {
                    if !matches!(self.locals[slot].view(), ValueView::HashEntryRef { .. })
                        && let Some(val) = self.env().get(&source).cloned()
                    {
                        self.locals[slot] = val;
                    }
                    // matched (slot in this frame) → applied, do not retain
                } else {
                    retained.push(source);
                }
            }
            self.pending_rw_writeback_sources = retained;
        }
        self.apply_pending_caller_var_writeback(code);
    }
}
