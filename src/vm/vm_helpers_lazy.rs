use super::*;
use crate::value::{ArrayKind, PullOut, SeqBody, SeqSource, SeqTaken, SeqView};
use std::sync::Arc;

/// Bound strict reads of pipes that may never finish.
pub(super) const EAGER_FORCE_CAP: usize = 1_000_000;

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
            // Cost: one callback call per element of the hyper sequence.
            SeqSource::HyperMapGrep(stage) => {
                out.produced = self.run_hyper_stage(stage)?;
                Ok(())
            }
            // Cost: runs the gather body to completion (ADR-11678).
            SeqSource::Gather(list) => {
                if let ValueView::LazyList(ll) = list.view() {
                    let whole = self.whole_stage_call(&ll).or_else(|| self.whole_rows(&ll));
                    let items = match whole {
                        Some(items) => items?,
                        None => {
                            self.async_state.next_gather_reads_values = out.reads_values;
                            let items = self.force_lazy_list_vm(&ll);
                            self.async_state.next_gather_reads_values = false;
                            items?
                        }
                    };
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
        // `Seq.from-loop`'s internal iterator has no `pull-one` method.
        if let ValueView::Instance { class_name, .. } = iterator.view()
            && class_name == crate::sym!("FromLoopIterator")
        {
            return self.pull_from_loop_iterator(iterator, limit, &mut out.produced);
        }
        // A lazy `Str.comb(Regex)` (#9929): resume the regex scan.
        if crate::runtime::comb_regex_lazy::is_regex_comb_iterator(iterator) {
            let items = self.pull_regex_comb(iterator, limit)?;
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
            let val =
                self.try_compiled_method_or_interpret(iterator.clone(), "pull-one", vec![])?;
            if val.is_iteration_end() {
                break;
            }
            out.produced.push(val);
            pulled += 1;
        }
        Ok(())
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
    /// only up to the element read), a `Seq.new($iterator)`, which pulls the
    /// iterator only that far, a not-yet-exhausted `IoLines` read, which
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
        if body.is_hyper_stage() {
            return self.pull_seq_body(body);
        }
        if body.is_map_grep_source() {
            let have = body.len();
            if have < needed {
                body.extend_map_grep_prefix(|source, out| {
                    self.pull_map_grep_prefix_into(source, needed - have, out)
                })?;
            }
            return Ok(());
        }
        // `Seq.new($iterator)`: the iterator may be endless, and keeps its own
        // position for the next read (#24074).
        if body.unpulled_iterator().is_some() {
            return body.extend_from_iterator(needed, |iterator, count, out| {
                self.pull_iterator_prefix_into(iterator, count, out)
            });
        }
        let private_io = body
            .peek_io_lines_parts()
            .is_some_and(|(handle, _, _)| self.is_seq_private_handle(&handle));
        if !body.has_prefix_source() || private_io {
            self.pull_seq_body(body)?;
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

    /// [`Self::reify_seq_body`] for a caller that reads the elements from
    /// `body` afterwards, or not at all: they are not copied out.
    // Cost: O(1) once pulled; otherwise the pull of the source.
    pub(crate) fn pull_seq_body(&mut self, body: &Arc<SeqBody>) -> Result<(), RuntimeError> {
        body.reify(|source, out| self.pull_seq_source_listing(source, out))
            .map(|_| ())
    }

    /// [`Self::pull_seq_body`] for a consumer that reads each element as it
    /// gets it: the elements are the values of the `Proxy` objects the source
    /// answered, each FETCHed before the source went on (#24237).
    // Cost: as `pull_seq_body`, plus the FETCHes.
    pub(crate) fn pull_seq_values(&mut self, body: &Arc<SeqBody>) -> Result<(), RuntimeError> {
        body.reify(|source, out| {
            out.reads_values = true;
            self.pull_seq_source_listing(source, out)
        })
        .map(|_| ())
    }

    /// Pull `body`, what `rhs` of an array or hash assignment holds. A List
    /// over a Seq (`.list`) is read whole before it is stored; the elements of
    /// a Seq are stored as they come.
    // Cost: as `pull_seq_values`.
    pub(crate) fn pull_stored_seq(
        &mut self,
        rhs: &Value,
        body: &Arc<SeqBody>,
    ) -> Result<(), RuntimeError> {
        if rhs.is_unread_list() {
            self.pull_seq_body(body)
        } else {
            self.pull_seq_values(body)
        }
    }

    /// Pull every List that reifies as it is read (`$seq.list`, #21063) in
    /// `value`, itself or nested in lists, so that a pure walk over it sees
    /// the elements. The Lists keep what they pulled.
    // Cost: O(1) for a non-list; otherwise O(n), n = nested elements, plus the
    // pull of each unread List.
    pub(crate) fn reify_unread_lists(&mut self, value: &Value) -> Result<(), RuntimeError> {
        self.reify_unread_lists_within(value, &mut Vec::new())
    }

    /// [`Self::reify_unread_lists`] below the lists in `open`, by the address
    /// of their elements: a list may hold itself.
    // Cost: as there, plus O(d) per list, d = its depth.
    fn reify_unread_lists_within(
        &mut self,
        value: &Value,
        open: &mut Vec<*const Value>,
    ) -> Result<(), RuntimeError> {
        if !value.holds_unread_list() {
            return Ok(());
        }
        let value = value.deref_container();
        let value = value.descalarize();
        if value.is_unread_list()
            && let ValueView::Seq(body) = value.view()
        {
            self.pull_seq_body(&body)?;
        }
        let items = value.as_list_items().unwrap_or_default();
        let address = items.as_ptr();
        if open.contains(&address) {
            return Ok(());
        }
        open.push(address);
        // A pull may run code that changes the list.
        let items = items.to_vec();
        for item in &items {
            self.reify_unread_lists_within(item, open)?;
        }
        open.pop();
        Ok(())
    }

    /// Pull the unread Seqs among the elements of a slice subscript
    /// (`%h{($s, 3)}`), which the slice reads through pure code.
    // Cost: O(1) for a single subscript, else O(i) tag probes, i = its
    // elements, plus the pulls.
    pub(super) fn pull_seqs_of_subscript(&mut self, index: &Value) -> Result<(), RuntimeError> {
        for item in index.as_list_items().into_iter().flatten() {
            if item.with_deref(Value::holds_seq_body) {
                self.pull_argument_seq(&item.deref_container(), true)?;
            }
        }
        Ok(())
    }

    /// `index` with every itemized Seq in it as the number of its elements,
    /// the one position it stands for (`@a[($s, 3)] = 7, 8`).
    // Cost: O(1) for a single subscript, else O(i) tag probes, i = its elements.
    pub(super) fn itemized_seqs_as_counts(index: Value) -> Value {
        let is_item = |item: &Value| item.with_deref(Value::is_item_seq);
        let Some(items) = index
            .as_list_items()
            .filter(|items| items.iter().any(is_item))
        else {
            return index;
        };
        let count = |item: &Value| match item.deref_container().view() {
            ValueView::Seq(body) if body.view().is_item() => Value::int(body.len() as i64),
            _ => item.clone(),
        };
        Value::array(items.iter().map(count).collect())
    }

    /// A subscript held in a `$` container is ONE index or key, never a slice.
    /// An itemized `Seq`-backed value says so on its handle (`SeqView`), which
    /// the subscript code does not look at: answer the itemized List it stands
    /// for, the shape that code does recognize. Anything else passes through.
    // Cost: O(1) unless `index` is an itemized Seq handle; then O(n) plus the
    // pull of its source, n = elements.
    pub(crate) fn itemized_seq_subscript(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let body = match index.view() {
            ValueView::Seq(body) if matches!(body.view(), SeqView::ItemSeq | SeqView::ItemList) => {
                Arc::clone(&body)
            }
            ValueView::ContainerRef(_) => {
                let inner = index.deref_container();
                return if matches!(inner.view(), ValueView::Seq(_)) {
                    self.itemized_seq_subscript(inner)
                } else {
                    Ok(index)
                };
            }
            ValueView::Instance { .. } => return self.iterable_object_slice(index),
            _ => return Ok(index),
        };
        self.pull_seq_body(&body)?;
        let list = Value::array_arc(body.to_vec());
        // The same object under another representation: an object hash keys it
        // by `.WHICH`.
        list.which_id.adopt(body.which_identity());
        Ok(Value::array_with_kind(list, ArrayKind::ItemList))
    }

    /// A finite `Seq` that is a slice subscript, on top of the stack, as the
    /// List of what it gives (`%h{gather { ... }} = 1, 2`, `%h{@k.sort}`): the
    /// slice arms below match lists. An itemized one is a single subscript and
    /// a lazy one stops at the end of the array it indexes; both stay.
    /// An `Iterable` object that no `$` keeps is a slice too.
    // Cost: O(1) unless the top is such a Seq or object; then O(n), n = its elements,
    // plus running a deferred source.
    pub(crate) fn seq_subscript_on_top(&mut self) -> Result<(), RuntimeError> {
        if self.stack.last().is_some_and(Value::is_seq_value) {
            let index = self.stack.pop().unwrap_or(Value::NIL);
            let index = self.seq_subscript_as_list(index)?;
            self.stack.push(index);
        } else if self.stack.last().is_some_and(Value::is_iterable_instance) {
            let index = self.stack.pop().unwrap_or(Value::NIL);
            let index = self.iterable_object_slice(index)?;
            self.stack.push(index);
        }
        Ok(())
    }

    /// A Hash, Map or Slip written as an associative subscript, on top of the
    /// stack, as the List of its items: `%h{%k}` is a slice, one key a Pair.
    /// An itemized one is a single key and stays.
    // Cost: O(1) unless the top is one; then O(n), n = its items.
    pub(super) fn aggregate_key_on_top(&mut self) {
        let is_aggregate = self.stack.last().is_some_and(|index| match index.view() {
            ValueView::Slip(_) => !index.slip_is_itemized(),
            ValueView::Hash(_) => !index.hash_is_itemized(),
            _ => false,
        });
        if is_aggregate && let Some(index) = self.stack.pop() {
            self.stack
                .push(Value::array(crate::runtime::value_to_list(&index)));
        }
    }

    /// `index` as [`Self::seq_subscript_on_top`] leaves it.
    // Cost: as `seq_subscript_on_top`.
    fn seq_subscript_as_list(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let body = match index.view() {
            ValueView::Seq(body)
                if matches!(body.view(), SeqView::Seq | SeqView::List) && !body.is_lazy() =>
            {
                Arc::clone(&body)
            }
            _ => return Ok(index),
        };
        Ok(Value::array(self.reify_seq_body(&body)?))
    }

    /// `index` as the one index or key it names when it is an itemized list
    /// or Range (`%h<a>{$list}`): its element count under `[ ]`, itself under `{ }`,
    /// wrapped so that the slice arms, which match every `Array`, leave it
    /// alone. A list that is a slice passes through.
    // Cost: as `itemized_seq_subscript`.
    pub(crate) fn itemized_as_single_subscript(
        &mut self,
        index: Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        // The common subscript is no list, range, object or string.
        if matches!(index.view(), ValueView::Int(_)) {
            return Ok(index);
        }
        let mut index = self.itemized_seq_subscript(index)?;
        index = self.seq_subscript_as_list(index)?;
        index = crate::vm::vm_positional_index_key::slip_subscript(index);
        if is_positional {
            index = self.positional_index_to_store(index)?;
        } else if let Some(keys) = crate::vm::vm_object_key_subscript::range_as_key_list(&index) {
            index = keys;
        }
        Ok(match index.view() {
            ValueView::Array(items, kind) if kind.is_itemized() => {
                if is_positional {
                    Value::int(items.len() as i64)
                } else {
                    Value::scalar(index.clone())
                }
            }
            ValueView::Scalar(inner) if is_positional && inner.is_range() => {
                Self::itemized_range_index(inner)?
            }
            _ => index,
        })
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
    /// (#9930), and a hyper or race sequence gives its iterator (#24310). The method dispatch's own `"list"` arm cannot do this, since
    /// `@$s` reaches it under the same name and must keep re-reading a
    /// reified body; the compiler marks only the explicit call.
    // Cost: O(n) to move the n elements of a Seq into the replacement Seq, O(1) otherwise.
    pub(crate) fn exec_consume_reified_seq_op(&mut self) -> Result<(), RuntimeError> {
        let Some(top) = self.stack.pop() else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in ConsumeReifiedSeq",
            ));
        };
        // A hyper or race sequence gives its iterator; `@$s` caches it.
        let held = top.descalarize();
        let listed = if held.holds_seq_body() && !held.is_seq_value() {
            self.read_hyper_seq(held, crate::value::HyperRead::List)?;
            crate::runtime::methods_hyper_seq_rows::hyper_seq_as_list(held).unwrap_or(top)
        } else {
            self.consume_seq_as_list(top)?
        };
        self.stack.push(listed);
        Ok(())
    }

    /// The list a consumed `Seq` leaves: a lazy source goes on being pulled as
    /// the list is read. Any value but a `Seq` is answered as it is.
    // Cost: O(n) to move the n elements of a Seq into the replacement Seq, O(1) otherwise.
    pub(crate) fn consume_seq_as_list(&mut self, value: Value) -> Result<Value, RuntimeError> {
        use crate::value::SeqView;
        let body = match value.view() {
            ValueView::Seq(body) if matches!(body.view(), SeqView::Seq | SeqView::ItemSeq) => {
                Arc::clone(&body)
            }
            _ => return crate::value::lazy_iterator_use::own_lazy_seq(value),
        };
        // A plain gather becomes a List that keeps pulling its coroutine, and
        // a not-yet-run `.map`/`.grep` one that keeps pulling its source
        // (#21063).
        if let Some(view) = body
            .take_gather_as_list()
            .or_else(|| body.take_map_grep_as_list())
        {
            return Ok(Value::seq_body(view));
        }
        // A lazy iterator becomes a lazy stream over it (ADR-21132 D3): its
        // List keeps pulling as it is read.
        if let Some(stream) =
            crate::builtins::method_table::seq_touch::lazy_iterator_stream(self, &body)
        {
            return stream;
        }
        let (items, outcome) = self.take_seq_body(&body)?;
        Ok(if matches!(outcome, SeqTaken::Taken) {
            Value::seq(items)
        } else {
            value
        })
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
    /// those call sites use. A `MapGrep` source is always finite — its `items`
    /// were materialized at the `.map` call — so forcing it can never hang. A
    /// `Seq.new($iterator)` that is not lazy is read to its end too, as
    /// rakudo's reader of it does. Every other value, a lazy or streaming
    /// `SeqSource` included, is left alone.
    ///
    /// Reification is non-consuming and idempotent: the body keeps its
    /// identity and stays readable afterwards.
    pub(crate) fn reify_map_grep_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        // Tag-probed before `view()`: this guard sits on hot operand/argument
        // paths, and `view()` on a lazy `Match` materializes every capture
        // (ADR-0016 P5).
        if !value.holds_seq_body() {
            // `$seq but Role` reads the Seq below the mixin.
            return match value.is_mixin_value() {
                true => self.reify_mixed_in_seq(value),
                false => Ok(()),
            };
        }
        if let Some(body) = value.seq_body_of() {
            // An iterator that calls itself lazy may never end: left unread.
            self.resolve_seq_iterator_laziness(&body)?;
            if body.is_unread_whole() {
                self.pull_seq_body(&body)?;
            }
        }
        Ok(())
    }

    /// Run the not-yet-run `.map`/`.grep` or the plain gather that has a role
    /// or a value mixed in (`$seq but Role`), so that pure code sees its
    /// elements. A no-op for every other value; a lazy gather stays unread.
    // Cost: the Seq's pull; O(1) for every other value.
    fn reify_mixed_in_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        let ValueView::Mixin(inner, _) = value.view() else {
            return Ok(());
        };
        let inner = inner.deref_container().into_descalarized();
        if let Some(body) = inner.seq_body_of()
            && (body.is_map_grep_source() || body.is_gather_source())
            && !body.is_lazy()
        {
            self.pull_seq_body(&body)?;
        }
        Ok(())
    }

    /// [`Self::reify_map_grep_seq`] for a hyper or race sequence only: a `Seq`
    /// is left to the reader, which decides whether it consumes it.
    // Cost: as `reify_map_grep_seq`; O(1) for every other value.
    pub(crate) fn reify_hyper_stage(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if value
            .seq_body_of()
            .is_some_and(|body| body.is_hyper_stage())
        {
            self.reify_map_grep_seq(value)?;
        }
        Ok(())
    }

    /// Run the pending stage of a hyper or race sequence, also of one held in a
    /// `$`, before a call of `method` that reads its elements.
    // Cost: as `reify_hyper_stage`.
    pub(crate) fn run_hyper_stage_for(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Result<(), RuntimeError> {
        use crate::builtins::method_table::{hyper_seq_answers_as_itself, hyper_seq_declares};
        if let ValueView::Scalar(held) = target.view() {
            if held.holds_seq_body()
                && !hyper_seq_answers_as_itself(method)
                && !hyper_seq_declares(method)
            {
                self.reify_hyper_stage(held)?;
            }
        } else if target.holds_seq_body() && !hyper_seq_answers_as_itself(method) {
            self.reify_hyper_stage(target)?;
        }
        Ok(())
    }

    /// Run a not-yet-run `.map`/`.grep` an argument holds, and with `gather` a
    /// plain gather or an iterator that is not lazy, so that a callee's pure
    /// code sees its elements. The callee decides whether
    /// its read consumes the Seq ([`SeqBody::pull`]).
    // Cost: the Seq's pull; O(1) for every other value.
    pub(crate) fn pull_argument_seq(
        &mut self,
        value: &Value,
        gather: bool,
    ) -> Result<(), RuntimeError> {
        if !value.holds_seq_body() {
            return Ok(());
        }
        let Some(body) = value.seq_body_of() else {
            return Ok(());
        };
        if gather {
            self.resolve_seq_iterator_laziness(&body)?;
        }
        if body.is_map_grep_source()
            || (gather && (body.is_gather_source() || body.is_unread_whole()))
        {
            body.pull(|source, out| self.pull_seq_source_listing(source, out))?;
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
    // Inlined guard: every boolification asks, and anything but a Seq answers
    // with one tag probe instead of a call.
    #[inline]
    pub(crate) fn reify_map_grep_prefix(
        &mut self,
        value: &Value,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        if !value.holds_seq_body() {
            return Ok(());
        }
        self.reify_map_grep_prefix_seq(value, needed)
    }

    /// The first element of an unread Seq, which decides its truth. A hyper or
    /// race sequence is true whatever it holds, and stays unread. Rakudo's
    /// `Seq.Bool` caches the Seq, so a later read or a sink does not use it up.
    // Cost: as `reify_map_grep_prefix` for one element, plus two locks.
    #[inline]
    pub(crate) fn pull_for_truth(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if !value.holds_seq_body()
            || matches!(value.view(), ValueView::HyperSeq(_) | ValueView::RaceSeq(_))
        {
            return Ok(());
        }
        if let ValueView::Seq(body) = value.view()
            && !body.is_consumed()
        {
            body.mark_cache_requested();
        }
        self.reify_map_grep_prefix_seq(value, 1)
    }

    #[inline(never)]
    fn reify_map_grep_prefix_seq(
        &mut self,
        value: &Value,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        if let Some(body) = value.seq_body_of()
            && body.is_hyper_stage()
        {
            return self.pull_seq_body(&body);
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
        if let Some(body) = value.seq_body_of()
            && body.is_map_grep_or_stage()
        {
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
        self.reify_native_method_seq_args(target, method_sym, args)
    }

    /// [`Self::reify_map_grep_seq_args`] for a method that no user class
    /// declares. A constructor stores a named argument's Seq in a `$`
    /// attribute unread, as rakudo does (`E.new(v => @a.map(&f))` runs `f`
    /// when `.v` is read, #23266), and so do `Pair.new`, `%h.push` and the
    /// `push`/`unshift` of an array; every
    /// other method reads the elements through pure code.
    // Cost: O(1) for arguments that hold no Seq or lazy list, else as
    // `reify_map_grep_seq_args`, plus O(a * n) for a constructor, n = the
    // class's attributes.
    pub(crate) fn reify_native_method_seq_args(
        &mut self,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        let holds_seq = |arg: &Value| match arg.view() {
            ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => {
                v.with_deref(|inner| inner.holds_seq_body() || inner.is_lazy_list_value())
            }
            _ => arg.holds_seq_body() || arg.is_lazy_list_value(),
        };
        self.reify_text_args(target, args)?;
        if !args.iter().any(holds_seq) {
            return Ok(());
        }
        let method = method_sym.as_str();
        // An `Array` stores each argument of these as one element, unread; only
        // a lone `append`/`prepend` argument is flattened.
        let stores_whole = match method {
            "push" | "unshift" => true,
            "append" | "prepend" => args.len() > 1,
            _ => false,
        };
        // An array captured by a closure or held in an attribute arrives in its
        // cell.
        if stores_whole
            && target.with_deref(|inner| match inner.view() {
                ValueView::Array(..) => true,
                ValueView::Instance { attributes, .. } => {
                    crate::runtime::instance_backing::InstanceBacking::Array.is_in(&attributes)
                }
                _ => false,
            })
        {
            return Ok(());
        }
        match target.view() {
            ValueView::Package(name) if method == "new" && name == crate::sym!("Pair") => Ok(()),
            // `Seq.ACCEPTS($seq)` asks for the type only (#24280).
            ValueView::Package(_) if method == "ACCEPTS" => Ok(()),
            ValueView::Package(class_name) if matches!(method, "new" | "bless") => {
                self.reify_ctor_seq_args(class_name, args)
            }
            ValueView::ParametricRole { base_name, .. } if method == "new" => {
                self.reify_ctor_seq_args(base_name, args)
            }
            ValueView::Instance { class_name, .. }
                if matches!(method, "new" | "bless" | "clone") =>
            {
                self.reify_ctor_seq_args(class_name, args)
            }
            ValueView::Hash(_) if matches!(method, "push" | "unshift") => {
                // The value of a pushed Pair becomes one element.
                for arg in args.iter().filter(|arg| !arg.is_any_pair_value()) {
                    self.reify_map_grep_seq_args(std::slice::from_ref(arg))?;
                }
                Ok(())
            }
            _ => self.reify_map_grep_seq_args(args),
        }
    }

    /// Whether the function `name` leaves its Seq arguments unread: it hands
    /// them to another candidate, whose own call pulls the ones it reads, or
    /// it stores one in an attribute (`$o.x = @a.map(&f)`), whose store pulls
    /// what an `@` or `%` attribute reads.
    // Cost: O(1).
    pub(crate) fn leaves_seq_args_unread(name: &str) -> bool {
        matches!(name, "nextwith" | "callwith" | "samewith")
            || name == crate::lvalue_call::ASSIGN_METHOD
    }

    /// Whether `method` on `target` constructs an object that keeps a named
    /// argument's Seq unread; [`Self::reify_native_method_seq_args`] has pulled
    /// the ones its `@` and `%` attributes read.
    // Cost: O(1) expected (a cached plan).
    pub(crate) fn constructor_keeps_seqs(&mut self, target: &Value, method: &str) -> bool {
        let ValueView::Package(name) = target.view() else {
            return false;
        };
        match method {
            "new" if name == crate::sym!("Pair") => true,
            "new" | "bless" => {
                self.types.registry().roles.contains_key(name.as_str())
                    || self.native_ctor_plan(name).attrs_fully_known
            }
            _ => false,
        }
    }

    /// Pull the Seq arguments that constructing (or cloning) a `class_name`
    /// reads: those an `@` or `%` attribute is filled from. A class with a
    /// built-in base may read any of them.
    // Cost: O(a * n), a = arguments, n = the class's attributes, plus the
    // pulls; as `reify_map_grep_seq_args` for a built-in base.
    pub(crate) fn reify_ctor_seq_args(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        let reads = |attrs: &[crate::runtime::ClassAttributeDef]| {
            attrs
                .iter()
                .filter(|attr| attr.sigil != '$')
                .map(|attr| attr.name.clone())
                .collect::<Vec<_>>()
        };
        // `R.new` / `R[Int].new` constructs the role's pun.
        let bare = class_name.as_str().split('[').next().unwrap_or_default();
        let role = {
            let registry = self.types.registry();
            // A role with a class parent (`role R is Hash`) constructs that.
            let only_roles = || {
                registry.role_parents_of(bare).iter().all(|parent| {
                    let parent = parent.split('[').next().unwrap_or_default();
                    registry.roles.contains_key(parent)
                })
            };
            registry
                .roles
                .get(bare)
                .filter(|_| only_roles())
                .map(|role| reads(&role.attributes))
        };
        let known = match role {
            Some(names) => Some(names),
            None => {
                let plan = self.native_ctor_plan(class_name);
                plan.attrs_fully_known.then(|| reads(&plan.class_attrs))
            }
        };
        // `List.new` holds each positional argument as one element, and so does
        // `Array.new` unless it is the only one.
        let holds_positionals = {
            let mro = self.types.class_mro(class_name.as_str());
            let has = |name: Symbol| mro.contains(&name);
            has(crate::sym!("List"))
                && (!has(crate::sym!("Array"))
                    || args
                        .iter()
                        .filter(|arg| !arg.is_string_pair_value())
                        .count()
                        > 1)
        };
        for arg in args {
            let unread = match (&known, arg.view()) {
                (Some(names), ValueView::Pair(key, _)) => {
                    !names.iter().any(|name| name == key.as_str())
                }
                (_, ValueView::Pair(..)) => false,
                _ => holds_positionals,
            };
            if unread {
                continue;
            }
            self.reify_map_grep_seq_args(std::slice::from_ref(arg))?;
            // The attribute copies the elements, those of a List view of a
            // gather (`(gather {...}).List`) included.
            if let ValueView::Pair(_, inner) = arg.view()
                && Self::is_gather_seq(inner)
            {
                self.reify_gather_seq(inner)?;
            }
        }
        Ok(())
    }

    // Cost: O(a), a = arguments; tag probes only, unless an argument (or a
    // named argument's value) is a Seq or a LazyList.
    pub(crate) fn reify_map_grep_seq_args(&mut self, args: &[Value]) -> Result<(), RuntimeError> {
        for arg in args {
            self.pull_argument_seq(arg, false)?;
            self.reify_closure_seq_endpoint(arg)?;
            if !arg.is_any_pair_value() {
                continue;
            }
            match arg.view() {
                ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => {
                    // Every step below is a no-op unless the value (through
                    // its container) is a Seq or a lazy list: ask the tags
                    // before copying the value out of its container.
                    if !v.with_deref(|inner| inner.holds_seq_body() || inner.is_lazy_list_value()) {
                        continue;
                    }
                    let v = v.deref_container();
                    // A named argument's gather fills what it is bound to
                    // (`C.new(c => gather {...})`, ADR-11678). Its List view
                    // (`(gather {...}).List`) is a List that keeps pulling as
                    // it is read (§2.4): the callee pulls what it reads.
                    let list_view = matches!(v.view(),
                    ValueView::Seq(body) if matches!(
                        body.view(),
                        crate::value::SeqView::List | crate::value::SeqView::ItemList
                    ));
                    self.pull_argument_seq(&v, !list_view)?;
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
        // A renderer or `.flat` reads the elements' elements: a nested
        // not-yet-run `.map`/`.grep` Seq is reified for reading first.
        if crate::builtins::method_table::seq_touch_call::reads_nested(&target, method) {
            self.reify_nested_for_method(&target, method)?;
        }
        Ok(target)
    }

    /// [`Self::reify_or_consume_seq_target`] (or its `authoritative` twin) for
    /// a whole call: the method's call touch, if it has one, sees the
    /// arguments first and names what the receiver is consumed as
    /// (`method_table::seq_touch_call`, `Seq.ACCEPTS`).
    // Cost: O(1) unless the call consumes the Seq, then O(n), n = its length.
    pub(crate) fn consume_seq_for_call(
        &mut self,
        target: Value,
        method: &str,
        args: &mut [Value],
        authoritative: bool,
    ) -> Result<Value, RuntimeError> {
        if Self::lazy_seq_call_is_refused(&target, method, args) {
            return Ok(target);
        }
        // A call touch reads the arguments (`Seq.ACCEPTS` against a list-like
        // topic consumes both sides as `.List`).
        let consume_as = match crate::builtins::method_table::seq_touch_call::call_touch_of(method)
        {
            Some(touch) => touch(self, &target, args)?.unwrap_or(method),
            None => method,
        };
        if authoritative {
            self.reify_or_consume_seq_target_authoritative(target, consume_as)
        } else {
            self.reify_or_consume_seq_target(target, consume_as)
        }
    }

    /// Whether a lazy `Seq` refuses the call before it takes its iterator, so
    /// that the Seq can still be read: no candidate takes that many
    /// positionals, or the method asks `is-lazy` first (`.sort`, `.sum` and the
    /// like refuse too, but with the iterator in hand).
    // Cost: O(1) for any other receiver; else as `seq_refuses_arity`, plus
    // O(p), p = arguments.
    fn lazy_seq_call_is_refused(target: &Value, method: &str, args: &[Value]) -> bool {
        use crate::builtins::method_table::{seq_consumes, seq_refuses_arity};
        let held = target.deref_container();
        let held = held.descalarize();
        if !held.is_lazy_list_value() || !seq_consumes(method) {
            return false;
        }
        let ValueView::LazyList(list) = held.view() else {
            return false;
        };
        if list.iterator_is_taken() {
            return false;
        }
        if matches!(method, "min" | "max" | "minmax" | "classify") && list.is_lazy_now() {
            return true;
        }
        let given = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .count();
        // The rows of these take any number, and their code refuses.
        let refused = match method {
            "map" | "grep" => given != 1,
            "first" | "tail" | "skip" | "rotate" => given > 1,
            "batch" => given > 1 || args.is_empty(),
            "unique" | "repeated" => given > 0,
            _ => false,
        };
        refused || seq_refuses_arity(method, given)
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

    /// [`Self::reify_or_consume_seq_target_inner`] for a `Seq` that is held as
    /// a lazy list, bare or in a container: a method that iterates it takes
    /// its iterator, and one that reads it through its cache keeps it. `None`
    /// for any other receiver.
    // Cost: O(1), or as `own_lazy_seq` for a method that iterates.
    fn touch_lazy_seq(&self, target: &Value, method: &str) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::method_table::{seq_consumes, seq_lazy_ok};
        let derefed;
        let held = if target.is_container_ref() {
            derefed = target.deref_container();
            derefed.descalarize()
        } else {
            target.descalarize()
        };
        let ValueView::LazyList(list) = held.view() else {
            return None;
        };
        if method == "cache" {
            return Some(list.keep_elements().map(|()| target.clone()));
        }
        // `Seq.lazy` answers the same Seq, marked, and `Seq.sink` pulls what
        // the iterator has left, also when somebody else has it.
        if method == "sink" && list.iterator_is_taken() {
            return Some(Ok(Value::NIL));
        }
        if matches!(method, "WHAT" | "HOW" | "VAR" | "lazy") || seq_lazy_ok(method) {
            return Some(Ok(target.clone()));
        }
        if !seq_consumes(method) {
            let kept = list.keep_elements();
            // A method that a Seq does not have fails as that.
            if kept.is_err()
                && !crate::runtime::methods_signature_errors::builtin_type_declares(held, method)
            {
                return Some(Ok(target.clone()));
            }
            return Some(kept.map(|()| target.clone()));
        }
        Some(crate::value::lazy_iterator_use::own_lazy_seq(held.clone()))
    }

    /// The receiver of `method` for a List that reads its elements from a
    /// gather, a `.map` or an iterator as they are asked for, where the method
    /// must not see the `Seq` that stands for the List: its `Seq` is a new one,
    /// with a consumption of its own, and a method that changes a List refuses
    /// it or compares it as a List. `None` for every other method.
    // Cost: O(1); O(n) for a method that reads the n elements.
    fn as_the_list_it_is(
        &mut self,
        target: &Value,
        body: &Arc<crate::value::SeqBody>,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        match method {
            "Seq" if body.needs_touch() => {
                let iterator =
                    self.try_compiled_method_or_interpret(target.clone(), "iterator", Vec::new());
                Some(iterator.map(|iterator| {
                    let source = crate::value::SeqSource::Iterator(iterator);
                    Value::seq_body(crate::value::SeqBody::deferred(source))
                }))
            }
            "Seq" | "ACCEPTS" | "push" | "unshift" | "append" | "prepend" | "pop" | "shift"
            | "STORE" | "ASSIGN-POS" | "DELETE-POS" => Some(self.pull_seq_body(body).map(|()| {
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(body.to_vec())),
                    crate::value::ArrayKind::List,
                )
            })),
            _ => None,
        }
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
        if let Some(answer) = self.touch_lazy_seq(&target, method) {
            return answer;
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
            // `$seq but Role`: the rows for a mixin find the Seq in it, but not
            // through the item container a loop topic adds, and the renderers
            // read its elements in place.
            let mixed_in = target.with_deref(|v| {
                let v = v.descalarize();
                match v.view() {
                    ValueView::Mixin(inner, _) if inner.descalarize().is_seq_value() => {
                        Some(v.clone())
                    }
                    _ => None,
                }
            });
            if let Some(mixed_in) = mixed_in {
                if matches!(method, "gist" | "raku" | "say" | "note") {
                    self.reify_mixed_in_seq(&mixed_in)?;
                }
                return Ok(mixed_in);
            }
            return Ok(target);
        };
        if matches!(
            body.view(),
            crate::value::SeqView::List | crate::value::SeqView::ItemList
        ) && let Some(answer) = self.as_the_list_it_is(&target, &body, method)
        {
            return answer;
        }
        use crate::builtins::method_table::seq_touch::{Phase, TouchCtx, touch_of};
        let ctx = TouchCtx { handle_iterator };
        // The method's own touch on an unreified `Seq` (`Bool` pulls one
        // element, `map`/`grep`/`first`/`lazy` stream a gather, `elems` asks
        // for `count-only`, ...): registered with its row (ADR-21132 D3).
        if let Some(touch) = touch_of(method, Phase::Early)
            && let Some(answer) = touch(self, &target, &body, &ctx)
        {
            return answer;
        }
        // `.pairs` / `.rotor` / ... on an untouched `IO::Handle.lines` Seq are
        // lazy stages over it (`lazy_stream`, #16065): the stage takes the
        // handle, so the receiver is left alone here.
        if body.has_io_lines_pipe_source()
            && crate::builtins::method_table::lazy_stream::stream_of(&target, method).is_some()
        {
            return Ok(target);
        }
        // On a gather that has not run to its end, which may never end
        // (`gather { take $_ for 1..* }`), they stage over the gather's
        // stream (`gather_stream`), as `.map` does: the call spends the
        // `Seq`, and the stage pulls the gather one element at a time
        // (#22017). A stage that declines its arguments forces the stream,
        // which reads the same elements.
        if body.is_gather_source()
            && crate::builtins::method_table::lazy_stream::stream_of(&target, method).is_some()
        {
            return Ok(self.gather_stream(target));
        }
        // `.hyper` / `.race` run such a Seq when their sequence is read.
        // The call spends it, unless it refuses its adverbs
        // (`hyperize_with_config`).
        if matches!(method, "hyper" | "race")
            && (body.is_gather_source() || body.has_map_grep_stream_source())
        {
            return Ok(target);
        }
        // On a `.map` / `.grep` nothing has read yet they stage over it as
        // well: the callback runs as the stage is read (#24307).
        if body.has_map_grep_stream_source()
            && !body.is_hyper_stage()
            && crate::builtins::method_table::lazy_stream::stream_names(method)
            && let Some(stream) = self.map_grep_stream(&body)
        {
            return Ok(stream);
        }
        // `.pairs` / `.antipairs` / `.rotor` / ... on a `Seq.new($iterator)`
        // nothing has pulled are lazy stages over it as well (#16132): the
        // iterator is pulled by the stage's consumer, not by the call.
        if body
            .unpulled_iterator()
            .is_some_and(|it| !crate::value::is_regex_comb_iterator(&it))
            // A cached one, as a List is, keeps its iterator.
            && !body.is_cached()
            && crate::builtins::method_table::lazy_stream::stream_of(&target, method).is_some()
        {
            return Ok(target);
        }
        // A row that answers from the type, the identity or a flag
        // (`RowFlags::LAZY_OK`: `is-lazy`, `cache`, `Seq`, `WHICH`, `isa`, ...)
        // gets the Seq untouched. `WHAT`, `HOW` and `VAR` are macros, not
        // methods, so no row names them.
        if !body.needs_touch()
            || matches!(method, "WHAT" | "HOW" | "VAR")
            || crate::builtins::method_table::seq_lazy_ok(method)
        {
            return Ok(target);
        }
        let body = Arc::clone(&body);
        if let Some(touch) = touch_of(method, Phase::Late)
            && let Some(answer) = touch(self, &target, &body, &ctx)
        {
            return answer;
        }
        // A `Seq.new($iterator)` whose iterator is lazy (`is-lazy` is true)
        // reaches a row that reads every element: it goes to the lazy lane as
        // a stream over the iterator, which answers what stays lazy (`List`,
        // `Str`, `join`, ...) and refuses the rest with `X::Cannot::Lazy`, as
        // Rakudo does (ADR-21132 D3).
        if let Some(stream) =
            crate::builtins::method_table::seq_touch::lazy_iterator_stream(self, &body)
        {
            return stream;
        }
        // Rakudo implements these by iterating with `pull-one`, not by
        // reifying a List (which calls a user iterator's own `push-all`):
        // an iterator whose methods have side effects can tell (#17628).
        let pull_one = crate::builtins::method_table::seq_pulls_one(method);
        if crate::builtins::method_table::seq_consumes(method) {
            // A temporary (`(...).flat.Array`) is held here alone, by `target`
            // and `body`: it is its own consumed copy.
            if body.is_sole_unread(2) {
                return Ok(target);
            }
            let (items, outcome) = if pull_one {
                body.take(|source, out| {
                    out.reads_values = !target.is_unread_list();
                    self.pull_seq_source(source, out)
                })?
            } else {
                // `.Array` stores each element as it gets it.
                let reads_values = method == "Array" && !target.is_unread_list();
                body.take(|source, out| {
                    out.reads_values = reads_values;
                    self.pull_seq_source_listing(source, out)
                })?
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
        if method == "gist"
            && let Some(head) = self.gist_prefix(&target)?
        {
            return Ok(head);
        }
        if pull_one {
            // A cached Seq keeps the containers for whoever reads it next.
            let reads_values = !(body.is_cached() || target.is_unread_list());
            body.reify(|source, out| {
                out.reads_values = reads_values;
                self.pull_seq_source(source, out)
            })?;
        } else {
            self.pull_seq_body(&body)?;
        }
        Ok(target)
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
        if crate::builtins::method_table::seq_prefix::prefix_call(method, args)
            != Some(crate::builtins::method_table::seq_prefix::PrefixCall::Index)
            || !Self::is_gather_seq(target)
        {
            return Ok(());
        }
        let ValueView::Seq(body) = target.view() else {
            return Ok(());
        };
        let body = Arc::clone(&body);
        match args
            .first()
            .and_then(crate::vm::vm_var_index_ops::seq_subscript_needed_count)
        {
            Some(needed) => self.reify_seq_body_prefix(&body, needed),
            None => self.pull_seq_body(&body),
        }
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
        let call = crate::builtins::method_table::seq_prefix::prefix_call(method, args);
        let Some(n) = call.and_then(|call| call.count()) else {
            return Ok(None);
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
        let named_count = matches!(
            call,
            Some(
                crate::builtins::method_table::seq_prefix::PrefixCall::Head {
                    lazy_result: true,
                    ..
                }
            )
        );
        if named_count && let Some(head) = self.unread_head(&inner, &body, n) {
            return Ok(Some(head));
        }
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
            Some(crate::value::PrefixSource::Iterator(iterator)) if named_count => {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("head_src".to_string(), iterator);
                attrs.insert(
                    "head_left".to_string(),
                    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                        Value::int(n as i64),
                    ))),
                );
                let head = Value::make_instance(crate::sym!("HeadIterator"), attrs);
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
    /// `.head(n)` with on a `Seq.new($iterator)`, a gather or an unread
    /// `.map`: it is the method's final
    /// answer, so the caller must not dispatch `head` on it a second time.
    // Cost: O(1).
    pub(crate) fn is_lazy_head_result(result: &Value, method: &str, args: &[Value]) -> bool {
        use crate::builtins::method_table::seq_prefix::{PrefixCall, prefix_call};
        if !matches!(
            prefix_call(method, args),
            Some(PrefixCall::Head {
                lazy_result: true,
                ..
            })
        ) {
            return false;
        }
        let ValueView::Seq(body) = result.view() else {
            return false;
        };
        body.is_gather_source()
            || matches!(
                body.unpulled_iterator().as_ref().map(Value::view),
                Some(ValueView::Instance { class_name, .. }) if class_name == crate::sym!("HeadIterator")
            )
    }

    /// A gather body runs in the dynamic scope of whoever pulls it, not of
    /// whoever created it: the dynamic variables (`$*DB`) the pulling frame
    /// sees replace the captured ones in the body's env (#15112), and a captured
    /// one that it does not see is not there for the body either (#24146).
    // Cost: O(1) while no env tier holds a dynamic variable; otherwise O(e), e = entries in the
    // env tiers of the pulling frame and the capture (a key scan, no value copies).
    pub(crate) fn inherit_puller_dynamics(&mut self, puller: &crate::env::Env) {
        if !crate::symbol::dynamic_tier_key_seen() {
            return;
        }
        for (key, _) in self.env().tier_dynamic_entries() {
            if puller.get_sym(key).is_none() {
                self.env_mut().remove_sym(key);
            }
        }
        for (key, value) in puller.tier_dynamic_entries() {
            self.lend_dynamic(key, value);
        }
    }

    /// Shows the running `gather` body the puller's `value` of the dynamic
    /// variable `key`. One it sees already is left alone: a store would copy the
    /// env tier that the suspended body shares.
    // Cost: a lookup, else a store in the env (which copies a shared tier).
    pub(super) fn lend_dynamic(&mut self, key: crate::symbol::Symbol, value: Value) {
        if self
            .env()
            .get_sym(key)
            .is_none_or(|seen| !seen.same_binding(&value))
        {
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
        let saved_readonly = self.lexicals.take_readonly_state();
        self.lexicals.enter_gather_readonly(list);
        // A `samewith` in the body means the routine the gather was WRITTEN in,
        // not whichever routine is forcing it now — re-push the context the
        // gather captured at creation.
        let pushed_samewith = self.dispatch.push_captured_samewith_context(&list.env);
        // Private compunit routines are resolved from the executing unit, not
        // the consuming caller's unit.
        let saved_unit = list
            .origin
            .as_ref()
            .map(|origin| std::mem::replace(&mut self.current_unit, origin.unit));
        // A bare (unqualified) call in the body resolves against
        // `current_package` at run time — restore it to the package the
        // gather was WRITTEN in, not the consuming caller's (see
        // `exec_make_gather_op`'s capture).
        let gather_scope = self.enter_gather_scope(list);
        // The body runs inside the list's iteration, which is a method call
        // however late it is forced: a `{*}` in it is `Nil` (#10746).
        let mut r = self.in_method_call(|this| this.force_lazy_list_vm_inner(list));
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
        // A `fail` leaves that routine too.
        if let Err(e) = &mut r {
            crate::runtime::return_target::stamp_exit_target(e, &list.env);
        }
        self.dispatch.pop_captured_samewith_context(pushed_samewith);
        self.lexicals.restore_readonly_state(saved_readonly);
        self.reconcile_caller_after_lazy_force(caller_code);
        // A full force read the source to its end (#17908).
        if r.is_ok() {
            list.mark_exhausted();
        }
        r
    }

    fn force_lazy_list_vm_inner(&mut self, list: &LazyList) -> Result<Vec<Value>, RuntimeError> {
        crate::runtime::utils::refuse_permutations(list)?;
        let _producing = list.claim_producer().map_err(RuntimeError::new)?;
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
        if let Some(prefix) = self.async_state.reentrant_gather_pull(list, usize::MAX) {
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
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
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
        let upvalues = std::mem::take(&mut self.upvalues);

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
        let saved_gather_len = self.async_state.gather_items_len();
        let base = saved_locals_base.base();
        let puller = self.gather_puller(saved_env, Some(upvalues), base);
        self.async_state.open_gather(
            list,
            Vec::new(),
            None,
            self.control.control_handlers.len(),
            puller,
        );
        crate::vm::vm_helpers_lazy_reentrant::set_gather_running_collector(
            list,
            Some(saved_gather_len),
        );

        // Initialize locals for the compiled code
        self.locals.refill_slots(cc.locals.len());
        for (i, name) in cc.locals.iter().enumerate() {
            if super::vm_helpers_lazy_pull::slot_hides_env_variable(cc.as_ref(), i) {
                continue;
            }
            if let Some(val) = self.env().get(name) {
                self.locals[i] = val.clone();
            }
        }
        self.stack = Vec::new();

        // Run the compiled code using the lazy list's own compiled_fns.
        // Outer scope subs are available via the env as Sub values.
        let run_fns = fns.as_ref();

        let gather_scope = self.enter_gather_defining_unit(list);
        let let_mark = self.control.let_saves_len();
        let mut ip = 0;
        let mut run_result = Ok(());
        // A gather handles an unlabeled `last` that leaves its body (#22015).
        let gather_last_guard = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cc);
        let given_base = self.topic_state.inline_given_scopes.len();
        while ip < cc.ops.len() {
            match self.exec_one_ladder_polled(&cc, &mut ip, run_fns, polls, given_base) {
                Ok(()) => {}
                Err(e) if e.is_last() && e.label.is_none() || e.is_succeed() => {
                    // Also where a clause of the body's own ends it.
                    self.topic_state.set_when_matched(false);
                    break;
                }
                Err(e) if e.is_warn() => {
                    if !self.io.warning_suppressed() {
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
            if self.control.is_halted() {
                break;
            }
        }

        drop(gather_last_guard);
        let value = self.stack.last().cloned();
        self.settle_gather_let_saves(&cc, let_mark, run_result.is_ok(), value.as_ref());
        self.leave_gather_defining_unit(gather_scope);
        // Collect gather items
        let (items, puller) = self.async_state.close_gather(saved_gather_len);
        let (saved_env, saved_upvalues) = self.gather_puller_state(puller);
        crate::vm::vm_helpers_lazy_reentrant::set_gather_running_collector(list, None);

        // Sync locals back to env before reading the result environment.
        // During Interpreter execution, variable assignments go to self.locals, not
        // to the interpreter env. We must flush them so the merge logic below
        // can see the changes made by the gather body.
        for (i, name) in cc.locals.iter().enumerate() {
            if super::vm_helpers_lazy_pull::slot_hides_env_variable(cc.as_ref(), i) {
                continue;
            }
            let value = self.locals[i].clone();
            self.env_mut().insert(name.clone(), value);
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
            if body_declared.contains(k) {
                continue;
            }
            // The consumer does not have the name, or has this very value: see
            // `fill_lazy_list_vm_n`.
            if saved_env
                .get_sym(*k)
                .is_none_or(|held| held.same_binding(v))
            {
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
        self.coherence
            .record_gather_free_var_writeback(cc.as_ref(), &list.env);

        // Restore Interpreter state
        self.lexicals.state_scope_id.set(saved_state_scope);
        self.unwind_inline_given_scopes(entry_given_depth);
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
        let bounded = list.scan_spec.is_some()
            || list.coroutine.is_some()
            || list.lazy_pipe.is_some()
            || list.sequence_spec.is_some()
            || list.closure_seq.is_some()
            || list.cat_pull.is_some();
        match index_list_needed(index).filter(|_| bounded) {
            // `@lazy[^0]`, `@lazy[()]`: nothing is read, so nothing runs.
            Some(0) if !matches!(index.view(), ValueView::Int(_)) => Ok(Vec::new()),
            Some(needed) if list.scan_spec.is_some() => self.force_scan_lazy_list(list, needed),
            Some(needed) => self.force_lazy_list_vm_n(list, needed),
            None => self.force_lazy_list_vm(list),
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
        if !self.coherence.pending_rw_writeback_sources.is_empty() {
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
        if !self.coherence.pending_rw_writeback_sources.is_empty() {
            let sources = std::mem::take(&mut self.coherence.pending_rw_writeback_sources);
            #[cfg(debug_assertions)]
            self.debug_assert_no_name_drain_in_slot_frame(&sources);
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
            self.coherence.pending_rw_writeback_sources = retained;
        }
        self.apply_pending_caller_var_writeback(code);
    }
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
/// answer its unpulled cache. Which method is which is its role
/// (`method_table::lazy_role`); the forcing set is the lazy step's reify
/// table (`method_table::lazy_pull::reification`, ADR-13891 §3). On an
/// infinite pipe/sequence the caller throws X::Cannot::Lazy instead.
/// `skip`, `rotor`, `batch`, `unique`, `repeated`, `squish`, `flat` and
/// `produce` over an infinite list never get here: `lazy_stream` streams
/// them first (#9159).
// Cost: O(n), n = names in the reify table.
pub(super) fn lazy_lane_reification(
    list: &crate::value::LazyList,
    target: &Value,
    method: &str,
) -> Option<crate::builtins::method_table::lazy_pull::ReifyEnv> {
    let policy = crate::builtins::method_table::lazy_pull::reification(method)?;
    use crate::builtins::method_table::lazy_role::{LazyRole, lazy_role};
    let role = lazy_role(target, method);
    (list.needs_vm_lazy_dispatch()
        // `sink` reifies in the lazy step, which also marks a sunk gather
        // consumed (`reify_lazy_receiver`); this lane's force does not, so
        // it leaves `sink` to the step.
        && role != Some(LazyRole::Sink)
        && !(role == Some(LazyRole::Join) && crate::builtins::is_join_lazy(target))
        && !(role == Some(LazyRole::Stage) && list.map_grep_appends_stage())
        && !((list.lazy_pipe.is_some() || list.is_infinite_spec())
            && role == Some(LazyRole::Coercion)
            && list.coercion_keeps_pipe_lazy()))
    .then_some(policy)
}

/// The count a `.head` call reads (`seq_prefix::prefix_call`) or a `.gist`
/// shows, for the lazy lanes that force only that prefix of a lazy list.
// Cost: O(1).
pub(super) fn gather_head_bound(method: &str, args: &[Value]) -> Option<usize> {
    if method == "gist" && args.is_empty() {
        return Some(crate::vm::vm_gist_prefix::GIST_PULL);
    }
    match crate::builtins::method_table::seq_prefix::prefix_call(method, args)? {
        crate::builtins::method_table::seq_prefix::PrefixCall::Head { n, .. } => Some(n),
        _ => None,
    }
}

/// The element-store itemization (ADR-0040) for the elements an `Array`'s
/// lazy tail hands it (`Interpreter::reify_array_to`).
///
/// A real `Array` stores every element in a container, which is why
/// `my @a = 1, (2, 3); @a[1].raku` is `$(2, 3)`. A lazy source assigned to
/// an `@` variable (`my @a = lazy gather {...}`) reaches none of the
/// store-side hooks -- the elements first exist when the tail is pulled --
/// so the itemization happens there. The source itself hands out bare
/// values: the same `LazyList` backs a lazy `Seq`, whose elements stay
/// bare (`my $s = lazy gather {...}; $s[1].raku` is `(2, 3)`).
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
        ValueView::Int(i) => Some(index_leaf_needed(i)),
        // A positional subscript truncates a numeric index toward zero
        // (`@a[1.5]` is `@a[1]`), so a Rat/FatRat/Num has the bound of its
        // integer part. Treating it as unbounded would force an infinite
        // lazy array whole (Math::Sequences' A002083 reads
        // `@A002083[($n - 1) / 2 - 1]` inside its own generator, #20142).
        ValueView::Rat(n, d) if d != 0 => n.checked_div(d).map(index_leaf_needed),
        ValueView::FatRat(n, d) if d != 0 => n.checked_div(d).map(index_leaf_needed),
        ValueView::Num(f) if f.is_finite() => Some(index_leaf_needed(f.trunc() as i64)),
        ValueView::Range(_, end) | ValueView::RangeExclStart(_, end) if end != i64::MAX => {
            Some(index_leaf_needed(end))
        }
        ValueView::RangeExcl(_, end) | ValueView::RangeExclBoth(_, end) if end != i64::MAX => {
            Some(usize::try_from(end).unwrap_or(0))
        }
        ValueView::GenericRange { end, .. } => {
            let end = end.is_numeric().then(|| end.to_f64())?;
            (end.is_finite() && end < i64::MAX as f64)
                .then(|| index_leaf_needed(end.trunc() as i64))
        }
        // `True`, an enum value, `<1>`, `1 but R`.
        ValueView::Mixin(inner, _) => index_list_needed(inner),
        ValueView::Bool(_) | ValueView::Enum { .. } => {
            index_list_needed(&crate::builtins::method_table::index_arg::int_of(index)?)
        }
        _ => {
            let items = index.as_list_items()?;
            let mut max = 0usize;
            for item in items.iter() {
                max = max.max(index_list_needed(item)?);
            }
            Some(max)
        }
    }
}
