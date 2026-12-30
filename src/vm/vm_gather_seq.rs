//! The interpreter half of a plain `gather` as a `Seq`
//! (docs/adr/11678-gather-is-a-deferred-seq-source.md): driving the
//! `SeqSource::Gather` coroutine a prefix at a time, and reading a gather
//! argument the way the builtin routine or method it is passed to reads it.

use super::*;
use crate::core_ext::LazyListLazyPipeCtorsExt;

impl Interpreter {
    /// The first `needed` elements of a gather's inner coroutine list
    /// (fewer when it finishes first), running the body only as far as
    /// that takes. The prefix half of [`crate::value::SeqSource::Gather`]'s
    /// pull.
    // Cost: O(needed) for the copy, plus running the body to its
    // `needed`-th `take`.
    pub(crate) fn pull_gather_prefix(
        &mut self,
        list: &Value,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        match list.view() {
            ValueView::LazyList(ll) => self.force_lazy_list_vm_n(&ll, needed),
            _ => Ok(Vec::new()),
        }
    }

    /// Elements `from..needed` of a gather's inner coroutine list (fewer when
    /// it finishes first), running the body only as far as that takes. The
    /// pull [`crate::value::SeqBody::extend_gather_prefix`] appends.
    // Cost: O(needed - from) for the copy, plus running the body to its
    // `needed`-th `take`.
    pub(crate) fn pull_gather_window(
        &mut self,
        list: &Value,
        from: usize,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        match list.view() {
            ValueView::LazyList(ll) => self.force_lazy_list_vm_window(&ll, from, needed),
            _ => Ok(Vec::new()),
        }
    }

    /// An operand a consumer reads by streaming a `LazyList` (the zip and
    /// cross metaoperators, a triangle reduction, `.map`/`.grep`/`.first`/
    /// `.lazy`, the streaming builtin routines): a plain gather `Seq` becomes
    /// a pipe that pulls it one element at a time, which those consumers
    /// already drive on demand. An uncached Seq is consumed, as Rakudo's
    /// iterating operators consume it: its coroutine moves into a fresh body
    /// only the pipe can reach. A cached Seq stays readable: the pipe reads
    /// through it. Either way the coroutine list itself stays inside the
    /// Seq's adapter (ADR-11678 §2.2 invariant 1). Every other value is
    /// returned unchanged.
    // Cost: O(1); each element is pulled through the body when the pipe
    // reads it, O(1) amortized (`SeqBody::extend_gather_prefix`).
    pub(crate) fn gather_stream(&self, value: Value) -> Value {
        match gather_stream_source(&value) {
            Some(source) => Value::lazy_list(crate::gc::Gc::new(
                crate::value::LazyList::new_stream_pipe(source),
            )),
            None => value,
        }
    }

    /// A `.map` / `.grep` Seq nothing has read yet, as a pipe that runs its
    /// callback for one element at a time (#24307). The Seq is consumed.
    /// `None` for every other body, and for a callback nobody can see running
    /// ([`Self::map_grep_is_silent`]).
    // Cost: O(b), b = bytecode of the callback.
    pub(crate) fn map_grep_stream(&self, body: &crate::value::SeqBody) -> Option<Value> {
        if self.map_grep_is_silent(body) {
            return None;
        }
        Self::map_grep_pipe(body)
    }

    /// [`Self::map_grep_stream`] whatever the callback does: `.lazy` asks for
    /// the elements to be read late, so a silent callback, too, sees what is
    /// written to its source before each pull (#23277).
    // Cost: O(1).
    pub(crate) fn map_grep_pipe(body: &crate::value::SeqBody) -> Option<Value> {
        if !body.has_map_grep_stream_source() {
            return None;
        }
        let fresh = Value::seq_body(body.take_map_grep_as_seq()?);
        Some(Value::lazy_list(crate::gc::Gc::new(
            crate::value::LazyList::new_stream_pipe(fresh),
        )))
    }

    /// The operand of a reduction `[op] value`, read as
    /// [`Self::iterated_operand`] reads it: the triangle form (`scan`)
    /// streams a gather, so `([\+] gather { loop {...} })[^5]` answers, and
    /// the plain form pulls it whole through the body. `[max]` / `[min]`
    /// differ: they call the operator's list candidate, whose `+args`
    /// binding caches a Seq instead of consuming it (`[max] s; s.elems`
    /// answers in Rakudo), while a consumed one still raises.
    // Cost: as `iterated_operand`, or pulling the whole Seq for `[max]` /
    // `[min]`.
    pub(crate) fn reduction_operand(
        &mut self,
        value: Value,
        op: &str,
        scan: bool,
    ) -> Result<Value, RuntimeError> {
        if !scan
            && matches!(op, "max" | "min")
            && let Some(body) = plain_seq_body(&value, true)
        {
            self.pull_seq_body(&body)?;
            return Ok(value);
        }
        if scan
            && let Some(body) = plain_seq_body(&value, true)
            && !body.is_gather_source()
            && let Some(stream) = self.unread_stream(&value, &body)
        {
            return Ok(stream);
        }
        self.iterated_operand(value, scan, true)
    }

    /// An operand an operator iterates (a reduction, the zip and cross
    /// metaoperators), read the way Rakudo's iterating operators read it: an
    /// uncached `Seq` is consumed (`[+] s; s.elems` and `s Z 1; s.elems`
    /// raise `X::Seq::Consumed`) and a consumed one raises at once. A plain
    /// gather is pulled whole through its body like any other Seq, so the
    /// inner coroutine list stays private (ADR-11678 §2.2), unless `stream`
    /// is set: then it is handed over as a pipe that pulls it, through
    /// [`Self::gather_stream`] (consuming the Seq), for the consumers that
    /// pull an infinite gather on demand. A lazy non-gather Seq
    /// (`Seq.new($iterator)`) and every non-`Seq` value are returned
    /// unchanged, for the lazy paths below. A `$`-itemized Seq is iterated
    /// only when `item` is set; otherwise it is one element, left alone.
    // Cost: O(1) for a non-Seq, a lazy Seq or a streamed gather; O(n) for a
    // Range with an object endpoint, n = its elements; pulling the
    // whole Seq otherwise.
    pub(crate) fn iterated_operand(
        &mut self,
        value: Value,
        stream: bool,
        item: bool,
    ) -> Result<Value, RuntimeError> {
        use crate::value::SeqTaken;
        // A Range with an endpoint object doing `Real` iterates through the
        // object's `.Bridge` (`[+] ^$obj`, #20925).
        if Self::is_object_endpoint_range(&value)
            && let Some(items) = self.object_endpoint_range_list(&value)?
        {
            return Ok(items);
        }
        // A List that pulls a Seq as it is read (`$seq.list`): the pure walks
        // below cannot pull it, nor raise what its body dies with.
        if value.is_unread_list()
            && let ValueView::Seq(body) = value.view()
            && !body.is_lazy()
        {
            self.pull_seq_body(&body)?;
            return Ok(value);
        }
        let Some(body) = plain_seq_body(&value, item) else {
            return self.take_hyper_seq(value);
        };
        if body.is_consumed() {
            return Err(crate::value::seq_consumed_error());
        }
        if body.is_gather_source() {
            if stream {
                return Ok(self.gather_stream(value));
            }
        } else if body.is_lazy() {
            return Ok(value);
        }
        let (items, outcome) = self.take_seq_body(&body)?;
        Ok(match outcome {
            SeqTaken::Taken => Value::seq(items),
            SeqTaken::Served => value,
        })
    }

    /// `flat` over a streamed gather (the §8.2 Stream class hands `flat` the
    /// pipe [`Self::gather_stream`] builds, `.flat` the Seq it pulls): a `Seq`
    /// that pulls `list` one element at a time and flattens each, descending into the nested Seqs and gathers it
    /// took. Rakudo's `flat` reads its input lazily, so an infinite gather
    /// works (`flat(gather { loop {...} }).head(3)`), and the result is a
    /// plain Seq, not a lazy one. The flattening pipe stays inside the Seq's
    /// adapter source, like a gather's own coroutine list.
    // Cost: O(1); each element is flattened when it is pulled.
    pub(crate) fn lazy_flat_gather(list: Value) -> Value {
        let pipe = crate::value::LazyList::new_index_pipe(list, crate::value::IndexTransform::Flat);
        Value::seq_deferred(crate::value::SeqSource::Gather(Value::lazy_list(
            crate::gc::Gc::new(pipe),
        )))
    }

    /// `.flat` of a short `List`: what [`Self::flat_around_streams`] answers,
    /// also around a `.map` / `.grep` among the elements that nothing has read
    /// (#24307).
    // Cost: O(n + b), n = elements, b = bytecode of the callbacks among them.
    pub(crate) fn flat_of_list(&mut self, items: &[Value]) -> Result<Option<Value>, RuntimeError> {
        // An array with an unread tail (`flat(@lazy, 1)`) is a lazy list among
        // the others.
        if items.iter().any(has_lazy_tail) {
            let lists = vm_array_lazy_tail::lazy_arrays_as_lists("flat", items.to_vec());
            return self
                .try_native_function(crate::sym!("flat"), &mut { lists }, 0)
                .transpose();
        }
        if !items.iter().any(|item| self.is_read_late(item)) {
            return self.flat_around_streams(items);
        }
        let items = self.streamed_args(items)?;
        for item in &items {
            if !item.is_lazy_list_value() {
                self.touch_flat_operand(item)?;
            }
        }
        self.flat_around_streams(&items)
    }

    /// `.flat` on a plain gather, or on a `.map` / `.grep` nothing has read
    /// yet (#24307): the elements flattened as they
    /// are pulled ([`Self::lazy_flat_gather`]), consuming the Seq as Rakudo's
    /// `.flat` does (a cached one stays readable). A short `List` holding a
    /// gather streams around it ([`Self::flat_around_streams`]). `None` for
    /// every other call, which dispatches as usual.
    // Cost: O(1) for a Seq; O(n) for a short List, n = its elements.
    pub(crate) fn gather_flat_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "flat" || !args.is_empty() {
            return None;
        }
        if !Self::is_gather_seq(target) {
            // An itemized receiver (`$list.flat`) is the list all the same.
            if let ValueView::Array(
                items,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
            ) = target.view()
                && !crate::builtins::method_table::flat_defers_long_list(target)
            {
                return self.flat_of_list(&items).transpose();
            }
            if !target.is_seq_value() {
                return None;
            }
            let ValueView::Seq(body) = target.view() else {
                return None;
            };
            if body.is_hyper_stage()
                || !body.has_map_grep_stream_source()
                || self.map_grep_is_silent(&body)
            {
                return None;
            }
            let fresh = Value::seq_body(body.take_map_grep_as_seq()?);
            let flat = Self::lazy_flat_gather(fresh);
            if let ValueView::Seq(stage) = flat.view()
                && let Some(list) = stage.gather_source()
                && let ValueView::LazyList(list) = list.view()
            {
                super::vm_map_grep_silent::note_stage(&list, method, args);
            }
            return Some(Ok(flat));
        }
        gather_stream_source(target).map(|seq| Ok(Self::lazy_flat_gather(seq)))
    }

    /// The arguments of builtin routine `name` with every plain gather `Seq`
    /// read the way Rakudo's routine reads it ([`builtin_gather_read`]):
    /// a streaming routine steals the coroutine and consumes the Seq, an
    /// iterating one pulls it whole and consumes it, and the rest pull it
    /// whole and leave it cached. Borrows `args` unchanged when no argument
    /// is a gather (the common case).
    // Cost: O(n), n = arguments, plus running each gather the routine reads
    // whole to completion.
    pub(crate) fn builtin_gather_args<'a>(
        &mut self,
        name: &str,
        args: &'a [Value],
    ) -> Result<std::borrow::Cow<'a, [Value]>, RuntimeError> {
        if !Self::has_builtin_seq_read(args) || Self::forwards_to_next_candidate(name) {
            return Ok(std::borrow::Cow::Borrowed(args));
        }
        let args = self.builtin_args_read(name, args)?;
        Ok(std::borrow::Cow::Owned(if iterates_hyper_seq(name) {
            let read = function_hyper_read(name);
            for arg in args.iter().filter(|arg| is_hyper_seq(arg)) {
                self.read_hyper_seq(arg, read)?;
            }
            args.iter().map(hyper_seq_elements).collect()
        } else {
            args
        }))
    }

    /// `kv($seq)`, `unique($seq, :as(&f))`, `head(2, $seq)`: a core routine
    /// that is a method of its last list, called on a Seq nothing has read.
    /// The method reads it as its result is read, so one that never ends
    /// answers. `None` for any other routine or argument list.
    // Cost: O(n), n = arguments, plus the method's own cost.
    pub(crate) fn unread_routine_as_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (seq, rest) = match (name, args) {
            ("kv" | "pairs" | "keys" | "values" | "cache", [seq]) => (seq, Vec::new()),
            ("unique" | "repeated" | "squish", [seq, named @ ..])
                if named.iter().all(Value::is_any_pair_value) =>
            {
                (seq, named.to_vec())
            }
            ("head" | "skip" | "produce", [first, seq]) if !Self::is_unread_seq(first) => {
                (seq, vec![first.clone()])
            }
            _ => return None,
        };
        Self::is_unread_seq(seq).then(|| self.method_over_unread(seq.clone(), name, rest))
    }

    /// `$seq.name(|args)` on a Seq nothing has read, as a call written in the
    /// program makes it.
    // Cost: the method's own.
    fn method_over_unread(
        &mut self,
        seq: Value,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(head) = self.take_seq_prefix(&seq, name, &args)? {
            return Ok(head);
        }
        let seq = self.reify_or_consume_seq_target(seq, name)?;
        if let Some(stream) = self.lazy_stream(&seq, name, &args)? {
            return Ok(stream);
        }
        self.try_compiled_method_or_interpret(seq, name, args)
    }

    /// `args` as builtin routine `name` reads them. `$obj.attr = gather {...}`
    /// stores its value unread: an `@` or `%` attribute reads it in the store.
    // Cost: as `read_gather_args`.
    fn builtin_args_read(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        use crate::lvalue_call::{ASSIGN_METHOD, ASSIGN_METHOD_VALUE_ARG_INDEX};
        let read = builtin_gather_read(name);
        if name != ASSIGN_METHOD || args.len() <= ASSIGN_METHOD_VALUE_ARG_INDEX {
            return self.read_gather_args(read, args);
        }
        let (called, stored) = args.split_at(ASSIGN_METHOD_VALUE_ARG_INDEX);
        let mut read_args = self.read_gather_args(read, called)?;
        read_args.extend_from_slice(stored);
        Ok(read_args)
    }

    /// The arguments of method `method` on `target` with every plain gather
    /// `Seq` read the way Rakudo's method reads it ([`method_gather_read`]),
    /// when the method is a built-in one: a user object's method, a role's,
    /// and a method the program declared on a type object keep receiving the
    /// Seq itself. Returns `args` unchanged when no argument is a gather.
    // Cost: O(n), n = arguments, plus running each gather the method reads
    // whole to completion.
    pub(crate) fn method_gather_args(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !Self::has_builtin_seq_read(&args) {
            return Ok(args);
        }
        // `@a[0].m(...)` can bring the element's container: its value decides
        // whose method runs. A user method reads its arguments itself, and a
        // read here would run code between the call and its binding, which
        // loses the containers of the `is rw` arguments.
        let target = &target.deref_container();
        let builtin = match target.view() {
            ValueView::Instance { .. } | ValueView::Mixin(..) => false,
            ValueView::Package(name) => !self.has_user_method_including_role(name.as_str(), method),
            _ => true,
        };
        if !builtin || self.constructor_keeps_seqs(target, method) {
            return Ok(args);
        }
        // `Array.new($seq, 3)` stores each of its several arguments whole, and
        // `Array.new($seq)` a lone itemized one.
        if method == "new"
            && !matches!(args.as_slice(), [only]
                if !only.is_seq_value() || plain_seq_body(only, false).is_some())
            && matches!(target.view(), ValueView::Package(name)
                if name == crate::sym!("Array") || name.as_str().starts_with("Array["))
        {
            return Ok(args);
        }
        // `append` and `prepend` iterate a lone bare Seq only: an itemized one
        // (`@a.append($s)`), and each of several, is one element, stored unread.
        if matches!(method, "append" | "prepend")
            && !matches!(args.as_slice(), [only]
                if plain_seq_body(only, false).is_some() || is_hyper_seq(only))
        {
            return Ok(args);
        }
        let args = self.read_gather_args(method_gather_read(target, method), &args)?;
        Ok(if matches!(method, "append" | "prepend") {
            for arg in &args {
                self.read_hyper_seq(arg, crate::value::HyperRead::Iterator)?;
            }
            args.iter().map(hyper_seq_elements).collect()
        } else {
            args
        })
    }

    /// Every argument of `args` read as `read` says.
    // Cost: O(n), n = arguments, plus the reads.
    fn read_gather_args(
        &mut self,
        read: GatherRead,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut out = Vec::with_capacity(args.len());
        for arg in args {
            // A Seq an earlier read consumed (`sum(s); sum(s)`) cannot be
            // iterated again, whatever its source was. A routine that is not
            // known to iterate it (`infix:<~~>` against a type) may still take
            // it.
            if matches!(
                read,
                GatherRead::Stream | GatherRead::Rows | GatherRead::Consume
            ) && is_consumed_seq(arg)
            {
                return Err(crate::value::seq_consumed_error());
            }
            let arg = match arg.view() {
                // A named argument's gather fills what it is bound to
                // (`C.new(c => gather {...})`): pulled whole, left cached.
                ValueView::Pair(_, inner) if Self::is_unread_seq(inner) => {
                    self.reify_gather_seq(inner)?;
                    self.reify_map_grep_seq(inner)?;
                    arg.clone()
                }
                _ if is_hyper_seq(arg)
                    && matches!(read, GatherRead::Consume | GatherRead::Cache) =>
                {
                    self.reify_hyper_stage(arg)?;
                    arg.clone()
                }
                _ if Self::is_unread_seq(arg) => self.read_gather_arg(arg.clone(), read)?,
                // A builtin that iterates or caches its argument gets the
                // pipe's elements, pulled to its end (#20564). A list-context
                // pipe (`@$supply`, `$supply.list`) stays a List, so
                // `&infix:<eqv>($supply.list, (1, 2))` answers like the
                // operator form. The variable's itemization is not the
                // value's: `sum($seq)` still reads the elements.
                ValueView::LazyList(list)
                    if is_finite_pipe(arg)
                        && matches!(read, GatherRead::Consume | GatherRead::Cache) =>
                {
                    let items = self.force_lazy_list_vm(&list)?;
                    if list.in_list_context() {
                        Value::array(items)
                    } else {
                        Value::seq(items)
                    }
                }
                _ => arg.clone(),
            };
            out.push(arg);
        }
        Ok(out)
    }

    /// One argument that [`Self::is_unread_seq`], read as `read` says.
    // Cost: O(1) for a stream or a pass; running the gather or the iterator to
    // its end otherwise.
    fn read_gather_arg(&mut self, value: Value, read: GatherRead) -> Result<Value, RuntimeError> {
        let ValueView::Seq(body) = value.view() else {
            return Ok(value);
        };
        let body = std::sync::Arc::clone(&body);
        // An iterator that calls itself lazy goes on as a lazy list, which a
        // routine that needs every element refuses.
        if matches!(read, GatherRead::Consume | GatherRead::Cache)
            && let Some(stream) =
                crate::builtins::method_table::seq_touch::lazy_iterator_stream(self, &body)
        {
            return stream;
        }
        match read {
            GatherRead::Pass => Ok(value),
            GatherRead::Rows => Ok(self.gather_stream(value)),
            GatherRead::Stream => Ok(match self.iterator_stream(&value)? {
                Some(pipe) => pipe,
                None => self.gather_stream(value),
            }),
            GatherRead::Consume => {
                let (items, outcome) = self.take_seq_body(&body)?;
                Ok(match outcome {
                    crate::value::SeqTaken::Taken => Value::seq(items),
                    crate::value::SeqTaken::Served => value,
                })
            }
            GatherRead::Cache => {
                self.pull_seq_body(&body)?;
                Ok(value)
            }
        }
    }

    /// Whether `value` is a plain gather `Seq` still pulling its coroutine.
    // Cost: O(1).
    pub(crate) fn is_gather_seq(value: &Value) -> bool {
        value.is_seq_value()
            && matches!(value.view(), ValueView::Seq(body) if body.is_gather_source())
    }

    /// Whether `value` is a `Seq` nothing has read whose elements a program
    /// makes: a plain gather, or an iterator that does not call itself lazy
    /// (`Seq.new($iterator)`).
    // Cost: O(1).
    pub(crate) fn is_unread_seq(value: &Value) -> bool {
        value.is_seq_value()
            && matches!(value.view(), ValueView::Seq(body)
                if body.is_gather_source()
                    || (!body.is_lazy() && body.unpulled_iterator().is_some()))
    }

    /// Whether [`Self::builtin_gather_args`] has anything to do for `args`: an
    /// unread gather or iterator, a Seq an earlier read consumed, or a hyper or race sequence.
    // Cost: O(n), n = arguments.
    pub(crate) fn has_builtin_seq_read(args: &[Value]) -> bool {
        args.iter()
            .any(|a| is_gather_arg(a) || is_consumed_seq(a) || is_finite_pipe(a) || is_hyper_seq(a))
    }

    /// Run a plain gather `Seq` to completion before a reader that renders it
    /// through pure code (`say`, `put`, `print`, `note`): Rakudo's rendering
    /// iterates the whole Seq too. A no-op for every other value.
    // Cost: runs the gather body to completion.
    pub(crate) fn reify_gather_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        // The topic of `for $seq { print $_ }` is the variable's container.
        if value.is_container_ref() {
            return self.reify_gather_seq(&value.deref_container());
        }
        if let ValueView::Scalar(inner) = value.view() {
            return self.reify_gather_seq(inner);
        }
        if !value.is_seq_value() {
            return Ok(());
        }
        if let ValueView::Seq(body) = value.view()
            && body.is_gather_source()
        {
            let body = std::sync::Arc::clone(&body);
            self.pull_seq_body(&body)?;
        }
        Ok(())
    }

    /// The value an `@`/`%` attribute's initializer stores: a Seq held elsewhere
    /// too is consumed, and a deferred `.map`/`.grep` or a plain gather is run
    /// before the pure sigil coercion reads it (`has @.c = gather {...}`,
    /// ADR-11678). A `$` attribute keeps the Seq itself.
    // Cost: runs a deferred Seq to completion; O(1) otherwise.
    pub(crate) fn list_attr_value(
        &mut self,
        value: Value,
        sigil: char,
    ) -> Result<Value, RuntimeError> {
        if !matches!(sigil, '@' | '%') {
            return Ok(value);
        }
        let value = self.own_seq_for_store(value, sigil)?;
        self.reify_map_grep_seq(&value)?;
        self.reify_gather_seq(&value)?;
        Ok(value)
    }
}

/// The Seq a [`crate::runtime::Interpreter::gather_stream`] pipe pulls: a fresh body that took
/// over an uncached gather's coroutine (leaving `value` consumed), or a
/// cached gather `value` itself. `None` for every other value.
// Cost: O(1).
pub(crate) fn gather_stream_source(value: &Value) -> Option<Value> {
    if !value.is_seq_value() {
        return None;
    }
    let ValueView::Seq(body) = value.view() else {
        return None;
    };
    if let Some(list) = body.take_gather_source() {
        let fresh = crate::value::SeqBody::deferred(crate::value::SeqSource::Gather(list));
        // The pipe re-reads earlier elements (an overlapping `rotor`, a
        // cross product's inner operand), so the private body keeps them.
        fresh.mark_cache_requested();
        return Some(Value::seq_body(fresh));
    }
    body.shared_gather_source().map(|_| value.clone())
}

/// The body of a `Seq` read as a sequence: a plain view, or a
/// `$`-itemized one when `item` is set (a reduction iterates `[+] $s`,
/// while `$s Z 1` zips it as one element). Never a `.List` view.
// Cost: O(1).
fn plain_seq_body(value: &Value, item: bool) -> Option<std::sync::Arc<crate::value::SeqBody>> {
    use crate::value::SeqView;
    if !value.is_seq_value() {
        return None;
    }
    match value.view() {
        ValueView::Seq(body)
            if matches!(body.view(), SeqView::Seq)
                || (item && matches!(body.view(), SeqView::ItemSeq)) =>
        {
            Some(std::sync::Arc::clone(&body))
        }
        _ => None,
    }
}

/// Whether `value` is a not-lazy `LazyList` pipe: the `.map` / `.grep`
/// stage a plain gather streams into (`(gather {...}).map(&f)`), which a
/// builtin reading its elements through pure code cannot pull itself
/// (#20564). An infinite one (`(1..*).map(&f)`) is lazy and left alone.
// Cost: O(1).
fn is_finite_pipe(value: &Value) -> bool {
    matches!(value.view(), ValueView::LazyList(list) if !list.is_lazy_now())
}

/// Whether `value` is a settled hyper or race sequence.
// Cost: O(1).
fn is_hyper_seq(value: &Value) -> bool {
    matches!(value.view(), ValueView::HyperSeq(_) | ValueView::RaceSeq(_))
}

/// A hyper or race sequence as the `List` of its elements, for a reader that
/// iterates it; every other value as it is.
// Cost: O(n), n = elements of the sequence; O(1) for any other value.
pub(crate) fn hyper_seq_elements(value: &Value) -> Value {
    crate::runtime::methods_hyper_seq_rows::hyper_seq_as_list(value)
        .unwrap_or_else(|| value.clone())
}

/// Whether builtin routine `name` iterates a hyper or race sequence passed to
/// it (rakudo's go through the argument's `.list` or `.iterator`). Any other
/// routine gets the sequence itself.
// Cost: O(1).
fn iterates_hyper_seq(name: &str) -> bool {
    matches!(
        name,
        "sum"
            | "min"
            | "max"
            | "minmax"
            | "elems"
            | "sort"
            | "reverse"
            | "rotate"
            | "join"
            | "map"
            | "grep"
            | "first"
            | "flat"
            | "slip"
            | "reduce"
            | "produce"
            | "unique"
            | "repeated"
            | "squish"
            | "pick"
            | "roll"
            | "classify"
            | "categorize"
            | "keys"
            | "values"
            | "kv"
            | "pairs"
            | "antipairs"
            | "permutations"
            | "combinations"
            | "cross"
            | "zip"
            | "roundrobin"
            | "head"
            | "tail"
            | "skip"
            | "append"
            | "prepend"
            | "set"
            | "bag"
            | "mix"
            | "end"
            | "splice"
    )
}

/// How builtin routine `name` reads a hyper or race sequence passed to it: one
/// that takes its arguments in a `*@` slurpy caches the sequence, one that
/// calls the method of its name consumes it (rakudo 2026.11).
// Cost: O(1).
fn function_hyper_read(name: &str) -> crate::value::HyperRead {
    use crate::value::HyperRead;
    if matches!(
        name,
        "slip" | "sort" | "reverse" | "join" | "set" | "bag" | "mix" | "rotate"
    ) {
        HyperRead::Cache
    } else {
        HyperRead::Iterator
    }
}

/// Whether `value` is a `Seq` whose source an earlier read already took.
// Cost: O(1).
fn is_consumed_seq(value: &Value) -> bool {
    value.is_seq_value() && matches!(value.view(), ValueView::Seq(body) if body.is_consumed())
}

/// [`crate::runtime::Interpreter::is_unread_seq`], or a named argument whose value is one.
// Cost: O(1).
pub(crate) fn is_gather_arg(value: &Value) -> bool {
    crate::runtime::Interpreter::is_unread_seq(value)
        || (value.is_any_pair_value()
            && matches!(value.view(), ValueView::Pair(_, inner) if crate::runtime::Interpreter::is_unread_seq(inner)))
}

/// How a builtin routine reads a plain gather argument, measured against
/// Rakudo (`t/collections/lazy-seq/gather-builtin-args.t` pins each row).
#[derive(Clone, Copy)]
enum GatherRead {
    /// The routine is handed the Seq itself and reads no element (`list`).
    Pass,
    /// The routine streams its input, so an infinite gather works, and
    /// consumes the Seq (`first`, `zip`, `map`): the coroutine is stolen, the
    /// ADR-11678 §2.3 steal.
    Stream,
    /// As `Stream` for a gather. An iterator is passed on unread: the routine
    /// reads it row by row, some of it more than once (`cross`).
    Rows,
    /// The routine iterates the Seq whole and consumes it (`sum`, `max`,
    /// `unique`, `classify`): a later read throws `X::Seq::Consumed`.
    Consume,
    /// The routine reads the elements through the Seq's cache (`elems`,
    /// `join`, `sort`, `set`, every `Str`/`Numeric` coercion): pulled whole,
    /// left readable.
    Cache,
}

/// [`GatherRead`] for builtin routine `name`. Unlisted routines read through
/// the cache, which keeps the Seq readable and gives the pure builtins the
/// elements.
// Cost: O(1).
fn builtin_gather_read(name: &str) -> GatherRead {
    match name {
        // `cache` returns a List that pulls the gather as it is read.
        // `slip` slips a gather as a lazy tail (`Interpreter::gather_slip`).
        // Each target of a list assignment pulls what it takes.
        "__mutsu_list_assign_rhs" => GatherRead::Pass,
        "list" | "item" | "defined" | "push" | "unshift" | "cache" | "slip" => GatherRead::Pass,
        "zip" | "cross" | "roundrobin" | "flat" => GatherRead::Rows,
        "first" | "map" | "grep"
        // `map`, `grep` or `first` over one scalar.
        | "__mutsu_scalar_source_callback" => GatherRead::Stream,
        "sum" | "min" | "max" | "minmax" | "unique" | "repeated" | "squish" | "pick" | "roll"
        | "classify" | "categorize" | "produce" | "reduce" | "keys" | "values" | "kv" | "pairs"
        | "permutations" | "combinations" | "append" | "prepend" => GatherRead::Consume,
        _ => GatherRead::Cache,
    }
}

/// [`GatherRead`] for built-in method `method` on `target`, measured against
/// Rakudo (`t/collections/lazy-seq/gather-receiver-args.t`). Unlisted methods
/// read through the cache.
// Cost: O(1).
fn method_gather_read(target: &Value, method: &str) -> GatherRead {
    match method {
        // `List.new(g)` stores the Seq as one element, unread.
        "new" if matches!(target.view(), ValueView::Package(name) if name == crate::sym!("List")) => {
            GatherRead::Pass
        }
        // `Supply.from-list` pulls the gather itself, so that a gather that
        // dies quits the supply; `polymod` pulls only the divisors the
        // decomposition reaches, leaving the Seq readable, and `rotor` the
        // sizes of the lists it makes.
        "push" | "unshift" | "from-list" | "polymod" | "rotor" => GatherRead::Pass,
        "new" | "append" | "prepend" => GatherRead::Consume,
        _ => GatherRead::Cache,
    }
}
