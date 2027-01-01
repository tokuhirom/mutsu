use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// A finite `gather`/`take` or finite-endpoint closure sequence held as an
    /// element (of a list literal, or of a slice adverb's result row) is run
    /// now and stands as the `Seq` of its values, the way an eager list
    /// literal holds it. `None` for anything else, including an unbounded
    /// `... *` sequence, a lazy pipeline and a `lazy`-marked list, which stay
    /// lazy. What the body dies with is the caller's to raise.
    // Cost: O(e), e = elements the sequence produces.
    pub(crate) fn force_finite_lazy_element(
        &mut self,
        val: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::LazyList(ll) = val.view() else {
            return Ok(None);
        };
        let finite = (ll.coroutine.is_some()
            && ll.sequence_spec.is_none()
            && ll.scan_spec.is_none()
            && ll.lazy_pipe.is_none())
            || ll.has_finite_closure_endpoint();
        let preserved = matches!(
            ll.env
                .get("__mutsu_preserve_lazy_on_array_assign")
                .map(Value::view),
            Some(ValueView::Bool(true))
        );
        if !finite || preserved {
            return Ok(None);
        }
        self.force_lazy_list_vm(&ll)
            .map(|items| Some(Value::seq(items)))
    }

    /// ADR-0049 (slices 1-2): a real `Array`/`Hash` element is a `Scalar`
    /// container, and a `Scalar` cannot hold `Nil` -- storing `Nil` into one
    /// restores the *owning container's own* default (`is default(...)` ->
    /// native element zero -> declared element type object -> `Any`, exactly
    /// `Interpreter::typed_container_default`). Call this once per container
    /// right after it is fully built (and, for a typed/`.new` construction,
    /// after `tag_container_metadata` has attached its type info), so a
    /// nested literal decays inside-out (`[[Nil]] eqv [[Any]]` — ADR-0049
    /// S1.5): the inner array's own construction op already ran this hook
    /// before the outer one sees it.
    ///
    /// A no-op for anything `typed_container_default` cannot decay -- `List`,
    /// `Seq`, and other non-container values, whose elements are not
    /// `Scalar`s and legitimately keep a stored `Nil` (ADR-0049 S1.4 I1-I3).
    pub(crate) fn decay_nil_container_elements(&mut self, mut value: Value) -> Value {
        let default = self.typed_container_default(&value);
        if default.is_nil() {
            return value;
        }
        // Only a container that actually holds a `Nil` is rewritten. The
        // `make_mut` below deep-copies a shared backing store, so running it
        // unconditionally detached every store of an EXISTING container from
        // its other holders -- `$obj.w = %src` stored a copy of `%src` and a
        // later `%src<y> = 2` never showed through the attribute (#9041).
        let has_nil = match value.view() {
            ValueView::Array(items, _) => items.iter().any(Value::is_nil),
            ValueView::Hash(h) => h.map.values().any(Value::is_nil),
            _ => false,
        };
        if !has_nil {
            return value;
        }
        let decayed_array = value
            .with_array_mut(|items, _kind| {
                // `default` is the node's own (`typed_container_default`
                // answers an Array from the store primitive).
                crate::gc::Gc::make_mut(items).decay_nil_elems_to(&default);
            })
            .is_some();
        if !decayed_array {
            value.with_hash_mut(|items| {
                let data = crate::gc::Gc::make_mut(items);
                for v in data.map.values_mut() {
                    if v.is_nil() {
                        *v = default.clone();
                    }
                }
            });
        }
        value
    }

    // Cost: O(n + k), n = operands, k = eager elements.
    pub(super) fn exec_make_array_op(
        &mut self,
        code: &CompiledCode,
        n: u32,
        is_real_array: bool,
        deferred: &[usize],
    ) -> Result<(), RuntimeError> {
        let n = n as usize;
        let start = self.stack.len() - n;
        let raw: Vec<Value> = self.stack.drain(start..).collect();
        let mut elems = Vec::with_capacity(raw.len());
        // Indices into `elems` of genuinely lazy lists a `|` slipped in
        // (`(1, |[\*] 1..*)`): they are part of this list's own sequence, so
        // the literal becomes a lazy concatenation instead of a List holding
        // them as items.
        let mut lazy_slots: Vec<usize> = Vec::new();
        // A comma list that splices no Slip keeps a raw `VMArray` as its
        // storage, as Rakudo's `infix:<,>` does; one that flattens a Slip in
        // reifies through an `IterationBuffer` (ADR-12700 §3.2).
        let mut spliced_slip = false;
        let mut sources = deferred.iter().peekable();
        for (i, val) in raw.into_iter().enumerate() {
            if sources.peek() == Some(&&i) {
                sources.next();
                lazy_slots.push(elems.len());
                elems.push(val);
                continue;
            }
            // `[s]` iterates its one Seq, as `my @a = s` does.
            let val = if is_real_array && n == 1 {
                // `[1 .. $obj]` lists its one Range.
                // `[@a]` of an array with a lazy tail is lazy too, as
                // `my @b = @a` is.
                if let ValueView::Array(_, kind) = val.view()
                    && !kind.is_itemized()
                    && let Some(view) = Self::lazy_array_view(&val)
                {
                    self.stack.push(Value::lazy_tailed_array(view));
                    return Ok(());
                }
                match Self::is_object_endpoint_range(&val) {
                    true => self.object_endpoint_range_list(&val)?.unwrap_or(val),
                    false => self.own_seq_for_store(val, '@')?,
                }
            } else if is_real_array {
                // An Array has containers of its own (`[f()]` of an `is rw`
                // routine).
                val.into_deref()
            } else {
                val
            };
            // A `WrapVarRef`-tagged scalar variable element of a List (`($a, $b)`):
            // store the variable's shared `ContainerRef` cell so the List aliases
            // `$a`'s container and a later mutation is visible when the List is
            // read. A ContainerRef is a scalar item, so it never flattens -- EXCEPT
            // a `Slip`, which is the one value that flattens out of whatever
            // container it was read from, aliased or not (issue #8465). A `Slip`
            // splices its contents into the list right now, so there is nothing
            // left to alias afterward. (Only Lists carry this tag -- bracket
            // arrays `[...]` decontainerize.)
            if let ValueView::VarRef {
                name: source_name,
                value: inner,
                ..
            } = val.view()
            {
                // The variable of a closure arrives as its shared cell.
                let held = inner.deref_container();
                if let ValueView::Slip(items) = held.view() {
                    spliced_slip = true;
                    crate::vm::vm_helpers_lazy_adaptor_build::extend_with_slip_items(
                        &mut elems,
                        &mut lazy_slots,
                        &items,
                    );
                    continue;
                }
                let source_sym = source_name;
                let source_name = source_name.resolve();
                let inner = inner.clone();
                // A readonly scalar binding (`my $b := "lit"`, sigilless, a
                // non-`is rw` parameter) has no container to alias, so the
                // List holds its value and stays immutable there
                // (`$l[0] = 5` dies), instead of boxing the binding into a
                // fresh writable cell that every later write through the List
                // -- or `substr-rw($b, ...)` -- would land in (#10893).
                if !source_name.starts_with(['@', '%'])
                    && self.name_is_readonly_binding_for(&source_name, Some(source_sym))
                {
                    // A closure's capture of the binding may already be a
                    // shared cell; the List still holds only the value.
                    elems.push(inner.deref_container().hllize_operand());
                    continue;
                }
                let slot_hint = val.varref_slot();
                if let Some(held) = self.aggregate_of_term(source_sym, slot_hint, &inner) {
                    elems.push(held);
                    continue;
                }
                // A `$` variable is a container whatever it holds; one bound
                // to a list or a hash has none.
                let box_references = !source_name.starts_with(['@', '%'])
                    && !inner.is_scalar_leaf()
                    && !self.varref_has_no_container(source_sym, slot_hint);
                let cell = self
                    .capture_var_cell_with(
                        code,
                        &source_name,
                        inner,
                        true,
                        box_references,
                        slot_hint,
                    )
                    .0;
                // List aliasing promotes the scalar's storage into the cell
                // that the loop will write through. Carry the scalar's
                // declared constraint onto that promoted cell; other callers
                // of `capture_var_cell_inner` (notably raw lvalue returns)
                // have different mutability semantics and must not inherit it.
                self.register_slot_cell_constraint(code, slot_hint, &cell, &source_name);
                crate::value::name_container_cell(&cell, &source_name);
                elems.push(cell);
                continue;
            }
            // A hash/array-element read reaches here as a live `ContainerRef` cell
            // too (`%h<a> = slip(5, 6); (1, %h<a>, 2)`), for the same aliasing
            // reason as the `VarRef` case above -- and the same `Slip` exception
            // applies: flatten its contents rather than storing the cell whole.
            if let ValueView::ContainerRef(_) = val.view() {
                let inner = val.deref_container();
                if let ValueView::Slip(items) = inner.view() {
                    spliced_slip = true;
                    crate::vm::vm_helpers_lazy_adaptor_build::extend_with_slip_items(
                        &mut elems,
                        &mut lazy_slots,
                        &items,
                    );
                    continue;
                }
            }
            // An element that does not exist yet (`(%h<z>, 1)`): an item of the
            // List is a container the first write creates.
            if !is_real_array && val.is_hash_entry_ref_value() {
                elems.push(val.into_container_ref());
                continue;
            }
            // Reify a not-yet-read Seq source (deferred Iterator or
            // IO::Handle.lines — ADR-0034) into an eager array element.
            // A plain gather in a List literal stays an unread Seq element: it
            // may be infinite, and Rakudo does not run it until it is read
            // (ADR-11678). So does a not-yet-run `.map`/`.grep`: rakudo's
            // List holds the Seq, and `((1..2).map({ say $_ }), 3);` prints
            // nothing until an element is read (#17749).
            let val = if let ValueView::Seq(body) = val.view()
                && body.needs_touch()
                // A `$` variable's Seq is one item of the List, unread.
                && (is_real_array || !body.view().is_item())
                && (is_real_array || !(body.is_gather_source() || body.is_map_grep_source()))
                // Among the elements of an Array it is an element too, and may
                // have no end (`[0, (1..Inf, 5).flat]`).
                && !(is_real_array
                    && n > 1
                    && (body.is_gather_source() || body.is_map_grep_source()))
                // A `Seq.new($iterator)` over a lazy iterator may never end:
                // the element stays unread, as in Rakudo.
                && !crate::builtins::method_table::seq_touch::lazy_unpulled_iterator(self, &body)?
            {
                // Holding the Seq reads nothing of it: the first call that
                // iterates the element still consumes it.
                let body = std::sync::Arc::clone(&body);
                if !body.is_consumed() {
                    body.pull(|source, out| {
                        out.reads_values = is_real_array;
                        self.pull_seq_source_listing(source, out)
                    })?;
                }
                val.clone()
            } else if is_real_array && let Some(forced) = self.force_finite_lazy_element(&val)? {
                // Array literals (`[...]`) are eager: a finite gather/take or
                // finite-endpoint closure sequence must run now so its elements
                // materialize. Unbounded `... *` sequences and lazy pipelines
                // stay lazy; a `lazy`-marked list stays lazy too.
                forced
            } else {
                // A raw BOOT scalar box is its high-level value once it is a
                // list element (#12881).
                val.hllize_operand()
            };
            match val.view() {
                ValueView::Slip(items) => {
                    spliced_slip = true;
                    let spliced_at = elems.len();
                    crate::vm::vm_helpers_lazy_adaptor_build::extend_with_slip_items(
                        &mut elems,
                        &mut lazy_slots,
                        &items,
                    );
                    if is_real_array {
                        // An Array holds copies of the slipped elements.
                        for item in &mut elems[spliced_at..] {
                            *item = std::mem::replace(item, Value::NIL).into_copied_element();
                        }
                    }
                }
                ValueView::Array(_, kind) if kind.is_itemized() => elems.push(val),
                // An item-view Seq (`$s.item`, ADR-21448 D3) is one element too.
                ValueView::Seq(body) if body.view().is_item() => elems.push(val),
                // Scalar-wrapped values (.item / $()) are never flattened.
                ValueView::Scalar(_) => elems.push(val),
                // Set/Bag/Mix are Iterable but NOT Positional, so they do not
                // flatten in list context (unlike a List/Array/Seq/Range, and
                // unlike a Hash, which does flatten to its pairs). A single
                // `[set(1,2)]` therefore keeps the Set whole as one element.
                // (Matches raku and `flat(set(...))`; `value_to_list` would
                // otherwise decompose it into its key/True pairs.)
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => elems.push(val),
                // Buf/Blob are Positional but NOT Iterable, so the one-arg
                // flatten rule keeps them whole too: `[$str.encode]` is one
                // element, even though `.list`/`.rotor`/`for` yield the bytes.
                ValueView::Instance { attributes, .. }
                    if crate::value::value_buf::has_buf_elems(&attributes) =>
                {
                    elems.push(val)
                }
                // A Uni (and its NFC/NFD/NFKC/NFKD forms) is Positional but NOT
                // Iterable, so it takes the same one-arg-flatten exemption as
                // Buf/Blob above: `["a".NFC]` keeps the Uni whole as one
                // element, even though `for`/`.map` iterate its codepoints
                // (`Interpreter::value_to_list`, which flattens it, is used by
                // those iteration paths, not by this literal's per-element
                // decision).
                ValueView::Uni(..) => elems.push(val),
                // A Capture is not Iterable: `[\(:or[...])]` holds one Capture
                // element, not its (possibly empty) positionals.
                ValueView::Capture { .. } => elems.push(val),
                // A single infinite *integer* range (`[1..Inf]`, `[1..*]`,
                // `[^Inf]`, `[0..^*]`) keeps the `[...]` array lazy: build the
                // same reify-on-demand lazy array `my @a = 1..Inf` produces, so
                // `.is-lazy` is True and `.elems` throws `X::Cannot::Lazy`
                // instead of materializing a MAX_RANGE_EXPAND-capped finite
                // prefix. (n == 1 guarantees this is the whole array.)
                _ if is_real_array
                    && n == 1
                    && let Some(lazy) = runtime::utils::infinite_range_to_lazy_array(&val) =>
                {
                    self.stack.push(lazy);
                    return Ok(());
                }
                // A single genuinely-*infinite* lazy list (an infinite `...`
                // sequence like `[1,2,3...*]` / `[-Inf...Inf]`, or a lazy map/grep
                // pipe over an infinite source) keeps the `[...]` array lazy,
                // exactly as `my @a = 1,2,3...*` does: `.is-lazy` is True and
                // `.elems` throws `X::Cannot::Lazy` instead of eagerly materializing
                // (which would hang or truncate to the seed cache). Mirrors the
                // infinite-int-range arm above for the sequence/pipe case. So does
                // a finite list marked `lazy` (`[lazy 1, 2]`) not yet read to its
                // end.
                ValueView::LazyList(ll)
                    if is_real_array
                        && n == 1
                        && (ll.is_lazy_infinite() || ll.is_lazy_marked() && ll.is_lazy_now()) =>
                {
                    // An Array whose lazy tail is the list (ADR-19760).
                    self.stack
                        .push(Value::lazy_tailed_array_of(crate::value::LazyList::clone(
                            &ll,
                        )));
                    return Ok(());
                }
                // In bracket-array literals (`[...]`), a single element is in
                // list context and should flatten one level (e.g. `[2..6]`,
                // `[@a]`, `[(1,2,3)]`), while multi-element forms keep each
                // element itemized (e.g. `[(1,2),(3,4)]`).
                _ if is_real_array && n == 1 => {
                    // A single user Iterable instance reifies through its own
                    // `iterator` method, exactly like `my @a = $iterable`
                    // (`[ $csv.error_diag ]` lists CSV::Diag's six fields —
                    // Text::CSV t/80_diag.t). Multi-element forms keep the
                    // instance whole, matching raku. (A Buf/Blob instance has
                    // no user `iterator`, so it takes its dedicated arm above.)
                    // One held in a `$` is one element.
                    if matches!(val.view(), ValueView::Instance { .. })
                        && !val.instance_is_itemized()
                        && let Some(items) = self.try_iterable_instance_items(&val)?
                    {
                        elems.extend(items);
                    } else if let ValueView::LazyList(ll) = val.view()
                        && (ll.lazy_pipe.is_some() && !ll.coercion_keeps_pipe_lazy()
                            || ll.is_unfinished_pull())
                    {
                        // A finite lazy map/grep pipe (`[ $gather.map: ... ]`)
                        // and a list that pulls a channel or a supply
                        // (`[ $channel.list ]`) have produced nothing yet, and
                        // `value_to_list` only reads the cache: pull it now, as
                        // `my @a = $pipe` does.
                        elems.extend(self.force_lazy_list_vm(&ll)?);
                    } else {
                        // An Array holds copies of the listed elements.
                        let val = self.take_hyper_seq(val)?;
                        elems.extend(
                            crate::value::quanthash_weights::value_to_plain_list(&val)
                                .into_iter()
                                .map(Value::into_copied_element),
                        );
                    }
                }
                _ => elems.push(val),
            }
        }
        if !lazy_slots.is_empty() {
            let lazy = Self::lazy_literal_with_slipped_tail(elems, &lazy_slots, is_real_array);
            self.stack.push(if deferred.is_empty() {
                lazy
            } else {
                Self::spliced_list_view(lazy)
            });
            return Ok(());
        }
        let result = if is_real_array {
            // A real `[...]` element is a fresh container holding a copy:
            // a read-only parameter cell (`[id("w")]`) is its value (#21444).
            Value::real_array(
                elems
                    .into_iter()
                    .map(Value::without_readonly_cell)
                    .collect(),
            )
        } else if spliced_slip {
            Value::array(elems)
        } else {
            Value::comma_list(elems)
        };
        // ADR-0049: decay a stored `Nil` element to the array's own default.
        // A no-op for the `List` (non-real) branch above, since
        // `typed_container_default` returns `Nil` (meaning "no decay") for a
        // non-real-array container.
        let result = self.decay_nil_container_elements(result);
        // ADR-0040 slice 2: a real `[...]` literal's elements are `Scalar`
        // containers, so aggregates itemize; a `(...)` List literal's are not
        // (§1.6), which `itemize_real_array_elements` discriminates by kind.
        // Applied AFTER the per-element one-arg/Slip flattening decision
        // above, so arity is untouched (§2 part 3).
        let result = runtime::utils::itemize_real_array_elements(result);
        // The Proxy half of the same boundary: a real `[...]` literal's
        // elements are containers, so an element `Proxy` FETCHes on the way in
        // (a `(...)` List's elements are not, and keep theirs).
        let result = self.fetch_proxy_container_elements(result)?;
        self.stack.push(result);
        Ok(())
    }

    /// `[$slip]`: when the one operand of `[...]` is a Slip that a Scalar
    /// holds, it is one element. Whether the array was made.
    // Cost: O(1).
    pub(super) fn real_array_of_itemized_slip(&mut self) -> bool {
        let Some(slip) = self.stack.pop_if(|v| v.slip_is_itemized()) else {
            return false;
        };
        self.stack
            .push(Value::real_array(vec![slip.with_slip_itemized(false)]));
        true
    }

    /// Like `exec_make_array_op` with `is_real_array=true` but never flattens
    /// single elements. Used for bracket arrays with trailing comma (`[x,]`)
    /// and for `[$scalar]` / `[$%h]` to prevent hash/array flattening.
    pub(super) fn exec_make_array_no_flatten_op(&mut self, n: u32) -> Result<(), RuntimeError> {
        let n = n as usize;
        let start = self.stack.len() - n;
        let raw: Vec<Value> = self.stack.drain(start..).collect();
        let mut elems = Vec::with_capacity(raw.len());
        for val in raw {
            match val.view() {
                // ... of copies of the slipped elements.
                ValueView::Slip(items) => {
                    elems.extend(items.iter().cloned().map(Value::into_deref))
                }
                // ADR-0049 slice 1: a bare `Nil` is a real element here, not a
                // List-context no-op -- it decays to the array's own default
                // below (`[Nil,].elems` is `1`, not a silently dropped `0`).
                _ => elems.push(val.hllize_operand().without_readonly_cell()),
            }
        }
        let result = Value::real_array(elems);
        let result = self.decay_nil_container_elements(result);
        // ADR-0040 slice 2: see `exec_make_array_op`.
        let result = runtime::utils::itemize_real_array_elements(result);
        // The Proxy half of the same boundary: a real `[...]` literal's
        // elements are containers, so an element `Proxy` FETCHes on the way in
        // (a `(...)` List's elements are not, and keep theirs).
        let result = self.fetch_proxy_container_elements(result)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_make_hash_op(&mut self, n: u32) -> Result<(), RuntimeError> {
        let n = n as usize;
        let start = self.stack.len() - n * 2;
        let items: Vec<Value> = self.stack.drain(start..).collect();
        let result = self.make_hash_of_kv(&items)?;
        self.stack.push(result);
        Ok(())
    }

    /// The Hash `MakeHash` builds from `items`, keys and values alternating
    /// (`%(k => v, ...)` as the compiler lowers it).
    // Cost: O(n), n = items, plus a type-object key's `.Str` and a Proxy
    // value's FETCH.
    pub(super) fn make_hash_of_kv(&mut self, items: &[Value]) -> Result<Value, RuntimeError> {
        let mut map = ValueMap::default();
        for pair in items.chunks(2) {
            // A bare type-object key (`%(Int, 1)`) stringifies to "" with the
            // Rakudo "uninitialized value in string context" warning (or a user
            // `.Str`/`.Stringy`), matching the `my %h = (Int, 1)` list path.
            let key = if Self::key_runs_str(&pair[0]) {
                self.plain_hash_key(&pair[0])?
            } else {
                Value::hash_key_encode(&pair[0])
            };
            // ADR-0040 slice 2: a `%(...)` literal's values are `Scalar`
            // containers, so an aggregate value itemizes on the way in.
            // They are new containers: `{ v => (@a[0] := $x) }` copies `$x`.
            let val = pair[1].deref_container().itemize_for_element_store();
            map.insert(key, val);
        }
        let result = self.decay_nil_container_elements(Value::hash(map));
        // The Proxy half of the same boundary: a Hash value is a `Scalar`
        // container, so a `Proxy` stored as one FETCHes on the way in.
        self.fetch_proxy_container_elements(result)
    }

    /// Build a Hash from N Pair values on the stack (from `%(k=>v, ...)` syntax).
    pub(super) fn exec_make_hash_from_pairs_op(&mut self, n: u32) -> Result<(), RuntimeError> {
        let n = n as usize;
        let start = self.stack.len() - n;
        let items: Vec<Value> = self.stack.drain(start..).collect();
        let mut map = ValueMap::default();
        for item in items {
            match item.view() {
                // ADR-0040 slice 2: a `%(...)` literal's values are `Scalar`
                // containers, so an aggregate value itemizes on the way in.
                ValueView::Pair(k, v) => {
                    let v = v.clone().without_readonly_cell();
                    map.insert(k.clone(), v.itemize_for_element_store());
                }
                // A Junction key (`%( "a"|"b" => 1 )`) threads: it stores the value
                // under each member key (`%h<a> == %h<b> == 1`), not under the
                // junction's stringification. Matches Rakudo.
                ValueView::ValuePair(k, v) => {
                    let v = v
                        .clone()
                        .without_readonly_cell()
                        .itemize_for_element_store();
                    for kk in crate::runtime::utils::hash_pair_keys(k) {
                        map.insert(self.plain_hash_key(&kk)?, v.clone());
                    }
                }
                _ => {
                    // Non-pair values: use stringified value as key mapped to True
                    map.insert(item.to_string_value(), Value::TRUE);
                }
            }
        }
        let result = self.decay_nil_container_elements(Value::hash(map));
        // The Proxy half of the same boundary: a Hash value is a `Scalar`
        // container, so a `Proxy` stored as one FETCHes on the way in.
        let result = self.fetch_proxy_container_elements(result)?;
        self.stack.push(result);
        Ok(())
    }

    /// Box the local scalar variable `name` into a shared `ContainerRef` cell and
    /// return that cell, so a Capture positional built from `\($name)` aliases the
    /// variable's container (`$c[0]++` writes through to `$name`). If the variable
    /// is not a local slot in this frame (or is already a cell), fall back to the
    /// captured `inner` value / existing cell. Mirrors `box_captured_lexicals`.
    pub(super) fn capture_var_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        self.capture_var_cell_inner(code, name, inner, false, slot_hint)
    }

    /// [`Self::capture_var_cell`] with `box_type_objects` set: a Pair built from
    /// `key => $var` must alias `$var` even when `$var` is an *uninitialized*
    /// declared scalar holding a bare type object, because that is still a
    /// container in raku and `$p.value = X` writes through to it.
    pub(crate) fn capture_var_cell_boxing_type_objects(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        let cell = self.capture_var_cell_inner(code, name, inner, true, slot_hint);
        crate::value::name_container_cell(&cell, name);
        cell
    }

    pub(super) fn capture_var_cell_inner(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        box_type_objects: bool,
        slot_hint: Option<u32>,
    ) -> Value {
        self.capture_var_cell_located(code, name, inner, box_type_objects, slot_hint)
            .0
    }

    /// [`Self::capture_var_cell_inner`], also answering whether the name
    /// resolved to a local slot of this frame. A slot holding a reference
    /// value (`Array`/`Instance`/...) is handed back unboxed, which a caller
    /// cannot tell apart from the no-slot fallback by the value alone.
    // Cost: O(l), l = locals of the frame (the by-name slot fallback).
    pub(super) fn capture_var_cell_located(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        box_type_objects: bool,
        slot_hint: Option<u32>,
    ) -> (Value, bool) {
        self.capture_var_cell_with(code, name, inner, box_type_objects, false, slot_hint)
    }

    /// The shared cell an `is rw` parameter binds for a `$`-scalar argument
    /// (`f($h)` with `sub f($p is rw)`): [`Self::capture_var_cell_inner`] with
    /// `box_type_objects`, and ALSO boxing a slot that holds a reference value
    /// (a `Hash`, `Array`, `List`, object). Raku gives every `$` variable a
    /// Scalar container whatever it holds, so `my $h = {}; f($h)` aliases that
    /// container and `$p = 5` replaces the Hash in `$h` (#11077). List
    /// aliasing must not box those (`($h,)` keeps the item), so only the rw
    /// binding sites ask for it, and only for a `$`-shaped name: an `@`/`%`
    /// variable IS its aggregate and has no Scalar to alias.
    // Cost: O(l), l = locals of the frame (the by-name slot fallback).
    pub(crate) fn capture_rw_arg_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        let box_references = !name.starts_with(['@', '%']);
        // The container of another variable the program bound `name` to does
        // not take this one's name.
        let rebound = slot_hint.is_some_and(|slot| self.slot_is_rebound(code, slot as usize, name));
        let cell = self
            .capture_var_cell_with(code, name, inner, true, box_references, slot_hint)
            .0;
        // The parameter aliases the caller's container, whose descriptor names
        // the caller's variable: `$x.VAR.name` in the callee is `$a` (#11196).
        // A cell named already keeps its name, so the alias-root walk (an env
        // probe, and a chain walk for a sigilless alias) runs only for an
        // unnamed one.
        if !rebound
            && matches!(cell.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none())
        {
            crate::value::name_container_cell(&cell, &self.resolve_alias_root(name));
        }
        cell
    }

    /// The container of the variable `name` as a Pair or a List that is built
    /// from it holds it: with the variable's own type and default.
    // Cost: O(l), l = locals of the frame, plus the type lookups by name.
    pub(super) fn held_variable_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        let cell = self.capture_rw_arg_cell(code, name, inner, slot_hint);
        self.type_variable_cell(&cell, name);
        cell
    }

    /// The element `\($name)` captures: the variable's container
    /// ([`Self::capture_rw_arg_cell`]), carrying the variable's own type and
    /// default, which a store through the Capture obeys (#23222).
    // Cost: O(l), l = locals of the frame, plus the type lookups by name.
    pub(super) fn captured_var_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        let cell = self.capture_rw_arg_cell(code, name, inner, slot_hint);
        self.type_variable_cell(&cell, name);
        cell
    }

    /// The container `substr-rw` writes into when it is called on the variable
    /// `name`, or the variable's `value` when no container holds it (an `@` or
    /// `%` variable, a readonly binding).
    // Cost: O(l), l = locals of the frame, plus the type lookups by name.
    pub(crate) fn substr_rw_variable_cell(
        &mut self,
        code: &CompiledCode,
        name: &str,
        value: Value,
    ) -> Value {
        if name.starts_with(['@', '%', '&'])
            || self.name_is_readonly_binding_for(name.trim_start_matches('$'), None)
        {
            return value;
        }
        let cell = self.captured_var_cell(code, name, value.clone(), None);
        if cell.is_container_ref() {
            return cell;
        }
        // Not a local of this frame: a captured outer scalar.
        let Some(outer) = self.capture_outer_scalar_cell(name) else {
            return value;
        };
        self.type_variable_cell(&outer, name);
        outer
    }

    /// Give the cell of the scalar `name` the variable's own type and default,
    /// unless it has a type.
    // Cost: O(1) type lookups by name.
    pub(super) fn type_variable_cell(&mut self, cell: &Value, name: &str) {
        if let ValueView::ContainerRef(container) = cell.view()
            && !name.starts_with(['@', '%'])
            && crate::value::lookup_container_constraint(&container).is_none()
        {
            if name.starts_with('&') {
                // The `$x` that `my &c := $x` is bound to takes anything.
                if container
                    .descriptor_name()
                    .is_some_and(|own| !own.as_str().starts_with('&'))
                {
                    return;
                }
                // A `&` variable holds nothing but code.
                let ty = self.var_type_constraint(name);
                let ty = ty.as_deref().unwrap_or("Callable");
                crate::value::register_container_constraint_named(&container, ty, name);
                self.register_container_cell_default_for_name(&container, name);
                return;
            }
            let bare = name.strip_prefix('$').unwrap_or(name);
            if let Some(ty) = self
                .running_baked_scalar_type(bare)
                .or_else(|| self.var_type_constraint(bare))
            {
                let display = format!("${bare}");
                crate::value::register_container_constraint_named(&container, &ty, &display);
            }
            self.register_container_cell_default_for_name(&container, bare);
        }
    }

    /// The container the captured variable `name` has already, `None` when it
    /// is held as a value. [`Self::get_env_with_main_alias`] answers the value
    /// in it, and boxing that puts a second cell inside the container, which
    /// cuts off what is bound to it.
    // Cost: O(d), d = env tiers walked, plus the cells chained in front.
    pub(super) fn captured_scalar_container(&self, name: &str) -> Option<Value> {
        self.unit_lexical_slot(name, None)
            .or_else(|| self.env().get(name).cloned())
            .filter(|held| held.is_container_ref() && !held.container_ref_is_itemized())
            .map(Self::bound_container)
    }

    /// The shared cell of the scalar `name`, for a variable that is not a local
    /// of the running frame (a captured outer lexical `substr-rw` is called
    /// on inside a routine): the env entry is promoted to a `ContainerRef` in
    /// place, so the caller's other holders of the name read the same cell.
    /// `None` when the name is not bound in the env.
    // Cost: O(1) env lookups plus one write.
    pub(crate) fn capture_outer_scalar_cell(&mut self, name: &str) -> Option<Value> {
        if let Some(container) = self.captured_scalar_container(name) {
            return Some(container);
        }
        let current = self.get_env_with_main_alias(name)?;
        if current.is_container_ref() {
            return Some(Self::bound_container(current));
        }
        let cell = current.into_container_ref();
        self.set_env_with_main_alias(name, cell.clone());
        Some(cell)
    }

    /// What another name bound to a variable takes: the container the variable
    /// is bound to, not the binding cell the variable's own frame and its
    /// closures share (`Self::binding_cell_of`), which a `:=` through the
    /// other name would reseat.
    // Cost: O(c), c = binding cells chained in front of the value cell.
    pub(crate) fn bound_container(cell: Value) -> Value {
        match cell.view() {
            ValueView::ContainerRef(arc) if Self::binding_cell_of(&cell).is_some() => {
                Value::container_ref(Self::value_cell_of(&arc))
            }
            _ => cell,
        }
    }

    /// The cell of [`Self::capture_var_binding`], or the container behind it
    /// when that is a binding cell.
    // Cost: O(l), l = locals of the frame (the by-name slot fallback).
    fn capture_var_cell_with(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        box_type_objects: bool,
        box_references: bool,
        slot_hint: Option<u32>,
    ) -> (Value, bool) {
        let (cell, local) = self.capture_var_binding(
            code,
            name,
            inner,
            box_type_objects,
            box_references,
            slot_hint,
        );
        (Self::bound_container(cell), local)
    }

    /// Whether the slot `slot` is one of several variables of its name, and
    /// none that a declaration bound (`my $e := $k`).
    // Cost: O(b), b = bind pairs of the frame, for a name with several slots.
    pub(super) fn bound_name_is_another_slot(&self, code: &CompiledCode, slot: u32) -> bool {
        code.locals_sym
            .get(slot as usize)
            .is_some_and(|&sym| code.local_slots_of(sym).len() > 1)
            && !self
                .local_bind_pairs
                .iter()
                .any(|&(_, target)| target == slot as usize)
    }

    // Cost: O(l), l = locals of the frame (the by-name slot fallback).
    fn capture_var_binding(
        &mut self,
        code: &CompiledCode,
        name: &str,
        inner: Value,
        box_type_objects: bool,
        box_references: bool,
        slot_hint: Option<u32>,
    ) -> (Value, bool) {
        if inner.is_container_ref() {
            return (inner, true);
        }
        if name == "_"
            && let Some(cell) = self.capture_topic_element(code, &inner)
        {
            return (cell, true);
        }
        // The implicit topic bound to a bare (unitemized) List/Array/Hash
        // aliases the value itself -- it has no Scalar of its own -- so
        // `{ Pair.new('k', $_) }.((1, 2))` holds the plain list, not a
        // `$(1, 2)` item. Boxing it into a cell would itemize it (#12518).
        if name == "_"
            && (!crate::vm::vm_run_loop::topic_holds_scalar(&inner)
                || matches!(inner.view(), ValueView::Seq(..)))
        {
            return (inner, false);
        }
        // `($!name, $x)`: an attribute's container is the invocant's own
        // attribute cell. Boxing the method frame's slot instead made a
        // private copy and published it under `!name` in the env, where a
        // nested call of the same class on ANOTHER invocant read it back as
        // its own `$!name`.
        if let Some(attr) = name.strip_prefix('!')
            && !attr.is_empty()
            && attr
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
            && let Some(cell) = self.try_promote_attr_container_named(code, attr)
        {
            return (cell, true);
        }
        // An `is raw`/`is rw` PARAMETER's own local slot may already hold the
        // caller's real shared cell: `bind_function_args_values`'s
        // `rw_shared_cell_key` mechanism boxes it there at call time so the
        // param, the caller's variable, and any relayed alias observe one
        // container (todo/tickets/is-raw-param-container-identity.md). That
        // bind ALSO registers a `__mutsu_sigilless_alias::` entry (for a
        // possible later `:=` through the param) pointing at the CALLER's
        // source name -- which is never a local of THIS frame. Consulting the
        // alias root below before checking the untouched slot would discard
        // `slot_hint` (belonging to the param's own name) and search for the
        // caller's name instead, find no local, and fall through to boxing a
        // brand-new, disconnected cell. Check the original name's own slot
        // first: if it is already a container ref, it unambiguously IS the
        // right cell to reuse, regardless of what any alias entry says.
        if let Some(hint) = slot_hint
            && hint != u32::MAX
            && code.locals.get(hint as usize).map(String::as_str) == Some(name)
            && is_lvalue_container_value(&self.locals[hint as usize])
        {
            return (self.locals[hint as usize].clone(), true);
        }
        // A `:=`-bound scalar shares its binding root's container, so it must box
        // into the SAME cell (`$c := $b; $a, $b X=:= $c, $d` has exactly one True
        // pair — `$b =:= $c`). The bind is tracked by name
        // (`__mutsu_sigilless_alias::`), so resolve the root and box its slot;
        // both `($a,$b)` (boxing `b`) and `($c,$d)` (boxing `c`→root `b`) then
        // share `b`'s cell regardless of construction order. Unbound names
        // resolve to themselves at the cost of one env lookup.
        // The entry goes by name: one that a same-named variable of an inner
        // block left (`my $e; for ^2 { my $e := $k }; ($e, 2)`) is not this
        // variable's.
        let root = if slot_hint.is_some_and(|hint| self.bound_name_is_another_slot(code, hint)) {
            name.into()
        } else {
            self.resolve_alias_root(name)
        };
        let use_hint = root == name;
        let name: &str = &root;
        // Prefer the compile-time-resolved slot from the `WrapVarRef` site:
        // shadow slots give several `code.locals` entries the same name, and
        // the by-name `rposition` fallback would pick the LAST one — an inner
        // shadow's (possibly dead) slot — then poison env[name] with a cell
        // holding that slot's stale value (the CSV::Table comment-strip
        // state-sync bug, t/list-alias-shadowed-name.t). `Some(u32::MAX)`
        // means the compiler proved the name is NOT a local of this frame
        // (an env-based loop param, a captured outer) — do not guess a slot
        // by name there either, for the same shadow-collision reason. The
        // hint is dropped when `:=` aliasing redirected the name to a
        // different root variable, and the legacy by-name search remains for
        // VarRefs built without compiler slot info (`slot_hint: None`).
        let idx = match slot_hint {
            Some(hint)
                if use_hint && code.locals.get(hint as usize).map(String::as_str) == Some(name) =>
            {
                Some(hint as usize)
            }
            Some(hint) if use_hint && hint == u32::MAX => None,
            _ => code.locals.iter().rposition(|n| n == name),
        };
        let Some(idx) = idx else {
            // A bare `$` is an anonymous state scalar. It has no compiled local
            // slot, but a List must still hold its container, including when
            // its initial value is the Any type object.
            if name.starts_with("__ANON_STATE#") {
                let cell = self.anon_state_cell(name, inner);
                return (cell, true);
            }
            // The named scalar is not a local of this frame (a captured/outer
            // variable read through the closure env), so there is no slot to box
            // into a shared cell. For List aliasing (`box_type_objects`) the
            // element must still stay a single *itemized* item: a `$`-scalar
            // holding an aggregate does NOT flatten in list/hash context
            // (`my $h = %x; my %c = ($h,)` dies "Odd number", `@a = ($h,)` is one
            // element). Without a cell the write-through alias is unavailable for
            // a captured variable anyway, so itemize the value to preserve the
            // non-flatten semantics (mirrors the old compiler `Itemize` path).
            // A dynamic variable (`($*OUT, $*ERR)`) declared in a caller frame
            // is visible here through the env: its container is that entry,
            // promoted to a shared cell, so a write through the list element
            // reaches the declaring frame (rakudoc's
            // `map { IO::MiddleMan.hijack: $_ }, $*OUT, $*ERR`).
            // The topic is not a local of the mainline either: its container
            // is the env entry, promoted the same way, so a later `$_ = v`
            // shows through a buffer that holds it (#19997).
            if (name.starts_with('*') || name == "_")
                && let Some(cell) = self.capture_outer_scalar_cell(name)
            {
                return (cell, true);
            }
            if box_type_objects {
                return (Self::itemize_value(inner), false);
            }
            return (inner, false);
        };
        if is_lvalue_container_value(&self.locals[idx]) {
            return (self.locals[idx].clone(), true);
        }
        // Only box a plain scalar container; genuine reference values are not
        // re-containerized (mirrors the box-on-capture guard). A bare type object
        // (`Any`) is boxed only for List aliasing (`box_type_objects`), so that
        // distinct uninitialized scalars stay distinct containers.
        let is_reference = matches!(self.locals[idx].view(), ValueView::Proxy { .. })
            || (!box_references
                && matches!(
                    self.locals[idx].view(),
                    ValueView::Array(..)
                        | ValueView::Hash(..)
                        | ValueView::Sub(..)
                        | ValueView::Instance { .. }
                ));
        let is_type_object = matches!(self.locals[idx].view(), ValueView::Package(_));
        // At BEGIN time a unit-mainline scalar has not been initialized yet,
        // so it still holds its type object; its container is boxed all the
        // same, for the declaration to adopt (ADR-19885). A package or class
        // body's own lexical is not the mainline's: the body's run gets a
        // fresh container, as on rakudo (#20022).
        let mainline_begin = code.unit_mainline && self.control.in_begin_time();
        let package_body_slot = mainline_begin && code.is_package_body_own_slot(idx);
        let begin_capture = mainline_begin && !package_body_slot;
        if is_reference || (is_type_object && !box_type_objects && !begin_capture) {
            return (self.locals[idx].clone(), true);
        }
        // The compile-time container of a package body's scalar is not the
        // one the body's run uses: the capture is a cell of its own, holding
        // the value it has now, and the slot is left to the body (#20022).
        if package_body_slot {
            return (self.locals[idx].clone().into_container_ref(), true);
        }
        let cell = self.locals[idx].clone().into_container_ref();
        // A fresh cell made from this frame's own slot of `name` (the alias
        // root, so never an alias's name): the one place an `is rw` argument
        // learns that its caller's variable is an untyped scalar (#12007).
        self.mark_fresh_held_slot_cell_declared_untyped(code, idx, &cell, name);
        self.locals[idx] = cell.clone();
        // The captured local is now a shared `ContainerRef`. It MUST also reach
        // env unconditionally: a later interpreter-side mutation (e.g. `$pair.value
        // = X` writing through the cell) triggers an env->locals resync that would
        // otherwise overwrite the local with a stale by-value env copy, breaking
        // the alias. `flush_local_to_env` only flushes "simple" locals, so set env
        // directly here.
        let sym = code.locals_sym.get(idx).copied();
        // `my $x = 3; $x` in an `EVAL`: the file's `$x` is another variable.
        let hides_unit = self.captured_scalar_container(name).is_some_and(|unit| {
            !unit.with_deref(|held| held.same_binding(&cell.clone().into_deref()))
        });
        match sym {
            Some(sym) if hides_unit => {
                self.env_mut().insert_sym(sym, cell.clone());
            }
            _ => self.set_env_with_main_alias_sym(name, sym, cell.clone()),
        }
        // A BEGIN-time capture of a unit-mainline scalar is the container its
        // declaration fills when the mainline runs (ADR-19885).
        // Only a scalar still in its static state (its declaration has not run)
        // waits for a declaration; a BEGIN's own loop variable already holds
        // its value and keeps its per-iteration container.
        if begin_capture && is_type_object {
            self.lexicals.note_begin_time_cell(&cell, name);
        }
        (cell, true)
    }

    pub(super) fn exec_make_capture_op(
        &mut self,
        code: &CompiledCode,
        n: u32,
        slips: u32,
        readonly: u32,
    ) {
        let n = n as usize;
        let start = self.stack.len() - n;
        let raw: Vec<Value> = self.stack.drain(start..).collect();
        let mut positional = Vec::new();
        let mut named = ValueMap::default();
        for (i, val) in raw.into_iter().enumerate() {
            if let Some(cell) = super::vm_quanthash_weight_source::weight_cell_of_reference(&val) {
                positional.push(cell);
                continue;
            }
            // A `WrapVarRef`-tagged scalar variable positional (`\($a)`): capture
            // the variable's *container* so `$c[0]` aliases `$a` and `$c[0]++`
            // writes through. Box the named local into a shared `ContainerRef`
            // cell (same scope as `$c`, so sharing the slot's cell suffices) and
            // store that cell as the positional element.
            if let ValueView::VarRef {
                name: source_name,
                value: inner,
                ..
            } = val.view()
            {
                let slot_hint = val.varref_slot();
                if let Some(held) = self.aggregate_of_term(source_name, slot_hint, inner) {
                    positional.push(held);
                    continue;
                }
                let source_name = source_name.resolve();
                let inner = inner.clone();
                // A name bound to a value (`for 1, 2 -> \x { \(x) }`) has no
                // container to capture.
                if self.lexicals.readonly_kind(&source_name)
                    == Some(crate::ast::ReadonlyKind::ImmutableValue)
                {
                    positional.push(inner);
                    continue;
                }
                // An uninitialized scalar is a container too: `\($t)` sees a
                // later `$t = 5` (#22808).
                positional.push(self.captured_var_cell(code, &source_name, inner, slot_hint));
                continue;
            }
            match val.view() {
                ValueView::Pair(k, v) => {
                    // A named scalar-var element (`\(:$a)`): the value is a
                    // WrapVarRef-tagged capture — box the named local so `$c<a>`
                    // aliases `$a` and `$c<a>++` writes through.
                    if let ValueView::VarRef {
                        name: source_name,
                        value: inner,
                        ..
                    } = v.view()
                    {
                        let source_name = source_name.resolve();
                        let inner = inner.clone();
                        let slot_hint = v.varref_slot();
                        let cell = self.captured_var_cell(code, &source_name, inner, slot_hint);
                        named.insert(k.clone(), cell);
                    } else {
                        named.insert(k.clone(), v.clone());
                    }
                }
                // NOTE: a bare `Capture` element is NOT flattened -- `\(1, \(2,3))`
                // is a two-element Capture whose second element is a Capture,
                // exactly like any other nested value. Interpolating one is
                // spelled `\(1, |$c)`, and `|` compiles to `MakeSlip`, so it
                // arrives in the arm below. (This arm used to flatten every
                // Capture element on the theory that it came from a slip, which
                // silently dissolved every nested capture literal -- XML's
                // `make-xml('rss', \('channel', \('title', 'x')))` built one
                // flat element instead of a tree.)
                // A Slip that is an item of its own (`\(slip(1, 2))`) stays one.
                ValueView::Slip(items) if i >= 32 || slips & (1 << i) != 0 => {
                    for item in items.iter() {
                        match item.view() {
                            ValueView::Pair(k, v) => {
                                named.insert(k.clone(), v.clone());
                            }
                            _ => positional.push(item.clone()),
                        }
                    }
                }
                _ if i < 32 && readonly & (1 << i) != 0 && !val.is_container_ref() => {
                    let cell = crate::value::ContainerCell::new_readonly_binding(
                        val,
                        crate::ast::ReadonlyKind::Alias,
                    );
                    positional.push(Value::container_ref(crate::gc::Gc::new(cell)));
                }
                // An element that does not exist yet is a container here.
                ValueView::HashEntryRef { eager: false, .. } => {
                    positional.push(val.into_container_ref())
                }
                _ => positional.push(val),
            }
        }
        self.stack.push(Value::capture(positional, named));
    }
}

/// Like `capture_var_cell`, but when `box_type_objects` is set a plain type
/// object (an uninitialized `my $a` holds `Any`) is also boxed into a fresh
/// `ContainerRef` cell. This is required for List container aliasing: four
/// distinct uninitialized `my` scalars must be four distinct containers
/// (`$a, $b X!=:= $c, $d` is all-True), which only holds if each gets its own
/// cell rather than falling back to the shared `Any` type object.
/// A slot value that already IS a storage location: a shared cell, or the
/// deferred hash-entry token a `:=` bind to a not-yet-existent key leaves
/// behind (`$current := $current{$k}`). Capturing such a slot must hand out
/// that location itself rather than box it into a fresh cell — otherwise
/// an lvalue return of the variable (ADR-0059) writes the box, not the
/// entry.
fn is_lvalue_container_value(value: &Value) -> bool {
    value.is_container_ref() || matches!(value.view(), ValueView::HashEntryRef { .. })
}
