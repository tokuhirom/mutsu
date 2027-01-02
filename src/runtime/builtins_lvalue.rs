use super::*;
use crate::value::container_lock::ContainerStructGuard;

impl Interpreter {
    pub(crate) fn sub_call_args_from_value(arg: Option<&Value>) -> Vec<Value> {
        match arg {
            Some(v) => match v.view() {
                ValueView::Array(items, _) => items.to_vec(),
                ValueView::Nil => Vec::new(),
                _ => vec![v.clone()],
            },
            None => Vec::new(),
        }
    }

    /// The key of a Pair built from `key`: `infix:<=>` takes a decontainerized
    /// `Mu $key`, so a `Proxy` key (bare, or reached through an alias cell such
    /// as a `BIND-POS`-bound array slot) is FETCHed down to its value, through
    /// any container a FETCH answers. An element of an array (`[1, [2, 3]] Z=>
    /// 1..2`) is the value it holds. Any other key is kept as given.
    // Cost: O(1) unless a Proxy's FETCH runs; then its FETCH chain, bounded by
    // `auto_fetch_proxy`.
    pub(crate) fn pair_key_fetching_proxy(&mut self, key: Value) -> Result<Value, RuntimeError> {
        // The key of an element that is not there is what a read of it answers.
        let mut key = key;
        key.read_missing_element();
        let inner = key.deref_container();
        if matches!(inner.view(), ValueView::Proxy { .. }) {
            // All the way down: a FETCH may answer another container (a
            // `Proxy` subclass whose FETCH hands back the `Proxy` bound in its
            // slot, annotations' `Binder`), and the key is its value.
            if self.in_lvalue_assignment {
                return Ok(inner);
            }
            self.auto_fetch_proxy(&inner)
        } else if key.is_container_ref() {
            Ok(key)
        } else {
            Ok(key.deitemize_element())
        }
    }

    /// The value a routine that returns no container hands back when its body
    /// ends in a `Proxy` and its return type is to be checked: the Proxy's
    /// FETCH, once. The check and the caller both read that value, as on
    /// rakudo, where the routine decontainerizes its result before the
    /// return-type check. Left as it is, the check FETCHed to look at the
    /// value and the call site FETCHed the Proxy again (#20782). An `is rw` /
    /// `is raw` routine keeps the Proxy, so a write still reaches its STORE.
    // Cost: O(1) + the FETCH body's own work.
    pub(crate) fn fetch_checked_proxy_return(
        &mut self,
        value: Value,
        returns_container: bool,
    ) -> Result<Value, RuntimeError> {
        if returns_container || !value.is_proxy_value() {
            return Ok(value);
        }
        self.auto_fetch_proxy(&value)
    }

    /// `value`, returned by a routine of return type `spec`, out of the
    /// container of the variable it was read from when the type is a native
    /// one: the check then unboxes what it holds (`sub f($p --> int) { $p }`).
    /// An `is rw` / `is raw` routine keeps the container.
    // Cost: O(1).
    pub(crate) fn native_return_operand(
        value: Value,
        spec: Option<&str>,
        returns_container: bool,
    ) -> Value {
        if returns_container
            || !value.is_container_ref()
            || !spec.is_some_and(crate::runtime::box_native::is_native_return_type)
        {
            return value;
        }
        value.deref_container()
    }

    pub(crate) fn maybe_fetch_rw_proxy(
        &mut self,
        result: Value,
        is_rw: bool,
    ) -> Result<Value, RuntimeError> {
        if !is_rw || self.in_lvalue_assignment {
            return Ok(result);
        }
        if let Some((fetcher, storer, subclass, decontainerized)) =
            result.clone().into_proxy_parts()
        {
            if decontainerized {
                return Ok(result);
            }
            if fetcher.is_nil() {
                return Ok(Value::NIL);
            }
            // FETCH receives the Proxy as its `.VAR`, as `auto_fetch_proxy`
            // hands it over.
            let invocant = Value::proxy_parts(fetcher.clone(), storer, subclass, true);
            let fetched = self.call_sub_value(fetcher, vec![invocant])?;
            // A FETCH that is raw may answer another Proxy: the result is what
            // the end of that chain holds. So is the container it answers.
            let fetched = self.auto_fetch_proxy(&fetched)?;
            return Ok(if fetched.is_container_ref() {
                fetched.deref_container()
            } else {
                fetched
            });
        }
        Ok(result)
    }

    /// Auto-FETCH a Proxy value. If the value is a Proxy, call its FETCH callback.
    /// Used when a Proxy-bound variable is read in value context.
    // Cost: O(1) + the FETCH body's own work, per chained Proxy level (at most 16).
    pub(crate) fn auto_fetch_proxy(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        // Tag probe first: a `view()` on a lazy Match would materialize it
        // just to see it is not a Proxy.
        if !value.is_proxy_value() {
            // A `Proxy` returned from a `raw` routine arrives wrapped in the
            // call's container (`+get()` over `sub get() is raw { $proxy }`):
            // read through it and FETCH.
            if value.is_container_ref() {
                let inner = value.deref_container();
                if inner.is_proxy_value() {
                    return self.auto_fetch_proxy(&inner);
                }
            }
            return Ok(value.clone());
        }
        // A native positional reference (`nqp::atposref_*` on native storage,
        // what a typed `CArray`'s `AT-POS` answers) reads its element
        // directly: its FETCH is a built-in routine, and the closure-call
        // machinery below cost ~7.7k Ir per element of `CArray.list` (#16215).
        if let Some(element) = crate::vm::vm_element_reference::fetch_element_ref(value) {
            return Ok(element);
        }
        // A FETCH may itself answer a container: the documented `AT-KEY`
        // override idiom is a `Proxy` whose FETCH defers to the next candidate,
        // which is another `Proxy` over the same element. Reading such an
        // element in value context has to come all the way down to the value,
        // as raku's decontainerization does. Bounded so a pathological
        // self-returning FETCH cannot spin forever.
        let mut current = value.clone();
        for _ in 0..16 {
            let ValueView::Proxy { fetcher, .. } = current.view() else {
                return Ok(current);
            };
            if fetcher.is_nil() {
                return Ok(Value::NIL);
            }
            // FETCH is an ordinary closure call (as in Rakudo): dispatch it
            // through the VM's value-call path, which runs a compiled block
            // against its own captures (shared cells for a lexical the STORE
            // side mutates — substr-rw's `$str`) in O(1) of the caller's frame
            // size. The interpreter carrier (`call_sub_value` with
            // `merge_all`) rebuilt a copy of the whole caller env on every
            // read, an O(L) cost in the reading frame's locals (#9385).
            // FETCH is a READ, so DISCARD every env effect afterwards: a
            // leaked capture would let two map-produced Proxies sharing a
            // captured `$v` name both freeze to the first FETCHed value.
            // FETCH receives the Proxy as its `.VAR` (decontainerized), as
            // `proxy_fetch` hands it over: `nqp::decont($proxy)` inside it is
            // the Proxy object, not another FETCH (AttrX::Mooish's
            // `AttrProxy`).
            let invocant = current.proxy_object();
            let saved_env = self.env.clone();
            let result = self.vm_call_on_value(fetcher.clone(), vec![invocant], None);
            self.env = saved_env;
            // A FETCH that ends in a call to an `is rw` routine answers that
            // routine's container (`FETCH => method { $obj.rw-accessor }`,
            // Tinky's `state` Proxy over `$SELF!state`). A value-context read
            // wants what is IN it: left as the cell, the next method call
            // dispatched on the cell and found none of the value's methods.
            let fetched = result?;
            let contents = match fetched.view() {
                ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) => {
                    // A binding cell holds the container of the rebound
                    // variable (`$sym := X`): read through the whole chain.
                    Some(cell.load().deref_container())
                }
                _ => None,
            };
            let fetched = contents.unwrap_or(fetched);
            // `FETCH => { %h<new> }`: an element that does not exist yet.
            let fetched = if fetched.is_hash_entry_ref_value() {
                fetched.hash_entry_read()
            } else {
                fetched
            };
            if !fetched.is_proxy_value() {
                return Ok(fetched);
            }
            current = fetched;
        }
        Ok(current)
    }

    /// Whether a value is (or contains, one container level deep per recursion
    /// step) a `Proxy` element that a value-context read must FETCH.
    pub(crate) fn value_has_proxy(value: &Value) -> bool {
        value_has_proxy_seen(value, &mut crate::value::ancestor_stack::AncestorStack::new())
    }


    /// The native methods that RENDER their receiver's elements — the ones that
    /// stand in for the per-element `.gist`/`.Str`/`.raku` call Rakudo would
    /// make, and so owe that call's decont (ADR-0040 §9.2).
    ///
    /// This is not a heuristic about user code: it enumerates mutsu's own native
    /// renderers, the natives that inline a per-element method call instead of
    /// dispatching one. A method that hands an element to *user* code instead of
    /// rendering it — `map`, `grep`, `sort`, `for` — is deliberately absent: it
    /// binds the element container, Proxy included (ADR-0045), and resolving
    /// would destroy exactly what it is supposed to pass along.
    pub(crate) fn renders_receiver_elements(method: &str) -> bool {
        matches!(
            method,
            "gist" | "Str" | "Stringy" | "raku" | "join" | "fmt" | "say" | "put" | "note"
        )
    }

    /// The receiver a renderer actually reads. While other threads run, a
    /// copy of the containers in it, so that no thread restructures one that
    /// is being rendered (ADR-0068). For `.gist`, `.say` and `.note` a long list cut down to its rendered head (see
    /// [`crate::runtime::utils::gist_head`]), so the Proxy scan and the render
    /// that follow never walk elements that are not printed. Any other method
    /// gets `target` back unchanged.
    // Cost: O(1) for a method that renders nothing; O(k), k = the rendered head,
    // for a gist; with other threads as `rendered_copy`.
    pub(crate) fn gist_receiver(method: &str, target: Value) -> Value {
        let gist = matches!(method, "gist" | "say" | "note");
        if Self::renders_receiver_elements(method)
            && let Some(copy) = crate::value::container_tree::rendered_copy(&target, gist)
        {
            return copy;
        }
        if gist {
            crate::runtime::utils::gist_head(&target)
        } else {
            target
        }
    }

    /// Whether rendering `value` takes the steps of a full call: the FETCH of a
    /// `Proxy` inside it, or, while other threads run, the copy of its
    /// containers ([`Self::gist_receiver`]).
    // Cost: O(1) for a container while other threads run; else as
    // `holds_nested_proxy`.
    pub(crate) fn renders_through_full_call(value: &Value) -> bool {
        (crate::value::container_lock::multi_mutator_threads_live()
            && (value.is_array_view_value() || value.is_pair_or_hash_value()))
            || Self::holds_nested_proxy(value)
    }

    /// Whether `value` is a *container* holding a `Proxy` somewhere inside it,
    /// as opposed to being a `Proxy` itself.
    ///
    /// This is the gate for ADR-0040 §9.2: rendering a container has to resolve
    /// the Proxies among its elements, while a `Proxy` receiver in its own right
    /// is already deconted by ordinary method dispatch and must keep taking that
    /// path.
    pub(crate) fn holds_nested_proxy(value: &Value) -> bool {
        !value.is_proxy_value() && Self::value_has_proxy(value)
    }

    /// Deep-resolve `Proxy` values for a value-context read: every Proxy —
    /// top-level or inside an Array/List/Seq/Slip/Hash/Pair — is replaced by
    /// its FETCHed value (raku semantics: reading through a container FETCHes;
    /// `((1,2).map({ Proxy.new(...) }).List).raku` renders the values). The
    /// no-Proxy common case is a cheap scan with no allocation. Mirrors
    /// `resolve_bound_array_elements` (the ContainerRef twin), but needs
    /// `&mut self` for the FETCH closure calls.
    pub(crate) fn resolve_proxies_in_value(
        &mut self,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        if !Self::value_has_proxy(value) {
            return Ok(value.clone());
        }
        match value.view() {
            ValueView::Proxy { .. } => {
                let fetched = self.auto_fetch_proxy(value)?;
                // A FETCH may itself return a Proxy-bearing structure.
                self.resolve_proxies_in_value(&fetched)
            }
            // Read through the element's own container cell to reach a `Proxy`
            // bound into it. The cell is dropped from the result, which is what
            // a value-context read does anyway — and only ever happens when
            // there IS a Proxy inside, because `value_has_proxy` above returns
            // the value untouched otherwise. Bounded to one level for the same
            // reason `value_has_proxy` is: a cell holding anything but a Proxy
            // may be a self-reference.
            ValueView::ContainerRef(_) | ValueView::ContainerView(_) => {
                let inner = value.deref_container();
                if inner.is_proxy_value() {
                    self.resolve_proxies_in_value(&inner)
                } else {
                    Ok(value.clone())
                }
            }
            ValueView::HashEntryRef { .. } => {
                self.resolve_proxies_in_value(&value.hash_entry_read())
            }
            ValueView::Array(items, kind) => {
                let resolved: Result<Vec<Value>, RuntimeError> = items
                    .iter()
                    .map(|v| self.resolve_proxies_in_value(v))
                    .collect();
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(resolved?)),
                    kind,
                ))
            }
            ValueView::Seq(items) => {
                let resolved: Result<Vec<Value>, RuntimeError> = items
                    .iter()
                    .map(|v| self.resolve_proxies_in_value(v))
                    .collect();
                let rebuilt = Value::seq(resolved?);
                // The rebuilt Seq keeps the handle tag of the one it replaces:
                // a `$`-held Seq (`my $s = $c[1,3]`) still renders as
                // `$(...)`, and a `.cache` List view as a List.
                let view = items.view();
                match rebuilt.view() {
                    ValueView::Seq(body) if view == crate::value::SeqView::ItemSeq => {
                        Ok(Value::seq_body(body.as_item_seq_view()))
                    }
                    ValueView::Seq(body) if view == crate::value::SeqView::ItemList => {
                        Ok(Value::seq_body(body.as_list_view().as_item_list_view()))
                    }
                    ValueView::Seq(body) if view == crate::value::SeqView::List => {
                        Ok(Value::seq_body(body.as_list_view()))
                    }
                    _ => Ok(rebuilt),
                }
            }
            ValueView::Slip(items) => {
                let resolved: Result<Vec<Value>, RuntimeError> = items
                    .iter()
                    .map(|v| self.resolve_proxies_in_value(v))
                    .collect();
                Ok(Value::slip_arc(std::sync::Arc::new(resolved?)))
            }
            ValueView::Hash(map) => {
                let mut resolved = ValueMap::default();
                for (k, v) in map.iter() {
                    resolved.insert(k.clone(), self.resolve_proxies_in_value(v)?);
                }
                // A `Map` (or a typed / object hash) stays what it was: `eqv`
                // compares the type, and the rebuilt hash lost `declared_type`.
                if map.declared_type.is_some() || map.key_type.is_some() {
                    let mut data: crate::value::HashData = (**map).clone();
                    data.map = resolved;
                    return Ok(Value::hash_with_data_itemized(
                        crate::gc::Gc::new(data),
                        value.hash_is_itemized(),
                    ));
                }
                Ok(Value::hash(resolved))
            }
            ValueView::Capture { positional, named } => {
                let positional = positional
                    .iter()
                    .map(|v| self.resolve_proxies_in_value(v))
                    .collect::<Result<Vec<_>, _>>()?;
                let mut resolved = ValueMap::default();
                for (k, v) in named.iter() {
                    resolved.insert(k.clone(), self.resolve_proxies_in_value(v)?);
                }
                Ok(Value::capture(positional, resolved))
            }
            ValueView::Pair(k, v) => {
                let rv = self.resolve_proxies_in_value(v)?;
                Ok(Value::pair(k.clone(), rv))
            }
            ValueView::ValuePair(k, v) => {
                let rk = self.resolve_proxies_in_value(k)?;
                let rv = self.resolve_proxies_in_value(v)?;
                Ok(Value::value_pair(rk, rv))
            }
            _ => Ok(value.clone()),
        }
    }

    /// Whether a routine hands its caller a container, so that `f() = v`,
    /// `++f()` and `my $r := f(); $r = v` may write through the call result:
    /// declared `is rw` / `is raw`, or spelling an explicit `return-rw`
    /// anywhere in its body (which is assignable without the trait —
    /// `sub f() { return-rw $v }; f() = 5` writes `$v` in Rakudo).
    ///
    /// This is a property of the *declaration*, never of the call result: a
    /// routine that is not rw-capable still runs (Rakudo evaluates `h()` before
    /// rejecting `h() = 1`), but whatever it returns is a value and the
    /// assignment is refused even when that value happens to be a `Proxy`
    /// (Rakudo: `sub f() { Proxy.new(...) }; f() = 5` is `X::Assignment::RO`).
    pub(crate) fn routine_is_rw_capable(def: &crate::ast::FunctionDef) -> bool {
        def.is_rw || def.is_raw || Self::routine_body_facts(def).uses_return_rw
    }

    /// The method half of `routine_is_rw_capable` — the *same* rule, asked of a
    /// [`MethodDef`] instead of a `FunctionDef` (ADR-0067 slice 2).
    ///
    /// The method lvalue path used to test `is_rw` alone, so `method m(\x) is
    /// raw { x }` and `method m(\x) { return-rw x }` were refused with
    /// `X::Assignment::RO` while the byte-identical `sub` spellings wrote
    /// through — two rules for one declaration property. Rakudo has one:
    /// `is rw`, `is raw`, and an explicit `return-rw` all make a routine hand
    /// its caller a container, and a method is just a routine whose parameter
    /// zero is the invocant.
    pub(crate) fn method_is_rw_capable(def: &crate::runtime::decl_types::MethodDef) -> bool {
        def.is_rw || def.is_raw || crate::opcode::body_uses_return_rw(&def.body)
    }

    /// [`Interpreter::method_is_rw_capable`] asked by NAME, for the dispatch
    /// sites that no longer hold the resolved [`MethodDef`] (the invocant's
    /// arguments have already been moved into the call by the time the result
    /// is judged). Answers yes when *any* non-private candidate for `method`
    /// anywhere in `class_name`'s MRO is rw-capable.
    ///
    /// Its one consumer is the "did this method return a `Proxy` that must
    /// survive?" test, which runs only once a `Proxy` is actually in hand — so
    /// the MRO walk is off every ordinary dispatch, and over-approximating a
    /// multi whose candidates disagree about `is rw` costs nothing there.
    pub(crate) fn class_method_is_rw_capable(&mut self, class_name: &str, method: &str) -> bool {
        let mro = self.types.class_mro(class_name);
        mro.iter().any(|cn| {
            self.types.registry()
                .user_method_overloads(cn.as_str(), method)
                .is_some_and(|defs| {
                    defs.iter()
                        .any(|d| !d.is_private && Self::method_is_rw_capable(d))
                })
        })
    }

    /// Whether a `Proxy` a just-finished method call produced must be FETCHed
    /// here or handed back as a container.
    ///
    /// A plain `method` decontainerizes its return exactly as a plain `sub`
    /// does, so the `Proxy` is resolved at the call. An rw-capable method
    /// (ADR-0067: `is rw`, `is raw`, or an explicit `return-rw`) returns the
    /// container instead, and the FETCH belongs at the next *use* — which is
    /// what makes `my $s := $obj.slot; $s = 9` STORE through the `Proxy`
    /// rather than die on an immutable value (#7748).
    pub(crate) fn should_fetch_returned_proxy(&mut self, class_name: &str, method: &str) -> bool {
        !self.in_lvalue_assignment && !self.class_method_is_rw_capable(class_name, method)
    }


    pub(crate) fn assign_through_rw_result(
        &mut self,
        result: Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // `f() = g()` stores what the container `g` answered holds, not the
        // container.
        let value = match value.view() {
            ValueView::ContainerRef(_) if !value.container_ref_is_itemized() => {
                value.deref_container()
            }
            ValueView::HashEntryRef { .. } => value.hash_entry_read(),
            _ => value,
        };
        if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
            return assigned;
        }
        if let Some(stored) = self.store_into_quanthash_lvalue(&result, value.clone()) {
            return stored;
        }
        if let Some(stored) = self.store_into_returned_aggregate(&result, value)? {
            return Ok(stored);
        }
        // Assigning to a Failure uses it: `f() = 7` throws what `f` failed with.
        if let Some(thrown) = self.element_failure_error(&result) {
            return Err(thrown);
        }
        // Rakudo renders the refused value with `.gist`, so a `Pair` reads
        // `a => hash` rather than its tab-joined string coercion (`a\thash`),
        // and a `List` reads `(1 2)`. `Nil` has its own wording, which
        // `assignment_ro_value` knows and the typename form does not — an
        // out-of-range `return-rw` index into an immutable `List` reaches it.
        Err(RuntimeError::assignment_ro_value(result))
    }


    /// [`Self::store_into_aggregate_lvalue`] for what a call or an expression
    /// answered, where a `List` is an assignment target too: `sub f { ($x, $y)
    /// }; f() = 3, 4`, and the List a postcircumfix builds from `AT-KEY`
    /// containers (Rakudo::Slippy::Semilist's `%h{||@a} = 42`, #21875).
    // Cost: O(n), n = elements stored.
    pub(crate) fn store_into_returned_aggregate(
        &mut self,
        result: &Value,
        value: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if matches!(result.view(), ValueView::Array(_, crate::value::ArrayKind::List)) {
            self.store_into_bound_positional(result, &value)?;
            return Ok(Some(result.clone()));
        }
        // `my $v = [1, 2]; sub f { $v }; f() = 9`: the routine answered the
        // value of a Scalar, not the container, so there is nothing to store
        // into. The Array itself (`sub f { @v }`) is not itemized.
        let itemized = match result.view() {
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Hash(_) => result.hash_is_itemized(),
            _ => false,
        };
        if itemized {
            return Err(RuntimeError::readonly_variable());
        }
        self.store_into_aggregate_lvalue(result, value)
    }

    /// A real `Array`/`Hash` IS a container, so `f(@a) = (7, 8)` for
    /// `sub f(\x) is raw { x }` is a *list assignment into it* — the same rule
    /// `@a = (7, 8)` follows — not a rebinding of the routine's result.
    /// Replacing the contents in place keeps every other share of the container
    /// (the caller's `@a`) pointing at the new elements. A `List` is assigned
    /// element by element, and one that is no container is refused by its own
    /// name: `f((1, 2)) = 3` is "Cannot modify an immutable Int (1)".
    ///
    /// `None` when `result` is not such an aggregate, so a caller that has a
    /// further chain to try can go on trying it. A Hash refuses an initializer
    /// with a dangling key, as `%h = 1` does (`%h{} = 1`, #22971).
    // Cost: O(n), n = elements stored.
    pub(crate) fn store_into_aggregate_lvalue(
        &mut self,
        result: &Value,
        value: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let stored = self.refill_aggregate(result, value)?;
        if stored.is_some() {
            self.note_assigned_container(result);
        }
        Ok(stored)
    }

    fn refill_aggregate(
        &mut self,
        result: &Value,
        value: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // An unread `gather` or `map` is read here, unless the array keeps it
        // lazy.
        let value = self.read_before_aggregate_store(result, value)?;
        Ok(match result.view() {
            ValueView::Array(_, kind)
                if kind.is_real_array() || kind.is_shaped() =>
            {
                // A shaped array keeps its shape, whichever name it is
                // assigned through.
                let value = match self.refill_shaped_array(result, &value)? {
                    Some(refilled) => refilled,
                    None => value,
                };
                // `$o.m = Nil` stores one element, which resets as any other.
                let value = match value.is_nil() {
                    true => Value::real_array(vec![value]),
                    false => value,
                };
                let coerced = crate::runtime::utils::stored_lazy_array(&value)
                    .unwrap_or_else(|| crate::runtime::utils::coerce_to_array(value));
                // A native element has no default to reset to.
                if let (ValueView::Array(held, _), ValueView::Array(items, _)) =
                    (result.view(), coerced.view())
                    && let Some(of) = held.value_type.as_deref()
                    && let Some(nil) = items.iter().find(|item| item.is_nil())
                    && let Some(refusal) = self.native_element_refusal(of, nil, None)
                {
                    return Err(refusal);
                }
                let coerced = self.nil_items_reset_for(result, coerced);
                if let ValueView::Array(items, _) = coerced.view() {
                    self.check_aggregate_element_types(result, &items)?;
                }
                result
                    .replace_container_contents(&coerced)
                    .then(|| result.clone())
            }
            ValueView::Hash(_) if !result.is_immutable_map() => {
                if value.is_nil() {
                    return Err(crate::builtins::map_hash_coerce::odd_number_error(
                        1,
                        Some(&value),
                    ));
                }
                if let Some(err) = crate::builtins::map_hash_coerce::hash_coercion_odd_error(&value) {
                    return Err(err);
                }
                // An object hash (`%h{Any}`) keeps the assigned key objects.
                let key_type = match result.view() {
                    ValueView::Hash(map) => map.key_type.clone(),
                    _ => None,
                };
                let coerced = match key_type {
                    Some(key_type) => {
                        let built = self.coerce_object_to_hash(value.clone())?;
                        let tagged = crate::runtime::object_hash_assign::retag_assigned_object_hash(
                            built, &value, &key_type,
                        );
                        self.checked_attr_hash_keys(None, "", &key_type, tagged)?
                    }
                    None if crate::vm::hash_initializer_has_nil(&value) => {
                        let reset = self.element_store_default(result);
                        let items = match value.view() {
                            ValueView::Pair(..) | ValueView::ValuePair(..) => vec![value],
                            _ => crate::runtime::utils::value_to_list(&value),
                        };
                        self.build_hash_from_items_warning_or(items, Some(&reset))?
                    }
                    None => self.coerce_object_to_hash(value)?,
                };
                if let ValueView::Hash(map) = coerced.view() {
                    let values: Vec<Value> = map.values().cloned().collect();
                    self.check_aggregate_element_types(result, &values)?;
                }
                result
                    .replace_container_contents(&coerced)
                    .then(|| result.clone())
            }
            // Assigning to the `Buf` an accessor hands back (`self.buffer =
            // buf8.new` on a `has buf8 $.buffer`). A `Blob` has no STORE.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::value_buf::has_buf_elems(&attributes)
                && !crate::runtime::utils::is_blob_like_class(class_name.as_str()) =>
            {
                self.buf_store(result, &value)?;
                Some(result.clone())
            }
            _ => None,
        })
    }

    /// `Buf.STORE`: replace the contents of the `Buf` instance `buf` in place
    /// with `value`, another Buf, a list of elements or one element. Any other
    /// `buf` is left alone.
    // Cost: O(e + n), e = old elements, n = new ones.
    pub(crate) fn buf_store(&mut self, buf: &Value, value: &Value) -> Result<(), RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = buf.view()
        else {
            return Ok(());
        };
        let elems = self.buf_new_elements(class_name.as_str(), std::slice::from_ref(value))?;
        crate::value::value_buf::replace_buf_elems(&attributes, class_name, elems);
        Ok(())
    }

    /// `items`, a fresh Array about to be stored in the Array `target`, with
    /// what an element of `target` resets to in place of each `Nil`.
    // Cost: O(n), n = elements.
    fn nil_items_reset_for(&mut self, target: &Value, items: Value) -> Value {
        let ValueView::Array(data, kind) = items.view() else {
            return items;
        };
        if data.lazy_tail.is_some() || !data.iter().any(Value::is_nil) {
            return items;
        }
        let reset = self.element_store_default(target);
        let mut data = data.as_ref().clone();
        data.decay_nil_elems_to(&reset);
        Value::array_with_kind(crate::gc::Gc::new(data), kind)
    }

    /// Refuse `values` the element type of the Array or Hash `target` does not
    /// accept, naming the variable it was declared as.
    // Cost: O(1) for an untyped `target`; O(k) type checks otherwise, k =
    // values.
    pub(crate) fn check_aggregate_element_types(
        &mut self,
        target: &Value,
        values: &[Value],
    ) -> Result<(), RuntimeError> {
        let name = match target.view() {
            ValueView::Array(data, _) => data.descriptor_name.as_deref().map(str::to_string),
            ValueView::Hash(data) => data.descriptor_name.as_deref().map(str::to_string),
            _ => None,
        };
        self.check_named_array_element_types(target, values, name.as_deref().unwrap_or("@_"))
    }

    pub(crate) fn assign_proxy_lvalue(
        &mut self,
        proxy: Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(fetcher) = self.store_proxy_lvalue(&proxy, value)? else {
            return Ok(Value::NIL);
        };
        let invocant = match proxy.clone().into_proxy_parts() {
            Some((fetcher, storer, subclass, _)) => {
                Value::proxy_parts(fetcher, storer, subclass, true)
            }
            None => proxy,
        };
        let fetched = self.call_sub_value(fetcher.clone(), vec![invocant]);
        match fetched {
            Ok(value) => Ok(value),
            Err(err) if err.message.contains("Too many positionals") => {
                let value = self.call_sub_value(fetcher, Vec::new())?;
                Ok(value)
            }
            Err(err) => Err(err),
        }
    }

    /// Run a Proxy's STORE with `value` and leave the container itself as the
    /// assignment's value: raku FETCHes only when something reads it, so an
    /// `f() = 1` statement over an `is rw` routine returning a Proxy must not
    /// fire FETCH (`CSS::Properties`' struct proxy FETCH builds its children).
    /// Returns the FETCH routine when the Proxy has one to run, for
    /// [`Self::assign_proxy_lvalue`].
    // Cost: O(1) plus the user STORE and the caller-var scan, v = lexicals in scope.
    pub(crate) fn store_proxy_lvalue(
        &mut self,
        proxy: &Value,
        value: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some((fetcher, storer, subclass, _decontainerized)) = proxy.clone().into_proxy_parts()
        else {
            return Err(RuntimeError::new(
                "X::Assignment::RO: target is not assignable",
            ));
        };
        // A user `Proxy` STORE (`STORE => method ($v) { $realvar = $v }` from an
        // lvalue sub) mutates a captured-outer caller lexical by name. Snapshot the
        // env scalars before STORE so the names it changed can be recorded for the
        // retain-on-miss caller-var writeback, which the assign call site drains.
        let pre_env: Option<std::collections::HashMap<crate::symbol::Symbol, Value>> = Some(
            self.env
                .iter()
                .filter(|(_, v)| Self::is_writeback_safe_scalar(v))
                .map(|(k, v)| (*k, v.clone()))
                .collect(),
        );
        // STORE receives the Proxy object (decontainerized), as FETCH does: a
        // method call on its raw `\SELF:` invocant must not FETCH (#21467).
        let invocant = Value::proxy_parts(fetcher.clone(), storer.clone(), subclass, true);
        let store_result = self.call_sub_value(storer.clone(), vec![invocant, value.clone()]);
        if let Err(err) = store_result {
            if err.message.contains("Too many positionals") {
                self.call_sub_value(storer.clone(), vec![value])?;
            } else {
                return Err(err);
            }
        }
        if let Some(pre_env) = pre_env {
            let changed: Vec<String> = self
                .env
                .iter()
                .filter(|(k, v)| {
                    // Proxy callbacks commonly name their invocant `$self`.
                    // That parameter shadows the enclosing method's `self`
                    // while the callback runs; treating the temporary Proxy
                    // argument as a caller writeback would replace the real
                    // invocant with the assigned scalar.
                    **k != crate::sym!("self")
                        && Self::is_writeback_safe_scalar(v)
                        && pre_env.get(*k).map(|p| p != *v).unwrap_or(true)
                })
                .map(|(k, _)| k.resolve())
                .collect();
            for name in changed {
                self.record_caller_var_writeback(&name);
            }
        }
        if fetcher.is_nil() {
            return Ok(None);
        }
        Ok(Some(fetcher))
    }

    pub(super) fn assign_named_sub_lvalue_with_values(
        &mut self,
        name: &str,
        call_args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        self.assign_named_sub_lvalue_hinted(name, call_args, value, None)
    }

    /// [`Self::assign_named_sub_lvalue_with_values`] with the name of the
    /// variable the first argument was read from, when the call site knows it.
    /// `substr-rw` / `subbuf-rw` write back to that variable; without it they
    /// fall back to searching the env for an identical value.
    pub(super) fn assign_named_sub_lvalue_hinted(
        &mut self,
        name: &str,
        call_args: Vec<Value>,
        value: Value,
        target_var_hint: Option<String>,
    ) -> Result<Value, RuntimeError> {
        // undefine($var) = value: undefine the variable, then assign value to it.
        // `undefine` is rw — it returns the container after clearing it.
        if name == "undefine" && call_args.len() == 1 {
            let target = &call_args[0];
            // The VM bound the argument's own container
            // (`box_named_sub_lvalue_target`, ADR-19693 D1): write into it.
            // Undefining is assigning `Nil` (the container's default comes
            // back), and it happens before the assignment, which may then
            // refuse the value (`my Int $i; undefine($i) = "s"` leaves `Int`).
            if let ValueView::ContainerRef(cell) = target.view() {
                if let Some(Err(err)) = self.assign_lvalue_container(target, value.clone()) {
                    let default = target_var_hint
                        .as_deref()
                        .and_then(|name| self.var_default(name).cloned())
                        .unwrap_or_else(|| {
                            let ty = crate::value::lookup_container_constraint(&cell)
                                .unwrap_or_else(|| "Any".to_string());
                            let base = crate::runtime::types::strip_type_smiley(&ty).0;
                            Value::package(crate::symbol::Symbol::intern(base))
                        });
                    cell.store(default);
                    return Err(err);
                }
                return Ok(value);
            }
            let var_name = {
                let mut found = None;
                for (k, v) in self.env.iter() {
                    if crate::runtime::values_identical(v, target) && !k.starts_with("__") {
                        found = Some(k.resolve());
                        break;
                    }
                }
                found
            };
            if let Some(vname) = var_name {
                // Single-store coherence: refresh the caller's local slot from the
                // env write below (same as substr-rw / object subscript assign).
                self.coherence.pending_rw_writeback_sources.push(vname.clone());
                // Also record on the retain-on-miss list so the bound-Proxy form
                // (`my $r := undefine(...); $r = v`) — whose STORE runs a frame
                // below the slot owner — reaches the owner's slot too.
                self.record_caller_var_writeback(&vname);
                self.env.insert(vname.clone(), value.clone());
                return Ok(value);
            }
            return Ok(value);
        }

        // nqp::getattr($obj, Class, '$!attr') = value: the op answers the
        // attribute's Scalar.
        if name == "nqp::getattr" && call_args.len() == 3 {
            return self.assign_nqp_getattr(&call_args, value);
        }

        // substr-rw as a function: substr-rw($str, from, len) = $value
        // Cost: as `assign_substr_rw`.
        if name == "substr-rw" && !call_args.is_empty() {
            let target = call_args[0].clone();
            let method_args = call_args[1..].to_vec();
            // The VM bound the variable's own container
            // (`box_named_sub_lvalue_target`, ADR-19693 D1): the splice writes
            // into it, and nothing is written back by name.
            if target.is_container_ref() {
                return self.assign_substr_rw(target_var_hint.as_deref(), target, method_args, value);
            }
            let target_var = target_var_hint.clone();
            // Single-store coherence: `assign_method_lvalue_with_values` writes
            // the mutated string back into `env[target_var]` but not the caller's
            // local slot. The default build's blanket reconcile carried this;
            // record the target so the call-site `apply_pending_rw_writeback`
            // drains the env value into the slot precisely (no blanket pull).
            if let Some(ref tv) = target_var {
                self.coherence.pending_rw_writeback_sources.push(tv.clone());
                // Retain-on-miss too, for the bound-Proxy form (`my $r :=
                // substr-rw($s, ...); $r = v`) whose STORE runs below the owner.
                self.record_caller_var_writeback(tv);
            }
            return self.assign_method_lvalue_with_values(
                target_var.as_deref(),
                target,
                "substr-rw",
                method_args,
                value,
                false,
            );
        }

        // subbuf-rw as a function: subbuf-rw($buf, from, len) = $value
        if name == "subbuf-rw" && !call_args.is_empty() {
            let target = call_args[0].clone();
            let method_args = call_args[1..].to_vec();
            crate::runtime::methods_sub_rw_proxy::check_subbuf_rw_from(method_args.first(), "Int")?;
            // The VM bound the variable's own container (ADR-19693 D1).
            if target.is_container_ref() {
                return self.assign_subbuf_rw(None, target, method_args, value);
            }
            // We need to find the variable name for the target to update it.
            // Search the env for a variable whose value matches the target by identity.
            let target_var = target_var_hint.clone().or_else(|| {
                let mut found = None;
                for (k, v) in self.env.iter() {
                    if crate::runtime::values_identical(v, &target) && !k.starts_with("__") {
                        found = Some(k.resolve());
                        break;
                    }
                }
                found
            });
            if let Some(ref tv) = target_var {
                self.coherence.pending_rw_writeback_sources.push(tv.clone());
                // Retain-on-miss too, for the bound-Proxy form.
                self.record_caller_var_writeback(tv);
            }
            return self.assign_method_lvalue_with_values(
                target_var.as_deref(),
                target,
                "subbuf-rw",
                method_args,
                value,
                false,
            );
        }

        match self.run_assigned_named_sub(name, call_args)? {
            Ok(call) => self.store_into_assigned_call(call, value),
            Err(call_args) => match self.env.get(&format!("&{}", name)).cloned() {
                Some(callable) => {
                    self.assign_callable_lvalue_with_values(callable, call_args, value)
                }
                // `now = 3`: a term, whose value is immutable.
                None if matches!(name, "now" | "time") => {
                    let answered = self.call_function(name, call_args)?;
                    self.builtin_assignment_ro(&[answered])
                }
                None => Err(RuntimeError::new(format!("Unknown call: {}", name))),
            },
        }
    }

    /// Run the call on the left of `name(call_args) = value`. The arguments
    /// come back when `name` is no routine of the program or the setting, or
    /// is a `&name` variable.
    // Cost: O(r) plus the call, r = resolving `name`.
    pub(crate) fn run_assigned_named_sub(
        &mut self,
        name: &str,
        call_args: Vec<Value>,
    ) -> Result<Result<AssignedCall, Vec<Value>>, RuntimeError> {
        // A routine an enclosing `use` bound in its lexical import set wins
        // over the registry's (ADR-8751): the set is read through the chain of
        // the open scopes and the running unit.
        if let Some(callable) = self.active_lexical_import_value(name) {
            let was_lvalue = self.in_lvalue_assignment;
            self.in_lvalue_assignment = true;
            self.lexicals.readonly_rw_tail = None;
            let result = self.call_sub_value(callable, call_args);
            self.in_lvalue_assignment = was_lvalue;
            return Ok(Ok(AssignedCall::of_routine(result?, true, false)));
        }

        // The routine of an enclosing scope that the running code holds
        // (an `our sub` of a block, called after the block's end).
        if let Some(code) = self.running_code()
            && !code.lexsub_refs.is_empty()
            && let Some(held) = self.enclosing_lexsub_binding(code, Symbol::intern(name))
            && matches!(held.view(), ValueView::Sub(_))
        {
            return self.run_assigned_sub_value(held, call_args).map(Ok);
        }

        let site = CallSite::with_static(crate::runtime::StaticCallSite {
            bare_args: std::mem::take(&mut self.dispatch.value_call_bare_args),
            ..Default::default()
        });
        if let Some(def) = self.resolve_function_with_alias(name, &call_args, &CallSite::none())? {
            // ADR-0059: the routine always runs, and the assignment writes
            // through the container it hands back. That container is produced
            // by the compiler — a `return-rw` operand, or the bare tail of an
            // `is rw`/`is raw` routine, is compiled in container mode — so
            // this site never inspects the callee's body: an element reached
            // through one of the routine's OWN parameters, a computed tail and
            // a recursive descent all arrive here as the same `ContainerRef` /
            // `HashEntryRef` / `Proxy`.
            let rw_capable = Self::routine_is_rw_capable(&def);
            let was_lvalue = self.in_lvalue_assignment;
            self.in_lvalue_assignment = true;
            self.lexicals.readonly_rw_tail = None;
            // What the call resolved to is run itself: `call_function` would
            // match a built-in's arm first for a user routine named like one
            // (`sub get($x is rw) is rw`, `sub item($a) is rw`).
            // `callsame` in a `multi`'s candidate goes on to the next one.
            let dispatcher = self.push_multi_dispatch_frame_with_winner_sym(
                name,
                Symbol::intern(name),
                &call_args,
                Some(&def),
                &CallSite::none(),
            );
            let result = self.call_routine_def_at(&def, call_args, &site);
            if dispatcher {
                self.dispatch.multi_dispatch_stack.pop();
            }
            self.in_lvalue_assignment = was_lvalue;
            let result = result?;
            self.check_assigned_proxy(&result, def.return_type.as_deref())?;
            let readonly = rw_capable && self.lexicals.refuse_readonly_rw_tail(&result).is_err();
            return Ok(Ok(AssignedCall::of_routine(result, rw_capable, readonly)));
        }

        if self.env.contains_key(&format!("&{}", name)) {
            return Ok(Err(call_args));
        }

        // A built-in routine runs like any other, and what it answers is
        // assigned to: `push(@a, 1) = 7, 8` stores into `@a`, and `uc($s) = 1`
        // names the immutable value (#23819).
        if crate::runtime::setting_routine_names::is_setting_routine(name) {
            let result = self.call_function(name, call_args)?;
            return Ok(Ok(AssignedCall::of_routine(result, true, false)));
        }

        Ok(Err(call_args))
    }

    /// Run the call on the left of `$code(call_args) = value`, `code` a `Sub`.
    // Cost: O(1) plus the call.
    pub(crate) fn run_assigned_sub_value(
        &mut self,
        callable: Value,
        call_args: Vec<Value>,
    ) -> Result<AssignedCall, RuntimeError> {
        // Same rule as the named path (ADR-0059): run the routine and
        // write through the container it returns. A body-less routine
        // code object (ADR-0019 C6e-3b registers safe-class defs with
        // an empty AST body) answers the `return-rw` question through
        // its `compiled_routine`. It is never re-resolved by its
        // declared name: that name may be lexical to another unit
        // (`my &k = EVAL 'sub h is rw {...}; &h'`) or be the very
        // `&`-variable that led here (#10965).
        let rw_capable = match callable.view() {
            ValueView::Sub(data) => crate::runtime::incdec_rw_sub::sub_is_rw_capable(&data),
            _ => true,
        };
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        self.lexicals.readonly_rw_tail = None;
        let result = self.call_sub_value(callable.clone(), call_args);
        self.in_lvalue_assignment = was_lvalue;
        let result = result?;
        if result.is_proxy_value() {
            let spec = self.callable_return_type(&callable);
            self.check_assigned_proxy(&result, spec.as_deref())?;
        }
        let readonly = rw_capable && self.lexicals.refuse_readonly_rw_tail(&result).is_err();
        Ok(AssignedCall::of_routine(result, rw_capable, readonly))
    }

    pub(crate) fn assign_callable_lvalue_with_values(
        &mut self,
        callable: Value,
        call_args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        match callable.view() {
            ValueView::Routine { name, .. } => {
                self.assign_named_sub_lvalue_with_values(name.as_str(), call_args, value)
            }
            ValueView::Sub(_) => {
                let call = self.run_assigned_sub_value(callable, call_args)?;
                self.store_into_assigned_call(call, value)
            }
            ValueView::WeakSub(weak) => match weak.upgrade() {
                Some(strong) => self.assign_callable_lvalue_with_values(
                    Value::sub_value(strong),
                    call_args,
                    value,
                ),
                None => Err(RuntimeError::new("Callable has been freed")),
            },
            // A `Method`/`Submethod` object called with its invocant
            // (`D.^lookup('y')($d) = 5`, `D.^can('y')[0]($d) = 5`) is the
            // callable spelling of `$d.$m() = 5`, so it assigns through the
            // same method-lvalue path: that path owns the rw-accessor store,
            // the `is rw` method container return (ADR-0059) and the wrap
            // chain (`try_wrapped_accessor_lvalue`). Invoking the carried
            // callable here instead would hand back an already
            // decontainerized value with nothing left to write through.
            // A native/accessor object assigns through its own candidate
            // (`D::y`), not the invocant's override (#10344).
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::sym_in!(class_name, "Method" | "Submethod") && !call_args.is_empty() => {
                let mut call_args = call_args;
                // The candidate is chosen by the invocant's value, also when
                // the call hands over the variable's container.
                let invocant = call_args.remove(0).into_deref();
                let method = match self.types.bound_method_object_name(&callable, &invocant) {
                    Some(qualified) => qualified.as_str().to_string(),
                    None => attributes
                        .as_map()
                        .get("name")
                        .map(Value::to_string_value)
                        .unwrap_or_default(),
                };
                self.assign_method_lvalue_with_values(
                    None, invocant, &method, call_args, value, false,
                )
            }
            // `(1 + $x) = 3`, `@a[1]:v = 3`, `(1, 2) = 3`: the LHS is an
            // expression's value, not a routine to call. Assign to that value
            // the way Rakudo does (#9811).
            _ if call_args.is_empty() => self.assign_to_expression_value(callable, value),
            _ => Err(RuntimeError::assignment_ro(Some(
                "cannot assign through non-callable value",
            ))),
        }
    }

    // Cost: O(p + c), p = call arguments, c = invoked routine and store cost.
    pub(super) fn builtin_assign_named_sub_lvalue(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::AssignNamedSub(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::ASSIGN_NAMED_SUB, args)
        else {
            return Err(RuntimeError::new(
                "__mutsu_assign_named_sub_lvalue expects name, call args, and value",
            ));
        };
        let name = call.routine.to_string_value();
        let call_args = Self::sub_call_args_from_value(Some(call.call_args));
        let value = call.last.clone();
        // The compiler appends the first argument's variable name for
        // `substr-rw` / `subbuf-rw` (`named_sub_lvalue_with_target_var`).
        let target_var = call
            .target_var
            .and_then(|v| v.as_str().map(str::to_string));
        let bare = self.dispatch.call_site_bare_args;
        self.with_bare_call(bare, |vm| {
            vm.assign_named_sub_lvalue_hinted(&name, call_args, value, target_var)
        })
    }

    // Cost: O(p + c), p = call arguments, c = invoked callable and store cost.
    pub(super) fn builtin_assign_callable_lvalue(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::AssignCallable(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::ASSIGN_CALLABLE, args)
        else {
            return Err(RuntimeError::new(
                "__mutsu_assign_callable_lvalue expects callable, call args, and value",
            ));
        };
        let callable = call.callable.clone();
        let call_args = Self::sub_call_args_from_value(Some(call.call_args));
        let value = call.value.clone();
        self.assign_callable_lvalue_with_values(callable, call_args, value)
    }

    /// `__mutsu_var_has_container('name')` -- does the named scalar retain a
    /// container, including a read-only parameter's container?
    ///
    /// Used by the `//=` / `||=` / `&&=` short-circuit desugar: when the short
    /// circuit KEEPS the current value, rakudo returns the LHS *container* if
    /// it has one (so `my $a = 52; ($a //= 42) += 10` leaves 62 in `$a`) and
    /// the bare *value* if it does not (so `my $a := 42; ($a //= 42) += 10`
    /// dies with X::Assignment::RO on the returned value). Only the runtime
    /// knows which, so the desugar branches on this.
    // Cost: O(d), d = env tiers walked by the read-only probes.
    pub(super) fn builtin_var_has_container(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(name) = args.first().map(Value::to_string_value) else {
            return Ok(Value::TRUE);
        };
        Ok(Value::truth(self.var_has_container(&name)))
    }

    /// The one implementation behind `__mutsu_var_has_container` and the
    /// `VarHasContainer` opcode the compiler emits for it.
    // Cost: O(d), d = env tiers walked by the two read-only probes.
    pub(crate) fn var_has_container(&self, name: &str) -> bool {
        if let Some(kind) = self.lexicals.readonly_kind(name) {
            return kind == crate::ast::ReadonlyKind::Alias;
        }
        if let Some(is_value) = self.free_term_is_value(name) {
            return !is_value;
        }
        if crate::env::sigilless_readonly_keys_possible() {
            let key = crate::runtime::sigilless_readonly_key(name);
            if matches!(
                self.env.get_sym(key).map(Value::view),
                Some(ValueView::Bool(true))
            ) {
                return false;
            }
        }
        true
    }

    // Cost: O(g), g = chars of the refused value's gist.
    pub(super) fn builtin_assignment_ro(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // When the read-only left-hand side value is supplied (e.g. assigning to
        // a literal `120 = 3`), report its type and representation to match
        // rakudo: "Cannot modify an immutable Int (120)".
        // The refused value is kept in `.value`, as rakudo's is. An unhandled
        // Failure in its place (`5[1] = 3` reads past the end, #18960) is the
        // error the store raises instead.
        if let Some(lhs) = args.first() {
            Self::unhandled_failure_error(lhs)?;
            // rakudo shows a named routine as `&f`.
            if let ValueView::Sub(code) = lhs.view()
                && !code.name.resolve().is_empty()
            {
                let shown = format!("&{}", code.name.resolve());
                return Err(RuntimeError::assignment_ro_value_with_gist(lhs.clone(), &shown));
            }
            return Err(self.assignment_ro_error_for(lhs.clone()));
        }
        Err(RuntimeError::assignment_ro(None))
    }

    /// `__mutsu_list_assign_rhs(rhs)` — Rakudo List.STORE decont for a paren
    /// destructuring assignment (`my ($a, $b) = RHS`): an ITEMIZED single RHS
    /// container is deitemized so the temp-array assignment flattens it into
    /// elements (`my ($a, $b) = $row`). Every other value — comma lists,
    /// plain arrays, Failures, scalars — passes through untouched: a Failure
    /// RHS must land in the first target, not throw (so a blanket `.list`
    /// call is wrong here).
    pub(super) fn builtin_list_assign_rhs(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(v) = args.first() else {
            return Ok(Value::NIL);
        };
        // A prefix slip in the RHS is expanded at this helper's call
        // boundary, so `my ($a, $b) = |$match` arrives as two positional
        // arguments rather than one Slip value. Preserve all of them as the
        // list-assignment source instead of silently dropping every argument
        // after the first.
        if args.len() > 1 {
            return Ok(Value::array(args.to_vec()));
        }
        self.list_assign_source(v.clone())
    }

    /// The list a list assignment takes its values from, for the right-hand
    /// side `value`: a Seq is consumed, a hash is the list of its pairs, a user
    /// `Iterable` the elements it iterates, and a value that does not iterate
    /// (`($a, $b) = 5`, a `Set`, a `Buf`) a list of itself.
    // Cost: O(1); O(e) for a hash of e entries or an `Iterable` instance of e
    // elements, plus one `Iterable` type check for an instance.
    pub(crate) fn list_assign_source(&mut self, value: Value) -> Result<Value, RuntimeError> {
        // The targets read what they take, and no more of the source runs.
        let held = value.deref_container().descalarize().clone();
        if let ValueView::Seq(body) = held.view()
            && let Some(stream) = self.unread_stream(&held, &body)
        {
            return Ok(stream);
        }
        let value = self.own_seq_for_list_assign(value)?;
        let value = Self::list_assign_rhs_value(&value);
        let inner = value.deref_container().descalarize().clone();
        if inner.is_range() {
            return Ok(inner);
        }
        match inner.view() {
            ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_) => return Ok(value),
            ValueView::Hash(_) => {
                if let Some(pairs) =
                    crate::builtins::method_table::collections::map::list(&inner, &[])
                {
                    return pairs;
                }
            }
            ValueView::Instance { class_name, .. } if class_name == crate::sym!("WalkList") => {
                return Ok(Value::array(crate::runtime::value_to_list(&inner)));
            }
            ValueView::Instance { .. } | ValueView::Mixin(..) => {
                if let Some(items) = self.try_iterable_instance_items(&inner)? {
                    return Ok(Value::array(items));
                }
                if matches!(inner.view(), ValueView::Instance { attributes, .. }
                    if attributes.as_map().contains_key(crate::symbol::wk::hash_storage()))
                {
                    return Ok(Value::array(crate::runtime::value_to_list(&inner)));
                }
                // An `is Array` subclass reads the elements it stores.
                if self.type_matches_value("Iterable", &inner) {
                    return Ok(value);
                }
            }
            _ => {}
        }
        Ok(Value::array(vec![inner]))
    }

    /// The list a list-assigning declaration's staging array is assigned
    /// from, for its single right-hand-side value `v`. Rakudo's `List.STORE`
    /// iterates the right-hand side with one level of decontainerization, so
    /// an itemized Array/List -- held directly, or in the Scalar container an
    /// `is rw` routine returns -- iterates as its elements; anything else is
    /// `v` itself. Shared by the `__mutsu_list_assign_rhs` helper and
    /// `OpCode::ListAssignRhs`.
    // Cost: O(1) (the item vector is shared, not copied); O(E) for a shaped
    // array of E leaves.
    pub(crate) fn list_assign_rhs_value(v: &Value) -> Value {
        let inner = if v.is_container_ref() {
            v.deref_container()
        } else {
            v.clone()
        };
        // `my ($a is default(1)) = Nil`: a list of one `Nil`, which the staging
        // array must keep for the target's own default (#23068).
        if inner.is_nil() {
            return Value::array(vec![Value::NIL]);
        }
        if let ValueView::Array(items, kind) = inner.view()
            && kind.is_itemized()
        {
            return Value::array_with_kind(items.clone(), kind.decontainerize());
        }
        // `my ($x, $y) = @a` reads the leaves of a multi-dimensional array.
        crate::value::shaped_array::shaped_array_leaves_list(&inner).unwrap_or_else(|| v.clone())
    }

    /// `__mutsu_bind_positional_element(x)` — the staged element a `my (..., @a)
    /// := ...` signature bind hands an `@` target: a `Seq` binds through its
    /// cached List view (what an `@` parameter does with a Seq argument), every
    /// other value passes through unchanged.
    // Cost: O(1).
    pub(super) fn builtin_bind_positional_element(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(v) = args.first() else {
            return Ok(Value::NIL);
        };
        if let ValueView::Seq(body) = v.view() {
            let body = std::sync::Arc::clone(&body);
            body.mark_cache_requested();
            return Ok(Value::seq_list_view(&body));
        }
        Ok(v.clone())
    }

    /// `:(...) := RHS`: bind `RHS` (a `Capture`, or anything a signature
    /// smartmatch takes apart the same way: a list of positionals and pairs, a
    /// pair, a hash) to the signature literal with the signature binder, in a
    /// scratch scope, and answer what each of the signature's variables (the
    /// third argument, by binder name: `a` for `$a`, `@a`, `&c`, and the inner
    /// variable of a renamed named parameter, `t` in `:type($t)`) bound to, as
    /// a hash. The binder
    /// raises what a call would: a type, `where` or definiteness failure, or
    /// an arity mismatch. The caller then binds each variable to its entry.
    // Cost: O(p + a + v) plus the binder's checks, p = parameters, a =
    // arguments, v = variables read back.
    pub(super) fn builtin_sig_bind(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [sig, rhs, vars] = args else {
            return Err(RuntimeError::new(
                "__mutsu_sig_bind expects a signature, a right-hand side and variable names",
            ));
        };
        let defs = crate::value::signature::extract_sig_info(sig)
            .and_then(|info| info.param_defs)
            .ok_or_else(|| RuntimeError::new("__mutsu_sig_bind expects a Signature"))?;
        let names: Vec<String> = defs.iter().map(|p| p.name.clone()).collect();
        let call_args = self.sig_bind_arguments(&defs, rhs)?;
        // The binder declares into the current env and marks its readonly
        // names: bind in a scratch copy (copy-on-write, so cheap), read the
        // bound values back out of it, and take the marks back.
        let saved = self.env.clone();
        let marks = self.lexicals.enter_readonly_frame();
        let bound = self.bind_function_args_values(&defs, &names, &call_args);
        let mut out = crate::value::ValueMap::default();
        if bound.is_ok() {
            for name in crate::runtime::value_to_list(vars) {
                let name = name.to_string_value();
                if let Some(v) = self.env.get(&name) {
                    // A `$` variable has a container, if a readonly one; a
                    // sigilless name and a captured type are the value itself.
                    let is_scalar = crate::term_names::term_spelling(&name).is_none()
                        && !name.starts_with(['@', '%', '&'])
                        && !self.has_type_capture_binding(&name);
                    let v = v.clone();
                    let v = match self.lexicals.readonly_kind(&name) {
                        // `:($x) := \($y)`: `$x = 1` is refused after it.
                        Some(kind) if is_scalar => Value::container_ref(crate::gc::Gc::new(
                            crate::value::ContainerCell::new_readonly_binding(v.into_deref(), kind),
                        )),
                        _ if is_scalar && !v.is_container_ref() => v.into_container_ref(),
                        _ => v,
                    };
                    out.insert(name, v);
                }
            }
        }
        self.lexicals.exit_readonly_frame(marks);
        self.env = saved;
        bound.map_err(|err| self.name_binding_code(err))?;
        // A Map: a value in it has no container of its own.
        let mut out = crate::value::HashData::new(out);
        out.declared_type = Some("Map".to_string());
        Ok(Value::hash_bare_values(out))
    }

    /// The arguments [`Self::builtin_sig_bind`] calls the signature `defs`
    /// with for the right-hand side `rhs`.
    // Cost: O(a + p) plus the `.Capture` of an object, a = arguments, p =
    // parameters.
    fn sig_bind_arguments(
        &mut self,
        defs: &[crate::ast::ParamDef],
        rhs: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        let source = rhs.unwrap_varref().deref_container();
        // An Array hands a parameter that binds its argument the element's
        // container.
        let takes_containers = defs
            .iter()
            .any(|def| def.sigilless || def.traits.iter().any(|t| t == "rw" || t == "raw"));
        let is_pair = |item: &Value| {
            matches!(
                item.deref_container().view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            )
        };
        if takes_containers
            && let Some(cells) = Self::array_element_cells(&source)
            && !cells.iter().any(is_pair)
        {
            return Ok(cells);
        }
        let (mut positional, named) = match source.view() {
            ValueView::Instance { class_name, .. } if class_name == crate::sym!("Match") => {
                let list = self.call_method_with_values(source.clone(), "list", Vec::new())?;
                let hash = self.call_method_with_values(source.clone(), "hash", Vec::new())?;
                let named = Self::signature_capture_like(&hash).unwrap_or_default().1;
                (crate::runtime::value_to_list(&list), named)
            }
            _ => {
                let capture = match source.view() {
                    ValueView::Capture { .. } => rhs.clone(),
                    // A List is read as it is, which costs no method call.
                    ValueView::Array(_, kind) if !kind.is_lazy() => source.clone(),
                    _ => self.call_method_with_values(rhs.clone(), "Capture", Vec::new())?,
                };
                Self::signature_capture_like(&capture)
                    .unwrap_or_else(|| (vec![capture.clone()], Default::default()))
            }
        };
        positional.extend(named.iter().map(|(k, v)| Value::pair(k.clone(), v.clone())));
        Ok(positional)
    }

    /// `(*, @a) = RHS`: the array takes the whole right-hand side (from the
    /// skipped offset the parser already applied), as every first array of a
    /// list assignment does, bound or not. The helper call stays in the AST
    /// so RakuAST can recover the written `(*, @a)` shape
    /// (`rakuast::star_lvalue`).
    // Cost: O(1).
    pub(super) fn builtin_star_lvalue_rhs(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() != 2 {
            return Err(RuntimeError::new(
                "__mutsu_star_lvalue_rhs expects target name and rhs value",
            ));
        }
        Ok(args[1].clone())
    }
}

/// The body of [`crate::runtime::Interpreter::value_has_proxy`], carrying the set of aggregate
/// nodes already on the walk.
///
/// Raku lets a container hold itself (`my @a; @a = 42, @a;`), and this scan
/// now runs on user data at every render (ADR-0040 §9.2), so an unguarded
/// walk overflows the stack on the first circular array it meets —
/// `@a.raku` and `t/nested-instance-raku.t`'s circular rows aborted the
/// process. Re-entering a node cannot reveal a Proxy the first visit missed,
/// so stopping there costs no accuracy. Identity is the `Gc` node pointer,
/// the same handle the `.raku` renderer's own cycle detection uses.
fn value_has_proxy_seen(
    value: &Value,
    seen: &mut crate::value::ancestor_stack::AncestorStack<()>,
) -> bool {
    // A cheap guard on the way in: only aggregates can close a cycle.
    // `seen` is the ancestor stack, as deep as the nesting, so its
    // membership test is O(1) once deep (a linear scan made `.gist` of
    // 200,000 nested arrays quadratic, #12714).
    macro_rules! enter {
        ($node:expr) => {{
            let ptr = crate::gc::Gc::as_ptr(&$node) as usize;
            if seen.get(ptr).is_some() {
                return false;
            }
            seen.push(ptr, ());
            ptr
        }};
    }
    // A leaf or a lazy Match holds no Proxy; `view()` of the Match would
    // materialize it.
    if value.is_scalar_leaf() || value.is_lazy_match_value() {
        return false;
    }
    match value.view() {
        ValueView::Proxy { .. } => true,
        // An element bound with `@a[0] := $p` holds the `Proxy` behind the
        // element's own container cell (ADR-0040 §9.1), so the scan has to
        // look through one — otherwise the whole array reads as Proxy-free
        // and nothing below ever runs.
        //
        // EXACTLY one level, and no recursion past the cell: the bind puts
        // the Proxy DIRECTLY behind it, while a self-reference is a cell
        // pointing back at the structure being scanned. Recursing through
        // cells walks that cycle forever (`my @a; @a = 42, @a; @a.raku`
        // overflowed the stack), and the cell is also where this scan used
        // to stop before the look-through was added.
        ValueView::ContainerRef(_) | ValueView::ContainerView(_) => {
            value.deref_container().is_proxy_value()
        }
        // The value of a loop's Pair over `%h`, where `%h<a> := $proxy`.
        ValueView::HashEntryRef { .. } => value.hash_entry_read().is_proxy_value(),
        // A pure walk of a container another thread may restructure:
        // hold its stripe (ADR-0068, #13079).
        ValueView::Array(items, _) => {
            let ptr = enter!(items);
            let _read = ContainerStructGuard::acquire_for(None, value);
            let found = items.iter().any(|v| value_has_proxy_seen(v, seen));
            seen.pop(ptr);
            found
        }
        ValueView::Seq(items) => items.iter().any(|v| value_has_proxy_seen(v, seen)),
        ValueView::Slip(items) => items.iter().any(|v| value_has_proxy_seen(v, seen)),
        ValueView::Capture { positional, named } => positional
            .iter()
            .chain(named.values())
            .any(|v| value_has_proxy_seen(v, seen)),
        ValueView::Hash(map) => {
            let ptr = enter!(map);
            let _read = ContainerStructGuard::acquire_for(None, value);
            let found = map.values().any(|v| value_has_proxy_seen(v, seen));
            seen.pop(ptr);
            found
        }
        ValueView::Pair(_, v) => value_has_proxy_seen(v, seen),
        ValueView::ValuePair(k, v) => {
            value_has_proxy_seen(k, seen) || value_has_proxy_seen(v, seen)
        }
        _ => false,
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Refuse assigning to a routine-call result that is the aggregate its
    /// `is rw` tail handed back through a readonly binding (see
    /// `Interpreter::readonly_rw_tail`): `sub w($p) is rw { $p }; w(%r) = 1`
    /// must not store into `%r` (#11108). The identity check keeps a mark
    /// left by some inner call from refusing an unrelated result.
    // Cost: O(1).
    pub(crate) fn refuse_readonly_rw_tail(&mut self, result: &Value) -> Result<(), RuntimeError> {
        match self.readonly_rw_tail.take() {
            Some(tail) if crate::runtime::values_identical(&tail, result) => {
                Err(RuntimeError::readonly_variable())
            }
            _ => Ok(()),
        }
    }
}
