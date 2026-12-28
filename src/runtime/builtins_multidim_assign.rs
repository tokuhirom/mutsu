//! Multi-dimensional index-assignment and assign-through-accessor lvalue ops.
use super::*;
use crate::value::ValueView;
use crate::runtime::methods_signature_errors::make_x_immutable_error;

impl Interpreter {




    /// `$obj.a{1} = v` on an Array and `$obj.h[1] = v` on a Hash, whose
    /// subscript is of the other kind: an Array does no Associative, and a Hash
    /// is the one element of itself, so index 0 assigns the attribute. `None`
    /// for a store the container takes.
    // Cost: as `one_item_store_target`, besides the assignment for index 0.
    fn store_under_other_subscript(
        &mut self,
        call: &crate::lvalue_call_values::ValueIndexAssignMethodArgs<'_>,
        current: &Value,
        index: &Value,
        value: &Value,
        positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let held = current.deref_container();
        let held = held.descalarize();
        if !positional {
            let is_array = matches!(held.view(), ValueView::Array(..));
            return if is_array {
                self.scalar_subscript_protocol_error(held, false).map(Err)
            } else {
                None
            };
        }
        if !matches!(
            index.view(),
            ValueView::Int(_) | ValueView::Sub(_) | ValueView::Whatever
        ) || !Self::holds_keyed_container(held)
        {
            return None;
        }
        use crate::vm::vm_one_item_subscript::{OneItemStore, empty_slice_value};
        Some(match self.one_item_store_target(held, index) {
            Ok(OneItemStore::Item) => self.assign_accessor_itself(call, value),
            Ok(OneItemStore::Slice(0)) => Ok(empty_slice_value()),
            Ok(OneItemStore::Slice(1)) => {
                let first = crate::runtime::utils::value_to_list(value);
                let first = first.into_iter().next().unwrap_or(Value::NIL);
                self.assign_accessor_itself(call, &first)
            }
            Ok(OneItemStore::Slice(_) | OneItemStore::Pairs) => {
                Err(RuntimeError::new("Cannot assign to an immutable value"))
            }
            Err(err) => Err(err),
        })
    }

    /// `$obj.a = value` for the accessor of an element store.
    // Cost: O(a) besides the assignment, a = the accessor's arguments.
    fn assign_accessor_itself(
        &mut self,
        call: &crate::lvalue_call_values::ValueIndexAssignMethodArgs<'_>,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        let args = [
            call.invocant.clone(),
            call.method.clone(),
            call.method_args.cloned().unwrap_or_else(|| Value::real_array(Vec::new())),
            value.clone(),
            call.target_var.clone(),
        ];
        self.builtin_assign_method_lvalue(&args)
    }

    /// Handle `$obj.method<key> = value` — index assignment through a method accessor.
    /// Gets the current container (hash/array) via the accessor, modifies it, writes back.
    /// `positional` tells whether the subscript was written with `[ ]`.
    // Cost: O(n + t), n = copied aggregate elements, t = key validation/coercion cost.
    pub(super) fn builtin_index_assign_method_lvalue(
        &mut self,
        args: &[Value],
        positional: bool,
    ) -> Result<Value, RuntimeError> {
        let container = std::mem::take(&mut self.dispatch.writes_element_container);
        let stored = if positional {
            self.try_accessor_array_elem_store_lane(args)
        } else {
            self.try_accessor_hash_elem_store_lane(args)
        };
        if let Some(stored) = stored {
            return stored;
        }
        let Some(crate::lvalue_call_values::ValueLvalueCall::IndexAssignMethod(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::INDEX_ASSIGN_METHOD, args)
        else {
            return Err(RuntimeError::new(
                "__mutsu_index_assign_method_lvalue expects target, method, optional method args, index, value, var_name",
            ));
        };
        let mut vivified = None;
        let stored = self.store_under_accessor(args, &call, (positional, container), &mut vivified);
        if let (Err(_), Some(before)) = (&stored, vivified) {
            let target = call.invocant.deref_container();
            let method = call.method.to_string_value();
            let method_args = Self::sub_call_args_from_value(call.method_args);
            self.undo_accessor_vivification(target, &method, method_args, before)?;
        }
        stored
    }

    /// The general path of [`Self::builtin_index_assign_method_lvalue`], whose
    /// `args` are `call`. `vivified` receives the type object the accessor
    /// answered, when the store made a container for it. With `container` the
    /// store writes the element's container, whatever `ASSIGN-KEY` the
    /// aggregate's class has.
    // Cost: O(n + t), n = copied aggregate elements, t = key validation/coercion cost.
    fn store_under_accessor(
        &mut self,
        args: &[Value],
        call: &crate::lvalue_call_values::ValueIndexAssignMethodArgs<'_>,
        (positional, container): (bool, bool),
        vivified: &mut Option<Value>,
    ) -> Result<Value, RuntimeError> {
        // The invocant is read as a value: a `for` topic arrives as the
        // container it aliases (`for @a { .ops{$k} = $v }`).
        let target = call.invocant.deref_container();
        let method = call.method.to_string_value();
        let method_args = Self::sub_call_args_from_value(call.method_args);
        // An endless range among the indices needs the size of the array.
        if !crate::vm::vm_positional_index_key::names_endless_range(call.index)
            && let Some(keys) =
                crate::runtime::builtins_method_lvalue_slice::method_lvalue_slice_keys(call.index)
        {
            return self.index_assign_method_lvalue_slice(args, call.index_pos, keys, (positional, container));
        }
        let index = call.index.clone();
        let raw_value = call.value.clone();
        let is_bind = Self::is_bind_index_value(&raw_value);
        let (value, bind_source) = Self::unwrap_bind_index_value(raw_value);
        // An assignment copies the value into the element's own container. A
        // shared cell (an imported constant read from a method's closure comes as
        // the constant's `ContainerRef`) must not become the element, or the next
        // store through the element rewrites the constant (#16900).
        let value = if is_bind { value } else { value.into_deref() };
        let var_name = call.target_var.to_string_value();

        // ADR-0068 §4 step 3: an attribute-rooted element store on an INSTANCE
        // is guarded from HERE -- before the accessor runs -- keyed on the
        // invocant's attribute cell.
        //
        // The container the accessor hands back is the wrong key: it moves.
        // Measured across two threads writing one array attribute, the
        // attribute's `Gc<ArrayData>` took four distinct addresses in six
        // writes, so a guard keyed on it locked a different stripe almost every
        // time and excluded nothing, while the accessor call -- which reads the
        // live container's elements -- sat outside the region entirely. The
        // invocant's `Gc<InstanceAttrs>` is the one address every thread
        // reaching the same object agrees on and that no store moves: the same
        // measurement shows it identical on all six writes from both threads.
        //
        // Extending the region over the accessor dispatch is the decision
        // gc-contents-mut-cross-thread-aliased-writes (#7543) asked for.
        // It is safe against the obvious re-entrancy: a thread holds at most one
        // container-structure lock (`container_lock`'s at-most-one rule), so an
        // accessor that itself stores into a container takes no second lock and
        // cannot self-deadlock. What it does NOT cover is an accessor that
        // blocks on *another* thread while this one holds the stripe; no such
        // accessor exists in the suite, and the alternative -- leaving the read
        // of the live container unguarded -- is a use-after-free.
        let invocant_guard = match target.view() {
            ValueView::Instance { attributes, .. } => {
                let attrs_addr = crate::gc::Gc::as_ptr(&attributes) as usize;
                crate::value::container_lock::ContainerStructGuard::acquire(attrs_addr)
            }
            _ => None,
        };

        // Path accessors conventionally receive `(root, @steps)`. Resolve that
        // shape from the supplied root so the selected container stays anchored
        // there even when the accessor's `return-rw` temporary is unwound.
        let current = if matches!(target.view(), ValueView::Package(_))
            && let Some(root) = method_args.first()
            && let Some(steps) = method_args.get(1)
            && let ValueView::Array(steps, _) = steps.view()
        {
            let mut selected = root.clone();
            for step in steps.iter() {
                // Unwrap the containers a step may be wrapped in FIRST: an
                // itemized root (`my $root = %h.deepmap(...)`, which is how every
                // non-in-place Crane operation builds its copy) is a `Scalar`
                // around the Hash, and an element promoted by an earlier bind is
                // a `ContainerRef`. Unwrapping inside the step match instead
                // consumed the step without descending, so the walk came up one
                // level short and answered `Nil`.
                selected = deref_lvalue_value(selected);
                selected = match selected.view() {
                    ValueView::Hash(hash) => hash
                        .get(&step.to_string_value())
                        .cloned()
                        .unwrap_or(Value::NIL),
                    ValueView::Array(array, _) => step
                        .to_string_value()
                        .parse::<usize>()
                        .ok()
                        .and_then(|index| array.get(index).cloned())
                        .unwrap_or(Value::NIL),
                    // A `Pair` DOES `Associative`, so the accessor's own descent
                    // steps through it by key — a colonpair chain
                    // (`:a(:b(:c(True)))`, Crane's own fixture shape) is a
                    // nested `Pair`, not a nested `Hash`. Without this the walk
                    // answered `Nil` at the first Pair and the store below
                    // silently invented a container.
                    ValueView::Pair(key, val) if *key == step.to_string_value() => val.clone(),
                    ValueView::ValuePair(key, val)
                        if key.to_string_value() == step.to_string_value() =>
                    {
                        val.clone()
                    }
                    _ => Value::NIL,
                };
            }
            selected
        } else if method_args.is_empty()
            && let Some(read) =
                self.try_plain_accessor_value(&target, crate::symbol::Symbol::intern(&method))
        {
            // A plain generated accessor answers the attribute itself, as the
            // general call below would after its dispatch preamble.
            read?
        } else {
            self.call_method_with_values(target.clone(), &method, method_args.clone())?
        };
        // An rw accessor may expose a Proxy (the generated Configuration
        // accessors do). Indexing that accessor applies to the Proxy's FETCHed
        // aggregate; keeping the Proxy opaque makes the later Hash/Array arms
        // miss the store entirely. The eventual accessor writeback still uses
        // the Proxy's STORE when the modified aggregate is installed.
        let was_proxy = current.is_proxy_value();
        let current = if was_proxy {
            let proxy = current;
            let fetched = self.auto_fetch_proxy(&proxy)?;
            // A Proxy whose FETCH answers a type object holds no aggregate yet
            // (an unset array attribute behind an `is entry`-style accessor):
            // the element store autovivifies one and STOREs it through the
            // Proxy, then writes into what the Proxy now holds.
            if !is_bind && (matches!(fetched.view(), ValueView::Package(_)) || fetched.is_nil()) {
                let fresh = if positional {
                    Value::real_array(Vec::new())
                } else {
                    Value::hash(crate::value::ValueMap::default())
                };
                self.store_proxy_lvalue(&proxy, fresh)?;
                self.auto_fetch_proxy(&proxy)?
            } else {
                fetched
            }
        } else {
            current
        };
        // An accessor answering an immutable `Map` (`has Map:D $.env`) exposes
        // no writable element: `$o.env<k> = v` dies as `$map<k> = v` does.
        if is_bind
            && crate::runtime::buf_elements::is_buffer_with_elements(
                current.deref_container().descalarize(),
            )
        {
            return Err(RuntimeError::bind_lhs());
        }
        if current.is_immutable_map() {
            return Err(super::refuse_map_assignment(
                current.descalarize(),
                &index,
            ));
        }
        if !is_bind
            && let Some(done) =
                self.store_under_other_subscript(call, &current, &index, &value, positional)
        {
            return done;
        }
        // `$p.a[*-1] = v`: an index that depends on the number of elements
        // is known only now. `*` and an open Range name several elements.
        let index = self.length_relative_store_index(index, &current);
        if let Some(keys) = crate::runtime::builtins_method_lvalue_slice::method_lvalue_slice_keys(&index) {
            return self.index_assign_method_lvalue_slice(args, call.index_pos, keys, (positional, container));
        }
        // A Slip's element is stored to through its own container, or refused.
        if !is_bind
            && positional
            && let Some(stored) = crate::vm::vm_slip_element_store::store_into_slip(
                &current,
                &index.to_string_value(),
                &value,
            )
        {
            stored?;
            return Ok(value);
        }
        // An element that IS a `Proxy` (`@bound[1] := item(...)`) mediates its
        // own store, whatever handed the aggregate back.
        if !is_bind
            && let Some(existing) = Self::existing_element_container(
                &current,
                &index,
                positional,
            )
            && matches!(existing.view(), ValueView::Proxy { storer, .. } if !storer.is_nil())
        {
            self.store_proxy_lvalue(&existing, value.clone())?;
            return Ok(value);
        }
        // `$o.c[0] = v` for a `.c` that answers a Capture.
        if let Some(stored) =
            self.store_into_captured_element(&current, index.clone(), positional, call.value)
        {
            return stored;
        }
        // The element is stored into the aggregate FETCH handed back, in place,
        // and STORE is not called: that is what rakudo does (a Proxy-bound
        // attribute's trigger fires on assigning the attribute, not an
        // element of it). A FETCH that answers a copy loses the store there
        // too.
        if was_proxy && !is_bind {
            match (current.view(), index.view()) {
                (ValueView::Array(items, _), ValueView::Int(i)) if i >= 0 => {
                    let idx = i as usize;
                    if idx >= items.len() && !crate::runtime::utils::is_shaped_array(&current) {
                        current.array_grow_to(idx);
                    }
                    if current.array_set_in_place(idx, value.clone()) {
                        return Ok(value);
                    }
                }
                (ValueView::Hash(h), ValueView::Str(_)) if h.key_type.is_none() => {
                    if let Some(entry) = current.hash_autovivify(&index.to_string_value()) {
                        entry.hash_entry_write(value.clone());
                        return Ok(value);
                    }
                }
                _ => {}
            }
        }
        // An object that implements the subscript protocol itself (a class
        // with its own ASSIGN-POS, a `CArray[T]` mixin) takes the store through
        // it, as rakudo does; the accessor's container paths below would
        // replace it with a fresh aggregate.
        let container = (container && !is_bind)
            .then(|| self.store_into_element_container(&current, &index, &value, positional))
            .flatten();
        let in_storage = match container {
            Some(stored) => match stored? {
                Some(stored) => return Ok(stored),
                None => true,
            },
            None => false,
        };
        if !is_bind
            && !in_storage
            && let Some(result) = self.assign_through_object_location(
                &current,
                &index,
                &value,
                positional,
            )
        {
            result?;
            return Ok(value);
        }
        if !is_bind && crate::runtime::buf_elements::is_buffer_with_elements(
            current.deref_container().descalarize(),
        ) && let Some(stored) = self.store_into_plain_value(&current, &index, &value, positional)
        {
            return stored;
        }
        // An `is Array` / `is Hash` object checks its elements by the type its
        // storage has (`has Int @.a is M; ... $o.a[0] = "x"`).
        let storage = crate::vm::vm_storage_backed_instance::backing_container(
            current.deref_container().descalarize(),
        );
        let element_type = match storage.as_ref().map(Value::view) {
            Some(ValueView::Array(items, _)) => items.value_type.clone(),
            Some(ValueView::Hash(hash)) => hash.value_type.clone(),
            _ => None,
        };
        let value = if is_bind {
            value
        } else {
            self.checked_computed_element(element_type.as_deref(), None, value)?
        };
        // A hash-entry location (vivified when empty) is stored into in place
        // (#11355); see `rw_location_container`.
        let (current, in_place) =
            Self::rw_location_container(current, positional);
        // Slice 2a: the accessor may return a shared `ContainerRef` cell (e.g. a
        // Pair value aliasing a `=`-array-shared scalar `my $a = @src`). Deref it
        // for the element modify; the shared-Arc propagation below
        // (`overwrite_array_bindings_by_identity`, now cell-aware) reaches every
        // alias through the cell's inner Arc.
        // For a non-instance invocant (a Pair value, a package path accessor)
        // there is no attribute cell to key on, so the container the accessor
        // handed back is still the best available key. `acquire_for` is a no-op
        // when `invocant_guard` above already locked this thread's one stripe.
        let attr_cell_addr = match current.view() {
            ValueView::ContainerRef(cell) => Some(crate::gc::Gc::as_ptr(&cell) as usize),
            ValueView::Scalar(inner) if inner.is_container_ref() => match inner.view() {
                ValueView::ContainerRef(cell) => Some(crate::gc::Gc::as_ptr(&cell) as usize),
                _ => None,
            },
            _ => None,
        };
        let current = deref_lvalue_value(current);
        let current = if is_bind {
            current
        } else {
            match self.vivify_accessor_container(&target, &method, &method_args, &current, positional)? {
                Some(made) => {
                    *vivified = Some(current);
                    deref_lvalue_value(made)
                }
                None => current,
            }
        };
        // `$b.items[*-1] = v` on an `is Array` instance.
        let index = self.storage_store_index(index, &current);
        let mut source_install = None;
        let bound_cell = if is_bind && matches!(current.view(), ValueView::Hash(_)) {
            Some(Value::container_ref(self.bind_key_source_cell(
                bind_source.as_deref(),
                &value,
                &mut source_install,
            )))
        } else {
            None
        };
        let _struct_guard = invocant_guard.or_else(|| {
            crate::value::container_lock::ContainerStructGuard::acquire_for(
                attr_cell_addr,
                &current,
            )
        });

        // The accessor landed on a `Pair`. A `Pair` DOES `Associative`, so an
        // associative subscript descends into it and rakudo refuses at the value
        // it reaches — the same rule the chained-store walk and the
        // computed-target store follow, and the one Crane's
        // `CATCH { when X::Assignment::RO }` maps to `X::Crane::Replace::RO` /
        // `X::Crane::Remove::RO` (`Crane::At.at($root, @path){$step} = $value`,
        // the shape every non-in-place `Crane.replace`/`Crane.remove` is built
        // on). Falling through instead found neither a Hash nor an Array to
        // store into, reported success, and wrote a detached `Any` back over the
        // caller's variable.
        let index_key = match index.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].to_string_value(),
            ValueView::Seq(items) if items.len() == 1 => items[0].to_string_value(),
            ValueView::Slip(items) if items.len() == 1 => items[0].to_string_value(),
            _ => index.to_string_value(),
        };
        if !is_bind && let ValueView::Hash(hash) = current.view() {
            let key = if hash.key_type.is_some() {
                crate::runtime::utils::value_which_key(&index)
            } else {
                index_key.clone()
            };
            Self::check_assign_key_writable(&hash, &key)?;
        }
        if !is_bind
            && positional
            && Self::readonly_bound_array_element(&current, &index).is_some()
        {
            return Err(RuntimeError::immutable_value());
        }
        let index = if let Some(constraint) = self.hash_key_type(&current) {
            self.prepare_object_hash_key(&constraint, index)?
        } else {
            index
        };
        if let Some(err) = Self::pair_subscript_store_refusal(
            &current,
            positional,
            Some(index_key.as_str()),
        ) {
            return Err(err);
        }
        // The one shape the refusal above lets through: the Pair's value is a
        // real container, so the subscript addresses it and rakudo STOREs into
        // it (`Crane::At.at($root, @path){$step} = $value` landing on a
        // colonpair chain's leaf array, which is every nested `Crane.add`).
        if !positional
            && let Some(aggregate) =
                Self::pair_subscript_aggregate(&current, Some(index_key.as_str()))
        {
            self.store_into_aggregate_lvalue(&aggregate, value.clone())?;
            if let Some(root) = method_args.first() {
                self.env
                    .insert(var_name.clone(), detached_lvalue_value(root));
            }
            return Ok(value);
        }

        // Package-level `is rw` accessors with arguments (for example
        // `Crane::At.at($root, @path)`) return the selected container itself.
        // Mutate that container directly: invoking the accessor again as a
        // setter would resolve a new temporary instead of preserving the
        // returned container's identity.
        if matches!(target.view(), ValueView::Package(_)) {
            match current.view() {
                ValueView::Hash(hash) => {
                    let key = index.to_string_value();
                    let hash = unsafe { crate::value::gc_contents_mut(&hash) };
                    if let Some(bound) = &bound_cell {
                        hash.map.insert(key, bound.clone());
                    } else {
                        Value::hash_insert_through(&mut hash.map, key, value.clone());
                    }
                    if let Some((source, cell)) = source_install {
                        self.set_env_with_main_alias(&source, cell);
                    }
                    if let Some(root) = method_args.first() {
                        self.env
                            .insert(var_name.clone(), detached_lvalue_value(root));
                    }
                    return Ok(value);
                }
                ValueView::Array(array, _) => {
                    if let Ok(index) = index.to_string_value().parse::<usize>() {
                        let items = unsafe { crate::value::gc_contents_mut(&array) };
                        Self::autoviv_grow(
                            items,
                            index + 1,
                            Value::package(crate::symbol::wk::any()),
                        )?;
                        items.assign_elem_through_raw(index, value.clone());
                        if let Some(root) = method_args.first() {
                            self.env
                                .insert(var_name.clone(), detached_lvalue_value(root));
                        }
                        return Ok(value);
                    }
                }
                _ => {}
            }
        }

        // The accessor returned a `CArray[T]` *native handle*
        // (`$b.c[1] = 5`, `.c` an attribute accessor): element assignment
        // writes into native memory, not a throwaway Raku container --
        // the accessor-lvalue mirror of the computed-target arm in
        // `vm_var_assign_index_named.rs`'s `exec_index_assign_generic_op`
        // (#8031). Checked before the ASSIGN-POS/ASSIGN-KEY dispatch below:
        // a CArray handle never carries a user-defined one.
        if let ValueView::Instance {
            attributes,
            class_name,
            ..
        } = current.view()
            && attributes.contains_key("address")
            && let Some(elem) = class_name
                .resolve()
                .strip_prefix("CArray[")
                .and_then(|s| s.strip_suffix(']'))
            && let Ok(pos) = index.to_string_value().parse::<usize>()
        {
            let base = attributes
                .as_map()
                .get("address")
                .map(|v| crate::runtime::to_int(v) as usize)
                .unwrap_or(0);
            if self
                .native_carray_element_assign(elem, base, pos, &value)
                .is_some()
            {
                return Ok(value);
            }
        }

        // The accessor returned an Associative/Positional OBJECT (URI's
        // `$u.query<foo> = v` — `.query` yields a URI::Query instance):
        // dispatch the raku subscript protocol on it instead of treating it
        // as a plain container. Instance-internal mutation travels through
        // the shared attribute cell, so no write-back is needed.
        if let ValueView::Instance { class_name, .. } = current.view() {
            // `<k>` never reaches `ASSIGN-POS`: Red's ColumnMethods has one
            // and serves `<k>` through AT-KEY.
            let (primary, secondary) = if positional {
                ("ASSIGN-POS", Some("ASSIGN-KEY"))
            } else {
                ("ASSIGN-KEY", None)
            };
            let cn = class_name.resolve();
            let m = if self.has_user_method(&cn, primary) {
                Some(primary)
            } else if let Some(secondary) = secondary
                && self.has_user_method(&cn, secondary)
            {
                Some(secondary)
            } else {
                None
            };
            let idx_arg = match index.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                ValueView::Seq(items) if items.len() == 1 => items[0].clone(),
                ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                _ => index.clone(),
            };
            if let Some(m) = m {
                // A Pair VALUE must arrive as a positional argument, not be
                // eaten as a named arg.
                let val_arg = match value.view() {
                    ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
                    _ => value.clone(),
                };
                self.call_method_with_values(current.clone(), m, vec![idx_arg, val_arg])?;
                return Ok(value);
            }
            // ADR-0067 slice 5: no `ASSIGN-KEY`/`ASSIGN-POS`, so raku serves the
            // subscript with the object's own `AT-KEY`/`AT-POS` in lvalue mode
            // (`$u.query<foo> = 99` where `.query` is a subscriptable object).
            // The accessor hands back a LOCATION and ADR-0059's consumer writes
            // through it; without this the write fell out to the plain
            // container handling below and was silently dropped.
            //
            // Gated on rw-capability rather than on the returned shape, because
            // reaching the shape means *calling* the accessor — and a non-rw
            // accessor is one raku refuses to assign through anyway, so calling
            // it here would add a side effect for nothing.
            if let Some(accessor) =
                self.object_subscript_accessor(&current, positional)
                && self
                    .resolve_method(&cn, accessor, std::slice::from_ref(&idx_arg), &current)?
                    .is_some_and(|def| Self::method_is_rw_capable(&def))
            {
                let returned =
                    self.call_method_with_values(current.clone(), accessor, vec![idx_arg])?;
                if let Some(result) = self.assign_lvalue_container(&returned, value.clone()) {
                    result?;
                    return Ok(value);
                }
            }
        }

        // The accessor returned an `is Array` / `is Hash` subclass instance
        // (`$a.self[1] = 1`, `$o.arr[0] = 7`): store into its backing storage
        // in place, through the attribute cell every alias shares.
        // An `is Hash[V, K]` instance files the element by its key object.
        if let ValueView::Instance { attributes, .. } = current.view()
            && attributes
                .as_map()
                .get(crate::symbol::wk::hash_storage())
                .is_some_and(|held| matches!(held.view(), ValueView::Hash(map) if map.key_type.is_some()))
            && let Some(key) = (match index.view() {
                ValueView::Array(keys, _) => (keys.len() == 1).then(|| keys[0].clone()),
                ValueView::Seq(_) | ValueView::Slip(_) => None,
                _ => Some(index.clone()),
            })
            && let Some(stored) = self.try_hash_storage_delegate_qualified(
                &current,
                "ASSIGN-KEY",
                &[key, value.clone()],
            )
        {
            return stored;
        }
        if crate::runtime::builtins_multidim_assign_storage::store_into_storage_instance_element(&current, &index, &value) {
            return Ok(value);
        }

        // The accessor returned a punned ROLE object (`has %.Converter is
        // DBDish::TypeConverter`, then `$obj.Converter{Int} = $sub`). Its
        // subscript is served by the container attribute the role delegates
        // AT-KEY/ASSIGN-KEY to, and the mutation travels through the wrapped
        // instance's shared attribute cell, so nothing has to be written back
        // here. Without this the object was replaced by a plain Hash.
        if matches!(current.view(), ValueView::Mixin(..)) {
            let idx_arg = match index.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                ValueView::Seq(items) if items.len() == 1 => items[0].clone(),
                ValueView::Slip(items) if items.len() == 1 => items[0].clone(),
                _ => index.clone(),
            };
            if self
                .assign_role_mixin_element(&current, &idx_arg, &value, &None)?
                .is_some()
            {
                return Ok(value);
            }
        }

        // The accessor handed back a `Set`/`Bag`/`Mix` (`has $.seen = SetHash.new`,
        // then `$o.seen<k> = True` / `$o.seen<k>++`). A quant hash is a keyed
        // container of its own: the element store goes through its
        // `ASSIGN-KEY`, which mutates the shared node in place (every alias,
        // the attribute included, sees it) and refuses an immutable one with
        // `X::Assignment::RO`. The Hash/Array rebuild below would drop it.
        if !is_bind
            && matches!(
                current.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
        {
            let key = match index.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                _ => index.clone(),
            };
            // The assignment's value is the weight as the container keeps it.
            return self.call_method_with_values(current.clone(), "ASSIGN-KEY", vec![key, value]);
        }

        // Save Arc pointers before modifying (for shared container propagation)
        let old_array_arc = match current.view() {
            ValueView::Array(arc, ..) => Some(arc.clone()),
            _ => None,
        };
        let old_hash_arc = match current.view() {
            ValueView::Hash(arc) => Some(arc.clone()),
            _ => None,
        };

        // When assigning Nil to a container element with `is default(...)`,
        // restore the default value instead of Nil.
        // What a native element stores of the value (`300` is `44` in an
        // `int8` array); the assignment's own value stays the one assigned.
        let mut stored_value = None;
        let mut effective_value = if value.is_nil() {
            if let Some(def) = self.container_default(&current) {
                def
            } else {
                // Check class_attribute_default for instance attributes
                let class_default = if let ValueView::Instance { class_name, .. } = target.view() {
                    self.class_attribute_default_with_role_fallback(class_name.as_str(), &method)
                } else {
                    None
                };
                match class_default {
                    Some(def) => def,
                    // No `is default(...)`: an element of a typed container
                    // resets to its element type (`has Str %.p;
                    // $o.p<k> = Nil` stores `(Str)`), an untyped one to `Any`.
                    None if matches!(current.view(), ValueView::Hash(_) | ValueView::Array(..)) => {
                        self.typed_container_default(&current)
                    }
                    None => value.clone(),
                }
            }
        } else {
            value.clone()
        };

        // Type check for typed hash/array attribute subscript assignment
        // (e.g., $o.h<a> = 'b' where h is Int, or $o.a[2] = $*IN where a is Int)
        if let ValueView::Instance { class_name, .. } = target.view() {
            let tc = self.get_attr_type_constraint(class_name.as_str(), &method);
            let is_hash_attr = matches!(current.view(), ValueView::Hash(_));
            let is_array_attr = matches!(current.view(), ValueView::Array(..));
            // An object hash (`%.h{Str:D}`) checks elements against the value type.
            let elem_tc = tc.as_deref().map(|t| {
                crate::runtime::types::split_object_hash_constraint(t)
                    .0
                    .to_string()
            });
            // Only a `%`/`@` attribute's type is its elements' type: a
            // `has Hash $.h` that holds a Hash constrains the attribute itself
            // (EEL's `has Hash $.captures`, #16888).
            let elements_typed = tc.is_some()
                && match self.types.find_public_class_attribute(class_name.as_str(), &method) {
                    // The accessor's own attribute, found without cloning the
                    // class's attribute list.
                    Some(attr) => matches!(attr.sigil, '%' | '@'),
                    None => self
                        .types.collect_class_attributes(class_name.as_str())
                        .iter()
                        .find(|attr| attr.name == method)
                        .is_none_or(|attr| matches!(attr.sigil, '%' | '@')),
                };
            if (is_hash_attr || is_array_attr)
                && elements_typed
                && let Some(ref type_constraint) = elem_tc
                && !matches!(type_constraint.as_str(), "Mu" | "Any")
                && !effective_value.is_nil()
                && !self.declared_type_accepts(type_constraint, &effective_value)?
            {
                let sigil = if is_hash_attr { "%" } else { "@" };
                return Err(self.type_check_element_failure(
                    &format!("{sigil}!{method}"),
                    type_constraint,
                    &effective_value,
                ));
            }
            // Detect autovivification into typed hash attribute:
            // $o.h<key1><key2> = val  would autovivify h<key1> as a Hash,
            // but if h is typed (e.g. Int), a Hash is not a valid value.
            if is_hash_attr
                && elements_typed
                && let Some(ref type_constraint) = tc
                && !matches!(type_constraint.as_str(), "Mu" | "Any" | "Hash")
            {
                // The assignment target is a subscript on the hash.
                // If the value we're assigning is itself a subscript/nested assignment,
                // the effective_value would be valid, but the autovivification of the
                // intermediate key would create a Hash value, which fails the type check.
                // We detect this by checking if effective_value itself is a Hash
                // (which would happen in nested assignment like h<key><sub> = val).
                if matches!(effective_value.view(), ValueView::Hash(_)) {
                    return Err(crate::runtime::RuntimeError::new(format!(
                        "Type check failed in assignment to %{}; expected {} but got Hash",
                        method, type_constraint,
                    )));
                }
            }
        }
        // Also check via container type metadata (for non-attribute typed hashes/arrays)
        {
            let is_hash_attr = matches!(current.view(), ValueView::Hash(_));
            let is_array_attr = matches!(current.view(), ValueView::Array(..));
            if (is_hash_attr || is_array_attr)
                && let Some(info) = self.types.container_type_metadata(&current)
            {
                let constraint = &info.value_type;
                // An empty value_type means "no element constraint": a Map
                // carries embedded metadata (declared_type) with no value
                // type, and `hashdata_type_info` renders that as "" — checking
                // against it would reject EVERY assignment (`has %.h =
                // Map.new(...)`; `$obj.h{k} = v` — DBDish::Pg's
                // dynamic-types).
                if !constraint.is_empty()
                    && constraint != "Mu"
                    && constraint != "Any"
                {
                    if !self.declared_type_matches(constraint, &effective_value) {
                        return Err(self.typecheck_assignment_failure(
                            constraint,
                            &effective_value,
                            None,
                        ));
                    }
                    effective_value = self.coerced_element(constraint, effective_value)?;
                    stored_value = Some(Self::wrap_native_int_by_constraint(
                        constraint,
                        effective_value.clone(),
                    )?);
                }
            }
        }

        // ADR-0036: `$p.value<k> = v` / `$p.value[i] = v` on a Pair. A Pair
        // BINDS its value (rakudo's BUILD does `$!value := value`), so the pair
        // and the variable it was built from are the *same* container and the
        // element write belongs in it, in place. The clone-and-rebind below
        // would fork them: `overwrite_*_bindings_by_identity` moves the
        // variable onto the fresh `Gc` while the pair keeps the old one, so
        // only the first write is ever visible through both
        // (`t/pair-value-writethrough-coherence.t`).
        if matches!(method.as_str(), "value" | "key")
            && matches!(
                target.view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            )
        {
            match current.view() {
                ValueView::Hash(h) if h.key_type.is_none() => {
                    let key = index.to_string_value();
                    if let Some(bound) = &bound_cell {
                        let hash = unsafe { crate::value::gc_contents_mut(&h) };
                        hash.map.insert(key, bound.clone());
                        if let Some((source, cell)) = source_install {
                            self.set_env_with_main_alias(&source, cell);
                        }
                        return Ok(effective_value);
                    } else if let Some(entry) = current.hash_autovivify(&key) {
                        entry.hash_entry_write(effective_value.clone());
                        return Ok(effective_value);
                    }
                }
                ValueView::Array(items, _) => {
                    let idx = crate::runtime::to_int(&index) as usize;
                    if idx >= items.len() && !crate::runtime::utils::is_shaped_array(&current) {
                        current.array_grow_to(idx);
                    }
                    if current.array_set_in_place(
 idx,
 stored_value.as_ref().unwrap_or(&effective_value).clone(),
) {
                        return Ok(effective_value);
                    }
                }
                _ => {}
            }
        }

        // `X.method[i] = v` / `X.method<k> = v` on a plain (non-instance)
        // receiver: there is no accessor to call back as a setter, so the
        // element store belongs in whatever mutable container the method
        // handed back, in place -- raku's `(X.method)[i] = v`. When that is
        // the receiver's own container (`.self` #9197, `.list`, `%h.Hash`)
        // the receiver sees the store; when it is a fresh copy (`.Array`,
        // `.clone`) the store lands in the discarded temporary and the
        // receiver is unchanged (#9208). An immutable `List` (and any
        // non-container return) falls through and is refused, as raku does.
        // The container an rw method's location holds is stored into the same
        // way: it is the location's own.
        let plain_receiver = is_plain_method_receiver(&target);
        if (plain_receiver || in_place) && is_mutable_store_container(&current) {
            match current.view() {
                ValueView::Hash(h) if h.key_type.is_none() => {
                    let key = index.to_string_value();
                    if let Some(entry) = current.hash_autovivify(&key) {
                        entry.hash_entry_write(effective_value.clone());
                        return Ok(effective_value);
                    }
                }
                ValueView::Array(items, _) => {
                    let idx = crate::runtime::to_int(&index) as usize;
                    if idx >= items.len() && !crate::runtime::utils::is_shaped_array(&current) {
                        current.array_grow_to(idx);
                    }
                    if current.array_set_in_place(
 idx,
 stored_value.as_ref().unwrap_or(&effective_value).clone(),
) {
                        return Ok(effective_value);
                    }
                }
                _ => {}
            }
        }
        // A plain receiver's method handing back an immutable `List`
        // (`.self` on a List, `$p.List`) is refused naming the List, before
        // the copy-and-rebind below could leak the write into the variable.
        // An instance's accessor can hand back an immutable `List` too: an
        // `@` attribute rebound with `@!a := @!a.List` (Markdown::Lex's
        // `Table`, `CodeFence`) must refuse `$obj.a[0] = x` like any List.
        if (plain_receiver || matches!(target.view(), ValueView::Instance { .. }))
            && let ValueView::Array(items, kind) = current.view()
            && matches!(
                kind,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
            )
            && let slot = crate::runtime::to_int(&index)
                .try_into()
                .ok()
                .and_then(|idx: usize| items.get(idx))
            && !slot.is_some_and(Value::is_container_ref)
        {
            return Err(RuntimeError::assignment_ro_value(current.clone())
                .refusing(slot.map_or(Value::NIL, Value::deref_container)));
        }
        // A method handing back a `Seq` (`$s.comb[0] = 1`): its element is
        // written through the container it is, or refused itself.
        if (plain_receiver || matches!(target.view(), ValueView::Instance { .. }))
            && positional
            && !is_bind
            && matches!(current.view(), ValueView::Seq(_))
        {
            let element =
                self.call_method_with_values(current.clone(), "AT-POS", vec![index.clone()])?;
            if let ValueView::ContainerRef(cell) = element.view()
                && !cell.is_readonly()
            {
                Value::store_through_cell(&cell, &effective_value);
                return Ok(effective_value);
            }
            let held = element.deref_container();
            return Err(self.assignment_ro_error_for(held.clone()).refusing(held));
        }
        // The same for a method handing back a plain non-container value
        // (`$s.Str[0] = 1`, `$n.Int[0] = 1`, `$n.Str<k> = 1`): the element
        // store has nothing to land in, so it is refused exactly like the
        // subscript store into a `$` holding that value -- "Cannot modify an
        // immutable Str (ab)" / "Type Int does not support associative
        // indexing." -- instead of the copy-and-write-back below silently
        // doing nothing (#9256).
        // An instance's accessor (an rw attribute, or an rw method's location)
        // holding such a value is refused the same way (#11653).
        if (plain_receiver || matches!(target.view(), ValueView::Instance { .. }))
            && let Some(err) = self.scalar_subscript_protocol_error(&current, positional)
        {
            return match index.view() {
                // Index 0 of a scalar is the container that holds it.
                ValueView::Int(0) if positional && !is_bind => {
                    self.assign_accessor_itself(call, &value)
                }
                ValueView::Int(_) if positional && !is_bind => {
                    Err(RuntimeError::out_of_range("Index", index.clone(), "0..0"))
                }
                _ => Err(err),
            };
        }

        // The accessor handed back the attribute's own container: store into
        // it, so every `:=` alias of the attribute sees the write (#10897).
        if method_args.is_empty()
            && self.store_accessor_element_in_place(
                &target,
                &method,
                &current,
                &index,
                bound_cell
.as_ref()
.or(stored_value.as_ref())
.unwrap_or(&effective_value),
                bound_cell.is_some(),
            )?
        {
            if let Some((source, cell)) = source_install {
                self.set_env_with_main_alias(&source, cell);
            }
            return Ok(effective_value);
        }

        // Modify the container
        let updated = {
            let is_object_hash =
                matches!(current.view(), ValueView::Hash(h) if h.key_type.is_some());
            let key = if !is_object_hash && Self::key_runs_str(&index) {
                // A bare type object keyed into a plain (Str-keyed) hash
                // attribute coerces to "" with Rakudo's "uninitialized value
                // of type X in string context" warning, matching the lookup
                // path (DBDish::Pg keys converters by type object).
                self.plain_hash_key(&index)?
            } else {
                index.to_string_value()
            };
            match current.view() {
                ValueView::Hash(h) => {
                    // Check for autovivification via nested subscript assignment:
                    // If the hash attribute has a type constraint and the key doesn't exist,
                    // Raku would normally autovivify a hash value, but for typed Int/etc,
                    // this should fail because {} is not an Int.
                    // (This is handled by type check above for the actual value being assigned.)
                    let mut new_hash = (**h).clone();
                    if new_hash.key_type.is_some() {
                        // An object hash (`has %.a{Str:D}`) stores `.WHICH`
                        // keys and records the key object.
                        let which = crate::runtime::utils::value_which_key(&index);
                        new_hash
                            .original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(which.clone(), index.clone());
                        if let Some(bound) = &bound_cell {
                            new_hash.map.insert(which, bound.clone());
                        } else {
                            Value::hash_insert_through(
                                &mut new_hash.map,
                                which,
                                effective_value.clone(),
                            );
                        }
                    } else {
                        if let Some(bound) = &bound_cell {
                            new_hash.map.insert(key, bound.clone());
                        } else {
                            Value::hash_insert_through(
                                &mut new_hash.map,
                                key,
                                effective_value.clone(),
                            );
                        }
                    }
                    Value::hash(new_hash)
                }
                ValueView::Array(items, kind) => {
                    let idx = crate::runtime::to_int(&index) as usize;
                    let mut new_items = (**items).clone();
                    // A typed container keeps its element type, and a native
                    // one (`has int @.c` is an `array[int]`) fills the gap
                    // with its zero, as an element store on the variable does.
                    let meta = self.types.container_type_metadata(&current);
                    if idx >= new_items.len() {
                        if crate::runtime::utils::is_shaped_array(&current) {
                            return Err(RuntimeError::new("Index out of bounds"));
                        }
                        let native = meta.as_ref().map(|m| m.value_type.as_str()).filter(|t| {
                            crate::runtime::native_types::is_native_array_element_type(t)
                        });
                        // The skipped slots stay holes (`.List` reads them as
                        // `Nil`), as an element store on the variable leaves them.
                        Self::autoviv_resize_tracking(
                            &mut new_items,
                            idx,
                            Self::native_fill_for_constraint(native),
                        )?;
                    }
                    new_items.replace_elem_raw(idx, effective_value.clone());
                    let rebuilt = Value::array_with_kind(crate::gc::Gc::new(new_items), kind);
                    match meta {
                        Some(meta) => self.tag_container_metadata(rebuilt, meta),
                        None => rebuilt,
                    }
                }
                // The accessor's location holds `Any` (`has $.x is rw` never
                // assigned): the element store autovivifies an Array or a
                // Hash into it, as rakudo does, and the setter below installs
                // it (#11653). A non-rw accessor refuses that write-back.
                _ if current.is_nil() || current.is_any_type_object() => {
                    if positional {
                        let idx = crate::runtime::to_int(&index).max(0) as usize;
                        let mut items = vec![Value::package(crate::symbol::wk::any()); idx];
                        items.push(effective_value.clone());
                        Value::real_array(items)
                    } else {
                        let mut map = ValueMap::default();
                        Value::hash_insert_through(&mut map, key, effective_value.clone());
                        Value::hash(map)
                    }
                }
                _ => return Ok(effective_value),
            }
        };

        // Propagate container changes to all instances sharing the same
        // Arc (handles clone semantics where multiple instances share the
        // same array/hash container).
        if let Some(old_arc) = &old_array_arc {
            self.propagate_shared_array_in_instances(old_arc, &updated);
            // Also propagate to plain variables sharing the same Arc, so a
            // mutation through a Pair value (`$pair.value[0] = x`) writes back
            // to the source variable the Pair aliases (`my $a = [...]; $p = ($a
            // => $a); $p.value[0] = x` updates `$a`). See roast S02-types/pair.t.
            self.overwrite_array_bindings_by_identity(old_arc, updated.clone());
        }
        if let Some(old_arc) = &old_hash_arc {
            self.propagate_shared_hash_in_instances(old_arc, &updated);
            self.overwrite_hash_bindings_by_identity(old_arc, updated.clone());
        }

        // Write back via the setter -- or, for a `$` attribute sharing a
        // source container by `=` (#9041), through that shared cell.
        if self.store_through_attr_value_share(&target, &method, &method_args, &updated) {
            return Ok(effective_value);
        }
        // `%$pair<k> = v` / `$pair.hash<k> = v`: coercing a value that is not
        // an aggregate (a `Pair`, a `List`) answers a fresh one, and the store
        // went into that temporary; rakudo drops it. There is nothing to write
        // back into (Coro::Simple's tree walker).
        if matches!(method.as_str(), "hash" | "Hash" | "Map" | "list" | "List" | "Array" | "array")
            && !matches!(
                target.view(),
                ValueView::Instance { .. }
                    | ValueView::Package(_)
                    | ValueView::Mixin(..)
                    | ValueView::Hash(_)
                    | ValueView::Array(..)
            )
        {
            return Ok(effective_value);
        }
        // A user method that is not rw (`method h { %!h.clone }`) handed back
        // a container of its own: the element store went into it, and rakudo
        // drops it with that container. A returned attribute container was
        // updated in place by the propagation above (#21257).
        if let ValueView::Instance { class_name, .. } = target.view()
            && let Some(def) =
                self.resolve_method(class_name.as_str(), &method, &method_args, &target)?
            && crate::runtime::methods_mut_method_lvalue::method_refuses_lvalue_store(&def)
        {
            return Ok(effective_value);
        }
        self.assign_method_lvalue_with_values(
            if var_name.is_empty() {
                None
            } else {
                Some(var_name.as_str())
            },
            target,
            &method,
            method_args,
            updated,
            true,
        )?;
        if let Some((source, cell)) = source_install {
            self.set_env_with_main_alias(&source, cell);
        }
        Ok(effective_value)
    }

    /// Handle `$obj.method<key>:delete` — element delete through a method accessor.
    /// Gets the current container (hash/array) via the accessor, removes the
    /// element from it in place, and returns the removed value (or the
    /// container's `is default(...)` for an absent key). The fourth argument
    /// (the invocant's variable name) is no longer needed: nothing is written
    /// back.
    // Cost: O(1) expected for a Hash key, O(1) for an Array index, plus the
    // accessor call.
    pub(super) fn builtin_index_delete_method_lvalue(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::IndexDeleteMethod(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::INDEX_DELETE_METHOD, args)
        else {
            return Err(RuntimeError::new(
                "__mutsu_index_delete_method_lvalue expects target, method, index, var_name",
            ));
        };
        // The invocant is read as a value: a `for` topic arrives as the
        // container it aliases (`for @a { .ops{$k}:delete }`).
        let target = call.invocant.deref_container();
        let method = call.method.to_string_value();
        let index = call.index.clone();
        // Deletion mutates the returned container in place; the historic
        // writeback argument is still part of the call layout.
        let _target_var = call.target_var;

        let current = self.call_method_with_values(target.clone(), &method, Vec::new())?;
        let current = match current.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            _ => current,
        };
        // The default returned for an absent key: the container's own
        // `is default(...)`, else the attribute's declared default, else Nil.
        let absent_default = self.container_default(&current).or_else(|| {
            if let ValueView::Instance { class_name, .. } = target.view() {
                self.class_attribute_default_with_role_fallback(class_name.as_str(), &method)
            } else {
                None
            }
        });

        // The accessor answered an object that declares the subscript protocol
        // itself (Red's `.num1<k>:delete`, `.num1` a column whose `DELETE-KEY`
        // records the removal): the object owns the delete, nothing is written
        // back.
        // (An `is rw` accessor answers a Proxy: the object is what it FETCHes.)
        let protocol_object = if current.is_proxy_value() {
            self.auto_fetch_proxy(&current)?
        } else {
            current.clone()
        };
        if let Some(answer) = self.delete_through_subscript_protocol(
            &protocol_object,
            &index,
            crate::opcode::SubscriptKind::Unknown,
        )? {
            return Ok(answer);
        }

        // The accessor answered the container itself (a Hash or Array is a
        // reference type): the element is removed from that node in place,
        // which every holder of it -- the attribute above all -- observes, as
        // in rakudo. The former copy-and-write-back needed a setter, so a
        // plain accessor or an `is rw` method answering `nqp::getattr` died
        // with "not rw" / "does not expose an assignable attribute" (Red's
        // dirty-tracked `$model.map<k>:delete`). An `is rw` accessor's Proxy
        // is addressed by what it FETCHes.
        let container = protocol_object;
        // A `Map` (a `Capture`'s `.hash`) or a `List` is immutable: the
        // in-place removal below must refuse it, as rakudo does.
        if container.is_immutable_map() {
            return Err(make_x_immutable_error("DELETE-KEY", "Map"));
        }
        if let ValueView::Array(_, crate::value::ArrayKind::List) = container.view() {
            return Err(make_x_immutable_error("DELETE-POS", "List"));
        }
        let removed = match container.view() {
            ValueView::Hash(h) => {
                // An object hash (`has %.a{Str:D}`) stores `.WHICH` keys.
                let key = if h.key_type.is_some() {
                    crate::runtime::utils::value_which_key(&index)
                } else if Self::key_runs_str(&index) {
                    self.plain_hash_key(&index)?
                } else {
                    index.to_string_value()
                };
                let node = h.clone();
                // SAFETY: audited aliased in-place container write (see
                // `value::aliased_mut`), the one an element store makes on a
                // shared node: no borrow into the node is live across it, and
                // it runs on the executing thread.
                let data: &mut crate::value::HashData =
                    unsafe { crate::value::gc_contents_mut(&node) };
                data.remove(&key)
                    .unwrap_or_else(|| absent_default.clone().unwrap_or_else(|| Value::package(crate::symbol::wk::any())))
            }
            ValueView::Array(items, kind) => {
                let idx = crate::runtime::to_int(&index);
                if idx < 0 {
                    return Ok(absent_default.unwrap_or_else(|| Value::package(crate::symbol::wk::any())));
                }
                let shaped = kind.is_shaped();
                let node = items.clone();
                // SAFETY: as for the Hash arm above.
                let data: &mut crate::value::ArrayData =
                    unsafe { crate::value::gc_contents_mut(&node) };
                // The one `DELETE-POS` routine: the slot becomes a hole (it
                // reads `(Any)`, `:exists` is False) and trailing holes go.
                crate::runtime::methods_subscript_protocol::delete_pos_in_array_data(data, idx as usize, shaped)
            }
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                crate::runtime::refuse_quanthash_removal(&container)?;
                Self::delete_from_container(&mut container.clone(), index, "Any")?
            }
            _ => return Ok(absent_default.unwrap_or(Value::NIL)),
        };
        Ok(removed)
    }

    /// `temp $obj.attr = v`: remember what `$obj.attr` holds now, to put back
    /// through the same rw accessor when the scope exits (#16144). Arguments:
    /// invocant, method name, method arguments (an array), and optionally
    /// whether this is a `temp` (the default) rather than a `let`, which
    /// restores only when its scope fails (#18392). Answers `Nil`.
    // Cost: O(1) plus the accessor call and the snapshot of its value.
    pub(super) fn builtin_temp_method_save(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 3 {
            return Err(RuntimeError::new(
                "__mutsu_temp_method_save expects target, method name and method args",
            ));
        }
        let target = args[0].clone();
        let method = args[1].to_string_value();
        let method_args = match args[2].view() {
            ValueView::Array(items, ..) => items.to_vec(),
            ValueView::Nil => Vec::new(),
            _ => vec![args[2].clone()],
        };
        let is_temp = args.get(3).is_none_or(|flag| flag.truthy());
        let old = self.call_method_with_values(target.clone(), &method, method_args.clone())?;
        if self.is_readonly_scalar_accessor(&target, &method) {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        let old = old.deref_container();
        // The accessor of an `@`/`%` attribute answers the container that the
        // assignment fills.
        let old = match self.aggregate_attr_sigil(&target, &method) {
            Some(_) => crate::vm::vm_misc_block::snapshot_container_for_temp(&old),
            None => old,
        };
        self.control.let_saves_push_method_attr(target, method, method_args, old, is_temp);
        Ok(Value::NIL)
    }

    /// Whether `method` on `target` is the generated accessor of a `$`
    /// attribute that is not `is rw`, which answers a value.
    // Cost: O(d), d = MRO depth.
    fn is_readonly_scalar_accessor(&mut self, target: &Value, method: &str) -> bool {
        let target = target.unwrap_varref().deref_container();
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let class = class_name.as_str();
        self.types
            .find_public_class_attribute(class, method)
            .is_some_and(|attr| attr.sigil == '$' && !attr.is_rw)
            && !self.types.class_has_user_method(class, method)
    }

    /// The sigil of the `@`/`%` attribute whose public accessor `method` is on
    /// `target`.
    // Cost: O(d), d = MRO depth.
    fn aggregate_attr_sigil(&mut self, target: &Value, method: &str) -> Option<char> {
        let target = target.unwrap_varref().deref_container();
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        self.types
            .find_public_class_attribute(class_name.as_str(), method)
            .map(|attr| attr.sigil)
            .filter(|sigil| matches!(sigil, '@' | '%'))
    }

    // Cost: O(p + n + c), p = method arguments, n = realized sequence elements,
    // c = invoked method and store cost.
    pub(super) fn builtin_assign_method_lvalue(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // `$obj.m++` stores the stepped value here when `m` answered no
        // container. A refusal is the operator's then, not the assignment's.
        let operator = self
            .dispatch
            .pending_call_arg_sources()
            .and_then(|sources| {
                sources
                    .iter()
                    .flatten()
                    .find_map(|name| crate::ast::call_result::step_operator(name))
            })
            .map(str::to_string);
        self.assign_method_lvalue(args).map_err(|err| match operator {
            Some(operator) if is_assignment_ro(&err) => {
                super::incdec_rw_sub::incdec_requires_mutable_error(
                    &operator,
                    args.get(3).map(|v| v.unwrap_varref()),
                )
            }
            _ => err,
        })
    }

    // Cost: that of [`Self::builtin_assign_method_lvalue`].
    fn assign_method_lvalue(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::AssignMethod(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::ASSIGN_METHOD, args)
        else {
            return Err(RuntimeError::new(
                "__mutsu_assign_method_lvalue expects target, method name, method args, and value",
            ));
        };
        let target = call.invocant.clone();
        // `$d.$m() = v` with a native/accessor Method object assigns through
        // the object's own candidate, not the invocant's override (#10344).
        let method = match self.types.bound_method_object_name(call.method, &target) {
            Some(qualified) => qualified.as_str().to_string(),
            None => call.method.to_string_value(),
        };
        // NOTE: these keep their containers. The method's own arguments reach us
        // inside an `ArrayLiteral` carrier and ADR-0040 makes an `Array` element
        // a `Scalar` container at the store, so a *variable* argument arrives as
        // a `ContainerRef` while a literal one arrives bare — and that asymmetry
        // is load-bearing for a user routine with a raw/rw parameter
        // (`class C { method m(\x) is rw { x } }; C.new.m($a) = 5` must reach
        // `$a`, ADR-0067 slice 2/3a). A *native* lvalue method whose arguments
        // are plain offsets instead reads through the container itself; see
        // `assign_substr_rw`, where taking a `ContainerRef` at face value made a
        // variable length fall to the "no length given" default.
        let method_args = match call.method_args.view() {
            ValueView::Array(items, ..) => items.to_vec(),
            ValueView::Nil => Vec::new(),
            _ => vec![call.method_args.clone()],
        };
        // ADR-0040's store boundary, Proxy half: the whole call is exempt from
        // the caller's argument auto-FETCH (`skip_proxy_fetch`) because the
        // TARGET must keep its container, but the assigned VALUE is an ordinary
        // rvalue — `$obj.attr = $p` stores what `$p` FETCHes.
        let value = self.fetch_proxy_for_store(call.value.clone())?;
        // The assigned value is an rvalue: a variable argument arrives as the
        // variable's own cell (`$msg.opcode = Binary`, an imported term), and
        // storing that cell would alias the attribute to the variable. The
        // next store then wrote the cell into itself (a cycle that hung every
        // later read of the variable). An itemized share (`$o.a = @b`) keeps
        // its cell: that flavour is the value-share mark (ADR-0097).
        let value = match value.view() {
            ValueView::ContainerRef(_) if !value.container_ref_is_itemized() => {
                value.deref_container()
            }
            _ => value,
        };
        // An `@`/`%` attribute's store iterates the Seq, which consumes it.
        let value = match self.aggregate_attr_sigil(&target, &method) {
            Some(sigil) if value.is_seq_value() => self.own_seq_for_store(value, sigil)?,
            _ => value,
        };
        // A list-valued accessor assignment (`$obj.data .= grep &pred`)
        // receives grep's lazy Seq as the rvalue.  Force it eagerly so an
        // `@`/`%` accessor's in-place replacement (`replace_container_contents`)
        // sees a concrete source rather than an unconsumed lazy generator.
        self.reify_map_grep_seq(&value)?;
        // A `$`-sigil accessor keeps the (now-forced) Seq AS a Seq: raku
        // records the `$` container on the Seq handle rather than replacing
        // the value, so `$obj.w = (1,2,3).Seq` stays a Seq to every later
        // consumer (`itemize_attr_store_value`'s own `Seq` arms retag the
        // handle for exactly this). Only an `@`/`%` target -- whose store
        // needs a real Array/Hash -- gets the eager `coerce_to_array` (#9042).
        let value = if value.is_seq_value()
            && !self.method_lvalue_is_scalar_attr(&target, &method, &method_args)
        {
            crate::runtime::coerce_to_array(value)
        } else {
            value
        };
        let target_var = call.target_var.and_then(|v| {
            let name = v.to_string_value();
            if name.is_empty() { None } else { Some(name) }
        });
        let preserve_hash_entries = matches!(
            call.preserve_hash_entries.map(Value::view),
            Some(ValueView::Bool(true))
        );
        // The compiler tags `$.attr = value` separately from an explicit
        // `$obj.attr = value`: a non-rw scalar accessor must report the
        // immutable value it returned, while the explicit method-lvalue form
        // reports that the method is not rw. Keep the marker out of
        // `target_var`, since that slot is a real caller writeback name.
        let dot_twigil = matches!(call.dot_twigil.map(Value::view), Some(ValueView::Bool(true)));
        if dot_twigil
            && self.check_dot_twigil_accessor_writable(&format!(".{method}"), false, Some(&value))?
        {
            return Ok(value);
        }
        self.assign_method_lvalue_with_values(
            target_var.as_deref(),
            target,
            &method,
            method_args,
            value,
            preserve_hash_entries,
        )
    }
}

/// Whether `err` is an `X::Assignment::RO`.
// Cost: O(1).
fn is_assignment_ro(err: &RuntimeError) -> bool {
    matches!(err.exception_value().view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("X::Assignment::RO"))
}

pub(super) fn deref_lvalue_value(mut value: Value) -> Value {
    for _ in 0..256 {
        match value.view() {
            ValueView::ContainerRef(_) => value = value.deref_container(),
            ValueView::Scalar(inner) => value = inner.clone(),
            _ => return value,
        }
    }
    value
}

/// A method receiver with no accessor to call back as a setter: not an
/// instance (attribute accessors write back), not a role mixin, not a
/// `Pair` (`.value`/`.key` have their own in-place arm) and not a package
/// (path accessors are resolved from their root argument).
// Cost: O(1).
fn is_plain_method_receiver(target: &Value) -> bool {
    let target = deref_lvalue_value(target.clone());
    !matches!(
        target.view(),
        ValueView::Instance { .. }
            | ValueView::Mixin(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Package(_)
    )
}

/// A container an element store can land in directly: a real `Array`
/// (not an immutable `List`) or a plain Str-keyed `Hash`.
// Cost: O(1).
fn is_mutable_store_container(current: &Value) -> bool {
    match current.view() {
        ValueView::Array(_, kind) => matches!(
            kind,
            crate::value::ArrayKind::Array
                | crate::value::ArrayKind::ItemArray
                | crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped
        ),
        ValueView::Hash(h) => h.key_type.is_none(),
        _ => false,
    }
}

fn detached_lvalue_value(value: &Value) -> Value {
    match value.view() {
        ValueView::ContainerRef(cell) => {
            detached_lvalue_value(&cell.load())
        }
        ValueView::Hash(hash) => Value::hash(
            hash.iter()
                .map(|(key, value)| (key.clone(), detached_lvalue_value(value)))
                .collect::<ValueMap>(),
        ),
        ValueView::Array(array, kind) => Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(
                array
                    .iter()
                    .map(detached_lvalue_value)
                    .collect::<Vec<_>>(),
            )),
            kind,
        ),
        _ => value.clone(),
    }
}
