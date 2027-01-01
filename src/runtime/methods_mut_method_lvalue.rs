use crate::value::LiteralValueExt;
use super::*;
use crate::meta_ns::MetaNs;
/// What a built-in method gets for `arg`: the value without its container, and
/// a named argument with such a value.
// Cost: O(1).
fn read_argument(arg: Value) -> Value {
    let named = match arg.view() {
        ValueView::Pair(key, held) if held.is_container_ref() => {
            Some(Value::pair(key.to_string(), held.deref_container()))
        }
        _ => None,
    };
    named.unwrap_or_else(|| {
        if arg.is_container_ref() {
            arg.deref_container()
        } else {
            arg
        }
    })
}

impl Interpreter {

    /// `$obj.method = value` found no matching method overload, no attribute
    /// accessor and no lvalue row for `method` on `class_name`. An overload of
    /// that name whose signature did not match is X::Multi::NoMatch. Any other
    /// name is called as it is without the assignment: an undeclared one
    /// raises X::Method::NotFound, and what a built-in one answers takes the
    /// value or refuses it (`$buf.elems = 3` is "Cannot modify an immutable
    /// Int (2)").
    // Cost: that of the method called.
    fn assign_to_method_result(
        &mut self,
        target: &Value,
        class_name: &str,
        method: &str,
        args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if self.types.class_has_user_method(class_name, method) {
            return Err(self.user_method_no_match(target, class_name, method, &args));
        }
        // Some built-in methods (`Buf.bytes`) are rows of the native table only.
        let result = match self.try_native_method(target, Symbol::intern(method), &args) {
            Some(answer) => answer?,
            None => self.call_method_with_values(target.clone(), method, args)?,
        };
        self.assign_through_rw_result(result, value)
    }

    /// Write `value` into element `idx` of the array `target` for an
    /// rw-method lvalue (`@a.head = v`, `@a.tail ~= 'x'`, `@a.first(…) = v`).
    ///
    /// The write goes **into the container** (`array_set_in_place`), not into a
    /// freshly-built array rebound under the target's *name*. Rebinding by name
    /// only ever reached a plain lexical: a private/public attribute array
    /// (`@!numbers.tail ~= 'x'`), a closure-captured array, or an array reached
    /// through any other holder has no env entry under that name to rebind, so
    /// the mutation was silently dropped. Mutating the one canonical container
    /// reaches every holder by construction.
    ///
    /// The name-keyed `insert_through` is still performed as a *fallback* for
    /// the shapes where `target` is a detached copy rather than the live
    /// container (a lazily materialized/native-backed read), so no previously
    /// working case regresses.
    pub(super) fn write_array_slot_lvalue(
        &mut self,
        target_var: Option<&str>,
        target: &Value,
        kind: crate::value::ArrayKind,
        idx: usize,
        value: Value,
    ) {
        if target.array_set_in_place(idx, value.clone()) {
            return;
        }
        let ValueView::Array(items, _) = target.view() else {
            return;
        };
        let mut updated = items.to_vec();
        if idx >= updated.len() {
            return;
        }
        updated[idx] = value;
        let replacement = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(updated)),
            kind,
        );
        if let Some(var_name) = target_var {
            self.env.insert_through(var_name.to_string(), replacement);
        }
    }


    /// Assign `value` through what `method` answers on `target`. When the
    /// caller wants the container (`assigned_container`), it is noted: that of
    /// a plain accessor's attribute here, any other where the store goes.
    // Cost: that of the method called, plus the store.
    pub(crate) fn assign_method_lvalue_with_values(
        &mut self,
        target_var: Option<&str>,
        target: Value,
        method: &str,
        method_args: Vec<Value>,
        value: Value,
        preserve_hash_entries: bool,
    ) -> Result<Value, RuntimeError> {
        let substring = matches!(method, "substr-rw" | "subbuf-rw");
        let accessor = (self.topic_state.assigned_container.is_some() && method_args.is_empty())
            .then(|| target.unwrap_varref().deref_container());
        let stored = self.store_through_method(
            target_var,
            target,
            method,
            method_args,
            value,
            preserve_hash_entries,
        )?;
        if let Some(invocant) = accessor
            && let Some(cell) = self.plain_accessor_container(&invocant, method)
        {
            self.topic_state.assigned_container = Some(Some(cell));
        } else if substring && let Some(noted) = &mut self.topic_state.assigned_container {
            // The store went into the whole string, of which a part was meant.
            *noted = None;
        }
        Ok(stored)
    }

    /// `container` took the value of the assignment that is running.
    // Cost: O(1).
    pub(crate) fn note_assigned_container(&mut self, container: &Value) {
        if let Some(noted) = &mut self.topic_state.assigned_container {
            *noted = Some(container.clone());
        }
    }

    /// Leave the object an assignment went through in the variable `name` it
    /// was read from, unless the value put another object there meanwhile
    /// (`$o.x = do { $o = P.new; 4 }`).
    // Cost: O(d), d = env depth.
    fn write_back_invocant(&mut self, name: &str, written: Value) {
        let id = |value: &Value| match value.view() {
            ValueView::Instance { id, .. } => Some(id),
            _ => None,
        };
        let held = self.env.get(name).and_then(|held| held.with_deref(id));
        if held.is_none() || held == id(&written) {
            self.env.insert_through(name.to_string(), written);
        }
    }

    fn store_through_method(
        &mut self,
        target_var: Option<&str>,
        target: Value,
        method: &str,
        method_args: Vec<Value>,
        value: Value,
        preserve_hash_entries: bool,
    ) -> Result<Value, RuntimeError> {
        // If the target variable is deep-readonly (e.g. $_ in a for-loop
        // over an immutable type like Mix/Set/Bag), disallow method-based
        // mutation such as .value = ... on pairs. `ImmutableDeep` is the
        // binding's own readonly-set mark (ADR-0097 slice 4), not a separate
        // `__mutsu_deep_readonly::<name>` env probe — see `ReadonlyKind`'s
        // doc comment.
        if let Some(var_name) = target_var
            && self.lexicals.readonly_kind(var_name) == Some(crate::ast::ReadonlyKind::ImmutableDeep)
        {
            let repr = value.to_string_value();
            return Err(RuntimeError::assignment_ro_typename(
                &crate::value::what_type_name(&value),
                &repr,
            ));
        }
        // Lvalue return (ADR-0059) for a TYPE-OBJECT invocant
        // (`Crane::In.in(container, @path) = $v`, a class-method lvalue): run
        // the method and write through the container it returns. Every
        // instance-oriented path below rejects a non-instance target outright,
        // so this is the only route for that shape. The instance case is handled
        // at the existing "run the method and inspect its result" site further
        // down, which already calls the body exactly once.
        if let Some(assigned) =
            self.try_rw_method_container_lvalue(&target, method, &method_args, &value)?
        {
            return Ok(assigned);
        }
        // A `.wrap`ped auto-accessor (`A.foo = 7`, `$a.foo = 7`) assigns into
        // what its wrapper chain returns, for a type object and an instance
        // alike — the attribute store below would bypass the wrappers.
        if let Some(assigned) =
            self.try_wrapped_accessor_lvalue(&target, method, &method_args, &value)?
        {
            return Ok(assigned);
        }
        // A `.wrap`ped declared method runs its wrapper chain, which may refuse
        // the write; the attribute shortcuts below would bypass it.
        if let Some(assigned) =
            self.try_wrapped_method_lvalue(&target, method, &method_args, &value)?
        {
            return Ok(assigned);
        }
        // A declared private method (`method !slot($k) is rw { %!h{$k} }`, then
        // `self!slot($k) = $v`) is an lvalue call like its public twin, for an
        // instance and a type-object invocant alike. Only a `!name` with no
        // private method behind it reaches the private-attribute store below.
        if let Some(assigned) =
            self.try_private_method_container_lvalue(&target, method, &method_args, &value)?
        {
            return Ok(assigned);
        }
        // ADR-0067 slice 3a: the invocant arrived as a *container* because the
        // callee binds parameter zero raw (`.snitch`, `method m(\S:) is raw`).
        // Run it and write through the container it hands back. The VM's gate
        // (`box_raw_lvalue_invocant`) boxed the invocant using this same
        // declaration oracle, so this is the branch that consumes it.
        if let Some(assigned) =
            self.try_raw_invocant_container_lvalue(&target, method, &method_args, &value)?
        {
            return Ok(assigned);
        }
        // A native method that writes through its raw invocant
        // (`native_method_writes_raw_invocant`): the VM boxed the invocant, so
        // hand the container itself to the method's own write.
        // The cell of a sigilless term bound to a value is no container.
        if method == "substr-rw"
            && matches!(target.view(), ValueView::ContainerRef(cell) if !cell.is_readonly())
        {
            return self.assign_substr_rw(target_var, target, method_args, value);
        }
        // The invocant was boxed for the gate above but no raw-invocant write
        // happened (the callee handed back a plain value, or a user method
        // declined). Every path below matches on `Instance`/`Array`/`Hash`
        // directly and would silently skip a `ContainerRef`, so decontainerize
        // here — the single chokepoint that keeps the boxing invisible to the
        // rest of this function.
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target
        };
        // A method call decontainerizes its invocant: a Proxy answered by an
        // `is rw` method (`$headers.Content-Type.charset = 'x'`, where
        // `Content-Type` hands back `return-rw Proxy.new(...)`) is FETCHed, and
        // the assignment goes through the method of the value it yields.
        // A `.VAR` Proxy (`$a.VAR.history = ()` on a Proxy subclass) is the
        // Proxy object itself, not a container: it is not FETCHed.
        let target = if target.is_proxy_value() && !target.is_proxy_var_object() {
            self.auto_fetch_proxy(&target)?
        } else {
            target
        };
        // A built-in method reads its arguments by value: an index or a matcher
        // kept in a variable. A method of a class may want the containers.
        let method_args: Vec<Value> = if matches!(target.view(), ValueView::Instance { .. }) {
            method_args
        } else {
            method_args.into_iter().map(read_argument).collect()
        };
        // An `is repr('CStruct')` handle keeps no Raku attributes: its fields
        // live in the C struct its `address` points at, so an assignment has to
        // write native memory (`$bind.buffer = $addr`). Without this the write
        // fell through to the ordinary attribute path, which stored it in a map
        // nothing reads — the assignment reported success and the struct never
        // changed. The guard is tight: only an instance carrying a non-null
        // `address` whose class is a registered CStruct declaring that field.
        if method_args.is_empty() && self.cstruct_field_assign(&target, method, &value)? {
            return Ok(value);
        }
        // Handle AT-POS lvalue assignment: @arr.AT-POS(idx...) = v  =>  ASSIGN-POS(idx..., v)
        // An `IterationBuffer` (a view of a storage node, ADR-12700) is no
        // Array: its `AT-POS` is `is raw` (below).
        if method == "AT-POS"
            && !method_args.is_empty()
            && !target.is_iteration_buffer_view()
            && matches!(target.view(), ValueView::Array(..))
        {
            let mut assign_args = method_args.clone();
            assign_args.push(value.clone());
            self.call_method_with_values(target, "ASSIGN-POS", assign_args)?;
            return Ok(value);
        }
        // `@a.ASSIGN-POS(i, v) = w`: the call stores and answers the element,
        // which is then assigned.
        if match target.view() {
            ValueView::Array(..) => method == "ASSIGN-POS",
            ValueView::Hash(_) => method == "ASSIGN-KEY",
            _ => false,
        } && method_args.len() > 1
            && !target.is_iteration_buffer_view()
        {
            self.call_method_with_values(target.clone(), method, method_args.clone())?;
            let mut assign_args = method_args;
            assign_args.pop();
            assign_args.push(value.clone());
            self.call_method_with_values(target, method, assign_args)?;
            return Ok(value);
        }
        // `$undefined.AT-POS(i) = v`: `Any.AT-POS` on an undefined scalar
        // autovivifies an Array into the variable, as `$undefined[i] = v`
        // does (#16093).
        if method == "AT-POS"
            && method_args.len() == 1
            && let Some(var_name) = target_var
            && let ValueView::Package(n) = match target.view() {
                ValueView::Scalar(inner) => inner.view(),
                _ => target.view(),
            }
            && matches!(n.as_str(), "Any" | "Mu")
            && let Some(idx) = method_args[0].as_int().and_then(|i| usize::try_from(i).ok())
        {
            let mut arr = Self::fresh_autoviv_container(true);
            if let Some(()) = arr.with_array_mut(|gc, _| {
                let data = crate::value::gc_data_mut(gc);
                Self::autoviv_resize_tracking(data, idx, Value::package(crate::sym!("Any")))
                    .map(|()| {
                        data.replace_elem_raw(idx, value.clone());
                    })
                    .ok()
            }).flatten() {
                self.env.insert_through(var_name.to_string(), arr);
                return Ok(value);
            }
        }
        // `$p.AT-KEY("a") = v`: the element of what the `Proxy` holds. The
        // target may have been FETCHed already.
        if matches!(method, "AT-KEY" | "AT-POS")
            && (target.with_deref(Value::is_proxy_value)
                || target_var
                    .and_then(|name| self.env.get(name))
                    .is_some_and(|held| held.with_deref(Value::is_proxy_value)))
            && let Some(element) =
                self.element_container_call(&target, Symbol::intern(method), &method_args)
            && let Some(assigned) = self.assign_lvalue_container(&element?, value.clone())
        {
            return assigned;
        }
        // Handle AT-KEY assignment on Hash: h.AT-KEY("k") = v  =>  ASSIGN-KEY("k", v)
        if method == "AT-KEY" && method_args.len() == 1 {
            let inner = match target.view() {
                ValueView::Scalar(inner) => inner,
                _ => &target,
            };
            if matches!(inner.view(), ValueView::Hash(_) | ValueView::Nil)
                || matches!(inner.view(), ValueView::Package(n) if matches!(n.as_str(), "Any" | "Mu"))
            {
                let old_meta = self.types.container_type_metadata(inner);
                // Enforce the declared element type, so
                // `my Str %a; %a.AT-KEY("K") = 1` raises X::TypeCheck::Assignment
                // just like `%a<K> = 1` does.
                let value_type = old_meta
                    .as_ref()
                    .map(|m| m.value_type.clone())
                    .or_else(|| target_var.and_then(|v| self.var_type_constraint(v)));
                if let Some(vt) = value_type.as_deref()
                    && !matches!(vt, "Any" | "Mu" | "")
                    && !value.is_nil()
                    && !self.declared_type_accepts(vt, &value)?
                {
                    return Err(self.type_check_element_failure(
                        target_var.unwrap_or("%"),
                        vt,
                        &value,
                    ));
                }
                // Insert into a clone of the WHOLE HashData (not just the map),
                // so an object hash keeps its `original_keys`; an object hash
                // stores the entry under the key's `.WHICH` and records the
                // key object. Losing `original_keys` would make the re-tag
                // treat the `.WHICH` store keys as raw Str keys and
                // double-encode them.
                // A key `BIND-KEY`-bound to a bare value holds a read-only cell
                // and refuses the write.
                let insert_entry = |data: &mut crate::value::HashData,
                                    key_val: &Value,
                                    value: Value|
                 -> Result<(), RuntimeError> {
                    if data.key_type.is_some() {
                        let which = crate::runtime::utils::value_which_key(key_val);
                        Self::check_assign_key_writable(data, &which)?;
                        data.original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(which.clone(), key_val.clone());
                        crate::value::Value::hash_insert_through(&mut data.map, which, value);
                    } else {
                        let key = key_val.to_string_value();
                        Self::check_assign_key_writable(data, &key)?;
                        crate::value::Value::hash_insert_through(&mut data.map, key, value);
                    }
                    Ok(())
                };
                // An attribute-backed hash (`%!h.AT-KEY($k) = $v` inside a method)
                // has no live env binding under its twigil name — the attribute
                // lives in `self`'s shared cell. Read the current hash from that
                // cell, insert the element, and write it straight back, so the
                // element write reaches the instance the same way `%!h{$k} = $v`
                // does. Without this the AT-KEY lvalue builtin only mutated a
                // read-copy and the write was lost.
                if let Some(var_name) = target_var
                    && Self::attr_twigil_base(var_name).is_some()
                    && let Some(cell_val) = self.read_self_attr_cell(var_name)
                    && matches!(cell_val.view(), ValueView::Hash(_) | ValueView::Nil)
                {
                    let mut data = match cell_val.view() {
                        ValueView::Hash(h) => (**h).clone(),
                        _ => crate::value::HashData::default(),
                    };
                    insert_entry(&mut data, &method_args[0], value.clone())?;
                    let mut new_hash = Value::hash_with_data(crate::gc::Gc::new(data));
                    if let Some(m) = old_meta {
                        new_hash = self.tag_container_metadata(new_hash, m);
                    }
                    self.write_self_attr_cell(var_name, new_hash);
                    return Ok(value);
                }
                let mut data = match inner.view() {
                    ValueView::Hash(map) => (**map).clone(),
                    _ => crate::value::HashData::default(),
                };
                insert_entry(&mut data, &method_args[0], value.clone())?;
                let mut new_hash = Value::hash_with_data(crate::gc::Gc::new(data));
                // Carry a typed hash's container metadata over to the new node.
                // An untyped hash stays untyped: tagging it `Any` would make it
                // a `Hash[Any]` (`(my Any % = ...)`), which no longer `eqv`s an
                // equal plain `Hash`.
                if let Some(meta) = old_meta {
                    new_hash = self.tag_container_metadata(new_hash, meta);
                }
                if let Some(var_name) = target_var {
                    self.env.insert_through(var_name.to_string(), new_hash);
                }
                return Ok(value);
            }
        }
        // `%$raw-param = %source` / `@$raw-param = @source` are lowered to
        // assignment through the parameter's `.hash` / `.list` lvalue.  The
        // raw named parameter carries the caller's aggregate itself, not an
        // Instance, so it must use the same in-place aggregate store as a raw
        // routine return rather than falling through to the instance-only
        // method lvalue diagnostic.
        if matches!(method, "hash" | "list" | "array")
            && let Some(stored) = self.store_into_aggregate_lvalue(&target, value.clone())?
        {
            return Ok(stored);
        }
        // A built-in `rw` method's lvalue row (ADR-11276 §9.239, §9.240):
        // `Failure.handled`, `IO::Handle`'s `nl-in`/`nl-out`/`chomp`/
        // `encoding`/`out-buffer`, `Pair.value`, `Any`'s `first`/`head`/
        // `tail`, `Cool.substr-rw` and `Buf.subbuf-rw`; `Attribute.get_value`,
        // a repository's `next-repo`, `Variable.var` and `IO::Path`'s
        // read-only `SPEC`/`CWD` (§9.241), found along the receiver's owners.
        {
            let call = crate::builtins::method_table::LvalueCall {
                target_var,
                target: &target,
                args: &method_args,
                value: &value,
            };
            if let Some(result) =
                crate::builtins::method_table::invoke_lvalue(self, method, &call)
            {
                return result;
            }
        }
        // Handle class-level attribute assignment (our $.x / my $.x)
        {
            let class_name_for_lookup = match target.view() {
                ValueView::Package(name) => Some(name.resolve()),
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                _ => None,
            };
            if let Some(cn) = class_name_for_lookup
                && self.types.has_class_level_attr(&cn, method)
            {
                let stored = self.class_scoped_attr_store_value(&cn, method, value)?;
                self.types.set_class_level_attr(&cn, method, stored.clone());
                return Ok(stored);
            }
        }
        // Handle assignment to Proxy subclass attributes (e.g., $a.VAR.history = ())
        if let ValueView::Proxy {
            subclass: Some((_, subclass_attrs)),
            ..
        } = target.view()
        {
            let attrs = subclass_attrs.clone();
            let existing = attrs.as_map().get(method).cloned();
            if let Some(existing) = existing {
                // Coerce to array if the existing attribute is an array
                let new_val = if matches!(existing.view(), ValueView::Array(..)) {
                    crate::runtime::coerce_to_array(value.clone())
                } else {
                    value.clone()
                };
                attrs.set_attribute_value(Symbol::intern(method), new_val);
                return Ok(value);
            }
        }

        // Handle private attribute assignment via trust: $a!A::foo = value
        // The method name is "!Owner::attr" when the `!` modifier was used.
        if let Some(private_rest) = method.strip_prefix('!')
            && let ValueView::Instance {
                class_name,
                attributes,
                id: target_id,
            } = target.view()
        {
            let caller_class = self.private_calling_package();
            let (owner_class, attr_name) = if let Some((owner, attr)) =
                crate::qualified::split_first(crate::qualified::known_symbol(private_rest))
            {
                (owner.to_string(), attr.to_string())
            } else {
                (class_name.resolve(), private_rest.to_string())
            };
            // `owner_class` may be the short name as written in source
            // (`$a!A::foo = ...`); canonicalize it relative to the caller's
            // package chain before comparing/looking up trusts.
            let invocant_class = class_name.resolve();
            let (owner_class, caller_allowed) = self.resolve_and_check_private_owner_on(
                caller_class.as_deref(),
                &owner_class,
                Some(&invocant_class),
            );
            if !caller_allowed {
                return Err(super::methods_signature_errors::make_private_permission_error(
                    &attr_name,
                    &owner_class,
                    caller_class.as_deref().unwrap_or("GLOBAL"),
                ));
            }
            let mut updated = attributes.to_map();
            updated.insert(attr_name, value.clone());
            let cn = class_name;
            attributes.commit_attrs(updated);
            if let Some(var_name) = target_var {
                let written = Value::instance_sharing_cell(&attributes, cn, target_id).with_itemization_of(&target);
                self.write_back_invocant(var_name, written);
            }
            return Ok(value);
        }

        // Handle qualified method names early: Class::method (e.g., $o.Parent::x = 5)
        // Must be before call_method_mut_with_values which can't handle qualified names.
        if crate::qualified::is_qualified_str(method)
            && !method.starts_with('!')
            && let ValueView::Instance {
                class_name,
                attributes,
                id: target_id,
            } = target.view()
            && let Some((qualifier, actual_method)) =
                super::methods_qualified::split_method_qualifier_last(method)
        {
            // `my class A` is registered under a name of its own.
            let qualifier = self.lexical_env_remap_name(qualifier);
            let qualifier = qualifier.as_str();
            // First try explicit method resolution
            if let Some(method_def) =
                self.resolve_method(qualifier, actual_method, &method_args, &target)?
            {
                if !Self::method_is_rw_capable(&method_def) {
                    return Err(RuntimeError::new(format!(
                        "X::Assignment::RO: method '{}' is not rw",
                        actual_method
                    )));
                }
                if let Some((attr_name, attr_sigil)) =
                    crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&method_def.body)
                {
                    if attr_sigil == '$' && method_args.is_empty() {
                        let slot = self.types.qualified_attr_slot(&attributes.as_map(), qualifier, &attr_name);
                        if let Some(held) = slot.as_ref().and_then(value_bound_in) {
                            return self.assign_to_accessor_value(held, value);
                        }
                        if let Some(stored) =
                            self.store_into_bound_attr_cell(slot, qualifier, &attr_name, &value)?
                        {
                            return Ok(stored);
                        }
                    }
                    let mut updated = attributes.to_map();
                    let current = if method_args.is_empty() {
                        self.call_method_with_values(target.clone(), method, Vec::new())
                            .ok()
                    } else {
                        None
                    };
                    let mut assigned_value = if method_args.is_empty() {
                        crate::runtime::methods_mut::normalize_rw_accessor_assignment(
                            current,
                            value,
                            preserve_hash_entries,
                            attr_sigil,
                        )
                    } else {
                        value
                    };
                    // A real Array/Hash element is a Scalar and cannot hold
                    // `Nil`: decay each `Nil` the assignment stored to the
                    // container's own default (ADR-0049).
                    assigned_value = self.decay_nil_container_elements(assigned_value);
                    // When Nil is assigned to an attribute with `is default(...)`,
                    // restore the default value instead of setting Nil.
                    if assigned_value.is_nil()
                        && let Some(def) =
                            self.class_attribute_default_with_role_fallback(qualifier, &attr_name)
                    {
                        assigned_value = def;
                    }
                    let assigned_value =
                        self.check_attr_store_type(qualifier, &attr_name, attr_sigil, assigned_value)?;
                    let cn = class_name;
                    self.types.store_qualified_attr(
                        &mut updated,
                        cn.as_str(),
                        qualifier,
                        &attr_name,
                        assigned_value.clone(),
                    );
                    // Commit into the instance's shared cell even with no
                    // caller variable to rebind (`D.^lookup('x')($e) = 5`).
                    let written = Value::write_back_sharing(&attributes, cn, updated, target_id).with_itemization_of(&target);
                    if let Some(var_name) = target_var {
                        self.write_back_invocant(var_name, written);
                    }
                    return Ok(assigned_value);
                }
                // `$o.C::at($k) = v`: the element that the method answers.
                return self.store_into_method_answer(
                    &target, method, method_args, target_var, value,
                );
            } else {
                // No explicit method found — try auto-accessor for public `is rw` attributes
                let class_attrs = self.types.collect_class_attributes(qualifier);
                let mut found_rw = false;
                let mut found_sigil = '$';
                for attr in &class_attrs {
                    if attr.name == actual_method && attr.is_public {
                        if !attr.is_rw && attr.sigil != '@' && attr.sigil != '%' {
                            return Err(RuntimeError::new(format!(
                                "X::Assignment::RO: method '{}' is not rw",
                                actual_method
                            )));
                        }
                        found_rw = true;
                        found_sigil = attr.sigil;
                        break;
                    }
                }
                if found_rw {
                    if found_sigil == '$' && method_args.is_empty() {
                        let slot = self.types.qualified_attr_slot(&attributes.as_map(), qualifier, actual_method);
                        if let Some(held) = slot.as_ref().and_then(value_bound_in) {
                            return self.assign_to_accessor_value(held, value);
                        }
                        if let Some(stored) =
                            self.store_into_bound_attr_cell(slot, qualifier, actual_method, &value)?
                        {
                            return Ok(stored);
                        }
                    }
                    let mut updated = attributes.to_map();
                    let current = if method_args.is_empty() {
                        self.call_method_with_values(target.clone(), method, Vec::new())
                            .ok()
                    } else {
                        None
                    };
                    let mut assigned_value = if method_args.is_empty() {
                        crate::runtime::methods_mut::normalize_rw_accessor_assignment(
                            current,
                            value,
                            preserve_hash_entries,
                            found_sigil,
                        )
                    } else {
                        value
                    };
                    // A real Array/Hash element is a Scalar and cannot hold
                    // `Nil`: decay each `Nil` the assignment stored to the
                    // container's own default (ADR-0049).
                    assigned_value = self.decay_nil_container_elements(assigned_value);
                    // When Nil is assigned to an attribute with `is default(...)`,
                    // restore the default value instead of setting Nil.
                    if assigned_value.is_nil()
                        && let Some(def) = self
                            .class_attribute_default_with_role_fallback(qualifier, actual_method)
                    {
                        assigned_value = def;
                    }
                    let assigned_value =
                        self.check_attr_store_type(qualifier, actual_method, found_sigil, assigned_value)?;
                    let cn = class_name;
                    self.types.store_qualified_attr(
                        &mut updated,
                        cn.as_str(),
                        qualifier,
                        actual_method,
                        assigned_value.clone(),
                    );
                    // Commit into the instance's shared cell even with no
                    // caller variable to rebind (`D.^lookup('x')($e) = 5`).
                    let written = Value::write_back_sharing(&attributes, cn, updated, target_id).with_itemization_of(&target);
                    if let Some(var_name) = target_var {
                        self.write_back_invocant(var_name, written);
                    }
                    return Ok(assigned_value);
                }
                // A role's accessors are the composing class's own.
                if self.types.registry().roles.contains_key(qualifier) {
                    return Err(RuntimeError::invalid_qualifier(
                        actual_method,
                        qualifier,
                        target.clone(),
                        class_name.as_str(),
                    ));
                }
            }
            return Err(RuntimeError::new(format!(
                "X::Assignment::RO: rw method '{}' does not expose an assignable attribute",
                actual_method
            )));
        }

        // `@a.push(3) = 5` assigns to the Array the call answers: `@a` itself
        // here, the removed elements for `@a.splice(1, 2) = 5`.
        let receiver = target.clone().into_deref();
        if let Some(current) = Self::composed_current_view(&receiver) {
            return self.assign_method_lvalue_with_values(
                target_var,
                current,
                method,
                method_args,
                value,
                preserve_hash_entries,
            );
        }
        let is_aggregate = |held: &Value| match held.view() {
            ValueView::Hash(_) => true,
            ValueView::Array(_, kind) => kind.is_real_array(),
            _ => false,
        };
        if is_aggregate(&receiver) && !matches!(method, "AT-KEY" | "AT-POS") {
            return self.assign_to_aggregate_answer(target_var, receiver, method, method_args, value);
        }
        // Assignment through a first-class container (`$obj.attr.VAR.name = v`
        // after `$obj.attr.VAR does Role`): the target is the attribute slot's
        // `ContainerRef` cell. A role-mixin attribute write updates the mixin
        // override in place through the cell (visible to every alias); any
        // other method-lvalue delegates to the inner value.
        if let ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) = target.view() {
            let inner = cell.load();
            if let ValueView::Mixin(minner, mixins) = inner.view() {
                let mixin_attr_key = MetaNs::Attr.owned_key_for_str(method);
                if mixins.contains_key(&mixin_attr_key) {
                    if !self.types.mixin_attr_is_rw(mixins, method) {
                        return Err(RuntimeError::new(format!(
                            "X::Assignment::RO: method '{}' is not rw",
                            method
                        )));
                    }
                    let value = self.mixin_attr_store_value(mixins, method, value)?;
                    let mut updated = (**mixins).clone();
                    updated.insert(mixin_attr_key, value.clone());
                    updated.set_role_attribute_by_name(method, value.clone());
                    *cell.lock().unwrap() =
                        Value::mixin_parts(minner.clone(), crate::gc::Gc::new(updated));
                    return Ok(value);
                }
            }
            return self.assign_method_lvalue_with_values(
                target_var,
                inner,
                method,
                method_args,
                value,
                preserve_hash_entries,
            );
        }

        // A routine roles were mixed into keeps the composition in its identity
        // cell, so a bare `Sub` value (a method's or an attribute's answer, a
        // slang's `$method.meta-object`) is assigned through as the Mixin it
        // currently is (#17415).
        if let Some(current) = Self::composed_current_view(&target) {
            return self.assign_method_lvalue_with_values(
                target_var,
                current,
                method,
                method_args,
                value,
                preserve_hash_entries,
            );
        }

        // Handle Mixin-wrapped instances (e.g. from role punning) by updating
        // the mixin attribute entry directly.
        if let ValueView::Mixin(inner, mixins) = target.view() {
            let mixin_attr_key = MetaNs::Attr.owned_key_for_str(method);
            if mixins.contains_key(&mixin_attr_key) && self.types.mixin_has_public_attr(mixins, method) {
                if crate::vm::vm_type_object_attributes::is_mixed_in_type_object(&target) {
                    return Err(crate::vm::vm_type_object_attributes::mixed_in_accessor_refusal(
                        &target, method,
                    ));
                }
                if !self.types.mixin_attr_is_rw(mixins, method) {
                    return Err(RuntimeError::new(format!(
                        "X::Assignment::RO: method '{}' is not rw",
                        method
                    )));
                }
                let value = self.mixin_attr_store_value(mixins, method, value)?;
                // Role attributes are stored in the Mixin-owned live cell.  A
                // method-lvalue assignment often reaches this branch through
                // a temporary dot-assignment invocant; replacing the whole
                // Mixin in that temporary binding would leave the original
                // lexical object unchanged.  Update the live attribute cell
                // directly, preserving both the object identity and aliases.
                if let Some(existing) = mixins.role_attribute_by_name(method)
                    && existing.replace_container_contents(&value)
                {
                    return Ok(value);
                }
                mixins.set_role_attribute_by_name(method, value.clone());
                if let Some(var_name) = target_var {
                    self.env
                        .insert_through(var_name.to_string(), target.clone());
                }
                if self.types.trait_capture.key.is_some()
                    && self.types.trait_capture.value.is_some()
                {
                    self.types.trait_capture.value = Some(target.clone());
                }
                if self.types.trait_capture.key.is_some()
                    && self.types.trait_capture.attr_value.is_some()
                {
                    self.types.trait_capture.attr_value = Some(target.clone());
                }
                return Ok(value);
            }
            // If we have the mixin key but didn't find a matching role attribute,
            // still allow the update (e.g. for ad-hoc mixins)
            if mixins.contains_key(&mixin_attr_key) {
                let mut updated_mixins = (**mixins).clone();
                updated_mixins.insert(mixin_attr_key, value.clone());
                updated_mixins.set_role_attribute_by_name(method, value.clone());
                let new_mixin =
                    Value::mixin_parts(inner.clone(), crate::gc::Gc::new(updated_mixins));
                if let Some(var_name) = target_var {
                    self.env
                        .insert_through(var_name.to_string(), new_mixin.clone());
                }
                // See the role-attribute branch above: refresh the trait_mod
                // writeback capture so the assignment survives past the trait.
                if self.types.trait_capture.key.is_some()
                    && self.types.trait_capture.value.is_some()
                {
                    self.types.trait_capture.value = Some(new_mixin.clone());
                }
                if self.types.trait_capture.key.is_some()
                    && self.types.trait_capture.attr_value.is_some()
                {
                    self.types.trait_capture.attr_value = Some(new_mixin);
                }
                return Ok(value);
            }
        }

        // `$ib.AT-POS(i) = v` on an `IterationBuffer`: Rakudo's `AT-POS` is
        // `is raw` and hands back what the buffer stores, so the assignment
        // writes through a stored container and refuses a stored value
        // (`X::Assignment::RO`, #19998). The row is reached through its owner,
        // as the read is, unless the buffer's class declares `AT-POS` itself.
        if method == "AT-POS"
            && method_args.len() == 1
            && crate::runtime::nqp_ops_list::is_iteration_buffer(&target)
            && (target.is_iteration_buffer_view()
                || match target.view() {
                    ValueView::Instance { class_name, .. } => self
                        .resolve_method(class_name.as_str(), method, &method_args, &target)?
                        .is_none(),
                    _ => false,
                })
            && let Some(result) = crate::builtins::method_table::invoke_owner(
                self,
                &["IterationBuffer"],
                method,
                &method_args,
                || target.clone(),
            )
        {
            let result = result?;
            if let Some(assigned) = self.assign_lvalue_container(&result, value) {
                return assigned;
            }
            return Err(self.assignment_ro_error_for(result));
        }
        let (class_name, attributes, target_id) = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => (class_name, attributes.clone(), id),
            // A type-object invocant whose method hands back a real `Array` /
            // `Hash` (`Lumberjack.dispatchers = (...)`, where the `:U`
            // candidate forwards to a singleton's `@!dispatchers`): an
            // aggregate IS a container, so this is a list assignment into it,
            // exactly as for a routine-call result.
            ValueView::Package(_) => {
                let was_lvalue = self.in_lvalue_assignment;
                self.in_lvalue_assignment = true;
                let saved_sources = self.dispatch.take_pending_call_arg_sources();
                let result =
                    self.call_method_with_values(target.clone(), method, method_args.clone());
                self.dispatch.set_pending_call_arg_sources(saved_sources);
                self.in_lvalue_assignment = was_lvalue;
                let result = result?;
                // An `is rw` accessor on a type object hands back a Proxy
                // (Red's `Model.column ~= "x"` inside `.map(*.column ...)`):
                // assign through it before treating the result as an aggregate.
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&result, value.clone())? {
                    return Ok(stored);
                }
                // The method answered a value that is not a container: it is the
                // immutable thing the assignment names (`Bar.new = 3`).
                return Err(self.assignment_ro_error_for(result));
            }
            // A role mixed into a builtin aggregate (`my %h is Hash::Ordered`,
            // `self` inside the role is a `Mixin` over a Hash): a user method of
            // the role that returns an lvalue (`self.AT-KEY($k) = v` where
            // AT-KEY hands back a Proxy) is assigned through what it returns.
            ValueView::Mixin(..) => {
                // A `BagHash` weight has no cell of its own.
                if let Some(key) = method_args.first()
                    && let Some(element) =
                        self.element_reference(&target, key, method == "AT-POS")
                    && let Some(assigned) = self.assign_lvalue_container(&element, value.clone())
                {
                    return assigned;
                }
                let result = self.call_lvalue_method(target.clone(), method, method_args)?;
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                // `@a.push(3) = 5` answers `@a` with its roles.
                let result = match result.view() {
                    ValueView::Mixin(inner, _) if is_aggregate(inner) => inner.as_ref().clone(),
                    _ => result,
                };
                if let Some(stored) = self.store_into_returned_aggregate(&result, value)? {
                    return Ok(stored);
                }
                return Err(self.assignment_ro_error_for(result));
            }
            // `$a.AT-POS(0) = v` on a plain scalar value: a non-positional
            // invocant is its own 0th element (`Any.AT-POS`), and the call
            // answers the variable's container (rakudo/rakudo@cfb221c3e2,
            // #15933), so the assignment stores into the variable itself.
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
                if method == "AT-POS"
                    && target_var.is_some()
                    && matches!(method_args.as_slice(), [i] if i.as_int() == Some(0)) =>
            {
                if let Some(var_name) = target_var {
                    self.env.insert_through(var_name.to_string(), value.clone());
                }
                return Ok(value);
            }
            // A builtin value (`Array`, `Hash`, a `Seq`/`LazyList`, ...) asked for
            // an element (`$list.AT-POS(0) = v`): the call answers the element's
            // own container, assigned through exactly as for a type object above.
            // Any other method on a builtin value is not an lvalue.
            _ if matches!(method, "AT-POS" | "AT-KEY") && method_args.len() == 1 => {
                // `%h.AT-KEY('a').AT-KEY('b') = v` on a missing `a`: the
                // invocant is the deferred token, extended rather than read
                // as `Any` (#21875).
                if let Some(deeper) =
                    Self::deferred_token_below(&target, &method_args[0], method == "AT-POS")
                    && let Some(assigned) = self.assign_lvalue_container(&deeper, value.clone())
                {
                    return assigned;
                }
                // A `BagHash` weight has no cell of its own.
                if let Some(element) = self.element_reference_call(&target, method, &method_args)
                    && let Some(assigned) = self.assign_lvalue_container(&element, value.clone())
                {
                    return assigned;
                }
                let was_lvalue = self.in_lvalue_assignment;
                self.in_lvalue_assignment = true;
                let saved_sources = self.dispatch.take_pending_call_arg_sources();
                let result = self.call_method_with_values(target.clone(), method, method_args);
                self.dispatch.set_pending_call_arg_sources(saved_sources);
                self.in_lvalue_assignment = was_lvalue;
                let result = result?;
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&result, value)? {
                    return Ok(stored);
                }
                return Err(RuntimeError::new(format!(
                    "X::Assignment::RO: cannot assign through .{} on non-instance",
                    method
                )));
            }
            _ => {
                // The call hands back a value, which has no container: the
                // assignment is refused in that value's name.
                let answer = self.call_method_with_values(target.clone(), method, method_args)?;
                // An item a Seq hands out may be a container: `@a.skip(1).head = 9`.
                if matches!(target.view(), ValueView::Seq(_))
                    && matches!(method, "head" | "tail" | "first" | "AT-POS")
                    && let Some(assigned) =
                        self.assign_lvalue_container(&answer, value.clone())
                {
                    return assigned;
                }
                // An Array or a Hash is a container itself: `$pair.key = 3`
                // for a key that is an Array.
                let answer = answer.into_descalarized();
                if is_aggregate(&answer)
                    && let Some(stored) = self.store_into_aggregate_lvalue(&answer, value)?
                {
                    return Ok(stored);
                }
                return Err(self.assignment_ro_error_for(answer));
            }
        };

        // When the public attribute accessor wins the per-MRO-level race
        // against user methods of this name (a child's accessor shadows a
        // parent's explicit method), assignment must go through the accessor
        // branch below, not the shadowed method (which would reject with
        // "not rw" when the parent method lacks `is rw`).
        let accessor_wins = method_args.is_empty()
            && matches!(
                self.resolve_user_method_or_accessor(class_name.as_str(), method),
                Some(UserMethodOrAccessor::Accessor)
            );
        // `$h.AT-KEY("a") = v` for a class that `is Hash` (`.AT-POS` for
        // `is Array`): the element is one of the storage it inherited.
        if matches!(method, "AT-POS" | "AT-KEY")
            && method_args.len() == 1
            && !self.types.class_has_user_method(class_name.as_str(), method)
        {
            let (key, assign) = match method {
                "AT-POS" => (crate::symbol::wk::array_storage(), "ASSIGN-POS"),
                _ => (crate::symbol::wk::hash_storage(), "ASSIGN-KEY"),
            };
            if attributes.as_map().contains_key(key)
                && !self.types.class_has_user_method(class_name.as_str(), assign)
            {
                let mut args: Vec<Value> = method_args.into_iter().map(read_argument).collect();
                args.push(value);
                if let Some(stored) =
                    self.try_hash_storage_delegate_qualified(&target, assign, &args)
                {
                    return stored;
                }
                return self.call_method_with_values(target, assign, args);
            }
        }
        // `$obj.name = v` on a class with `has $.d handles *` where only the
        // delegate has `name`: forward the assignment to the delegate.
        if method_args.is_empty()
            && !accessor_wins
            && self
                .resolve_method(class_name.as_str(), method, &method_args, &target)?
                .is_none()
            && !self
                .types.collect_class_attributes(class_name.as_str())
                .iter()
                .any(|attr| attr.name == method && attr.is_public)
            && let Some((attr_key, delegate)) =
                self.wildcard_delegate_for_assign(class_name.as_str(), &target, method)
        {
            let sigil = match delegate.view() {
                ValueView::Array(..) => "@",
                ValueView::Hash(_) => "%",
                _ => "$",
            };
            let temp_var = format!("{sigil}__mutsu_delegation_tmp__");
            self.env.insert_through(temp_var.clone(), delegate.clone());
            let result = self.assign_method_lvalue_with_values(
                Some(&temp_var),
                delegate,
                method,
                method_args,
                value,
                preserve_hash_entries,
            )?;
            let updated_delegate = self.env.get(&temp_var).cloned().unwrap_or(Value::NIL);
            self.env.remove(&temp_var);
            let mut updated = attributes.to_map();
            updated.insert(attr_key, updated_delegate);
            if let Some(var_name) = target_var {
                let written = Value::write_back_sharing(&attributes, class_name, updated, target_id).with_itemization_of(&target);
                self.write_back_invocant(var_name, written);
            }
            return Ok(result);
        }
        // `$obj.name = v` with no method or accessor `name`, on a class whose
        // `is rw` FALLBACK answers for it, writes through the container the
        // FALLBACK hands back (CSS::Properties: `$css.height = '5px'`).
        if method_args.is_empty()
            && !accessor_wins
            && self
                .resolve_method(class_name.as_str(), method, &method_args, &target)?
                .is_none()
            && !self
                .types.collect_class_attributes(class_name.as_str())
                .iter()
                .any(|attr| attr.name == method && attr.is_public)
            && let Some(fallback) = self.resolve_method(
                class_name.as_str(),
                "FALLBACK",
                &[Value::str(method.to_string())],
                &target,
            )?
            && Self::method_is_rw_capable(&fallback)
        {
            let invocant = Value::instance_parts(class_name, attributes.clone(), target_id);
            let was_lvalue = self.in_lvalue_assignment;
            self.in_lvalue_assignment = true;
            let saved_sources = self.dispatch.take_pending_call_arg_sources();
            let result = self.call_method_with_values(
                invocant,
                "FALLBACK",
                vec![Value::str(method.to_string())],
            );
            self.dispatch.set_pending_call_arg_sources(saved_sources);
            self.in_lvalue_assignment = was_lvalue;
            return self.assign_through_rw_result(result?, value);
        }
        let method_def = if let Some(def) = (!accessor_wins)
            .then(|| self.resolve_method(class_name.as_str(), method, &method_args, &target))
            .transpose()?
            .flatten()
        {
            def
        } else if method_args.is_empty() {
            // The one public attribute's shape, not a clone of every
            // attribute definition of the MRO: `$obj.attr = v` on an `is rw`
            // accessor paid ~15k instructions for that clone and its drop
            // (Timezones::ZoneInfo's `$tmp.year = ...`, #15079).
            let public_attr = self.types.find_public_class_attribute(class_name.as_str(), method);
            let mut found_public_rw = false;
            let mut attr_sigil = '$';
            if let Some(attr) = public_attr {
                {
                    // @ and % attributes are containers whose elements are always writable
                    // through indexing, even without `is rw`.
                    if !attr.is_rw && attr.sigil != '@' && attr.sigil != '%' {
                        // `$.attr OP= v` reaches this path with the bare-`$`
                        // invocant carrier as its target variable -- the one
                        // place a `$.` twigil stays distinguishable from
                        // `self.attr` after lowering. `$.` is `self.attr`
                        // ITEMIZED, and for a non-`rw` scalar accessor the
                        // itemization is a throwaway `Scalar`, so the write
                        // lands there: the attribute is unchanged, nothing is
                        // thrown, and the computed value is still the result.
                        // `self.attr OP= v` has no itemization and does die.
                        // Measured against raku v2026.07; the simple `$.attr = v`
                        // takes the `AssignExpr` path and dies there.
                        if target_var == Some("__ANON_STATE#") {
                            return Ok(value);
                        }
                        // Rakudo's accessor hands back the attribute's value, so
                        // the refusal names it: "Cannot modify an immutable Str
                        // (is baz)", or the type object when it holds none.
                        let held = attributes.get_attribute_value(Symbol::intern(method));
                        // An attribute bound to a Proxy hands back what the
                        // Proxy FETCHes.
                        let held = self.fetch_proxy_for_store(held)?;
                        // The accessor hands back the stored object, and an
                        // assignment to an object that has a STORE (Array,
                        // Hash, Buf) is that STORE -- the contents are replaced
                        // in place, as rakudo's `infix:<=>` does.
                        if let Some(stored) = self.store_into_aggregate_lvalue(&held, value.clone())?
                        {
                            return Ok(stored);
                        }
                        return Err(match held.view() {
                            ValueView::Nil | ValueView::Package(_) => {
                                let type_name = match held.view() {
                                    ValueView::Package(sym) => sym.resolve(),
                                    _ => self
                                        .types.collect_class_attributes(class_name.as_str())
                                        .into_iter()
                                        .find(|a| a.name == method && a.is_public)
                                        .and_then(|a| a.type_constraint)
                                        .unwrap_or_else(|| "Any".to_string()),
                                };
                                RuntimeError::assignment_ro_type_object(&type_name)
                            }
                            _ => RuntimeError::assignment_ro_value(held.clone()),
                        });
                    }
                    found_public_rw = true;
                    attr_sigil = attr.sigil;
                }
            }
            // The accessor is the one of this class, and so is the type.
            let declaring = public_attr.map_or(class_name, |attr| attr.owner).as_str();
            if found_public_rw {
                // An attribute bound to a value has no container either: the
                // accessor hands out the value.
                let bound = (attr_sigil == '$')
                    .then(|| crate::vm::vm_rw_attr_container::attr_bound_value(&attributes.as_map(), method))
                    .flatten();
                if let Some(held) = bound {
                    return self.assign_to_accessor_value(held, value);
                }
                // An attribute that holds a `Proxy` (bound there by
                // `Attribute.set_value`, as Red does for every model column)
                // is assigned through the Proxy: the accessor hands out that
                // very container, so `$obj.attr = v` is its STORE. Replacing
                // the slot would drop the Proxy and its STORE side effects
                // (RedX::HashedPassword: the dirty flag never got set).
                // The storer is cloned out so the attribute map's read guard
                // is gone before STORE runs: a STORE body that writes this
                // very instance's attributes would otherwise queue behind it.
                // An `@`/`%` attribute bound to a Proxy (AttrX::Mooish's
                // `AttrProxy`) is assigned through it the same way.
                let bound_proxy = attributes
                    .as_map()
                    .get(method)
                    .filter(|v| matches!(v.view(), ValueView::Proxy { .. }))
                    .cloned();
                if let Some(proxy) = bound_proxy {
                    let current_attrs = attributes.to_map();
                    return self.proxy_store(
                        &proxy,
                        target_var,
                        class_name,
                        &current_attrs,
                        &attributes,
                        value,
                    );
                }
                if attr_sigil == '$' {
                    let slot = attributes.as_map().get(method).cloned();
                    if let Some(stored) = self.store_into_bound_attr_cell(slot, class_name.as_str(), method, &value)? {
                        return Ok(stored);
                    }
                }
                // An attribute of no declared type that is bound to a typed
                // Array or Hash (`@!l := my Int @i`): that container takes the
                // store and checks it.
                if matches!(attr_sigil, '@' | '%') && !preserve_hash_entries {
                    let held = attributes.as_map().get(method).cloned();
                    if let Some(held) = held.map(|held| held.deref_container())
                        && self.types.has_container_type_metadata(&held)
                        && self
                            .get_attr_type_constraint(declaring, method)
                            .is_none()
                        && let Some(stored) =
                            self.store_into_aggregate_lvalue(&held, value.clone())?
                    {
                        return Ok(stored);
                    }
                }
                // Check type constraint on the attribute before assignment.
                // For @ and % attributes, the type constraint applies to elements/values,
                // not to the container itself, so skip the container-level check.
                // `Nil` is exempt: the store below replaces it with the
                // declaration's default or its type object.
                let value =
                    self.check_attr_store_type(declaring, method, attr_sigil, value)?;
                let value =
                    self.attr_assignment_source(declaring, method, attr_sigil, value)?;
                let value = if matches!(attr_sigil, '@' | '%') {
                    self.own_seq_for_store(value, attr_sigil)?
                } else {
                    value
                };
                // A gather is represented by a lazy list until it reaches a
                // strict aggregate assignment.  An `@` attribute owns a real
                // mutable Array, so finish a finite gather here before the
                // accessor write; leaving the lazy wrapper in the slot makes
                // subsequent `.append` dispatch as if the attribute were an
                // immutable Seq.
                let value = match value.view() {
                    ValueView::LazyList(list)
                        if matches!(attr_sigil, '@' | '%')
                            && (list.is_from_gather() || list.has_finite_closure_endpoint()) =>
                    {
                        Value::real_array(self.force_lazy_list_vm(&list)?)
                    }
                    _ => value,
                };
                // A shaped array on either side decides what is stored; its
                // elements are checked on the way.
                let held = attributes.as_map().get(method).cloned();
                let shaped = match held.filter(|_| attr_sigil == '@') {
                    Some(held) => self.refill_shaped_array(&held, &value.deref_container())?,
                    None => None,
                };
                let is_filled = shaped.is_some();
                let value = shaped.unwrap_or(value);
                let attr_key = if attributes.contains_key(method) {
                    method.to_string()
                } else if attributes.contains_key(format!("@{}", method)) {
                    format!("@{}", method)
                } else if attributes.contains_key(format!("%{}", method)) {
                    format!("%{}", method)
                } else if attributes.contains_key(format!("${}", method)) {
                    format!("${}", method)
                } else if attributes.contains_key(format!("!{}", method)) {
                    format!("!{}", method)
                } else {
                    method.to_string()
                };
                let mut updated = attributes.to_map();
                // A slot promoted to a `ContainerRef` cell (a `:=` bind / `.VAR`
                // mixin took the attribute's container identity) is transparent
                // to the accessor write: normalize against the inner value and
                // (below) write through the cell instead of replacing it.
                let current = updated.get(&attr_key).cloned().map(|v| v.deref_container());
                // `$!y := $proxy`: the Proxy is the attribute's container.
                if attr_sigil == '$'
                    && let Some(proxy) = current.as_ref().filter(|held| held.is_proxy_value())
                {
                    self.store_proxy_lvalue(proxy, value)?;
                    return Ok(proxy.clone());
                }
                let mut assigned_value = crate::runtime::methods_mut::normalize_rw_accessor_assignment(
                    current,
                    value.clone(),
                    preserve_hash_entries,
                    attr_sigil,
                );
                // Element-level type check for @ attributes (e.g. `has @.a of int`), of
                // the elements the assignment makes: `$p.x = "a"` stores one (#26033).
                if attr_sigil == '@'
                    && !is_filled
                    && let Some(type_constraint) =
                        self.get_attr_type_constraint(declaring, method)
                    && let ValueView::Array(items, ..) = assigned_value.view()
                {
                    for item in items.iter() {
                        if !self.declared_type_accepts(&type_constraint, item)? {
                            let native_name = match type_constraint.as_str() {
                                "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8"
                                | "uint16" | "uint32" | "uint64" => "a native integer",
                                "num" | "num32" | "num64" => "a native number",
                                // A boxed element type is an element type check,
                                // as for `my Int @a = 1, Any`: "Type check failed
                                // for an element of @!d; expected Int but got Any".
                                _ => {
                                    return Err(self.type_check_element_failure(
                                        &format!("@!{method}"),
                                        &type_constraint,
                                        item,
                                    ));
                                }
                            };
                            return Err(RuntimeError::new(format!(
                                "This type cannot unbox to {}: P6opaque, {}",
                                native_name,
                                crate::value::type_name::unbox_debug_name(item),
                            )));
                        }
                    }
                }
                // The elements a typed `@`/`%` attribute stores: each of the
                // declared type (`has Int %.h is rw`; the elements of an `@` were
                // checked just above), converted by a coercion type (`has Int() @.a`).
                if matches!(attr_sigil, '@' | '%')
                    && let Some(type_constraint) =
                        self.get_attr_type_constraint(declaring, method)
                {
                    // An object hash (`%.h{Str:D}`) declares `ValueType{KeyType}`;
                    // its elements are checked against the value type only.
                    let (value_type, _) =
                        crate::runtime::types::split_object_hash_constraint(&type_constraint);
                    if attr_sigil == '%' {
                        self.check_hash_attr_values(method, value_type, &assigned_value)?;
                    }
                    assigned_value = self.coerce_container_elements(value_type, assigned_value)?;
                }
                // A default-initialized `%` slot may still be represented by its
                // raw initializer before the first store, so there is no embedded
                // Hash default for `carry_container_default` to copy. Restore the
                // declaration's `is default(...)` metadata before Nil decay.
                if attr_sigil == '%'
                    && self.container_default(&assigned_value).is_none()
                    && let Some(def) = self
                        .class_attribute_default_with_role_fallback(declaring, method)
                {
                    assigned_value = self.tag_container_default(assigned_value, def);
                }
                // A real Array/Hash element is a Scalar and cannot hold
                // `Nil`: decay each `Nil` the assignment stored to the
                // container's own default (ADR-0049).
                assigned_value = self.decay_nil_container_elements(assigned_value);
                // `Nil` restores the container's default: `is default(...)`, else
                // the declared type object, else `Any` (the shared rule the
                // `is rw` method store below applies too).
                assigned_value = self.attr_store_nil_default(
                    declaring,
                    method,
                    attr_sigil,
                    assigned_value,
                );
                // A `$` attribute is a Scalar container, so what it holds is
                // itemized on the way in, exactly as a `my $x = [...]` store is.
                assigned_value = Self::itemize_attr_store_value(attr_sigil, assigned_value);
                // Embed the attribute's declared element type into the stored
                // container so it survives later reads (`$o.h.of`, `.push` type
                // enforcement). Hash metadata lives in `HashData`; without this
                // an assignment to a typed `%`/`@` attribute would drop the type
                // (the old side table re-derived it on every read).
                if matches!(attr_sigil, '@' | '%')
                    && matches!(
                        assigned_value.view(),
                        ValueView::Hash(_) | ValueView::Array(..)
                    )
                    && let Some(tc) = self.get_attr_type_constraint(declaring, method)
                    && !matches!(tc.as_str(), "Mu" | "Any")
                {
                    // Split an object-hash `ValueType{KeyType}` so the container
                    // records the value and key constraints separately.
                    let (value_type, key_type) =
                        crate::runtime::types::split_object_hash_constraint(&tc);
                    let info = ContainerTypeInfo {
                        value_type: value_type.to_string(),
                        key_type: key_type.map(|k| k.to_string()),
                        declared_type: None,
                    };
                    assigned_value = self.tag_container_metadata(assigned_value, info);
                }
                // An `@`/`%` attribute IS a container, and `$obj.attr = (…)` is
                // a list assignment INTO it — Raku clears and refills the
                // existing container instead of rebinding the slot to a fresh
                // one. Storing a new container severed every other share of the
                // old one, most visibly the `Array`/`Hash` attribute containers
                // `Mu.clone` deliberately shares between original and clone
                // ("Hash and Array attribute modifications in clone appear in
                // original as well"). Keep the container, replace its contents.
                // After a twiddled `clone` the slot shares its container
                // with the other object; this store detaches it (#19617).
                let detaches = matches!(attr_sigil, '@' | '%')
                    && attributes.peek(|map| map.take_detach_on_store(attr_key.as_str()));
                if matches!(attr_sigil, '@' | '%')
                    && !detaches
                    && let Some(existing) = updated.get(&attr_key).map(|v| v.deref_container())
                {
                    // `@!a := (1, 2)` bound the List itself: the assignment
                    // stores into it (`vm_bound_list_store`).
                    if attr_sigil == '@'
                        && crate::vm::vm_bound_list_store::is_bound_positional_store_target(
                            &existing,
                        )
                    {
                        self.store_into_bound_positional(&existing, &assigned_value)?;
                        return Ok(existing);
                    }
                    // A custom constructor can leave a typed aggregate attribute
                    // with an untyped seed. Tag that destination before the
                    // in-place STORE; `replace_container_contents` deliberately
                    // preserves destination metadata, so tagging only the incoming
                    // value would lose the declaration when the destination is
                    // still plain (`has CSV::Field @.fields` is one example).
                    let existing = if !self.types.has_container_type_metadata(&existing)
                        && let Some(tc) =
                            self.get_attr_type_constraint(declaring, method)
                        && !matches!(tc.as_str(), "Mu" | "Any")
                    {
                        let tagged =
                            self.finalize_typed_container_attr(None, method, attr_sigil, &tc, existing)?;
                        updated.insert_through(attr_key.as_str(), tagged.clone());
                        tagged
                    } else {
                        existing
                    };
                    if existing.replace_container_contents(&assigned_value) {
                        assigned_value = existing;
                    } else {
                        updated.insert_through(attr_key.as_str(), assigned_value.clone());
                    }
                } else if updated
                    .get(attr_key.as_str())
                    .is_some_and(Value::container_ref_is_itemized)
                {
                    // An itemized cell is a `$obj.w = @src` VALUE share
                    // (`vm_attr_share.rs`), not a `:=` binding: a whole store
                    // rebinds the Scalar, leaving the shared source untouched.
                    updated.insert(attr_key.as_str(), assigned_value.clone());
                } else {
                    // Write through an existing `ContainerRef` slot (preserving any
                    // `:=`-bound alias of the attribute container); otherwise replace
                    // the entry as a bare value.
                    updated.insert_through(attr_key.as_str(), assigned_value.clone());
                }
                // Always propagate the change into this instance's live shared
                // cell. This handles chained accessor assignment like
                // `$outer.inner.arr = ...` where target_var may be None but the
                // instance is reachable through other aliases.
                attributes.commit_attrs(updated);
                if let Some(var_name) = target_var {
                    let shared = Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target);
                    if !self.store_invocant_by_name(var_name, &shared) {
                        self.write_back_invocant(var_name, shared);
                    }
                    // Also update attribute env variables so compiled method
                    // writeback picks up the change (e.g. $.cnt += 4 inside a
                    // method). Only an attribute variable that is already
                    // bound is updated: outside a method body nothing reads
                    // the names, and a copy stashed there kept the assigned
                    // value alive until the next store under the same name.
                    // That extra holder made a shared `Seq` body hide a
                    // self-referencing gather's cycle from a collect in
                    // between, and nothing offered the cycle again once the
                    // stash was overwritten (#19698).
                    for sigil in ['!', '.'] {
                        let key = format!("{sigil}{attr_key}");
                        if self.env.contains_key(&key) {
                            self.env.insert(key, assigned_value.clone());
                        }
                    }
                }
                return Ok(assigned_value);
            }
            // Try native mutable method dispatch for native classes (e.g. Scheduler.uncaught_handler)
            if self.is_native_method(class_name.as_str(), method) {
                let mut all_args = method_args.clone();
                all_args.push(value.clone());
                match self.call_native_instance_method_mut_in_place(
                    &attributes,
                    class_name.as_str(),
                    method,
                    all_args,
                ) {
                    Ok(result) => {
                        if let Some(var_name) = target_var {
                            let written = Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target);
                self.write_back_invocant(var_name, written);
                        }
                        return Ok(result);
                    }
                    Err(err) => {
                        if !err.message.starts_with("No native mutable method") {
                            return Err(err);
                        }
                    }
                }
            }
            return self.assign_to_method_result(
                &target,
                class_name.as_str(),
                method,
                method_args,
                value,
            );
        } else {
            return self.assign_to_method_result(
                &target,
                class_name.as_str(),
                method,
                method_args,
                value,
            );
        };
        // `is raw` container-accessor return (`method AT-KEY($k) is raw {
        // %!hash.AT-KEY($k) }`): assigning through it (`$obj.AT-KEY($k) = $v`,
        // e.g. Hash::Agnostic's `self.AT-KEY($key) = value`) must reach the
        // container the body yields. Bind the method's params + `self`, then
        // recurse the lvalue assignment into the body's accessor expression.
        if let Some(result) = self.try_raw_accessor_method_lvalue(
            &target,
            &method_def,
            &method_args,
            &value,
            preserve_hash_entries,
        )? {
            return Ok(result);
        }
        // Delegation methods: forward assignment to the delegate
        if let Some((attr_var_name, target_method)) = &method_def.delegation
            && !attr_var_name.starts_with('&')
        {
            let attr_key = attr_var_name
                .trim_start_matches('.')
                .trim_start_matches('!');
            let delegate = attributes
                .as_map()
                .get(attr_key)
                .cloned()
                .unwrap_or(Value::NIL);
            if delegate != Value::NIL {
                let sigil = match delegate.view() {
                    ValueView::Array(..) => "@",
                    ValueView::Hash(_) => "%",
                    _ => "$",
                };
                let temp_var = format!("{}__mutsu_delegation_tmp__", sigil);
                self.env.insert_through(temp_var.clone(), delegate.clone());
                let result = self.assign_method_lvalue_with_values(
                    Some(&temp_var),
                    delegate,
                    target_method,
                    method_args,
                    value,
                    preserve_hash_entries,
                )?;
                let updated_delegate = self.env.get(&temp_var).cloned().unwrap_or(Value::NIL);
                self.env.remove(&temp_var);
                let mut updated = attributes.to_map();
                updated.insert(attr_key.to_string(), updated_delegate);
                let written = Value::write_back_sharing(&attributes, class_name, updated, target_id).with_itemization_of(&target);
                // With no variable to rebind (an object reached through an
                // accessor, `$o.conv{k} = v`), the in-place write into the
                // shared attribute cell is the whole store.
                if let Some(var_name) = target_var {
                    self.write_back_invocant(var_name, written);
                }
                return Ok(result);
            }
        }
        // A method whose body is `return-rw $!attr` exposes a writable
        // container even without an `is rw` trait (URI's `multi method
        // fragment(URI:D: --> Fragment) { return-rw $!fragment }`). A method
        // whose body is a bare `@!attr`/`%!attr` (no `return-rw`, no `is rw`)
        // exposes that Array/Hash container too: `method items { @!items }`
        // returns the actual attribute value, and assigning into it — whole
        // (`$obj.items = ...`) or by index (`$obj.items[$i] = ...`) — mutates
        // that container via its own STORE/element-assignment, which needs no
        // `is rw` on the accessor (only a *scalar* `$!attr` needs `is rw` to
        // expose the container for rebinding).
        let rw_attr_target = crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&method_def.body);
        if method_refuses_lvalue_store(&method_def) {
            // It runs all the same. A value it returns is refused by name,
            // while an array or a hash is a container of its own.
            let saved_sources = self.dispatch.take_pending_call_arg_sources();
            let result = self.call_method_with_values(target.clone(), method, method_args);
            self.dispatch.set_pending_call_arg_sources(saved_sources);
            return self.assign_through_rw_result(result?, value);
        }
        // A private scalar a parent and a child both declare is stored once per
        // declaring class (`Owner\0x`, ADR-0121): the store goes to the copy
        // of the class that declares the method (#18558). When that copy
        // cannot be named, run the method and write through the container
        // its `$!x` tail hands back, below.
        let owner_key = match &rw_attr_target {
            Some((attr_name, '$')) if method_args.is_empty() => {
                self.rw_method_owner_attr_key(&target, class_name.as_str(), method, attr_name)?
            }
            _ => None,
        };
        let rw_attr_target = rw_attr_target.filter(|_| !matches!(owner_key, Some(None)));
        let (owner_key, owner_class) = owner_key.flatten().unzip();
        if let Some((attr_name, attr_sigil)) = rw_attr_target {
            // An attribute bound to a value is no container to hand back. The
            // method runs all the same; `+=` has already run it for the value
            // it read.
            let bound_value = |attributes: &crate::value::InstanceAttrs| {
                let map = attributes.as_map();
                crate::vm::vm_rw_attr_container::attr_bound_value(&map, &attr_name)
            };
            if attr_sigil == '$' && bound_value(&attributes).is_some() {
                if !preserve_hash_entries {
                    self.call_method_with_values(
                        Value::instance_parts(class_name, attributes.clone(), target_id),
                        method,
                        method_args,
                    )?;
                }
                let held = bound_value(&attributes).unwrap_or(Value::NIL);
                return self.assign_to_accessor_value(held, value);
            }
            // An attribute bound to a `Proxy` (`$!a := Proxy.new(...)`) is the
            // container the method hands back: assigning stores through it.
            if attr_sigil == '$'
                && method_args.is_empty()
                && let Some(proxy) = {
                    let map = attributes.as_map();
                    map.get(owner_key.as_deref().unwrap_or(attr_name.as_str()))
                        .or_else(|| map.get(format!("{attr_name}!").as_str()))
                        .map(|held| match held.view() {
                            ValueView::ContainerRef(cell) => cell.load(),
                            _ => held.clone(),
                        })
                        .filter(Value::is_proxy_value)
                }
            {
                let updated_attrs = attributes.to_map();
                return self.proxy_store(
                    &proxy,
                    target_var,
                    class_name,
                    &updated_attrs,
                    &attributes,
                    value,
                );
            }
            // An `is rw` method whose body is a bare `$!attr` IS that
            // attribute's accessor, so its store obeys the same type constraint
            // the generated accessor enforces.
            // A per-owner copy is typed by its own declaration.
            let decl_class = owner_class
                .clone()
                .unwrap_or_else(|| class_name.resolve());
            let in_container = attr_sigil == '$'
                && method_args.is_empty()
                && attributes
                    .as_map()
                    .get(owner_key.as_deref().unwrap_or(attr_name.as_str()))
                    .is_some_and(|held| held.is_container_ref() && !held.container_ref_is_itemized());
            // The method runs once, before its attribute is stored: what it
            // does to other attributes stays, and an exception ends the
            // assignment.
            let takes_no_arguments = method_args.is_empty();
            let current = self.call_method_with_values(
                Value::instance_parts(class_name, attributes.clone(), target_id),
                method,
                method_args,
            )?;
            if in_container {
                let slot = {
                    let map = attributes.as_map();
                    map.get(owner_key.as_deref().unwrap_or(attr_name.as_str())).cloned()
                };
                if let Some(stored) = self.store_into_bound_attr_cell(slot, &decl_class, &attr_name, &value)? {
                    let key = owner_key.as_deref().unwrap_or(attr_name.as_str());
                    self.note_assigned_attribute(&attributes, key, &decl_class, &attr_name);
                    return Ok(stored);
                }
            }
            let store_key = owner_key.as_deref().unwrap_or(attr_name.as_str());
            let detaches = matches!(attr_sigil, '@' | '%')
                && attributes.peek(|map| map.take_detach_on_store(store_key));
            // `method m is rw { %!m }` answers the container: assigning to it
            // is the list assignment of any other `%h = ...`.
            if matches!(attr_sigil, '@' | '%')
                && takes_no_arguments
                && !preserve_hash_entries
                && !detaches
                && let Some(stored) =
                    self.store_into_aggregate_lvalue(&current.deref_container(), value.clone())?
            {
                return Ok(stored);
            }
            let value = self.check_attr_store_type(&decl_class, &attr_name, attr_sigil, value)?;
            let mut updated = attributes.to_map();
            // The method body's own sigil (e.g. a bare `%!h`) is authoritative;
            // fall back to the class's declared sigil for this attribute only
            // when the body's sigil disagrees, so a `%`-declared attribute
            // still gets hash-shape handling even if the accessor body somehow
            // reads it through a differently-sigiled alias.
            let resolved_sigil = if attr_sigil == '%'
                || self
                    .types.collect_class_attributes(class_name.as_str())
                    .iter()
                    .any(|attr| attr.name == attr_name && attr.sigil == '%')
            {
                '%'
            } else {
                attr_sigil
            };
            let mut assigned_value = if takes_no_arguments {
                crate::runtime::methods_mut::normalize_rw_accessor_assignment(
                    Some(current),
                    value,
                    preserve_hash_entries,
                    resolved_sigil,
                )
            } else {
                value
            };
            // A real Array/Hash element is a Scalar and cannot hold `Nil`:
            // decay each `Nil` the assignment stored to the container's own
            // default (ADR-0049).
            assigned_value = self.decay_nil_container_elements(assigned_value);
            // `Nil` restores the container's default, exactly as it does through
            // the generated accessor: `is default(...)`, else the declared type
            // object, else `Any`.
            assigned_value = self.attr_store_nil_default(
                &decl_class,
                &attr_name,
                attr_sigil,
                assigned_value,
            );
            // A `$` attribute is a Scalar container, so what it holds is
            // itemized on the way in, exactly as a `my $x = [...]` store is.
            assigned_value = Self::itemize_attr_store_value(attr_sigil, assigned_value);
            // The accessor named a container the attribute already holds, so
            // this is a store INTO that container, not a rebinding of the
            // attribute (see `store_into_attr_container`). Normally doing it
            // in place keeps the container's identity and avoids committing a
            // stale copy of the attribute map. A twiddled clone instead takes
            // its one pending detach on whole assignment (#19636).
            //
            // That is an `@`/`%` rule, and the guard is not decoration: a `$`
            // attribute is a Scalar, and `$obj.w = {b => 2}` REBINDS it to the
            // new Hash rather than emptying and refilling the old one — the
            // same distinction the `returns_rw_attr` comment above draws ("only
            // a *scalar* `$!attr` needs `is rw` to expose the container for
            // rebinding"). Adopting in place also silently dropped the
            // itemization the store had just applied, because the destination
            // container kept its own older tag (#9023).
            if matches!(attr_sigil, '@' | '%')
                && !detaches
                && let Some(existing) = updated.get(&attr_name).cloned()
                && crate::runtime::methods_mut_rw_attr::store_into_attr_container(&existing, &assigned_value)
            {
                return Ok(assigned_value);
            }
            if attr_sigil == '$'
                && !updated
                    .get(store_key)
                    .is_some_and(Value::container_ref_is_itemized)
            {
                // A raw method exposes the attribute's current Scalar. A
                // bound attribute shares that cell with its source variable,
                // so assignment must store through it rather than replace it.
                updated.insert_through(store_key, assigned_value.clone());
            } else {
                updated.insert(store_key.to_string(), assigned_value.clone());
            }
            // The instance's attribute cell is shared by every handle to it,
            // so the store commits into it whether or not the invocant was a
            // named variable: `f().z = 9` and `D.^lookup('z')($d) = 9` have no
            // `target_var` and silently dropped the write before (#10220).
            let written = Value::write_back_sharing(&attributes, class_name, updated, target_id).with_itemization_of(&target);
            if let Some(var_name) = target_var {
                self.write_back_invocant(var_name, written);
            }
            if attr_sigil == '$' && takes_no_arguments {
                self.note_assigned_attribute(&attributes, store_key, &decl_class, &attr_name);
            }
            return Ok(assigned_value);
        }
        // `method z() is rw { self[2] }` on an `is Array` subclass — assign into
        // the invocant's backing array storage element. The index is a literal
        // or a positional parameter of the method.
        if attributes.contains_key(crate::symbol::wk::array_storage())
            && let Some((index_expr, is_pos)) = crate::runtime::methods_mut_rw_attr::rw_method_self_index_target(&method_def.body)
        {
            let idx_val = match &index_expr {
                Expr::Literal(v) => v.to_value().clone(),
                Expr::Var(param) => match method_def
                    .params
                    .iter()
                    .position(|p| p == param)
                    .and_then(|pos| method_args.get(pos).cloned())
                {
                    Some(v) => v,
                    None => self.eval_block_value(&[Stmt::Expr(index_expr.clone())])?,
                },
                other => self.eval_block_value(&[Stmt::Expr(other.clone())])?,
            };
            return self.assign_rw_indexed_attr(
                &attributes,
                class_name,
                target_id,
                target_var,
                "__mutsu_array_storage",
                idx_val,
                is_pos,
                value,
            );
        }

        // Check if this is a delegation method — forward assignment to delegate
        if let Some((ref attr_var_name, ref target_method)) = method_def.delegation
            && !attr_var_name.starts_with('&')
        {
            let attr_key = attr_var_name
                .trim_start_matches('.')
                .trim_start_matches('!');
            let delegate = attributes
                .as_map()
                .get(attr_key)
                .cloned()
                .unwrap_or(Value::NIL);
            if delegate != Value::NIL {
                // Temporarily bind the delegate to an env variable for update tracking
                let temp_var = "__mutsu_delegation_tmp__".to_string();
                self.env.insert_through(temp_var.clone(), delegate.clone());
                // Forward the assignment to the delegate
                let result = self.assign_method_lvalue_with_values(
                    Some(&temp_var),
                    delegate,
                    target_method,
                    method_args,
                    value,
                    preserve_hash_entries,
                )?;
                // Read back the potentially-updated delegate
                let updated_delegate = self.env.get(&temp_var).cloned().unwrap_or(Value::NIL);
                self.env.remove(&temp_var);
                // Write the updated delegate back into the frontend's live cell.
                let mut updated = attributes.to_map();
                updated.insert(attr_key.to_string(), updated_delegate);
                if let Some(var_name) = target_var {
                    let written = Value::write_back_sharing(&attributes, class_name, updated, target_id).with_itemization_of(&target);
                self.write_back_invocant(var_name, written);
                }
                return Ok(result);
            }
        }

        // The method body doesn't directly expose an attribute.
        self.store_into_method_answer(&target, method, method_args, target_var, value)
    }

    /// Call `method` on the left of an assignment, so that it answers the
    /// container it names.
    // Cost: the method's dispatch and body.
    fn call_lvalue_method(
        &mut self,
        receiver: Value,
        method: &str,
        method_args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let was_lvalue = std::mem::replace(&mut self.in_lvalue_assignment, true);
        // They describe the assignment's operands, not this call's arguments.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let answer = self.try_compiled_method_or_interpret(receiver, method, method_args);
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        answer
    }

    /// Call `method` on the Array or Hash `receiver` and assign `value` to the
    /// Array or Hash it answers. Any other answer has no container.
    // Cost: that of the method called, plus O(n), n = elements stored.
    fn assign_to_aggregate_answer(
        &mut self,
        target_var: Option<&str>,
        receiver: Value,
        method: &str,
        method_args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let owner = self.dispatch_owner_name(&receiver);
        if self.has_user_method_sym(owner, Symbol::intern(method)) {
            // `augment class Array { method mid is rw { self[1] } }`.
            let answer = self.call_lvalue_method(receiver, method, method_args)?;
            return self.assign_through_rw_result(answer, value);
        }
        let answer = match target_var {
            Some(name) => self.call_method_mut_with_values(name, receiver, method, method_args),
            None => self.call_method_with_values(receiver, method, method_args),
        }?;
        if let Some(stored) = self.store_into_aggregate_lvalue(&answer, value)? {
            return Ok(stored);
        }
        Err(self.assignment_ro_error_for(answer))
    }

    /// Run an instance's method and store `value` into the container it answers.
    // Cost: the method's dispatch and body, plus the store.
    fn store_into_method_answer(
        &mut self,
        target: &Value,
        method: &str,
        method_args: Vec<Value>,
        target_var: Option<&str>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // Set in_lvalue_assignment so the VM skips Proxy auto-fetching on method call
        // results, allowing the raw Proxy to flow back for STORE dispatch.
        let was_lvalue = self.in_lvalue_assignment;
        self.in_lvalue_assignment = true;
        // The pending argument-source names still describe the ENCLOSING
        // `__mutsu_assign_method_lvalue` call, whose first "argument" is the
        // invocant, while `method_args` here holds only the method's own
        // arguments — the two are off by one. A parameter that re-reads its
        // argument by source name (a raw/`\c` parameter, which binds the
        // caller's container) would therefore bind the INVOCANT into the
        // method's first parameter: `method at(\k) is rw { ... %!store{k} }`
        // keyed the hash by the Box object instead of by `'k'`. This call site
        // supplies values, not source names, so clear them for the duration.
        // Mirrors `try_rw_method_container_lvalue`, the type-object-invocant
        // half of the same lvalue return, which already does this.
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        let method_result =
            self.call_method_with_values(target.clone(), method, method_args.clone());
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        let method_result = method_result?;
        self.check_assigned_method_proxy(&method_result, target, method, &method_args)?;
        if matches!(method_result.view(), ValueView::Proxy { .. })
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
        {
            // The method call above shares `attributes`' underlying cell with
            // `target`, so any self-mutation the method body made is already
            // visible here — re-snapshot rather than reuse a pre-call copy.
            let updated_attrs = attributes.to_map();
            return self.proxy_store(
                &method_result,
                target_var,
                class_name,
                &updated_attrs,
                &attributes,
                value,
            );
        }
        // ADR-0059: the method returned a container — a `ContainerRef` cell or a
        // deferred `HashEntryRef` — instead of a Proxy. Write through it. This
        // is the instance-invocant half of the lvalue return; the type-object
        // half runs at the top of this function.
        if let Some(assigned) = self.assign_lvalue_container(&method_result, value.clone()) {
            return assigned;
        }
        // `method h is rw { %outer }`: the Array or Hash is the container.
        if let Some(stored) = self.store_into_returned_aggregate(&method_result, value)? {
            return Ok(stored);
        }
        // `@!a[-1]`: the store throws the error of the missing position.
        if let Some(thrown) = self.element_failure_error(&method_result) {
            return Err(thrown);
        }
        // Any other answer has no container: the assignment names that value.
        Err(self.assignment_ro_error_for(method_result))
    }

    /// Assign through an `is raw` container-accessor method whose body is a
    /// single `EXPR.AT-KEY(...)` / `EXPR.AT-POS(...)` call: bind the method's
    /// positional params and `self`, evaluate the body's receiver + index in
    /// that scope, and recurse the lvalue assignment into it. Returns `None`
    /// (leaving the caller to fall through) when the body is not such an
    /// accessor. This is what makes Hash::Agnostic's role `ASSIGN-KEY`
    /// (`self.AT-KEY($key) = value`) reach the consumer's backing store.
    fn try_raw_accessor_method_lvalue(
        &mut self,
        target: &Value,
        method_def: &MethodDef,
        method_args: &[Value],
        value: &Value,
        preserve_hash_entries: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let stmts: Vec<&Stmt> = method_def.body.iter().filter(|s| !s.is_marker()).collect();
        if stmts.len() != 1 {
            return Ok(None);
        }
        let (inner_target, inner_method, inner_args) = match stmts[0] {
            Stmt::Expr(Expr::MethodCall {
                target: inner_target,
                name,
                args: inner_args,
                ..
            }) => (inner_target.as_ref(), name.as_str().to_string(), inner_args),
            // The parser lowers a method-call lvalue to this helper call in
            // ordinary executable code. Raw accessor methods need to retain
            // their write-through meaning after that lowering, too: the
            // generated `ASSIGN-POS` body for
            // `self.AT-POS($i) = value` is a single
            // `__mutsu_assign_method_lvalue(...)` call rather than a literal
            // MethodCall AST node.
            Stmt::Expr(Expr::Call { name, args, .. })
                if name.as_str() == crate::lvalue_call::ASSIGN_METHOD
                    && args.len() >= 3
                    && matches!(args[2], Expr::ArrayLiteral(_)) =>
            {
                let Expr::Literal(method_value) = &args[1] else {
                    return Ok(None);
                };
                let crate::ast::LitView::Str(method_name) = method_value.view() else {
                    return Ok(None);
                };
                let Expr::ArrayLiteral(inner_args) = &args[2] else {
                    return Ok(None);
                };
                (&args[0], method_name.to_string(), inner_args)
            }
            _ => return Ok(None),
        };
        let inner_method = inner_method.as_str();
        // Only recurse through the two positional/associative element accessors.
        // One subscript: `self.AT-KEY($key, :$check)` and `self.AT-KEY(|c)` are
        // calls of a user's accessor, which answers the container itself.
        if !matches!(inner_method, "AT-KEY" | "AT-POS")
            || !matches!(inner_args.as_slice(), [index] if is_plain_positional(index))
        {
            return Ok(None);
        }
        // Save and rebind `self` + the method's positional (non-invocant,
        // non-slurpy, non-named) params so the body's receiver/index evaluate
        // in the method's scope, then restore afterwards.
        let mut saved: Vec<(String, Option<Value>)> = Vec::new();
        let mut bind = |this: &mut Self, key: String, val: Value| {
            saved.push((key.clone(), this.env.get(&key).cloned()));
            this.env.insert(key, val);
        };
        let fixtures_mark = self.begin_scoped_invocant(target.clone());
        let mut ai = 0;
        for pd in method_def.param_defs.iter() {
            if pd.is_invocant || pd.named || pd.slurpy {
                continue;
            }
            if let Some(a) = method_args.get(ai) {
                // The body may read the param under its sigil'd name (`$key`) or
                // its bare slot name (`key`); bind both so evaluation resolves it
                // regardless of which form the reader uses.
                let bare = pd.name.trim_start_matches(['$', '@', '%', '&']);
                let sigil = pd
                    .name
                    .chars()
                    .next()
                    .filter(|c| matches!(c, '$' | '@' | '%' | '&'))
                    .unwrap_or('$');
                bind(self, format!("{}{}", sigil, bare), a.clone());
                bind(self, bare.to_string(), a.clone());
            }
            ai += 1;
        }
        let restore = |this: &mut Self, saved: Vec<(String, Option<Value>)>| {
            for (key, prev) in saved.into_iter().rev() {
                match prev {
                    Some(v) => {
                        this.env.insert(key, v);
                    }
                    None => {
                        this.env.remove(&key);
                    }
                }
            }
        };
        let inner_var = expr_lvalue_var_name(inner_target);
        let recur = (|| {
            let inner_target_val = self.eval_block_value(&[Stmt::Expr((*inner_target).clone())])?;
            let mut inner_arg_vals = Vec::with_capacity(inner_args.len());
            for e in inner_args {
                inner_arg_vals.push(self.eval_block_value(&[Stmt::Expr(e.clone())])?);
            }
            self.assign_method_lvalue_with_values(
                inner_var.as_deref(),
                inner_target_val,
                inner_method,
                inner_arg_vals,
                value.clone(),
                preserve_hash_entries,
            )
        })();
        restore(self, saved);
        self.end_scoped_fixtures(fixtures_mark);
        Ok(Some(recur?))
    }

}

/// Whether an `ArrayKind` names a container whose elements can be assigned
/// to. `List`/`ItemList` are raku's immutable list types: `my $l = (1, 2);
/// $l.pairs[0].value = 3` raises "Cannot modify an immutable Int (1)",
/// while the `Array` kinds write through (`my $l = [1, 2]` gives `[3 2]`).
/// The Pair `.value` lvalue path uses this to decide whether an Array-valued
/// pair may be assigned INTO; a `List` may not, and the write falls through
/// to the read-only guard instead.
pub(super) fn array_kind_is_mutable(kind: crate::value::ArrayKind) -> bool {
    !matches!(
        kind,
        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
    )
}

/// Whether a call argument is one positional: no pair (a named argument) and
/// no `|slip`.
// Cost: O(1).
fn is_plain_positional(arg: &Expr) -> bool {
    use crate::token_kind::TokenKind;
    match arg {
        Expr::Binary { op, .. } => *op != TokenKind::FatArrow,
        Expr::Unary { op, .. } => *op != TokenKind::Pipe,
        Expr::Literal(literal) => !matches!(literal.view(), crate::ast::LitView::Pair(_)),
        _ => true,
    }
}

/// The variable name (with sigil) a target expression assigns through, or
/// `None` for a non-variable target. `%!hash` -> `Some("%!hash")`.
fn expr_lvalue_var_name(expr: &Expr) -> Option<String> {
    expr.sigiled_var_name()
}

/// Whether a store through `method_def`'s return is refused as
/// `X::Assignment::RO: method 'm' is not rw`: it is not rw-capable and
/// its body does not hand back an `@!`/`%!` attribute or `return-rw` one.
// Cost: O(b), b = statements of the method body.
pub(crate) fn method_refuses_lvalue_store(method_def: &MethodDef) -> bool {
    let returns_rw_attr = crate::runtime::methods_mut_rw_attr::rw_method_attribute_target(&method_def.body)
        .as_ref()
        .is_some_and(|(_, sigil)| {
            *sigil == '@'
                || *sigil == '%'
                || method_def
                    .body
                    .iter()
                    .any(crate::runtime::methods_mut_rw_attr::stmt_contains_return_rw_call)
        });
    !crate::runtime::Interpreter::method_is_rw_capable(method_def) && !returns_rw_attr
}

impl Interpreter {
    /// `value` as the attribute `method` a role in `mixins` declares stores it:
    /// converted to its type, and refused when it does not fit (#24139).
    // Cost: O(r * a) to find the attribute, r = mixed-in roles, a = their
    // attributes; plus the check.
    fn mixin_attr_store_value(
        &mut self,
        mixins: &crate::value::MixinOverrides,
        method: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        match self.types.mixin_public_attr(mixins, method) {
            Some((role, attr)) => self.role_assigned_attr_value(&role, &attr, mixins, value),
            None => Ok(value),
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether the role attribute backing a mixin override key
    /// (`__mutsu_attr__{method}`) is declared `is rw`. Scans the mixin's
    /// `__mutsu_role__*` entries for a role that declares the attribute; an
    /// ad-hoc mixin with no declaring role stays writable (matching the
    /// lenient ad-hoc branch of the Instance mixin path).
    fn mixin_attr_is_rw(&self, mixins: &crate::value::MixinOverrides, method: &str) -> bool {
        let mut found_attr = false;
        for role_name in mixins
            .keys()
            .filter_map(|k| k.strip_prefix("__mutsu_role__"))
        {
            let base = role_name.split('[').next().unwrap_or(role_name);
            for candidate in [role_name, base] {
                for attr in self.collect_role_attributes_for_class(candidate) {
                    if attr.name == method && attr.is_public {
                        if attr.is_rw || attr.sigil == '@' || attr.sigil == '%' {
                            return true;
                        }
                        found_attr = true;
                    }
                }
            }
        }
        !found_attr
    }

    fn mixin_has_public_attr(&self, mixins: &crate::value::MixinOverrides, method: &str) -> bool {
        self.mixin_public_attr(mixins, method).is_some()
    }

    /// The public attribute `method` a role in `mixins` declares, with the
    /// role's name.
    // Cost: O(r * a), r = mixed-in roles, a = their attributes.
    pub(crate) fn mixin_public_attr(
        &self,
        mixins: &crate::value::MixinOverrides,
        method: &str,
    ) -> Option<(String, crate::runtime::ClassAttributeDef)> {
        mixins
            .keys()
            .filter_map(|key| key.strip_prefix("__mutsu_role__"))
            .find_map(|role_name| {
                let base = role_name.split('[').next().unwrap_or(role_name);
                [role_name, base].into_iter().find_map(|candidate| {
                    self.collect_role_attributes_for_class(candidate)
                        .into_iter()
                        .find(|attr| attr.name == method && attr.is_public)
                        .map(|attr| (candidate.to_string(), attr))
                })
            })
    }
}

/// The value that an attribute's slot was bound to (`$!x := 5`), which has no
/// container to assign to.
// Cost: O(1).
fn value_bound_in(slot: &Value) -> Option<Value> {
    match slot.view() {
        ValueView::ContainerRef(cell) if cell.is_readonly() => Some(cell.load()),
        _ => None,
    }
}
