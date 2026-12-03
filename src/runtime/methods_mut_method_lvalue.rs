use super::*;
use crate::meta_ns::MetaNs;
impl Interpreter {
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

    /// An `is rw` lvalue call (`$obj.method = value`) found no matching
    /// method overload, no attribute accessor, and no native method for
    /// `method` on `class_name`. When no overload of that name exists
    /// anywhere in the class's MRO, `method` is simply undeclared, and the
    /// error must match what a plain non-assignment call to it raises
    /// (X::Method::NotFound) rather than X::Multi::NoMatch, which belongs to
    /// a real multi whose signatures just didn't match this call's args.
    fn rw_method_lvalue_missing_error(
        &mut self,
        target: &Value,
        class_name: &str,
        method: &str,
        args: &[Value],
    ) -> RuntimeError {
        if self.class_has_user_method(class_name, method) {
            self.user_method_no_match(target, class_name, method, args)
        } else {
            super::methods_signature_errors::make_method_not_found_error(method, class_name, false)
        }
    }

    fn mixin_has_public_attr(&self, mixins: &crate::value::MixinOverrides, method: &str) -> bool {
        mixins
            .keys()
            .filter_map(|key| key.strip_prefix("__mutsu_role__"))
            .any(|role_name| {
                let base = role_name.split('[').next().unwrap_or(role_name);
                [role_name, base].iter().any(|candidate| {
                    self.collect_role_attributes_for_class(candidate)
                        .iter()
                        .any(|attr| attr.name == method && attr.is_public)
                })
            })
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
    fn write_array_slot_lvalue(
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

    /// Whether an `ArrayKind` names a container whose elements can be assigned
    /// to. `List`/`ItemList` are raku's immutable list types: `my $l = (1, 2);
    /// $l.pairs[0].value = 3` raises "Cannot modify an immutable Int (1)",
    /// while the `Array` kinds write through (`my $l = [1, 2]` gives `[3 2]`).
    /// The Pair `.value` lvalue path uses this to decide whether an Array-valued
    /// pair may be assigned INTO; a `List` may not, and the write falls through
    /// to the read-only guard instead.
    fn array_kind_is_mutable(kind: crate::value::ArrayKind) -> bool {
        !matches!(
            kind,
            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
        )
    }

    pub(crate) fn assign_method_lvalue_with_values(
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
            && self.readonly_kind(var_name) == Some(crate::ast::ReadonlyKind::ImmutableDeep)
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
        if method == "substr-rw" && target.is_container_ref() {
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
        // `$attr.get_value($obj) = $v`: `Attribute.get_value` hands back the
        // attribute's container, so assigning to it stores into the object
        // (`self.^get_attribute_for_usage('$!lazy').get_value(self) = $v`,
        // AttrX::Mooish).
        if method == "get_value"
            && method_args.len() == 1
            && matches!(target.view(), ValueView::Instance { class_name, .. } if crate::value::attribute_class::is_attribute_class(class_name))
        {
            self.call_method_with_values(
                target,
                "set_value",
                vec![method_args[0].clone(), value.clone()],
            )?;
            return Ok(value);
        }
        // `$repo.next-repo = $other`: a repository's link to the next one in
        // the chain is an `rw` attribute (`CompUnit::Repository`'s
        // `$.next-repo`). The instance's attributes are shared, so the link is
        // set on the repository the caller holds (Pakku hands a custom repo the
        // chain behind it this way).
        if method == "next-repo"
            && method_args.is_empty()
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && (matches!(
                class_name.resolve().as_str(),
                "CompUnit::Repository::Installation" | "CompUnit::Repository::FileSystem"
            ) || attributes
                .as_map()
                .contains_key(crate::builtins::method_table::carried_state::REPO_SUBCLASS))
        {
            attributes.insert("next-repo", value.clone());
            return Ok(value);
        }
        // IO::Path read-only accessors (`.SPEC`, `.CWD`) are not `rw`: assigning
        // to them raises X::Assignment::RO referencing the current value, matching
        // Raku (`'.'.IO.SPEC = ...` / `'.'.IO.CWD = ...`).
        //
        // Deliberately BELOW the chokepoint: this is an `Instance` match, and the
        // ADR-0067 E6 producer can hand an lvalue call a `ContainerRef`-wrapped
        // invocant (`class C { has IO::Path $.p is rw }; $c.p.SPEC = 5`), which
        // would slip past the match and degrade the diagnostic into a bare
        // "No matching candidates for method: SPEC". Neither branch above cares:
        // the type-object half requires a `Package`, and the raw-invocant half
        // requires a raw-invocant declaration, which `.SPEC` is not.
        if method_args.is_empty()
            && matches!(method, "SPEC" | "CWD")
            && matches!(target.view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("IO::Path"))
        {
            let cur = self
                .call_method_with_values(target.clone(), method, vec![])
                .unwrap_or(Value::NIL);
            let typename = crate::value::what_type_name(&cur);
            let repr = cur.to_string_value();
            return Err(RuntimeError::assignment_ro_typename(&typename, &repr));
        }
        // `$var.var = ...` inside a variable trait handler assigns the variable
        // the `Variable` object reflects (`trait_mod:<is>(Variable $v, ...)`).
        // The variable lives in the declaring frame, so the value rides the
        // trait writeback relay (`exec_apply_var_trait_op`) back to it.
        if method == "var"
            && method_args.is_empty()
            && self.trait_mod_writeback_key.is_some()
            && match target.view() {
                // The handler may have mixed a role into the `Variable`.
                ValueView::Mixin(inner, _) => matches!(
                    inner.view(),
                    ValueView::Instance { class_name, attributes, .. }
                        if class_name == crate::sym!("Variable")
                            && attributes.as_map().contains_key("__mutsu_var_target")
                ),
                ValueView::Instance { class_name, attributes, .. } => {
                    class_name == crate::sym!("Variable")
                        && attributes.as_map().contains_key("__mutsu_var_target")
                }
                _ => false,
            }
        {
            self.trait_mod_writeback_value = Some(value.clone());
            return Ok(value);
        }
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
            && matches!(n.resolve().as_str(), "Any" | "Mu")
            && let Some(idx) = method_args[0].as_int().and_then(|i| usize::try_from(i).ok())
        {
            let mut arr = Self::fresh_autoviv_container(true);
            if let Some(()) = arr.with_array_mut(|gc, _| {
                let data = crate::value::gc_data_mut(gc);
                Self::autoviv_resize_tracking(data, idx, Value::package(Symbol::intern("Any")))
                    .map(|()| data.items_mut()[idx] = value.clone())
                    .ok()
            }).flatten() {
                self.env.insert_through(var_name.to_string(), arr);
                return Ok(value);
            }
        }
        // Handle AT-KEY assignment on Hash: h.AT-KEY("k") = v  =>  ASSIGN-KEY("k", v)
        if method == "AT-KEY" && method_args.len() == 1 {
            let inner = match target.view() {
                ValueView::Scalar(inner) => inner,
                _ => &target,
            };
            if matches!(inner.view(), ValueView::Hash(_) | ValueView::Nil)
                || matches!(inner.view(), ValueView::Package(n) if matches!(n.resolve().as_str(), "Any" | "Mu"))
            {
                let old_meta = self.container_type_metadata(inner);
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
                    && !self.type_matches_value(vt, &value)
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
            && let Some(stored) = self.store_into_aggregate_lvalue(&target, value.clone())
        {
            return Ok(stored);
        }
        if let ValueView::Instance { class_name, .. } = target.view()
            && (class_name == crate::sym!("Date") || class_name == crate::sym!("DateTime"))
        {
            return Err(RuntimeError::new(format!(
                "X::Assignment::RO: {} is immutable",
                class_name.resolve()
            )));
        }
        // Handle .first rw write-back: @a.first(matcher).++ etc.
        if method == "first"
            && let ValueView::Array(items, kind) = target.view()
        {
            // Re-run .first to find the matching index
            let func = method_args.first().cloned();
            if let Some((idx, _)) =
                self.find_first_match_over_items(func, &items.to_vec(), false)?
            {
                self.write_array_slot_lvalue(target_var, &target, kind, idx, value.clone());
            }
            return Ok(value);
        }
        // Handle .head/.tail rw write-back: `@a.head = v` / `@a.tail = v`.
        if matches!(method, "head" | "tail")
            && method_args.is_empty()
            && let ValueView::Array(items, kind) = target.view()
            && !items.is_empty()
        {
            let idx = if method == "head" { 0 } else { items.len() - 1 };
            self.write_array_slot_lvalue(target_var, &target, kind, idx, value.clone());
            return Ok(value);
        }
        // Handle class-level attribute assignment (our $.x / my $.x)
        {
            let class_name_for_lookup = match target.view() {
                ValueView::Package(name) => Some(name.resolve()),
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                _ => None,
            };
            if let Some(cn) = class_name_for_lookup
                && self.has_class_level_attr(&cn, method)
            {
                let stored = self.class_scoped_attr_store_value(&cn, method, value)?;
                self.set_class_level_attr(&cn, method, stored.clone());
                return Ok(stored);
            }
        }
        // Failure.handled = value: set the handled state via global registry
        if method == "handled"
            && method_args.is_empty()
            && let ValueView::Instance { class_name, id, .. } = target.view()
            && crate::value::failure_class::is_failure_class(class_name)
        {
            let handled = value.truthy();
            crate::value::set_failure_handled(id, handled);
            return Ok(Value::truth(handled));
        }
        if method == "substr-rw" {
            return self.assign_substr_rw(target_var, target, method_args, value);
        }
        if method == "subbuf-rw" {
            return self.assign_subbuf_rw(target_var, target, method_args, value);
        }
        if method == "out-buffer"
            && let ValueView::Instance { class_name, .. } = target.view()
            && class_name == crate::sym!("IO::Handle")
            && method_args.is_empty()
        {
            let _ = self.call_method_with_values(target.clone(), method, vec![value.clone()])?;
            return Ok(value);
        }
        // nl-in setter for IO::Socket::INET and IO::Handle
        if method == "nl-in"
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && (class_name == crate::sym!("IO::Socket::INET") || class_name == crate::sym!("IO::Handle"))
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let id = handle_id as usize;
            let new_seps = match value.view() {
                ValueView::Str(s) => vec![s.as_bytes().to_vec()],
                ValueView::Array(items, ..) => items
                    .iter()
                    .map(|v| v.to_string_value().into_bytes())
                    .collect(),
                _ => vec![value.to_string_value().into_bytes()],
            };
            self.io_handles()
                .with_mut(id, |state| state.line_separators = new_seps);
            return Ok(value);
        }
        // nl-in / nl-out setter for a USER SUBCLASS of IO::Handle (overrides
        // READ/WRITE/EOF, no OS handle): store the value in the instance attribute
        // through the shared cell so the user IO read path (`.lines`/`.get`) and
        // output path see it. See `try_user_io_handle_method`.
        if matches!(method, "nl-in" | "nl-out" | "encoding")
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && attributes.as_map().get("handle").is_none()
            && self
                .class_mro(&class_name.resolve())
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
            && class_name.resolve() != "IO::Handle"
        {
            attributes.insert(method.to_string(), value.clone());
            return Ok(value);
        }
        // nl-out setter for IO::Handle
        if method == "nl-out"
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && class_name == crate::sym!("IO::Handle")
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let id = handle_id as usize;
            let new_nl_out = value.to_string_value();
            self.io_handles()
                .with_mut(id, |state| state.nl_out = new_nl_out);
            return Ok(value);
        }
        // chomp setter for IO::Handle
        if method == "chomp"
            && let ValueView::Instance {
                class_name,
                attributes,
                id: inst_id,
            } = target.view()
            && class_name == crate::sym!("IO::Handle")
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get("handle").map(Value::view)
        {
            let hid = handle_id as usize;
            let new_chomp = value.truthy();
            self.io_handles()
                .with_mut(hid, |state| state.line_chomp = new_chomp);
            // Also update instance attribute so .open can inherit it
            let mut new_attrs = attributes.to_map();
            new_attrs.insert("chomp".to_string(), Value::truth(new_chomp));
            let tid = inst_id;
            attributes.commit_attrs(new_attrs);
            if let Some(var_name) = target_var {
                self.env.insert_through(
                    var_name.to_string(),
                    Value::instance_sharing_cell(&attributes, class_name, tid),
                );
            }
            return Ok(value);
        }
        // `$.chomp is rw` inherited by a pure-Raku IO::Handle subclass
        // (`class Text::IO::String is IO::Handle`): no native handle state to
        // update — store the instance attribute directly; the reader in
        // `methods_call_dispatch` answers from it (default True).
        if method == "chomp"
            && method_args.is_empty()
            && let ValueView::Instance {
                class_name,
                attributes,
                id: inst_id,
            } = target.view()
            && class_name != crate::sym!("IO::Handle")
            && !self.class_has_user_method(&class_name.resolve(), "chomp")
            && self
                .class_mro(&class_name.resolve())
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
        {
            let mut new_attrs = attributes.to_map();
            new_attrs.insert("chomp".to_string(), value.clone());
            attributes.commit_attrs(new_attrs);
            if let Some(var_name) = target_var {
                self.env.insert_through(
                    var_name.to_string(),
                    Value::instance_sharing_cell(&attributes, class_name, inst_id),
                );
            }
            return Ok(value);
        }
        if method == "value" {
            // The lvalue builtin receives its target as a VarRef when the
            // source Pair was named (`$p.value = ...`); inspect the carried
            // Pair rather than the call-bound wrapper.
            let pair_target = target.unwrap_varref();
            let pair_data = match pair_target.view() {
                ValueView::Pair(key, current_value) => Some((
                    key.clone(),
                    Value::str(key.clone()),
                    Box::new(current_value.clone()),
                )),
                ValueView::ValuePair(key, current_value) => Some((
                    key.to_string_value(),
                    (*key).clone(),
                    Box::new(current_value.clone()),
                )),
                _ => None,
            };
            if let Some((_key, key_elem, current_value)) = pair_data {
                // A Pair emitted by a mutable QuantHash's `.pairs` carries the
                // binding that owns its weight. Unlike an Array/Hash element,
                // the weight cannot be a ContainerRef: assigning zero removes
                // the key. This is intentionally attached to the Pair rather
                // than `topic_source_var`, so storing the Pair or using an
                // explicit loop parameter keeps the writeback alive.
                if let Some(source) = pair_target.quanthash_weight_source() {
                    let code = crate::opcode::CompiledCode::new();
                    self.quanthash_set_weight_elem(&code, &source, &key_elem, &value)?;
                    // The lvalue helper has no caller bytecode, so it cannot
                    // refresh a lexical source slot itself. Let the surrounding
                    // call boundary pull this explicit producer source just as
                    // it already does for ordinary method-lvalue writeback.
                    self.pending_rw_writeback_sources.push(source);
                    return Ok(value);
                }
                // A Pair whose value is a live `HashEntryRef` (a `for %h -> $p`
                // loop pair) writes `.value` straight through to the shared hash
                // node in place, so `$p.value = X` updates `%h{$p.key}` and the
                // ref keeps reading the new value.
                if let ValueView::HashEntryRef { eager, .. } = current_value.as_ref().view()
                    && let Some(terminal) = current_value.hash_entry_terminal()
                {
                    // A DEFERRED token (`k => %h<x>`, `k => @a[5]` for a slot
                    // that does not exist yet) only reads through a
                    // `ContainerRef` cell, so the first write materializes the
                    // slot as one: the Pair then sees its own write.
                    let has_cell = matches!(
                        terminal.peek().as_ref().map(Value::view),
                        Some(ValueView::ContainerRef(_))
                    );
                    if eager || has_cell {
                        terminal.insert(value.clone());
                    } else {
                        self.materialize_entry_cell(&terminal, value.clone())?;
                    }
                    return Ok(value);
                }
                // A Pair whose value is a shared `ContainerRef` (built by `key =>
                // $var`) aliases the source variable's container. Writing `.value`
                // updates the cell in place, so `$pair.value = X` writes through to
                // `$var` (S02:1704). The type constraint, if any, is enforced by
                // the cell itself on assignment.
                if let ValueView::ContainerRef(cell) = current_value.as_ref().view() {
                    // A frozen Pair value (after `.freeze`) is read-only: any
                    // assignment raises X::Assignment::RO (Pair.rakudoc).
                    if crate::value::is_container_frozen(&cell) {
                        let guard = cell.lock().unwrap();
                        let type_name = crate::value::what_type_name(&guard);
                        let repr = guard.to_string_value();
                        return Err(RuntimeError::assignment_ro_typename(&type_name, &repr));
                    }
                    // Enforce a typed container's `of`-type constraint, so
                    // `Pair.new("foo", my Int $).value = "bar"` raises
                    // X::TypeCheck::Assignment (S02-types/pair.t).
                    if let Some(c) = crate::value::lookup_cell_constraint(&cell)
                        && !matches!(c.ty.as_str(), "Any" | "Mu")
                        && !value.is_nil()
                        && !self.type_matches_value(&c.ty, &value)
                    {
                        return Err(match c.element_of {
                            Some(owner) => self.type_check_element_failure(&owner, &c.ty, &value),
                            None => self.typecheck_assignment_failure(&c.ty, &value, None),
                        });
                    }
                    cell.store(value.clone());
                    return Ok(value);
                }
                // `.value = X` / `.value--` on a Pair yielded by a mutable
                // QuantHash's `.pairs` (`for $b.pairs { .value = 42 }`,
                // `$b` a BagHash/MixHash/SetHash) writes the new weight back to
                // the source container. `topic_source_var` names that container
                // (set by the for-loop). Weight 0 removes the key; a non-numeric
                // Str coercion raises X::Str::Numeric. An immutable Bag/Mix/Set
                // falls through to the read-only guard below.
                if let Some(source) = self.topic_state.topic_source_var.clone()
                    && matches!(
                        self.env.get(&source).map(Value::view),
                        Some(
                            ValueView::Bag(_, true)
                                | ValueView::Mix(_, true)
                                | ValueView::Set(_, true)
                        )
                    )
                {
                    // The current bytecode isn't threaded into this builtin path,
                    // so pass an empty code: `quanthash_set_weight` then updates
                    // env (and main-alias) only, which is what the post-loop read
                    // of `$b` resolves through here.
                    let code = crate::opcode::CompiledCode::new();
                    self.quanthash_set_weight_elem(&code, &source, &key_elem, &value)?;
                    return Ok(value);
                }
                // A reference-valued Pair *binds* its value — rakudo's `Pair`
                // BUILD does `$!value := value`, so the pair holds the
                // Array/Hash container itself and `.value = X` assigns INTO
                // that container rather than rebinding the pair:
                // `my @a = 1,2; my $p = (a => @a); $p.value = (3,4)` leaves
                // `@a` as `[3 4]`. mutsu already shares the `Gc` here (a
                // `$p.value.push` writes through), so replacing the contents in
                // place reaches every alias. An immutable `List`/`ItemList`
                // value is not assignable: raku list-assigns into it and dies on
                // the first element (`(a => (1,2))`), or does nothing at all
                // when it is empty (`(a => ())`).
                match current_value.as_ref().view() {
                    ValueView::Array(_, kind) if Self::array_kind_is_mutable(kind) => {
                        let src = crate::runtime::coerce_to_array(value.clone());
                        if current_value.as_ref().replace_container_contents(&src) {
                            return Ok(value);
                        }
                    }
                    ValueView::Array(list_items, _) => {
                        let Some(first) = list_items.first().cloned() else {
                            return Ok(value);
                        };
                        let type_name = crate::value::what_type_name(&first);
                        return Err(RuntimeError::assignment_ro_typename(
                            &type_name,
                            &first.to_string_value(),
                        ));
                    }
                    ValueView::Hash(..) => {
                        let src = crate::runtime::utils::coerce_to_hash(value.clone());
                        if current_value.as_ref().replace_container_contents(&src) {
                            return Ok(value);
                        }
                    }
                    _ => {}
                }

                // Everything that could put a container behind the pair value
                // has now been tried: a `ContainerRef` wrote through its cell
                // above (ADR-0036 — every element producer hands out the
                // element's container, so a pair derived from an array or hash
                // element arrives here already carrying that cell), a live
                // `HashEntryRef` wrote through its node, a mutable QuantHash
                // weight went through `topic_source_var`, and a reference value
                // was assigned into just now. What is left is a pair holding a
                // *bare* value, and raku's `rw` `Pair.value` accessor has
                // nothing to assign into: `my $p = (1 => "a"); $p.value = "z"`
                // dies with "Cannot modify an immutable Str (a)".
                let type_name = crate::value::what_type_name(current_value.as_ref());
                return Err(RuntimeError::assignment_ro_typename(
                    &type_name,
                    &current_value.to_string_value(),
                ));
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
                return Err(RuntimeError::new(format!(
                    "X::Method::Private::Permission: Cannot call private method '{}' on {} because it does not trust {}",
                    attr_name,
                    owner_class,
                    caller_class.as_deref().unwrap_or("GLOBAL")
                )));
            }
            let mut updated = attributes.to_map();
            updated.insert(attr_name, value.clone());
            let cn = class_name;
            attributes.commit_attrs(updated);
            if let Some(var_name) = target_var {
                self.env.insert_through(
                    var_name.to_string(),
                    Value::instance_sharing_cell(&attributes, cn, target_id),
                );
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
                    Self::rw_method_attribute_target(&method_def.body)
                {
                    let mut updated = attributes.to_map();
                    let current = if method_args.is_empty() {
                        self.call_method_with_values(target.clone(), actual_method, Vec::new())
                            .ok()
                    } else {
                        None
                    };
                    let mut assigned_value = if method_args.is_empty() {
                        Self::normalize_rw_accessor_assignment(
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
                    let cn = class_name;
                    self.store_qualified_attr(
                        &mut updated,
                        &cn.resolve(),
                        qualifier,
                        &attr_name,
                        assigned_value.clone(),
                    );
                    // Commit into the instance's shared cell even with no
                    // caller variable to rebind (`D.^lookup('x')($e) = 5`).
                    let written = Value::write_back_sharing(&attributes, cn, updated, target_id);
                    if let Some(var_name) = target_var {
                        self.env.insert_through(var_name.to_string(), written);
                    }
                    return Ok(assigned_value);
                }
                // `method at($i) is rw { @!d[$i] }` — assign into the indexed
                // attribute element.
                if let Some((attr, param, is_pos)) =
                    Self::rw_method_indexed_attr_target(&method_def.body)
                    && let Some(pos) = method_def.params.iter().position(|p| p == &param)
                    && let Some(idx_val) = method_args.get(pos).cloned()
                {
                    return self.assign_rw_indexed_attr(
                        &attributes,
                        class_name,
                        target_id,
                        target_var,
                        &attr,
                        idx_val,
                        is_pos,
                        value,
                    );
                }
            } else {
                // No explicit method found — try auto-accessor for public `is rw` attributes
                let class_attrs = self.collect_class_attributes(qualifier);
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
                    let mut updated = attributes.to_map();
                    let current = if method_args.is_empty() {
                        self.call_method_with_values(target.clone(), actual_method, Vec::new())
                            .ok()
                    } else {
                        None
                    };
                    let mut assigned_value = if method_args.is_empty() {
                        Self::normalize_rw_accessor_assignment(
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
                    let cn = class_name;
                    self.store_qualified_attr(
                        &mut updated,
                        &cn.resolve(),
                        qualifier,
                        actual_method,
                        assigned_value.clone(),
                    );
                    // Commit into the instance's shared cell even with no
                    // caller variable to rebind (`D.^lookup('x')($e) = 5`).
                    let written = Value::write_back_sharing(&attributes, cn, updated, target_id);
                    if let Some(var_name) = target_var {
                        self.env.insert_through(var_name.to_string(), written);
                    }
                    return Ok(assigned_value);
                }
            }
            return Err(RuntimeError::new(format!(
                "X::Assignment::RO: rw method '{}' does not expose an assignable attribute",
                actual_method
            )));
        }

        // Preserve existing accessor/setter assignment behavior for concrete
        // variables. `AT-KEY`/`AT-POS` are element accessors, never setters:
        // `$obj.AT-KEY($k) = $v` means "set element $k", so skip this setter
        // convention and let the raw-accessor recursion / element handling below
        // take it (otherwise it would mis-call `AT-KEY($v)` with the value).
        // ADR-0059: an `is rw` method that computes its location is an lvalue
        // accessor, never a `$obj.name($value)` setter. Calling it with the
        // assigned value as its only argument binds that value into the
        // method's first parameter and produces nonsense
        // (`I.in(%h, "a") = 1` called `in(1)`), so it must not be hijacked here.
        if let Some(var_name) = target_var
            && !method_args.is_empty()
            && !matches!(method, "AT-KEY" | "AT-POS")
            && !self.setter_convention_would_preempt_lvalue_return(&target, method, &method_args)?
        {
            if let Some(result) =
                self.try_accessor_setter_assign(var_name, &target, method, std::slice::from_ref(&value))
            {
                match result {
                    Ok(result) => return Ok(result),
                    Err(err) => {
                        if !err.is_multi_no_match() && !err.is_method_not_found() {
                            return Err(err);
                        }
                    }
                }
            }
            match self.call_method_mut_with_values(
                var_name,
                target.clone(),
                method,
                vec![value.clone()],
            ) {
                Ok(result) => return Ok(result),
                Err(err) => {
                    if !err.is_multi_no_match() && !err.is_method_not_found() {
                        return Err(err);
                    }
                }
            }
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
                    if !self.mixin_attr_is_rw(mixins, method) {
                        return Err(RuntimeError::new(format!(
                            "X::Assignment::RO: method '{}' is not rw",
                            method
                        )));
                    }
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
        if let Some(current) = Self::routine_current_view(&target) {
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
            if mixins.contains_key(&mixin_attr_key) && self.mixin_has_public_attr(mixins, method) {
                if !self.mixin_attr_is_rw(mixins, method) {
                    return Err(RuntimeError::new(format!(
                        "X::Assignment::RO: method '{}' is not rw",
                        method
                    )));
                }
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
                if self.trait_mod_writeback_key.is_some()
                    && self.trait_mod_writeback_value.is_some()
                {
                    self.trait_mod_writeback_value = Some(target.clone());
                }
                if self.trait_mod_writeback_key.is_some()
                    && self.trait_mod_attr_writeback_value.is_some()
                {
                    self.trait_mod_attr_writeback_value = Some(target.clone());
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
                if self.trait_mod_writeback_key.is_some()
                    && self.trait_mod_writeback_value.is_some()
                {
                    self.trait_mod_writeback_value = Some(new_mixin.clone());
                }
                if self.trait_mod_writeback_key.is_some()
                    && self.trait_mod_attr_writeback_value.is_some()
                {
                    self.trait_mod_attr_writeback_value = Some(new_mixin);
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
                        .resolve_method(&class_name.resolve(), method, &method_args, &target)?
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
                let saved_sources = self.take_pending_call_arg_sources();
                let result =
                    self.call_method_with_values(target.clone(), method, method_args.clone());
                self.set_pending_call_arg_sources(saved_sources);
                self.in_lvalue_assignment = was_lvalue;
                let result = result?;
                // An `is rw` accessor on a type object hands back a Proxy
                // (Red's `Model.column ~= "x"` inside `.map(*.column ...)`):
                // assign through it before treating the result as an aggregate.
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&result, value.clone()) {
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
                let was_lvalue = self.in_lvalue_assignment;
                self.in_lvalue_assignment = true;
                let saved_sources = self.take_pending_call_arg_sources();
                let result = self.call_method_with_values(target.clone(), method, method_args);
                self.set_pending_call_arg_sources(saved_sources);
                self.in_lvalue_assignment = was_lvalue;
                let result = result?;
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&result, value) {
                    return Ok(stored);
                }
                return Err(RuntimeError::new(format!(
                    "X::Assignment::RO: cannot assign through .{} on non-instance",
                    method
                )));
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
                let was_lvalue = self.in_lvalue_assignment;
                self.in_lvalue_assignment = true;
                let saved_sources = self.take_pending_call_arg_sources();
                let result = self.call_method_with_values(target.clone(), method, method_args);
                self.set_pending_call_arg_sources(saved_sources);
                self.in_lvalue_assignment = was_lvalue;
                let result = result?;
                if let Some(assigned) = self.assign_lvalue_container(&result, value.clone()) {
                    return assigned;
                }
                if let Some(stored) = self.store_into_aggregate_lvalue(&result, value) {
                    return Ok(stored);
                }
                return Err(RuntimeError::new(format!(
                    "X::Assignment::RO: cannot assign through .{} on non-instance",
                    method
                )));
            }
            _ => {
                return Err(RuntimeError::new(format!(
                    "X::Assignment::RO: cannot assign through .{} on non-instance",
                    method
                )));
            }
        };

        // When the public attribute accessor wins the per-MRO-level race
        // against user methods of this name (a child's accessor shadows a
        // parent's explicit method), assignment must go through the accessor
        // branch below, not the shadowed method (which would reject with
        // "not rw" when the parent method lacks `is rw`).
        let accessor_wins = method_args.is_empty()
            && matches!(
                self.resolve_user_method_or_accessor(&class_name.resolve(), method),
                Some(UserMethodOrAccessor::Accessor)
            );
        // `$obj.name = v` on a class with `has $.d handles *` where only the
        // delegate has `name`: forward the assignment to the delegate.
        if method_args.is_empty()
            && !accessor_wins
            && self
                .resolve_method(&class_name.resolve(), method, &method_args, &target)?
                .is_none()
            && !self
                .collect_class_attributes(&class_name.resolve())
                .iter()
                .any(|attr| attr.name == method && attr.is_public)
            && let Some((attr_key, delegate)) =
                self.wildcard_delegate_for_assign(&class_name.resolve(), &target, method)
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
                self.env.insert_through(
                    var_name.to_string(),
                    Value::write_back_sharing(&attributes, class_name, updated, target_id),
                );
            }
            return Ok(result);
        }
        // `$obj.name = v` with no method or accessor `name`, on a class whose
        // `is rw` FALLBACK answers for it, writes through the container the
        // FALLBACK hands back (CSS::Properties: `$css.height = '5px'`).
        if method_args.is_empty()
            && !accessor_wins
            && self
                .resolve_method(&class_name.resolve(), method, &method_args, &target)?
                .is_none()
            && !self
                .collect_class_attributes(&class_name.resolve())
                .iter()
                .any(|attr| attr.name == method && attr.is_public)
            && let Some(fallback) = self.resolve_method(
                &class_name.resolve(),
                "FALLBACK",
                &[Value::str(method.to_string())],
                &target,
            )?
            && Self::method_is_rw_capable(&fallback)
        {
            let invocant = Value::instance_parts(class_name, attributes.clone(), target_id);
            let was_lvalue = self.in_lvalue_assignment;
            self.in_lvalue_assignment = true;
            let saved_sources = self.take_pending_call_arg_sources();
            let result = self.call_method_with_values(
                invocant,
                "FALLBACK",
                vec![Value::str(method.to_string())],
            );
            self.set_pending_call_arg_sources(saved_sources);
            self.in_lvalue_assignment = was_lvalue;
            return self.assign_through_rw_result(result?, value);
        }
        let method_def = if let Some(def) = (!accessor_wins)
            .then(|| self.resolve_method(&class_name.resolve(), method, &method_args, &target))
            .transpose()?
            .flatten()
        {
            def
        } else if method_args.is_empty() {
            // The one public attribute's shape, not a clone of every
            // attribute definition of the MRO: `$obj.attr = v` on an `is rw`
            // accessor paid ~15k instructions for that clone and its drop
            // (Timezones::ZoneInfo's `$tmp.year = ...`, #15079).
            let public_attr = self.find_public_class_attribute(&class_name.resolve(), method);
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
                        if let Some(stored) = self.store_into_aggregate_lvalue(&held, value.clone())
                        {
                            return Ok(stored);
                        }
                        return Err(match held.view() {
                            ValueView::Nil | ValueView::Package(_) => {
                                let type_name = match held.view() {
                                    ValueView::Package(sym) => sym.resolve(),
                                    _ => self
                                        .collect_class_attributes(&class_name.resolve())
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
            if found_public_rw {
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
                // Check type constraint on the attribute before assignment.
                // For @ and % attributes, the type constraint applies to elements/values,
                // not to the container itself, so skip the container-level check.
                // `Nil` is exempt: the store below replaces it with the
                // declaration's default or its type object.
                let value =
                    self.check_attr_store_type(&class_name.resolve(), method, attr_sigil, value)?;
                // A gather is represented by a lazy list until it reaches a
                // strict aggregate assignment.  An `@` attribute owns a real
                // mutable Array, so finish a finite gather here before the
                // accessor write; leaving the lazy wrapper in the slot makes
                // subsequent `.append` dispatch as if the attribute were an
                // immutable Seq.
                let value = match value.view() {
                    ValueView::LazyList(list)
                        if list.is_from_gather() || list.has_finite_closure_endpoint() =>
                    {
                        Value::real_array(self.force_lazy_list_vm(&list)?)
                    }
                    _ => value,
                };
                // Element-level type check for @ attributes (e.g. `has @.a of int`)
                if attr_sigil == '@'
                    && let Some(type_constraint) =
                        self.get_attr_type_constraint(&class_name.resolve(), method)
                    && let ValueView::Array(items, ..) = value.view()
                {
                    for item in items.iter() {
                        if !self.type_matches_value(&type_constraint, item) {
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
                                super::utils::value_type_name(item),
                            )));
                        }
                    }
                }
                // Value-level type check for % hash attributes (e.g. `has Int %.h is rw`)
                if attr_sigil == '%'
                    && let Some(type_constraint) =
                        self.get_attr_type_constraint(&class_name.resolve(), method)
                    && !matches!(type_constraint.as_str(), "Mu" | "Any")
                {
                    // An object hash (`%.h{Str:D}`) declares `ValueType{KeyType}`;
                    // its elements are checked against the value type only.
                    let (value_type, _) =
                        crate::runtime::types::split_object_hash_constraint(&type_constraint);
                    let hash_vals: Vec<Value> = match value.view() {
                        ValueView::Hash(h) => h.values().cloned().collect(),
                        _ => Vec::new(),
                    };
                    for v in &hash_vals {
                        if !v.is_nil() && !self.type_matches_value(value_type, v) {
                            return Err(RuntimeError::new(format!(
                                "Type check failed for an element of %{}; expected {} but got {}",
                                method,
                                value_type,
                                super::utils::value_type_name(v),
                            )));
                        }
                    }
                }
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
                let mut assigned_value = Self::normalize_rw_accessor_assignment(
                    current,
                    value.clone(),
                    preserve_hash_entries,
                    attr_sigil,
                );
                // A default-initialized `%` slot may still be represented by its
                // raw initializer before the first store, so there is no embedded
                // Hash default for `carry_container_default` to copy. Restore the
                // declaration's `is default(...)` metadata before Nil decay.
                if attr_sigil == '%'
                    && self.container_default(&assigned_value).is_none()
                    && let Some(def) = self
                        .class_attribute_default_with_role_fallback(&class_name.resolve(), method)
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
                    &class_name.resolve(),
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
                    && let Some(tc) = self.get_attr_type_constraint(&class_name.resolve(), method)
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
                    // A custom constructor can leave a typed aggregate attribute
                    // with an untyped seed. Tag that destination before the
                    // in-place STORE; `replace_container_contents` deliberately
                    // preserves destination metadata, so tagging only the incoming
                    // value would lose the declaration when the destination is
                    // still plain (`has CSV::Field @.fields` is one example).
                    let existing = if !self.has_container_type_metadata(&existing)
                        && let Some(tc) =
                            self.get_attr_type_constraint(&class_name.resolve(), method)
                        && !matches!(tc.as_str(), "Mu" | "Any")
                    {
                        let tagged =
                            self.finalize_typed_container_attr(method, attr_sigil, &tc, existing)?;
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
                    let shared = Value::instance_sharing_cell(&attributes, class_name, target_id);
                    if !self.store_invocant_by_name(var_name, &shared) {
                        self.env.insert_through(var_name.to_string(), shared);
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
            if self.is_native_method(&class_name.resolve(), method) {
                let mut all_args = method_args.clone();
                all_args.push(value.clone());
                match self.call_native_instance_method_mut_in_place(
                    &attributes,
                    &class_name.resolve(),
                    method,
                    all_args,
                ) {
                    Ok(result) => {
                        if let Some(var_name) = target_var {
                            self.env.insert_through(
                                var_name.to_string(),
                                Value::instance_sharing_cell(&attributes, class_name, target_id),
                            );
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
            return Err(self.rw_method_lvalue_missing_error(
                &target,
                &class_name.resolve(),
                method,
                &method_args,
            ));
        } else {
            return Err(self.rw_method_lvalue_missing_error(
                &target,
                &class_name.resolve(),
                method,
                &method_args,
            ));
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
                if let Some(var_name) = target_var {
                    self.env.insert_through(
                        var_name.to_string(),
                        Value::write_back_sharing(&attributes, class_name, updated, target_id),
                    );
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
        let rw_attr_target = Self::rw_method_attribute_target(&method_def.body);
        let returns_rw_attr = rw_attr_target.as_ref().is_some_and(|(_, sigil)| {
            *sigil == '@'
                || *sigil == '%'
                || method_def
                    .body
                    .iter()
                    .any(Self::stmt_contains_return_rw_call)
        });
        if !Self::method_is_rw_capable(&method_def) && !returns_rw_attr {
            return Err(RuntimeError::new(format!(
                "X::Assignment::RO: method '{}' is not rw",
                method
            )));
        }
        // A private scalar a parent and a child both declare is stored once per
        // declaring class (`Owner\0x`, ADR-0121): the store goes to the copy
        // of the class that declares the method (#18558). When that copy
        // cannot be named, run the method and write through the container
        // its `$!x` tail hands back, below.
        let owner_key = match &rw_attr_target {
            Some((attr_name, '$')) if method_args.is_empty() => {
                self.rw_method_owner_attr_key(&target, &class_name.resolve(), method, attr_name)?
            }
            _ => None,
        };
        let rw_attr_target = rw_attr_target.filter(|_| !matches!(owner_key, Some(None)));
        let (owner_key, owner_class) = owner_key.flatten().unzip();
        if let Some((attr_name, attr_sigil)) = rw_attr_target {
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
            let value = self.check_attr_store_type(&decl_class, &attr_name, attr_sigil, value)?;
            let mut updated = attributes.to_map();
            // The method body's own sigil (e.g. a bare `%!h`) is authoritative;
            // fall back to the class's declared sigil for this attribute only
            // when the body's sigil disagrees, so a `%`-declared attribute
            // still gets hash-shape handling even if the accessor body somehow
            // reads it through a differently-sigiled alias.
            let resolved_sigil = if attr_sigil == '%'
                || self
                    .collect_class_attributes(&class_name.resolve())
                    .iter()
                    .any(|attr| attr.name == attr_name && attr.sigil == '%')
            {
                '%'
            } else {
                attr_sigil
            };
            let current = if method_args.is_empty() {
                self.call_method_with_values(
                    Value::instance_parts(class_name, attributes.clone(), target_id),
                    method,
                    Vec::new(),
                )
                .ok()
            } else {
                None
            };
            let mut assigned_value = if method_args.is_empty() {
                Self::normalize_rw_accessor_assignment(
                    current,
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
            let store_key = owner_key.as_deref().unwrap_or(attr_name.as_str());
            let detaches = matches!(attr_sigil, '@' | '%')
                && attributes.peek(|map| map.take_detach_on_store(store_key));
            if matches!(attr_sigil, '@' | '%')
                && !detaches
                && let Some(existing) = updated.get(&attr_name).cloned()
                && Self::store_into_attr_container(&existing, &assigned_value)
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
            let written = Value::write_back_sharing(&attributes, class_name, updated, target_id);
            if let Some(var_name) = target_var {
                self.env.insert_through(var_name.to_string(), written);
            }
            return Ok(assigned_value);
        }
        // `method at($i) is rw { @!d[$i] }` — assign into the indexed attribute
        // element.
        if let Some((attr, param, is_pos)) = Self::rw_method_indexed_attr_target(&method_def.body)
            && let Some(pos) = method_def.params.iter().position(|p| p == &param)
            && let Some(idx_val) = method_args.get(pos).cloned()
        {
            return self.assign_rw_indexed_attr(
                &attributes,
                class_name,
                target_id,
                target_var,
                &attr,
                idx_val,
                is_pos,
                value,
            );
        }

        // `method z() is rw { self[2] }` on an `is Array` subclass — assign into
        // the invocant's backing array storage element. The index is a literal
        // or a positional parameter of the method.
        if attributes.contains_key(crate::symbol::wk::array_storage())
            && let Some((index_expr, is_pos)) = Self::rw_method_self_index_target(&method_def.body)
        {
            let idx_val = match &index_expr {
                Expr::Literal(v) => v.clone(),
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
                    self.env.insert_through(
                        var_name.to_string(),
                        Value::write_back_sharing(&attributes, class_name, updated, target_id),
                    );
                }
                return Ok(result);
            }
        }

        // The method body doesn't directly expose an attribute — run it and check for Proxy.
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
        let saved_sources = self.take_pending_call_arg_sources();
        let method_result = self.call_method_with_values(target.clone(), method, method_args);
        self.set_pending_call_arg_sources(saved_sources);
        self.in_lvalue_assignment = was_lvalue;
        let method_result = method_result?;
        if matches!(method_result.view(), ValueView::Proxy { .. }) {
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

        Err(RuntimeError::new(format!(
            "X::Assignment::RO: rw method '{}' does not expose an assignable attribute",
            method
        )))
    }

    /// The variable name (with sigil) a target expression assigns through, or
    /// `None` for a non-variable target. `%!hash` -> `Some("%!hash")`.
    fn expr_lvalue_var_name(expr: &Expr) -> Option<String> {
        expr.sigiled_var_name()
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
                let ValueView::Str(method_name) = method_value.view() else {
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
        if !matches!(inner_method, "AT-KEY" | "AT-POS") {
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
        let inner_var = Self::expr_lvalue_var_name(inner_target);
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
