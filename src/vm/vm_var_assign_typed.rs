use super::*;
use crate::runtime::builtins_atomic::finish_update;
use crate::value::ValueMap;

impl Interpreter {
    /// Container identity (§3.1): compute the value to write THROUGH a shared
    /// `ContainerRef` cell for a whole-container reassignment of an `@`
    /// variable (`@a = ...` when `@a`'s slot holds a shared cell — e.g. a
    /// `:=`-bound alias `my @b := @a` or a loop-var alias `for @src -> @a`).
    /// Coerces the raw RHS to an Array and re-applies the element-type coercion +
    /// `array[T]` metadata so a typed native array keeps its identity
    /// (`@a.WHAT === array[int]`) after the write-through. Non-`@` names return
    /// `raw` unchanged.
    pub(super) fn array_container_writethrough_value(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        raw: Value,
        old: &Value,
    ) -> Result<Value, RuntimeError> {
        if !name.starts_with('@') {
            return Ok(raw);
        }
        // `coerce_to_array` on an ALREADY-Array value rebuilds it with kind
        // `ArrayKind::Array` unconditionally (see its `ValueView::Array` arm),
        // stripping a `Lazy` kind an earlier coercion (a caller's own
        // `coerce_to_array` pass on the raw RHS, e.g. an infinite Range) may
        // have already tagged it with. Since every caller of this function
        // already hands in an array-shaped `raw`, only coerce non-Array
        // inputs — re-coercing an Array here would silently make a native
        // typed array accept an infinite Range instead of raising
        // `X::Cannot::Lazy` below.
        let mut val = if matches!(raw.view(), ValueView::Array(..)) {
            raw
        } else {
            crate::runtime::coerce_to_array(raw)
        };
        val = self.coerce_typed_container_assignment(decl, name, val, false)?;
        // Prefer a declared constraint (`my int @a`); otherwise inherit the type
        // identity of the container currently held by the shared cell. A bound
        // typed array (`for @testing -> @a { @a = ... }`, `my @b := @a`) has no
        // `var_type_constraint` on the alias name — its `array[T]` identity lives
        // in the cell's embedded metadata, which a whole reassignment must keep.
        let info = if let Some(value_type) = self.decl_type_constraint(decl, name) {
            Some(crate::runtime::ContainerTypeInfo {
                declared_type: if crate::runtime::native_types::is_native_array_element_type(
                    &value_type,
                ) {
                    Some(format!("array[{value_type}]"))
                } else {
                    None
                },
                value_type,
                key_type: None,
            })
        } else {
            self.types.container_type_metadata(old)
        };
        if let Some(info) = info {
            // Coerce elements to the inherited element type (a bound
            // `array[int]` must reject/convert non-int values just like a
            // declared one).
            if crate::runtime::native_types::is_native_array_element_type(&info.value_type)
                && let ValueView::Array(items, kind) = val.view()
            {
                let coerced = self.coerce_typed_array_elements(
                    name,
                    &info.value_type,
                    &items,
                    kind,
                    &|_| None,
                    false,
                )?;
                val = Value::array_with_kind(
                    Value::array_data_coerced_whole(&items, coerced, false),
                    kind,
                );
            }
            val = self.tag_container_metadata(val, info);
        }
        Ok(val)
    }

    /// Container identity (§3.1): the `%`-sigil analogue of
    /// [`Self::array_container_writethrough_value`], for a whole-container
    /// reassignment of a `%` variable whose slot holds a shared
    /// `ContainerRef` cell (a `:=`-bound alias `my %b := %a`, a loop-var
    /// alias `for %src -> %a`, or a cell installed by the scalar-container-
    /// share promotion when `%a` was passed into a `Mu $x` parameter).
    /// Re-applies the key/value-type metadata (and, for an object hash, the
    /// `.WHICH`-encoded key invariant via `tag_container_metadata`) so a
    /// typed/object hash written through its shared cell keeps its identity
    /// (`%a.WHAT === Hash[Any,Any]`) instead of being silently demoted to a
    /// plain `Hash`. Non-`%` names, and non-Hash `raw` values, return `raw`
    /// unchanged.
    pub(super) fn hash_container_writethrough_value(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        raw: Value,
        old: &Value,
    ) -> Result<Value, RuntimeError> {
        if !name.starts_with('%') || !matches!(raw.view(), ValueView::Hash(..)) {
            return Ok(raw);
        }
        let mut val = self.coerce_typed_container_assignment(decl, name, raw, false)?;
        // Prefer a declared constraint (`my Int %a{Any}`); otherwise inherit
        // the type identity of the container currently held by the shared
        // cell. A bound/aliased object hash has no `var_type_constraint` on
        // the alias name — its key/value-type identity lives in the cell's
        // embedded metadata, which a whole reassignment must keep.
        let info = if let Some(value_type) = self.decl_type_constraint(decl, name) {
            Some(crate::runtime::ContainerTypeInfo {
                declared_type: None,
                value_type,
                key_type: self.decl_hash_key_constraint(decl, name),
            })
        } else {
            self.types.container_type_metadata(old)
        };
        if let Some(info) = info {
            val = self.tag_container_metadata(val, info);
        }
        // The hash keeps its own default, which the new contents do not carry.
        if self.container_default(&val).is_none()
            && let Some(default) = self.container_default(old)
        {
            val = self.tag_container_default(val, default);
        }
        Ok(val)
    }

    /// What `%h = ...` stores when the store finds `%h` by name (a closure's
    /// write of a captured typed hash, a routine's of its file's): for a hash
    /// with a declared value or key type, `val` coerced to it and tagged with
    /// the container's `Hash[T]` identity, and for one with an `is default`,
    /// `val` with that; else `val`.
    // Cost: O(n) for such a hash, n = its new entries; else three lookups.
    pub(super) fn hash_stored_by_name(
        &mut self,
        name: &str,
        name_sym: Symbol,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let old = self
            .get_env_with_main_alias_sym(name, name_sym)
            .map_or(Value::NIL, Value::into_deref);
        if loan_env!(self, var_type_constraint_sym(name_sym)).is_none()
            && loan_env!(self, var_hash_key_constraint_sym(name, name_sym)).is_none()
            && self.container_default(&old).is_none()
        {
            return Ok(val);
        }
        self.hash_container_writethrough_value(None, name, val, &old)
    }

    /// Follow the `__mutsu_sigilless_alias::` chain from `source_name` to the
    /// variable that owns the binding.
    ///
    /// The walk stops BEFORE a `__mutsu_bind_index_ref_N` hop: that per-site
    /// temporary (`my $q := @a[2]`) denotes nothing of its own — the bound
    /// name already holds the element's cell — so the last real variable on
    /// the chain is the source. Resolving through it made `my $n := $q` see a
    /// source that is no local of this frame, skip the shared-cell promotion
    /// and detach both names from the array slot (#10530).
    // Cost: O(h^2) for a chain of h alias hops (h is almost always 0 or 1),
    // plus one env lookup per hop; one allocation, for the answer.
    pub(crate) fn resolve_sigilless_alias_source_name(&self, source_name: &str) -> String {
        // The hops borrow the alias entries' strings from `env`, which `&self`
        // keeps alive, so nothing is copied until the answer: the chain used
        // to clone every name into a SipHash `HashSet<String>` on each call,
        // which a binder pays per sigilless parameter (#15786).
        let env = self.env();
        let mut resolved: &str = source_name;
        let mut seen: Vec<&str> = Vec::new();
        loop {
            if seen.contains(&resolved) {
                break;
            }
            let key = crate::runtime::sigilless_alias_key(resolved);
            let Some(next) = env.get_sym(key).and_then(Value::as_str) else {
                break;
            };
            if next.starts_with("__mutsu_bind_index_ref_") {
                break;
            }
            // The entry of a caller's variable of this name says nothing about
            // the file's own (#25620).
            if seen.is_empty() && self.names_the_units_own(source_name) {
                break;
            }
            seen.push(resolved);
            resolved = next;
        }
        resolved.to_string()
    }

    /// Whether the variable `name` that the running code object captured names
    /// `container`.
    // Cost: O(u), u = captured variables of `code`.
    pub(super) fn captures_container(
        &self,
        code: &CompiledCode,
        name: &str,
        container: &Value,
    ) -> bool {
        let names_it = |cell: &Value| {
            cell.is_container_ref()
                && Self::bound_container(cell.clone())
                    .same_binding(&Self::bound_container(container.clone()))
        };
        code.upvalue_syms
            .iter()
            .position(|sym| sym.with_str(|captured| captured == name))
            .and_then(|index| self.upvalues.get(index)?.as_ref())
            .is_some_and(names_it)
            || self.env().frame_capture_holds_name(name, None)
                && self.env().get(name).is_some_and(names_it)
    }

    /// Whether the array or hash `name` in the running code, bound as
    /// `container`, is a variable of the code's file or of its package: a
    /// calling frame's entry of the name is another variable.
    // Cost: as `our_package_container_key`, then as `names_the_units_own`.
    pub(super) fn names_own_container(&self, name: &str, container: &Value) -> bool {
        let ours = self
            .our_package_container_key(name)
            .and_then(|key| self.get_our_var(&key));
        ours.is_some_and(|held| {
            held.deref_container()
                .same_binding(&container.deref_container())
        }) || self.names_the_units_own(name)
    }

    /// Whether the scalar `name` in the running code is a variable of the
    /// file's own scope or of a package block: the code has no local of that
    /// name, and the env may show the one of a calling routine.
    // Cost: as `own_unit_variable`, then as `package_scope_lexical`.
    fn names_the_units_own(&self, name: &str) -> bool {
        let sym = Symbol::intern(name);
        self.running_code()
            .is_some_and(|code| code.local_slots_of(sym).is_empty())
            && (self.own_unit_variable(name, sym).is_some()
                || self.package_scope_lexical(name).is_some())
    }

    pub(super) fn coerce_typed_container_assignment(
        &mut self,
        decl: StoreDecl<'_>,
        var_name: &str,
        value: Value,
        explicit_initializer: bool,
    ) -> Result<Value, RuntimeError> {
        let coercion_target = |constraint: &str| -> Option<String> {
            crate::type_smiley::split_coercion(constraint).map(|(target, _)| target.to_string())
        };
        // A parallel/lazy sequence RHS (`my T @a = seq.hyper.map(...)` /
        // `.race` / a plain `Seq`/`Slip`) must be reified to its elements so the
        // typed-array element coercion below type-checks each element, instead of
        // rejecting the whole `HyperSeq`/`RaceSeq` as one opaque value ("expected
        // T, got HyperSeq"). `Seq`/`Slip` are usually already reified to an Array
        // upstream, but normalizing them here too is harmless. Only for `@` vars.
        let value = if var_name.starts_with('@') {
            self.read_hyper_seq(&value, crate::value::HyperRead::Iterator)?;
            match value.view() {
                ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                    Value::real_array(items.to_vec())
                }
                ValueView::Seq(items) => {
                    let body = std::sync::Arc::clone(&items);
                    if body.needs_touch() {
                        self.pull_seq_values(&body)?;
                    }
                    Value::real_array(body.to_vec())
                }
                ValueView::Slip(items) => Value::real_array(items.to_vec()),
                _ => value,
            }
        } else {
            value
        };
        // A lazy list (an unbounded Range's `.succ` sequence, `1, 2 ... *`)
        // cannot initialize a native typed array either.
        if var_name.starts_with('@')
            && let ValueView::LazyList(ll) = value.view()
            && ll.is_genuinely_lazy()
            && let Some(constraint) = self.decl_type_constraint(decl, var_name)
            && crate::runtime::native_types::is_native_array_element_type(&constraint)
        {
            return Err(native_array_lazy_init_error(&constraint));
        }
        if var_name.starts_with('@')
            && let Some(constraint) = self.decl_type_constraint(decl, var_name)
            && let ValueView::Array(items, kind) = value.view()
        {
            // Native typed arrays cannot store lazy sequences
            if kind.is_lazy()
                && crate::runtime::native_types::is_native_array_element_type(&constraint)
            {
                return Err(native_array_lazy_init_error(&constraint));
            }
            // A jagged array's rows are structure, not elements (#19282).
            if let Some(shape) = crate::value::shaped_array::jagged_array_shape(&value) {
                return self.coerce_typed_jagged_rows(
                    var_name,
                    &constraint,
                    &value,
                    &shape,
                    &coercion_target,
                    explicit_initializer,
                );
            }
            let coerced_items = self.coerce_typed_array_elements(
                var_name,
                &constraint,
                &items,
                kind,
                &coercion_target,
                explicit_initializer,
            )?;
            // Carry the embedded `initialized` set through the coercion: a typed
            // shaped declaration (`my Int @a[3]`) re-seeds its cells with the
            // element type object, and dropping the set would make those seeds
            // read as assigned. A NATIVE element type has no type object — its
            // unset cells become the numeric/string zero, a real value — so it
            // has no gap markers to track and keeps the cheaper `None`.
            let native = crate::runtime::native_types::is_native_array_element_type(&constraint);
            let data = Value::array_data_coerced_whole(&items, coerced_items, !native);
            return Ok(Value::array_with_kind(data, kind));
        }

        // Freshly built by this very assignment, for an untyped variable:
        // there is nothing to check and nobody to keep it apart from. Only its
        // identity must be new.
        if var_name.starts_with('%')
            && value.is_sole_plain_hash()
            && self.decl_type_constraint(decl, var_name).is_none()
            && self.decl_hash_key_constraint(decl, var_name).is_none()
        {
            let mut value = value;
            value.with_hash_mut(|hash| hash.make_mut().which_id = Default::default());
            return Ok(value);
        }

        if var_name.starts_with('%')
            && let ValueView::Hash(map) = value.view()
        {
            // Preserve original keys from the source hash before coercion
            // (coercion creates a new Arc, losing the registration).
            let saved_original_keys =
                runtime::utils::hash_original_keys_snapshot(&Value::hash_with_data(map.clone()));
            let value_constraint = self.decl_type_constraint(decl, var_name);
            let key_constraint = self.decl_hash_key_constraint(decl, var_name);
            // A shaped hash (`my %h{Str;Int} = ...`, #19283): each key is a
            // list of one key per dimension.
            if let Some(spec) = key_constraint.as_deref().filter(|k| k.contains(';')) {
                let dims: Vec<String> = spec.split(';').map(|d| d.trim().to_string()).collect();
                return self.coerce_shaped_hash_entries(
                    &map,
                    saved_original_keys.as_ref(),
                    &dims,
                    value_constraint.as_deref(),
                );
            }
            // Keys declared with a coercion type (`my %h{Str()}`) are converted
            // before anything is stored under them.
            let converted = match &key_constraint {
                Some(kc) if crate::runtime::types::is_coercion_constraint(kc) => {
                    Some(self.converted_hash_keys(kc, &map)?)
                }
                _ => None,
            };
            let (map, saved_original_keys) = match converted.as_ref().map(Value::view) {
                Some(ValueView::Hash(converted)) => {
                    let keys = converted.original_keys.clone();
                    (converted, keys)
                }
                _ => (map, saved_original_keys),
            };
            // A subset of a coercion type takes the source value and stores the
            // converted one.
            let subset_converts = value_constraint
                .as_deref()
                .is_some_and(|c| !c.ends_with(')') && self.types.coercion_of(c).is_some());
            let mut coerced_map = crate::value::user_key_map::with_capacity(map.len());
            // For an object hash (`my Int %h{Int}`) whose key type is not the
            // default `Str`, record the reconstructed typed key alongside the
            // stringified store key so `.keys`/`.pairs`/`.raku` report the real
            // key object (`Int(1)`, not `"1"`).
            let track_typed_keys = key_constraint
                .as_deref()
                .map(|kc| coercion_target(kc).unwrap_or_else(|| kc.to_string()))
                .is_some_and(|kt| {
                    let (base, _) = crate::runtime::types::strip_type_smiley(&kt);
                    base != "Str" && base != "Any" && base != "Mu"
                });
            let mut obj_original_keys: ValueMap = ValueMap::default();
            for (key, val) in map.iter() {
                let coerced_key = if let Some(constraint) = &key_constraint {
                    // The hash was built by a key-type-blind path that
                    // stringified the keys, recording the key objects in
                    // `original_keys`. Check the constraint against the real
                    // key object when recorded (so `my %h{Int} = "42" => 1`
                    // fails like raku); a key with no recorded object is a
                    // genuine `Str` key.
                    let target_type =
                        coercion_target(constraint).unwrap_or_else(|| constraint.clone());
                    let key_as_typed_value = saved_original_keys
                        .as_ref()
                        .and_then(|orig| orig.get(key))
                        .cloned()
                        .unwrap_or_else(|| Value::str(key.to_string()));
                    if !loan_env!(
                        self,
                        declared_type_matches(&target_type, &key_as_typed_value)
                    ) {
                        return Err(self.typecheck_binding_parameter_failure(
                            "key",
                            constraint,
                            &key_as_typed_value,
                        ));
                    }
                    if track_typed_keys {
                        obj_original_keys.insert(key.clone(), key_as_typed_value);
                    }
                    key.clone()
                } else {
                    key.clone()
                };
                let coerced_val = if let Some(constraint) = &value_constraint {
                    if val.is_nil() {
                        if let Some(default) = self.var_default(var_name) {
                            default.clone()
                        } else if explicit_initializer && self.constraint_refuses_nil(constraint) {
                            return Err(self.type_check_element_failure(var_name, constraint, val));
                        } else {
                            val.clone()
                        }
                    } else {
                        let target_type =
                            coercion_target(constraint).unwrap_or_else(|| constraint.clone());
                        let coerced = if self.declared_type_accepts(&target_type, val)? {
                            val.clone()
                        } else if coercion_target(constraint).is_some()
                            && !crate::runtime::types::is_failure_value(val)
                            && !self.declared_type_accepts(constraint, val)?
                        {
                            return Err(self.type_check_element_failure(var_name, constraint, val));
                        } else {
                            loan_env!(
                                self,
                                try_coerce_value_for_constraint(constraint, val.clone())
                            )?
                        };
                        // The Failure of a conversion is stored.
                        if !(coercion_target(constraint).is_some()
                            && crate::runtime::types::is_failure_value(&coerced))
                            && !self.declared_type_accepts(&target_type, &coerced)?
                        {
                            return Err(self.type_check_element_failure(var_name, constraint, val));
                        }
                        if subset_converts {
                            self.coerced_element(constraint, coerced)?
                        } else {
                            coerced
                        }
                    }
                } else {
                    val.clone()
                };
                coerced_map.insert(coerced_key, coerced_val);
            }
            let mut result = Value::hash(coerced_map);
            // Re-embed original keys on the new (coerced) hash. Prefer the freshly
            // reconstructed typed keys (object hash with a non-Str key type);
            // otherwise fall back to any keys carried over from the source hash.
            if track_typed_keys && !obj_original_keys.is_empty() {
                result = runtime::utils::set_hash_original_keys(result, obj_original_keys);
            } else if let Some(orig) = saved_original_keys {
                result = runtime::utils::set_hash_original_keys(result, orig);
            }
            return Ok(result);
        }

        Ok(value)
    }

    /// The entries of `map` keyed by what the coercion type `key_type` makes of
    /// each key, as a plain Hash that records the key objects.
    // Cost: O(n) conversions, n = entries.
    fn converted_hash_keys(
        &mut self,
        key_type: &str,
        map: &crate::value::HashData,
    ) -> Result<Value, RuntimeError> {
        let mut pairs = Vec::with_capacity(map.len());
        for (stored, held) in map.iter() {
            let key = map
                .original_keys
                .as_ref()
                .and_then(|keys| keys.get(stored))
                .cloned()
                .unwrap_or_else(|| Value::str(stored.to_string()));
            let key = self.prepare_object_hash_key(key_type, key)?;
            pairs.push(Value::value_pair(key, held.clone()));
        }
        runtime::utils::build_hash_from_items(pairs)
    }

    /// Coerce/check the elements of a typed jagged array (`my Int @a[2;*]`,
    /// #19282): each row is checked as an array of the element type and keeps
    /// that type for later writes; the rows themselves are not elements.
    // Cost: O(E), E = elements of the rows.
    fn coerce_typed_jagged_rows(
        &mut self,
        var_name: &str,
        constraint: &str,
        value: &Value,
        shape: &[Option<usize>],
        coercion_target: &dyn Fn(&str) -> Option<String>,
        explicit_initializer: bool,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Array(rows, kind) = value.view() else {
            return Ok(value.clone());
        };
        if crate::runtime::native_types::is_native_array_element_type(constraint) {
            let type_args = Some(vec![constraint.to_string()]);
            return self.construct_jagged_array(shape, Some(value.clone()), &type_args);
        }
        let mut coerced_rows = Vec::with_capacity(rows.len());
        for row in rows.iter() {
            let row = row.deref_container();
            let coerced =
                if let Some(row_shape) = crate::value::shaped_array::jagged_array_shape(&row) {
                    self.coerce_typed_jagged_rows(
                        var_name,
                        constraint,
                        &row,
                        &row_shape,
                        coercion_target,
                        explicit_initializer,
                    )?
                } else if let ValueView::Array(items, row_kind) = row.view() {
                    let items = self.coerce_typed_array_elements(
                        var_name,
                        constraint,
                        &items,
                        row_kind,
                        coercion_target,
                        explicit_initializer,
                    )?;
                    let mut data =
                        (*Value::array_data_coerced_whole(&items_data(&row), items, true)).clone();
                    data.value_type = Some(constraint.to_string());
                    Value::array_with_kind(crate::gc::Gc::new(data), row_kind)
                } else {
                    row
                };
            coerced_rows.push(coerced);
        }
        let mut data = crate::value::ArrayData::new(coerced_rows);
        data.shape = Some(crate::value::shaped_array::encode_jagged_shape(shape).into());
        data.value_type = Some(constraint.to_string());
        Ok(Value::array_with_kind(crate::gc::Gc::new(data), kind))
    }

    /// Coerce/check elements of a typed array, recursing into shaped sub-arrays.
    pub(crate) fn coerce_typed_array_elements(
        &mut self,
        var_name: &str,
        constraint: &str,
        items: &crate::value::ArrayData,
        kind: crate::value::ArrayKind,
        coercion_target: &dyn Fn(&str) -> Option<String>,
        explicit_initializer: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let native_constraint =
            crate::runtime::native_types::is_native_array_element_type(constraint);
        // A subset of a coercion type takes the source value and stores the
        // converted one.
        let subset_converts =
            !constraint.ends_with(')') && self.types.coercion_of(constraint).is_some();
        // `my Array @a[2] = [1, 2], [3]`: the arrays in an array of one
        // dimension are its elements, not rows.
        let one_dimension = items.shape.as_ref().is_some_and(|shape| shape.len() == 1);
        let mut coerced_items = Vec::with_capacity(items.len());
        for (idx, item) in items.iter().enumerate() {
            // A lazy/infinite Range (e.g. `-Inf..0e0`, `0e0..Inf`) cannot initialize
            // a native array, regardless of which end is unbounded.
            if native_constraint && crate::builtins::methods_0arg::is_value_lazy(item) {
                return Err(RuntimeError::typed(
                    "X::Cannot::Lazy",
                    [
                        (
                            "message".to_string(),
                            Value::str(format!(
                                "Cannot initialize an array of {} with a lazy list",
                                constraint
                            )),
                        ),
                        ("action".to_string(), Value::str_from("initialize")),
                        (
                            "what".to_string(),
                            Value::str(format!("array[{constraint}]")),
                        ),
                    ]
                    .into_iter()
                    .collect(),
                ));
            }
            // A type-object hole (e.g. an `Any` gap from `@a[1] = x`) assigned to a
            // native array becomes that array's default (`0`/`0e0`/`""`).
            if native_constraint && matches!(item.view(), ValueView::Package(_)) {
                coerced_items.push(Self::native_fill_for_constraint(Some(constraint)));
                continue;
            }
            // A shaped declaration's unset cell seed (the Any type object from
            // `Array.new(:shape(...))`) re-seeds as the element type object,
            // exactly like a Nil cell: every cell of the no-initializer form,
            // and the cells a short initializer list left unset
            // (`my Int @a[3] = 1, 2`, #20966), which are still holes. A
            // user-supplied `Any` element must still fail the type check.
            if kind.is_shaped()
                && item.is_any_type_object()
                && (!explicit_initializer || items.hole_at(idx))
            {
                let base = crate::runtime::types::strip_type_smiley(constraint).0;
                coerced_items.push(Value::package(crate::symbol::Symbol::intern(base)));
                continue;
            }
            if item.is_nil() {
                if let Some(default) = self.var_default(var_name) {
                    coerced_items.push(default.clone());
                } else if explicit_initializer && self.constraint_refuses_nil(constraint) {
                    return Err(self.type_check_element_failure(var_name, constraint, item));
                } else if native_constraint {
                    // A native element type has no type object; Nil reverts to the
                    // array's numeric/string zero.
                    coerced_items.push(Self::native_fill_for_constraint(Some(constraint)));
                } else {
                    // Raku: Nil assigned to a typed container element reverts to the
                    // element type's default, i.e. the type object itself
                    // (`my Bool @a = Nil` -> Array[Bool].new(Bool)).
                    let base = crate::runtime::types::strip_type_smiley(constraint).0;
                    coerced_items.push(Value::package(crate::symbol::Symbol::intern(base)));
                }
                continue;
            }
            // For shaped arrays, sub-arrays are structural — recurse into them.
            // Assignment normalization may demote only the outer array to
            // `Array` (notably for `Z=`), while its shaped rows retain their
            // kind. Recognize either side so those rows are not type-checked as
            // scalar elements.
            if let ValueView::Array(sub_items, sub_kind) = item.view()
                && !one_dimension
                && (kind.is_shaped() || sub_kind.is_shaped())
            {
                let sub_coerced = self.coerce_typed_array_elements(
                    var_name,
                    constraint,
                    &sub_items,
                    sub_kind,
                    coercion_target,
                    explicit_initializer,
                )?;
                let sub_data = if native_constraint {
                    crate::gc::Gc::new(crate::value::ArrayData::new(sub_coerced))
                } else {
                    Value::array_data_keeping_initialized(&sub_items, sub_coerced)
                };
                let mut row = Value::array_with_kind(sub_data, sub_kind);
                if sub_items.row_view {
                    crate::value::shaped_array::mark_row_view(&mut row);
                }
                coerced_items.push(row);
                continue;
            }
            let target_type = coercion_target(constraint).unwrap_or_else(|| constraint.to_string());
            // Whether the constraint is an explicit coercion type like `Array()`.
            // A plain type constraint (e.g. `Array`) must type-check elements
            // strictly without coercing scalars into containers.
            let is_coercion = coercion_target(constraint).is_some();
            // `Int(Str)` converts a Str only.
            if is_coercion
                && !crate::runtime::types::is_failure_value(item)
                && !self.declared_type_accepts(constraint, item)?
            {
                return Err(self.type_check_element_failure(var_name, constraint, item));
            }
            let unboxed = if native_constraint {
                self.types
                    .native_value_in_object(&target_type, &item.deref_container())
            } else {
                None
            };
            let coerced = if let Some(held) = unboxed {
                held
            } else if self.declared_type_matches(&target_type, item) {
                item.clone()
            } else if target_type == "Array" {
                match item.view() {
                    ValueView::Array(items, kind) if !kind.is_real_array() => {
                        Value::array_with_kind(items.clone(), crate::value::ArrayKind::Array)
                    }
                    ValueView::Scalar(inner) => match inner.view() {
                        ValueView::Array(items, kind) if !kind.is_real_array() => {
                            Value::array_with_kind(items.clone(), crate::value::ArrayKind::Array)
                        }
                        ValueView::Array(..) => inner.clone(),
                        _ if is_coercion => loan_env!(
                            self,
                            try_coerce_value_for_constraint("Array()", item.clone())
                        )?,
                        _ => item.clone(),
                    },
                    _ if is_coercion => loan_env!(
                        self,
                        try_coerce_value_for_constraint("Array()", item.clone())
                    )?,
                    _ => item.clone(),
                }
            } else if matches!(target_type.as_str(), "Array" | "List" | "Hash") && is_coercion {
                self.try_coerce_value_for_constraint(&format!("{target_type}()"), item.clone())?
            } else {
                loan_env!(
                    self,
                    try_coerce_value_for_constraint(constraint, item.clone())
                )?
            };
            // The Failure of a conversion is stored (`my Num() @a = "abc"`).
            if !(is_coercion && crate::runtime::types::is_failure_value(&coerced))
                && !self.declared_type_accepts(&target_type, &coerced)?
            {
                return Err(self.type_check_element_failure(var_name, constraint, item));
            }
            // Wrap/check native integer overflow for native typed arrays
            let coerced = Self::wrap_native_int_by_constraint(&target_type, coerced)?;
            coerced_items.push(if subset_converts {
                self.coerced_element(constraint, coerced)?
            } else if is_coercion {
                // The conversion's list or hash is one item in its element.
                coerced.itemize_for_element_store()
            } else {
                coerced
            });
        }
        Ok(coerced_items)
    }

    /// Resolve a GenericRange with WhateverCode endpoints into a concrete range
    /// by evaluating the lambda endpoints against the given array length.
    pub(crate) fn resolve_generic_range_for_assign(
        &mut self,
        idx: &Value,
        array_len: usize,
    ) -> Option<Value> {
        if let ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } = idx.view()
        {
            let len = array_len as i64;
            let mut endpoint = |val: &Value| match val.view() {
                ValueView::Sub(data) => self.call_subscript_code(&data, len),
                _ => val.clone(),
            };
            let (start, end) = (endpoint(start), endpoint(end));
            let (s, e) = match (start.view(), end.view()) {
                (ValueView::Int(s), ValueView::Int(e)) => (s, e),
                _ => {
                    let number = |v: &Value| match v.view() {
                        ValueView::Whatever => f64::INFINITY,
                        _ => crate::runtime::utils::to_float_value(v).unwrap_or(0.0),
                    };
                    let (from, to) = (number(&start), number(&end));
                    // `1.2..2.5` counts 1.2, 2.2: each element names the
                    // position its `Int` does, and an end that no element
                    // reaches is no position.
                    let steps = (to - from).floor();
                    let first = from as i64;
                    // An unbounded range stops where the array does.
                    let last = if to == f64::INFINITY {
                        len - 1
                    } else {
                        first.saturating_add(steps as i64)
                    };
                    let reaches_end = to != f64::INFINITY && steps == to - from;
                    (
                        first,
                        last.saturating_add((excl_end && !reaches_end) as i64),
                    )
                }
            };
            let resolved = if excl_start && excl_end {
                Value::range_excl_both(s, e)
            } else if excl_start {
                Value::range_excl_start(s, e)
            } else if excl_end {
                Value::range_excl(s, e)
            } else {
                Value::range(s, e)
            };
            Some(resolved)
        } else {
            None
        }
    }

    pub(super) fn exec_string_concat_plain(
        &mut self,
        n: u32,
        part_names: &[Option<crate::symbol::Symbol>],
    ) -> Result<(), RuntimeError> {
        let n = n as usize;
        // `"$s"` with a plain Str is the Str itself: share it (O(1), as in
        // Rakudo) instead of copying it into a fresh buffer.
        if n == 1
            && let Some(top) = self.stack.last()
            && top.is_str_value()
        {
            return Ok(());
        }
        // A lone raw `VMArray` / `VMHash` piece asks for `.Stringy`, which a
        // BOOT collection lacks (#12689). With neighbouring text Rakudo joins
        // through `~`, which accepts it, so only this shape is refused.
        // TODO: `"a$raw"` also dies in Rakudo, but a block part (`"a{$raw}"`)
        // does not and both reach this op as one piece.
        if n == 1
            && let Some(top) = self.stack.last()
            && top.is_vm_collection()
            && let Some(name) = top.vm_boot_type_name()
        {
            return Err(crate::runtime::did_you_mean::method_not_found(
                "Stringy", name,
            ));
        }
        let start = self.stack.len() - n;
        // Every piece a plain `Str` or `Int` (`"key-$i"`): join them where they
        // sit on the stack. The general loop below takes the same fast path
        // per piece; this only skips draining them into a vector first.
        if let Some(joined) =
            crate::builtins::str_prim::Joiner::join_plain_pieces(&mut self.stack[start..])
        {
            self.stack.truncate(start);
            self.stack.push(joined);
            return Ok(());
        }
        if self.stack[start..].iter().any(Value::is_junction_value) {
            return self.string_concat_threading_junctions(start);
        }
        let values: Vec<Value> = self.stack.drain(start..).collect();
        // Slice F: a user `.Str`/`.Stringy` method run during interpolation can
        // mutate a captured-outer caller lexical (`my $c; method Str {$c++; ...}`);
        // this op has no surrounding CallMethod op to drain the writeback, so
        // capture the caller frame's code and reconcile after the loop (see
        // coerce_numeric_bridge_value / exec_say_op).
        let caller_code = self.current_code;
        let mut result = crate::builtins::str_prim::Joiner::new();
        // A user `Str`/`Stringy` answer is unboxed to a native string; an answer
        // that is a plain object dies, except as a lone piece (`"$f"`), where
        // the interpolation is the object itself, as in rakudo (#15117).
        macro_rules! push_user_answer {
            ($self:ident, $result:ident, $answer:expr, $n:expr, $caller:expr) => {{
                let answer = $answer;
                match crate::runtime::unbox_str_answer(&answer) {
                    Ok(text) => $result.push_str(&text),
                    Err(_) if $n == 1 => {
                        $self.reconcile_caller_after_internal_dispatch($caller);
                        $self.stack.push(answer);
                        return Ok(());
                    }
                    Err(e) => return Err(e),
                }
            }};
        }

        for (part_index, v) in values.into_iter().enumerate() {
            // A plain `Str` or `Int` piece (`"key-$_"`): none of the checks
            // below applies to one -- it is not a Proxy, container, Seq,
            // Failure, Rational, Nil, Regex, Buf, mixin, Instance, type object
            // or list -- so it goes straight to the joiner. A role-mixed or
            // subclassed value has its own representation and does not match.
            if v.is_str_value() {
                result.push_value(&v);
                continue;
            }
            if let Some(i) = v.as_int() {
                result.push_int(i);
                continue;
            }
            // Interpolation is a READ, so a `Proxy` FETCHes here exactly as it
            // does for `~` (`coerce_stringy_operand`) and `say`. Top-level
            // only; a `Proxy` nested in an interpolated container is
            // `todo/tickets/list-element-proxy-not-rendered-through-fetch.md`.
            let v = if v.is_proxy_value() {
                self.auto_fetch_proxy(&v)?
            } else {
                v
            };
            let v = self.fetch_nested_proxies_for_str(v)?;
            // A container is transparent to interpolation: `"{ $x }"` renders
            // what it holds. Without this the user-`Str` dispatch below never
            // saw the `Instance` inside a `ContainerRef` and rendered the pure
            // `TypeName()` placeholder, exactly as prefix `~` and `say` did.
            // Tag-probed like the `Proxy` fetch above: an unconditional
            // `deref_container` would `view()` every interpolated lazy Match.
            let v = if v.is_container_ref() {
                v.deref_container()
            } else {
                v
            };
            // An Array or a Hash is rendered from a copy, as `~` does it: other
            // threads may restructure it (ADR-0068).
            let v = crate::value::container_tree::rendered_copy(&v, false).unwrap_or(v);
            // A Range with a `Real`-object endpoint renders its elements.
            let v = self.object_endpoint_range_for_str(v)?;
            // Interpolating a not-yet-run `.map`/`.grep` Seq must run its
            // callback: the renderer below is pure and would see ADR-0034's
            // empty seed, so `"X{ @a.map({...}) }Y"` rendered `XY`. Same
            // guard `exec_str_coerce_op`/`coerce_stringy_operand`/`say`
            // already carry (docs/adr/0058 §8.2) — this is the one string
            // path that had no surrounding coercion op to hang it on.
            self.reify_map_grep_seq(&v)?;
            // Any other unpulled source (`Seq.new($iterator)`) too (#21576).
            let v = self.reify_unpulled_seq_for_str(v)?;
            // A user `^find_method` answers `.Stringy` (`find_method_intercept`).
            if let Some(r) = self.user_find_method_stringify(&v, "Stringy") {
                result.push_str(&r?.to_string_value());
                continue;
            }
            // Interpolating an unhandled Failure into a string throws its underlying
            // exception (Raku: a Failure is an "unthrown exception" that explodes on
            // use as a value). Mirrors the prefix:<~> stringify path; without this,
            // `"$f"` would silently render "Failure()" and hide real errors.
            if let Some(err) = self.failure_to_runtime_error_if_unhandled(&v) {
                return Err(err);
            }
            // Likewise a zero-denominator Rational: `"{1/0}"` dies like
            // `(1/0).Str` instead of rendering `Inf` (GH #9621).
            crate::runtime::utils::check_str_coercion_zero_denominator(&v)?;
            // Interpolating Nil (`"{Nil}"`, `"$x"` with $x holding Nil) stringifies
            // via `.Str`: warns ("Use of Nil in string context") and resumes with
            // the empty string, matching Rakudo.
            if v.is_nil() {
                let resumed = self.raise_resumable_warning(
                    "Use of Nil in string context",
                    Value::str(String::new()),
                )?;
                result.push_str(&resumed.to_string_value());
                continue;
            }
            // Interpolating a `Regex` warns and contributes NOTHING, rather
            // than its source text -- see `regex_str_coercion`.
            // A `Sub` warns the same way and contributes its name (`code_str`).
            if let Some(coerced) = self.code_str(&v) {
                result.push_str(&coerced?.to_string_value());
                continue;
            }
            // Buf/Blob instances with element storage stringify as `~` does
            // (`concat_operand_stringy`: a utf8 decodes, any other Blob dies
            // with X::Buf::AsStr naming `Stringy`). Blob *type objects* have
            // no storage (e.g. `$*DISTRO.signature`) and stringify to "".
            if let ValueView::Instance { attributes, .. } = v.view()
                && Self::is_buf_value(&v)
                && crate::value::value_buf::has_buf_elems(&attributes)
            {
                let str_result = crate::vm::vm_coerce_concat_ops::concat_operand_stringy(v)?;
                result.push_str(&str_result.to_string_value());
                continue;
            }
            // A role-mixed type object (`"$t"` with `$t = Int but R`) warns
            // naming its composed type and contributes "", as a bare type
            // object does below (#20654).
            if let Some(type_name) = self.mixed_type_object_str_warn_name(&v) {
                let part_name = part_names
                    .get(part_index)
                    .copied()
                    .flatten()
                    .and_then(|name| self.named_operand_container(name));
                let resumed = self.warn_type_object_string_context_named(
                    &type_name,
                    part_name.as_deref(),
                    false,
                )?;
                result.push_str(&resumed.to_string_value());
                continue;
            }
            // A role-mixed value is not an `Instance` view, so the arm below
            // never saw it and `"$r"` rendered the base value instead of the
            // composition's `Str` (see `mixin_user_stringifier`).
            // A mixin over a `Str` interpolates as `.Stringy`: the role's own
            // `Stringy` if it declares one, else its payload -- never its `Str`.
            if let Some(payload) = crate::runtime::str_mixin_payload(&v) {
                match self.dispatch_mixin_method_call(&v, "Stringy", vec![]) {
                    Some(stringy) => result.push_str(&stringy?.to_string_value()),
                    None => result.push_value(&payload),
                }
                continue;
            }
            if let Some(mixed) = self.mixin_user_stringifier(&v) {
                result.push_str(&mixed?.to_string_value());
                continue;
            }
            // A `Str` subclass interpolates its payload (`Str.Stringy` is
            // `self`), not its own `Str` (#11026).
            if let Some(payload) = self.str_subclass_stringy_payload(&v) {
                result.push_value(&payload);
                continue;
            }
            // A native `Str` beats the inherited default `Stringy`.
            if let ValueView::Instance { class_name, .. } = v.view() {
                let cn = class_name.resolve();
                if self.is_native_method(&cn, "Str") && !self.has_user_method(&cn, "Stringy") {
                    let str_result =
                        self.try_compiled_method_or_interpret(v.clone(), "Str", Vec::new())?;
                    push_user_answer!(self, result, str_result, n, caller_code);
                    continue;
                }
                // As for prefix `~`: only a missing method falls back to the
                // default rendering; a user `Stringy`/`Str` that dies makes
                // the interpolation die.
                // A `Stringy` that is only inherited calls the class's own `Str`.
                if self.probes_stringy_before_str(&cn)
                    && (!self.has_user_method(&cn, "Str") || self.has_user_method(&cn, "Stringy"))
                {
                    match self.try_compiled_method_or_interpret(v.clone(), "Stringy", Vec::new()) {
                        Ok(str_result) => {
                            push_user_answer!(self, result, str_result, n, caller_code);
                            continue;
                        }
                        Err(e) if !e.is_method_not_found_for("Stringy") => return Err(e),
                        Err(_) => {}
                    }
                }
                match self.try_compiled_method_or_interpret(v.clone(), "Str", Vec::new()) {
                    Ok(str_result) => {
                        push_user_answer!(self, result, str_result, n, caller_code);
                        continue;
                    }
                    Err(e) if !e.is_method_not_found_for("Str") => return Err(e),
                    Err(_) => {}
                }
                result.push_str(&crate::runtime::utils::coerce_to_str(&v));
                continue;
            }
            // A type object (a `Package` value) whose class defines a user
            // `.Stringy`/`.Str` must dispatch it too: `class A { method Str {"foo"} }`
            // then `"$x"` / `"{A}"` renders "foo" (mirrors `coerce_stringy_operand`
            // used by infix `~`). Plain type objects fall through to the default
            // (empty) stringification.
            if let ValueView::Package(name) = v.view() {
                let cn = name.resolve().to_string();
                if self.has_user_method(&cn, "Stringy") {
                    let r =
                        self.try_compiled_method_or_interpret(v.clone(), "Stringy", Vec::new())?;
                    result.push_str(&r.to_string_value());
                    continue;
                }
                if self.has_user_method(&cn, "Str") {
                    let r = self.try_compiled_method_or_interpret(v.clone(), "Str", Vec::new())?;
                    result.push_str(&r.to_string_value());
                    continue;
                }
                // A bare type object interpolated into a string warns and
                // resumes with "" (Rakudo: `Use of uninitialized value $x of
                // type X in string context.`, unnamed for a block part). The loop reconciles the caller
                // writeback once after it finishes (same as the Nil arm above).
                // A part the compiler could name (`$x`, `%h{'k'}`) is named like
                // Rakudo's container descriptor does.
                let wording = part_names
                    .get(part_index)
                    .copied()
                    .flatten()
                    .and_then(|name| self.named_operand_container(name))
                    .map(|name| format!(" {name}"))
                    .unwrap_or_default();
                let msg = format!(
                    "Use of uninitialized value{wording} of type {cn} in string context.\nMethods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful."
                );
                let resumed = self.raise_resumable_warning(&msg, Value::str(String::new()))?;
                result.push_str(&resumed.to_string_value());
                continue;
            }
            // A list element that is an Instance may define its own `Str`,
            // which the pure stringifier below cannot call -- resolve those
            // first, the same way `.Str` / prefix `~` do
            // (`runtime/list_element_stringify.rs`).
            let v = self.resolve_quanthash_element_stringifiers(&v, "Str")?;
            let v = self.resolve_list_element_stringifiers(&v)?;
            result.push_value(&v);
        }
        self.reconcile_caller_after_internal_dispatch(caller_code);
        self.stack.push(result.finish());
        Ok(())
    }

    /// Increment a value, calling .succ() on Instance values with custom methods.
    // Cost: O(n), n = numeric digits or string characters for a primitive;
    // otherwise the receiver's method dispatch and succ implementation.
    pub(crate) fn increment_value_smart(&mut self, val: &Value) -> Result<Value, RuntimeError> {
        // An element made by `.item` steps from what the item holds.
        if let ValueView::Scalar(inner) = val.view() {
            return self.increment_value_smart(inner);
        }
        if let Some(number) = crate::vm::vm_value_helpers::mixed_in_number(val)
            && let Some(stepped) = crate::vm::vm_value_helpers::increment_value(&number)
        {
            return Ok(stepped);
        }
        // Route user-defined `.succ` through the Interpreter's unified compiled-first
        // dispatch (same entry point `.Str` interpolation already uses) instead
        // of a raw interpreter tree-walk — one method-dispatch path, not two.
        //
        // Native methods such as Date.succ also use this entry, without a
        // class-registry user method. Both a missing method and an exception
        // from its body propagate: Mu:D's increment candidate calls succ,
        // rather than silently retaining an object that cannot step.
        // An `Int` subclass takes `Int`'s own `postfix:<++>` candidate, as in
        // Rakudo: its payload steps, and a user `.succ` on the subclass is not
        // consulted (`builtins::native_base`).
        if let Some(payload) = crate::builtins::native_base::numeric_subclass_payload(val)
            && let Some(stepped) = crate::vm::vm_value_helpers::increment_value(&payload)
        {
            return Ok(stepped);
        }
        if matches!(val.view(), ValueView::Instance { .. })
            || self.mixin_inner_instance_has_user_method(val, "succ")
            || self.types.mixin_role_has_method(val, "succ")
        {
            return self.try_compiled_method_or_interpret(val.clone(), "succ", Vec::new());
        }
        if let Some(stepped) = crate::vm::vm_value_helpers::increment_value(val) {
            return Ok(stepped);
        }
        // The enum's own `.succ`, or that there is none.
        self.try_compiled_method_or_interpret(val.clone(), "succ", Vec::new())
    }

    /// Enforce a scalar variable's declared type/subset constraint on the result
    /// of an in-place `++`/`--`. Raku re-checks the constraint after the
    /// mutation, so `my Even $x = 2; $x++` must throw X::TypeCheck::Assignment
    /// (3 is not Even) and leave the variable untouched. Native int/num/str
    /// variables wrap instead of erroring, so they are skipped, as are
    /// container (`@`/`%`/`&`) variables whose constraint applies to elements.
    pub(crate) fn check_incdec_type_constraint(
        &mut self,
        name: &str,
        new_val: &Value,
    ) -> Result<(), RuntimeError> {
        self.check_incdec_type_constraint_for(name, None, new_val)
    }

    /// [`Self::check_incdec_type_constraint`] for a caller that already holds
    /// `name`'s interned form. The constraint lane is `Symbol`-keyed
    /// (`var_type_constraint_sym`), so the `&str` form re-hashed the name on
    /// every read-modify-write of any program that declares one typed lexical.
    pub(crate) fn check_incdec_type_constraint_for(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        new_val: &Value,
    ) -> Result<(), RuntimeError> {
        if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
            return Ok(());
        }
        let constraint = loan_env!(self, var_type_constraint_for(name, name_sym));
        self.check_incdec_type_constraint_with(name, constraint, new_val)
    }

    /// [`Self::check_incdec_type_constraint_for`] against a constraint the
    /// caller already resolved.
    // Cost: O(1) plus the type check.
    pub(crate) fn check_incdec_type_constraint_with(
        &mut self,
        name: &str,
        constraint: Option<String>,
        new_val: &Value,
    ) -> Result<(), RuntimeError> {
        if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
            return Ok(());
        }
        if let Some(constraint) = constraint {
            if crate::runtime::native_types::is_native_int_type(&constraint)
                || matches!(constraint.as_str(), "num" | "num32" | "num64" | "str")
            {
                return Ok(());
            }
            if !new_val.is_nil() && !self.declared_type_accepts(&constraint, new_val)? {
                let display = if name.starts_with('$') {
                    name.to_string()
                } else {
                    format!("${}", name)
                };
                return Err(self.type_check_assignment_failure(&display, &constraint, new_val));
            }
            self.check_step_converts(&constraint, new_val)?;
        }
        Ok(())
    }

    /// Refuse a step out of the subset that a coercion type converts to: `Even()`
    /// accepts any value it can convert, and `5` is one it cannot. A step keeps
    /// the type of its operand, so nothing else is left to convert.
    // Cost: O(1), plus the subset's `where` for a coercion to a subset.
    fn check_step_converts(
        &mut self,
        constraint: &str,
        new_val: &Value,
    ) -> Result<(), RuntimeError> {
        if new_val.is_nil() {
            return Ok(());
        }
        let Some(coercion) = self.types.coercion_of(constraint) else {
            return Ok(());
        };
        // A value of the very type converted to stays as it is.
        let converts_to = coercion.split('(').next().unwrap_or_default();
        if converts_to != crate::value::type_name::value_type_name(new_val)
            || self.types.is_subset_type_name(converts_to)
        {
            loan_env!(
                self,
                try_coerce_value_for_constraint(constraint, new_val.clone())
            )?;
        }
        Ok(())
    }

    /// Atomically read-modify-write a shared `ContainerRef` scalar cell for an
    /// in-place `++`/`--`, holding the cell lock across the whole RMW so that
    /// concurrent `start { $shared++ }` blocks (Track C: shared lexical cells)
    /// don't lose updates the way a separate lock-read / lock-write would.
    /// `increment` selects `++` vs `--`; `post` selects which value to push
    /// (post-inc/dec pushes the old value, pre-inc/dec the new one).
    /// Returns `true` if it handled the op atomically. Values needing method
    /// dispatch or nested-container dereference return `false` for the smart
    /// path; that path must run outside the cell lock.
    pub(super) fn atomic_container_incdec(
        &mut self,
        arc: &crate::gc::Gc<crate::value::ContainerCell>,
        name: &str,
        name_sym: Symbol,
        increment: bool,
        post: bool,
    ) -> Result<bool, RuntimeError> {
        // The cell's own `of`-type answers for it when it has one; the
        // variable's declared type (by name) is consulted only for a cell that
        // carries none, so the common typed capture (a `my uint $n` a closure
        // steps) pays one cell-metadata read, not an env walk as well.
        let cell_constraint = crate::value::lookup_container_constraint(arc);
        // The declared type is looked up BEFORE the cell lock is taken,
        // because the lookup walks the env and compares bindings through
        // their cells, which would lock this same non-reentrant cell again:
        // `$pos++` on an `is rw` parameter whose cell the env also holds
        // deadlocked on itself (#15397). The constraint does not depend on the
        // cell's value, so the read-modify-write below stays one critical
        // section.
        let env_constraint = if cell_constraint.is_none() {
            loan_env!(self, var_type_constraint_for(name, Some(name_sym)))
                .or_else(|| self.scalar_attr_store_constraint(name, Some(name_sym)))
        } else {
            None
        };
        let mut attempt = 0;
        loop {
            let mut guard = arc.lock().unwrap();
            if matches!(
                guard.view(),
                ValueView::Instance { .. }
                | ValueView::ContainerRef(_)
                | ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Proxy { .. }
                // A `but`-mixed value may carry a user `succ`/`pred` (a boxed
                // `Pointer`): the generic step below would drop the mixin.
                | ValueView::Mixin(..)
                // The deferred token of a missing element: the step creates it.
                | ValueView::HashEntryRef { .. }
            ) {
                return Ok(false);
            }
            let old = self.normalize_incdec_source_with_type(name, guard.clone());
            let new_val = if increment {
                crate::vm::vm_value_helpers::increment_value(&old)
            } else {
                crate::vm::vm_value_helpers::decrement_value(&old)
            };
            let Some(new_val) = new_val else {
                return Ok(false);
            };
            let new_val = match cell_constraint.as_ref().or(env_constraint.as_ref()) {
                Some(constraint) => {
                    crate::vm::vm_value_helpers::wrap_native_int_arithmetic_for_constraint(
                        constraint, new_val,
                    )
                }
                None => new_val,
            };
            // A native integer type accepts every `Int` the wrap above leaves
            // (it is in the type's range by construction), as `Int` itself does:
            // the general type check has nothing to add for them.
            if let Some(constraint) = &cell_constraint
                && !matches!(constraint.as_str(), "Any" | "Mu")
                && !new_val.is_nil()
                && !(matches!(new_val.view(), ValueView::Int(_))
                    && (constraint == "Int"
                        || crate::runtime::native_types::is_native_int_type(constraint)))
            {
                // The `where` of a subset can read this variable, so the check runs
                // outside the lock, and the step starts over when another thread
                // changed the value in between.
                let current = guard.clone();
                drop(guard);
                if !self.declared_type_accepts(constraint, &new_val)? {
                    return Err(self.typecheck_assignment_failure(constraint, &new_val, None));
                }
                self.check_step_converts(constraint, &new_val)?;
                if finish_update(&self.threads, arc, (&current, &new_val), attempt).is_err() {
                    attempt += 1;
                    continue;
                }
            } else {
                *guard = new_val.clone();
                drop(guard);
            }
            self.stack.push(if post { old } else { new_val });
            return Ok(true);
        }
    }

    /// Decrement a value, calling .pred() on Instance values with custom methods.
    // Cost: O(n), n = numeric digits or string characters for a primitive;
    // otherwise the receiver's method dispatch and pred implementation.
    pub(crate) fn decrement_value_smart(&mut self, val: &Value) -> Result<Value, RuntimeError> {
        // An element made by `.item` steps from what the item holds.
        if let ValueView::Scalar(inner) = val.view() {
            return self.decrement_value_smart(inner);
        }
        if let Some(number) = crate::vm::vm_value_helpers::mixed_in_number(val)
            && let Some(stepped) = crate::vm::vm_value_helpers::decrement_value(&number)
        {
            return Ok(stepped);
        }
        // Route user-defined `.pred` through the Interpreter's unified compiled-first
        // dispatch; missing methods and body exceptions both propagate.
        // An `Int` subclass takes `Int`'s own `postfix:<-->` candidate, as in
        // Rakudo: its payload steps, and a user `.pred` on the subclass is not
        // consulted (`builtins::native_base`).
        if let Some(payload) = crate::builtins::native_base::numeric_subclass_payload(val)
            && let Some(stepped) = crate::vm::vm_value_helpers::decrement_value(&payload)
        {
            return Ok(stepped);
        }
        if matches!(val.view(), ValueView::Instance { .. })
            || self.mixin_inner_instance_has_user_method(val, "pred")
            || self.types.mixin_role_has_method(val, "pred")
        {
            return self.try_compiled_method_or_interpret(val.clone(), "pred", Vec::new());
        }
        if let Some(stepped) = crate::vm::vm_value_helpers::decrement_value(val) {
            return Ok(stepped);
        }
        // The enum's own `.pred`, or that there is none.
        self.try_compiled_method_or_interpret(val.clone(), "pred", Vec::new())
    }

    /// Propagate a scalar write along the `__mutsu_sigilless_alias::` chain from
    /// `name`: each alias target receives `val` in env and its local slot, and an
    /// attribute-twigil alias (`!x`) is additionally mirrored into self's shared
    /// cell so a sigilless attribute write (`has $x; $x = v`) reaches the cell
    /// (Phase 3 Stage 2c (ii)). Shared by the inc/dec ops; the cycle guard copes
    /// with the bidirectional `x ↔ !x` alias table.
    /// Shape a value the way a store through `target`'s own sigil would.
    ///
    /// A sigilless alias is not a container: `\c := @a` makes `c` BE `@a`, so
    /// `c = LIST` is `@a.STORE(LIST)` and `@a` stays an `Array`. Writing the
    /// raw value through the alias chain left `@a` holding a bare `List` (and a
    /// `%h` target holding a List rather than a Hash), which is what
    /// `Crane.add(@a, :path(), :value(...), :in-place)` — `add-to-positional`'s
    /// `container = $value` through a `\container` chain — produced.
    ///
    /// A `$`-sigiled or bare target keeps the value untouched.
    fn coerce_alias_target_shape(&mut self, target: &str, val: &Value) -> Value {
        crate::runtime::utils::shape_value_written_back(target, val)
    }

    /// `slot` is `name`'s compile-time local slot when the caller has one. It
    /// buys the pre-interned `__mutsu_sigilless_alias::<name>` key out of
    /// [`CompiledCode::alias_sym`] instead of re-interning it here, which is what
    /// the by-name form costs on every single read-modify-write once ANY `:=`
    /// binding in the program has armed `sigilless_alias_seen` -- including the
    /// overwhelmingly common case of a program whose one binding is an ordinary
    /// `my $x := $y` that this name has nothing to do with.
    ///
    /// `skip_callee_locals` is set by the frame-exit flush of a sigilless
    /// parameter: its chain targets are CALLER variables, so a target the
    /// routine also declares as its own lexical is left alone here (the
    /// post-merge re-apply writes the caller's).
    pub(crate) fn propagate_sigilless_alias_chain(
        &mut self,
        code: &CompiledCode,
        name: &str,
        slot: Option<usize>,
        val: &Value,
        skip_callee_locals: bool,
    ) {
        // Fast path: no sigilless-parameter alias has ever been registered, so the
        // chain is empty — skip the `format!` + env lookup entirely.
        if !self.lexicals.sigilless_alias_seen() {
            return;
        }
        let alias_key = match slot.and_then(|s| code.alias_sym(s)) {
            Some(sym) => sym,
            None => crate::runtime::sigilless_alias_key(name),
        };
        let mut alias_name = self.env().get_sym(alias_key).and_then(|v| {
            if let ValueView::Str(n) = v.view() {
                Some(n.to_string())
            } else {
                None
            }
        });
        let mut seen_aliases = std::collections::HashSet::new();
        while let Some(current_alias) = alias_name {
            if !seen_aliases.insert(current_alias.clone()) {
                break;
            }
            // A sigilless name has no container of its own, but the variable it
            // aliases does: raku gives `@a`/`%h` no Scalar, so `\c := @a; c = LIST`
            // IS `@a.STORE(LIST)` and leaves `@a` an Array, not the bare List.
            // Propagating the value verbatim left `my @a; f(@a)` (for
            // `sub f(\c) { c = ('x','y') }`) holding a List, and a `%` target
            // holding a List rather than a Hash. Coerce to the target's own
            // shape, exactly as a store through the sigiled name would.
            // The frame-exit flush names a CALLER variable. When this routine
            // declares a lexical of the same name (`sub eo(\object) { my
            // \value = ... }` called with the caller's `\value`), the write
            // would land in that unrelated binding -- here the element cell
            // `my \value` is bound to. The caller's variable is reached by
            // the post-merge re-apply instead.
            if skip_callee_locals && code.locals.contains(&current_alias) {
                self.coherence
                    .pending_rw_writeback_sources
                    .push(current_alias.clone());
                let next_key = crate::runtime::sigilless_alias_key(&current_alias);
                alias_name = self.env().get_sym(next_key).and_then(|v| {
                    if let ValueView::Str(n) = v.view() {
                        Some(n.to_string())
                    } else {
                        None
                    }
                });
                continue;
            }
            let stored = self.coerce_alias_target_shape(&current_alias, val);
            self.set_env_with_main_alias(&current_alias, stored.clone());
            self.update_local_if_exists(code, &current_alias, &stored);
            self.write_self_attr_cell(&current_alias, stored);
            // Slice F: an inc/dec through a sigilless param (`\target`) aliases a
            // caller variable; record it so the call-site drain writes the env
            // value through to the caller's local slot (without relying on the
            // reverse `sync_locals_from_env` pull).
            self.coherence
                .pending_rw_writeback_sources
                .push(current_alias.clone());
            let next_key = crate::runtime::sigilless_alias_key(&current_alias);
            alias_name = self.env().get_sym(next_key).and_then(|v| {
                if let ValueView::Str(n) = v.view() {
                    Some(n.to_string())
                } else {
                    None
                }
            });
        }
    }

    /// Store the result of a read-modify-write on a NAMED (env) scalar, mirroring
    /// the non-cell write-back tail of `exec_scalar_incdec_op`. Applies
    /// native-int wrapping and the type constraint, writes the value into env
    /// (with main-alias), the anonymous-state shadow, this code's local slot, any
    /// `:=`-bound sibling slots, the sigilless-alias chain, and — when the target
    /// is the topic `$_` — back to the topic source variable. Does NOT push to the
    /// stack; the caller decides what to leave there. Returns the (possibly
    /// native-int-wrapped) stored value. Shared by `++`/`--` and the fused
    /// compound-assignment op so their propagation is identical by construction.
    pub(super) fn store_named_scalar_rmw_result(
        &mut self,
        code: &CompiledCode,
        name: &str,
        // The interned form of `name`, when the caller has one: all three
        // read-modify-write ops reach this with a constant-pool name operand,
        // whose symbol `CompiledCode::const_sym` memoizes per chunk. The three
        // probes below (native-int wrap, type constraint, env store) are all
        // Symbol-keyed underneath, so a `None` here costs three re-hashes of the
        // same name per store.
        name_sym: Option<Symbol>,
        // §1.5: compile-time-resolved local slot for `name`, when it is a
        // current-scope local. Drives the slot mirror + `local_bind_pairs` source
        // resolution below instead of a by-name `code.locals` search (ambiguous
        // once a name occupies several slots). `None` = non-local / no baked slot.
        slot: Option<u32>,
        new_val: Value,
    ) -> Result<Value, RuntimeError> {
        // A slot the code declares answers its own type (ADR-21148).
        let held = slot.map(|s| s as usize).filter(|&idx| {
            code.declares_slot(idx)
                && code.locals.get(idx).map(String::as_str) == Some(name.trim_start_matches('$'))
        });
        let new_val = match held {
            Some(idx) => {
                let constraint = self.held_slot_scalar_type(code, idx, name);
                let new_val = crate::vm::vm_value_helpers::wrap_native_int_for_constraint(
                    constraint.as_deref(),
                    new_val,
                );
                self.check_incdec_type_constraint_with(name, constraint, &new_val)?;
                new_val
            }
            None => {
                // The type of the container the store lands in, as a plain
                // assignment by name finds it.
                let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
                let (constraint, _) = self.by_name_store_scalar_constraint(name, sym, true);
                let new_val = crate::vm::vm_value_helpers::wrap_native_int_for_constraint(
                    constraint.as_deref(),
                    new_val,
                );
                // `$v /= 2` of a `my int $v`: a fraction does not unbox.
                match constraint
                    .as_deref()
                    .filter(|constraint| {
                        !matches!(new_val.view(), ValueView::Int(_) | ValueView::BigInt(_))
                            || !crate::runtime::native_types::is_native_int_type(constraint)
                    })
                    .and_then(|constraint| self.types.native_store_value(constraint, &new_val))
                {
                    Some(stored) => stored?,
                    None => {
                        self.check_incdec_type_constraint_with(name, constraint, &new_val)?;
                        new_val
                    }
                }
            }
        };
        // A slot-only local (nothing reads it by name, `needs_env_sync`) has no
        // env entry of its own: the by-name store would write an OUTER
        // same-named variable's cell (`sub a($n is copy) { $n++ }` under a
        // captured `my $n`). Its slot, mirrored below, is the whole variable,
        // unless this frame's overlay holds its cell (`own_env_container_for_store`).
        let slot_only = slot.is_some_and(|s| {
            let s = s as usize;
            code.locals.get(s).is_some_and(|local| local == name)
                && !code.needs_env_sync.get(s).copied().unwrap_or(true)
                && self
                    .own_env_container_for_store(code, s, name, name_sym)
                    .is_none()
        }) && !name.starts_with('*')
            && !code.mirrors_all_params();
        if !slot_only {
            self.store_scalar_by_name_for(name, name_sym, &new_val);
        }
        // Track topic mutations for the rw-map writeback (`@a.map({ $_ += 1 })`).
        // A compound assign / inc-dec to `$_` lands here via the fused
        // `AtomicCompoundVar` path; the plain-assign path (`AssignExpr`) records
        // this already, so without it `+=`/`~=`/`++` mutations inside a map block
        // are silently dropped on the source array (only `*=`/`/=`, whose LHS
        // desugars through a `defined`-ternary and so skips fusion, worked).
        if name == "_" {
            self.env_mut()
                .insert("__mutsu_rw_map_topic__".to_string(), new_val.clone());
        }
        self.sync_anon_state_value(name, &new_val);
        // §1.5: mirror into the compile-time-baked slot when present (scope-correct
        // even once a name occupies several slots); fall back to the by-name
        // resolution for a non-local / no-baked-slot target.
        match slot {
            Some(s) if (s as usize) < self.locals.len() => {
                self.locals[s as usize] = new_val.clone();
            }
            _ => self.update_local_if_exists(code, name, &new_val),
        }
        // Slice F: an inc/dec (`$*foo++`) of a caller-declared dynamic variable
        // writes only `env` by name; record it so the call-site drain writes it
        // through to the caller frame's slot (mirrors the SetGlobal path).
        if name.starts_with('*') {
            self.coherence
                .pending_rw_writeback_sources
                .push(name.to_string());
            // ...and carry it back to the frame that binds the dynamic across
            // every return, as `SetGlobal` does: a caller's `$*b is rw`
            // parameter, whose writeback otherwise copies its old value over
            // the bound variable when its routine returns (#13701).
            let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
            self.record_foreign_dynamic_write(code, sym);
        }
        // Propagate via local_bind_pairs (for `:=` bindings within this scope
        // or cross-scope bindings resolved by resolve_pending_alias_binds).
        // §1.5: prefer the baked slot as the bind-pair source; fall back to the
        // by-name lookup for a non-local target.
        let source_idx = match slot {
            Some(s) => Some(s as usize),
            None => code.locals.iter().position(|n| n == name),
        };
        if let Some(source_idx) = source_idx {
            let mut env_updates = Vec::new();
            for &(src, tgt) in &self.local_bind_pairs {
                if src == source_idx {
                    self.locals[tgt] = new_val.clone();
                    env_updates.push((code.locals[tgt].clone(), new_val.clone()));
                }
            }
            // Also update env so ensure_locals_synced doesn't overwrite
            // with stale data.
            for (target_name, val) in env_updates {
                self.set_env_with_main_alias(&target_name, val);
            }
        }
        // Propagate the new value along the sigilless alias chain and into self's
        // shared cell for an attribute-twigil alias.
        self.propagate_sigilless_alias_chain(code, name, slot.map(|s| s as usize), &new_val, false);
        // Write back to source variable when the target is `$_` bound to a container.
        if name == "_"
            && let Some(ref source_var) = self.topic_state.topic_source_var
            && !source_var.starts_with('@')
            && !source_var.starts_with('%')
        {
            let sv = source_var.clone();
            self.set_env_with_main_alias(&sv, new_val.clone());
            self.update_local_if_exists(code, &sv, &new_val);
        }
        Ok(new_val)
    }
}

pub(crate) fn extract_varref_binding(raw_val: Value) -> (Value, Option<String>) {
    match raw_val.as_varref() {
        Some((name, inner, _)) => (inner.clone(), Some(name.resolve())),
        None => (raw_val, None),
    }
}

pub(crate) fn slice_indices_from_index(idx: &Value) -> Option<Vec<usize>> {
    match idx.view() {
        ValueView::Range(a, b) => {
            let start = a.max(0);
            let end = if b == i64::MAX {
                b.min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
            } else {
                b
            };
            if end < start {
                return Some(Vec::new());
            }
            Some(
                (start..=end)
                    .filter_map(|i| usize::try_from(i).ok())
                    .collect(),
            )
        }
        ValueView::RangeExcl(a, b) => {
            let start = a.max(0);
            let end_excl = if b == i64::MAX {
                b.max(0)
                    .min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
            } else {
                b.max(0)
            };
            if start >= end_excl {
                return Some(Vec::new());
            }
            Some(
                (start..end_excl)
                    .filter_map(|i| usize::try_from(i).ok())
                    .collect(),
            )
        }
        ValueView::RangeExclStart(a, b) => {
            let start = a.saturating_add(1).max(0);
            let end = if b == i64::MAX {
                b.min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
            } else {
                b
            };
            if end < start {
                return Some(Vec::new());
            }
            Some(
                (start..=end)
                    .filter_map(|i| usize::try_from(i).ok())
                    .collect(),
            )
        }
        ValueView::RangeExclBoth(a, b) => {
            let start = a.saturating_add(1).max(0);
            let end_excl = if b == i64::MAX {
                b.max(0)
                    .min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
            } else {
                b.max(0)
            };
            if start >= end_excl {
                return Some(Vec::new());
            }
            Some(
                (start..end_excl)
                    .filter_map(|i| usize::try_from(i).ok())
                    .collect(),
            )
        }
        _ => None,
    }
}

/// Create an X::OutOfRange RuntimeError for negative index assignment
pub(crate) fn make_out_of_range_error(effective_index: i64) -> RuntimeError {
    let mut attrs = ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str_from(&format!(
            "Effective index out of range. Is: {}, should be in 0..^Inf",
            effective_index
        )),
    );
    attrs.insert("got".to_string(), Value::int(effective_index));
    attrs.insert("range".to_string(), Value::str_from("0..^Inf"));
    RuntimeError::typed("X::OutOfRange", attrs)
}

/// `X::Cannot::Lazy` for initializing an `array[<constraint>]` from a lazy list.
fn native_array_lazy_init_error(constraint: &str) -> RuntimeError {
    RuntimeError::typed(
        "X::Cannot::Lazy",
        [
            (
                "message".to_string(),
                Value::str(format!(
                    "Cannot initialize an array of {} with a lazy list",
                    constraint
                )),
            ),
            ("action".to_string(), Value::str_from("initialize")),
            (
                "what".to_string(),
                Value::str(format!("array[{}]", constraint)),
            ),
        ]
        .into_iter()
        .collect(),
    )
}

/// The `ArrayData` of an array value (an empty one for anything else).
// Cost: O(n), n = elements (the clone).
fn items_data(value: &Value) -> crate::value::ArrayData {
    match value.view() {
        ValueView::Array(items, _) => (**items).clone(),
        _ => crate::value::ArrayData::new(Vec::new()),
    }
}
