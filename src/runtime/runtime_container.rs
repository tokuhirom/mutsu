use super::*;
use crate::ast::hash_type_arguments::HashTypeArguments;

impl Interpreter {
    /// Autovivify a typed array element when a mutating array method (push/append/
    /// unshift/prepend) is called on its type object, e.g. `my Array of Int @x;
    /// @x[0].push(3)`. `type_name` is the element type object name (e.g.
    /// `Array[Int]`). Returns `Some(new_array)` when `type_name` is a positional
    /// container type, `None` otherwise. The result carries type metadata so the
    /// elements stay constrained.
    pub(crate) fn autoviv_typed_array_push(
        &mut self,
        type_name: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let base = type_name.split('[').next().unwrap_or(type_name);
        if !matches!(base, "Array" | "List") {
            return Ok(None);
        }
        let inner = type_name
            .strip_prefix(base)
            .and_then(|s| s.strip_prefix('['))
            .and_then(|s| s.strip_suffix(']'))
            .map(|s| s.trim().to_string());
        let mut items = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Slip(vals) => items.extend(vals.iter().cloned()),
                _ => items.push(arg.clone()),
            }
        }
        if let Some(ref constraint) = inner
            && constraint.starts_with(char::is_uppercase)
        {
            for item in &items {
                if !self.declared_type_accepts(constraint, item)? {
                    return Err(self.type_check_element_failure("", constraint, item));
                }
            }
            items = self.coerced_elements(constraint, items)?;
        }
        let mut result = Value::real_array(items);
        if let Some(constraint) = inner {
            let info = ContainerTypeInfo {
                value_type: constraint,
                key_type: None,
                declared_type: Some(type_name.to_string()),
            };
            // Array metadata is embedded in `ArrayData`; the pointer-keyed
            // `register_container_type_metadata` path panics for arrays.
            result = self.tag_container_metadata(result, info);
        }
        Ok(Some(result))
    }

    /// Build a `ContainerTypeInfo` from a hash's embedded type metadata, or
    /// `None` when the hash carries no type metadata. This is the authoritative
    /// source of hash type metadata, replacing the old `hash_type_metadata`
    /// Arc-pointer-keyed side table: the metadata travels WITH the `HashData`
    /// through copy-on-write and rebuilds, so a freshly-built hash literal can
    /// never inherit a stale typed-hash entry via pointer reuse.
    pub(crate) fn hashdata_type_info(hd: &crate::value::HashData) -> Option<ContainerTypeInfo> {
        if !hd.has_type_meta() {
            return None;
        }
        Some(ContainerTypeInfo {
            value_type: hd.value_type.clone().unwrap_or_default(),
            key_type: hd.key_type.clone(),
            declared_type: hd.declared_type.clone(),
        })
    }



    pub(crate) fn tag_container_metadata(
        &mut self,
        mut value: Value,
        mut info: ContainerTypeInfo,
    ) -> Value {
        // A quant hash's declared type is its own parameterization
        // (`BagHash[Int]`, read by `QuantHash.keyof`), set by its constructor or
        // its `is` trait. The variable-constraint registration that follows an
        // `is BagHash[Int]` trait names no declared type and must not erase it.
        // A shaped hash's key spec (`Str;Int`, #19283) is its dimensions: the
        // hash is keyed by a `List` of them.
        if let Some(spec) = info.key_type.as_deref().filter(|k| k.contains(';'))
            && let Some(declared) = crate::value::shaped_hash::declared_type_for(
                if info.value_type.is_empty() { "Any" } else { &info.value_type },
                spec,
            )
        {
            info.declared_type = Some(declared);
            info.key_type = Some("List".to_string());
        }
        if info.declared_type.is_none() {
            info.declared_type = match value.view() {
                ValueView::Set(data, _) => data.declared_type.clone(),
                ValueView::Bag(data, _) => data.declared_type.clone(),
                ValueView::Mix(data, _) => data.declared_type.clone(),
                _ => None,
            };
        }
        // Skip the copy-on-write clone when the metadata is already present.
        // `Arc::make_mut` on a shared container clones the backing data, which
        // changes the container's identity (`.WHICH` is pointer-based) — so a
        // no-op re-tag of e.g. `$map.Map` would otherwise break
        // `$map.Map === $map`.
        macro_rules! embed_type_info {
            ($arc:ident) => {{
                let new_vt = (!info.value_type.is_empty()).then(|| info.value_type.clone());
                if $arc.value_type != new_vt
                    || $arc.key_type != info.key_type
                    || !same_declared_type(
                        $arc.declared_type.as_deref(),
                        info.declared_type.as_deref(),
                        new_vt.as_deref(),
                        info.key_type.as_deref(),
                    )
                {
                    let data = crate::gc::ContainerMakeMut::container_make_mut($arc);
                    data.value_type = new_vt;
                    data.key_type = info.key_type.clone();
                    data.declared_type = info.declared_type.clone();
                }
            }};
        }
        if value
            .with_array_mut(|arc, kind| {
                embed_type_info!(arc);
                // A multidimensional SHAPED array's rows are arrays in their
                // own right, and each one needs the element type too:
                // `ArrayData::hole_at` recognises an unwritten typed slot as a
                // gap by comparing the stored type object's name against the
                // array's OWN `value_type`, so a row without it reports every
                // untouched `Int` cell as existing. `my Int @a[2;2];
                // @a[0;0] = 1; say @a[0;1]:exists` answered True where raku
                // says False -- while the 1D form and the untyped 2D form were
                // both already right, because only the top-level array is
                // tagged here.
                if kind.is_shaped()
                    && shaped_rows_need_value_type(arc)
                    && let Some(vt) = arc.value_type.clone()
                {
                    let data = crate::gc::ContainerMakeMut::container_make_mut(arc);
                    tag_shaped_rows_value_type(data, &vt);
                }
            })
            .is_some()
        {
            return value;
        }
        if value
            .with_hash_mut(|arc| {
                embed_type_info!(arc);
                // An object hash (`my %h{Any}` / `:{...}`) keys by the `.WHICH`
                // of the key *object*. The list→hash coercion that built the
                // value is key-type-blind and stringified the keys (recording
                // the key objects in `original_keys`), so enforce the keying
                // invariant here — the chokepoint every declared-constraint
                // assignment and `SetVarType` tagging flows through.
                if info.key_type.is_some() {
                    crate::runtime::utils::ensure_object_hash_which_keys(arc);
                }
            })
            .is_some()
        {
            return value;
        }
        if value
            .with_set_mut(|arc, _m| embed_type_info!(arc))
            .is_some()
        {
            return value;
        }
        if value
            .with_bag_mut(|arc, _m| embed_type_info!(arc))
            .is_some()
        {
            return value;
        }
        if value
            .with_mix_mut(|arc, _m| embed_type_info!(arc))
            .is_some()
        {
            return value;
        }
        let mixin_parts = match value.view() {
            ValueView::Mixin(inner, m)
                if matches!(
                    inner.as_ref().view(),
                    ValueView::Array(..)
                        | ValueView::Hash(_)
                        | ValueView::Set(..)
                        | ValueView::Bag(..)
                        | ValueView::Mix(..)
                ) =>
            {
                Some((Arc::clone(inner), m.clone()))
            }
            _ => None,
        };
        if let Some((inner, m)) = mixin_parts {
            let tagged = self.tag_container_metadata((*inner).clone(), info);
            return Value::mixin_parts(Arc::new(tagged), m);
        }
        self.register_container_type_metadata(&value, info);
        value
    }

    pub(crate) fn register_container_type_metadata(
        &mut self,
        value: &Value,
        info: ContainerTypeInfo,
    ) {
        match value.view() {
            ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..) => {
                // Array/Hash/Set/Bag/Mix type metadata is embedded in the backing
                // data struct — see `tag_container_metadata`. Reaching here
                // means such a value flowed through the by-reference register
                // path, which cannot embed (it has no owning slot to write
                // back). Such sites are migrated to `tag_container_metadata`;
                // this arm is intentionally a no-op.
                debug_assert!(
                    false,
                    "register_container_type_metadata called on a {}; use tag_container_metadata",
                    crate::value::what_type_name(value)
                );
            }
            ValueView::Instance { id, .. } => {
                let mut guard = self.types.instance_type_metadata.write().unwrap();
                Arc::make_mut(&mut guard).insert(id, info);
            }
            ValueView::Mixin(inner, _) => self.register_container_type_metadata(inner, info),
            _ => {}
        }
    }

    /// Re-attach previously-captured container type metadata to whatever array
    /// is now bound to `key`. In-place array mutators (pop/shift/splice/append/
    /// prepend/unshift) call `Arc::make_mut`, which reallocates the backing
    /// buffer whenever the Arc is shared (e.g. the method receiver still holds a
    /// clone). The fresh heap pointer has no entry in the pointer-keyed
    /// `array_type_metadata` map, which silently demotes a typed `array[int]` /
    /// `Array[Int]` to a plain `Array`. Re-registering the saved metadata under
    /// the new pointer preserves the declared type across the mutation. No-op
    /// when the array was untyped (`saved` is `None`).
    pub(crate) fn reattach_array_type_metadata(
        &mut self,
        key: &str,
        saved: &Option<ContainerTypeInfo>,
    ) {
        if let Some(info) = saved
            && let Some(arr) = self.env.get(key).cloned()
            && matches!(arr.view(), ValueView::Array(..))
        {
            let tagged = self.tag_container_metadata(arr, info.clone());
            self.env.insert(key.to_string(), tagged);
        }
    }

    /// Clear a hash's embedded type metadata, returning the rebuilt value.
    /// Callers must store the returned value back into its slot.
    pub(crate) fn clear_hash_type_metadata(mut value: Value) -> Value {
        if value
            .with_hash_mut(|arc| {
                if arc.has_type_meta() {
                    crate::gc::Gc::make_mut(arc).clear_type_meta();
                }
            })
            .is_some()
        {
            return value;
        }
        if value
            .with_array_mut(|arc, _kind| {
                if arc.has_type_meta() {
                    let data = crate::gc::Gc::make_mut(arc);
                    data.value_type = None;
                    data.key_type = None;
                    data.declared_type = None;
                }
            })
            .is_some()
        {
            return value;
        }
        value
    }



    // Object-hash original keys are embedded in `HashData.original_keys`
    // (see `runtime::utils::set_hash_original_keys` / `hash_original_keys_snapshot`),
    // so the `hash_object_keys` side table and its pointer-migration helpers are
    // gone — the map now travels with the hash across copy-on-write.

    /// Check if a hash is an object hash (has a key_type constraint).
    pub(crate) fn is_object_hash(&self, hash: &Value) -> bool {
        self.hash_key_type(hash).is_some()
    }

    /// Get the key type constraint for an object hash, if any.
    pub(crate) fn hash_key_type(&self, hash: &Value) -> Option<String> {
        if let ValueView::Hash(arc) = hash.view() {
            return arc.key_type.clone();
        }
        None
    }

    pub(crate) fn register_var_container_type_metadata(
        &mut self,
        name: &str,
        info: &ContainerTypeInfo,
    ) {
        if let Some(value) = self.env.get(name).cloned() {
            // Hashes embed metadata in `HashData`, so the tagged value must be
            // stored back; non-hash containers use the Arc-pointer side tables
            // and `tag_container_metadata` returns the same Arc (re-insert is a
            // no-op for them).
            let tagged = self.tag_container_metadata(value, info.clone());
            self.env.insert(name.to_string(), tagged);
        }
    }

    pub(crate) fn parse_container_constraint(name: &str, raw: &str) -> ContainerTypeInfo {
        Self::container_constraint_parts(name, raw).into_owned()
    }

    /// [`Self::parse_container_constraint`] without the copies: the value and
    /// key types are slices of `raw`, because that is all any of them ever
    /// were — `split_once`/`strip_suffix`/`trim` only ever narrow the input.
    ///
    /// Every type-constraint registration runs this, and all three of them
    /// (the typed-declaration op, the routine-scoped writer, the parameter
    /// binder) do nothing with the result but read it and hand it to
    /// [`crate::runtime::constraint_meta::constraint_meta_value_str`]. Owning
    /// the two slices to do that cost a `malloc`/`free` pair per execution of
    /// a typed declaration and per typed parameter bind — 92,370 of the
    /// 1.45 M heap allocations a 200-record `JSON::Fast` decode makes (#8898).
    ///
    /// `declared_type` stays owned: unlike the other two it is a genuinely new
    /// spelling (`Hash[V,K]` / `array[int]`) that is nowhere in `raw`, and it
    /// is built only for the two container shapes that have one — never on the
    /// scalar path this exists for.
    pub(crate) fn container_constraint_parts<'a>(
        name: &str,
        raw: &'a str,
    ) -> ContainerConstraintParts<'a> {
        let raw = raw.trim();
        // Note: For %-sigil variables, Hash[X] means "elements are Hash[X]",
        // NOT "elements are X". We do NOT unwrap Hash[...] here.
        // The only special case for % is the `TypeName{KeyType}` syntax
        // (e.g. `my Int %h{Str}`) which specifies both value and key types.
        if name.starts_with('%')
            && let Some((value_type, key_part)) = raw.split_once('{')
            && let Some(key_type) = key_part.strip_suffix('}')
        {
            let value_type = value_type.trim();
            // A key type per dimension (`my %h{Str;Int}`) makes a shaped hash
            // (#19283): the key spec travels whole, and `tag_container_metadata`
            // turns it into the hash's `List` key type and `Hash[V,(K1,K2)]`
            // declared type.
            if crate::value::shaped_hash::declared_type_for(value_type, key_type).is_some() {
                return ContainerConstraintParts {
                    value_type,
                    key_type: Some(key_type.trim()),
                    declared_type: None,
                };
            }
            let key_type = crate::runtime::types::first_key_dimension(key_type);
            return ContainerConstraintParts {
                value_type,
                key_type: Some(key_type),
                declared_type: Some(format!("Hash[{value_type},{key_type}]")),
            };
        }
        // Note: For @-sigil variables, Array[X] means "elements are Array[X]",
        // NOT "elements are X". We do NOT unwrap Array[...] here.
        // `my Int @a` has raw="Int" and `my Array[Int] @a` has raw="Array[Int]".
        ContainerConstraintParts {
            value_type: raw,
            key_type: None,
            declared_type: if name.starts_with('@')
                && crate::runtime::native_types::is_native_array_element_type(raw)
            {
                Some(format!("array[{raw}]"))
            } else {
                None
            },
        }
    }

    /// Element type constraint for a container variable, preferring the
    /// metadata embedded in the value itself over the name-keyed lane. The
    /// embedded metadata travels with the value through frame save/restore, so
    /// it stays correct when a recursive call re-binds a same-named variable to
    /// a differently-typed container (`my @ret := Array[T].new` in a recursive
    /// sub), and it is the only source that can answer for a differently-named
    /// bound alias (ADR-0042 §3).
    pub(crate) fn element_constraint_for(&self, var_name: &str, value: &Value) -> Option<String> {
        if let Some(info) = self.types.container_type_metadata(value) {
            if info.value_type.is_empty() {
                return None;
            }
            return Some(info.value_type);
        }
        self.var_type_constraint(var_name)
    }

    /// Check that all values satisfy the element type constraint for a
    /// container variable (e.g. `my Int @a`). Returns Ok(()) if no constraint
    /// exists or all values pass; returns a type-check error otherwise.
    /// `target` is the variable's current value: its embedded metadata takes
    /// priority over the name-keyed constraint (see `element_constraint_for`).
    pub(crate) fn check_container_element_types(
        &mut self,
        var_name: &str,
        target: &Value,
        values: &[Value],
    ) -> Result<(), RuntimeError> {
        if let Some(constraint) = self.element_constraint_for(var_name, target) {
            for val in values {
                if !val.is_nil() && !self.declared_type_accepts(&constraint, val)? {
                    return Err(self.type_check_element_failure(var_name, &constraint, val));
                }
            }
        }
        Ok(())
    }

    /// Check element type constraints using container metadata (for typed arrays
    /// obtained from instance attributes or other non-variable sources).
    pub(crate) fn check_array_value_element_types(
        &mut self,
        target: &Value,
        values: &[Value],
    ) -> Result<(), RuntimeError> {
        self.check_named_array_element_types(target, values, "$")
    }

    /// [`Self::check_array_value_element_types`] for the array held by the
    /// variable `name`, which a failure names.
    // Cost: O(k) type checks, k = values.
    pub(crate) fn check_named_array_element_types(
        &mut self,
        target: &Value,
        values: &[Value],
        name: &str,
    ) -> Result<(), RuntimeError> {
        if let Some(info) = self.types.container_type_metadata(target) {
            let constraint = &info.value_type;
            if !constraint.is_empty() && constraint != "Mu" && constraint != "Any" {
                for val in values {
                    if !val.is_nil() && !self.declared_type_accepts(constraint, val)? {
                        return Err(self.type_check_element_failure(name, constraint, val));
                    }
                }
            }
        }
        Ok(())
    }

    /// `Err` for the first value of the hash `stored` that `value_type`, the
    /// declared value type of the attribute `%!attr`, does not take.
    // Cost: O(1) for `Mu`/`Any` or no hash; else O(n) type checks, n = values.
    pub(crate) fn check_hash_attr_values(
        &mut self,
        attr: &str,
        value_type: &str,
        stored: &Value,
    ) -> Result<(), RuntimeError> {
        if matches!(value_type, "Mu" | "Any") {
            return Ok(());
        }
        let ValueView::Hash(map) = stored.view() else {
            return Ok(());
        };
        for value in map.values() {
            let value = value.deref_container();
            if !value.is_nil() && !self.declared_type_accepts(value_type, &value)? {
                return Err(self.type_check_element_failure(
                    &format!("%!{attr}"),
                    value_type,
                    &value,
                ));
            }
        }
        Ok(())
    }

    /// Finalize a typed `@`/`%` constructor attribute (`has Int @.nums` /
    /// `has Int %.map`): type-check each element against the declared element
    /// type (matching the variable path `my Int @a`, and raku's "Type check
    /// failed for an element of @!nums") and tag the container with element-type
    /// metadata so `.of` / `.WHAT` / `~~ Array[Int]` reflect the declared type.
    ///
    /// `value` must be the exact `Value` (Array/Hash) that will be stored in the
    /// instance: the metadata is keyed by the backing `Arc`'s pointer, so it has
    /// to be registered against the Arc that survives into `make_instance`.
    ///
    /// `owner` is the class that declares the attribute (`attr_name`, its
    /// bare name), when the caller knows it: the element check then reads the
    /// element type its declaring scope recorded, not the scope of the code
    /// that called `.new` (ADR-21102 Amendment 1).
    pub(crate) fn finalize_typed_container_attr(
        &mut self,
        owner: Option<crate::symbol::Symbol>,
        attr_name: &str,
        sigil: char,
        elem_type: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // The conversion builds a new container for the one the program gave.
        let vivified = value.is_vivified();
        let value = self.typed_container_attr(owner, attr_name, sigil, elem_type, value)?;
        if vivified {
            value.note_vivified();
        }
        Ok(value)
    }

    // Cost: O(e), e = elements.
    fn typed_container_attr(
        &mut self,
        owner: Option<crate::symbol::Symbol>,
        attr_name: &str,
        sigil: char,
        elem_type: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // `shaped_attr_value` has checked and typed a shaped array already.
        if let ValueView::Array(items, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped) = value.view()
            && items.value_type.as_deref() == Some(elem_type)
        {
            return Ok(value);
        }
        // The rows of a jagged array are no elements of its type.
        if let Some(shape) = crate::value::shaped_array::jagged_array_shape(&value) {
            let type_args = Some(vec![elem_type.to_string()]);
            return self.construct_jagged_array(&shape, Some(value), &type_args);
        }
        // The attribute's elements are containers: a `Proxy` among them (a
        // `do while` over a NativeCall `CArray` yields them) is FETCHed on the
        // way in, so the element type check sees what it yields.
        let value = self.fetch_proxy_container_elements(value)?;
        // An object-hash attribute (`%.a{Str:D}`) carries its declared type as
        // `ValueType{KeyType}`; the element type is the value part, and the key
        // part is tagged onto the container as the key constraint.
        // The conversion builds a new container; the `is default` value the
        // attribute's one was given stays with it.
        let default = self.container_default(&value);
        let mut value = self.converted_attr_contents(owner, attr_name, sigil, elem_type, value)?;
        if let Some(default) = default {
            value = self.tag_container_default(value, default);
        }
        let (elem_type, key_type) = crate::runtime::types::split_object_hash_constraint(elem_type);
        // Assigning an object hash to an ordinary `%` attribute stringifies
        // its keys.  A typed source hash may already store `.WHICH` keys (for
        // example `%result{Any}`); retaining that backing map while clearing
        // the destination's key constraint would expose `Str|user` instead
        // of `user`.  Rebuild the plain hash from its typed pairs before
        // applying the destination value-type metadata.
        let value = if sigil == '%' && key_type.is_none() {
            if let ValueView::Hash(map) = value.view()
                && !map.has_typed_keys()
            {
                // A plain `Str`-keyed source: the rebuild below would store
                // each value under its own key, so copy the map directly.
                let existing_default = map.default.as_deref().cloned();
                let mut copied = crate::value::ValueMap::default();
                copied.reserve(map.len());
                for (key, stored) in map.iter() {
                    copied.insert(
                        key.clone(),
                        crate::runtime::utils::hash_stored_value(
                            stored.deref_container(),
                        ),
                    );
                }
                let rebuilt = Value::hash(copied);
                match existing_default {
                    Some(default) => self.tag_container_default(rebuilt, default),
                    None => rebuilt,
                }
            } else if let ValueView::Hash(map) = value.view() {
                let existing_default = map.default.as_deref().cloned();
                let pairs = map
                    .iter()
                    .map(|(key, stored)| {
                        // Use the source key object's string value, but build
                        // an ordinary Pair with that text.  Feeding a
                        // ValuePair through the generic hash builder would
                        // re-encode an already-decoded `Str` key as its
                        // object-hash spelling (`Str|user`).
                        Value::pair(
                            map.typed_key(key).to_string_value(),
                            stored.deref_container(),
                        )
                    })
                    .collect();
                let rebuilt = crate::runtime::utils::build_hash_from_items(pairs).unwrap_or(value);
                match existing_default {
                    Some(default) => self.tag_container_default(rebuilt, default),
                    None => rebuilt,
                }
            } else {
                value
            }
        } else {
            value
        };
        if elem_type != "Mu" && elem_type != "Any" {
            // Collect the values to type-check. A shaped array (`has Int @.g[2;2]`)
            // nests its leaves inside per-dimension sub-arrays, so descend to the
            // leaves; a plain array checks its direct elements (a `has Array @.x`
            // legitimately holds array elements, so do not descend into those).
            fn collect_leaves(v: &Value, descend: bool, out: &mut Vec<Value>) {
                match v.view() {
                    ValueView::Array(items, kind)
                        if descend || matches!(kind, ArrayKind::Shaped | ArrayKind::ItemShaped) =>
                    {
                        for it in items.iter() {
                            collect_leaves(it, true, out);
                        }
                    }
                    _ => out.push(v.clone()),
                }
            }
            // A shaped array's unset cell seed (the Any type object) re-seeds
            // as the element type object, like the variable path's typed
            // coercion (`has Int @.g[2;2]` cells read as `Int`).
            fn reseed_shaped_cells(v: &Value, elem: &Value) -> Value {
                let ValueView::Array(items, kind) = v.view() else {
                    return v.clone();
                };
                if !items
                    .iter()
                    .any(|it| it.is_any_type_object() || matches!(it.view(), ValueView::Array(..)))
                {
                    return v.clone();
                }
                let rebuilt: Vec<Value> = items
                    .iter()
                    .map(|it| {
                        if it.is_any_type_object() {
                            elem.clone()
                        } else if matches!(it.view(), ValueView::Array(..)) {
                            reseed_shaped_cells(it, elem)
                        } else {
                            it.clone()
                        }
                    })
                    .collect();
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(rebuilt)),
                    kind,
                )
            }
            // A native integer array stores each element wrapped to its width
            // (`has uint8 @.b = 255, 256` holds `[255 0]`), as a store into
            // `my uint8 @u` does.
            let value = match value.view() {
                ValueView::Array(items, kind)
                    if sigil == '@'
                        && !kind.is_shaped()
                        && crate::runtime::native_types::is_native_int_type(elem_type) =>
                {
                    let wrapped = items
                        .iter()
                        .map(|item| Self::wrap_native_int_by_constraint(elem_type, item.clone()))
                        .collect::<Result<Vec<_>, _>>()?;
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(wrapped)),
                        kind,
                    )
                }
                _ => value,
            };
            let value = if matches!(value.view(), ValueView::Array(_, ArrayKind::Shaped | ArrayKind::ItemShaped)) {
                let elem = Value::package(crate::symbol::Symbol::intern(elem_type));
                let shape = crate::runtime::utils::shaped_array_shape(&value);
                let reseeded = reseed_shaped_cells(&value, &elem);
                crate::runtime::utils::mark_shaped_array(&reseeded, shape.as_deref());
                reseeded
            } else {
                value
            };
            let mut elems: Vec<Value> = Vec::new();
            match value.view() {
                ValueView::Array(items, ArrayKind::Shaped | ArrayKind::ItemShaped) => {
                    for it in items.iter() {
                        collect_leaves(it, true, &mut elems);
                    }
                }
                ValueView::Array(items, _) => elems.extend(items.iter().cloned()),
                ValueView::Hash(map) => elems.extend(map.values().cloned()),
                _ => {}
            }
            let mut memo = crate::runtime::elem_type_memo::ElemTypeMemo::default();
            for it in &elems {
                if !it.is_nil()
                    && !self.attr_elem_type_matches(owner, attr_name, elem_type, it, &mut memo)?
                    // The freshly re-seeded element type object is type-legal.
                    && !(matches!(it.view(), ValueView::Package(p) if p.as_str() == elem_type))
                {
                    let display = format!("{}!{}", sigil, attr_name);
                    return Err(self.type_check_element_failure(&display, elem_type, it));
                }
            }
            let value = self.coerce_container_elements(elem_type, value)?;
            let info = ContainerTypeInfo {
                value_type: elem_type.to_string(),
                key_type: key_type.map(|k| k.to_string()),
                declared_type: crate::native_types::native_array_declared_type(sigil, elem_type),
            };
            return Ok(self.tag_container_metadata(value, info));
        }
        let info = ContainerTypeInfo {
            value_type: elem_type.to_string(),
            key_type: key_type.map(|k| k.to_string()),
            declared_type: crate::native_types::native_array_declared_type(sigil, elem_type),
        };
        Ok(self.tag_container_metadata(value, info))
    }


    pub(crate) fn is_var_dynamic(&self, name: &str) -> bool {
        let bare = crate::runtime::runtime_var_meta::normalize_var_meta_name(name);
        // The implicit special variables `$_`, `$/`, `$!` are dynamic by nature
        // (no `*` twigil, but `.VAR.dynamic` is True and they are visible through
        // CALLER::), so report them as dynamic even without an explicit flag.
        if matches!(bare, "_" | "/" | "!") {
            return true;
        }
        if !bare.starts_with('*') {
            // A plain lexical: the mark of the declaration the env resolves
            // the name to (#22155).
            return crate::runtime::var_dynamic_scope::env_declares_plain_dynamic(&self.env, bare);
        }
        if self
            .lexicals
            .var_dynamic_flags
            .get(bare)
            .copied()
            .unwrap_or(false)
        {
            return true;
        }
        // A builtin dynamic materialized lazily (`$*TOLERANCE`, `$*RAT-OVERFLOW`,
        // `$*COLLATION`, ...; see `lazy_magic_dynamic_var`) is never written into
        // `var_dynamic_flags` -- it is "declared" by the setting itself, the same
        // whitelist the read-side `GetGlobal` fallback and the compiler's
        // `X::Dynamic::Postdeclaration` check already exempt. Without this,
        // `get_dynamic_var` (which every one of these vars' own consumers reads
        // through: `approx_eq_values` for `$*TOLERANCE`, the collation ops for
        // `$*COLLATION`, `rat_overflow_scope_for` for `$*RAT-OVERFLOW`, ...) never
        // finds a value a bare `$*TOLERANCE = ...` (no `my`) just stored, because
        // that assignment never marks the name dynamic either.
        crate::runtime::utils::is_builtin_dynamic_var(bare)
    }
}

/// Attach container type metadata to `value`, returning the (possibly
/// rebuilt) value. For hashes and Set/Bag/Mix the metadata is embedded in
/// the backing data struct (via copy-on-write `Arc::make_mut`), so callers
/// MUST use the returned value — store it back into the env/local slot it
/// came from. For other container types this defers to the Arc-pointer
/// side tables (unchanged) and returns the value untouched.
/// Whether walking `arr`'s rows to tag them is worth doing at all.
///
/// This runs on the declared-constraint assignment chokepoint, i.e. once per
/// store into a typed container, so it has to be O(1) on the steady state.
/// The tagging is all-or-nothing, so if the first shaped row already carries
/// the type, the whole array was tagged on an earlier pass.
///
/// Without this, `my int @mat[10001; 10001]` walked its 10001 rows on every
/// one of its element stores and
/// `roast/integration/deep-recursion-initing-native-array.t` timed out.
fn shaped_rows_need_value_type(arr: &crate::gc::Gc<crate::value::ArrayData>) -> bool {
    let Some(want) = arr.value_type.as_deref() else {
        return false;
    };
    // The rows of one array are all typed or all untyped.
    arr.items().first().is_some_and(|item| match item.view() {
        ValueView::Array(row, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped) => {
            row.value_type.as_deref() != Some(want)
        }
        _ => false,
    })
}

/// Give every SHAPED row of a multidimensional array the element type its
/// parent carries, recursively.
///
/// Only shaped rows: a shaped array's rows are themselves shaped (built by
/// `make_shaped_array_seeded`), so this cannot wander into an ordinary
/// nested array that merely happens to sit in a typed array's element --
/// there the element type describes the element, not the element's own
/// elements.
fn tag_shaped_rows_value_type(data: &mut crate::value::ArrayData, value_type: &str) {
    // Each row keeps its identity; only its metadata changes.
    data.rewrite_items_raw(|_, item| {
        if !matches!(
            item.view(),
            ValueView::Array(_, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped)
        ) {
            return;
        }
        item.with_array_mut(|arc, _| {
            if arc.value_type.as_deref() == Some(value_type) {
                return;
            }
            let row = crate::gc::ContainerMakeMut::container_make_mut(arc);
            row.value_type = Some(value_type.to_string());
            tag_shaped_rows_value_type(row, value_type);
        });
    });
}


/// Whether two `declared_type`s name the same container type. An object hash
/// declared `my %h{K}` carries no declared type, while a constraint parsed
/// from `V{K}` (a `%` parameter bound to it) spells the canonical `Hash[V,K]`:
/// and `my Int @a` carries none where `Array[Int].new` spells `Array[Int]`:
/// both describe one type, and re-tagging between them must not copy the
/// caller's node (the parameter would stop sharing it, ADR-19693).
// Cost: O(len) of the type names, only when the two spellings differ.
fn same_declared_type(
    existing: Option<&str>,
    new: Option<&str>,
    value_type: Option<&str>,
    key_type: Option<&str>,
) -> bool {
    // Whether `spelled` is the declared type the element types alone give.
    let names_type_of = |spelled: &str| {
        let of = |class: &str| {
            spelled
                .strip_prefix(class)
                .and_then(|rest| rest.strip_prefix('['))
                .and_then(|rest| rest.strip_suffix(']'))
        };
        match key_type {
            Some(key) => of("Hash") == Some(&format!("{},{key}", value_type.unwrap_or("Any"))),
            None => value_type.is_some_and(|ty| [of("Array"), of("Hash")].contains(&Some(ty))),
        }
    };
    match (existing, new) {
        (a, b) if a == b => true,
        (Some(spelled), None) if names_type_of(spelled) => true,
        // The default type a hash was made with stays its own under a
        // constraint that names none.
        (Some(spelled), new) => HashTypeArguments::of_type(spelled).is_some_and(|args| {
            let names_none = new.is_none_or(|new| {
                HashTypeArguments::of_type(new).is_some_and(|new| new.default.is_none())
            });
            names_none
                && (args.default.is_some() || (new.is_none() && key_type.is_some()))
                && args.value == value_type.unwrap_or("Any")
                && args.key == key_type
        }),
        (None, Some(spelled)) => names_type_of(spelled),
        _ => false,
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether no variable has been declared `is dynamic` (see
    /// [`Interpreter::is_var_dynamic`]): the gate that lets a call return skip the
    /// dynamic-writeback walk over the caller env.
    #[inline]
    pub(crate) fn var_dynamic_flags_is_empty(&self) -> bool {
        self.var_dynamic_flags.is_empty()
            && !crate::runtime::var_dynamic_scope::plain_var_dynamic_possible()
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn container_type_metadata(&self, value: &Value) -> Option<ContainerTypeInfo> {
        container_type_metadata_with(value, &self.instance_type_metadata)
    }

    /// Whether [`Self::container_type_metadata`] would answer `Some`, without
    /// cloning the type names it carries: the presence check a hot accessor or
    /// element-store path makes before deciding to tag a container.
    // Cost: O(1), no allocation.
    pub(crate) fn has_container_type_metadata(&self, value: &Value) -> bool {
        has_container_type_metadata_with(value, &self.instance_type_metadata)
    }
}
