//! Shaped-array construction/inference and multi-candidate `call_method_all`.
use super::methods_signature_errors::{
    make_method_not_found_error, make_private_permission_error,
};
use super::*;

impl Interpreter {



    /// Split `Base[Arg, ...]` into its base name and argument spellings, or
    /// `None` when `name` is not a single parameterisation.
    ///
    /// The bracket that opens the parameterisation must be closed by the FINAL
    /// character; a name that merely starts with a parameterisation and
    /// continues afterwards (`Box[Int]::Box[Int]`, which
    /// `resolve_type_name_for_owner` builds by concatenating an owner and a
    /// short name) is not a parametric type at all. Without the balance check
    /// that string parsed as base `Box` with the junk argument `Int]::Box[Int`,
    /// so `has_type_direct` accepted it as a real type and a self-referential
    /// parametric-role attribute (`role Box[::T] { has Box[T] $.child }`) was
    /// type-checked against the doubled name.
    pub(crate) fn parse_parametric_type_name(name: &str) -> Option<(String, Vec<String>)> {
        // `ends_with` is O(1) and rejects every unparameterized name, so it
        // runs before the `[` scan rather than after it (#7696).
        if !name.ends_with(']') {
            return None;
        }
        let base_end = name.as_bytes().iter().position(|&b| b == b'[')?;
        let mut depth = 0usize;
        for (offset, ch) in name[base_end..].char_indices() {
            match ch {
                '[' => depth += 1,
                ']' => {
                    depth -= 1;
                    if depth == 0 && base_end + offset != name.len() - 1 {
                        return None;
                    }
                }
                _ => {}
            }
        }
        if depth != 0 {
            return None;
        }
        let base = name[..base_end].trim().to_string();
        let inner = &name[base_end + 1..name.len() - 1];
        let args = crate::runtime::types::split_generic_args(inner)
            .into_iter()
            .filter(|part| !part.is_empty())
            .map(ToOwned::to_owned)
            .collect::<Vec<_>>();
        Some((base, args))
    }

    /// The built-in part of a `.*`/`.+` call whose user levels answered `out`:
    /// each built-in class of the MRO that has the method answers after them
    /// (`Mu.gist` after a class's own). As for a mixin, the first is the
    /// value's and the ones above it ask the invocant again.
    // Cost: O(m) row probes, m = MRO length, plus the calls.
    fn run_builtin_mro_levels(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
        invocant: &Value,
        out: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let mro = self.types.class_mro(class_name);
        let levels = mro
            .iter()
            .filter(|class| crate::builtins::builtin_type_methods::builtin_level_declares(class.as_str(), method))
            .count();
        for level in 0..levels {
            out.push(if level == 0 {
                self.run_core_type_builtin(invocant.clone(), method, args.to_vec())?
            } else {
                self.call_method_with_values(invocant.clone(), method, args.to_vec())?
            });
        }
        Ok(())
    }

    /// Answers one level of a `.*`/`.+` call on `invocant`, an object of
    /// `receiver_class`: its method's result, or the error of a level that
    /// cannot dispatch the call. A `.wrap` around the dispatcher runs for the
    /// latter too, and so does the built-in candidate the class inherits.
    // Cost: as `run_method_of_mro_level` or `user_multi_no_match`.
    pub(super) fn run_mro_level(
        &mut self,
        receiver_class: &str,
        level: super::resolution_method::MroLevel,
        method: &str,
        attrs: crate::value::AttrMap,
        args: Vec<Value>,
        invocant: Value,
    ) -> Result<(Value, crate::value::AttrMap), RuntimeError> {
        use super::resolution_method::MroLevel;
        match level {
            MroLevel::Runs(owner, def) => {
                self.run_method_of_mro_level(receiver_class, (owner, *def), method, attrs, args, invocant)
            }
            MroLevel::Unmatched(class) => self
                .user_multi_no_match(class.as_str(), method, args, invocant, None)
                .map(|result| (result, attrs)),
            MroLevel::Ambiguous(error) => Err(*error),
        }
    }

    /// Runs `def`, the method the class `owner` contributes to a `.*`/`.+` call
    /// on an object of `receiver_class`. `callsame` and its kin inside it go on
    /// to the classes behind `owner`, as they do in a plain call that reached
    /// `owner`'s method.
    // Cost: as `push_method_dispatch_frame` plus the method's own body.
    pub(super) fn run_method_of_mro_level(
        &mut self,
        receiver_class: &str,
        (owner, def): (Symbol, MethodDef),
        method: &str,
        attrs: crate::value::AttrMap,
        args: Vec<Value>,
        invocant: Value,
    ) -> Result<(Value, crate::value::AttrMap), RuntimeError> {
        let deferral_class = if self.types.registry().classes.contains_key(owner.as_str()) {
            owner.as_str()
        } else {
            receiver_class
        };
        // The wrappers around it run for `.*`/`.+` too, then its own proto.
        let around = match self.check_method_wrap_chain(
            deferral_class,
            owner,
            method,
            crate::runtime::MethodDefRef::Borrowed(&def),
            &invocant,
            &args,
        ) {
            None if def.is_multi => {
                self.run_proto_from_class(&invocant, deferral_class, method, &args)
            }
            wrapped => wrapped,
        };
        if let Some(result) = around {
            let attrs = match invocant.view() {
                ValueView::Instance { attributes, .. } => attributes.to_map(),
                _ => attrs,
            };
            return result.map(|value| (value, attrs));
        }
        let pushed = self.push_method_dispatch_frame(
            deferral_class,
            method,
            &args,
            invocant.clone(),
            Some((owner, &def)),
        )?;
        let result = self.run_resolved_method_compiled_or_treewalk(
            receiver_class,
            owner.as_str(),
            method,
            def,
            attrs,
            args,
            Some(invocant),
        );
        if pushed {
            self.dispatch.pop_method_dispatch();
        }
        self.dispatch.pop_method_samewith_context();
        result
    }

    pub(crate) fn call_method_all_with_values(
        &mut self,
        target: Value,
        method: &str,
        mut args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        // Each class's method binds the caller's variables, which only the
        // frame running now can find by name.
        if !args.is_empty()
            && Symbol::lookup(method).is_some_and(|name| self.method_name_takes_containers(name))
        {
            self.hand_on_containers(&mut args);
            self.dispatch.set_pending_call_arg_sources(None);
        }
        if let ValueView::Instance {
            class_name,
            attributes,
            id: target_id,
        } = target.view()
        {
            if let Some(private_rest) = method.strip_prefix('!') {
                let caller_class = self.private_calling_package();
                // Resolve: owner-qualified (!Owner::method) or unqualified (!method)
                let resolved = if let Some((owner_class, pm_name)) =
                    crate::qualified::split_first(crate::qualified::known_symbol(private_rest))
                {
                    // Canonicalize the source-written owner name relative to
                    // the caller's package chain — a short name never
                    // matches a fully qualified MRO entry.
                    let canonical_owner = match caller_class.as_deref() {
                        Some(c) => self.resolve_private_class_name(c, owner_class),
                        None => owner_class.to_string(),
                    };
                    self.resolve_private_method_with_owner(
                        class_name.as_str(),
                        &canonical_owner,
                        pm_name,
                        &args,
                    )?
                    .map(|r| (r, pm_name))
                } else {
                    self.resolve_private_method_any_owner(
                        class_name.as_str(),
                        private_rest,
                        &args,
                    )?
                    .map(|r| (r, private_rest))
                };
                if let Some(((resolved_owner, method_def), pm_name)) = resolved {
                    let caller_allowed =
                        self.private_owner_trusts_caller(caller_class.as_deref(), &resolved_owner);
                    if !caller_allowed {
                        return Err(make_private_permission_error(
                            pm_name,
                            class_name.as_str(),
                            caller_class.as_deref().unwrap_or("GLOBAL"),
                        ));
                    }
                    let (result, updated) = self.run_resolved_method_compiled_or_treewalk(
                        class_name.as_str(),
                        &resolved_owner,
                        pm_name,
                        method_def,
                        attributes.to_map(),
                        args,
                        Some(target.clone()),
                    )?;
                    attributes.commit_attrs(updated);
                    return Ok(vec![result]);
                } else {
                    // Private method not found -- return structured X::Method::NotFound
                    return Err(make_method_not_found_error(
                        private_rest,
                        class_name.as_str(),
                        true,
                    ));
                }
            }

            let levels = self.resolve_methods_per_mro_level(class_name.as_str(), method, &args, &target)?;
            if !levels.is_empty() {
                let mut attrs = attributes.to_map();
                let mut out = Vec::with_capacity(levels.len());
                for level in levels {
                    // Build an invocant with the latest attributes so that
                    // `$.attr` accessor reads inside the method body see
                    // values updated by preceding calls in the MRO chain.
                    let invocant = Value::write_back_sharing(
                        &attributes,
                        class_name,
                        attrs.clone(),
                        target_id,
                    );
                    let (result, updated) =
                        self.run_mro_level(class_name.as_str(), level, method, attrs, args.clone(), invocant)?;
                    attrs = updated;
                    out.push(result);
                }
                attributes.commit_attrs(attrs);
                self.run_builtin_mro_levels(class_name.as_str(), method, &args, &target, &mut out)?;
                return Ok(out);
            }
            // If the method is defined but no multi candidate matched,
            // produce a dispatch error.
            let own_class = class_name.resolve();
            let method_exists = self.types.class_mro(&own_class).iter().any(|cn| {
                self.types.registry()
                    .user_method_overloads(cn.as_str(), method)
                    .is_some_and(|ovs| {
                        // A submethod on an ancestor class is not visible to
                        // the receiver, so don't count it as "method exists".
                        let is_ancestor = cn.as_str() != own_class.as_str();
                        ovs.iter()
                            .any(|d| !d.is_private && (!d.is_my || !is_ancestor))
                    })
            });
            if method_exists {
                return Err(self.user_method_no_match(&target, &own_class, method, &args));
            }
            // A `FALLBACK` is no candidate of `.+` and `.*`.
            if self.has_user_method(&own_class, "FALLBACK")
                && !self.value_can_method(&target, method)
            {
                return Err(make_method_not_found_error(method, &own_class, false));
            }
        }

        // A *type object* of a user-defined class (`C.+foo` / `C.*foo`): walk the
        // MRO like the Instance path above, running each level's method with the
        // type object as the (attribute-less) invocant. Without this, a type
        // object falls through to the single-dispatch builtin path below and only
        // the most-derived method runs (`C.+foo` yields `(C-only)` not the whole
        // MRO chain). Built-in type objects have no registry entry and fall
        // through to the count-based path.
        if let ValueView::Package(name) = target.view()
            && !method.starts_with('!')
        {
            let class_name = name.resolve();
            if self.types.registry().classes.contains_key(class_name.as_str()) {
                let levels = self.resolve_methods_per_mro_level(&class_name, method, &args, &target)?;
                if !levels.is_empty() {
                    let mut out = Vec::with_capacity(levels.len());
                    for level in levels {
                        let attrs = crate::value::AttrMap::default();
                        let (result, _) =
                            self.run_mro_level(&class_name, level, method, attrs, args.clone(), target.clone())?;
                        out.push(result);
                    }
                    self.run_builtin_mro_levels(&class_name, method, &args, &target, &mut out)?;
                    return Ok(out);
                }
                // Method is defined somewhere in the MRO but no multi candidate
                // matched: raise a dispatch error, mirroring the Instance path.
                let method_exists = self.types.class_mro(&class_name).iter().any(|cn| {
                    self.types.registry()
                        .user_method_overloads(cn.as_str(), method)
                        .is_some_and(|ovs| {
                            let is_ancestor = cn.as_str() != class_name.as_str();
                            ovs.iter()
                                .any(|d| !d.is_private && (!d.is_my || !is_ancestor))
                        })
                });
                if method_exists {
                    return Err(self.user_method_no_match(&target, &class_name, method, &args));
                }
            }
        }

        if let Some(all) = self.call_mixin_method_all(&target, method, args.clone())? {
            return Ok(all);
        }

        // Built-in (non-Instance) target: one native handler, but `.+`/`.*`
        // (and the hyper `».+`/`».*`, which reach this via
        // `call_method_all_with_temp_target`) must yield one result per MRO level
        // that defines the method (e.g. `List.elems` + `Any.elems`). §2 builtin-MRO
        // all-candidates dispatch (roast S03-metaops/hyper.t 407-408).
        let count = self.builtin_mro_method_candidate_count(&target, method);
        let result = self.call_method_with_values(target, method, args)?;
        Ok(vec![result; count])
    }

    pub(crate) fn overwrite_array_items_by_identity_for_vm(
        &mut self,
        needle: &crate::gc::Gc<crate::value::ArrayData>,
        updated_items: Vec<Value>,
        kind: ArrayKind,
    ) {
        self.overwrite_array_bindings_by_identity(
            needle,
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(updated_items)),
                kind,
            ),
        );
    }
}

/// Build a (possibly multidimensional) shaped array of the given dims, every
/// unset cell holding `seed`. Each dimension allocates `dims[i]` slots via
/// a fallible reservation, so an absurd declared shape
/// (`my @a[1e15]` = `Array.new(:shape(1e15))`) yields a catchable `X::`
/// instead of an uncatchable `handle_alloc_error` abort. (raku aborts with
/// a MoarVM panic on the same input.) A native element type seeds the
/// numeric/string zero (`array[int].new(:shape(5))` is five real `0`s, so
/// every slot `:exists`), a boxed one the type object (which stays a hole
/// until written).
pub(super) fn make_shaped_array_seeded(
    dims: &[usize],
    seed: &Value,
) -> Result<Value, RuntimeError> {
    if dims.is_empty() {
        return Ok(Value::NIL);
    }
    let len = dims[0];
    if dims.len() == 1 {
        let mut items = Vec::new();
        crate::runtime::Interpreter::autoviv_resize(&mut items, len, seed.clone())?;
        // Every leaf slot starts *unassigned*: `my @a[3]; @a[0]:exists` is
        // False in raku until something is written there, and the embedded
        // `initialized` set is what tells a gap marker from a real `Any`.
        let value = Value::shaped_array_unassigned(items);
        crate::runtime::utils::mark_shaped_array(&value, Some(dims));
        return Ok(value);
    }
    let mut items = Vec::new();
    items.try_reserve(len).map_err(|_| {
        RuntimeError::new(format!(
            "Cannot allocate shaped array of {len} elements: memory allocation failed"
        ))
    })?;
    // Each row must be a DISTINCT container (fresh backing `Gc` per row):
    // element writes mutate through the shared node (container identity
    // §3), so rows cloned from one child would all observe each other's
    // writes (`@md[0;0] = v` would set `[1;0]` too).
    for _ in 0..len {
        let mut child = make_shaped_array_seeded(&dims[1..], seed)?;
        crate::runtime::utils::mark_shaped_array(&child, Some(&dims[1..]));
        crate::value::shaped_array::mark_row_view(&mut child);
        items.push(child);
    }
    let value = Value::shaped_array(items);
    crate::runtime::utils::mark_shaped_array(&value, Some(dims));
    Ok(value)
}

pub(super) fn infer_array_shape(value: &Value) -> Option<Vec<usize>> {
    if let Some(shape) = crate::runtime::utils::shaped_array_shape(value) {
        return Some(shape);
    }
    let ValueView::Array(items, ..) = value.view() else {
        return None;
    };
    let mut shape = vec![items.len()];
    let mut current = items.first().cloned();
    while let Some(cur) = current {
        let ValueView::Array(inner, ..) = cur.view() else {
            break;
        };
        shape.push(inner.len());
        current = inner.first().cloned();
    }
    Some(shape)
}

impl crate::runtime::type_state::TypeState {
    // Cost: O(a + d), a = arguments, d = shape dimensions.
    pub(super) fn shaped_dims_from_new_args(
        &self,
        args: &[Value],
    ) -> Result<Option<Vec<usize>>, RuntimeError> {
        let shape_val = match args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, value) if name == "shape" => Some(value.deref_container()),
            _ => None,
        }) {
            Some(v) => v,
            None => return Ok(None),
        };
        super::Interpreter::unhandled_failure_error(&shape_val)?;
        let shape_val =
            crate::value::numeric_payload::numeric_subclass_payload(&shape_val).unwrap_or(shape_val);
        let dims_vals = if let Some(items) = shape_val.as_list_items() {
            items.to_vec()
        } else {
            match shape_val.view() {
                ValueView::Int(i) => vec![Value::int(i)],
                ValueView::BigInt(n) => vec![Value::bigint_arc(n.clone())],
                // A non-integer numeric shape (`my @a[2.5]`) coerces toward Int
                // in the per-dimension loop below (raku: `my Int @a[2.5]` is a
                // 2-element array).
                ValueView::Num(_)
                | ValueView::Rat(_, _)
                | ValueView::Str(_)
                | ValueView::Complex(..) => vec![shape_val.clone()],
                ValueView::Package(name) => {
                    // Enum type as shape: use the number of enum variants
                    if let Some(variants) = self.registry().enum_types.get(name.as_str()) {
                        vec![Value::int(variants.len() as i64)]
                    } else if name == crate::sym!("Bool") {
                        // Bool is a builtin enum with 2 values (False, True)
                        vec![Value::int(2)]
                    } else {
                        return Ok(None);
                    }
                }
                // An enum VALUE (`my @a[Deuce]`) is its numeric value; only the
                // enum TYPE object above counts its variants.
                ValueView::Enum { value, .. } => vec![Value::int(value.as_i64())],
                _ => return Ok(None),
            }
        };
        if dims_vals.is_empty() {
            return Err(super::methods::no_dimensions_error());
        }
        let mut dims = Vec::with_capacity(dims_vals.len());
        for dim in &dims_vals {
            // A shape dimension sourced from a scalar variable (`my int
            // @m[$r; $c]`) arrives as a shared `ContainerRef` cell now that a
            // List `(...)` aliases its scalar-var elements; deref to the held
            // integer so the dimension is recognized (otherwise the whole
            // `shape => [...]` Pair falls through to being a stray array element
            // and native-array element type-checking dies "Cannot unbox a Pair").
            let dim = dim.deref_container();
            super::Interpreter::unhandled_failure_error(&dim)?;
            let dim = crate::value::numeric_payload::numeric_subclass_payload(&dim).unwrap_or(dim);
            let dim = super::count_argument::count_as_real(&dim)?.unwrap_or(dim);
            let n = match dim.view() {
                ValueView::Int(i) if i > 0 => i as usize,
                ValueView::Int(i) => {
                    return Err(RuntimeError::illegal_dimension_in_shape(i));
                }
                ValueView::Num(f) if f > 0.0 => f as usize,
                ValueView::Num(f) => {
                    return Err(RuntimeError::illegal_dimension_in_shape(f as i64));
                }
                // A rational shape truncates toward Int (`2.5` -> 2), matching
                // raku's `my Int @a[2.5]` -> a 2-element array.
                ValueView::Rat(n, d) if d != 0 && n / d > 0 => (n / d) as usize,
                ValueView::Rat(n, d) => {
                    return Err(RuntimeError::illegal_dimension_in_shape(if d != 0 {
                        n / d
                    } else {
                        0
                    }));
                }
                // A dimension that overflows i64 (parsed as a BigInt) is always
                // illegal: either negative, or far too large to allocate.
                ValueView::BigInt(n) => {
                    return Err(RuntimeError::illegal_dimension_in_shape_bigint(n.as_ref()));
                }
                ValueView::Package(name) => {
                    if let Some(variants) = self.registry().enum_types.get(name.as_str()) {
                        variants.len()
                    } else if name == crate::sym!("Bool") {
                        2
                    } else {
                        return Ok(None);
                    }
                }
                ValueView::Enum { value, .. } => match value.as_i64() {
                    i if i > 0 => i as usize,
                    i => return Err(RuntimeError::illegal_dimension_in_shape(i)),
                },
                _ => return Ok(None),
            };
            dims.push(n);
        }
        if dims.is_empty() {
            Ok(None)
        } else {
            Ok(Some(dims))
        }
    }
}
