//! Variable trait application (`my $x is Foo` / container parameterization).
use super::*;
use crate::ast::hash_type_arguments::HashTypeArguments;

/// The entries of the initializer `raw` of a `my %m is Map` that the Map keeps
/// as they are: those that are containers, and `Nil`.
// Cost: O(e + k), e = entries (at most one cell allocation each for a Hash or
// an Array), k = total key bytes.
fn map_init_containers(raw: &Value) -> Vec<(String, Value)> {
    let kept = |value: &Value| value.is_nil() || value.is_container_ref();
    if let ValueView::Hash(data) = raw.view() {
        let key_text = |key: &str| {
            if data.has_typed_keys() {
                data.typed_key(key).to_string_value()
            } else {
                key.to_string()
            }
        };
        // A Hash hands out its elements, an immutable Map has only the
        // containers it was given.
        if !data.bare_values && data.declared_type.as_deref() != Some("Map") {
            return raw
                .hash_element_cells(|key, cell| (key_text(key), cell))
                .unwrap_or_default();
        }
        let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, raw);
        return data
            .iter()
            .filter(|(_, value)| kept(value))
            .map(|(key, value)| (key_text(key), value.clone()))
            .collect();
    }
    // A single Pair initializer arrives as the data flavour a literal mints,
    // `ValuePair` (ADR-0021), as well (#17932).
    if !matches!(
        raw.view(),
        ValueView::Array(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Seq(..)
            | ValueView::Slip(..)
    ) {
        return Vec::new();
    }
    let map = match listed_items(raw) {
        // `"k", $x`: the value after a key is the container the list holds, and
        // that of an Array's element.
        Some(items) => {
            let is_array = Interpreter::promotable_array_len(raw).is_some();
            crate::builtins::map_hash_coerce::items_to_hash_with(&items, true, true, |at, _| {
                let element = is_array.then(|| raw.array_slot_ref(at, true)).flatten();
                match element.unwrap_or_else(|| items[at].clone()) {
                    item if item.is_hash_entry_ref_value() => item.hash_entry_read(),
                    item => item.without_readonly_cell(),
                }
            })
        }
        None => crate::builtins::map_hash_coerce::to_map(raw.clone()),
    };
    let Ok(map) = map else {
        return Vec::new();
    };
    let ValueView::Hash(entries) = map.view() else {
        return Vec::new();
    };
    entries
        .iter()
        .filter(|(_, value)| kept(value))
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect()
}

/// The list `given` with the Pairs its containers hold in place of those
/// containers, as a `STORE` reads them; `None` when none holds a Pair.
// Cost: O(n), n = items.
fn with_bare_pairs(given: &Value) -> Option<Value> {
    let pair_in = |item: &Value| {
        let held = item.deref_container().into_descalarized();
        held.is_any_pair_value().then_some(held)
    };
    let items = listed_items(given)?;
    items
        .iter()
        .any(|item| !item.is_any_pair_value() && pair_in(item).is_some())
        .then(|| {
            Value::seq(
                items
                    .into_iter()
                    .map(|item| pair_in(&item).unwrap_or(item))
                    .collect::<Vec<_>>(),
            )
        })
}

/// The items of the list `raw`, `None` for anything else.
// Cost: O(n), n = items.
fn listed_items(raw: &Value) -> Option<Vec<Value>> {
    let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, raw);
    match raw.view() {
        ValueView::Array(items, ..) => Some(items.iter().cloned().collect()),
        ValueView::Seq(items) => Some(items.to_vec()),
        ValueView::Slip(items) => Some(items.to_vec()),
        _ => None,
    }
}

impl Interpreter {
    /// The Map that storing `given` makes, as `my %m is Map = given` does: a
    /// list and a QuantHash in a container give their entries too, which
    /// `Map.new` refuses.
    // Cost: O(e + k), e = entries of `given`, k = total key bytes; plus running
    // the iterator of an object.
    pub(crate) fn map_of_assigned(&mut self, given: Value) -> Result<Value, RuntimeError> {
        let given = given.into_deref().into_descalarized();
        let listed = match given.view() {
            ValueView::Hash(_) => crate::builtins::map_hash_coerce::to_map(given.clone())?,
            _ => with_bare_pairs(&given).unwrap_or_else(|| given.clone()),
        };
        let hash = self.coerce_object_to_hash(listed)?;
        Ok(self.map_of_stored_hash(hash, Some(&given)))
    }

    /// Turn `hash`, which a hash assignment made of `init`, into a Map.
    // Cost: as `map_init_containers`.
    fn map_of_stored_hash(&mut self, mut hash: Value, init: Option<&Value>) -> Value {
        let kept = init.map_or_else(Vec::new, map_init_containers);
        // A Map holds its values bare: the hash assignment itemized them like
        // a Hash's, so `my %m is Map = a => (1, 2)` would otherwise keep
        // `$(1, 2)`.
        hash.with_hash_mut(|gc| {
            let data = crate::gc::ContainerMakeMut::container_make_mut(gc);
            for v in data.map.values_mut() {
                *v = v.clone().deitemize_element();
            }
            for (key, value) in kept {
                if let Some(v) = data.map.get_mut(&key) {
                    *v = value;
                }
            }
        });
        let info = crate::runtime::ContainerTypeInfo {
            value_type: String::new(),
            key_type: None,
            declared_type: Some("Map".to_string()),
        };
        self.tag_container_metadata(hash, info)
    }

    /// The declared value an `is <Type>` trait is about to coerce, read
    /// THROUGH a capture cell.
    ///
    /// `my %h is BagHash = a => 1, b => 0, c => 2` stores a plain `Hash` at the
    /// declaration and lets this op coerce it afterwards, reading the slot back
    /// to find the initial values. When the same name is also captured by a
    /// mutating closure the slot holds a `ContainerRef` instead, which is not
    /// the `Hash` any branch below looks for — the initialiser was silently
    /// dropped and `%h` came out with one key. `compute_free_vars` used to
    /// avoid that by refusing the cell to every `%h` in the frame; seeing
    /// through the cell here is what lets that blanket exclusion go.
    fn read_var_trait_target(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<Value> {
        self.read_local_slot_or_name(code, slot, name)
            .map(|v| v.deref_container())
    }

    /// Store the coerced value back, THROUGH the capture cell when the slot
    /// holds one — replacing the slot outright would drop the cell and with it
    /// every closure's view of the variable.
    ///
    /// Returns whether the write went through a cell. When it did, the caller
    /// must NOT also `set_env_with_main_alias`: the env mirror is the same
    /// `ContainerRef` and already sees the new contents, and overwriting it
    /// with the bare value would leave env de-celled while the slot stayed
    /// celled — the two halves then disagree about the variable's identity.
    #[must_use]
    fn write_var_trait_target(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
        val: Value,
    ) -> bool {
        let mut through_cell = false;
        if let Some(s) = self.resolve_local_slot(code, slot, name) {
            if let ValueView::ContainerRef(cell) = self.locals[s].view() {
                *cell.lock().unwrap_or_else(|e| e.into_inner()) = val.clone();
                through_cell = true;
            } else {
                self.locals[s] = val.clone();
            }
        }
        if let Some(ValueView::ContainerRef(cell)) = self.env().get(name).map(Value::view) {
            *cell.lock().unwrap_or_else(|e| e.into_inner()) = val;
            through_cell = true;
        }
        through_cell
    }

    /// The env mirror of a trait's write to `name`: a variable the running
    /// routine declares itself is its own binding, never the compunit's
    /// same-named variable (#19887); anything else takes the full by-name
    /// write.
    // Cost: as `set_env_with_main_alias`.
    pub(super) fn var_trait_env_mirror(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
        val: Value,
    ) {
        let own = self
            .resolve_local_slot(code, slot, name)
            .is_some_and(|s| code.binds_slot_in_routine(s));
        if own {
            self.set_env_routine_own(name, val);
        } else {
            self.set_env_with_main_alias(name, val);
        }
    }

    pub(super) fn exec_var_trait_ctl_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        ctl: crate::opcode::VarTraitCtl,
        slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::VarTraitCtl;
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        match ctl {
            VarTraitCtl::Site(site) => {
                self.control.var_trait_site = site.map(|(site, owner)| crate::ast::VarTraitSite {
                    site: crate::vm::vm_value_helpers::const_str(code, site).to_string(),
                    owner: crate::vm::vm_value_helpers::const_str(code, owner).to_string(),
                });
            }
            VarTraitCtl::SeedStash => {
                let seeded = self
                    .read_var_trait_target(code, slot, &name)
                    .unwrap_or(Value::NIL);
                self.stack.push(seeded);
            }
            VarTraitCtl::SeedRestore => {
                let seeded = self.stack.pop().unwrap_or(Value::NIL);
                if !matches!(seeded.view(), ValueView::Nil | ValueView::Package(_))
                    && !self.write_var_trait_target(code, slot, &name, seeded.clone())
                {
                    self.var_trait_env_mirror(code, slot, &name, seeded);
                }
            }
            VarTraitCtl::CloneDescriptor {
                from_idx,
                from_slot,
            } => {
                let from = crate::vm::vm_value_helpers::const_str(code, from_idx);
                self.clone_static_descriptor(code, from, from_slot, &name, slot);
            }
            VarTraitCtl::Replay { site_idx, kind_idx } => {
                let site = crate::vm::vm_value_helpers::const_str(code, site_idx).to_string();
                let kind = crate::vm::vm_value_helpers::const_str(code, kind_idx).to_string();
                let held = self.read_local_slot_or_name(code, slot, &name);
                if let Some(written) = self.replay_var_trait_phasers(&site, &kind, &name, held)?
                    && !self.write_var_trait_target(code, slot, &name, written.clone())
                {
                    self.var_trait_env_mirror(code, slot, &name, written);
                }
            }
        }
        Ok(())
    }

    pub(super) fn exec_apply_var_trait_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        trait_name_idx: u32,
        has_arg: bool,
        (slot, scope): (Option<u32>, crate::opcode::VarDeclScope),
        stashed_init: Option<Value>,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let trait_name = crate::ast::unescape_user_trait(crate::vm::vm_value_helpers::const_str(
            code,
            trait_name_idx,
        ))
        .to_string();
        if crate::ast::will_complain::is_entry(&trait_name) {
            let block = self.stack.pop().unwrap_or(Value::NIL);
            self.declare_var_complaint(name, block);
            return Ok(());
        }
        // `my %h is SetHash[T]` in a routine or a role with a type capture `::T`
        // is of the type the capture stands for.
        let trait_name = match trait_name.ends_with(']') && name.starts_with(['%', '@']) {
            true => self.resolved_type_capture_name(&trait_name),
            false => trait_name,
        };
        // `my %h is Hash[Int, Str]`: the declaration already has the type.
        if !has_arg
            && name.starts_with('%')
            && let Some(of_trait) = crate::ast::keyed_hash::from_is_trait(&trait_name)
        {
            if !self.name_retyped_container(code, (name, slot), &trait_name, &of_trait) {
                self.give_hash_type_default(code, (name, slot), &trait_name);
            }
            return Ok(());
        }
        // `is TraitName` names its target class/role as WRITTEN in the source
        // (a constant string baked at compile time), but a lexical class
        // registers under a mangled storage name (ADR-0047 P1:
        // `Foo\u{0}<decl-id>`) while `env` binds the bare name written here to
        // it. Remap before every registry lookup below, or `my %h is Tied`
        // (where `Tied` is a `my class`) fails every `registry().classes`/
        // `roles` probe and the tie never engages. A no-op for a builtin
        // trait name (`default`, `rw`, ...) or a non-lexical class: `env` has
        // no Package binding for those under this literal name.
        let trait_name = self.lexical_env_remap_name(&trait_name);
        // What the declaration's own type makes of the container's class.
        let mut declared = if name.starts_with(['%', '@']) && !trait_name.contains('[') {
            self.declared_type_arguments(code, (name, slot))
        } else {
            None
        };
        // `my Int %h is R` of a parameterised role is `R[Int]`.
        let trait_name = match &declared {
            Some(of)
                if self.types.registry().roles.contains_key(&trait_name)
                    && !self.types.registry().classes.contains_key(&trait_name)
                    && self
                        .types
                        .registry()
                        .role_type_params
                        .get(&trait_name)
                        .is_some_and(|params| !params.is_empty()) =>
            {
                let applied = format!("{trait_name}[{of}]");
                declared = None;
                applied
            }
            _ => trait_name,
        };
        // `my %h is R["append"]`: the trait names a parameterised role as source
        // text. Evaluate it to the role application and use its pun class, the
        // same class `R["append"].new` builds.
        let trait_name = if trait_name.ends_with(']')
            && (name.starts_with('%') || name.starts_with('@'))
            && let Some((base, _)) = trait_name.split_once('[')
            && self.types.registry().roles.contains_key(base)
            && let Ok(applied) = self.call_function("EVAL", vec![Value::str(trait_name.clone())])
            && let ValueView::ParametricRole {
                base_name,
                type_args,
            } = applied.view()
            && let Ok(Some(punned)) =
                self.ensure_parametric_role_pun_class(base_name.as_str(), type_args)
        {
            punned
        } else if (name.starts_with('%') || name.starts_with('@'))
            && !trait_name.contains('[')
            && self.types.registry().roles.contains_key(&trait_name)
            && !self.types.registry().classes.contains_key(&trait_name)
            // A bare role whose type parameters all have defaults is punned
            // with those defaults bound, as `Q.new` does (`role Q[::T = Int]`:
            // `my %h is Q` sees `T` as `Int`, #15991).
            && let Ok(Some(punned)) = self.default_parametric_role_pun(&Value::package(
                crate::symbol::Symbol::intern(&trait_name),
            ))
            && let ValueView::Package(punned_name) = punned.view()
        {
            punned_name.resolve()
        } else {
            trait_name
        };
        // `my @a is Alias` / `my %h is Alias` where `Alias` is a `constant`
        // bound to a type object (`my constant Rounded = Array::Rounded;` — the
        // standard "give a verbosely-named class a short name" packaging idiom,
        // and the shape an `is export`ed alias arrives in downstream). The trait
        // name is baked into the constant pool exactly as written, so every
        // registry probe below misses it and the variable silently kept the base
        // container type.
        //
        // Deliberately narrow, because this name is also how the BUILT-IN
        // variable traits arrive (`default`, `rw`, `TypeConverter`, ...) and an
        // unrelated lexical can shadow one of those bare names (the trap
        // `lexical_env_remap_name`'s own `\u{0}` guard was added for): remap only
        // when the literal name is NOT itself a registered class or role, and
        // only onto a name that IS one.
        // Under shadow slots a by-name `position` search resolves to the OUTER
        // same-named slot, so the trait would tag/replace the wrong container
        // (e.g. `my @a is default(42)` shadowing an outer `@a` tagged the outer
        // array and clobbered env with it). Prefer the compile-time-baked slot
        // of the declared variable; OFF keeps the by-name path byte-identical.
        let eff_slot = if crate::compiler::shadow_slots_active() {
            slot
        } else {
            None
        };

        // `is array[int]` and `is Hash[Int, Str]` are the declared type itself:
        // the parser typed the variable, and its container is made already.
        if trait_name.starts_with("array[")
            || (trait_name.starts_with("Hash[") && self.var_type_constraint(name).is_some())
        {
            if has_arg {
                self.stack.pop();
            }
            return Ok(());
        }

        // Handle `is default(...)` as a built-in variable trait.
        if trait_name == "default" {
            let default_value = if has_arg {
                // It is read out of the element's (or the variable's) Scalar.
                let given = self.stack.pop().unwrap_or(Value::NIL);
                Self::itemize_value_for_element_store(given)
            } else {
                Value::TRUE
            };
            let name = name.to_string();
            // A later run of an `our` declaration keeps a type object the
            // program stored; the first one finds the unassigned variable.
            let mut first_default = self.var_default(&name).is_none();
            let mut has_own_cell = false;
            self.set_var_default(&name, default_value.clone());
            // A scalar that nested code captures has its cell already: a `Nil`
            // stored through another name of it asks the cell.
            if !name.starts_with(['@', '%'])
                && let Some(ValueView::ContainerRef(cell)) = eff_slot
                    .and_then(|slot| self.locals.get(slot as usize))
                    .map(Value::view)
            {
                // (The value's own cell, when the program binds the name again.)
                let own = Self::value_cell_of(&cell);
                // The variables of two packages share the bare name.
                if scope == crate::opcode::VarDeclScope::OurBare {
                    first_default = own.default_value().is_none();
                    has_own_cell = true;
                }
                own.set_default(default_value.clone());
            }
            // For array/hash variables, also register the container default
            // so that element access on missing indices returns the default.
            // Fall back to the env value when the variable is not a local slot:
            // an anonymous `(my % is default(...))` in expression position is
            // stored via SetGlobal, not a local, so the embedded default would
            // otherwise be skipped and lost when the value flows out.
            // The slot-resolved read must actually BE a container. With no
            // compile-time slot the read falls back to a by-NAME search of
            // `code.locals`, and that list is shared by every bare block at the
            // same level -- so a same-named `my %u` in a *disjoint sibling
            // block* is found, and its slot is still uninitialized when this
            // declaration runs. Tagging that Nil and storing it back clobbered
            // the env binding the read-back reads, which is how a later
            // `{ my %u; ... }` elsewhere in the file cancelled
            // `(my %u is default(42))`. A non-container slot value is never
            // this declaration's container, so fall through to env.
            if (name.starts_with('@') || name.starts_with('%'))
                && let Some(container) = self
                    .read_var_trait_target(code, eff_slot, &name)
                    .filter(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_)))
                    .or_else(|| self.get_env_with_main_alias(&name))
            {
                let container = self.tag_container_default(container, default_value.clone());
                if !self.write_var_trait_target(code, eff_slot, &name, container.clone()) {
                    self.var_trait_env_mirror(code, eff_slot, &name, container.clone());
                }
                // Replace existing Nil and uninitialized (Package("Any"))
                // elements with the default value (Raku container semantics:
                // Nil/uninitialized slots in a defaulted container become
                // the default).
                if name.starts_with('@')
                    && let ValueView::Array(items, kind) = container.view()
                {
                    let is_hole = |v: &Value| {
                        v.is_nil()
                            || matches!(v.view(), ValueView::Package(n) if n == crate::sym!("Any"))
                    };
                    let has_holes = items.iter().any(is_hole);
                    if has_holes {
                        let replaced: Vec<Value> = items
                            .iter()
                            .map(|v| {
                                if is_hole(v) {
                                    default_value.clone()
                                } else {
                                    v.clone()
                                }
                            })
                            .collect();
                        let new_arr = Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(replaced)),
                            kind,
                        );
                        let new_arr = self.tag_container_default(new_arr, default_value.clone());
                        if !self.write_var_trait_target(code, eff_slot, &name, new_arr.clone()) {
                            self.var_trait_env_mirror(code, eff_slot, &name, new_arr);
                        }
                    }
                }
                // The Hash twin of the array hole-replacement above: a hash
                // list-initializer's `Nil` pair values were already decayed
                // to `Any` by `build_hash_from_items` during the earlier
                // `SetLocal` (which runs before this trait application, so
                // `coerce_hash_var_value`'s own Nil-to-default substitution
                // has no default to consult yet). Sweep the stored values
                // for holes here, same as the array branch does.
                if name.starts_with('%')
                    && let ValueView::Hash(h) = container.view()
                {
                    let is_hole = |v: &Value| {
                        v.is_nil()
                            || matches!(v.view(), ValueView::Package(n) if n == crate::sym!("Any"))
                    };
                    let has_holes = h.map.values().any(is_hole);
                    if has_holes {
                        let mut new_hash = container.clone();
                        new_hash.with_hash_mut(|items| {
                            let data = crate::gc::Gc::make_mut(items);
                            for v in data.map.values_mut() {
                                if is_hole(v) {
                                    *v = default_value.clone();
                                }
                            }
                        });
                        let new_hash = self.tag_container_default(new_hash, default_value.clone());
                        if !self.write_var_trait_target(code, eff_slot, &name, new_hash.clone()) {
                            self.var_trait_env_mirror(code, eff_slot, &name, new_hash);
                        }
                    }
                }
            }
            // If the variable is currently Nil (uninitialized scalar), set it to the default.
            if !name.starts_with('@') && !name.starts_with('%') {
                let current = self.read_var_trait_target(code, eff_slot, &name);
                let current = current.map(Value::into_deref);
                let unset = match current.as_ref().map(Value::view) {
                    None | Some(ValueView::Nil) => true,
                    Some(ValueView::Package(n)) => {
                        // `my Int &c is default(…)` starts as `Callable[Int]`.
                        name.starts_with('&') && first_default
                            || scope == crate::opcode::VarDeclScope::OurBare
                                && (first_default || !has_own_cell && n == crate::symbol::wk::any())
                    }
                    _ => false,
                };
                if unset
                    && !self.write_var_trait_target(code, eff_slot, &name, default_value.clone())
                {
                    self.var_trait_env_mirror(code, eff_slot, &name, default_value);
                }
            }
            return Ok(());
        }

        // Handle `is Buf/Blob/buf8/...` trait for array variables:
        // converts the array variable into a native typed buffer.
        if name.starts_with('@') {
            if trait_name == "List" {
                if has_arg {
                    self.stack.pop(); // discard unsupported trait argument
                }
                // `SetLocal` normally gives an `@` declaration an Array-backed
                // value, but `is List` changes the declared container itself.
                // Retag the existing backing store instead of only marking the
                // variable readonly; otherwise `.^name`/`.raku` still report
                // Array even though List's immutability is enforced.
                let name_str = name.to_string();
                // `List.STORE` keeps the initializer's elements as they are:
                // `my @l is List = 1, @a, %h` holds `@a` and `%h` themselves,
                // not the Scalar-wrapped copies the Array assignment in
                // `SetLocal` made of them. Build from the raw RHS that
                // `StashVarDeclInit` captured when it is a list.
                let mut raw_list = stashed_init.as_ref().and_then(|raw| match raw.view() {
                    ValueView::Array(items, _) => Some(Value::array(items.to_vec())),
                    _ => None,
                });
                // A lone `Iterable` initializer (`my @l is List = $range`, an
                // instance of a class that does `Iterable`) is iterated by
                // `List.STORE`, not kept as a single element.
                if raw_list.is_none()
                    && let Some(raw) = stashed_init.as_ref()
                {
                    let raw = crate::runtime::types::unwrap_varref_value(raw.clone())
                        .deref_container()
                        .into_descalarized();
                    // An itemized Seq (`= $s`) is iterated as well.
                    let raw = match raw.view() {
                        ValueView::Seq(body) if body.view().is_item() => {
                            crate::value::flat::deitemize_flat_operand(&raw)
                        }
                        _ => raw,
                    };
                    // `Seq.new($iterator)` holds nothing until it is read, and
                    // `List.STORE` reads all of it (#23381).
                    // A lazy one is the declared array's already.
                    let mut taken = false;
                    if let ValueView::Seq(body) = raw.view() {
                        let body = std::sync::Arc::clone(&body);
                        taken = body.is_consumed();
                        if !taken {
                            self.pull_seq_values(&body)?;
                        }
                    }
                    match raw.view() {
                        _ if taken => {}
                        ValueView::Instance { .. } | ValueView::Mixin(..) => {
                            if let Some(items) = self.try_iterable_instance_items(&raw)? {
                                raw_list = Some(Value::array(items));
                            }
                        }
                        ValueView::Seq(..)
                        | ValueView::LazyList(..)
                        | ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. } => {
                            if let ValueView::Array(items, _) =
                                crate::runtime::coerce_to_array(raw.clone()).view()
                            {
                                raw_list = Some(Value::array(items.to_vec()));
                            }
                        }
                        _ => {}
                    }
                }
                if let Some(current) = self.read_var_trait_target(code, eff_slot, &name_str)
                    && let ValueView::Array(items, _) = current.view()
                {
                    let list = raw_list.unwrap_or_else(|| {
                        Value::array_with_kind(items.clone(), crate::value::ArrayKind::List)
                    });
                    if !self.write_var_trait_target(code, eff_slot, &name_str, list.clone()) {
                        self.set_env_with_main_alias(&name_str, list);
                    }
                }
                self.lexicals
                    .mark_readonly_with(name, crate::ast::ReadonlyKind::ImmutableValue);
                self.record_readonly_on_own_binding(
                    code,
                    name,
                    crate::ast::ReadonlyKind::ImmutableValue,
                );
                return Ok(());
            }
            let is_buf_trait = matches!(
                trait_name.as_str(),
                "Buf"
                    | "Blob"
                    | "buf"
                    | "blob"
                    | "buf8"
                    | "buf16"
                    | "buf32"
                    | "buf64"
                    | "blob8"
                    | "blob16"
                    | "blob32"
                    | "blob64"
                    | "utf8"
            ) || trait_name.starts_with("Buf[")
                || trait_name.starts_with("Blob[");
            if is_buf_trait {
                if has_arg {
                    self.stack.pop(); // discard unused arg
                }
                let buf_type = match trait_name.as_str() {
                    "buf" | "blob" => {
                        let resolved = self
                            .call_function("EVAL", vec![Value::str(trait_name.clone())])
                            .ok()
                            .or_else(|| self.get_env_with_main_alias(&trait_name))
                            .or_else(|| self.locals_get_by_name(code, &trait_name));
                        match resolved.as_ref().map(Value::view) {
                            Some(ValueView::Package(sym)) => Value::package(sym),
                            Some(ValueView::Scalar(inner)) => match inner.view() {
                                ValueView::Package(sym) => Value::package(sym),
                                _ => Value::package(crate::symbol::Symbol::intern(
                                    if trait_name == "buf" { "Buf" } else { "Blob" },
                                )),
                            },
                            _ => Value::package(crate::symbol::Symbol::intern(
                                if trait_name == "buf" { "Buf" } else { "Blob" },
                            )),
                        }
                    }
                    _ => Value::package(crate::symbol::Symbol::intern(&trait_name)),
                };
                // Get current value, convert to buf.
                // The value might be an Array (from the initializer) or already
                // a Buf/Blob Instance (if SetLocal coerced through an old Buf
                // container in the same slot, e.g. in a loop redeclaration).
                let current = self
                    .read_var_trait_target(code, eff_slot, name)
                    .unwrap_or(Value::NIL);
                let items = match current.view() {
                    ValueView::Array(items, ..) => items
                        .iter()
                        .map(|v| Value::int(crate::runtime::to_int(v)))
                        .collect(),
                    ValueView::Instance { attributes, .. } => {
                        // Extract items from an existing Buf/Blob instance
                        crate::value::value_buf::with_buf_elems(&attributes, |items| {
                            items
                                .iter()
                                .map(|v| Value::int(crate::runtime::to_int(v)))
                                .collect::<Vec<Value>>()
                        })
                        .unwrap_or_default()
                    }
                    _ => Vec::new(),
                };
                let buf = self.try_compiled_method_or_interpret(buf_type, "new", items)?;
                let name_str = name.to_string();
                if !self.write_var_trait_target(code, eff_slot, &name_str, buf.clone()) {
                    self.set_env_with_main_alias(&name_str, buf);
                }
                return Ok(());
            }
        }

        // Handle `is Map` on hash variables: register the hash as a Map type
        // and mark it read-only (Maps are immutable in Raku).
        if name.starts_with('%') && trait_name == "Map" {
            if has_arg {
                self.stack.pop(); // discard unused trait argument
            }
            let name_str = name.to_string();
            // A Map holds its values bare, so `Map.STORE` keeps a `Nil` value
            // as `Nil`, and a value that is a container (`a => $x`) as that
            // container. The declaration's hash assignment ran first and put
            // each value in a Hash container of its own, which turned a `Nil`
            // into `Any` (`my %type is Map = a => Nil; %type<a> =:= Nil`,
            // #12478): take those entries from the initializer, as `Map.new`
            // would.
            // Register container type metadata with declared_type "Map"
            if let Some(container) = self.read_var_trait_target(code, eff_slot, &name_str) {
                // Hashes embed metadata in `HashData`; store the tagged value
                // back into both the local slot and env.
                let tagged = self.map_of_stored_hash(container, stashed_init.as_ref());
                if !self.write_var_trait_target(code, eff_slot, &name_str, tagged.clone()) {
                    self.set_env_with_main_alias(&name_str, tagged);
                }
            }
            return Ok(());
        }

        // Handle `is BagHash`, `is SetHash`, `is MixHash`, `is Bag`, `is Set`, `is Mix`
        // (and parameterized versions like `is Set[Int]`, `is Bag[Str]`)
        // on aggregate variables: the explicit type selects the container
        // regardless of the variable's sigil.
        if name.starts_with(['%', '@']) {
            let base_trait = trait_name.split('[').next().unwrap_or(&trait_name);
            let is_hash_like_trait = matches!(
                base_trait,
                "BagHash" | "SetHash" | "MixHash" | "Bag" | "Set" | "Mix"
            );
            if is_hash_like_trait {
                if has_arg {
                    self.stack.pop(); // discard unused trait argument
                }
                let name_str = name.to_string();
                // Check if the variable already has initial values from the declaration.
                // If so, construct the QuantHash from those values instead of creating
                // an empty one. This handles `my %h is Bag = <a b b c>`.
                let current_val = self.read_var_trait_target(code, eff_slot, &name_str);
                // ADR-0058: `my %r is SetHash = %h.map: {...}` binds the Seq
                // into the slot BEFORE this trait runs (the declaration emits
                // `MarkBindContext; SetLocal`, so `exec_set_local_op_inner`'s
                // `@`/`%` reify is skipped), and the coercion below reads the
                // elements through pure code. Run the callback first.
                if let Some(v) = current_val.as_ref() {
                    self.reify_map_grep_seq(v)?;
                }
                // `my %s is SetHash = Int`: no `STORE` takes an undefined list.
                if let Some(init) = stashed_init
                    .as_ref()
                    .filter(|init| matches!(init.view(), ValueView::Nil | ValueView::Package(_)))
                {
                    let empty = self.try_compiled_method_or_interpret(
                        Value::array(Vec::new()),
                        base_trait,
                        Vec::new(),
                    )?;
                    crate::runtime::quanthash_store::refuse_undefined_store(Some(&empty), init)?;
                }
                let has_init_values = match current_val.as_ref().map(Value::view) {
                    Some(ValueView::Hash(h)) => !h.is_empty(),
                    Some(ValueView::Array(a, _)) => !a.is_empty(),
                    // A Seq/Slip initializer (e.g. `is SetHash = %h.map: {...}`)
                    // must be coerced, not treated as "no initializer".
                    Some(ValueView::Seq(s)) => !s.is_empty(),
                    Some(ValueView::Slip(s)) => !s.is_empty(),
                    Some(ValueView::LazyList(_)) => true,
                    // Already converted to a QuantHash by type constraint coercion
                    Some(ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _)) => {
                        true
                    }
                    Some(ValueView::Nil) | Some(ValueView::Package(_)) | None => false,
                    // A scalar initializer — `my %s is SetHash = <a>` (a single
                    // angle-quoted word is a Str, not a List), a Pair, an Int
                    // weight, ... — is an init value to coerce; treating it as
                    // "no initializer" would overwrite the slot with an EMPTY
                    // QuantHash and silently drop the initialization.
                    Some(_) => true,
                };
                let mut instance = if has_init_values {
                    let init_val = current_val.unwrap();
                    // If already the target QuantHash type, use it directly
                    let already_target = matches!(
                        (init_val.view(), base_trait),
                        (ValueView::Mix(_, _), "MixHash" | "Mix")
                            | (ValueView::Bag(_, _), "BagHash" | "Bag")
                            | (ValueView::Set(_, _), "SetHash" | "Set")
                    );
                    if already_target {
                        // Ensure mutability flag matches the trait
                        let mutable = matches!(base_trait, "MixHash" | "BagHash" | "SetHash");
                        init_val.quanthash_with_mutability(mutable)
                    } else {
                        // Convert initial values to the target QuantHash type
                        self.try_compiled_method_or_interpret(init_val, base_trait, vec![])?
                    }
                } else {
                    let type_obj = Value::package(crate::symbol::Symbol::intern(base_trait));
                    self.try_compiled_method_or_interpret(type_obj, "new", vec![])?
                };
                // Type check for parameterized QuantHash (e.g. Mix[Int], Set[Str])
                // and store typed original_keys so .keys returns typed values
                if let Some((_, constraint)) =
                    crate::ast::keyed_hash::split_last_arguments(&trait_name)
                {
                    instance = self.typed_quanthash_elements(instance, constraint)?;
                }
                // Embed container type metadata so assignment operations
                // know to coerce back to BagHash/SetHash/etc.
                let info = crate::runtime::ContainerTypeInfo {
                    value_type: String::new(),
                    key_type: None,
                    declared_type: Some(trait_name.clone()),
                };
                let instance = self.tag_container_metadata(instance, info);
                if !self.write_var_trait_target(code, eff_slot, &name_str, instance.clone()) {
                    self.set_env_with_main_alias(&name_str, instance);
                }
                // Set type constraint so future assignments are coerced correctly
                self.vm_set_var_type_constraint(&name_str, Some(trait_name.clone()));
                // ADR-0039 slice 2: that registration re-tags `env`'s value via
                // `register_var_container_type_metadata` ->
                // `tag_container_metadata` -> `Gc::make_mut`, which COPIES a
                // node whose only other holder is the slot written just above.
                // `env` therefore ends up on the tagged copy while the slot
                // keeps the untagged original — invisible while `%h` reads
                // resolve by name, wrong the moment they resolve through the
                // slot (`my %h is MixHash = ...; %h<a>--`). Read `env` back and
                // re-store it.
                //
                // Two neighbouring repairs were measured and are WRONG. Making
                // `register_var_container_type_metadata` itself store
                // identity-preservingly breaks `t/typed-bind-recursion.t`: a
                // call frame's flattened env carries the caller's same-named
                // entry, so a recursive `my @ret := Array[T].new` re-tags the
                // CALLER's container, and restricting it to the frame's own
                // overlay does not help. Moving the registration to run BEFORE
                // the trait's own stores breaks `t/quanthash-hyper-funcop.t`,
                // `t/pairs-element-container.t` and
                // `t/quanthash-declared-init-identity.t`.
                //
                // A celled binding needs nothing: the cell IS the identity and
                // both halves already share it.
                if let Some(tagged) = self.env().get(&name_str).cloned()
                    && !tagged.is_container_ref()
                    && let Some(s) = self.resolve_local_slot(code, eff_slot, &name_str)
                    && !self.locals[s].is_container_ref()
                {
                    self.locals[s] = tagged;
                }
                return Ok(());
            }
        }

        // For array/hash variables whose trait is `Array[X]` or `List[X]` itself,
        // propagate the element type constraint so .of works correctly. A class
        // inheriting one is instantiated below, and its storage has the type.
        if (name.starts_with('@') || name.starts_with('%'))
            && !self.types.registry().classes.contains_key(&trait_name)
        {
            let element_type = self.types.find_parameterized_container_parent(&trait_name);
            if let Some(et) = element_type {
                if has_arg {
                    self.stack.pop(); // discard unused trait argument
                }
                if self.name_retyped_container(code, (name, slot), &trait_name, &et) {
                    return Ok(());
                }
                let name_str = name.to_string();
                let info = crate::runtime::Interpreter::parse_container_constraint(&name_str, &et);
                self.vm_set_var_type_constraint(&name_str, Some(et));
                // The registration re-tags `env`'s value only (see the quant
                // hash trait above); the variable's own slot must carry the
                // element type too, because `Array.of` reads the descriptor the
                // value carries. A slot promoted to a shared cell (a closure
                // captures the variable) is tagged inside the cell.
                if let Some(s) = self.resolve_local_slot(code, eff_slot, &name_str) {
                    let cell = match self.locals[s].view() {
                        ValueView::ContainerRef(cell) => Some(cell.clone()),
                        _ => None,
                    };
                    if let Some(cell) = cell {
                        let inner = cell.load();
                        let tagged = self.tag_container_metadata(inner, info);
                        cell.store(tagged);
                    } else if let Some(tagged) = self.env().get(&name_str).cloned()
                        && !tagged.is_container_ref()
                    {
                        self.locals[s] = tagged;
                    }
                }
                return Ok(());
            }
        }

        // `my @a is Alias` / `my %h is Alias` where `Alias` is a `constant`
        // bound to a type object (`my constant Rounded = Array::Rounded;` — the
        // standard "give a verbosely-named class a short name" packaging idiom,
        // and the shape an `is export`ed alias arrives in downstream). The trait
        // name is baked into the constant pool exactly as written, so every
        // registry probe below misses it and the variable silently kept the base
        // container type.
        //
        // Resolved HERE, below every built-in variable trait (`default`, `rw`,
        // ...), and not beside `lexical_env_remap_name` at the top: those names
        // reach this op the same way, and an unrelated lexical can bind one of
        // them to a type object (`my $default = Int` aliases the bare name
        // `default`), which would rename the built-in trait out from under its
        // own branch — the trap that guard was added for.
        let trait_name = match self.trait_name_through_constant_alias(&trait_name) {
            Some(aliased) => aliased,
            None => trait_name,
        };

        // `my %h is M[Int]` of a `class M is Hash` ties to a class like any other.
        self.types
            .register_written_parameterized_subclass(&trait_name);

        if declared.is_some() && self.class_takes_no_type(&trait_name) {
            return Err(RuntimeError::new(
                "Cannot find method 'parameterize' on object of type Perl6::Metamodel::ClassHOW",
            ));
        }

        // `my @a is CustomClass` names the class/role of the positional
        // container. Raku ties an `@` variable to ANY class named by `is` —
        // the `@` sigil supplies the positional semantics. Classes that
        // inherit Array use their constructor to populate the backing array;
        // custom containers use STORE. A class with neither protocol still
        // gets the Foo.new binding, and its first initializer store is then
        // rejected as an immutable value.
        // A user-declared `STORE` names the custom-container protocol
        // (`Language/subscripts.rakudoc`'s `my @string is DNA = 'GAATCC'`), which
        // is what `@`-sigil ties use in real Raku: the variable is bound to
        // `Type.new` (NO arguments) and the *declaration's own initializer* is
        // then fed through `STORE(list, :INITIALIZE)`. That is a different
        // protocol from the `Foo.new(|@values)` constructor call below, which
        // only fits the `class Foo is Array[Str] {}` native-subclass style that
        // has no `STORE` of its own.
        let at_sigil_user_store =
            name.starts_with('@') && self.has_user_method_including_role(&trait_name, "STORE");
        if name.starts_with('@')
            && (self.types.registry().classes.contains_key(&trait_name)
                || self.types.registry().roles.contains_key(&trait_name))
        {
            if has_arg {
                self.stack.pop();
            }
            let name_str = name.to_string();
            // Gather any initializer values (`my @a is Foo = <a b c d e>`
            // assigns the initializer before this trait op runs) as a flat
            // positional list, matching `Foo.new(|@values)`.
            let init_source = self
                .read_var_trait_target(code, slot, &name_str)
                .or_else(|| self.get_env_with_main_alias(&name_str));
            let store_arg = custom_container_store_arg(stashed_init, init_source.clone());
            let is_array_subclass = self
                .types
                .class_mro(&trait_name)
                .iter()
                .any(|n| *n == crate::sym!("Array"));
            let init_values: Vec<Value> = match init_source.as_ref().map(Value::view) {
                Some(ValueView::Array(a, _)) if !a.is_empty() => a.iter().cloned().collect(),
                Some(ValueView::Seq(s)) if !s.is_empty() => s.iter().cloned().collect(),
                Some(ValueView::Slip(s)) if !s.is_empty() => s.iter().cloned().collect(),
                _ => Vec::new(),
            };
            let type_obj = Value::package(crate::symbol::Symbol::intern(&trait_name));
            if at_sigil_user_store {
                let instance = self.try_compiled_method_or_interpret(type_obj, "new", vec![])?;
                // Bind first, then STORE through the bound variable, so the
                // mutating dispatch resolves `self` to the instance the variable
                // now holds — the same ordering the `%`-sigil block below uses.
                if !self.write_var_trait_target(code, eff_slot, &name_str, instance.clone()) {
                    self.set_env_with_main_alias(&name_str, instance.clone());
                }
                if let Some(list_arg) = store_arg {
                    let stored = self.try_compiled_method_or_interpret(
                        instance.clone(),
                        "STORE",
                        vec![list_arg, Value::pair("INITIALIZE".to_string(), Value::TRUE)],
                    )?;
                    // The user STORE may bind a captured-outer lexical by name
                    // (`$list := values.List`); pull that back into the caller slot.
                    self.drain_and_reconcile_after_cached_call(code);
                    let bound = if crate::vm::vm_var_assign_local::is_tie_bindable(&stored) {
                        stored
                    } else {
                        instance
                    };
                    if !self.write_var_trait_target(code, eff_slot, &name_str, bound.clone()) {
                        self.set_env_with_main_alias(&name_str, bound);
                    }
                }
                return Ok(());
            }
            if is_array_subclass {
                let type_obj = self
                    .typed_tie_class(&trait_name, declared.as_deref())
                    .unwrap_or(type_obj);
                let instance =
                    self.try_compiled_method_or_interpret(type_obj, "new", init_values)?;
                if !self.write_var_trait_target(code, eff_slot, &name_str, instance.clone()) {
                    self.set_env_with_main_alias(&name_str, instance);
                }
                return Ok(());
            }
            let instance = self.try_compiled_method_or_interpret(type_obj, "new", vec![])?;
            if !self.write_var_trait_target(code, eff_slot, &name_str, instance.clone()) {
                self.set_env_with_main_alias(&name_str, instance.clone());
            }
            if store_arg.is_some() {
                return Err(self.assignment_ro_error_for(instance));
            }
            return Ok(());
        }

        // `my %h is CustomClass` names the class/role of the associative
        // container. Raku ties a `%` variable to ANY class named by `is` — the
        // `%` sigil supplies the associative semantics. A class with no STORE
        // still receives the Foo.new binding, but an initializer store is
        // rejected as immutable.
        // A *role* names a tie just as well as a class (`my %h is TypeConverter`):
        // raku puns it, and `Value::package(name).new` already takes the punning
        // path a role-typed attribute (`has %.C is TypeConverter`) uses. The
        // method probes must look in the role registry too — the class MRO does
        // not reach a bare role's own methods.
        if name.starts_with('%')
            && (self.types.registry().classes.contains_key(&trait_name)
                || self.types.registry().roles.contains_key(&trait_name))
        {
            if has_arg {
                self.stack.pop();
            }
            let name_str = name.to_string();
            // The declaration's own initializer (`my %h is Foo = @pairs` assigns
            // it before this trait op runs). Prefer the raw pre-coercion RHS the
            // compiler stashed; fall back to the coerced slot value.
            let init_source = self
                .read_var_trait_target(code, slot, &name_str)
                .or_else(|| self.get_env_with_main_alias(&name_str));
            let store_arg = custom_container_store_arg(stashed_init, init_source);
            let type_obj = Value::package(crate::symbol::Symbol::intern(&trait_name));
            // A role whose type parameters all have defaults (`role R[::T = Int]`)
            // is punned with those defaults bound, as `R.new` does; `new` on the
            // unspecialized type object left the capture to whatever was in scope.
            let type_obj = self
                .default_parametric_role_pun(&type_obj)?
                .unwrap_or(type_obj);
            let is_hash_subclass = self
                .types
                .class_mro(&trait_name)
                .iter()
                .any(|class| *class == crate::sym!("Hash"));
            let type_obj = if is_hash_subclass {
                self.typed_tie_class(&trait_name, declared.as_deref())
                    .unwrap_or(type_obj)
            } else {
                type_obj
            };
            let instance = self.try_compiled_method_or_interpret(type_obj, "new", vec![])?;
            // Computed after `new`: a bare role (`role R is Hash`) is punned by
            // `new`, and only the punned class's MRO reaches `Hash`.
            let role_is_hash = self
                .types
                .registry()
                .role_associative_base(&trait_name)
                .is_some();
            let has_store = role_is_hash
                || self
                    .types.class_mro(&trait_name)
                    .iter()
                    .any(|n| *n == crate::sym!("Hash") || *n == crate::sym!("Map"))
                // A QuantHash subclass (`my %b is AccountableBagHash = ...`)
                // is populated through the same `STORE(list, :INITIALIZE)`
                // protocol, delegated to its `__baggy_data__` backing store —
                // see `vm_baggy_subclass_delegate.rs`.
                || self.quanthash_base_kind(&trait_name).is_some()
                || self.has_user_method_including_role(&trait_name, "STORE");
            // Bind the instance to the variable first, then STORE the initializer
            // through the bound variable so the mutating dispatch resolves `self`
            // to the same instance the variable now holds.
            if !self.write_var_trait_target(code, eff_slot, &name_str, instance.clone()) {
                self.set_env_with_main_alias(&name_str, instance.clone());
            }
            if has_store {
                if let Some(list_arg) = store_arg {
                    // Pass the initializer as a single positional list (not as
                    // separate Pair args, which STORE's signature would bind as
                    // *named* arguments); STORE's slurpy `*@values` flattens it.
                    // Raku passes `:INITIALIZE` on the *declaration* assignment
                    // (`my %h is Foo = ...`) but NOT on a later `%h = ...`
                    // reassignment, so a write-once tie can distinguish the initial
                    // population from a forbidden overwrite (WriteOnceHash's STORE
                    // gates on `:$INITIALIZE`). A STORE that ignores it absorbs the
                    // extra named arg through its implicit `*%_`.
                    let stored = self.try_compiled_method_or_interpret(
                        instance.clone(),
                        "STORE",
                        vec![list_arg, Value::pair("INITIALIZE".to_string(), Value::TRUE)],
                    )?;
                    // The user STORE may bind a captured-outer lexical by name
                    // (`$list := values.List`); pull that back into the caller slot.
                    self.drain_and_reconcile_after_cached_call(code);
                    let bound = if crate::vm::vm_var_assign_local::is_tie_bindable(&stored) {
                        stored
                    } else {
                        instance
                    };
                    if !self.write_var_trait_target(code, eff_slot, &name_str, bound.clone()) {
                        self.set_env_with_main_alias(&name_str, bound);
                    }
                }
            } else if store_arg.is_some() {
                return Err(self.assignment_ro_error_for(instance));
            }
            return Ok(());
        }

        // The built-in answer for a trait no user handler claims. In Raku the
        // built-in `trait_mod:<is>` candidates live in the same multi as any
        // user-declared one, so a user candidate that does not match simply
        // does not consume the trait; this is what that fallback means here.
        fn unknown_variable_trait(trait_name: &str) -> Option<RuntimeError> {
            // For uppercase type-like traits (e.g. `is Map`, `is Set`), silently
            // accept them even if trait_mod:<is> is not defined. These are type
            // container traits that may not have runtime trait_mod:<is> handlers.
            if trait_name.starts_with(|c: char| c.is_ascii_uppercase())
                || trait_name.starts_with("array[")
            {
                return None;
            }
            // `is TYPE` makes the container, which a native type cannot.
            if trait_name == "array" {
                return Some(RuntimeError::new("array *must* be parameterized"));
            }
            if crate::runtime::native_types::is_native_int_type(trait_name)
                || matches!(trait_name, "num" | "num32" | "num64" | "str")
            {
                return Some(RuntimeError::new("Cannot instantiate a native type"));
            }
            Some(RuntimeError::from_compile_error(
                crate::ast::compile_error::CompileError::unknown_variable_trait(trait_name),
            ))
        }

        // `my $x does TYPE`: `trait_mod:<does>(Variable, TYPE)` (#25008).
        let does_type = crate::ast::routine_trait::does_type(&trait_name).map(str::to_string);
        // `my $x will NAME BLOCK`: `trait_mod:<will>(Variable, BLOCK, :NAME)`.
        let will_phase = crate::ast::routine_trait::will_phase(&trait_name).map(str::to_string);
        let handler = match (&does_type, &will_phase) {
            (Some(_), _) => crate::ast::var_does::HANDLER,
            (_, Some(_)) => "trait_mod:<will>",
            _ => "trait_mod:<is>",
        };
        let unknown = || match &will_phase {
            Some(phase) => Some(crate::runtime::unknown_traits::unknown_trait_error(
                "will",
                phase,
                " variable",
            )),
            None => unknown_variable_trait(&trait_name),
        };
        if does_type.is_none() && !self.has_trait_mod_handler(handler) {
            match unknown() {
                Some(err) => return Err(err),
                None => {
                    if has_arg {
                        self.stack.pop();
                    }
                    return Ok(());
                }
            }
        }
        let trait_value = if has_arg {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::TRUE
        };
        // The handler's `$v.var` is the scalar's container (#21391).
        self.cell_scalar_for_user_trait(code, slot, name);
        // Gather the declaration's own initializer value BEFORE any trait
        // dispatch below can replace it (the compiler always emits the
        // initializer's `SetLocal` before this trait op runs — see
        // compiler/stmt.rs ~1709-1719). If the trait handler below mixes in a
        // role with a `STORE` method (e.g. `Hash::Restricted`'s `is
        // restricted`, via `trait_mod:<does>` called from *inside* the
        // handler), this raw value is re-fed through that STORE afterwards
        // (see `refeed_store_after_var_trait`), matching real Raku's
        // declaration-time dispatch.
        let init_source_for_store = self
            .read_var_trait_target(code, slot, name)
            .or_else(|| self.get_env_with_main_alias(name));
        let target = self
            .read_var_trait_target(code, slot, name)
            .or_else(|| self.get_env_with_main_alias(name))
            .unwrap_or(Value::NIL);
        // CARRIER: `.VAR` pseudo-method + `trait_mod:<is>` metaprogramming hook
        // (reflective container object + user trait handler). See ledger §C.
        let var_obj = loan_env!(
            self,
            call_method_mut_with_values(name, target, "VAR", vec![])
        )?;
        // A variable trait handler receives the reflective `Variable` object,
        // not the ordinary `Array`/`Hash` descriptor returned by `.VAR` for
        // user code. Keep the descriptor's live target metadata, but give it
        // the type that selects `trait_mod:<does>(Variable:D, ...)` and makes
        // `v.^name` agree with Rakudo. The existing `var` dispatch uses
        // `__mutsu_var_target` to turn this object back into a live VarRef.
        let var_obj = match var_obj.view() {
            ValueView::Instance { attributes, .. } => {
                Value::make_instance(crate::sym!("Variable"), attributes.as_map().clone())
            }
            _ => var_obj,
        };
        // The handler's `$v.var` is the cell `cell_scalar_for_user_trait` gave
        // the scalar above. A handler that cannot see the variable by name (an
        // `our` scalar of a package body, read from a handler declared outside
        // it) reaches it through the `Variable` object, which must therefore
        // carry the cell, not a snapshot of what it holds: each `$v.var` then
        // answers the same container (#21984).
        if !name.starts_with(['@', '%', '&'])
            && let ValueView::Instance { attributes, .. } = var_obj.view()
            && let Some(cell) = self
                .read_local_slot_or_name(code, slot, name)
                .filter(Value::is_container_ref)
        {
            attributes.insert("__mutsu_var_value", cell);
        }
        let trait_arguments = match (&does_type, &will_phase) {
            (Some(_), _) => vec![trait_value.clone()],
            (_, Some(phase)) => vec![trait_value.clone(), Value::pair(phase.clone(), Value::TRUE)],
            _ => vec![Value::pair(trait_name.clone(), trait_value.clone())],
        };
        let core_mixin = does_type.is_some().then(|| (var_obj.clone(), trait_value));
        // Arm the trait_mod writeback relay (`runtime::mod`'s
        // `TraitWritebackCapture` `key`/`value`) so that a mixin performed via
        // `trait_mod:<does>(v, role)` — called as a plain function from
        // *inside* the `trait_mod:<is>` handler below, e.g. `Hash::Restricted`'s
        // `restricted` trait — propagates back to this variable, not just to
        // the handler's own local. Same relay the Routine-`is`-trait case in
        // `registration_sub.rs` already uses, now generalized to the Variable
        // case (see `vm_trait_mod_does_ops::apply_trait_mod_does`, which is
        // where the relay actually gets armed-into).
        let saved_writeback_key = self.types.trait_capture.key.take();
        self.types.trait_capture.key = Some(name.to_string());
        // The handler runs as at compile time, where `$*PACKAGE` is the
        // package the declaration is in (`GLOBAL` at the top level).
        let package = self.current_package();
        let saved_package_var = self.bind_trait_package(&package);
        let call_result = self.at_trait_time(|vm| {
            let mut args = vec![var_obj];
            args.extend(trait_arguments);
            let answer = match vm.try_imported_trait_mod(handler, &args) {
                Some(result) => Some(result),
                None if core_mixin.is_none() || vm.has_trait_mod_handler(handler) => {
                    Some(vm.vm_call_function(handler, args))
                }
                None => None,
            };
            match (answer, core_mixin) {
                // No candidate of the program's own takes it: CORE mixes the
                // role into the variable.
                (Some(Err(e)), Some((variable, role))) if Self::is_trait_mod_no_candidate(&e) => {
                    vm.apply_trait_mod_does(variable, role)
                }
                (None, Some((variable, role))) => vm.apply_trait_mod_does(variable, role),
                (Some(answer), _) => answer,
                (None, None) => Ok(Value::NIL),
            }
        });
        self.restore_trait_package(saved_package_var);
        self.types.trait_capture.key = saved_writeback_key;
        let mixin_writeback = self.types.trait_capture.value.take();
        match call_result {
            Ok(_) => {
                // A role mixed into the reflective `Variable` object itself
                // (`$v does R`) is not a mixin of the variable it reflects.
                if let Some(mixed) = mixin_writeback.filter(|m| !Self::is_mixed_variable_object(m))
                {
                    let name_owned = name.to_string();
                    if !self.write_var_trait_target(code, eff_slot, &name_owned, mixed.clone()) {
                        self.set_env_with_main_alias(&name_owned, mixed);
                    }
                }
                self.refeed_store_after_var_trait(code, eff_slot, name, init_source_for_store)?;
                Ok(())
            }
            // No user candidate accepted this trait. `Test.rakumod` exports
            // `multi sub trait_mod:<is>(Routine:D, :$test-assertion!)`, so
            // merely importing `Test` used to turn every unrecognised variable
            // trait into X::Multi::NoMatch instead of X::Comp::Trait::Unknown.
            // A dispatch failure raised from *inside* a handler that did match
            // is a real error and still propagates — this only catches the
            // no-candidate verdict for `trait_mod:<is>` itself.
            Err(e) if Self::is_no_candidate_of(&e, handler) => match unknown() {
                Some(err) => Err(err),
                None => Ok(()),
            },
            Err(e) => Err(e),
        }
    }

    /// Whether `value` is the reflective `Variable` object of a variable trait
    /// handler with a role mixed in.
    // Cost: O(1).
    pub(crate) fn is_mixed_variable_object(value: &Value) -> bool {
        let ValueView::Mixin(inner, _) = value.view() else {
            return false;
        };
        matches!(
            inner.view(),
            ValueView::Instance { class_name, .. } if class_name == crate::sym!("Variable")
        )
    }

    /// Generalizes the `is ClassName` STORE-re-feed compensation above
    /// (~500-559) to the generic `trait_mod:<is>`-dispatched custom-trait
    /// case: that block only fires when the trait name IS ITSELF a
    /// registered class/role (`self.registry().classes`/`roles.contains_key`),
    /// which never matches a user-declared custom trait like
    /// `Hash::Restricted`'s `is restricted` — a multi candidate that mixes a
    /// role into the variable indirectly via `trait_mod:<does>` (see
    /// `vm_trait_mod_does_ops::apply_trait_mod_does`).
    ///
    /// If the value now bound to the variable is a `Mixin` whose composed
    /// role(s) declare a public `STORE` method, re-feed the declaration's
    /// own initializer value (`init_source`, gathered by the caller BEFORE
    /// any trait dispatch ran) through that `STORE` with `:INITIALIZE`,
    /// mirroring real Raku's declaration-time dispatch. The underlying
    /// container was already populated by the compiler's plain `SetLocal`
    /// before this trait op ran, so this call exists for the role's STORE
    /// side effects (e.g. auto-populating role state from the initial
    /// data) — the result is only written back when it is itself
    /// tie-bindable (mirrors `tied_store_dispatch`'s own fallback), so a
    /// `STORE` that merely `callsame`s into an untracked default (returning
    /// Nil) leaves the already-correct container value untouched.
    fn refeed_store_after_var_trait(
        &mut self,
        code: &CompiledCode,
        eff_slot: Option<u32>,
        name: &str,
        init_source: Option<Value>,
    ) -> Result<(), RuntimeError> {
        let init_values: Vec<Value> = match init_source.as_ref().map(Value::view) {
            Some(ValueView::Hash(h)) if !h.is_empty() => hash_items_as_pairs(&h),
            Some(ValueView::Array(a, _)) if !a.is_empty() => a.iter().cloned().collect(),
            Some(ValueView::Seq(s)) if !s.is_empty() => s.iter().cloned().collect(),
            Some(ValueView::Slip(s)) if !s.is_empty() => s.iter().cloned().collect(),
            _ => Vec::new(),
        };
        if init_values.is_empty() {
            return Ok(());
        }
        let current = self
            .read_var_trait_target(code, eff_slot, name)
            .or_else(|| self.get_env_with_main_alias(name));
        let Some(current) = current else {
            return Ok(());
        };
        let has_store = match current.view() {
            ValueView::Mixin(_, mixins) => mixins.keys().any(|k| {
                k.strip_prefix("__mutsu_role__").is_some_and(|role_name| {
                    self.has_user_method_including_role(role_name, "STORE")
                })
            }),
            _ => false,
        };
        if !has_store {
            return Ok(());
        }
        let list_arg = Value::array(init_values);
        let stored = self.try_compiled_method_or_interpret(
            current,
            "STORE",
            vec![list_arg, Value::pair("INITIALIZE".to_string(), Value::TRUE)],
        )?;
        // The user STORE may bind a captured-outer lexical by name
        // (`$list := values.List`); pull that back into the caller slot.
        self.drain_and_reconcile_after_cached_call(code);
        if crate::vm::vm_var_assign_local::is_tie_bindable(&stored) {
            let name_owned = name.to_string();
            if !self.write_var_trait_target(code, eff_slot, &name_owned, stored.clone()) {
                self.set_env_with_main_alias(&name_owned, stored);
            }
        }
        Ok(())
    }

    /// Call `trait_mod:<is>` the way a class or role declaration does. The
    /// by-name search misses a candidate that a module's own `use` imported
    /// into that module's compunit (the import lives in the module-scope
    /// lexicals, which `&trait_mod:<is>` resolves through), and when other
    /// candidates ARE visible (a `use NativeCall` in a method body brings its
    /// own) it finds those and none matches: on a no-candidate answer, try
    /// that code object, so `class X is Singleton` inside a module that
    /// `use`s the trait's provider reaches the provider's `trait_mod:<is>`
    /// (Pop, #15827). A second no-candidate answer returns the first error.
    // Cost: the dispatch of the trait candidates, twice on the fallback, plus
    // one selection over an imported dispatcher's candidates when there is one.
    pub(crate) fn vm_call_trait_mod_is(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        // A block-scoped `use` binds an imported trait family in the block's
        // set (ADR-8751): its candidates go first, the by-name dispatch takes
        // a trait none of them accepts.
        if let Some(result) = self.try_lexical_trait_mod("trait_mod:<is>", &args) {
            return result;
        }
        match self.at_trait_time(|vm| vm.vm_call_function("trait_mod:<is>", args.clone())) {
            Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                // The same resolution `&trait_mod:<is>` gets (module-scope
                // lexicals included).
                let code = self.resolve_code_var_unshadowed("trait_mod:<is>");
                if code.is_nil() {
                    return Err(err);
                }
                match self.vm_call_sub_value(code, args) {
                    Err(second) if Self::is_trait_mod_no_candidate(&second) => Err(err),
                    other => other,
                }
            }
            other => other,
        }
    }

    /// Whether `e` is the "none of these signatures matches" verdict for
    /// `trait_mod:<is>` itself, rather than an error from inside a handler.
    pub(crate) fn is_trait_mod_no_candidate(e: &RuntimeError) -> bool {
        Self::is_no_candidate_of(e, "trait_mod:<is>")
    }

    /// [`Self::is_trait_mod_no_candidate`] for the trait handler `handler`.
    // Cost: O(m), m = length of the message.
    pub(crate) fn is_no_candidate_of(e: &RuntimeError, handler: &str) -> bool {
        // The last: registered somewhere, but no candidate is visible to this
        // unit.
        [
            "No matching candidates for proto sub: ",
            "Cannot resolve caller ",
            "Unknown function: ",
        ]
        .iter()
        .any(|verdict| {
            e.message
                .match_indices(verdict)
                .any(|(at, _)| e.message[at + verdict.len()..].starts_with(handler))
        })
    }

    /// `my Str @a is Array[Int]` and `my %h{Int} is Hash[Int]`: the type of the
    /// declaration parameterizes the trait's class again, and it is the one
    /// that counts for elements and keys. Name the container
    /// `Array[Int][Str]` and answer whether the declaration has such a type.
    // Cost: O(n), n = length of the type names.
    fn name_retyped_container(
        &mut self,
        code: &CompiledCode,
        (name, slot): (&str, Option<u32>),
        trait_name: &str,
        of_trait: &str,
    ) -> bool {
        let Some(of) = self.declared_type_arguments(code, (name, slot)) else {
            return false;
        };
        if of == Self::type_arguments(of_trait) {
            return false;
        }
        let slot = slot.filter(|_| crate::compiler::shadow_slots_active());
        let Some(container) = self.read_var_trait_target(code, slot, name) else {
            return true;
        };
        let Some(mut info) = self.types.container_type_metadata(&container) else {
            return true;
        };
        info.declared_type = Some(format!("{trait_name}[{of}]"));
        let tagged = self.tag_container_metadata(container, info);
        if !self.write_var_trait_target(code, slot, name, tagged.clone()) {
            self.set_env_with_main_alias(name, tagged);
        }
        true
    }

    /// `my %h is Hash[Int,Str,Any]`: a missing key answers the third argument,
    /// which is part of the container's type.
    // Cost: O(n), n = length of the type name, plus the lookup of the variable.
    fn give_hash_type_default(
        &mut self,
        code: &CompiledCode,
        (name, slot): (&str, Option<u32>),
        trait_name: &str,
    ) {
        let type_name = crate::ast::keyed_hash::canonical_name(trait_name);
        let Some(default) = HashTypeArguments::of_type(&type_name).and_then(|args| args.default)
        else {
            return;
        };
        let default = self.type_arg_value_from_name(default);
        let slot = slot.filter(|_| crate::compiler::shadow_slots_active());
        let Some(container) = self.read_var_trait_target(code, slot, name) else {
            return;
        };
        let Some(mut info) = self.types.container_type_metadata(&container) else {
            return;
        };
        info.declared_type = Some(type_name.into_owned());
        let tagged = self.tag_container_metadata(container, info);
        let tagged = self.tag_container_default(tagged, default);
        if !self.write_var_trait_target(code, slot, name, tagged.clone()) {
            self.set_env_with_main_alias(name, tagged);
        }
    }

    /// The type of an `@` or `%` variable as type arguments: `Any{Int}` of
    /// `my %h{Int}` is `Any,Int`.
    // Cost: O(n), n = length of the type.
    fn type_arguments(of: &str) -> std::borrow::Cow<'_, str> {
        match crate::ast::keyed_hash::split(of) {
            Some((value, key)) => format!("{value},{key}").into(),
            None => of.into(),
        }
    }

    /// The type the declaration of an `@` or `%` variable gives its container,
    /// as type arguments: `Str` for `my Str @a`, `Any,Int` for `my %h{Int}`.
    /// `None` for one without a type. The key type is a fact of the hash the
    /// declaration made.
    // Cost: O(d + n), d = env tiers walked, n = length of the type names.
    fn declared_type_arguments(
        &mut self,
        code: &CompiledCode,
        (name, slot): (&str, Option<u32>),
    ) -> Option<String> {
        let of = self.var_type_constraint(name)?;
        let slot = slot.filter(|_| crate::compiler::shadow_slots_active());
        let key = self
            .read_var_trait_target(code, slot, name)
            .and_then(|container| self.types.container_type_metadata(&container))
            .and_then(|info| info.key_type);
        Some(match key {
            Some(key) => format!("{of},{key}"),
            None => of,
        })
    }

    /// Whether `class` cannot take the type of `my Int %h is Foo`: only an
    /// `Array`, a `Hash`, a `QuantHash`, and a class with a `^parameterize` of
    /// its own can.
    // Cost: O(m), m = length of the class's MRO.
    pub(crate) fn class_takes_no_type(&mut self, class: &str) -> bool {
        self.types.registry().classes.contains_key(class)
            && !self.types.class_mro(class).iter().any(|ancestor| {
                let head = ancestor.as_str();
                matches!(head.split('[').next().unwrap_or(head), "Array" | "Hash")
            })
            && self.quanthash_base_kind(class).is_none()
            && !self.has_user_method(class, "^parameterize")
    }

    /// The class a typed `my Str @a is Foo` ties to: `Foo[Str]`, as rakudo's
    /// `is` trait on a typed container parameterizes the class. A class with
    /// its own `^parameterize` builds `Foo[Str]` itself. `None` for a variable
    /// without an element type. `arguments` is the declaration's type
    /// ([`Self::declared_type_arguments`]).
    // Cost: O(1) lookups, plus one `^parameterize` call per spelling.
    fn typed_tie_class(&mut self, class: &str, arguments: Option<&str>) -> Option<Value> {
        let of = arguments?;
        if of == "Mu" || of == "Any" || of.contains('[') || class.ends_with(']') {
            return None;
        }
        let spelled = format!("{class}[{of}]");
        let built = if self.has_user_method(class, "^parameterize") {
            self.meta_parameterized_type(&spelled)
        } else {
            None
        };
        Some(built.unwrap_or_else(|| Value::package(crate::symbol::Symbol::intern(&spelled))))
    }

    /// Resolve an `is Alias` trait name that is a `constant` bound to a type
    /// object down to the class/role it names, or `None` when it is not one.
    /// See the call site in [`Self::exec_apply_var_trait_op`] for why this is
    /// deliberately narrow.
    fn trait_name_through_constant_alias(&mut self, trait_name: &str) -> Option<String> {
        // A curried role spelled in the trait (`my @a is Rake[Int,Str]`) ties
        // the variable to the role's pun, the class `Rake[Int,Str].new`
        // constructs through. Only plain type-name arguments are resolved here.
        // Checked before the registered-name early return: the concretization
        // itself can already be registered as a role under this very name.
        if let Some((base, args)) = Self::parse_parametric_type_name(trait_name)
            && (self.types.registry().roles.contains_key(&base)
                || self.types.registry().role_candidates.contains_key(&base))
            && args
                .iter()
                .all(|a| Self::is_builtin_type(a) || self.has_type(a))
        {
            let type_args: Vec<Value> = args
                .iter()
                .map(|a| Value::package(crate::symbol::Symbol::intern(a)))
                .collect();
            return self
                .ensure_parametric_role_pun_class(&base, &type_args)
                .ok()
                .flatten();
        }
        if self.types.registry().classes.contains_key(trait_name)
            || self.types.registry().roles.contains_key(trait_name)
        {
            return None;
        }
        // A local `constant Alias = SomeType` is a term (#9962).
        let bound = self
            .term_binding(trait_name)
            .or_else(|| self.get_env_with_main_alias(trait_name))?;
        // `constant RIS = Rake[Int,Str]; my @a is RIS` — the same pun.
        if let ValueView::ParametricRole {
            base_name,
            type_args,
        } = bound.view()
        {
            return self
                .ensure_parametric_role_pun_class(base_name.as_str(), type_args)
                .ok()
                .flatten();
        }
        let ValueView::Package(p) = bound.view() else {
            return None;
        };
        let aliased = p.resolve();
        if aliased == trait_name {
            return None;
        }
        (self.types.registry().classes.contains_key(&aliased)
            || self.types.registry().roles.contains_key(&aliased))
        .then_some(aliased)
    }
}

impl Interpreter {
    /// Whether `is TRAIT` ties a `%` variable to a user class or role, whose
    /// `STORE` reads the declaration's initializer.
    // Cost: O(1) registry lookups.
    pub(super) fn trait_ties_hash(&self, trait_name: &str) -> bool {
        let name = self.lexical_env_remap_name(crate::ast::unescape_user_trait(trait_name));
        let registry = self.types.registry();
        registry.classes.contains_key(&name) || registry.roles.contains_key(&name)
    }
}

/// The single positional argument a custom container's `STORE` receives for
/// a declaration initializer (`my @a is DNA = 'GAATCC'`).
///
/// Raku hands `STORE` the RHS *as written*: a plain scalar stays a scalar
/// (`STORE('GAATCC', :INITIALIZE)`), a comma list arrives as one list
/// (`STORE(('x','y'), :INITIALIZE)`), an Array, a Hash or a Seq as itself. `SetLocal`'s Array/Hash coercion
/// erases that distinction, so `StashVarDeclInit` keeps the raw RHS for
/// `ApplyVarTrait { raw_init: true }` and it is preferred here; `coerced` (the value read back out of the slot) is
/// the fallback for declarations that reach this op without a stash.
///
/// Returns `None` when there was no initializer at all — `my @a is DNA;`
/// binds the instance and never calls `STORE`.
fn custom_container_store_arg(raw: Option<Value>, coerced: Option<Value>) -> Option<Value> {
    if let Some(raw) = raw {
        return Some(raw.deref_container());
    }
    let value = coerced?;
    match value.view() {
        ValueView::Nil => None,
        ValueView::Array(a, _) if a.is_empty() => None,
        ValueView::Seq(s) if s.is_empty() => None,
        ValueView::Slip(s) if s.is_empty() => None,
        ValueView::Hash(h) if h.is_empty() => None,
        // A Hash RHS is delivered as its Pairs, which is what raku's
        // `(:a(1), :b(2))` list is; every other shape passes through with
        // its own identity so a typed single-positional `STORE(Str $x)`
        // binds the scalar rather than a 1-element list.
        // An object hash (`:{ $obj => 1 }`) keeps its key objects.
        ValueView::Hash(h) => Some(Value::array(hash_items_as_pairs(&h))),
        ValueView::Seq(s) => Some(Value::array(s.iter().cloned().collect())),
        ValueView::Slip(s) => Some(Value::array(s.iter().cloned().collect())),
        _ => Some(value),
    }
}

/// The entries of `hash` as the Pairs that would build it. An object hash
/// (`my %h{Any}`) gives its key objects, not the names it files them under.
// Cost: O(n), n = entries.
fn hash_items_as_pairs(hash: &crate::value::HashData) -> Vec<Value> {
    hash.iter()
        .map(
            |(k, v)| match hash.original_keys.as_ref().and_then(|o| o.get(k.as_str())) {
                Some(key) => Value::value_pair(key.clone(), v.clone()),
                None => Value::pair(k.clone(), v.clone()),
            },
        )
        .collect()
}
