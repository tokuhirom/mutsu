use super::*;
use crate::meta_ns::MetaNs;

impl Interpreter {
    /// `@!attr = ...` / `@.attr = ...` (and the `%` twins): the declared
    /// element type lives in the class registry, not in the by-name lane,
    /// so the plain container-assign paths produce an untyped Array/Hash.
    /// Check the elements and re-embed the `Array[T]`/`Hash[T]` metadata so
    /// the stored container keeps its type identity (`has Str @!cnames;` +
    /// `@!cnames = @c.map(*.Str)` must still satisfy a `--> Array[Str]`
    /// return check — Text::CSV's `column_names`). Non-attribute names and
    /// unconstrained attributes pass through unchanged.
    pub(super) fn apply_attr_container_element_type(
        &mut self,
        name: &str,
        val: Value,
        is_bind: bool,
    ) -> Result<Value, RuntimeError> {
        if !(name.starts_with('@') || name.starts_with('%')) {
            return Ok(val);
        }
        let Some((_, _)) = crate::value::attr_twigil_base(name) else {
            return Ok(val);
        };
        // An UNTYPED attribute (`has %!h;` / `has @!a;`, or one explicitly
        // typed `Any`/`Mu`) still must not inherit container-level metadata
        // from its assigned value — a Map's `declared_type` (immutable),
        // or a typed source's `value_type`/`key_type` — because assignment
        // into a plain attribute copies into a fresh, untyped container,
        // exactly like `my %h = <typed source>` does for a lexical (see
        // `clear_hash_type_metadata`'s caller in `exec_set_local_op_inner`,
        // which skips attribute names on the assumption that THIS function
        // covers them). Without this, `%!h = Map.new(...)` left `%!h` a
        // permanently immutable Map (#9708): the by-name/local-slot
        // assignment paths never clear inherited metadata themselves for an
        // attribute twigil, and the general fall-through below only clears
        // it for a value type of "Mu"/"Any", not for "no constraint at all".
        //
        // A `:=` BIND is excluded: it installs the source container itself,
        // not a copy, so its own type identity must survive regardless of
        // the target attribute's declared type — `has @!provides-specs;
        // @!provides-specs := my DependencySpecification @x;` (Zef::Distribution)
        // must keep `Array[DependencySpecification]`, not collapse to a bare
        // `Array`. Only the SetGlobal call site (attribute assignment reached
        // by name) can even see a bind here; the others are gated to plain
        // `=`/AssignExpr forms already.
        let tc = self.self_attr_type_constraint(name);
        let val = self.apply_attr_container_element_type_with(name, val, is_bind, tc)?;
        self.keep_attr_container_default(name, val, is_bind)
    }

    /// The element type of the container the undeclared-type attribute `name`
    /// of `self` was bound to (`@!l := my Int @i`), spelled as a declaration
    /// spells it: an assignment stores into that container, so its type holds.
    // Cost: as `read_self_attr_cell`.
    fn bound_attr_element_type(&self, name: &str) -> Option<String> {
        let held = self.read_self_attr_cell(name)?;
        let info = self.types.container_type_metadata(&held)?;
        let of = match info.value_type.as_str() {
            "" => "Any",
            of => of,
        };
        match info.key_type.as_deref() {
            Some(key) if name.starts_with('%') => Some(format!("{of}{{{key}}}")),
            _ if of == "Any" => None,
            _ => Some(of.to_string()),
        }
    }

    /// Carry an `@`/`%` attribute's declared `is default(...)` element default
    /// onto the container an assignment just stored in it: the incoming value
    /// is a fresh container without it, so `%!h = %x` would otherwise forget
    /// `has %!h is default(7)` (#15547). After tagging the default, reset Nil
    /// elements of an assigned array to that default or its element type
    /// (#19483). A `:=` bind installs the source container itself unchanged.
    // Cost: O(e + m), e = assigned array elements and m = declaring class MRO length.
    pub(super) fn keep_attr_container_default(
        &mut self,
        name: &str,
        val: Value,
        is_bind: bool,
    ) -> Result<Value, RuntimeError> {
        if is_bind
            || !matches!(val.view(), ValueView::Array(..) | ValueView::Hash(_))
            || !(name.starts_with('@') || name.starts_with('%'))
        {
            return Ok(val);
        }
        let Some((bare, _)) = crate::value::attr_twigil_base(name) else {
            return Ok(val);
        };
        let Some(class) = self.self_instance_class() else {
            // A role mixed into a value that is no object.
            let Some(def) = self.var_default(name).cloned() else {
                return Ok(val);
            };
            let val = self.tag_container_default(val, def);
            return self.decay_nil_elements_for_var_assign(name, val);
        };
        // The default is registered under the class that declares the
        // attribute, which may be a base of the invocant's class.
        let def = self
            .types
            .class_mro(class.as_str())
            .iter()
            .find_map(|cn| self.types.class_attribute_default(cn.as_str(), bare));
        let val = match def {
            Some(def) => self.tag_container_default(val, def),
            None => val,
        };
        self.decay_nil_elements_for_var_assign(name, val)
    }

    /// [`Self::apply_attr_container_element_type`] for a caller that already
    /// holds the attribute's declared type constraint `tc`.
    // Cost: O(e) as the caller, e = elements checked against a typed constraint.
    pub(crate) fn apply_attr_container_element_type_with(
        &mut self,
        name: &str,
        mut val: Value,
        is_bind: bool,
        tc: Option<String>,
    ) -> Result<Value, RuntimeError> {
        let tc = match tc {
            None if !is_bind => self.bound_attr_element_type(name),
            tc => tc,
        };
        let Some(tc) = tc else {
            return Ok(if is_bind {
                val
            } else {
                Self::clear_hash_type_metadata(val)
            });
        };
        // An object-hash declaration stores its key constraint alongside the
        // value constraint (`has %!h{Key}` is recorded as `Any{Key}`).  The
        // values produced by a hash/set assignment are still governed by the
        // value side only; treating the complete `Any{Key}` spelling as a
        // value type rejects the `Bool` values used by set union.
        let (value_type, key_type) = if name.starts_with('%') {
            crate::runtime::types::split_object_hash_constraint(&tc)
        } else {
            (tc.as_str(), None)
        };
        // A bind installs the very container it is given: that one must have the
        // declared type itself, whatever its elements are.
        if is_bind {
            if let Some(key_type) = key_type {
                self.check_object_hash_bind(name, value_type, key_type, &val)?;
                return Ok(val);
            }
            if self.typed_container_param_matches(name, &tc, &val, None, None) {
                return Ok(val);
            }
            let role = if name.starts_with('%') {
                "Associative"
            } else {
                "Positional"
            };
            return Err(self.container_bind_failure(name, &format!("{role}[{tc}]"), &val));
        }
        if matches!(value_type, "Mu" | "Any") && key_type.is_none() {
            return Ok(Self::clear_hash_type_metadata(val));
        }
        let owner = self.self_instance_class();
        let sigil = if name.starts_with('%') { '%' } else { '@' };
        let bare = crate::value::attr_twigil_base(name).map_or("", |(bare, _)| bare);
        val = self.converted_attr_contents(owner, bare, sigil, &tc, val)?;
        let elems: Option<Vec<Value>> = match val.view() {
            ValueView::Array(items, _) => Some(items.iter().cloned().collect()),
            ValueView::Hash(map) => Some(map.values().cloned().collect()),
            _ => None,
        };
        let Some(elems) = elems else {
            return Ok(val);
        };
        let mut memo = crate::runtime::elem_type_memo::ElemTypeMemo::default();
        for item in &elems {
            if !matches!(value_type, "Mu" | "Any")
                && !item.is_nil()
                && !self.attr_elem_type_matches(owner, bare, value_type, item, &mut memo)?
            {
                return Err(self.type_check_element_failure(name, value_type, item));
            }
        }
        val = self.coerce_container_elements(value_type, val)?;
        // A native array source (`my str @x`, declared `array[str]`) keeps its
        // declared type when it lands in a same-typed attribute: `nqp::atpos_s`
        // and friends accept only a native array (DirHandle/P5opendir).
        let declared_type = self
            .types
            .container_type_metadata(&val)
            .filter(|info| info.value_type == value_type)
            .and_then(|info| info.declared_type)
            .filter(|d| d.starts_with("array["));
        val = self.tag_container_metadata(
            val,
            crate::runtime::ContainerTypeInfo {
                value_type: value_type.to_string(),
                key_type: key_type.map(str::to_string),
                declared_type,
            },
        );
        Ok(val)
    }

    /// `$.attr = v` inside a method assigns through the attribute's *public
    /// accessor*, not to the attribute slot: raku evaluates `self.attr` and then
    /// assigns to what it hands back. A non-`rw` scalar accessor hands back a
    /// bare value, so the assignment dies with
    /// `X::Assignment::RO: Cannot modify an immutable Int (5)`.
    ///
    /// mutsu compiles `$.attr = v` as an ordinary *named* assignment to the
    /// variable `.attr` (`Compiler::compile_expr_assign` only calls the accessor
    /// to check that it exists, then discards the result), which wrote the
    /// attribute directly and never consulted `is rw` at all. This is that
    /// missing check, placed at the store rather than in the compiler because
    /// rw-ness is a property of the *invocant's class*, which only the runtime
    /// knows.
    ///
    /// Deliberately scoped to the `$` sigil. Measured against raku v2026.07: for
    /// a non-`rw` `has @.a` / `has %.h`, `@.a = 7,8`, `@.a[0] = 99` and
    /// `%.h<k> = 99` all SUCCEED, because those accessors hand back the container
    /// itself and assigning into a container is a `STORE`, not a modification of
    /// an immutable value. Only the scalar case refuses.
    ///
    /// `rmw` splits raku's two answers apart. `$.attr` is `self.attr`
    /// **itemized**, and for a non-`rw` scalar accessor the itemization is a
    /// *fresh throwaway `Scalar`*. A read-modify-write (`$.x *= 2`, `$.x++`,
    /// `$.x //= 9`) assigns into that throwaway: the expression still evaluates
    /// to the computed value, the attribute is unchanged, and nothing is thrown.
    /// A simple `$.x = v` is compiled without the itemize wrapper (it would
    /// defeat the assignment), so it hits the raw accessor return and dies.
    /// Returns `true` when the caller must SKIP its store and leave the computed
    /// value alone.
    ///
    /// `rhs` is the value a simple `$.attr = rhs` stores. When the attribute
    /// holds an object that has a STORE (an `Array`, `Hash` or `Buf`), the
    /// assignment replaces that object's contents in place -- rakudo's
    /// `infix:<=>` calls STORE on the accessor's result -- and the caller skips
    /// its own store.
    pub(crate) fn check_dot_twigil_accessor_writable(
        &mut self,
        name: &str,
        rmw: bool,
        rhs: Option<&Value>,
    ) -> Result<bool, RuntimeError> {
        let Some(attr) = name.strip_prefix('.') else {
            return Ok(false);
        };
        if attr.is_empty() || attr.starts_with(['@', '%', '&']) {
            return Ok(false);
        }
        let Some(self_val) = self.get_env_self() else {
            return Ok(false);
        };
        let self_val = self_val.deref_container();
        let ValueView::Instance { class_name, .. } = self_val.view() else {
            return Ok(false);
        };
        let class_name = class_name.resolve();
        let is_readonly_public_scalar = self
            .types
            .collect_class_attributes(&class_name)
            .iter()
            .find(|a| a.name == attr)
            .is_some_and(|a| a.is_public && !a.is_rw && a.sigil == '$');
        if !is_readonly_public_scalar {
            return Ok(false);
        }
        // An explicit `method x is rw` replaces the generated read-only accessor
        // (`has $.x; method x is rw { Proxy.new(...) }`): the assignment goes
        // through that method, not to the attribute.
        if self.types.class_mro(&class_name).iter().any(|owner| {
            self.types
                .registry()
                .get_method_overloads(owner.as_str(), attr)
                .is_some_and(|defs| defs.iter().any(|d| d.is_rw && !d.is_private))
        }) {
            return Ok(false);
        }
        if rmw {
            return Ok(true);
        }
        let current = match self_val.view() {
            ValueView::Instance { attributes, .. } => {
                [attr.to_string(), format!("${attr}"), format!("!{attr}")]
                    .iter()
                    .find_map(|k| attributes.as_map().get(k.as_str()).cloned())
                    .unwrap_or(Value::NIL)
            }
            _ => Value::NIL,
        };
        if let Some(rhs) = rhs
            && self
                .store_into_aggregate_lvalue(&current, rhs.clone())?
                .is_some()
        {
            return Ok(true);
        }
        Err(RuntimeError::assignment_ro_typename(
            &crate::value::what_type_name(&current),
            &current.to_string_value(),
        ))
    }

    pub(super) fn exec_assign_expr_op_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        dot_twigil_rmw: bool,
    ) -> Result<(), RuntimeError> {
        let name = match code.constants[name_idx as usize].view() {
            ValueView::Str(s) => s.to_string(),
            _ => unreachable!("AssignExpr name must be a string constant"),
        };
        if name == crate::env::IMPLICIT_SELF_ASSIGN_NAME {
            let raw_val = self.stack.pop().unwrap_or(Value::NIL);
            let val = match raw_val.view() {
                ValueView::VarRef { value, .. } => value.clone(),
                _ => raw_val,
            };
            // The invocant arrives either through a live container cell (a
            // caller's `@items`) or as the aggregate value itself (a role
            // mixed into a Hash, `%h does R`, or an `is Hash` instance). An
            // Array/Hash value shares its backing node with every holder, so
            // it is reassigned in place either way; a container object is
            // assigned through its `STORE`, as `=` on any container is.
            let self_value = self.frame_invocant();
            let (cell, current) = match self_value.as_ref().map(Value::view) {
                Some(ValueView::ContainerRef(cell)) => {
                    let current = cell.load();
                    (Some(cell), current)
                }
                Some(_) => (None, self_value.clone().unwrap_or(Value::NIL)),
                None => return Err(RuntimeError::assignment_ro(None)),
            };
            // `self` on an aggregate is the caller's role-mixed value.  A
            // whole-container assignment must update that value's backing
            // Array/Hash while retaining the Mixin wrapper; replacing the
            // cell with the RHS would silently discard the role and make the
            // method return the RHS rather than the still-live invocant.
            let aggregate = match current.view() {
                ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                _ => current.clone(),
            };
            let assigned_in_place = match aggregate.view() {
                ValueView::Array(old_gc, _) => {
                    let new_val = crate::runtime::utils::coerce_to_array(val.clone());
                    if let ValueView::Array(new_gc, kind) = new_val.view() {
                        if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) {
                            crate::vm::vm_var_assign_ops::array_inplace_reassign(
                                &old_gc, &new_gc, kind,
                            );
                        }
                        true
                    } else {
                        false
                    }
                }
                ValueView::Hash(old_gc) => {
                    let new_val = crate::runtime::utils::coerce_to_hash(val.clone());
                    if let ValueView::Hash(new_gc) = new_val.view() {
                        if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) {
                            crate::vm::vm_var_assign_ops::hash_inplace_reassign(&old_gc, &new_gc);
                        }
                        true
                    } else {
                        false
                    }
                }
                _ => false,
            };
            if !assigned_in_place {
                match &cell {
                    Some(cell) => Value::store_through_cell(cell, &val),
                    // Only a container object (an `is Hash`/`is Array`
                    // instance) is assignable; a plain object `self` stays
                    // immutable (X::Assignment::RO).
                    None if matches!(aggregate.view(), ValueView::Instance { attributes, .. }
                        if attributes.as_map().contains_key(crate::symbol::wk::hash_storage())
                            || attributes.as_map().contains_key(crate::symbol::wk::array_storage())) =>
                    {
                        let stored =
                            self.try_compiled_method_or_interpret(current, "STORE", vec![val])?;
                        self.stack.push(stored);
                        return Ok(());
                    }
                    None => return Err(self.assignment_ro_error_for(current)),
                }
            }
            self.stack
                .push(if assigned_in_place { current } else { val });
            return Ok(());
        }
        // `(C = C.new)`: a bareword that names a type object, `Nil` or an
        // enum value is not a container, as in the statement form.
        // A bareword target is keyed as a term (`\C`); the check reads the name
        // the statement form stores under.
        let store_name = crate::runtime::term_names::term_spelling(&name)
            .map_or_else(|| name.clone(), str::to_string);
        let store_sym = crate::symbol::Symbol::intern(&store_name);
        self.check_bareword_store(&store_name, store_sym, &name, false)?;
        self.check_whole_store_readonly(&name, code.const_sym(name_idx))?;
        let rhs = if dot_twigil_rmw {
            None
        } else {
            self.stack.last().map(|top| match top.view() {
                ValueView::VarRef { value, .. } => value.clone(),
                _ => top.deref_container(),
            })
        };
        if self.check_dot_twigil_accessor_writable(&name, dot_twigil_rmw, rhs.as_ref())? {
            // The write went to the throwaway itemization; the computed value is
            // already the stack top, which is this expression's result.
            return Ok(());
        }
        // ADR-0058: assigning a Seq to an `@`/`%` target reifies it (raku list
        // semantics) — the same rule `exec_set_local_op_inner` /
        // `exec_assign_expr_local_op_inner` apply. This is the by-name
        // reassignment form (an `@a = SEQ` inside a loop body).
        if let Some(sigil @ ('@' | '%')) = name.chars().next() {
            self.own_stack_top_seq_for_store(sigil)?;
        }
        if (name.starts_with('@') || name.starts_with('%'))
            && let Some(top) = self.stack.last().cloned()
        {
            self.reify_map_grep_seq(&top)?;
            self.reify_gather_seq(&top)?;
        }
        // `(@GLOBAL::u = 1, 2)` on a slot no `our` declared is an item
        // assignment, as `SetGlobal` decides (#24462).
        if self.package_container_item_assign(code, code.const_sym(name_idx))? {
            let key = self.package_container_store_name(code.const_sym(name_idx));
            let stored = self.get_our_var(&key).unwrap_or(Value::NIL);
            self.stack.push(stored);
            return Ok(());
        }
        // A name bound to a List, a Range or a Blob is stored into, as
        // `SetGlobal` decides (`vm_bound_list_store`).
        if let Some(holder) =
            self.bound_positional_store_holder(code, &name, code.const_sym(name_idx))
        {
            let raw_val = self.stack.pop().unwrap_or(Value::NIL);
            let val = match raw_val.view() {
                ValueView::VarRef { value, .. } => value.clone(),
                _ => raw_val,
            };
            self.store_into_bound_positional(&holder, &val)?;
            self.stack.push(holder);
            return Ok(());
        }
        // ADR-0042 slice 1: read the target hash's own embedded metadata via
        // `element_constraint_for` instead of the scope-blind name-keyed map.
        if name.starts_with('%') {
            let current = self.get_env_with_main_alias(&name);
            let is_mix = current
                .as_ref()
                .and_then(|v| self.element_constraint_for(&name, v))
                .and_then(|s| {
                    crate::vm::vm_var_assign_ops::quant_hash_trait_from_constraint(s.as_str())
                })
                == Some("Mix");
            if !self.vardecl_context().get()
                && let Some(refusal) = current.as_ref().and_then(|current| {
                    crate::vm::vm_check_read_only::immutable_associative_assignment(&name, current)
                })
            {
                return Err(refusal);
            }
            if is_mix && current.is_some_and(|current| !current.is_nil()) {
                return Err(RuntimeError::assignment_ro(None));
            }
        }
        if name.starts_with('&') && !crate::qualified::is_qualified(code.const_sym(name_idx)) {
            let bare = name.trim_start_matches('&');
            let has_variable_slot = self.env().contains_key(&name);
            let is_routine_symbol = self.has_function(bare)
                || self.has_multi_function(bare)
                || self.has_proto(bare)
                || self.resolve_token_defs(bare).is_some()
                || self.has_proto_token(bare);
            if is_routine_symbol && !has_variable_slot {
                return Err(RuntimeError::assignment_ro(None));
            }
        }
        // `%h = ...` where `%h` is a tied container held in env (a global, or a
        // captured lexical reached through this env-named path rather than a
        // local slot) must route through the class's STORE, exactly like the
        // local-slot `maybe_tied_store_reassign` does.
        if self.maybe_tied_store_reassign_named(&name, None)?.is_some() {
            return Ok(());
        }
        let raw_val = self.stack.pop().unwrap_or(Value::NIL);
        let (raw_val, bind_source) = match raw_val.view() {
            ValueView::VarRef { name, value, .. } => (value.clone(), Some(name.resolve())),
            _ => (raw_val, None),
        };
        // Other threads may restructure the source (ADR-0068).
        let raw_val = if name.starts_with('@') && bind_source.is_none() {
            let list = crate::value::container_read::assigned_list(raw_val);
            // A list that stays lazy is the array's tail, as in `SetLocal`.
            let lazy = match list.view() {
                ValueView::LazyList(lazy) if lazy.preserve_lazy_on_array_assign() => {
                    Some(self.lazy_array_value(&lazy, &name))
                }
                _ => None,
            };
            lazy.unwrap_or(list)
        } else {
            raw_val
        };
        // Capture old hash Arc pointer for circular reference fixup, and the
        // backing `Gc` for the in-place whole-container reassignment below. A
        // celled `@`/`%` aggregate (a `state @foo` / captured boxed container)
        // holds a `ContainerRef` — capture the cell so the store below goes
        // THROUGH it (identity + copy semantics) instead of clobbering it.
        let mut inplace_container_cell: Option<crate::gc::Gc<crate::value::ContainerCell>> = None;
        let mut inplace_old_hash: Option<crate::gc::Gc<crate::value::HashData>> = None;
        let old_hash_arc = if name.starts_with('%') {
            let current = self.get_env_with_main_alias(&name).or_else(|| {
                self.find_local_slot(code, &name).and_then(|idx| {
                    if idx < self.locals.len() {
                        Some(self.locals[idx].clone())
                    } else {
                        None
                    }
                })
            });
            match current.as_ref().map(Value::view) {
                Some(ValueView::Hash(arc)) => {
                    if !name.contains("__ANON") {
                        inplace_old_hash = Some(arc.clone());
                    }
                    Some(crate::gc::Gc::as_ptr(&arc) as usize)
                }
                Some(ValueView::ContainerRef(cell)) => {
                    inplace_container_cell = Some(cell.clone());
                    None
                }
                _ => None,
            }
        } else {
            None
        };
        // Capture old array Arc pointer for circular reference fixup, and the
        // backing `Gc` for the in-place whole-container reassignment below.
        let mut inplace_old_array: Option<crate::gc::Gc<crate::value::ArrayData>> = None;
        let old_array_arc = if name.starts_with('@') {
            let current = self.get_env_with_main_alias(&name).or_else(|| {
                self.find_local_slot(code, &name).and_then(|idx| {
                    if idx < self.locals.len() {
                        Some(self.locals[idx].clone())
                    } else {
                        None
                    }
                })
            });
            match current.as_ref().map(Value::view) {
                Some(ValueView::Array(arc, _)) => {
                    if !name.contains("__ANON") {
                        inplace_old_array = Some(arc.clone());
                    }
                    Some(crate::gc::Gc::as_ptr(&arc) as usize)
                }
                Some(ValueView::ContainerRef(cell)) => {
                    inplace_container_cell = Some(cell.clone());
                    None
                }
                _ => None,
            }
        } else {
            None
        };
        // `%!a ∪= %x` on an `is SetHash`/`is BagHash`/`is MixHash` attribute:
        // the assignment writes INTO the QuantHash, which keeps its own type,
        // exactly as the statement-position store does (CRDT's LWW-Hash).
        // Only when the attribute is declared a QuantHash (`is SetHash` and
        // friends): a plain `has %!h` assigned a Set (`%!h ∪= $x`) becomes a
        // Hash of its elements, like any other hash variable.
        let attr_is_quanthash = (name.starts_with("%!") || name.starts_with("%."))
            && Self::attr_twigil_base(&name)
                .zip(self.get_env_self())
                .and_then(|((bare, is_private), self_val)| {
                    self.with_self_attr(
                        &self_val,
                        None,
                        crate::symbol::Symbol::intern(bare),
                        is_private,
                        '%',
                        |_, map, key| {
                            map.get(key.as_str()).is_some_and(|v| {
                                v.with_deref(|x| {
                                    matches!(
                                        crate::value::type_name::value_type_name(x),
                                        "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
                                    )
                                })
                            })
                        },
                    )
                })
                .unwrap_or(false);
        let quanthash_store = if attr_is_quanthash {
            let stored =
                self.coerce_typed_container_assignment(None, &name, raw_val.clone(), false)?;
            matches!(
                stored.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
            .then_some(stored)
        } else {
            None
        };
        let mut val = if let Some(stored) = quanthash_store {
            stored
        } else if name.starts_with('%') {
            let plain = name.contains("__") || name.starts_with("%!") || name.starts_with("%.");
            let contents = if plain {
                self.coerce_object_to_hash(raw_val)?
            } else {
                self.coerce_hash_var_value(None, &name, raw_val, None)?
            };
            if matches!(
                contents.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            ) {
                // `%c is BagHash`: its own container took the elements.
                self.stack.push(contents);
                return Ok(());
            }
            if plain {
                contents
            } else {
                // `%c.=map(...)`, `%c (|)= ...` on a captured typed hash: the
                // contents are checked against the declared types, and the
                // container keeps them, as `%c = ...` does (`SetGlobal`).
                self.hash_stored_by_name(&name, code.const_sym(name_idx), contents)?
            }
        } else if name.starts_with('@') {
            // A by-name aggregate assignment (for example the anonymous
            // array synthesized for `([Z] @ = df)`) follows the same
            // decomposition rule as a local-slot assignment. In
            // particular, an unitemized role-punned Iterable must contribute
            // its iterator's items, while `ItemizeVar` has already wrapped a
            // scalar source when it must remain one item.
            let mut assigned = if let Some(elements) = {
                let current = self.env().get(&name).cloned().unwrap_or(Value::NIL);
                self.native_array_buffer_elements(None, &name, &current, &raw_val)
            } {
                elements
            } else if let Some(decomposed) = self.decomposed_instance_for(&name, &raw_val)? {
                decomposed
            } else {
                let current = self.env().get(&name).cloned().unwrap_or(Value::NIL);
                crate::vm::vm_var_assign_ops::array_for_target(&current, raw_val)?
            };
            // Check for shaped array on current value, and preserve on re-assignment.
            // The local slot and the env copy of a variable can diverge (the
            // `env_dirty` dual store): a method call between two assignments may
            // flush an unshaped copy into one store while the other still holds
            // the shaped array. A shaped array's shape is authoritative, so prefer
            // whichever store currently presents a shaped value; otherwise fall
            // back to the local slot (then env). Without this, an `@arr = (...)`
            // used as an expression (`is (@arr = ()), ...`) reads the stale
            // unshaped local and silently shrinks a fixed-dimension array.
            let local_val = self
                .find_local_slot(code, &name)
                .and_then(|idx| self.locals.get(idx).cloned());
            let env_val = self.get_env_with_main_alias(&name);
            // Read through a shared `ContainerRef` cell: a `$scalar = @arr` share
            // or an rw/`\(...)` argument capture replaces the store's entry with
            // the cell, and a bare `shaped_array_shape` on the cell answers `None`
            // (see the `SetLocal` sibling for the repro).
            let is_shaped = |v: &Value| {
                v.with_deref(crate::runtime::utils::shaped_array_shape)
                    .is_some()
            };
            let current_val = match (&local_val, &env_val) {
                (Some(l), _) if is_shaped(l) => local_val.clone(),
                (_, Some(e)) if is_shaped(e) => env_val.clone(),
                (Some(_), _) => local_val.clone(),
                _ => env_val.clone(),
            };
            let current_shape = current_val
                .as_ref()
                .and_then(|v| v.with_deref(crate::runtime::utils::shaped_array_shape));
            if let Some(copied) = self.assign_from_shaped(current_val.as_ref(), &assigned)? {
                assigned = copied;
            } else if let Some(current) = &current_val
                && let Some(refilled) = self.refill_shaped_array(current, &assigned)?
            {
                assigned = refilled;
            }
            if !name.starts_with("@!") && !name.starts_with("@.") {
                assigned =
                    self.decay_nil_elements_for_store_into(&name, current_val.as_ref(), assigned)?;
            }
            // `@a = list` used as an expression (the tail of an `if` block in a
            // closure) writes INTO the container `@a` already is, so its
            // declared/inherited element type (`array[int]`, `Array[Int]`) must
            // survive, as it does for the statement form (`SetGlobal`).
            // Shaped arrays keep their shape above; names the statement path
            // excludes stay excluded.
            if current_shape.is_none()
                && name.len() > 1
                && !name.contains("__")
                && !name.starts_with("@!")
                && !name.starts_with("@.")
                && let Some(old) = self.get_env_with_main_alias(&name)
                && self
                    .types
                    .has_container_type_metadata(&old.deref_container())
            {
                assigned = self.array_container_writethrough_value(None, &name, assigned, &old)?;
            }
            if let Some(current) = self.get_env_with_main_alias(&name) {
                let class_name = match current.view() {
                    ValueView::Instance { class_name, .. } => Some(class_name),
                    ValueView::Package(class_name) => Some(class_name),
                    _ => None,
                };
                if let Some(class_name) = class_name {
                    let class = class_name.resolve();
                    if class == "Blob" || class.starts_with("blob") {
                        return Err(RuntimeError::assignment_ro(None));
                    }
                    if class == "Buf" || class.starts_with("buf") {
                        let items = runtime::value_to_list(&assigned)
                            .into_iter()
                            .map(|v| Value::int(runtime::to_int(&v)))
                            .collect::<Vec<_>>();
                        assigned = self.try_compiled_method_or_interpret(
                            Value::package(class_name),
                            "new",
                            items,
                        )?;
                    }
                }
            }
            assigned
        } else {
            Self::itemize_scalar_store(&name, raw_val)
        };
        val = self.apply_attr_container_element_type(&name, val, false)?;
        if val.is_nil()
            && bind_source.is_none()
            && let Some(reset) = self.self_attr_container_reset(&name)
        {
            val = reset;
        } else if val.is_nil()
            && let Some(def) = self.var_default(&name)
        {
            val = def.clone();
        } else if val.is_nil()
            && !name.starts_with(['@', '%', '&'])
            && let Some(def) = self
                .env()
                .get(&name)
                .and_then(crate::vm::vm_helpers::container_cell_default)
        {
            // An alias of another container: its default, carried on the cell,
            // is what the Nil decays to (#9831).
            val = def;
        } else if val.is_nil()
            && name == "_"
            && let Some(def) = self
                .topic_state
                .topic_source_var
                .as_deref()
                .and_then(|source| self.var_default(source))
        {
            // `given $x { $_ = Nil }` / `for $x { $_ = Nil }` assigns the topic's
            // SOURCE container, so the Nil decays to that variable's default
            // (`my $x is default(Nil)` stays Nil, `is default(42)` becomes 42).
            val = def.clone();
        }
        // Validate/coerce against a scalar type constraint. Nil resets to the
        // type object; a non-Nil value that violates the constraint throws
        // X::TypeCheck::Assignment (e.g. `infix:<=>($int, "foo")`), matching the
        // SetLocal path -- expression-context assignment to a captured typed
        // scalar must type-check just like a statement-level one. An untyped
        // scalar resets Nil to the default type object Any.
        // `$.x = v` / `$!x = v` inside a method reaches the name-based assign
        // rather than a local slot; its declared type lives in the class
        // registry, not in the name-keyed constraint lane (see
        // `scalar_attr_type_constraint`). Nil keeps the untyped path below,
        // which resets the attribute to its own type object.
        let attr_constraint = if bind_source.is_none() {
            self.scalar_attr_store_constraint(&name, None)
        } else {
            self.scalar_attr_type_constraint(&name)
        }
        .or_else(|| {
            bind_source
                .is_none()
                .then(|| self.self_attr_bound_cell_constraint(&name))
                .flatten()
        })
        .filter(|tc| !val.is_nil() || self.constraint_checks_nil(tc));
        // A Proxy's STORE gets an assigned `Nil` as written (see the Proxy arm
        // below); the Nil resets that follow are for containers.
        let assigned_nil = val.is_nil();
        // A routine's store to a variable around it, or to its package block's
        // own `my`, is checked against that variable's cell (#25795): `env` may
        // hold the type of a caller's same-named parameter (#23543).
        let declared_constraint = if name.starts_with(['@', '%']) {
            None
        } else if bind_source.is_none() && !self.vardecl_context().get() {
            self.by_name_store_scalar_constraint(&name, code.const_sym(name_idx), true)
                .0
        } else {
            loan_env!(self, var_type_constraint(&name))
        };
        let mut converted_to_failure = false;
        let mut val = if !name.starts_with('@')
            && !name.starts_with('%')
            && let Some(constraint) = declared_constraint.or(attr_constraint).or_else(|| {
                // An alias of a typed container (a topic) has no type of its
                // own: the Nil resets that container.
                (val.is_nil() && !name.starts_with(['!', '.', '&']))
                    .then(|| self.env().get(&name).and_then(Self::held_cell_type))
                    .flatten()
            }) {
            let val = self
                .types
                .native_value_in_object(&constraint, &val)
                .unwrap_or(val);
            // A native slot holds no type object to reset to.
            if !self.vardecl_context().get()
                && let Some(refused) = self.types.native_store_unbox_refusal(&constraint, &val)
            {
                return Err(refused);
            }
            let checked = if val.is_nil() {
                if constraint == "Mu" {
                    val
                } else {
                    let nominal =
                        loan_env!(self, nominal_type_object_name_for_constraint(&constraint));
                    let reset = Value::package(Symbol::intern(&nominal));
                    if bind_source.is_none()
                        && !self.vardecl_context().get()
                        && self.constraint_refuses_nil(&constraint)
                        && self.var_default(&name).is_none()
                    {
                        return Err(self.type_check_assignment_failure(&name, &constraint, &reset));
                    }
                    reset
                }
            } else if let Some(refused) = self.types.native_store_unbox_refusal(&constraint, &val) {
                return Err(refused);
            } else if !self.declared_type_accepts(&constraint, &val)? {
                return Err(self.type_check_assignment_failure(&name, &constraint, &val));
            } else {
                self.coerced_item(&constraint, val)?
            };
            // The cell's own check would throw the Failure of a conversion.
            converted_to_failure = crate::value::failure_class::is_failure_value(&checked)
                && self.types.coercion_of(&constraint).is_some();
            // Narrow to the declared native width, the same last step the
            // local-slot store takes after its own type check
            // (`exec_set_local_op_inner`). `type_matches_value` accepts any
            // `Int` for a native-int constraint, so without this `$.v = 260`
            // inside a method left `260` in a `has uint8 $.v` (#9022) — the
            // `$!v` spelling of the same store was already right only because
            // it compiles to a local slot and never reaches here.
            Self::wrap_native_int_by_constraint(&constraint, checked)?
        } else if val.is_nil()
            && let Some(bound) = self.env().get(&name).cloned()
            && let Some(default) = self.missing_element_nil(&bound)?
        {
            default
        } else {
            // Untyped scalar: Nil resets to the default type object Any (a no-op
            // for `@`/`%` containers).
            self.reset_nil_untyped_scalar(&name, val)
        };
        if !name.starts_with('@') && !name.starts_with('%') {
            self.check_scalar_attr_where_on_assign(&name, &val)?;
        }
        let name_sym = Symbol::intern(&name);
        let refused = self.free_term_is_value(&name).unwrap_or_else(|| {
            matches!(
                self.env()
                    .get_sym(MetaNs::SigillessReadonly.key(name_sym))
                    .map(Value::view),
                Some(ValueView::Bool(true))
            )
        });
        if refused
            && !matches!(
                self.env()
                    .get_sym(MetaNs::SigillessAlias.key(name_sym))
                    .map(Value::view),
                Some(ValueView::Str(_))
            )
        {
            return Err(RuntimeError::assignment_ro(None));
        }
        let binds = bind_source.is_some();
        if let Some(source_name) = bind_source {
            let mut resolved_source = source_name;
            let mut seen = std::collections::HashSet::new();
            while seen.insert(resolved_source.clone()) {
                let key = MetaNs::SigillessAlias.key_for_str(&resolved_source);
                let Some(ValueView::Str(next)) = self.env().get_sym(key).map(Value::view) else {
                    break;
                };
                resolved_source = next.to_string();
            }
            // `_noting`: these are `__mutsu_sigilless_*` keys, which the
            // whole-program `SIGILLESS_*_KEY_SEEN` latches must see.
            self.env_mut().insert_sym_noting(
                MetaNs::SigillessAlias.key(name_sym),
                Value::str(resolved_source),
            );
            self.env_mut()
                .insert_sym_noting(MetaNs::SigillessReadonly.key(name_sym), Value::FALSE);
            self.lexicals.mark_sigilless_alias_seen();
        }
        // A variable this closure holds: the name can also mean one around the
        // routine that made the closure.
        if !binds
            && !self.vardecl_context().get()
            && Self::is_dollar_variable_name(&name)
            && let Some(held) = self.held_scalar_cell(code, name_sym)
            && !self.is_value_share_slot(&name, Some(&held))
            && let ValueView::ContainerRef(cell) = held.view()
            && !cell.load().is_proxy_value()
        {
            let val = if converted_to_failure {
                val
            } else {
                self.coerce_container_cell_store(&cell, val)?
            };
            Value::store_through_cell(&cell, &val);
            self.stack.push(val);
            return Ok(());
        }
        // A package block's own `my`, as `SetGlobal` stores it: the env may show
        // a caller's variable of the name.
        if !binds
            && !self.vardecl_context().get()
            && let Some(cell) = self.package_lexical_store_cell(code, code.const_sym(name_idx))
            && !cell.load().is_proxy_value()
        {
            let val = if converted_to_failure {
                val
            } else {
                self.coerce_container_cell_store(&cell, val)?
            };
            Value::store_through_cell(&cell, &val);
            self.stack.push(val);
            return Ok(());
        }
        // So is the variable of a bare block that the running `our sub` of the
        // block outlives.
        if !binds
            && !self.vardecl_context().get()
            && !name.starts_with(['@', '%', '&'])
            && let Some(held) = self.escaping_our_write_cell(code, &name)
            && let ValueView::ContainerRef(cell) = held.view()
            && !cell.load().is_proxy_value()
        {
            let val = if converted_to_failure {
                val
            } else {
                self.coerce_container_cell_store(&cell, val)?
            };
            Value::store_through_cell(&cell, &val);
            self.stack.push(val);
            return Ok(());
        }
        // A slot of the name can be an inner block's own, which this is not.
        let names_outer = Self::names_outer_variable(code, &name);
        // If the current value is a Proxy (in locals or env), invoke STORE instead of overwriting
        {
            let current_proxy = self
                .find_local_slot(code, &name)
                .filter(|_| !names_outer)
                .and_then(|idx| {
                    if idx < self.locals.len() {
                        crate::vm::vm_call_helpers::bound_proxy(&self.locals[idx])
                    } else {
                        None
                    }
                })
                .or_else(|| {
                    self.get_env_with_main_alias(&name)
                        .and_then(|v| crate::vm::vm_call_helpers::bound_proxy(&v))
                });
            // A variable bound to the Proxy object `.VAR` hands back has no
            // container to assign into (#16299).
            if current_proxy
                .as_ref()
                .is_some_and(Value::is_proxy_var_object)
            {
                return Err(RuntimeError::readonly_variable());
            }
            if let Some(ValueView::Proxy { storer, .. }) = current_proxy.as_ref().map(Value::view)
                && !storer.is_nil()
            {
                let proxy_val = current_proxy.unwrap();
                let stored = if assigned_nil {
                    Value::NIL
                } else {
                    val.clone()
                };
                // The expression's value is the Proxy container, FETCHed when
                // something reads it, not the right-hand side (#18337).
                loan_env!(self, store_proxy_lvalue(&proxy_val, stored))?;
                let fetched = proxy_val;
                // A Proxy STORE (e.g. `$r := substr-rw($str, ...); $r = v`) mutates
                // the referent caller lexical (`$str`) by name in env. The STORE
                // records the referent on the retain-on-miss writeback list
                // (`record_caller_var_writeback`); drain it here so the owner's slot
                // is refreshed precisely without the blanket env→locals pull
                // (substrate step toward env_dirty removal; byte-identical under ON).
                self.apply_pending_rw_writeback(code);
                self.stack.push(fetched);
                return Ok(());
            }
        }
        // Write through a `ContainerRef` slot/binding (e.g. a raw `\target` bound
        // to a multi-dim subscript lvalue, or a `:=`-bound scalar reached by name)
        // so an expression-context assignment mutates the shared cell instead of
        // detaching the alias. Mirrors the SetLocal / AssignExprLocal write-through.
        {
            // A package's variable that is in no cell: a cell the env shows
            // under its name is the inner block's.
            let package_value = names_outer
                && self
                    .package_scope_lexical_in(code, &name)
                    .is_some_and(|held| !matches!(held.view(), ValueView::ContainerRef(_)));
            let current = if package_value {
                None
            } else {
                self.find_local_slot(code, &name)
                    .filter(|_| !names_outer)
                    .and_then(|idx| self.locals.get(idx).cloned())
                    .or_else(|| self.get_env_with_main_alias(&name))
            };
            if let Some(ValueView::ContainerRef(arc)) = current.as_ref().map(Value::view) {
                // Restrict to scalar (sigilless `\target` / `$`) names: `@`/`%`
                // vars have their own ContainerRef handling and must keep their
                // existing whole-reassignment semantics here.
                let scalar = !name.starts_with('@') && !name.starts_with('%');
                if scalar && !self.is_value_share_slot(&name, current.as_ref()) {
                    let arc = arc.clone();
                    // A `.values` weight cell routes its store through the
                    // QuantHash in `coerce_container_cell_store`.
                    let val = if converted_to_failure {
                        val
                    } else {
                        self.coerce_container_cell_store(&arc, val)?
                    };
                    Value::store_through_cell(&arc, &val);
                    self.stack.push(val);
                    return Ok(());
                }
            }
            // First write through a missing-key bind reached by name (a
            // `HashEntryRef` deferred token, e.g. a `\target` bound to
            // `%h{$a;$b;$c}` written inside a closure that captured `target`,
            // like a `subtest { ... }` block): materialize the path into a
            // shared `ContainerRef` cell. The name-based counterpart of the
            // SetLocal / AssignExprLocal materialization.
            if matches!(
                current.as_ref().map(Value::view),
                Some(ValueView::HashEntryRef { .. })
            ) && !name.starts_with('@')
                && !name.starts_with('%')
                && let Some(token) = current.as_ref()
                && let Some(terminal) = self.entry_terminal(token)?
            {
                let captured = !code.locals.iter().any(|n| n == &name)
                    && self.materialize_entry_in_captured_cell(
                        &name,
                        Symbol::intern(&name),
                        &terminal,
                        val.clone(),
                    )?;
                if captured {
                    self.stack.push(val);
                    return Ok(());
                }
                let cell = self.materialize_entry_cell(&terminal, val.clone())?;
                let cell_val = Value::container_ref(cell);
                if let Some(idx) = self.find_local_slot(code, &name)
                    && idx < self.locals.len()
                {
                    self.locals[idx] = cell_val.clone();
                }
                self.set_env_with_main_alias(&name, cell_val);
                self.stack.push(val);
                return Ok(());
            }
            // A sigilless `\target` bound to a multi-dim slice lvalue distributes
            // the RHS element-wise through its cells (the env-named counterpart
            // of the `exec_assign_expr_local_op_inner` write-through — reached
            // when the assignment happens inside a closure that captured
            // `target`, e.g. a `subtest { ... }` block).
            if let Some(holder) = current
                && let Some(res) = self.distribute_bound_multidim_slice(&name, &holder, &val)
            {
                res?;
                self.stack.push(val);
                return Ok(());
            }
        }
        // Circular hash reference fixup
        if name.starts_with('%') {
            crate::vm::vm_var_assign_ops::fixup_circular_hash_refs(&mut val, &old_hash_arc);
            // Also update the Dup'd copy on the stack (if any) so that the
            // expression result also has the circular reference.
            if let Some(old_ptr) = old_hash_arc
                && let Some(stack_top) = self.stack.last_mut()
                && let ValueView::Hash(stack_arc) = stack_top.view()
            {
                let has_old_ref = stack_arc.values().any(|v| {
                    if let ValueView::Hash(inner_arc) = v.view() {
                        crate::gc::Gc::as_ptr(&inner_arc) as usize == old_ptr
                    } else {
                        false
                    }
                });
                if has_old_ref {
                    *stack_top = val.clone();
                }
            }
        }
        // Circular array reference fixup
        if name.starts_with('@') {
            crate::vm::vm_var_assign_ops::fixup_circular_array_refs(&mut val, &old_array_arc);
            if let Some(old_ptr) = old_array_arc
                && let Some(stack_top) = self.stack.last_mut()
                && let ValueView::Array(stack_arc, _) = stack_top.view()
            {
                let has_old_ref = stack_arc.iter().any(|v| {
                    if let ValueView::Array(inner_arc, _) = v.view() {
                        crate::gc::Gc::as_ptr(&inner_arc) as usize == old_ptr
                    } else {
                        false
                    }
                });
                if has_old_ref {
                    *stack_top = val.clone();
                }
            }
        }
        // Container identity (§3, splice.t): a plain whole-hash/array
        // reassignment reached by NAME (e.g. a captured outer `%h = ...` inside
        // a sub) mutates the EXISTING container in place, mirroring the SetLocal
        // slot path, so every other holder of the same backing `Gc` (a by-value
        // capture in a list, the caller's local slot) observes the update.
        if let Some(old_gc) = &inplace_old_hash
            && let ValueView::Hash(new_gc) = val.view()
            && !crate::gc::Gc::ptr_eq(old_gc, &new_gc)
        {
            val = crate::vm::vm_var_assign_ops::hash_inplace_refill(old_gc, val);
        } else if let Some(old_gc) = &inplace_old_array
            && let ValueView::Array(new_gc, kind) = val.view()
            && !crate::gc::Gc::ptr_eq(old_gc, &new_gc)
        {
            let (new_gc, kind) = (new_gc.clone(), kind);
            val = crate::vm::vm_var_assign_ops::array_inplace_reassign(old_gc, &new_gc, kind);
        } else if let Some(cell) = &inplace_container_cell {
            // A celled `@`/`%` aggregate (`(state @foo) = @bar`): store through
            // the cell with the inner container's identity preserved (contents
            // copied — `=` copy semantics — so a later `@foo[0]++` cannot reach
            // the RHS source array), and keep the CELL installed in env/locals.
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                &name, cell, &val,
            );
            let cell_val = Value::container_ref(cell.clone());
            self.update_local_if_exists(code, &name, &cell_val);
            self.set_env_with_main_alias(&name, cell_val);
            self.sync_anon_state_value(&name, &val);
            val = crate::vm::vm_var_assign_ops::stored_aggregate(cell, val);
            self.stack
                .push(crate::vm::vm_run_loop::itemize_scalar_assign_result(
                    &name, val,
                ));
            return Ok(());
        } else if inplace_old_array.is_none()
            && inplace_old_hash.is_none()
            && (name.starts_with('@') || name.starts_with('%'))
        {
            // No reusable same-typed container found for the name (a fresh
            // `my @ch;` whose slot the lookup above missed, or a slot that did
            // not hold an array/hash): the `@`/`%` var must own a DISTINCT
            // container per Raku `=` copy semantics — mirrors the SetLocal
            // detach. Without this, `@ch = @!ahead` in expression position
            // (`$!io and @ch = @!ahead`) adopted the RHS backing `Gc`, so a
            // later `@ch.append` leaked into the attribute (Text::CSV
            // `@!ahead` corruption after a skip_empty_rows recursion).
            val = crate::vm::vm_var_assign_ops::detach_shared_container(val);
        }
        self.update_resolved_local(code, None, &name, &val);
        // NB: when `name` is a file-scope `my` of the running routine's own
        // compunit, this writes the compunit's shared cell and NOT the bare env
        // key, which belongs to the scope that loaded the module (`unit_lexicals`).
        self.set_env_with_main_alias(&name, val.clone());
        // A compound assignment expression uses this path rather than the
        // SetGlobal opcode.  Keep a package-block or class-body lexical's
        // authoritative store in sync just as SetGlobal does, otherwise the
        // next method call sees the old value through package_scope_lexical.
        self.writeback_package_scope_var(&name, &val);
        // Persist anonymous state variable (`$`) across closure calls.
        self.sync_anon_state_value(&name, &val);
        // Track topic mutations for map rw writeback: when `$_` (= "_") is
        // explicitly assigned, record the value so `eval_map_over_items_rw_into` can
        // read it back even after the block return value overwrites `_`.
        if name == "_" {
            self.note_rw_map_topic(&val);
        }
        let mut alias_name = self
            .env()
            .get_sym(MetaNs::SigillessAlias.key(name_sym))
            .and_then(|v| {
                if let ValueView::Str(name) = v.view() {
                    Some(name.to_string())
                } else {
                    None
                }
            });
        let mut seen_aliases = std::collections::HashSet::new();
        while let Some(current_alias) = alias_name {
            if !seen_aliases.insert(current_alias.clone()) {
                break;
            }
            self.update_local_if_exists(code, &current_alias, &val);
            self.env_mut().insert(current_alias.clone(), val.clone());
            let next_key = crate::runtime::sigilless_alias_key(&current_alias);
            alias_name = self.env().get_sym(next_key).and_then(|v| {
                if let ValueView::Str(name) = v.view() {
                    Some(name.to_string())
                } else {
                    None
                }
            });
        }
        if let Some(attr) = name.strip_prefix('.') {
            self.env_mut().insert(format!("!{}", attr), val.clone());
        } else if let Some(attr) = name.strip_prefix('!') {
            self.env_mut().insert(format!(".{}", attr), val.clone());
        }
        if name == "_"
            && let Some(ref source_var) = self.topic_state.topic_source_var
            && !source_var.starts_with('@')
            && !source_var.starts_with('%')
            // Sigiled "$h" = deref'd-container tag (`for @$h`); the loop's
            // per-element writeback owns it (see vm_loop_writeback.rs).
            && !source_var.starts_with('$')
        {
            let sv = source_var.clone();
            self.set_env_with_main_alias(&sv, val.clone());
            self.update_local_if_exists(code, &sv, &val);
            // An attribute topic (`given $!x { $_ .= new }`) must reach self's
            // attribute cell, not just the env mirror (see the matching write
            // in `set_local_value`).
            if Self::attr_twigil_base(&sv).is_some() && !Self::is_non_mirrorable_attr_value(&val) {
                self.write_self_attr_cell(&sv, val.clone());
            }
        }
        // A scalar assignment used as an rvalue yields the *itemized* container
        // value, so a following list context treats it as one element (matching
        // the local-var path). Covers package-qualified / global scalars
        // (`@z = ($Foo::c = 3, 4)` -> `((3,4),)`). `@`/`%`/`&` keep their value.
        self.stack
            .push(crate::vm::vm_run_loop::itemize_scalar_assign_result(
                &name, val,
            ));
        Ok(())
    }

    /// Tag the top-of-stack value with the name of the variable it was read
    /// from, so the binder can alias the caller's container for an `is rw` /
    /// `is raw` / `:=` target (see [`Value::varref`]).
    ///
    /// This runs once per variable passed as an argument — the single hottest
    /// opcode in a call-heavy program (99.7% of `bench-tak`'s interpreted ops),
    /// so it must not allocate more than the one `VarRef` payload. The name is
    /// taken from the chunk's pre-interned constant symbols: no `String`, no
    /// hashing.
    /// [`Self::exec_wrap_var_ref_op`] for a `$.x` whose `x` returned a `Proxy`:
    /// `$.x` is `self.x` itemized in Rakudo, which reads the container, so the
    /// Proxy is FETCHed here and the binding (`my \e = $.x`) holds the value
    /// (PDF's `my \encoded = $.encoded` relies on the FETCH running at the bind).
    // Cost: O(1), plus the FETCH body when the operand is a Proxy.
    pub(super) fn exec_wrap_var_ref_op_fetching(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot, upvalue): (u32, u32, u32),
        named_arg: bool,
        captures_topic: bool,
        scalar_bind_source: bool,
    ) -> Result<(), RuntimeError> {
        if code.const_sym(name_idx).as_str().starts_with('.')
            && self.stack.last().is_some_and(Value::is_proxy_value)
        {
            let proxy = self.stack.pop().unwrap_or(Value::NIL);
            let fetched = self.fetch_proxy_operand(proxy)?;
            self.stack.push(fetched);
            return Ok(());
        }
        self.exec_wrap_var_ref_op(
            code,
            (name_idx, slot, upvalue),
            named_arg,
            captures_topic,
            scalar_bind_source,
        );
        Ok(())
    }

    /// Put the argument on the stack, the value of the sigilless term `sym` of
    /// an enclosing scope, in a cell that says it is no container, as an `is
    /// rw` parameter asks: the binder would find a same-named term of the
    /// calling frame by name.
    // Cost: O(1) for a variable; else as `free_term_is_value`.
    pub(super) fn seal_term_value_argument(&mut self, sym: Symbol) {
        if self.free_term_is_value(sym.as_str()) != Some(true) {
            return;
        }
        // What flattens or is consumed (a List, a Map, a Seq, an object of a
        // List class) would not in a cell.
        let Some(value) = self
            .stack
            .pop_if(|value| value.is_inert_scalar_store_payload())
        else {
            return;
        };
        let held = value.into_container_ref();
        if let ValueView::ContainerRef(cell) = held.view() {
            cell.set_binding_decision(Some(crate::ast::ReadonlyKind::ImmutableValue));
        }
        self.stack.push(held);
    }

    /// The container of the file's or package's own scalar `sym`, which the
    /// running code closes over, when the read-only mark the registry holds
    /// under that name is that of a calling routine's variable.
    // Cost: as `readonly_mark_is_a_callers`, plus `own_unit_variable`.
    #[cold]
    fn own_cell_under_callers_mark(&mut self, code: &CompiledCode, sym: Symbol) -> Option<Value> {
        let name = sym.as_str();
        if name.starts_with(['@', '%', '&', '\\', '!', '.', '*', '?']) || name == "_" {
            return None;
        }
        if !self.readonly_mark_is_a_callers(name, sym) {
            return None;
        }
        self.outer_store_lexical_cell(code, sym)
            .or_else(|| self.own_unit_variable(name, sym))
            .filter(|bound| bound.is_container_ref())
            .map(Self::bound_container)
    }

    /// The container of the file's own scalar `sym`, which the running code
    /// closes over, when the env shows a calling block's or routine's variable
    /// under that name: what takes the argument would write to that one.
    // Cost: O(1) in a program whose subs close over nothing, and for what a
    // closure holds; else O(d), d = env depth, plus `own_unit_variable`.
    fn own_cell_under_callers_name(&self, upvalue: u32, sym: Symbol) -> Option<Value> {
        if upvalue != u32::MAX || self.lexicals.mainline_lexical_subs.is_empty() {
            return None;
        }
        let name = sym.as_str();
        if !crate::env::is_plain_user_lexical(name) || name.starts_with(['@', '%', '&', '\\']) {
            return None;
        }
        let shown = self.env().get_sym(sym)?;
        let own = self
            .own_unit_variable(name, sym)
            .filter(Value::is_container_ref)?;
        if shown.same_binding(&own) {
            return None;
        }
        let own = Self::bound_container(own);
        let same =
            shown.is_container_ref() && Self::bound_container(shown.clone()).same_binding(&own);
        (!same).then_some(own)
    }

    /// For `my $t := a` of a sigilless name `a` that stands for an Array or a
    /// Hash, or for a Scalar that holds one: leave on the stack what the name
    /// is bound to, and answer `true`. The bind would find the variable by
    /// name otherwise, and give the aggregate a Scalar of its own.
    // Cost: O(c), c = binding cells in front of the container.
    pub(super) fn hand_on_term_aggregate(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: u32,
    ) -> bool {
        if self.hand_on_result_aggregate(code, name_idx, slot) {
            return true;
        }
        if !code.const_sym(name_idx).as_str().starts_with('\\') {
            return false;
        }
        let Some(bound) = self.locals.get(slot as usize).filter(|bound| {
            bound
                .with_deref(|held| matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_)))
        }) else {
            return false;
        };
        // The cell of a name declared for `@a` or `%h` is no Scalar.
        let held = bound.deref_container();
        let bound = if Self::is_sigilless_assignable_aggregate(&held) {
            held
        } else {
            Self::bound_container(bound.clone())
        };
        self.stack.pop();
        self.stack.push(bound);
        true
    }

    /// The same for a temporary of the compiler that is bound to the Array or
    /// the Hash itself that a call or an assignment answered (`($o.list = 4,
    /// 5)`): the temporary is no container either.
    // Cost: O(c), c = binding cells in front of the container.
    pub(super) fn hand_on_result_aggregate(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: u32,
    ) -> bool {
        if !self
            .stack
            .last()
            .is_some_and(Self::is_sigilless_assignable_aggregate)
            || !crate::ast::call_result::is_call_result_name(code.const_sym(name_idx).as_str())
        {
            return false;
        }
        let Some(held) = self
            .locals
            .get(slot as usize)
            .map(Value::deref_container)
            .filter(Self::is_sigilless_assignable_aggregate)
        else {
            return false;
        };
        self.stack.pop();
        self.stack.push(held);
        true
    }

    pub(super) fn exec_wrap_var_ref_op(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot, upvalue): (u32, u32, u32),
        named_arg: bool,
        captures_topic: bool,
        scalar_bind_source: bool,
    ) {
        // A readonly sigilless term has no container to hand on: its value is
        // what a callee or a bind receives, and it is readonly there by
        // construction (ADR-17376). A term bound to a call result that handed
        // back a container (`my \t = &f($x)`) keeps that container.
        if self.readonly_term_holds_value(code, slot) {
            return;
        }
        // A slot-closed `for` topic (ADR-19613 D1) holding a plain value the
        // loop marked read-only (a literal list's or a range's item) has no
        // container to hand on either: an `is rw` parameter must refuse it,
        // as rakudo refuses the bare value `for 1, 2` binds.
        if self.for_topic_slot_is_readonly_value(code, slot) {
            return;
        }
        // Likewise a `for` loop's readonly parameter, bound
        // to its hidden slot: the value is what a callee or a Pair receives.
        // Capturing a cell for it would put the hidden name in the env while
        // the loop body keeps reading the slot (ADR-0097 §15).
        if readonly_for_param_slot_value(code, slot, &self.locals) {
            return;
        }
        let sym = code.const_sym(name_idx);
        // `my (&plan) = do { use Test; (&plan,) }`: the `&plan` of the block is
        // the routine it imports or declares, not the variable around it.
        // So is a routine of an `EVAL` beside a variable around the `EVAL`.
        let held_code = || match (slot, upvalue) {
            (u32::MAX, u32::MAX) => self.env().get_sym(sym),
            (u32::MAX, _) => None,
            _ => self.locals.get(slot as usize),
        };
        if sym.as_str().starts_with('&')
            && let (Some(read), Some(held)) = (self.stack.last(), held_code())
            && read.is_sub_value()
            && read.deref_container().nanbox_bits() != held.deref_container().nanbox_bits()
        {
            return;
        }
        // A term of an enclosing scope is the container that scope bound. What
        // takes the argument would find a same-named term of the calling frame
        // by name.
        if slot == u32::MAX
            && sym.as_str().starts_with('\\')
            && let Some(bound) = self.free_scalar_binding(sym.as_str(), sym)
        {
            // A value is what a `:=` or a Pair takes, out of the cell the
            // read may have handed on.
            if self.free_term_is_value(sym.as_str()) == Some(true) {
                if let Some(top) = self.stack.last_mut()
                    && top.is_container_ref()
                {
                    *top = top.deref_container();
                }
                return;
            }
            let named_here = self
                .env()
                .get_sym(sym)
                .is_some_and(|named| named.same_binding(&bound));
            if bound.is_container_ref() && (!named_here || scalar_bind_source) {
                self.stack.pop();
                let argument = if super::vm_check_read_only_binding::boxes_bare_object(&bound) {
                    bound.deref_container()
                } else {
                    Self::bound_container(bound)
                };
                self.stack.push(argument);
                return;
            }
        }
        // The `$_` of a WhateverCode (`5 => *`) is its own parameter, which the
        // caller's topic source does not describe (#24798).
        let captures_topic = captures_topic && !code.is_whatever_code;
        // The same topic read by name from a nested block (`for (1, 2) { try
        // r($_) }`: the `try` block reaches the loop's `$_` through the env,
        // so it is no slot of this code), #20827.
        if self.env_topic_is_readonly_value(slot, sym) {
            return;
        }
        // The same for a term bound at run time to a plain value (`my \h =
        // $map<a>`, whose bind took a non-writable verdict and left the
        // readonly marker): an `is rw` parameter must refuse it, not box
        // the caller's slot (#17677).
        if self.marked_readonly_term(code, slot, sym) {
            return;
        }
        // Nor has a term a loop bound to an item without a container (`for 1, 2
        // -> \y`), or a constant (`constant T = Int`), #23158.
        if self.term_slot_has_no_container(code, slot)
            && !self
                .locals
                .get(slot as usize)
                .is_some_and(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(..)))
        {
            return;
        }
        // Nor when the frame that declared the term boxed its value for a
        // nested routine (`my \c := 5; sub f { c }`, #24058).
        if self.boxed_term_holds_value(slot, sym) {
            return;
        }
        // Nor has a `$` variable bound to a value or a readonly alias (#19694).
        if self.hand_on_readonly_binding_value(code, sym, slot) {
            return;
        }
        // A binder that looks the name up would take a caller's mark on its own
        // variable of this name for this one's (#25620).
        if slot == u32::MAX
            && let Some(cell) = if self.lexicals.is_readonly_sym(sym) {
                self.own_cell_under_callers_mark(code, sym)
            } else {
                self.own_cell_under_callers_name(upvalue, sym)
            }
        {
            self.stack.pop();
            self.stack.push(cell);
            return;
        }
        let mut value = self.stack.pop().unwrap_or(Value::NIL);
        // `$.x` names whatever container `self.x` returns. A user `x` method
        // that returns a `Proxy` hands back its own container: binding the
        // name to it must not alias the attribute `x` (a later read of the
        // binding stored the Proxy there, and the Proxy's FETCH, reading
        // `$!x`, then recursed forever -- PDF's `my \encoded = $.encoded`).
        if sym.as_str().starts_with('.') && matches!(value.view(), ValueView::Proxy { .. }) {
            self.stack.push(value);
            return;
        }
        // GetGlobal intentionally dereferences a captured cell for ordinary
        // value reads. WrapVarRef is different: it denotes the variable's
        // container (`key => $outer`, `Pair.new(..., $outer)`, rw args), so keep
        // the raw captured cell when one exists in the lexical environment.
        // This is the no-local-slot half of capture_var_cell: an outer lexical
        // cannot be found in the callee's `code.locals`, but its creator slot and
        // this env entry share the same ContainerRef.
        // A free variable that a package / compunit / escaped-`our` store
        // owns: its container is that store's cell, not this call's env copy
        // (see `outer_store_lexical_cell`, #10372).
        if sym == crate::sym!("_")
            && captures_topic
            && let Some(source) = self.topic_state.topic_source_var.clone()
            && source != "_"
            && !crate::with_desugar::is_tmp_name(&source)
            && !source.starts_with(['@', '%', '&', '!', '.', '*', '?'])
            && !crate::qualified::is_qualified_str(&source)
            // The topic is the source's container already: a closure that
            // captured it is called from any frame, whose `$x` is another one.
            && !self
                .env()
                .get_sym(sym)
                .is_some_and(Value::is_container_ref)
        {
            // A writable `given $scalar` topic shares its source's Scalar only
            // when an argument or Pair captures it. Ordinary `when` and
            // substitution reads continue to see the topic's plain value.
            let cell = if let Some(source_slot) = self.find_local_slot(code, &source) {
                self.capture_rw_arg_cell(code, &source, value.clone(), Some(source_slot as u32))
            } else {
                self.capture_outer_scalar_cell(&source)
                    .unwrap_or_else(|| value.clone().into_container_ref())
            };
            self.env_mut()
                .insert_sym(crate::symbol::wk::topic(), cell.clone());
            if code.locals.get(slot as usize).map(String::as_str) == Some("_") {
                self.locals[slot as usize] = cell.clone();
            }
            value = cell;
        }
        if slot != u32::MAX
            && code.locals_sym.get(slot as usize).is_some_and(|sym| {
                crate::symbol::wk::is_topic_slot_sym(*sym)
                    || *sym == crate::symbol::wk::loop_topic()
            })
        {
            // A slot-closed topicalizer's `$_` (ADR-19613): the slot holds the
            // source's shared cell for a writable `given $x`, or a `for`
            // element's own cell, and that cell is the container an argument
            // names.
            if let Some(cell) = self
                .locals
                .get(slot as usize)
                .filter(|v| v.is_container_ref())
            {
                value = cell.clone();
            }
        } else if slot == u32::MAX
            && let Some(cell) = self.outer_store_lexical_cell(code, sym)
        {
            value = Self::bound_container(cell);
            // A `:=` finds its source by name, which can be that of a calling
            // routine's variable (#25620).
            let named_here = self.env().get_sym(sym).is_some_and(|named| {
                named.is_container_ref()
                    && Self::bound_container(named.clone()).same_binding(&value)
            });
            if scalar_bind_source && !named_here {
                if matches!(value.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none())
                {
                    crate::value::name_container_cell(&value, sym.as_str());
                }
                self.stack.push(value);
                return;
            }
        } else if slot == u32::MAX
            && code.writable_free_scalars.contains(&sym)
            // The variable the running code closes over, not a parameter of
            // its name in a calling routine (#24036).
            && let Some(cell) = self
                .upvalues
                .get(upvalue as usize)
                .and_then(Option::as_ref)
                .filter(|cell| cell.is_container_ref())
                .or_else(|| self.lexsub_frame_cell_of(code, sym))
            // What takes the argument finds that variable by name otherwise,
            // and a built-in wants the plain value.
            && !self
                .env()
                .get_sym(sym)
                .is_some_and(|bound| bound.same_binding(cell))
        {
            value = Self::bound_container(cell.clone());
            if matches!(value.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none()) {
                crate::value::name_container_cell(&value, sym.as_str());
            }
        } else if (code.container_ref_capture_syms.contains(&sym)
            // The implicit topic of a `for @a` loop is the element's own cell
            // (ADR-0045); `$x := $_` must bind that cell, not its value (#14758).
            // Only a scalar bind takes it: any other WrapVarRef (`take $_`,
            // a call argument) passes the value.
            || (sym == crate::sym!("_")
                && (self.scalar_bind_context().get()
                    || scalar_bind_source
                    // A Pair or out-of-band named argument from a writable
                    // `given $scalar` topic captures the source's cell. Plain
                    // value consumers still get the topic's value.
                    || (captures_topic && self.topic_state.topic_source_var.is_some())
                    // A callee does not find the container of a topic by the
                    // name `$_`: neither the one of `$x` after `$_ := $x`, nor
                    // the element that `capture_topic_element` boxed.
                    // An element still bound by value is not in a container
                    // of its own yet.
                    || slot == u32::MAX && !self.topic_is_bound_element(code))))
            && let Some(captured) = self.env().get_sym(sym)
            && captured.is_container_ref()
        {
            // The container, not the cell that says which one the variable is
            // bound to now: a later `$z := ...` is no business of what took
            // `$z` before it (#25162).
            let captured = captured.clone();
            if sym == crate::sym!("_") || Self::cell_can_read_as(&captured, &value) {
                value = Self::bound_container(captured);
            } else if let Some(unit) = self
                .captured_scalar_container(sym.as_str())
                .filter(|unit| Self::cell_can_read_as(unit, &value))
            {
                // The env has the `$x` of a caller, and the code reads that of
                // its file (`sub f { EVAL '$x' }`).
                value = unit;
            }
        } else if let Some(token) = self
            .locals
            .get(slot as usize)
            .filter(|raw| raw.hash_entry_ref_denotes_container())
        {
            // A sigilless term bound to a not-yet-existing element
            // (`my \y = %h<z>`) holds the deferred vivification token, which
            // `GetLocal` read through: the term denotes that element's
            // container, so a raw callee parameter must receive the token, not
            // the `Any` it reads as (#17656). So does what is bound to a
            // variable that holds one (`my $t := @a[3]; my $u := $t`), and
            // so does an `is rw` parameter that takes the variable (#24468).
            value = token.clone();
        } else if !scalar_bind_source
            && !sym.as_str().starts_with(['@', '%'])
            && let Some(bound) = self
                .locals
                .get(slot as usize)
                .filter(|raw| Self::binding_cell_of(raw).is_some())
        {
            // A variable that a closure binds (`{ $q := $x }`): what takes it
            // takes the container it is bound to now. A `:=` finds that itself,
            // and leaves the variable the cell its closures share.
            value = Self::bound_container(bound.clone());
        }
        // Propagate the compile-time slot resolution verbatim, INCLUDING the
        // `u32::MAX` "known not a local of this frame" sentinel: the cell
        // capture (`capture_var_cell_inner`) must not fall back to a by-name
        // slot guess for such a variable — a same-named shadow slot elsewhere
        // in the frame would be picked and its stale value boxed (the
        // CSV::Table loop-param case, t/list-alias-shadowed-name.t). Only a
        // VarRef built without compiler slot info (`slot: None`, the legacy
        // constructors) keeps the by-name fallback.
        let declared = if named_arg {
            crate::value::VarRefDeclared::Unresolved
        } else {
            self.wrap_var_ref_declared(code, slot, sym)
        };
        self.stack
            .push(Value::varref_resolved(sym, value, Some(slot), declared));
    }

    /// `OpCode::WrapPackageVarRef`: the bind source of `my $x := $Pkg::y` is
    /// the package variable's own cell when it has one (#13941). A `VarRef`
    /// would make the bind resolve its source by name, which a same-named
    /// lexical of the frame chain can answer instead.
    // Cost: O(1) amortized: one env probe and one package-store probe.
    pub(super) fn exec_wrap_package_var_ref_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let sym = code.const_sym(name_idx);
        let cell = self
            .env()
            .get_sym(sym)
            .filter(|v| v.is_container_ref())
            .cloned()
            .or_else(|| {
                self.get_our_var(sym.as_str())
                    .filter(|v| v.is_container_ref())
            });
        match cell {
            Some(cell) => {
                self.stack.pop();
                self.stack.push(cell);
            }
            None => {
                self.exec_wrap_var_ref_op(code, (name_idx, u32::MAX, u32::MAX), false, false, false)
            }
        }
    }

    /// Resolve a `WrapVarRef` tag to the named variable's shared `ContainerRef`
    /// cell (ADR-0059 Slice 2), so a `return-rw $v` operand hands the caller
    /// `$v`'s container rather than a decontainerized snapshot.
    ///
    /// This is `MakeArray`'s per-element capture (`capture_var_cell_inner` with
    /// `box_type_objects`) spelled as a standalone opcode: the variable's own
    /// local slot is boxed into the cell, so the callee frame's slot, the
    /// caller's variable and the returned value are one container. A value that
    /// is not a `VarRef` (the compiler only tags plain scalar lexicals) passes
    /// through untouched.
    pub(super) fn exec_capture_var_cell_op(&mut self, code: &CompiledCode) {
        let val = self.stack.pop().unwrap_or(Value::NIL);
        let ValueView::VarRef {
            name, value: inner, ..
        } = val.view()
        else {
            self.stack.push(val);
            return;
        };
        let source_name = name.resolve();
        let inner = inner.clone();
        // A readonly binding is NOT a container the caller may write through.
        // `sub f(\x) is raw { x }` hands back whatever `x` aliases: the caller's
        // container when the argument had one, and the *immutable value itself*
        // when it did not (`f(42)`, `f($obj.readonly-accessor)`), which is
        // exactly what the readonly registry already records for the binding
        // (`CheckReadOnly` refuses `x = 5` inside the body for the same reason).
        // Boxing such a name into a fresh cell minted a container nobody else
        // shares, so `f(42) = 9` reported success and dropped the write.
        // Handing the plain value back instead lets `assign_through_rw_result`
        // refuse with `X::Assignment::RO`, the way Rakudo does.
        // A variable bound to a `Proxy` (`my $p := Proxy.new(...)`) IS that
        // container; boxing it would hide its STORE from the caller.
        // GetGlobal already FETCHed it for a captured (outer) variable, so look
        // the binding up by name too.
        // A closure or sub that captured the variable reads it from a shared
        // cell, which then holds the Proxy.
        let slot_hint = val.varref_slot();
        let proxy_of = |v: &Value| {
            let held = v.clone().into_deref();
            held.is_proxy_value().then_some(held)
        };
        let bound_proxy = proxy_of(&inner)
            .or_else(|| {
                slot_hint
                    .and_then(|hint| self.locals.get(hint as usize))
                    .filter(|_| {
                        slot_hint.is_some_and(|hint| {
                            code.locals.get(hint as usize) == Some(&source_name)
                        })
                    })
                    .and_then(proxy_of)
            })
            .or_else(|| {
                // The topic is never `:=`-bound to a `Proxy` by name.
                if source_name == "_" {
                    return None;
                }
                self.get_env_with_main_alias_sym(&source_name, name)
                    .as_ref()
                    .and_then(proxy_of)
            });
        if let Some(proxy) = bound_proxy {
            self.stack.push(proxy);
            return;
        }
        if self.name_is_readonly_binding_for(&source_name, Some(name)) {
            self.stack.push(inner.into_deref());
            return;
        }
        // A real `Array`/`Hash` IS the container. Raku gives an `@`/`%` variable
        // no Scalar of its own, and a sigilless alias of one (`\c` bound to
        // `%a`) names that aggregate directly — `c = {...}` is `%a.STORE(...)`,
        // seen by every holder. Boxing it into a fresh scalar cell mints a
        // container nobody else shares: `sub hop(\c) is rw { return-rw leaf(c) };
        // hop(%a) = {...}` assigned into a cell owned by a frame that had
        // already returned, so `%a` never changed (one hop happened to work;
        // two did not). `assign_through_rw_result` already knows what to do with
        // a bare aggregate — replace its contents in place.
        //
        // This is the same aggregate exclusion `exec_attr_container_ref_op`
        // makes, for the same reason: an `@`/`%`-shaped value is already a
        // shared container and a scalar cell would disagree with that storage.
        //
        // A slot that already holds a cell is a different case: an `is rw`
        // parameter bound to a `$` argument holding a Hash (`f($h)`, #11077)
        // carries the caller's Scalar there, and `return-rw $p` must hand out
        // that container, not the aggregate inside it.
        if let Some(hint) = slot_hint
            && let Some(slot_val) = self.locals.get(hint as usize)
            && slot_val.is_container_ref()
            && code.locals.get(hint as usize) == Some(&source_name)
        {
            self.stack.push(slot_val.clone());
            return;
        }
        // A captured variable whose container this closure holds: the name can
        // also mean one around the routine that made the closure.
        if slot_hint.is_none()
            && Self::is_dollar_variable_name(&source_name)
            && let Some(held) = self.held_scalar_cell(code, name)
        {
            let held = Self::bound_container(held);
            self.type_captured_cell(code, slot_hint, &source_name, &held);
            self.stack.push(held);
            return;
        }
        // The topic of a loop or a `given` that keeps it in a slot of its own:
        // the slot has the item's container if there is one. The `$_` found by
        // name is another.
        if source_name == "_"
            && let Some(slot) = slot_hint.map(|hint| hint as usize)
            && code.locals.get(slot).is_some_and(|name| name != "_")
        {
            self.stack.push(inner);
            return;
        }
        // A `$` variable of this frame is a Scalar whatever it holds
        // (`-> $a { my $x = $a; $x }` called with a List or an object,
        // #23246). A sigilless name lives under its term key, and a `$` bound
        // to a bare aggregate (`my $x := [1, 2]`) has no Scalar of its own.
        if source_name != "_"
            && Self::is_dollar_variable_name(&source_name)
            && slot_hint.is_some_and(|hint| code.locals.get(hint as usize) == Some(&source_name))
            && crate::vm::vm_run_loop::topic_holds_scalar(&inner)
            // An `is Array` / `is Hash` instance is itemized by the value the
            // routine returns, not by its cell.
            && !crate::vm::vm_storage_backed_instance::is_storage_backed_instance(&inner)
            // The caller's `use fatal` check looks at the value itself.
            && !(self.module.lexical_fatal_mode && Self::is_failure_value(&inner))
        {
            let mut cell = self.capture_rw_arg_cell(code, &source_name, inner, slot_hint);
            // `my $z := $y; $z` in an `EVAL`: the variable of the name `$z` is
            // bound to is not this frame's.
            if !cell.is_container_ref() {
                let root = self.resolve_alias_root(&source_name);
                if root != source_name
                    && !matches!(cell.view(), ValueView::HashEntryRef { .. })
                    && let Some(outer) = self.capture_outer_scalar_cell(&root)
                {
                    cell = outer;
                }
            }
            self.register_slot_cell_constraint(code, slot_hint, &cell, &source_name);
            self.stack.push(cell);
            return;
        }
        // The env goes by name, so its entry can be a variable of the caller:
        // only one that holds the value just read is the variable meant.
        let read = |held: &Value| held.with_deref(|value| value.same_binding(&inner));
        // The topic or a sigilless name bound to such a variable holds that
        // Scalar (`my &c = { $_ }; c($v) = 7` with an Array in `$v`).
        if crate::vm::vm_run_loop::topic_holds_scalar(&inner)
            && let Some(bound) = self.env().get_sym(name)
            && bound.is_container_ref()
            && (source_name == "_" || read(bound))
        {
            let bound = Self::bound_container(bound.clone());
            if source_name != "_" {
                self.type_captured_cell(code, slot_hint, &source_name, &bound);
            }
            self.stack.push(bound);
            return;
        }
        if matches!(inner.view(), ValueView::Hash(..))
            || matches!(inner.view(), ValueView::Array(_, kind) if kind.is_real_array())
        {
            self.stack.push(inner);
            return;
        }
        let boxes_slot = source_name != "_"
            && Self::is_dollar_variable_name(&source_name)
            && slot_hint.is_some_and(|hint| {
                code.locals.get(hint as usize) == Some(&source_name)
                    && self
                        .locals
                        .get(hint as usize)
                        .is_some_and(|held| !held.is_container_ref())
            });
        let (captured, has_slot) =
            self.capture_var_cell_located(code, &source_name, inner.clone(), true, slot_hint);
        // A local holding a reference value (a List, an object) is handed back
        // as that value: it is not re-boxed, and the env entry below may be a
        // stale pre-slot copy (`sub f is raw { my $v = (1,2); $v }` read `Any`).
        if has_slot || captured.is_container_ref() {
            // From here on writes reach the cell, not the name, so the cell
            // carries the variable's declared type (`my $x := do { my Int $q }`).
            self.type_captured_cell(code, slot_hint, &source_name, &captured);
            // So does the variable's name, for `.VAR.name`. What the slot held
            // as a container already can be another variable's (`my $y := $v`).
            if boxes_slot {
                crate::value::name_container_cell(&captured, &source_name);
            }
            self.stack.push(captured);
            return;
        }
        // The name has no local slot in THIS frame, so the slot-boxing above had
        // nothing to box (it itemizes instead, which is right for a List element
        // but not for an lvalue return). That happens for an env-resident
        // declaration — `return-rw my $x = 1` compiles its `my` to `SetGlobal` —
        // and for a free variable whose declaration site was not boxed. Promote
        // the env entry itself to a shared cell and install it back under the
        // name, so the returned container and the variable are one container.
        let in_env = self.env().get_sym(name).cloned();
        let of_unit = self.captured_scalar_container(&source_name);
        let shadows_unit = of_unit.as_ref().is_some_and(|unit| !read(unit));
        let current = match (in_env, of_unit) {
            (Some(_), Some(unit)) if read(&unit) => unit,
            (Some(held), _) if Self::cell_can_read_as(&held, &inner) => held,
            // A file-scope variable of a module has no env entry, only its
            // container in the compunit's store.
            (None, Some(unit)) => unit,
            (None, None) => inner.clone(),
            _ => {
                self.stack.push(inner);
                return;
            }
        };
        // Already a location: a shared cell, or the deferred entry token a
        // `:=` to a not-yet-existent key left in the variable
        // (`$current := $current{$k}` in a path-walking `is rw` routine).
        // Hand it out as-is rather than boxing the token into a fresh cell.
        if current.is_container_ref() || matches!(current.view(), ValueView::HashEntryRef { .. }) {
            self.stack.push(current);
            return;
        }
        let cell = current.into_descalarized().into_container_ref();
        if shadows_unit {
            // `my $x = 3; $x` in an `EVAL`, beside the file's `$x`.
            self.env_mut().insert_sym(name, cell.clone());
        } else {
            self.set_env_with_main_alias_sym(&source_name, Some(name), cell.clone());
        }
        self.stack.push(cell);
    }

    /// Put the declared type and default of the scalar `name` on its container
    /// `cell`, when the cell has no type yet.
    // Cost: O(1) expected, the lookups of the variable's type and default.
    fn type_captured_cell(
        &mut self,
        code: &CompiledCode,
        slot_hint: Option<u32>,
        name: &str,
        cell: &Value,
    ) {
        if let ValueView::ContainerRef(cell) = cell.view()
            && crate::value::lookup_container_constraint(&cell).is_none()
            && !name.starts_with(['@', '%'])
        {
            let ty = self.bind_source_scalar_type(code, slot_hint, name);
            self.seed_container_cell_constraint(&cell, name, ty);
        }
    }

    /// The container of the `$` variable `sym` that the running closure holds:
    /// its upvalue, or in a `.map`/`.grep` block, which is compiled again, the
    /// one its env brought.
    // Cost: O(u + a), u = the closure's upvalues, a = its vouched names.
    fn held_scalar_cell(&self, code: &CompiledCode, sym: Symbol) -> Option<Value> {
        code.upvalue_syms
            .iter()
            .position(|held| *held == sym)
            .and_then(|at| self.upvalues.get(at)?.clone())
            .filter(|held| held.is_container_ref())
            .or_else(|| self.frame_held_cell(sym))
    }

    /// Whether a read of the container `cell` can have answered `value`: it
    /// holds that value, or one that a read turns into another.
    // Cost: O(1).
    fn cell_can_read_as(cell: &Value, value: &Value) -> bool {
        cell.with_deref(|held| {
            held.same_binding(value)
                || held.is_proxy_value()
                || held.is_lazy_thunk_value()
                || matches!(held.view(), ValueView::HashEntryRef { .. } | ValueView::Nil)
        })
    }

    /// Whether the storage name `name` is a plain `$` variable's: the `$` is
    /// not part of it, and every other kind of variable keeps a mark. `$*d`
    /// is stored as `*d`.
    // Cost: O(1).
    fn is_dollar_variable_name(name: &str) -> bool {
        let name = name.strip_prefix('*').unwrap_or(name);
        name.starts_with(|c: char| c.is_alphabetic() || c == '_') && !name.starts_with("__")
    }
}

/// `named_arg`: the VarRef is the value of a named argument, which the
/// next op (`MakeNamedArg`) captures as the variable's cell, so the
/// declared type no binder will read is left unresolved.
/// Whether `slot` is a readonly `for` loop parameter's hidden slot holding a
/// plain value.
// Cost: O(1).
pub(super) fn readonly_for_param_slot_value(
    code: &CompiledCode,
    slot: u32,
    locals: &[Value],
) -> bool {
    code.binding_descs
        .get(slot as usize)
        .is_some_and(|d| d.flags.readonly_loop_param())
        && code
            .locals
            .get(slot as usize)
            .is_some_and(|n| crate::binding_desc::is_hidden_for_param(n))
        && locals
            .get(slot as usize)
            .is_some_and(|v| !v.is_container_ref() && !v.is_proxy_value() && !v.is_varref())
}
