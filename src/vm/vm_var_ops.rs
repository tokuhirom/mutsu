use super::*;
use crate::symbol::Symbol;

/// Whether an anonymous state variable's name carries the PER-CALL
/// classification the parser baked in at mint time: `__ANON_STATE#PC_<id>__`
/// means the `$` sits inside a nested block within a routine, so its counter
/// restarts on every call of that routine (see `anon_state_key`).
pub(super) fn anon_state_per_call(name: &str) -> bool {
    name.starts_with("__ANON_STATE#PC_")
}

impl Interpreter {
    pub(crate) fn resolve_hash_entry(
        &self,
        items: &crate::gc::Gc<crate::value::HashData>,
        key: &str,
    ) -> Value {
        match items.get(key) {
            Some(value) => match value.view() {
                // Phase 2 element container: a `:=`-bound entry holds a shared
                // `ContainerRef` cell; decontainerize on read (the chokepoint),
                // through `deref_container` like the array chokepoint, so an
                // itemized holder word (ADR-0079) reads as an itemized value.
                ValueView::ContainerRef(_) => value.deref_container(),
                _ => value.clone(),
            },
            None => Value::NIL,
        }
    }

    /// Resolve a hash's `:=`-bound element cells, returning a hash whose
    /// entries snapshot the cells' current values (assignment semantics).
    ///
    /// Everything else about the `HashData` travels along. Rebuilding a bare
    /// `Value::hash(map)` here silently dropped `original_keys` — and with it
    /// the object-hash keys — so `my Any:D %t{List:D} = ($(1, 2) => %h<k>,)`
    /// died with "expected List:D but got Str" purely because the VALUE came
    /// from a container read and brought this deref into play, while the same
    /// assignment with a literal value succeeded. `key_type`, `value_type`,
    /// `declared_type` and the `is default(...)` value were on the same cliff.
    pub(super) fn resolve_hash_for_iteration(
        &self,
        items: &crate::gc::Gc<crate::value::HashData>,
    ) -> Value {
        let resolved: Vec<(String, Value)> = items
            .iter()
            .filter_map(|(key, value)| match value.view() {
                // Decont a `:=`-bound shared cell: the resolved copy
                // snapshots the current value (assignment semantics).
                ValueView::ContainerRef(cell) => Some((key.clone(), cell.load())),
                _ => None,
            })
            .collect();
        let mut value = Value::hash_with_data(items.clone());
        value.with_hash_mut(|arc| {
            let data = crate::gc::Gc::make_mut(arc);
            for (key, resolved_value) in resolved {
                let resolved_value = if data.bare_values {
                    resolved_value
                } else {
                    resolved_value.itemize_for_hash_element()
                };
                data.map.insert(key, resolved_value);
            }
        });
        value
    }

    pub(super) fn resolve_array_entry(
        &self,
        items: &crate::gc::Gc<crate::value::ArrayData>,
        kind: ArrayKind,
        idx: usize,
        default: Value,
    ) -> Value {
        match items.get(idx) {
            Some(value) => match value.view() {
                // If the element is a hole (Package("Any") from deletion or
                // uninitialized gap) and a non-Nil default is available,
                // return the default instead of the hole value. An explicitly
                // assigned `Any` is data, not a hole (`my Mu @a; @a[0] = Any`
                // reads back `Any`, not the `Mu` default) -- `hole_at` is the
                // canonical discriminator.
                ValueView::Package(name)
                    if name == crate::sym!("Any") && !default.is_nil() && items.hole_at(idx) =>
                {
                    default
                }
                // An `Array`'s null slot -- one an `nqp::setelems` or an
                // `nqp::bindpos` past the end grew, holding the `Mu` marker --
                // reads as the container's default, as rakudo's `Array.AT-POS`
                // does (`nqp::ifnull(..., $!descriptor.default)`, #20085).
                ValueView::Package(name)
                    if kind.is_real_array() && name == crate::sym!("Mu") && items.hole_at(idx) =>
                {
                    if default.is_nil() {
                        items.array_hole_value()
                    } else {
                        default
                    }
                }
                // A `List` hole reads as `Nil` (rakudo's `List.AT-POS` on an
                // nqp null): the `Mu` slot a Match's `.list` view leaves for
                // an unbound positional capture (`match_list_view`).
                ValueView::Package(name)
                    if kind == ArrayKind::List
                        && name == crate::sym!("Mu")
                        && items.hole_at(idx) =>
                {
                    Value::NIL
                }
                // Shaped arrays are pre-allocated with Nil placeholders; an
                // uninitialized in-range slot reads as the element default
                // (e.g. 0 for `array[int]`). Non-shaped arrays may legitimately
                // hold Nil values, so this only applies to Shaped arrays.
                ValueView::Nil if kind.is_shaped() && !default.is_nil() => default,
                // Phase 2 element container: a `:=`-bound element holds a shared
                // `ContainerRef` cell. Reading the element decontainerizes it (the
                // single read chokepoint), so value contexts never see the cell.
                ValueView::ContainerRef(_) => value.deref_container(),
                // A bound slice can hold a deferred array-entry token for an
                // out-of-range element. Resolve it here just like a scalar bind:
                // the read must report the array hole without growing the array.
                ValueView::HashEntryRef { .. } => value.hash_entry_read(),
                _ => value.clone(),
            },
            None => default,
        }
    }

    pub(super) fn call_exists_pos(
        &mut self,
        instance: &Value,
        idx: Value,
        kind: SubscriptKind,
    ) -> Result<bool, RuntimeError> {
        // Which existence method the subscript asks for. When the compiler
        // recorded the bracket, the syntax decides: `$o[i]` is EXISTS-POS and
        // `$o{k}` / `$o<k>` is EXISTS-KEY, whatever the index's runtime type.
        //
        // Without a recorded bracket (a zen slice, or a target the compiler did
        // not recognise as an Index) fall back to the index-type heuristic:
        // a string index is associative, anything else positional with an
        // EXISTS-KEY fallback for an object that only does Associative (e.g.
        // zef's config object, which `handles <... EXISTS-KEY ...>` to a Hash
        // attribute and defines no EXISTS-POS).
        let method_order: &[&str] = match kind {
            SubscriptKind::Positional => &["EXISTS-POS"],
            SubscriptKind::Associative => &["EXISTS-KEY"],
            SubscriptKind::Unknown => match idx.view() {
                ValueView::Str(_) => &["EXISTS-KEY"],
                _ => &["EXISTS-POS", "EXISTS-KEY"],
            },
        };
        for method in method_order {
            match self.try_compiled_method_or_interpret(instance.clone(), method, vec![idx.clone()])
            {
                // `:exists` asks the answer for its `Bool`, so a user
                // `EXISTS-KEY` returning an object runs that object's own `Bool`
                // (Red's AST node throws `CX::Red::Bool` from it).
                Ok(value) => return self.eval_truthy_result(&value),
                Err(err) if err.is_dispatch_miss(method) => continue,
                Err(err) => return Err(err),
            }
        }
        // Nothing supplied the method. A positional subscript still has raku's
        // `Any.EXISTS-POS` to fall back on — the value is a one-element list
        // holding itself, so index 0 is the only one that exists. This is what
        // answers `Foo.new[0]:exists` for a class that declares neither
        // EXISTS-POS nor AT-POS. An associative subscript has no such default:
        // `Any.EXISTS-KEY` is always False.
        if kind == SubscriptKind::Positional {
            return Ok(match idx.view() {
                ValueView::Int(i) => i == 0,
                ValueView::Num(f) => f == 0.0,
                _ => false,
            });
        }
        Ok(false)
    }

    /// Apply a WhateverCode subscript (`*-1`) to the subscripted value's
    /// `.elems`, yielding the concrete index it stands for. Any other index is
    /// returned unchanged.
    pub(super) fn resolve_whatever_index_by_elems(
        &mut self,
        instance: &Value,
        idx: &Value,
    ) -> Result<Value, RuntimeError> {
        if !matches!(idx.view(), ValueView::Sub(..)) {
            return Ok(idx.clone());
        }
        let elems = self
            .try_compiled_method_or_interpret(instance.clone(), "elems", vec![])
            .unwrap_or(Value::int(0));
        let len = crate::runtime::to_int(&elems).max(0);
        self.call_index_code(idx, len)
    }

    /// How many positions `$obj[*]:exists` / `$obj[Inf]:exists` visits: the
    /// length of `$obj.list`, as in Rakudo -- a one-element list holding the
    /// object itself unless the class overrides `list`, whatever `elems` it
    /// declares.
    // Cost: O(n) for the object's own `list`, n = its length.
    fn whatever_exists_len(&mut self, instance: &Value) -> usize {
        match self.try_compiled_method_or_interpret(instance.clone(), "list", vec![]) {
            Ok(list) => match self.try_compiled_method_or_interpret(list, "elems", vec![]) {
                Ok(n) => crate::runtime::to_int(&n).max(0) as usize,
                Err(_) => 0,
            },
            Err(_) => 0,
        }
    }

    pub(super) fn instance_exists_pos_result(
        &mut self,
        instance: &Value,
        idx: &Value,
        effective_negated: bool,
        adverb_bits: u32,
        kind: SubscriptKind,
        deletes: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        // A `*-1`-style index is a WhateverCode: resolve it against the
        // subscripted thing's length before asking whether it exists, exactly
        // as the plain-value subscript path does.
        // (Between braces a code object is the key, #24405.)
        let resolved = match kind {
            SubscriptKind::Associative => idx.clone(),
            _ => self.resolve_whatever_index_by_elems(instance, idx)?,
        };
        let idx = &resolved;
        let pairs: Vec<(Value, bool)> = match idx.view() {
            ValueView::Array(items, ..) => {
                if let [only] = items.as_slice()
                    && matches!(only.view(), ValueView::Whatever)
                {
                    let len = self.whatever_exists_len(instance);
                    let mut pairs = Vec::with_capacity(len);
                    for i in 0..len {
                        let key = Value::int(i as i64);
                        pairs.push((key.clone(), self.call_exists_pos(instance, key, kind)?));
                    }
                    pairs
                } else if let [only] = items.as_slice()
                    && let ValueView::Num(f) = only.view()
                {
                    if f.is_infinite() && f.is_sign_positive() {
                        let len = self.whatever_exists_len(instance);
                        let mut pairs = Vec::with_capacity(len);
                        for i in 0..len {
                            let key = Value::int(i as i64);
                            pairs.push((key.clone(), self.call_exists_pos(instance, key, kind)?));
                        }
                        pairs
                    } else {
                        let mut pairs = Vec::with_capacity(items.len());
                        for key in items.iter() {
                            pairs.push((
                                key.clone(),
                                self.call_exists_pos(instance, key.clone(), kind)?,
                            ));
                        }
                        pairs
                    }
                } else {
                    let mut pairs = Vec::with_capacity(items.len());
                    for key in items.iter() {
                        pairs.push((
                            key.clone(),
                            self.call_exists_pos(instance, key.clone(), kind)?,
                        ));
                    }
                    pairs
                }
            }
            ValueView::Whatever => {
                let len = self.whatever_exists_len(instance);
                let mut pairs = Vec::with_capacity(len);
                for i in 0..len {
                    let key = Value::int(i as i64);
                    pairs.push((key.clone(), self.call_exists_pos(instance, key, kind)?));
                }
                pairs
            }
            ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {
                let len = self.whatever_exists_len(instance);
                let mut pairs = Vec::with_capacity(len);
                for i in 0..len {
                    let key = Value::int(i as i64);
                    pairs.push((key.clone(), self.call_exists_pos(instance, key, kind)?));
                }
                pairs
            }
            _ => vec![(
                idx.clone(),
                self.call_exists_pos(instance, idx.clone(), kind)?,
            )],
        };

        let is_multi = pairs.len() != 1
            || matches!(idx.view(), ValueView::Array(..) | ValueView::Whatever)
            || matches!(idx.view(), ValueView::Num(f) if f.is_infinite() && f.is_sign_positive());

        let result = if !is_multi {
            let (key, exists) = pairs[0].clone();
            super::vm_var_exists_ops::single_key_exists(
                key,
                exists,
                effective_negated,
                adverb_bits,
                // One index shows as one that is deleted too.
                deletes || !matches!(kind, SubscriptKind::Associative),
            )
        } else {
            match adverb_bits {
                0 | 5 => Value::array(
                    pairs
                        .iter()
                        .map(|(_, exists)| Value::truth(*exists ^ effective_negated))
                        .collect(),
                ),
                1 => {
                    let mut vals = Vec::new();
                    for (key, exists) in &pairs {
                        if *exists {
                            vals.push(key.clone());
                            vals.push(Value::truth(*exists ^ effective_negated));
                        }
                    }
                    Value::array(vals)
                }
                2 => {
                    let mut vals = Vec::new();
                    for (key, exists) in &pairs {
                        vals.push(key.clone());
                        vals.push(Value::truth(*exists ^ effective_negated));
                    }
                    Value::array(vals)
                }
                3 => {
                    let mut vals = Vec::new();
                    for (key, exists) in &pairs {
                        if *exists {
                            vals.push(Value::value_pair(
                                key.clone(),
                                Value::truth(*exists ^ effective_negated),
                            ));
                        }
                    }
                    Value::array(vals)
                }
                4 => {
                    let mut vals = Vec::new();
                    for (key, exists) in &pairs {
                        vals.push(Value::value_pair(
                            key.clone(),
                            Value::truth(*exists ^ effective_negated),
                        ));
                    }
                    Value::array(vals)
                }
                _ => Value::NIL,
            }
        };

        Ok(Some(result))
    }

    pub(crate) fn typed_container_default(&mut self, target: &Value) -> Value {
        // An Array's element default has one home, the store primitive's
        // (ADR-19506); only the nominal type object needs the interpreter.
        if let ValueView::Array(items, kind) = target.view() {
            if let Some(ty) = Self::written_smiley_type(
                items.declared_type.as_deref(),
                items.value_type.as_deref(),
            ) {
                return ty;
            }
            return items.nil_store_default(kind, |t| self.nominal_element_type_object(t));
        }
        if let ValueView::Hash(items) = target.view()
            && items.default.is_none()
            && let Some(ty) = Self::written_smiley_type(
                items.declared_type.as_deref(),
                items.value_type.as_deref(),
            )
        {
            return ty;
        }
        // Check for explicit `is default(...)` on the container first.
        if let Some(def) = self.container_default(target) {
            return def;
        }
        // An immutable `Map` has no containers to default, so a missing key
        // reads as `Nil` (raku: `Map.new((:a))<b>` is `Nil`, whereas a plain
        // `Hash` answers `Any`). This matters in a smartmatch: `'id' ~~ Any`
        // is true but `'id' ~~ Nil` is not, as in `when %constant-map{$_}`.
        if target.is_immutable_map() {
            return Value::NIL;
        }
        if let Some(info) = self.types.container_type_metadata(target) {
            // Native typed arrays default their elements to the native type's
            // zero value rather than the (uninstantiable) type object:
            // int -> 0, num -> 0e0, str -> "".
            if let Some(def) = crate::native_values::native_element_default(&info.value_type) {
                return def;
            }
            // Metadata with no element-type constraint (e.g. `:{...}` — an
            // object hash with only a key type) defaults like an untyped
            // container: `Any`.
            if info.value_type.is_empty() {
                return Value::package(crate::symbol::wk::any());
            }
            // A coercion-typed element (`my P() %h`) defaults to the TARGET type
            // object, as a `my P() $x` does: `%h<a>.new` is `P.new`.
            self.nominal_element_type_object(&info.value_type)
        } else if matches!(target.view(), ValueView::Hash(_))
            || matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array())
        {
            // An untyped Array/Hash defaults its missing elements to the `Any`
            // type object (raku: `my @a; @a[5]` is `Any`), not `Nil`. A *List*
            // (`(1,2,3)[11]`, `()[0]`) is out-of-range → `Nil`, so only a real
            // `Array` (`[...]`/`my @a`) gets the `Any` default.
            Value::package(crate::symbol::wk::any())
        } else if let Some(storage) =
            crate::vm::vm_storage_backed_instance::backing_container(target)
        {
            // Its element type is the backing container's (`is Array[Int]`).
            self.typed_container_default(&storage)
        } else if let ValueView::Instance { class_name, .. } = target.view() {
            // A user subclass of Array/Hash (`class A is Array {}`) defaults
            // its missing elements to `Any` like its base container does
            // (S12-introspection/WHAT.t: `A.new[0].WHAT === Any`).
            if self.class_inherits_array_or_hash(class_name.as_str()) {
                Value::package(crate::symbol::wk::any())
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        }
    }

    /// What a missing element of a container made by `Array[Int:D].new` reads
    /// as: `Int:D` itself. A `my Int:D @a`, whose elements read as `Int`,
    /// names no `declared` type.
    // Cost: O(t), t = length of the element type's name.
    fn written_smiley_type(declared: Option<&str>, element: Option<&str>) -> Option<Value> {
        let (declared, element) = (declared?, element?);
        let bare = crate::type_smiley::strip_type_smiley(element);
        (bare.len() < element.len() && declared.contains('['))
            .then(|| Value::package(Symbol::intern(element)))
    }

    /// The type object a `Nil` stored into an element typed `constraint`
    /// decays to: the nominal type, so a coercion-typed element (`my P() @a`)
    /// defaults to the TARGET type object, as a `my P() $x` does.
    // Cost: O(1) plus the constraint's alias resolution.
    pub(crate) fn nominal_element_type_object(&self, constraint: &str) -> Value {
        let nominal = self.nominal_type_object_name_for_constraint(constraint);
        Value::package(Symbol::intern(&nominal))
    }

    /// The state-store key for an anonymous state variable (`$++` / `++$`).
    ///
    /// An occurrence the PARSER classified as per-call — spelled
    /// `__ANON_STATE#PC_<id>__` because it sits inside a nested block within a
    /// routine — gets the innermost enclosing NON-BLOCK routine frame's
    /// invocation id folded into the key, so it starts fresh on every call of
    /// that routine. At the mainline there is no such frame and the id is a
    /// constant, so a top-level `$` keeps counting.
    ///
    /// The scope travels in the key's id half, not folded into the interned
    /// base string: a per-clone `#{scope}` suffix interned one never-freed
    /// `Symbol` per closure clone, and hid the entry from the dead-clone
    /// reaper (`reap_dead_state_scopes`, #9504). A routine-invocation scope
    /// comes from a different counter than closure ids, so the typed
    /// [`crate::state_scope::StateScopeId`] keeps the domains apart.
    pub(super) fn anon_state_key(&self, name: &str) -> Option<crate::state_scope::StateKey> {
        if !name.starts_with("__ANON_STATE#") {
            return None;
        }
        if anon_state_per_call(name) {
            // A deferred block can run after the routine which created it has
            // returned.  In that case the routine stack no longer identifies
            // the call, but the closure's state scope still does.  Use that
            // closure-instance scope first; the routine invocation remains a
            // fallback for the eager path and older call sites without one.
            // Ordinary inline blocks are cloned with their enclosing routine,
            // while direct closure dispatch supplies a fresh closure scope.
            // A deferred direct closure can run after the enclosing routine has
            // returned, so the closure scope is also the only surviving key in
            // that case. A closure frame is still a block frame, so use the
            // state scope itself to distinguish these two cases.
            let scope = if self.lexicals.state_scope_belongs_to_routine() {
                crate::state_scope::StateScopeId::Invocation(self.enclosing_routine_invocation_id())
            } else {
                self.lexicals
                    .state_scope_id
                    .get()
                    .unwrap_or(crate::state_scope::StateScopeId::Block(0))
            };
            Some((
                Symbol::intern(&format!("__anon_state::{name}")),
                Some(scope),
            ))
        } else {
            Some((Symbol::intern(&format!("__anon_state::{name}")), None))
        }
    }

    /// Invocation id of the innermost enclosing routine frame that is NOT a
    /// block/closure — the routine whose per-call block clones own a per-call
    /// anonymous state. 0 when the mainline is the innermost scope.
    fn enclosing_routine_invocation_id(&self) -> u64 {
        self.routine_stack()
            .iter()
            .rev()
            .find(|f| !f.is_block)
            .map(|f| f.invocation_id)
            .unwrap_or(0)
    }

    /// The value of a per-call anonymous state, which the state store owns
    /// OUTRIGHT: its `env` entry is written by `SetGlobal` and outlives the
    /// block clone, so on the first use in a new call the store legitimately
    /// misses while env still holds the previous call's value. Answering
    /// `default` on a miss is therefore part of the contract — falling through
    /// to the normal lookup chain would resurrect the stale count.
    ///
    /// `None` for every other name, so a caller chains this in FRONT of its
    /// usual lookup and leaves that lookup untouched.
    pub(super) fn per_call_anon_state_read(&self, name: &str, default: Value) -> Option<Value> {
        anon_state_per_call(name).then(|| self.anon_state_value(name).unwrap_or(default))
    }

    /// [`crate::vm::vm_var_ops::failure_subscript`] for the key on top of the stack of a hash
    /// element store (`%h{$f} = v`, `%h{$f} := v`, `%h{$f}++`):
    /// `postcircumfix:<{ }>` coerces the key with `.Str`, which throws an
    /// unhandled `Failure` before anything is stored (#21295).
    // Cost: O(1), plus the message for a handled Failure key.
    pub(super) fn failure_key_on_top(&mut self) -> Result<(), RuntimeError> {
        if !self.stack.last().is_some_and(|key| {
            crate::value::failure_class::is_failure_value(&key.deref_container())
        }) {
            return Ok(());
        }
        let key = self.stack.pop().unwrap_or(Value::NIL);
        let key = failure_subscript(key, false)?;
        self.stack.push(key);
        Ok(())
    }

    pub(super) fn anon_state_value(&self, name: &str) -> Option<Value> {
        let key = self.anon_state_key(name)?;
        self.lexicals.get_state_var(key).cloned()
    }

    pub(super) fn sync_anon_state_value(&mut self, name: &str, value: &Value) {
        if let Some(key) = self.anon_state_key(name) {
            loan_env!(self, set_state_var(key, value.clone()));
        }
    }

    /// The container of the anonymous state scalar `name` (a bare `$`), for a
    /// holder that outlives the expression: a shared cell that holds `held`, the
    /// value the scalar has now.
    // Cost: O(d), d = env tiers written through.
    pub(super) fn anon_state_cell(&mut self, name: &str, held: Value) -> Value {
        let cell = match self.anon_state_value(name) {
            Some(cell) if cell.is_container_ref() => {
                // `$ = 4` run again stores by name, beside the cell.
                if let ValueView::ContainerRef(inner) = cell.view()
                    && !held.is_container_ref()
                {
                    Value::store_through_cell(&inner, &held);
                }
                cell
            }
            _ if held.is_container_ref() => held,
            _ => held.into_container_ref(),
        };
        self.sync_anon_state_value(name, &cell);
        self.set_env_with_main_alias(name, cell.clone());
        cell
    }

    pub(crate) fn term_symbol_from_name(name: &str) -> Option<&str> {
        crate::compile_shared::term_symbol_from_name(name)
    }
}

pub(super) fn range_end_is_unbounded(end: i64) -> bool {
    end == i64::MAX
}

/// When binding a Proxy to a variable, update the captured envs of its
/// FETCH/STORE closures to include the Proxy itself under the variable name.
/// This simulates capture-by-reference for the common Proxy binding pattern:
///   `my $proxy := Proxy.new(STORE => -> $, \v { $proxy.VAR... })`
pub(super) fn update_proxy_closure_envs(val: Value, var_name: &str) -> Value {
    let ValueView::Proxy {
        storer,
        decontainerized,
        var_object,
        ..
    } = val.view()
    else {
        return val;
    };
    // `.VAR` hands the Proxy object itself: binding it keeps it that, so a
    // read does not FETCH it (#15893).
    if var_object {
        return val;
    }
    // A STORE that does not close over this variable, on a proxy that is
    // already a container, is bound as it is: rebuilding it unboxed and
    // reboxed both closures per bind (#15688).
    if !decontainerized
        && !matches!(storer.view(), ValueView::Sub(data) if data.env.contains_key(var_name))
    {
        return val;
    }
    let Some((new_fetcher, mut new_storer, subclass, _)) = val.into_proxy_parts() else {
        unreachable!("probed as Proxy above");
    };
    let mut storer_updated = false;

    // Only update the STORE closure (not FETCH) — STORE is the one that
    // typically references the Proxy variable (e.g., $proxy.VAR.history.push(...))
    if let ValueView::Sub(data) = new_storer.view()
        && data.env.contains_key(var_name)
    {
        storer_updated = true;
    }

    if !storer_updated {
        return Value::proxy_parts(new_fetcher, new_storer, subclass, false);
    }

    // Build the final Proxy value with updated closures.
    // We need two passes: first update the closures, then create the Proxy
    // that references the updated closures.
    if storer_updated {
        // Build a proxy reference to inject into the STORE closure.
        // Use the original (unmodified) closures to create a stable reference.
        let proxy_for_env = Value::proxy_parts(
            new_fetcher.clone(),
            new_storer.clone(),
            subclass.clone(),
            false,
        );
        new_storer.with_sub_mut(|data| {
            let data = crate::gc::Gc::make_mut(data);
            data.env.insert(var_name.to_string(), proxy_for_env);
        });
    }

    Value::proxy_parts(new_fetcher, new_storer, subclass, false)
}

/// Convert a Failure's exception Value into a RuntimeError.
fn failure_to_error(exception: &Value) -> RuntimeError {
    let message = if let ValueView::Instance { attributes, .. } = exception.view() {
        attributes
            .as_map()
            .get(crate::sym!("message"))
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| "Died".to_string())
    } else {
        "Died".to_string()
    };
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(exception.clone()));
    err
}

/// If the value is a Failure, throw its contained exception.
/// The subscript a Failure used as an index stands for: it sinks like any
/// other read of it, propagating the exception it wraps (`@a[1 div 0]`),
/// unless it was already handled, when a key subscript keys by its `.Str`
/// (rakudo answers the message once handled). Any other index as is.
// Cost: O(1), plus the message for a handled Failure key.
pub(super) fn failure_subscript(index: Value, is_positional: bool) -> Result<Value, RuntimeError> {
    let probe = index.deref_container();
    if !crate::value::failure_class::is_failure_value(&probe) {
        return Ok(index);
    }
    if !is_positional && probe.is_failure_handled() {
        return Ok(Value::str(probe.to_string_value()));
    }
    throw_if_failure(&probe)?;
    Ok(index)
}

pub(super) fn throw_if_failure(value: &Value) -> Result<(), RuntimeError> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::failure_class::is_failure_class(class_name) => {
            if let Some(ex) = attributes.as_map().get(crate::sym!("exception")) {
                value.mark_failure_handled();
                return Err(failure_to_error(ex));
            }
        }
        _ => {}
    }
    Ok(())
}

/// Whether a value used as a positional subscript index is a genuine
/// type object: a bare type (`ValueView::Package`, e.g. an uninitialized
/// `my $i;` read back, or `Int` used literally) or the uninitialized-slot
/// sentinel `ValueView::Nil` (itself undefined, like every type object).
/// raku's `postcircumfix:<[ ]>` refuses to index with either.
pub(super) fn is_type_object_index(value: &Value) -> bool {
    matches!(value.view(), ValueView::Nil | ValueView::Package(_))
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether the active state scope is the registration clone of the
    /// enclosing named routine rather than the identity of a direct callback.
    /// Carrier-evaluated blocks (notably string interpolation) inherit the
    /// routine's scope without pushing a block frame; direct map callbacks set
    /// the scope to their own fresh `SubData` identity instead.
    fn state_scope_belongs_to_routine(&self) -> bool {
        matches!(
            self.state_scope_id.get(),
            Some(
                crate::state_scope::StateScopeId::Routine(_)
                    | crate::state_scope::StateScopeId::Type(_)
            )
        )
    }
}
