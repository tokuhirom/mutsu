use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;
impl Interpreter {
    pub(crate) fn call_method_mut_with_values(
        &mut self,
        target_var: &str,
        target: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A user `IO::Handle` subclass overriding `WRITE`/`READ`/`EOF` routes
        // its high-level text methods through those overrides. The read-side
        // methods (`.read`, `.eof`, `.getc`, `.get`, ...) are mut-path methods
        // and arrive HERE, not at the two dispatch entries that already carried
        // the hook -- so they fell through to the native `IO::Handle` arm and
        // died with "Expected IO::Handle" for want of a real file descriptor,
        // while `.print` on the same object worked. See
        // `try_user_io_handle_method`.
        if let Some(result) = self.try_user_io_handle_method(&target, method, &args) {
            return result;
        }
        // Augmented native-type dispatch (mut-path twin of the non-mut guard in
        // `call_method_with_values`): see `native_lever_a_user_override`'s doc
        // comment. A native-typed receiver never carries an attribute cell, so
        // there is nothing for an augmented method to write back through — a
        // plain value dispatch (like the non-mut path) is the correct shape.
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        ) && self.native_lever_a_user_override(&target, method)
        {
            return self.call_method_with_values(target, method, args);
        }
        // ADR-0070 at the mutable dispatch entry -- the fourth place the builtin
        // layer is entered. The native array/hash mutator arms below run in
        // FRONT of the arity cascade and read `args` positionally, so a named
        // argument none of them accepts was appended as an ELEMENT
        // (`@a.push(:zzz)` stored the `Pair` where raku ignores it and leaves
        // the array alone) or counted as a positional (`@a.pop(:zzz)` died
        // "Too many positionals passed" where raku pops). Restricted to a
        // native container receiver: an `Instance`/`Package` may be a user class
        // whose own `push` genuinely declares a named parameter, and a `Mixin`
        // may carry a role method, so neither is touched here.
        let args = if matches!(target.view(), ValueView::Array(..) | ValueView::Hash(_)) {
            crate::builtins::strip_undeclared_nameds(method, &args).unwrap_or(args)
        } else {
            args
        };
        // Track B/Track C: an aggregate that lives in a shared `ContainerRef`
        // cell (a `state @a`/`state %h` under an active thread context — see
        // `exec_state_var_init_op`). Dispatch on the cell's CONTENT, then fold
        // the mutated aggregate back INTO the cell and re-point the env at the
        // cell, so every holder (other closures, other threads, the state
        // store) observes the mutation and the next op keeps cell semantics.
        // Without this, `@a.push` on a cell-held state array mis-dispatched
        // ("No such method 'push' for invocant of type 'Array'") whenever the
        // cell was seeded non-empty (pre-existing on the thread-spawn
        // migration path; also every second call once the state write-through
        // keeps the cell current).
        if let ValueView::ContainerRef(cell) = target.view() {
            let inner = cell.load();
            if matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmutwithvalues",
                    "container-ref-cell",
                );
                let cell = cell.clone();
                let result = self.call_method_mut_with_values(target_var, inner, method, args)?;
                if let Some(updated) = self.env.get(target_var).cloned()
                    && !updated.is_container_ref()
                    && matches!(updated.view(), ValueView::Array(..) | ValueView::Hash(..))
                {
                    *cell.lock().unwrap_or_else(|e| e.into_inner()) = updated;
                    self.env
                        .insert(target_var.to_string(), Value::container_ref(cell));
                }
                return Ok(result);
            }
        }
        // A scalar value held in a container cell (an `is rw` routine's tail
        // call on its own parameter reaches here with the parameter's cell, not
        // its value): a method call deconts its invocant, and a plain scalar
        // has no aggregate to fold back into the cell.
        if let ValueView::ContainerRef(cell) = target.view() {
            let inner = cell.load();
            if matches!(
                inner.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
            ) {
                return self.call_method_with_values(inner, method, args);
            }
        }
        let readonly_key = crate::runtime::sigilless_readonly_key(target_var);
        let alias_key = crate::runtime::sigilless_alias_key(target_var);
        let has_sigilless_meta =
            self.env.contains_key_sym(readonly_key) || self.env.contains_key_sym(alias_key);
        let scalar_like_target = target_var.starts_with('$')
            || (!target_var.starts_with('@')
                && !target_var.starts_with('%')
                && !target_var.starts_with('&')
                && !has_sigilless_meta);
        if scalar_like_target
            && args.is_empty()
            && matches!(method, "postfix:<++>" | "postfix:<-->")
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethodmutwithvalues",
                "incdec",
            );
            self.check_readonly_for_increment(target_var)?;
            let current = self.env.get(target_var).cloned().unwrap_or(target);
            let current = Self::normalize_incdec_source(current);
            let updated = if method == "postfix:<++>" {
                self.increment_value_smart(&current)?
            } else {
                self.decrement_value_smart(&current)?
            };
            self.env.insert(target_var.to_string(), updated);
            return Ok(current);
        }
        if method == "VAR" && args.is_empty() {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethodmutwithvalues",
                "var-reflect",
            );
            // Proxy (including subclasses): .VAR returns the proxy wrapped as a
            // ProxyObject so that subsequent method calls don't auto-FETCH.
            if matches!(target.view(), ValueView::Proxy { .. }) {
                return Ok(Value::proxy_var_object(target, target_var.to_string()));
            }
            if matches!(
                target.view(),
                ValueView::Instance { attributes, .. }
                    if attributes
                        .as_map()
                        .get("__mutsu_var_target")
                        .is_some_and(|v| matches!(v.view(), ValueView::Str(_)))
            ) {
                return Ok(target);
            }
            // A tied `@`/`%` variable (`my @a is DNA`, `my %h is Tk`) IS its own
            // container: raku answers `@a.VAR.^name` with the tie's class, not
            // `Array`/`Hash`. Without this the generic container-object
            // construction below reported the base container type and erased the
            // tie from every `.VAR`-based reflection.
            if (target_var.starts_with('@') || target_var.starts_with('%'))
                && Self::tied_instance_type_name(&target).is_some()
                && self.instance_is_tied(&target)
            {
                return Ok(target);
            }
            // An `@`/`%` name bound to something that is not a real Array/Hash
            // (`sub q(@c)` given a List or a Seq, `my @r := 1..3`,
            // `my %m := Map.new(...)`) has no Array/Hash container of its
            // own: raku's `.VAR` is the bound object, so `.VAR.^name` is
            // `List`/`Range`/`Map` (#22906).
            if target_var.starts_with('@') || target_var.starts_with('%') {
                let bound_not_container = target.with_deref(|v| match v.view() {
                    ValueView::Array(_, kind) => !kind.is_real_array(),
                    ValueView::Seq(_)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. } => true,
                    ValueView::Hash(data) => {
                        Self::hashdata_type_info(&data)
                            .and_then(|info| info.declared_type)
                            .is_some_and(|dt| dt == "Map")
                    }
                    _ => false,
                });
                if bound_not_container {
                    return Ok(target);
                }
            }
            // A `@`/`%` variable's `.VAR.name` is its container's descriptor
            // name, not the variable's syntactic one: the declaration that
            // named the container (`my @x`, `state @x`, an attribute), however
            // many parameters it was passed through, else "element" (a literal,
            // slurpy, `is copy` or `:=`-bound container is anonymous in
            // rakudo). Text::CSV's `method CSV` gates on
            // `@kh.VAR.name ne "element"`.
            let container_source_name = (target_var.starts_with('@')
                || target_var.starts_with('%'))
            .then(|| {
                let mut named = target.clone();
                named.name_attribute_container(Some(target_var));
                named
                    .with_deref(|v| match v.view() {
                        // A shaped array names no variable.
                        ValueView::Array(_, crate::value::ArrayKind::Shaped) => None,
                        ValueView::Array(data, _) => {
                            data.descriptor_name.as_ref().map(|s| s.to_string())
                        }
                        ValueView::Hash(data) => {
                            data.descriptor_name.as_ref().map(|s| s.to_string())
                        }
                        _ => None,
                    })
                    .or_else(|| Some("element".to_string()))
            })
            .flatten();
            // A `$` name bound directly to an immutable value has no container
            // at all in Raku -- `my $b := 1` / `my constant $PI = 3.14` / a
            // topic aliased to a literal all report `.VAR` as the *value*
            // (`Int`, `Rat`, ...), not `Scalar`. That is exactly the
            // `ReadonlyKind::Immutable`/`ImmutableValue` distinction recorded
            // when the name was marked readonly; a readonly *binding* that does
            // own a container (`ReadonlyKind::Alias`: a non-`is rw` parameter, a
            // `for @a -> $v` alias) still reports `Scalar`, as Raku does.
            //
            // Probed BEFORE the `var_meta_value` cache: "this name has no
            // container right now" is a live property of the current binding,
            // and the cache is keyed by name alone. `for @a { .VAR }` followed
            // by `for 1,2 { .VAR }` shares the key `_`, so a cached `Scalar`
            // meta from the first loop answered the second one.
            // An item (`my \x = $(1, 2)`, `for $%h -> \x`) is a Scalar around
            // its list, whatever the name was bound to.
            let holds_item = crate::vm::vm_value_binding::bind_source_is_itemized_aggregate(&target);
            if !holds_item && self.scalar_name_has_no_container(target_var) {
                return Ok(target);
            }
            // A scalar attribute (`$!v` / `$.v`, local name `!v` / `.v`) bound
            // to an aggregate (`$!v := Array.new`) holds the aggregate itself,
            // not a `Scalar` around it; an assignment stores it itemized. The
            // slot keeps that difference across methods, so reflect it here.
            if target_var.starts_with(['!', '.'])
                && (matches!(
                    target.view(),
                    ValueView::Array(_, kind) if kind == ArrayKind::Array
                ) || matches!(target.view(), ValueView::Hash(_))
                    && !target.hash_is_itemized())
            {
                return Ok(target);
            }
            // A sigil-less constant — a term, reached here by its spelling when
            // the compiler could not see it (a `require`d import) — has no
            // container either (#9962).
            if !holds_item
                && !target_var.starts_with(['$', '@', '%', '&'])
                && !self.env.contains_key(target_var)
                && self.term_value(target_var).is_some()
            {
                return Ok(target);
            }
            // Nor has an enum's value under its own name.
            if let Some(term) = target_var.strip_prefix('\\')
                && !has_sigilless_meta
                && matches!(target.view(), ValueView::Enum { key, .. } if key.as_str() == term)
            {
                return Ok(target);
            }
            // A term of an enclosing scope is what that scope bound: the markers
            // below may be those of the calling frame's term.
            let free_term = self.free_term_is_value(target_var);
            if free_term == Some(true) && !holds_item {
                return Ok(target);
            }
            // Probe the live binding before the name-keyed cache (#9346).
            // A sigilless term bound to an unitemized Array has no Scalar (#17707).
            let readonly_key = crate::runtime::sigilless_readonly_key(target_var);
            let alias_key = crate::runtime::sigilless_alias_key(target_var);
            let has_sigilless_meta =
                self.env.contains_key_sym(readonly_key) || self.env.contains_key_sym(alias_key);
            if has_sigilless_meta && free_term.is_none() && !holds_item {
                // A sigilless raw parameter aliases an aggregate caller
                // directly (`sub f(\x) { x.VAR } ; f(@a)`).  Its local value
                // is still the Array/List/Hash itself, but the parameter name
                // has no sigil, so the generic reflection path below would
                // incorrectly manufacture a Scalar descriptor.  Preserve the
                // aggregate's own container identity, just as `@a.VAR` does.
                if !target_var.starts_with(['$', '@', '%', '&'])
                    && let Some(source) = self.env.get_sym(alias_key).and_then(|value| match value
                        .view()
                    {
                        ValueView::Str(source) => Some(source.to_string()),
                        _ => None,
                    })
                    && ((source.starts_with('@') && matches!(target.view(), ValueView::Array(..)))
                        || (source.starts_with('%')
                            && matches!(target.view(), ValueView::Hash(..))))
                {
                    return Ok(target);
                }
                let readonly = self
                    .env
                    .get_sym(readonly_key)
                    .is_some_and(|v| matches!(v.view(), ValueView::Bool(true)));
                let real_array =
                    matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array());
                let itemized_array =
                    matches!(target.view(), ValueView::Array(_, kind) if kind.is_itemized());
                if readonly && (!real_array || (target_var.starts_with('\\') && !itemized_array)) {
                    return Ok(target);
                }
            }
            // A `$` name whose container is a shared cell that knows the
            // variable it was declared as reports that name (#11196).
            let cell_name = self.scalar_container_name(target_var, &target);
            let display_name = if let Some(src) = container_source_name.clone().or(cell_name) {
                src
            } else if target_var.starts_with('$')
                || target_var.starts_with('@')
                || target_var.starts_with('%')
                || target_var.starts_with('&')
            {
                target_var.to_string()
            } else {
                format!("${}", target_var)
            };
            // ADR-21433 D2: the container the name is bound to right now.
            let mut cell_id = self.var_reflection_cell_id(target_var);
            // A role mixed in through another name for the same container
            // (`$x.VAR does R; my $y := $x`) lives on the container (#22983).
            if let Some(existing) = self
                .var_mixin_on_container(target_var)
                .or_else(|| self.var_meta_value(target_var))
            {
                // A role mixed into the descriptor (`$x.VAR does R`) caches
                // the mixin; its identity and name are the descriptor
                // instance's inside it (#22367).
                let descriptor = match existing.view() {
                    ValueView::Mixin(inner, _) => (**inner).clone(),
                    _ => existing.clone(),
                };
                // The cached meta instance goes stale when the SAME param name
                // is re-bound differently on a later call of the sub (call 1
                // unsupplied -> "element", call 2 supplied -> the param /
                // caller name, or a `$` param aliasing a different caller
                // variable, #11196): only reuse it when its recorded name
                // matches the current binding's descriptor name.
                let expected = display_name.clone();
                let cached_name = match descriptor.view() {
                    ValueView::Instance { attributes, .. } => attributes
                        .as_map()
                        .get("name")
                        .map(Value::to_string_value)
                        .unwrap_or_default(),
                    _ => expected.clone(),
                };
                // A rebind (`$a := $b`) keeps the descriptor name `$b` but
                // moves the name to another container (ADR-21433 D2).
                let mut same_container = cell_id.is_none_or(|id| {
                    matches!(descriptor.view(), ValueView::Instance { id: cached, .. } if cached == id)
                });
                // The name was boxed into a cell at run time after this
                // reflection was minted (an `EVAL`'d closure over it): the
                // container is the same, so the cell takes the reflection's
                // id (#22042).
                if !same_container
                    && cached_name == expected
                    && let ValueView::Instance { id: cached, .. } = descriptor.view()
                    && self.adopt_reflection_identity(target_var, cached)
                {
                    same_container = true;
                    cell_id = Some(cached);
                }
                if cached_name == expected && same_container {
                    // ADR-0064: the descriptor delegates every non-container
                    // method to the value the container holds, so refresh that
                    // snapshot before handing the cached instance back --
                    // `my $x = 1; $x.VAR.raku; $x = 2; $x.VAR.raku` must read
                    // 2. Written in place through the shared attribute cell so
                    // the instance keeps its identity (ADR-0057) and any role
                    // mixed into it by `trait_mod:<does>`.
                    if let ValueView::Instance { attributes, .. } = descriptor.view() {
                        attributes.insert(
                            "__mutsu_var_value",
                            self.var_meta_contained_snapshot(target_var, &target),
                        );
                    }
                    return Ok(existing);
                }
            }
            // A scalar `:=`-bound to a container (`my $r := @a` / `:= %h` /
            // `:= (1,2,3)`) has no Scalar container of its own — the binding
            // aliases the container directly — so `.VAR` returns the bound value
            // itself and `.VAR.^name` reflects the container type (List/Array/
            // Hash/...), not Scalar. The binding's own holder word records
            // such binds (`bound_decont_holder`, ADR-0097 §18).
            if !holds_item
                && !target_var.starts_with('@')
                && !target_var.starts_with('%')
                && !target_var.starts_with('&')
                && self
                    .env
                    .get(target_var)
                    .is_some_and(Self::binding_reads_bound_decont)
            {
                return Ok(target);
            }
            // A `&` name a routine declaration (`sub h {}`) or a readonly
            // parameter (`sub f(&cb)`) bound has no container: `.VAR` is the
            // routine itself (rakudo). A `my &f` variable is a `Scalar` whose
            // `.of` is `Callable` (#21610).
            let code_var = target_var.starts_with('&');
            if code_var
                && (!self.env.contains_key(target_var) || self.lexicals.readonly_kind(target_var).is_some())
            {
                return Ok(target);
            }
            let class_name = if target_var.starts_with('@') {
                "Array"
            } else if target_var.starts_with('%') {
                "Hash"
            } else {
                // A native-typed lexical's container is a native reference.
                self.running_baked_scalar_type(target_var)
                    .or_else(|| self.var_type_constraint(target_var))
                    .and_then(|tc| crate::native_types::native_lex_ref_class(&tc))
                    .unwrap_or("Scalar")
            };
            let mut attributes = HashMap::new();
            attributes.insert("name".to_string(), Value::str(display_name));
            attributes.insert(
                "__mutsu_var_target".to_string(),
                Value::str(target_var.to_string()),
            );
            attributes.insert(
                "dynamic".to_string(),
                Value::truth(self.is_var_dynamic(target_var)),
            );
            // Add .default: explicit `is default(...)` value, or type object
            // for typed variables, or (Any) for untyped. Prefer the value-carried
            // default (HashData/ArrayData) so it survives raw-parameter binding
            // and list construction, where the by-name `var_default` lookup
            // (the variable's original name) no longer resolves.
            // A name `:=`-bound to another container (`my $y := $typed`)
            // reports that container's descriptor when it has no declaration
            // of its own (#18764).
            // Bound over a declaration of its own, that container answers
            // alone (#25692).
            let other_container = Symbol::lookup(target_var)
                .filter(|_| !target_var.starts_with(['@', '%', '&']))
                .and_then(|name| self.other_container_of(name));
            let own_declaration = other_container.is_none();
            let bound_cell = other_container.or_else(|| {
                self.env.get(target_var).and_then(|v| match v.view() {
                    ValueView::ContainerRef(cell) => Some(cell.clone()),
                    _ => None,
                })
            });
            let bound_of = bound_cell
                .as_ref()
                .and_then(crate::value::lookup_container_constraint);
            let default_val = if let Some(def) = Self::value_carried_default(&target) {
                def
            } else if let Some(def) = self.var_default(target_var) {
                def.clone()
            } else if let Some(def) = bound_cell.as_ref().and_then(|c| c.default_value()) {
                def
            } else if let Some(tc) = self
                .running_baked_scalar_type(target_var)
                .filter(|_| own_declaration)
                .or_else(|| self.var_type_constraint(target_var))
                .or_else(|| bound_of.clone())
            {
                // A `CORE::` pin only steers the type check (#23111).
                Value::package(Symbol::intern(tc.strip_prefix("CORE::").unwrap_or(&tc)))
            } else if code_var {
                Value::package(crate::sym!("Callable"))
            } else if matches!(target_var, "$/" | "$!" | "/" | "!") {
                // The match/error special vars default to Nil, not Any
                // (S02-types/nil.t: `$/.VAR.default === Nil`).
                Value::NIL
            } else {
                Value::package(crate::symbol::wk::any())
            };
            attributes.insert("default".to_string(), default_val.deitemize_element());
            // ADR-0064: the value this container currently holds. The descriptor
            // is transparent for ordinary method dispatch, and this is what those
            // methods are asked about. Prefer the shared `ContainerRef` cell when
            // the variable has one (then every read through the descriptor is
            // live); otherwise snapshot the value the VM handed us, which is
            // authoritative at this instant even when the env half of the dual
            // store has not been synced from `locals` yet.
            attributes.insert(
                "__mutsu_var_value".to_string(),
                self.var_meta_contained_snapshot(target_var, &target),
            );
            // Add .of: type constraint of the variable, else that of the cell
            // it is `:=`-bound to (`my $y := $typed`; #18764), Mu otherwise.
            let of_val = if let Some(tc) = self
                .running_baked_scalar_type(target_var)
                .filter(|_| own_declaration)
                .or_else(|| self.var_type_constraint(target_var))
                .or(bound_of)
            {
                // A `CORE::` pin only steers the type check (#23111).
                Value::package(Symbol::intern(tc.strip_prefix("CORE::").unwrap_or(&tc)))
            } else if code_var {
                Value::package(crate::sym!("Callable"))
            } else {
                Value::package(crate::sym!("Mu"))
            };
            attributes.insert("of".to_string(), of_val);
            // ADR-0057: when `target_var` is CURRENTLY a shared `ContainerRef`
            // cell (the compiler forces this for a captured/free `.VAR`
            // target — see `register_container_ref_capture_if_free`'s call
            // site in `compile_expr_method_on_var`), derive the reflection
            // Instance's identity from the cell's own stable address instead
            // of the next value from the process-global monotonic counter.
            // `.WHICH` is purely `"{class_name}|{id}"` (see the `WHICH`
            // dispatch), so any two frames holding the SAME cell — the
            // declaring frame and every closure/named-sub/method that
            // captured it — independently derive the SAME id and therefore
            // an identical `.WHICH`, with no cross-frame cache write-back of
            // any kind: identity falls out of already-shared structure
            // rather than a synthetic, frame-local cache entry. `target` at
            // this point is always the already-dereferenced value (`GetGlobal`
            // /`GetUpvalue` never leave a cell on the stack), so the raw env
            // entry is peeked directly. A plain (never-captured-by-`.VAR`)
            // variable never gets boxed and keeps the existing same-frame
            // `var_meta_value` cache identity, unchanged.
            let meta = match cell_id {
                Some(id) => {
                    let id = self.take_var_reflection_cell_id(target_var).unwrap_or(id);
                    Value::make_instance_with_id(Symbol::intern(class_name), attributes, id)
                }
                None => Value::make_instance(Symbol::intern(class_name), attributes),
            };
            self.set_var_meta_value(target_var, meta.clone());
            return Ok(meta);
        }
        // .of returns the element type constraint of a container
        if method == "of"
            && args.is_empty()
            && (target_var.starts_with('@') || target_var.starts_with('%'))
            && !self.types.mixin_composes_method(&target, "of")
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethodmutwithvalues", "of");
            // `%`/`@` variables route their method calls through this mutable
            // dispatch path. A statically composed container role keeps its
            // type parameter on the class, not in the backing Hash/Array, so
            // consult that metadata before the generic variable constraint.
            if let ValueView::Instance { class_name, .. } = target.view()
                && let Some(value_type) =
                    self.composed_container_role_value_type(class_name.as_str())
            {
                return Ok(Value::package(Symbol::intern(&value_type)));
            }
            if let Some(value_type) = self.mixin_container_role_value_type(&target) {
                return Ok(value_type);
            }
            // Embedded metadata first: it travels with the value, so it stays
            // correct when a recursive call clobbers the name-keyed constraint
            // store (`my @ret := Array[T].new` re-bound in an inner frame).
            let type_name = self
                .types.container_type_metadata(&target)
                .map(|info| info.value_type)
                .filter(|t| !t.is_empty())
                .or_else(|| self.var_type_constraint(target_var))
                .unwrap_or_else(|| "Mu".to_string());
            return Ok(Value::package(Symbol::intern(&type_name)));
        }

        // A receiver-mutating built-in method answered from its row
        // (ADR-11276 §9.23): `BagHash.add`/`remove` and the QuantHash mutators
        // (`SetHash.set`/`unset`, `.grab`, `.grabpairs`) write the shared node
        // in place, so there is no variable to write back: every holder
        // already sees the change.
        {
            let mut place = crate::builtins::method_table::ReceiverPlace::var(target_var, &target);
            if let Some(result) = crate::builtins::method_table::invoke_mut(
                self,
                &mut place,
                Symbol::intern(method),
                &args,
            ) {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmutwithvalues",
                    "mut-row",
                );
                return result;
            }
        }

        // map with rw binding: mutations to $_ inside map should write back to the
        // source array elements (Raku semantics: $_ is rw-bound in map).
        // The rw-map fast path materializes the source (for `$_`-mutating blocks
        // like `@a.map({ $_++ })`). An infinite sequence/closure spec must stay
        // lazy — fall through to the lazy `map` pipeline in `call_method_with_values`
        // (L2b). Writeback is meaningless on an unbounded array anyway.
        //
        // A Proxy bound to an `@` attribute (`nqp::bindattr` of Red's
        // relationships) is FETCHed first, and a receiver that is a user class
        // with its own `map` (Red's `ResultSeq`) is not an array to write back
        // into: its method answers, as it does for `$obj.map`.
        let target = if method == "map"
            && target_var.starts_with('@')
            && matches!(target.view(), ValueView::Proxy { .. })
        {
            self.auto_fetch_proxy(&target)?
        } else {
            target
        };
        let user_map_receiver = method == "map"
            && match target.view() {
                ValueView::Instance { class_name, .. } => {
                    self.has_user_method_including_role(class_name.as_str(), "map")
                }
                ValueView::Mixin(..) => self.types.mixin_composes_method(&target, "map"),
                _ => false,
            };
        if method == "map"
            && target_var.starts_with('@')
            && !user_map_receiver
            // An `@` variable bound to a non-array object (a NativeCall
            // `CArray` is an instance, possibly under a role mixin): there is
            // no array to write back into, and `value_to_list` would see ONE
            // item. The ordinary dispatcher iterates it, as `$z.map` does for
            // the same object.
            && !match target.view() {
                ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Instance { .. }),
                ValueView::Instance { .. } => true,
                _ => false,
            }
            // A live gather/pipe has no eager item snapshot to put into the
            // deferred map body. Let the ordinary map dispatcher preserve
            // its lazy source instead of turning it into an empty Seq.
            && !matches!(target.view(), ValueView::LazyList(ll) if ll.needs_vm_lazy_dispatch())
            // An array whose tail is still unread (`my @a = 1..Inf`) holds
            // only the elements read so far: its lazy view is mapped.
            && !matches!(target.view(), ValueView::Array(_, kind) if kind.is_lazy())
        {
            return self.map_rw_writeback_seq(&target, &args);
        }
        if let Some(source) = Self::named_hash_iteration_source(target_var, &target, method, &args) {
            return self.call_method_with_values(source, method, args);
        }

        // SharedPromise/SharedChannel are internally mutable — delegate to immutable dispatch
        if matches!(target.view(), ValueView::Promise(_) | ValueView::Channel(_)) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethodmutwithvalues",
                "promise-channel-delegate",
            );
            return self.call_method_with_values(target, method, args);
        }

        if let Some((class_name, attributes, target_id)) = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => Some((class_name, attributes.clone(), id)),
            _ => None,
        } {
            // A metaobject method (`$metaobject.name($obj)`) on a HOW instance is a
            // ClassHOW method, NOT an rw-accessor write. The HOW instance stores a
            // `name` attribute, so without this the `args.len() == 1` rw-accessor
            // setter below would treat `$mo.name(1)` as `name = 1` and return the
            // argument. Route it to the ClassHOW dispatcher (which mirrors the
            // non-mut `dispatch_instance_and_fallback` classhow path).
            if crate::runtime::methods_native_bypass::is_classhow_method(method)
                && (Self::is_metamodel_how(&class_name)
                    || self.is_metamodel_how_class(class_name.as_str()))
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmutwithvalues",
                    "classhow",
                );
                let how_args = self.how_dispatch_args(&attributes, method, &args);
                return self.dispatch_classhow_method(method, how_args);
            }
            // A built-in iterator's protocol methods are rows of the `Iterator`
            // and `PredictiveIterator` roles, found by their owner; they commit
            // through the instance's shared cell (ADR-11276 §9.126).
            if class_name == crate::sym!("Iterator") {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmutwithvalues",
                    "iterator-protocol",
                );
                // The rows are the opaque shapes' (`Iterator`, `PredictiveIterator`),
                // reached by the by-name dispatch.
                return self.call_method_with_values(target, method, args);
            }

            // Handle delegation methods: forward the call to the delegate
            if let Some(method_def) =
                self.resolve_method(class_name.as_str(), method, &args, &target)?
                && method_def.delegation.is_some()
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmutwithvalues",
                    "delegation",
                );
                let (attr_var_name, target_method) = method_def.delegation.as_ref().unwrap();
                let is_method_based = attr_var_name.starts_with('&');
                let attr_key = attr_var_name
                    .trim_start_matches('&')
                    .trim_start_matches('.')
                    .trim_start_matches('!');
                let delegate = if is_method_based {
                    let source_method = attr_var_name.trim_start_matches('&').to_string();
                    let invocant_val =
                        Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target);
                    self.call_method_with_values(invocant_val, &source_method, Vec::new())?
                } else {
                    attributes
                        .as_map()
                        .get(attr_key)
                        .cloned()
                        .unwrap_or(Value::NIL)
                };
                if delegate == Value::NIL {
                    return Err(RuntimeError::new(format!(
                        "No such method '{}' for invocant of type '{}'",
                        target_method,
                        crate::value::user_facing_type_name(&class_name.resolve())
                    )));
                }
                let was_proxy = delegate.clone().deref_container().is_proxy_value();
                // An attribute promoted to a Scalar cell (`my $r := $!raw` in
                // one of the class's methods binds it) holds that cell: the
                // method is called on the object in it, as the non-mut
                // `forward_resolved_delegation` does, and the updated delegate
                // goes back into the cell, keeping every alias of it live.
                let attr_cell = match delegate.view() {
                    ValueView::ContainerRef(cell)
                        if !is_method_based && !delegate.container_ref_is_itemized() =>
                    {
                        Some(cell.clone())
                    }
                    _ => None,
                };
                let delegate = self.fetch_proxy_delegate(delegate)?;
                let delegate = if attr_cell.is_some() {
                    delegate.deref_container()
                } else {
                    delegate
                };
                if let Some(element) =
                    self.delegated_element_container(&delegate, target_method, &args)
                {
                    return Ok(element);
                }
                // Determine sigil for temp var based on delegate type
                let sigil = match delegate.view() {
                    ValueView::Array(..) => "@",
                    ValueView::Hash(_) => "%",
                    _ => "$",
                };
                let temp_var = format!("{}__mutsu_delegation_tmp__", sigil);
                // The name is fixed, so a delegation nested inside this one (a
                // delegated `self.n` in the block a delegated `protect` runs)
                // reuses it: save the binding found here and put it back,
                // or the outer write-back reads the inner one's removal and
                // stores Nil into its own attribute.
                let saved_temp = self.env.get(&temp_var).cloned();
                self.env.insert(temp_var.clone(), delegate.clone());
                // A delegated method whose target class declares a `proto method`
                // must run that proto body first (its `{*}` dispatches to the
                // matching multi). The mut dispatch below
                // (`call_method_mut_with_values`) skips the proto, so intercept it
                // here — mirroring the non-mut `forward_resolved_delegation` path,
                // which forwards through `call_method_with_values` (proto-aware).
                // The proto is looked up on the object the attribute holds: a
                // delegate attribute can hold its value in a container cell (a
                // `temp $!logger.level = ...` in the delegator's method makes
                // one), which names no class, so the proto body was skipped and
                // `{*}`'s multi ran unguarded (Template::Mustache's `has
                // $.logger handles <log>` logged every Debug line).
                let proto_invocant = delegate.clone().deref_container();
                let result = if let Some(proto_result) =
                    self.try_proto_method_body(&proto_invocant, target_method, &args)
                {
                    proto_result
                } else {
                    self.call_method_mut_with_values(&temp_var, delegate, target_method, args)
                };
                // Read back the potentially-updated delegate
                let updated_delegate = self.env.get(&temp_var).cloned().unwrap_or(Value::NIL);
                match saved_temp {
                    Some(prev) => self.env.insert(temp_var.clone(), prev),
                    None => self.env.remove(&temp_var),
                };
                let result = result?;
                // A Proxy attribute keeps its Proxy: the fetched value is not stored back.
                if let Some(cell) = attr_cell.filter(|_| !was_proxy) {
                    let _ = cell.store(updated_delegate);
                } else if !is_method_based && !was_proxy {
                    // Write the updated delegate back into the frontend's live cell.
                    let mut updated = attributes.to_map();
                    updated.insert(attr_key.to_string(), updated_delegate);
                    let written =
                        Value::write_back_sharing(&attributes, class_name, updated, target_id).with_itemization_of(&target);
                    if !self.store_invocant_by_name(target_var, &written) {
                        self.env.insert_through(target_var.to_string(), written);
                    }
                }
                return Ok(result);
            }


            // `Proc::Async`'s, `Supply`'s, `IO::CatHandle`'s, `Supplier`'s, the
            // schedulers' and the handle classes' methods are rows, found by their
            // owner; they commit through the instance's shared cell (ADR-11276
            // §9.128, §9.130, §9.132, §9.133, §9.157).
            // A method the subclass (or a role mixed in place) declares itself
            // wins over the row, as in the immutable entry
            // (`methods_instance_ops.rs`).
            if let Some(owners) = self.carried_state_owners_of(&target)
                && !self.has_user_method(class_name.as_str(), method)
                && let Some(result) = crate::builtins::method_table::invoke_owner(
                    self,
                    owners,
                    method,
                    &args,
                    || target.clone(),
                )
            {
                return result;
            }
            if self.is_native_method(class_name.as_str(), method) {
                crate::vm::vm_stats::record_dispatch_entry_outcome(
                    "callmethodmutwithvalues",
                    "native",
                );
                if self.is_cathandle_open(class_name.as_str(), method) {
                    return Ok(target);
                }
                // Try mutable dispatch first; if no mutable handler, fall back to immutable
                match self.call_native_instance_method_mut_in_place(
                    &attributes,
                    class_name.as_str(),
                    method,
                    args.clone(),
                ) {
                    Ok(result) => {
                        // The delta commit already landed in the shared cell, so
                        // rebinding the name is all that is left (no second write
                        // of a whole map, which is what lost concurrent updates).
                        let shared = Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target);
                        if !self.store_invocant_by_name(target_var, &shared) {
                            self.env.insert_through(target_var.to_string(), shared);
                        }
                        return Ok(result);
                    }
                    Err(err) => {
                        if err.message.starts_with("No native mutable method") {
                            let cls = class_name.resolve();
                            if crate::runtime::native_methods::native_method_blocks_on_other_thread(&cls, method) {
                                let snapshot = attributes.to_map();
                                return self
                                    .call_native_instance_method(&cls, &snapshot, method, args);
                            }
                            return self.call_native_instance_method(
                                &cls,
                                &attributes.as_map(),
                                method,
                                args,
                            );
                        }
                        return Err(err);
                    }
                }
            }
            // A class-level public accessor shadows a same-named method from a
            // composed role. The VM opcode handles ordinary zero-argument
            // accessor reads before entering this runtime mut-dispatch lane,
            // but delegated `handles` calls arrive here directly. Keep the
            // same per-MRO precedence so `Card.street` reads its delegated
            // address attribute instead of Contact::Address.street's type
            // object method.
            if args.is_empty()
                && matches!(
                    self.resolve_user_method_or_accessor(class_name.as_str(), method),
                    Some(crate::runtime::UserMethodOrAccessor::Accessor)
                )
            {
                return self.call_method_with_values(target, method, args);
            }
            if self.has_user_method(class_name.as_str(), method) {
                crate::vm::vm_stats::record_dispatch_entry_outcome(
                    "callmethodmutwithvalues",
                    "user",
                );
                // ADR-0019 F6: VM-level direct-dispatch path first (see
                // `try_dispatch_compiled_method_direct`'s doc comment). `target`
                // and `attributes` share the same underlying cell (ADR-0013),
                // and `dispatch_compiled_method` already commits any reconciled
                // attribute map back through that cell, so a fresh
                // `attributes.to_map()` read after the call reflects the
                // post-mutation state without needing the carrier's own
                // returned snapshot (same reasoning as the mut-lvalue and
                // instance-ops families' own migrations).
                if let Some(result) =
                    self.try_dispatch_compiled_method_direct(&target, method, &args)
                {
                    let result = result?;
                    let updated_clone = attributes.to_map();
                    self.env.insert(
                        target_var.to_string(),
                        Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target),
                    );
                    if result.is_proxy_value()
                        && self.should_fetch_returned_proxy(class_name.as_str(), method)
                        && matches!(result.view(), ValueView::Proxy { .. })
                    {
                        return self.proxy_fetch(
                            &result,
                            Some(target_var),
                            class_name.as_str(),
                            &updated_clone,
                            target_id,
                        );
                    }
                    return Ok(result);
                }
                let (result, updated) = self.run_instance_method_at(
                    "mutdispatch",
                    class_name.as_str(),
                    attributes.to_map(),
                    method,
                    args,
                    Some(target.clone()),
                )?;
                let updated_clone = updated.clone();
                attributes.commit_attrs(updated);
                let shared = Value::instance_sharing_cell(&attributes, class_name, target_id).with_itemization_of(&target);
                if !self.store_invocant_by_name(target_var, &shared) {
                    self.env.insert_through(target_var.to_string(), shared);
                }
                // Auto-FETCH if the method returned a Proxy
                if result.is_proxy_value()
                    && self.should_fetch_returned_proxy(class_name.as_str(), method)
                    && matches!(result.view(), ValueView::Proxy { .. })
                {
                    return self.proxy_fetch(
                        &result,
                        Some(target_var),
                        class_name.as_str(),
                        &updated_clone,
                        target_id,
                    );
                }
                return Ok(result);
            }
        }
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmutwithvalues", "user");
        self.call_method_with_values(target, method, args)
    }
}
