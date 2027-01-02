use super::*;
use crate::meta_ns::MetaNs;
use crate::value::ValueMap;

impl Interpreter {
    /// Type-check a `:=` bind to a typed-array variable.
    ///
    /// Binding (unlike assignment) does not coerce — it aliases the RHS
    /// container directly. Raku therefore requires the RHS to be a declared
    /// `Positional[T]`, not merely an untyped Array whose current elements all
    /// happen to match `T`.
    ///
    /// `decl` is the slot that declares the variable, when the store holds one.
    pub(crate) fn check_array_bind_value_type(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        if !name.starts_with('@') {
            return Ok(());
        }
        let Some(constraint) = loan_env!(self, decl_declared_type_constraint(decl, name)) else {
            return Ok(());
        };
        if constraint.is_empty() {
            return Ok(());
        }
        if self.typed_container_param_matches(name, &constraint, value, None, None) {
            return Ok(());
        }
        Err(self.container_bind_failure(name, &format!("Positional[{constraint}]"), value))
    }

    /// Type-check a `:=` bind to a typed-hash variable.
    ///
    /// Binding (unlike assignment) does not coerce — it aliases the RHS
    /// container directly. Raku therefore requires the RHS to *be* an
    /// `Associative[T]` matching the variable's declared value type `T`:
    ///
    /// ```text
    /// my Int %a; my Int  %b := %a;            # ok   (Int does Int)
    /// my Int %a; my Cool %b := %a;            # ok   (Int does Cool)
    /// my Int %h := :42foo.Set.Hash;           # dies (Hash[Any,Any])
    /// ```
    ///
    /// mutsu tracks a hash's element type via `container_type_metadata`; a
    /// plain/coerced hash has no metadata, so its value type defaults to `Mu`,
    /// which only conforms to an `Any`/`Mu`-typed target.
    ///
    /// `decl` is the slot that declares the variable, when the store holds one:
    /// the hash in it knows the declared key type.
    pub(crate) fn check_hash_bind_value_type(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        if !name.starts_with('%') {
            return Ok(());
        }
        let constraint = loan_env!(self, decl_declared_type_constraint(decl, name));
        let Some(constraint) = constraint else {
            return Ok(());
        };
        // `my %h{Int}` declares its elements `Any`, so a variable that got its
        // key type from what it was bound to has no constraint of its own.
        if let Some(key_type) = self.decl_hash_key_constraint(decl, name) {
            return self.check_object_hash_bind(name, &constraint, &key_type, value);
        }
        // Only enforce for a plain value-type constraint (`my Int %h`). Skip
        // container-trait declarations (`is Set`/`is Bag`/`is Map`/...)
        // and key-typed forms (`%h{Int}`).
        if constraint.contains('{')
            || constraint.is_empty()
            || crate::vm::vm_var_assign_ops::quant_hash_trait_from_constraint(&constraint).is_some()
            || matches!(
                constraint.split('[').next().unwrap_or(&constraint),
                "Set"
                    | "SetHash"
                    | "Bag"
                    | "BagHash"
                    | "Mix"
                    | "MixHash"
                    | "Map"
                    | "Hash"
                    | "Associative"
                    | "QuantHash"
            )
        {
            return Ok(());
        }
        // The bound container's element type (defaults to Mu when untyped).
        let rhs_value_type = self
            .types
            .container_type_metadata(value)
            .map(|info| info.value_type)
            .filter(|vt| !vt.is_empty())
            .unwrap_or_else(|| "Mu".to_string());
        if crate::runtime::Interpreter::type_matches(&constraint, &rhs_value_type) {
            return Ok(());
        }
        let expected = format!("Associative[{constraint}]");
        if self.object_does_associative(&expected, value) {
            return Ok(());
        }
        Err(self.container_bind_failure(name, &expected, value))
    }

    /// Type-check a `:=` bind to the object-hash variable `name`
    /// (`my Int %h{Str}`): the value must itself be keyed by `key_type`, and
    /// its elements fit the `declared` type, which a plain Hash never is.
    // Cost: O(1) expected, two type matches.
    pub(crate) fn check_object_hash_bind(
        &mut self,
        name: &str,
        declared: &str,
        key_type: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let (value_type, _) = crate::runtime::types::split_object_hash_constraint(declared);
        let held = self
            .types
            .container_type_metadata(value.deref_container().descalarize());
        let fits = held.is_some_and(|info| {
            info.key_type
                .is_some_and(|held| held == key_type || Self::type_matches(key_type, &held))
                && (info.value_type.is_empty()
                    || matches!(value_type, "" | "Any" | "Mu")
                    || Self::type_matches(value_type, &info.value_type))
        });
        if fits {
            return Ok(());
        }
        let value_type = if value_type.is_empty() {
            "Any"
        } else {
            value_type
        };
        let expected = format!("Associative[{value_type},{key_type}]");
        if self.object_does_associative(&expected, value) {
            return Ok(());
        }
        Err(self.container_bind_failure(name, &expected, value))
    }

    /// Whether `value` is an object of a class that does the role `expected`
    /// (`class W does Associative[Any, Int]`), and so binds to a hash variable
    /// that asks for it. A Hash is judged by the types it was declared with.
    // Cost: one type match for an object, else O(1).
    fn object_does_associative(&mut self, expected: &str, value: &Value) -> bool {
        let held = value.deref_container();
        matches!(
            held.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) && self.type_matches_value(expected, &held)
    }

    /// The `X::TypeCheck::Binding` of the typed array or hash `name`, which takes
    /// an `expected`, bound to `value`.
    // Cost: O(1) besides the rendering of `value`.
    pub(crate) fn container_bind_failure(
        &mut self,
        name: &str,
        expected: &str,
        value: &Value,
    ) -> RuntimeError {
        let message = self.container_binding_message(expected, value);
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("got".to_string(), value.clone());
        attrs.insert(
            "expected".to_string(),
            Value::package(crate::symbol::Symbol::intern(expected)),
        );
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let ex = Value::make_instance(crate::sym!("X::TypeCheck::Binding"), attrs);
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(ex));
        err
    }

    /// Type-check a `:=` bind to an untyped `%`-sigiled target.
    ///
    /// `%` variables carry an implicit `Associative` constraint even when no
    /// element type was declared. Assignment may coerce an arbitrary value to
    /// a Hash, but binding aliases the RHS and therefore must reject a plain
    /// object such as `Foo.new`. `trait_init` is the store's `TRAIT_INIT` mark
    /// (`OpCode::StashVarDeclInit`).
    pub(crate) fn check_associative_bind_value(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        value: &Value,
        trait_init: bool,
    ) -> Result<(), RuntimeError> {
        if !name.starts_with('%') {
            return Ok(());
        }
        // A declaration with a type-named `is` trait hands its raw
        // initializer to `ApplyVarTrait`. QuantHash declarations deliberately
        // use the bind marker to preserve that raw value until the trait handler
        // populates the container; the handler also owns the custom-container
        // error for a non-container class/role. Do not mistake that internal
        // marker for a user `:=` bind here.
        if trait_init {
            return Ok(());
        }
        if let Some(constraint) = loan_env!(self, var_type_constraint(name)) {
            let base = constraint
                .split_once('[')
                .map(|(head, _)| head)
                .unwrap_or(&constraint);
            if matches!(
                base,
                "Set"
                    | "SetHash"
                    | "Bag"
                    | "BagHash"
                    | "Mix"
                    | "MixHash"
                    | "Map"
                    | "Hash"
                    | "Associative"
                    | "QuantHash"
            ) {
                return Ok(());
            }
        }
        // A Proxy binds as the container itself once its FETCHed value passes
        // the check (rakudo checks the FETCHed value).
        let fetched_proxy;
        let value = if value.is_proxy_value() {
            fetched_proxy = self.auto_fetch_proxy(value)?;
            &fetched_proxy
        } else {
            value
        };
        let mut candidate = value.deref_container();
        let mut mixin_composes_associative = false;
        if let ValueView::Mixin(inner, mixins) = candidate.view() {
            mixin_composes_associative = mixins.keys().any(|key| {
                key.strip_prefix("__mutsu_role__")
                    .is_some_and(|role| role == "Associative")
            });
            candidate = inner.as_ref().clone();
        }
        let is_associative =
            mixin_composes_associative
                || match candidate.view() {
                    ValueView::Hash(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..) => true,
                    ValueView::Package(name) => {
                        let name = name.resolve();
                        let base = name.split('[').next().unwrap_or(&name);
                        matches!(base, "Associative" | "Hash" | "Map" | "Set" | "Bag" | "Mix")
                            || (self.types.registry().classes.contains_key(base)
                                || self.types.registry().roles.contains_key(base))
                                && (self.class_does_role(base, "Associative")
                                    || self.types.class_mro(base).iter().any(|n| {
                                        *n == crate::sym!("Hash") || *n == crate::sym!("Map")
                                    }))
                    }
                    ValueView::Instance { class_name, .. } => {
                        let class_name = class_name.resolve();
                        matches!(class_name.as_str(), "Hash" | "Map" | "Set" | "Bag" | "Mix")
                            || self
                                .types
                                .class_composed_roles(&class_name)
                                .is_some_and(|roles| {
                                    roles
                                        .iter()
                                        .any(|role| role.split('[').next() == Some("Associative"))
                                })
                            || self
                                .types
                                .class_mro(&class_name)
                                .iter()
                                .any(|n| *n == crate::sym!("Hash") || *n == crate::sym!("Map"))
                            || self.has_user_method_including_role(&class_name, "STORE")
                            || self.has_user_method_including_role(&class_name, "AT-KEY")
                    }
                    _ => false,
                };
        if is_associative {
            return Ok(());
        }
        // A typed hash (`my Int %h := ...`) is named by its parameterized type.
        let expected = match loan_env!(self, decl_declared_type_constraint(decl, name)) {
            Some(c) if !c.is_empty() => format!("Associative[{c}]"),
            _ => "Associative".to_string(),
        };
        let message = self.container_binding_message(&expected, value);
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("got".to_string(), value.clone());
        attrs.insert(
            "expected".to_string(),
            Value::package(crate::sym!("Associative")),
        );
        attrs.insert("symbol".to_string(), Value::str_from(name));
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let ex = Value::make_instance(crate::sym!("X::TypeCheck::Binding"), attrs);
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(ex));
        Err(err)
    }

    /// The container a `%` variable names now: its env binding, or for an
    /// attribute (`%!v`, `%.v`) the value in `self`'s attribute cell, which is
    /// where a method body's `%!v = ...` finds its `is BagHash` container.
    // Cost: O(1).
    fn hash_var_current_value(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
        attr_site: Option<&GlobalAttrSite<'_>>,
    ) -> Option<Value> {
        // A store whose attribute cell was read up front (`attr_site`) takes the
        // cell as the container: it is the store of record, and no by-name
        // mirror in the frame can be newer than it at a statement boundary.
        if let Some(at) = attr_site
            && let Some(cell) = self.global_attr_site_prefetched_cell(at)
        {
            return Some(cell.deref_container());
        }
        self.env()
            .get_for(name, name_sym)
            .cloned()
            .or_else(|| match attr_site {
                Some(at) => self.global_attr_site_cell(at, name),
                None => self.read_self_attr_cell(name),
            })
            .map(|v| v.deref_container())
    }

    /// Identity-preserving STORE for a declared QuantHash variable:
    /// `%s = <a b>` on a `my %s is SetHash` writes the coerced contents INTO
    /// the variable's existing container node (keeping the node's embedded
    /// type metadata), so every holder of that node — the env mirror the
    /// trait op installed, `:=` binds, by-value captures — observes the
    /// reassignment (container identity §3). Without this, the coercion
    /// returns a fresh node that `SetLocal` stores only into the local slot,
    /// leaving the env mirror stale (a later name-based subscript assign then
    /// mutates the stale empty container and clobbers the slot on writeback).
    /// Falls through when the variable has no existing same-kind container.
    fn quanthash_store_preserving_identity(
        &mut self,
        name: &str,
        coerced: Value,
        attr_site: Option<&GlobalAttrSite<'_>>,
    ) -> Result<Value, RuntimeError> {
        // Through the capture cell, like the caller: the existing QuantHash
        // whose backing node the new contents are written into may be held
        // inside a shared `ContainerCell`.
        let Some(existing) = self.hash_var_current_value(name, None, attr_site) else {
            return Ok(coerced);
        };
        // `%b = <a b>` on a `BagHash[Int]` checks the elements first.
        let coerced = match self.quanthash_key_type(&existing) {
            Some(of) => {
                let declared = format!("BagHash[{of}]");
                let entries = Value::array(crate::runtime::value_to_list(&coerced));
                self.typed_quanthash_store(&coerced, &[entries], &declared)?
                    .unwrap_or(coerced)
            }
            None => coerced,
        };
        Ok(existing
            .store_quanthash_in_place(&coerced)
            .unwrap_or(coerced))
    }

    /// True when a `%` variable stores plain `Str` keys — no object-hash key
    /// constraint, or an explicit `Str` one. A bare type-object key coerces to
    /// "" (with the string-context warning) only for these; an object hash
    /// (`%h{Any}`, `%h{Int}`, ...) keeps its keys distinct.
    fn is_str_keyed_hash_var(&self, decl: StoreDecl<'_>, name: &str) -> bool {
        match self.decl_hash_key_constraint(decl, name) {
            None => true,
            Some(kc) => {
                let (base, _) = crate::runtime::types::strip_type_smiley(&kc);
                base == "Str"
            }
        }
    }

    /// Whether `value` is a plain Hash stored into an untyped `%!attr` (see the
    /// call in [`Self::coerce_hash_var_value`]); `current` is the attribute's
    /// container now.
    // Cost: O(e), e = entries of `value` (the container-cell scan).
    fn plain_hash_into_plain_attr(
        &self,
        decl: StoreDecl<'_>,
        name: &str,
        value: &Value,
        current: Option<&Value>,
        attr_site: Option<&GlobalAttrSite<'_>>,
    ) -> bool {
        let Some(at) = attr_site else {
            return false;
        };
        if decl.is_some()
            || !at.has_prefetched_type()
            || at.type_constraint.is_some()
            || !self.topic_state.quanthash_bind_params.is_empty()
        {
            return false;
        }
        let plain = |h: &crate::value::HashData| {
            h.value_type.is_none()
                && h.key_type.is_none()
                && h.declared_type.is_none()
                && h.default.is_none()
                && !h.has_typed_keys()
        };
        let ValueView::Hash(h) = value.view() else {
            return false;
        };
        if !plain(&h) || h.values().any(Value::is_container_ref) {
            return false;
        }
        let current_plain = match current.map(Value::view) {
            None => true,
            Some(ValueView::Hash(c)) => plain(&c),
            Some(_) => false,
        };
        current_plain
            && self.var_default(name).is_none()
            && self.decl_type_constraint(decl, name).is_none()
    }

    /// The hash (or QuantHash) `value` becomes when it is assigned to the `%`
    /// variable `name`.
    pub(super) fn coerce_hash_var_value(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        value: Value,
        attr_site: Option<&GlobalAttrSite<'_>>,
    ) -> Result<Value, RuntimeError> {
        self.coerce_hash_store_value(decl, name, value, attr_site, false)
    }

    /// [`Self::coerce_hash_var_value`]; with `fresh`, `value` initializes a
    /// new variable, so what `name` holds before the store is another
    /// variable's container, whose default a `Nil` must not take.
    pub(super) fn coerce_hash_store_value(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        value: Value,
        attr_site: Option<&GlobalAttrSite<'_>>,
        fresh: bool,
    ) -> Result<Value, RuntimeError> {
        // A method returning an element's container (`%!m = @res.tail`, where
        // `.tail` hands back the Array element's cell) assigns the value the
        // cell holds; coercing the cell itself made it one bogus key.
        let value = value.into_deref();
        // An itemized Hash (`$x` holding `{...}`, a `.tail` of an Array of
        // hashes) assigned to a `%` variable stores its entries, not the item:
        // keeping the flag made `(%h, %o)` see one opaque element afterwards.
        let value = match value.view() {
            ValueView::Hash(_) if value.hash_is_itemized() => value.with_hash_itemized(false),
            _ => value,
        };
        // `%c = %x` walks the source's entries below (the cell probe, the
        // object-key rebuild) and keeps the node as the copy. Another thread
        // sharing `%x` can rehash it meanwhile (#13079), so take the entries
        // under its stripe once, as ADR-0068 §16's snapshot reads do; the copy
        // then belongs to this assignment alone.
        let value = crate::value::container_read::shared_snapshot(&value).unwrap_or(value);
        // The keys of a plain Hash are strings, whatever built it: an object
        // hash checks them as such (`my %h{Int} = {1 => 2}` dies).
        let value = if matches!(value.view(), ValueView::Hash(map)
            if map.original_keys.is_some() && !map.has_typed_keys())
            && (crate::value::attr_twigil_base(name).is_some()
                || self.decl_hash_key_constraint(decl, name).is_some())
        {
            crate::runtime::attr_assignment_source::without_key_objects(value)
        } else {
            value
        };
        // ADR-0042 slice 1: read the target hash's own embedded metadata via
        // `element_constraint_for` instead of the scope-blind name-keyed map.
        // Through the capture cell: a `%h is BagHash` an escaping closure
        // captured is held in a shared `ContainerCell`, and neither the
        // embedded metadata probe nor the "is it already a QuantHash" check
        // below can see a `ContainerRef`. Without this a whole-container
        // re-assignment (`%h = <e e e f g>`) fell through to the plain-hash
        // initializer and died on the odd element count.
        // The slot's pre-interned symbol, when the store names a local.
        let name_sym = decl
            .and_then(|(code, idx)| code.locals_sym.get(idx).copied())
            .filter(|sym| sym.as_str() == name);
        let current = self.hash_var_current_value(name, name_sym, attr_site);
        // A plain Hash stored into an untyped, unconstrained `%!attr` whose
        // current container is a plain Hash (or not yet set) is the value
        // itself: every probe below answers "no" for that shape and the
        // coercion at the end only gives bare values their containers.
        if self.plain_hash_into_plain_attr(decl, name, &value, current.as_ref(), attr_site) {
            return self.decont_filled_hash(value);
        }
        // `declared_type` is where an `is BagHash`/`is SetHash`/`is MixHash`
        // trait records the container's own type (`element_constraint_for`
        // reports the ELEMENT type, and answers `None` for a QuantHash whose
        // `value_type` is empty). Both spellings have to be consulted: which of
        // the two survives on the container depends on whether the declaration
        // store or the trait application tagged it last.
        if let Some(constraint) = current
            .as_ref()
            .and_then(|v| self.element_constraint_for_decl(decl, name, v))
            .or_else(|| {
                current
                    .as_ref()
                    .and_then(|v| self.types.container_type_metadata(v))
                    .and_then(|i| i.declared_type)
            })
            && let Some(trait_name) =
                crate::vm::vm_var_assign_ops::quant_hash_trait_from_constraint(&constraint)
        {
            // Only coerce if the variable IS a QuantHash container (declared via `is`),
            // not when the constraint is a value type (declared via `of`).
            // Check: if the current value is already a QuantHash, it's an `is` trait.
            let is_quanthash_container = matches!(
                current.as_ref().map(Value::view),
                Some(ValueView::Bag(_, _) | ValueView::Mix(_, _) | ValueView::Set(_, _))
            );
            if is_quanthash_container {
                crate::runtime::quanthash_store::refuse_undefined_store(current.as_ref(), &value)?;
                let coerced = self.try_compiled_method_or_interpret(value, trait_name, vec![])?;
                return self.quanthash_store_preserving_identity(name, coerced, attr_site);
            }
        }
        if self.check_readonly_for_modify(name).is_err()
            && matches!(
                value.view(),
                ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _)
            )
        {
            return Ok(value);
        }
        // A multi-param for-loop `%`-binding keeps its QuantHash identity (Raku
        // binds params; it does not assign-coerce them). A Set/Bag/Mix value
        // passes through unchanged; any other value (e.g. a Seq of pairs from a
        // `%a = %reset.pairs` reset) is coerced to the binding's *current*
        // QuantHash type rather than collapsing to a plain Hash.
        if self
            .topic_state
            .quanthash_bind_params
            .iter()
            .any(|n| n == name)
        {
            if matches!(
                value.view(),
                ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _)
            ) {
                return Ok(value);
            }
            let trait_name = match self.env().get(name).map(Value::view) {
                Some(ValueView::Set(_, _)) => Some("SetHash"),
                Some(ValueView::Bag(_, _)) => Some("BagHash"),
                Some(ValueView::Mix(_, _)) => Some("MixHash"),
                _ => None,
            };
            if let Some(tn) = trait_name {
                return self.try_compiled_method_or_interpret(value, tn, vec![]);
            }
        }
        // A `%` variable that holds a mutable QuantHash IS that container,
        // whether a trait made it (an attribute's `has %!v is BagHash` carries
        // no declared-type tag) or a bind did (`%h := SetHash.new`): storing
        // into it coerces through the container's own type, in place.
        if let Some(coercer) = match current.as_ref().map(Value::view) {
            Some(ValueView::Set(_, true)) => Some("SetHash"),
            Some(ValueView::Bag(_, true)) => Some("BagHash"),
            Some(ValueView::Mix(_, true)) => Some("MixHash"),
            _ => None,
        } {
            crate::runtime::quanthash_store::refuse_undefined_store(current.as_ref(), &value)?;
            let coerced = self.try_compiled_method_or_interpret(value, coercer, vec![])?;
            return self.quanthash_store_preserving_identity(name, coerced, attr_site);
        }
        // A bare type-object key stringifies to "" with a warning only for a
        // plain (`Str`-keyed) hash. An object hash (`%h{Any}`, `%h{Int}`, ...)
        // keeps its keys distinct (by WHICH / reconstructed type) via
        // `build_hash_from_items`'s `original_keys` recording, so the coercion
        // must NOT run there — it would collapse distinct type-object keys to a
        // single "" and drop the object-hash key entirely.
        let build_items = |this: &mut Self, items: Vec<Value>, nil_value: Option<&Value>| {
            if this.is_str_keyed_hash_var(decl, name) {
                this.build_hash_from_items_warning_or(items, nil_value)
            } else {
                let items = Self::expand_hash_subclasses(items);
                // Filed by `.WHICH` from the start: `2` and `2.0` are two keys
                // that share one string.
                runtime::utils::build_hash_from_items_with_key_coercion(items, nil_value, |key| {
                    Ok((runtime::utils::value_which_key(key), true))
                })
            }
        };
        // An object hash (`.WHICH`-keyed) assigned to a `%` variable
        // materializes as fresh entries: a plain target sees the stringified
        // original keys (raku: `my %p = %o` stringifies), while the key
        // objects are recorded in `original_keys` so a key-constrained target
        // re-keys by `.WHICH` when `tag_container_metadata` runs below.
        let value = match value.view() {
            ValueView::Hash(h) if h.has_typed_keys() => {
                let by_which = !self.is_str_keyed_hash_var(decl, name);
                let mut map = crate::value::user_key_map::with_capacity(h.len());
                let mut orig = ValueMap::default();
                for (k, v) in h.iter() {
                    let key_obj = h.typed_key(k);
                    let str_key = if by_which {
                        runtime::utils::value_which_key(&key_obj)
                    } else if Self::key_runs_str(&key_obj)
                        && let Some(word) = self.coerced_hash_key(&key_obj)?
                    {
                        map.insert(word, v.clone());
                        continue;
                    } else {
                        Value::hash_key_encode(&key_obj)
                    };
                    if by_which || !matches!(key_obj.view(), ValueView::Str(_)) {
                        orig.insert(str_key.clone(), key_obj);
                    }
                    map.insert(str_key, v.clone());
                }
                let value_type = h.value_type.clone();
                let key_type = h.key_type.clone();
                let declared_type = h.declared_type.clone();
                let default = h.default.clone();
                let mut rebuilt = runtime::utils::set_hash_original_keys(Value::hash(map), orig);
                rebuilt.with_hash_mut(|arc| {
                    let data = crate::gc::Gc::make_mut(arc);
                    data.value_type = value_type;
                    data.key_type = key_type;
                    data.declared_type = declared_type;
                    data.default = default;
                });
                rebuilt
            }
            _ => value,
        };
        // `%h = (a => 1, b => Nil)` assigns each pair value INTO a fresh element
        // container of the target hash, so a `Nil` takes that container's
        // `is default(...)` value (raku: `my %h is default(42); %h = (a => 1, b
        // => Nil)` is `{a => 1, b => 42}`) — exactly as the `@`-sigil path does
        // in `exec_set_local_op_inner`. The substitution has to happen HERE, on
        // the incoming pair list, because `build_hash_from_items` decays any
        // surviving `Nil` to `Any` (an untyped hash's own default) and the
        // target's default would then be unrecoverable. Only a genuine `Nil`
        // is substituted: an explicit `Any` pair value stays `Any` in raku, and
        // so does a `Nil` that a *Hash* RHS already decayed (`%h = %(b => Nil)`).
        // Without a default, a typed hash's `Nil` is its value type's type
        // object (`my Int %h = a => Nil` is `{a => (Int)}`, #23288).
        let nil_value = if hash_initializer_has_nil(&value) {
            let held = match decl {
                Some((_, idx)) => Some(self.locals[idx].deref_container()),
                None => current.clone(),
            };
            let held = held.filter(|_| !fresh);
            let default = match &held {
                Some(held) => self
                    .container_default(held)
                    .or_else(|| self.var_default(name).cloned()),
                None => None,
            };
            default.or_else(|| {
                let tc = match &held {
                    Some(held) => self.element_constraint_for_decl(decl, name, held)?,
                    None => self.decl_type_constraint(decl, name)?,
                };
                let (value_type, _) = runtime::types::split_object_hash_constraint(&tc);
                Some(self.nominal_element_type_object(value_type))
            })
        } else {
            None
        };
        let nil_value = nil_value.as_ref();
        // For Array/Seq/Slip values, use `build_hash_from_items` which
        // raises "Odd number of elements" when appropriate. Hash values from
        // scalar containers (`$h`) are NOT pre-flattened, so they appear as
        // opaque items (triggering the odd-number check when expected).
        let value = match value.into_seq_elements() {
            Ok(items) => {
                let filled = build_items(self, items, nil_value)?;
                return self.decont_filled_hash(filled);
            }
            Err(value) => value,
        };
        let hash_val = match value.view() {
            // A shaped array fills the hash with its leaves.
            ValueView::Array(
                _,
                crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped,
            ) => build_items(self, runtime::utils::value_to_list(&value), nil_value)?,
            ValueView::Array(items, _) => {
                // `build_hash_from_items` flattens a bare `%h` element into its
                // pairs (`%m = %h, a => 42` and the single-element `%m = (%h,)`),
                // while a hash sourced from a `$` scalar carries
                // `HashData.itemized` and stays opaque (`%m = ($hashitem,)` →
                // "Odd number") — matching Raku.
                build_items(self, items.iter().cloned().collect(), nil_value)?
            }
            ValueView::Slip(items) => {
                build_items(self, items.iter().cloned().collect(), nil_value)?
            }
            // `my %h = 1..3` has three elements, as `my %h = 1, 2, 3` does.
            _ if let Some(list) = runtime::utils::finite_range_list(&value) => {
                build_items(self, runtime::utils::value_to_list(&list), nil_value)?
            }
            // A single bare scalar, type object or `Nil` assigned to a hash is
            // a one-element (odd) initializer: `my %h = 1` is
            // X::Hash::Store::OddNumber. Hashes, pairs, sets, instances,
            // etc. keep their existing coercion.
            _ if matches!(
                value.clone().into_descalarized().view(),
                ValueView::Nil
                    | ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::BigRat(..)
                    // A type object is one (odd) element too: `my %h = Any`
                    // dies "Only saw: type object 'Any'" (#9774).
                    | ValueView::Package(_)
                    // Code dies too, with its own message.
                    | ValueView::Sub(_)
                    | ValueView::WeakSub(_)
                    | ValueView::Routine { .. }
            ) =>
            {
                build_items(self, vec![value], nil_value)?
            }
            // The pairs of a `Set`, `Bag` or `Mix`, whose elements become the
            // string keys of a plain hash.
            _ if value.descalarize().is_quanthash() => {
                let pairs = runtime::utils::value_to_list(value.descalarize());
                build_items(self, pairs, nil_value)?
            }
            // An instance of a Hash/Array subclass stores its pairs or
            // elements, a `$` or not (#23220).
            _ if value.is_iterable_instance() => {
                let bare = value.clone().with_instance_itemized(false);
                match self.subclass_storage_list(&bare) {
                    Some(list) => {
                        build_items(self, runtime::utils::value_to_list(&list), nil_value)?
                    }
                    None => self.coerce_object_to_hash(value)?,
                }
            }
            // A `Nil` in the one Pair is what the target makes of it.
            ValueView::Pair(..) | ValueView::ValuePair(..) if nil_value.is_some() => {
                build_items(self, vec![value], nil_value)?
            }
            ValueView::ValuePair(key, _)
                if (Self::key_runs_str(key) || key.awaits_reading())
                    && self.is_str_keyed_hash_var(decl, name) =>
            {
                build_items(self, vec![value], nil_value)?
            }
            _ => self.coerce_object_to_hash(value)?,
        };
        self.decont_filled_hash(hash_val)
    }

    /// Decont `:=`-bound `ContainerRef` cells when assigning to a new hash
    /// variable: assignment creates new containers, so the copy snapshots
    /// values instead of sharing cells. For the same reason the copy of a
    /// hash with bare values (a slurpy `*%v`, a `Map`) gives each a container.
    // Cost: O(n), n = entries.
    fn decont_filled_hash(&mut self, hash_val: Value) -> Result<Value, RuntimeError> {
        if matches!(hash_val.view(), ValueView::Hash(items) if items.bare_values) {
            return Ok(hash_val.own_element_containers());
        }
        if let ValueView::Hash(items) = hash_val.view()
            && items.values().any(Value::is_container_ref)
        {
            return Ok(self.resolve_hash_for_iteration(&items));
        }
        Ok(hash_val)
    }

    /// Coerce a value for `constant %x = ...` assignment.
    /// Associative values (Hash, Pair, Bag, Set, Mix) are preserved.
    /// Non-Associative values (Lists, Arrays) are coerced to Map.
    /// Instance objects that don't do Associative get `.Map` called.
    pub(crate) fn coerce_constant_hash_value(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        self.reify_hyper_stage(&value)?;
        match value.view() {
            // Associative types are preserved as-is. A Pair is Associative
            // regardless of flavour (ADR-0021: named-ness is a call-site
            // marker, not a semantic difference here).
            ValueView::Hash(_)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..) => Ok(value),
            // A role mixed into a Hash/Map (`%h.Map does R`) stays Associative and
            // must keep its mixin, so the role's methods still dispatch.
            ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Hash(_)) => Ok(value),
            // Instance objects: check if they do Associative
            ValueView::Instance { class_name, .. } => {
                let cn = class_name.resolve();
                let does_associative = matches!(
                    cn.as_str(),
                    "Hash"
                        | "Map"
                        | "Pair"
                        | "Set"
                        | "Bag"
                        | "Mix"
                        | "SetHash"
                        | "BagHash"
                        | "MixHash"
                ) || self
                    .types
                    .class_composed_roles(&cn)
                    .is_some_and(|roles| roles.iter().any(|r| r == "Associative"));
                if does_associative {
                    Ok(value)
                } else {
                    // Call .Map on non-Associative to coerce.
                    let mapped_val =
                        self.try_compiled_method_or_interpret(value.clone(), "Map", vec![])?;
                    // Check that .Map returned an Associative
                    let is_assoc = matches!(
                        mapped_val.view(),
                        ValueView::Hash(_)
                            | ValueView::Pair(..)
                            | ValueView::Set(..)
                            | ValueView::Bag(..)
                            | ValueView::Mix(..)
                    );
                    if !is_assoc {
                        let got_type = crate::runtime::utils::value_type_name(&mapped_val);
                        let mut attrs = std::collections::HashMap::new();
                        attrs.insert("got".to_string(), mapped_val);
                        attrs.insert(
                            "expected".to_string(),
                            Value::package(crate::sym!("Associative")),
                        );
                        attrs.insert(
                            "message".to_string(),
                            Value::str(format!(
                                "Type check failed in assignment to {}; expected Associative but got {}",
                                name, got_type
                            )),
                        );
                        let ex = Value::make_instance(crate::sym!("X::TypeCheck"), attrs);
                        let mut err = RuntimeError::new(format!(
                            "Type check failed in assignment to {}; expected Associative but got {}",
                            name, got_type
                        ));
                        err.exception = Some(Box::new(ex));
                        return Err(err);
                    }
                    // Register as Map
                    let info = crate::runtime::ContainerTypeInfo {
                        value_type: String::new(),
                        key_type: None,
                        declared_type: Some("Map".to_string()),
                    };
                    Ok(self.tag_container_metadata(mapped_val, info))
                }
            }
            // Non-Associative values: coerce to Map
            ValueView::Array(items, _) => {
                let hash = self.constant_map_from_items(items.iter().cloned().collect())?;
                Ok(hash)
            }
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                let hash = self.constant_map_from_items(items.iter().cloned().collect())?;
                Ok(hash)
            }
            ValueView::Slip(items) => {
                let hash = self.constant_map_from_items(items.iter().cloned().collect())?;
                Ok(hash)
            }
            // A lazy sequence (`constant %h = gather { take ... }`) must be
            // reified before it can be split into key/value pairs — the same
            // forcing `coerce_object_to_hash` applies for `my %h = gather
            // {...}` — or it falls to the `_` arm below and gets treated as
            // ONE opaque item (X::Hash::Store::OddNumber with "found 1
            // element(s)" even when the gather yields several pairs).
            ValueView::LazyList(list) => {
                let items = self.force_lazy_list_vm(&list)?;
                let hash = self.constant_map_from_items(items)?;
                Ok(hash)
            }
            _ => {
                // For other types (Int, Str, etc.), coerce to Map via
                // build_hash_from_items which raises X::Hash::Store::OddNumber
                // for odd element counts (e.g., `constant %h = 42`).
                let hash = self.constant_map_from_items(vec![value])?;
                Ok(hash)
            }
        }
    }

    /// Build the `Map` a `constant %x = <list>` declares: the pairs fold
    /// like a Hash store (odd-count and type-object-key errors included),
    /// then the values lose the Scalar containers a Hash store gives them,
    /// since a Map's values are bare (rakudo: `my constant %C = (k => (1,2),
    /// j => 3); %C.raku` is `Map.new((:j(3),:k((1, 2))))`).
    /// Cost: O(e) over the pairs, as `.Map` on the same list.
    fn constant_map_from_items(&mut self, items: Vec<Value>) -> Result<Value, RuntimeError> {
        let hash = self.build_hash_from_items_warning(items)?;
        let hash = crate::builtins::map_hash_coerce::to_map(hash)?;
        let info = crate::runtime::ContainerTypeInfo {
            value_type: String::new(),
            key_type: None,
            declared_type: Some("Map".to_string()),
        };
        Ok(self.tag_container_metadata(hash, info))
    }

    /// `value` as an element of the mutable QuantHash `quanthash` is assigned
    /// it: an undefined one counts as 0, with a warning, and a Failure throws.
    /// A type object with an `Int` method of its own is no count of a BagHash.
    /// The members of a SetHash ask no more than whether it is true.
    // Cost: O(1) for a defined value; the warning itself is O(h), h = active
    // CONTROL handlers.
    pub(crate) fn settle_weight(
        &mut self,
        quanthash: &Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        const OWN_INT: [&str; 9] = [
            "Int", "UInt", "Num", "Rat", "FatRat", "Complex", "Real", "Str", "Bool",
        ];
        let bag = match quanthash.view() {
            ValueView::Bag(_, true) => true,
            ValueView::Mix(_, true) => false,
            _ => return Ok(value),
        };
        if value.is_nil() {
            return self.raise_resumable_warning("Use of Nil in numeric context", Value::int(0));
        }
        if let ValueView::Package(name) = value.view() {
            let name = name.resolve();
            if name == "Mu" || bag && OWN_INT.contains(&name.as_str()) {
                return Err(RuntimeError::numeric_uninitialized(&name));
            }
            let name = crate::value::user_facing_type_name(&name);
            let message = format!("Use of uninitialized value of type {name} in numeric context");
            return self.raise_resumable_warning(&message, Value::int(0));
        }
        match self.failure_to_runtime_error_if_unhandled(&value) {
            Some(error) => Err(error),
            None => Ok(value),
        }
    }

    /// The weight a value assigned to a MixHash element stores: its `.Real`.
    // Cost: O(1), or O(n) for a Str of n characters or a list of n items.
    pub(crate) fn mix_assignment_weight(
        value: &Value,
    ) -> Result<crate::value::MixWeight, RuntimeError> {
        use crate::value::MixWeight;
        match value.view() {
            ValueView::Int(i) => Ok(MixWeight::Int(i)),
            ValueView::Num(n) => Ok(MixWeight::Num(n)),
            ValueView::Rat(n, d) if d != 0 => Ok(MixWeight::Rat(n, d)),
            ValueView::Bool(flag) => Ok(MixWeight::Int(i64::from(flag))),
            ValueView::BigInt(_) | ValueView::FatRat(..) | ValueView::BigRat(..) => {
                Ok(MixWeight::from_value(value).unwrap_or_else(|| MixWeight::Num(value.to_f64())))
            }
            ValueView::Str(s) => {
                Self::mix_assignment_weight(&crate::builtins::quanthash_coerce::str_weight(&s)?)
            }
            // `Int.Real` is 0, with a warning, and so is `Nil.Real`.
            ValueView::Nil | ValueView::Package(_) => Ok(MixWeight::Int(0)),
            _ => match Self::assigned_number(value, "Real", crate::sym!("Real"))? {
                Some(number) => Self::mix_assignment_weight(&number),
                None => Ok(MixWeight::Int(i64::from(value.truthy()))),
            },
        }
    }

    /// The count a value assigned to a BagHash element stores: its `.Int`.
    // Cost: O(1), or O(n) for a Str of n characters or a list of n items.
    pub(crate) fn bag_assignment_count(value: &Value) -> Result<num_bigint::BigInt, RuntimeError> {
        use num_bigint::BigInt;
        match value.view() {
            ValueView::Int(i) => Ok(BigInt::from(i)),
            // Weights can exceed i64::MAX (e.g. `%h<k> = 10**19`), so a BigInt
            // weight is preserved verbatim rather than truncated to a native int.
            ValueView::BigInt(n) => Ok((**n).clone()),
            ValueView::Rat(n, d) if d != 0 => Ok(BigInt::from(n / d)),
            ValueView::Bool(flag) => Ok(BigInt::from(i64::from(flag))),
            ValueView::Str(s) => {
                Self::bag_assignment_count(&crate::builtins::quanthash_coerce::str_weight(&s)?)
            }
            ValueView::Nil => Ok(BigInt::from(0)),
            ValueView::Package(name) => Err(RuntimeError::numeric_uninitialized(name.as_str())),
            _ => match Self::assigned_number(value, "Int", crate::sym!("Int"))? {
                Some(number) => Self::bag_assignment_count(&number),
                None => Ok(BigInt::from(i64::from(value.truthy()))),
            },
        }
    }

    /// `value.Int` or `value.Real` (`method`) for a built-in value; `None` for
    /// one whose class may answer it with a method of its own. A Pair or a
    /// block has no such number.
    // Cost: O(1), or O(n) for a list of n items.
    fn assigned_number(
        value: &Value,
        method: &str,
        method_sym: Symbol,
    ) -> Result<Option<Value>, RuntimeError> {
        if matches!(
            value.view(),
            ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Sub(..)
        ) {
            return Err(
                crate::runtime::methods_signature_errors::builtin_method_no_match(
                    value,
                    method,
                    &[],
                ),
            );
        }
        let number = crate::builtins::native_method_0arg(value, method_sym).transpose()?;
        Ok(number.filter(|number| {
            matches!(
                number.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::BigRat(..)
            )
        }))
    }

    /// What assigning `value` to an element of the QuantHash `container`
    /// answers: the membership, the count or the weight that was stored.
    /// `None` when `container` is no QuantHash.
    // Cost: as `bag_assignment_count`.
    pub(crate) fn quanthash_assignment_answer(
        container: &Value,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        Ok(match container.view() {
            ValueView::Set(..) => Some(Value::truth(value.truthy())),
            ValueView::Bag(..) => Some(Value::from_bigint(Self::bag_assignment_count(value)?)),
            ValueView::Mix(..) => Some(crate::value::mix_weight_to_value(
                Self::mix_assignment_weight(value)?,
            )),
            _ => None,
        })
    }

    /// The value a SLICE-assignment slot gets when the RHS list runs out.
    ///
    /// A slice assignment is a LIST assignment: raku zips the RHS against the
    /// targeted slots, and the slots past the end of the RHS get the
    /// container's UNDEFINED value -- `Any` for an untyped `@a`/`%h`, and the
    /// element type's own undefined value for a typed one (`Int` for
    /// `my Int @a`, and `0`/`""`/`0e0` for the native `int`/`str`/`num`
    /// element types, which have no type object to hold). That is exactly
    /// what `typed_scalar_nil_seed_value` computes for a declaration, so it is
    /// reused rather than re-derived.
    ///
    /// mutsu used to broadcast the RHS on the associative side (`%h<a b> = 1`
    /// filled BOTH keys) and pad with `Nil` on the positional side, which is
    /// not even the hole value its own arrays render (`my @a; @a[2] = 1` is
    /// `[Any, Any, 1]`).
    ///
    /// The container may know its element type or default without the variable
    /// being declared with one (`my $h = Hash[Int].new; $h<a b> = 1`).
    // Cost: O(1) plus the container-metadata lookups.
    pub(super) fn slice_pad_value(
        &mut self,
        decl: StoreDecl<'_>,
        place: super::vm_store_place::StorePlace,
        var_name: &str,
        var_sym: Symbol,
    ) -> Value {
        let held = self
            .place_get_sym(place, var_name, var_sym)
            .map(Value::into_deref);
        if let Some(default) = held.as_ref().and_then(|held| self.container_default(held)) {
            return default;
        }
        // The type of a `$` variable is that of the container, not of its elements.
        let constraint = var_name
            .starts_with(['@', '%'])
            .then(|| self.decl_type_constraint(decl, var_name))
            .flatten();
        match (constraint, held) {
            (Some(constraint), _) => self.typed_scalar_nil_seed_value(var_name, &constraint),
            // An undefined value gives way to a new container without a type.
            (None, Some(held)) if runtime::types::value_is_defined(&held) => self
                .assign_store_nil_default(decl, var_name, &held)
                .unwrap_or_else(|native| native.zero()),
            (None, _) => Value::package(crate::symbol::wk::any()),
        }
    }

    pub(crate) fn assignment_rhs_values(
        &mut self,
        val: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.assignment_rhs_values_bounded(
            val,
            crate::runtime::utils::MAX_LAZY_RANGE_PREFIX as usize,
        )
    }

    /// The values that the assignment `val` gives the elements of a slice, at
    /// least `needed` of them when there are as many. Each is read here, before
    /// the first store, because an item of `val` can be the container of an
    /// element the slice writes (`$o.m<a b> = $o.m<b>, $o.m<a>`).
    // Cost: O(n), n = values, as `assignment_rhs_values_bounded`, plus the FETCH
    // of each `Proxy`.
    pub(crate) fn slice_source_values(
        &mut self,
        val: &Value,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let values = self.assignment_rhs_values_bounded(val, needed)?;
        values
            .into_iter()
            .map(|value| {
                let value = value.into_deref();
                // An element that does not exist yet: what it reads as.
                if value.is_hash_entry_ref_value() {
                    return Ok(value.hash_entry_read());
                }
                if value.is_proxy_value() {
                    return Ok(self.auto_fetch_proxy(&value)?.into_deref());
                }
                Ok(value)
            })
            .collect()
    }

    /// [`Self::assignment_rhs_values`], but a live/unreified lazy RHS (an
    /// infinite `i64` `Range`, or a `gather`/`loop`-as-expression `LazyList`
    /// coroutine) is pulled only up to `needed` elements instead of the
    /// blanket [`crate::runtime::utils::MAX_LAZY_RANGE_PREFIX`] cap.
    ///
    /// Exists for a slice-assignment LHS whose key list bounds exactly how
    /// many RHS values can ever be consumed (`slice_rhs_value` never reads
    /// past `keys.len()`): pulling the full 100_000-element cap there wastes
    /// work on every finite-but-long RHS, and for a shaped/typed target's
    /// per-element type check (which re-walks the whole pulled `Vec`, driving
    /// the subset's `where` block once per element) it is not just wasteful
    /// but can take long enough to look like a hang
    /// (`@bytes[^4] = (loop { 0 })` against a `UInt8` element type — #8633).
    /// A finite RHS is entirely unaffected: every other arm below already
    /// returns its natural (unbounded) length regardless of `needed`.
    pub(crate) fn assignment_rhs_values_bounded(
        &mut self,
        val: &Value,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let needed_i64 = needed as i64;
        // A Seq not yet run is run only as far as the assignment can consume
        // (ADR-11678).
        self.reify_map_grep_prefix(val, needed)?;
        self.reify_hyper_stage(val)?;
        // A slice assignment iterates its source, a `Buf` as well.
        if let Some(elements) = crate::runtime::buf_elements::native_elements_array(val) {
            return Ok(crate::runtime::utils::value_to_list(&elements));
        }
        Ok(match val.view() {
            ValueView::Array(v, ..) => v.as_ref().clone().into_items(),
            ValueView::Seq(v) | ValueView::HyperSeq(v) | ValueView::RaceSeq(v) => {
                v.iter().cloned().collect()
            }
            ValueView::Slip(v) => v.iter().cloned().collect(),
            ValueView::Range(a, b) => {
                let end = if b == i64::MAX {
                    b.min(a.saturating_add(needed_i64))
                } else {
                    b
                };
                if end < a {
                    Vec::new()
                } else {
                    (a..=end).map(Value::int).collect()
                }
            }
            ValueView::RangeExcl(a, b) => {
                let end = if b == i64::MAX {
                    b.min(a.saturating_add(needed_i64))
                } else {
                    b
                };
                if end <= a {
                    Vec::new()
                } else {
                    (a..end).map(Value::int).collect()
                }
            }
            ValueView::RangeExclStart(a, b) => {
                let start = a.saturating_add(1);
                let end = if b == i64::MAX {
                    b.min(start.saturating_add(needed_i64))
                } else {
                    b
                };
                if end < start {
                    Vec::new()
                } else {
                    (start..=end).map(Value::int).collect()
                }
            }
            ValueView::RangeExclBoth(a, b) => {
                let start = a.saturating_add(1);
                let end = if b == i64::MAX {
                    b.min(start.saturating_add(needed_i64))
                } else {
                    b
                };
                if end <= start {
                    Vec::new()
                } else {
                    (start..end).map(Value::int).collect()
                }
            }
            // Non-i64 ranges (string `"a".."z"`, Rat, `.succ`-driven) must also
            // distribute across a slice, e.g. `@a[^10] = 'a'..'z'`. The i64
            // variants above stay inline for speed; everything else expands via
            // the shared `value_to_list` range walker.
            ValueView::GenericRange { .. } => crate::runtime::utils::value_to_list(val),
            // A live gather coroutine may be infinite (`@a[0,1,2] =
            // (loop { 42 })`): bounded pull so the slice fills without
            // hanging (a finite gather completes below the cap). Every other
            // finite lazy kind keeps the strict force.
            ValueView::LazyList(list) => {
                if (list.coroutine.is_some() && list.cache.lock().unwrap_or_else(|e| e.into_inner()).is_none())
                    // An infinite pipe (`(1..*).map(...)`, `a X=> 1..*`) or
                    // sequence fills the slice from its first `needed`
                    // elements; a strict force could never finish.
                    || (list.lazy_pipe.is_some() && !list.pipe_bottoms_out_finite())
                    || list.is_infinite_spec()
                {
                    self.force_lazy_list_vm_n(&list, needed)?
                } else {
                    self.force_lazy_list_vm(&list)?
                }
            }
            // An `is Array`/`is List` subclass instance is Positional, so
            // `my @b = $vec` distributes its ELEMENTS (rakudo: `[3, 2, 1, 4]`,
            // not a one-element array holding the instance). Raku's list
            // assignment reads the Iterable protocol, so a subclass that
            // overrides `iterator` decides the order here too -- measured.
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::array_storage()) =>
            {
                match self.positional_subclass_iteration_source(val, "list") {
                    Some(source) => crate::runtime::utils::value_to_list(&source?),
                    None => {
                        let storage = attributes
                            .as_map()
                            .get(crate::symbol::wk::array_storage())
                            .cloned()
                            .unwrap_or_else(|| Value::real_array(Vec::new()));
                        crate::runtime::utils::value_to_list(&storage)
                    }
                }
            }
            // A hash of any kind gives its Pairs: `@a[0, 1] = %h`.
            ValueView::Hash(..) => {
                crate::runtime::utils::value_to_list(&val.clone().with_hash_itemized(false))
            }
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                crate::runtime::utils::value_to_list(val)
            }
            _ => vec![val.clone()],
        })
    }

    /// Slice 2a (`docs/scalar-array-sharing.md`): is `name` a `$` scalar that
    /// currently shares an array/hash by reference (`$n = @z`)? Such a scalar's
    /// whole reassignment REPLACES its slot instead of writing through the cell.
    pub(super) fn is_array_share_scalar(&self, name: &str) -> bool {
        self.env()
            .get_sym(MetaNs::ArrayShare.key_for_str(name))
            .is_some()
    }

    pub(crate) fn clear_array_share_marker(&mut self, name: &str) {
        self.env_mut()
            .remove_sym(MetaNs::ArrayShare.key_for_str(name));
    }

    /// Slice 2a: `$n = @z` / `$n = %h`. Promote the source container variable to
    /// a shared `ContainerRef` cell and store an itemized reference to it in
    /// the scalar target's own cell. Structural mutations (`.push`) through
    /// either name remain visible, while assignment to the scalar changes only
    /// its holder. Does NOT set the bound-decont marker: the scalar stays
    /// itemized (`@a = $n` itemizes, unlike a `:=` bind which flattens).
    ///
    /// `binds_value` is set for a sigilless declaration (`my \x = %h`): it
    /// binds the aggregate itself rather than a `Scalar` holding it, so the
    /// target word stays plain (raku: `x.raku` is `{:a(1)}` and `(x,)` flattens
    /// in a hash initializer) while still sharing the source's cell.
    pub(crate) fn array_share_assign(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        val: Value,
        source_name: String,
        binds_value: bool,
    ) -> Result<(), RuntimeError> {
        let resolved_source = self.resolve_sigilless_alias_source_name(&source_name);
        let name = code.locals[idx].clone();
        let cell = self.promote_array_share_source(code, &resolved_source, &val);
        let container = Value::container_ref(cell.clone());
        // Compiler-generated temporaries are implementation details rather than
        // user-visible scalar bindings. Keep their historical bare cell shape so
        // internal binding paths such as `if $cond -> @items` still decontainerize
        // the temporary before binding the pointy block's `@` parameter.
        let itemized_container =
            if binds_value || crate::vm::vm_run_loop::name_is_itemize_exempt(&name) {
                container
            } else {
                Value::container_ref_itemized(cell)
            };
        // Bound to an element that did not exist (`my $q := %h<n>; $q = @v`):
        // the store makes the element, which the name stands for from then on.
        if self.locals[idx].is_hash_entry_ref_value()
            && self.materialize_bound_slot_to_cell(code, idx, itemized_container.clone())?
        {
            return Ok(());
        }
        // `$!x`, whose container was asked for (`return 5, $!x`) or bound
        // (`$!x := $var`) in another method: this frame's slot may still hold the
        // plain value the method started with.
        if let Some(bound) = self.bound_attr_holder(&name) {
            self.coerce_container_cell_store(&bound, val)?;
            self.locals[idx] = Value::container_ref(bound);
        }
        // The scalar owns a distinct container. Its value is the itemized
        // share word, while the source owns the plain word over the same cell.
        // Preserve an existing cell so a `:=` alias or captured lexical sees
        // this assignment through its original binding.
        let holder = match self.locals[idx].view() {
            ValueView::ContainerRef(outer) if !self.locals[idx].container_ref_is_itemized() => {
                let value_cell = Self::value_cell_of(&outer);
                Value::store_through_cell(&value_cell, &itemized_container);
                Value::container_ref(outer.clone())
            }
            _ => Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                itemized_container,
            ))),
        };
        self.locals[idx] = holder.clone();
        // Keep the marker for legacy bare share slots and the compiler's
        // itemization-exempt temporaries. A holder cell takes the ordinary
        // write-through path, which replaces its itemized inner word.
        self.env_mut()
            .insert_sym_noting(MetaNs::ArrayShare.key_for_str(&name), holder.clone());
        self.array_share_active = true;
        self.set_env_with_main_alias(&name, holder);
        self.flush_local_to_env(code, idx);
        Ok(())
    }
}

/// Whether a hash-initializer item is a `Pair` that stores a `Nil`: a `Pair`
/// of either flavour (ADR-0021 makes named-ness a call-site marker, not a
/// semantic difference here).
// Cost: O(1).
fn initializer_pair_is_nil(item: &Value) -> bool {
    match item.view() {
        ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => v.with_deref(Value::is_nil),
        _ => false,
    }
}

/// Whether a hash initializer (a list or one `Pair`) may store a `Nil`.
// Cost: O(e), e = items of `value`.
pub(crate) fn hash_initializer_has_nil(value: &Value) -> bool {
    let nil_item = |item: &Value| item.is_nil() || initializer_pair_is_nil(item);
    match value.view() {
        ValueView::Array(items, _) => items.iter().any(nil_item),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            items.iter().any(nil_item)
        }
        ValueView::Slip(items) => items.iter().any(nil_item),
        _ => initializer_pair_is_nil(value),
    }
}

/// The value slot `i` of a slice assignment receives.
///
/// A slice assignment ZIPS, so a slot past the end of the RHS gets `pad`
/// ([`crate::runtime::Interpreter::slice_pad_value`]). The HYPER spelling cycles instead --
/// `%h<a b c> »=» (1, 2)` is `a => 1, b => 2, c => 1` -- but that is now
/// decided where it belongs, in the hyper op itself: `»=»` lowers to an
/// ordinary `Expr::HyperOp` whose dwim rules produce an exact-length list,
/// so by the time a slice store sees it there is nothing left to cycle.
pub(crate) fn slice_rhs_value(vals: &[Value], i: usize, pad: &Value) -> Value {
    vals.get(i).cloned().unwrap_or_else(|| pad.clone())
}
