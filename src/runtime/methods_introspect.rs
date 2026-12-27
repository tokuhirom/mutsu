use super::*;
use crate::symbol::Symbol;
use super::declarator_docs::LineDoc;

/// The parameterized type an Array or Hash with element-type metadata
/// answers to `.WHAT` (`Array[Int]`, `Hash[Int,Str]`), from metadata that
/// carries no explicit `declared_type`. `None` for any other value.
// Cost: O(1) plus the length of the type names.
fn parameterized_container_name(target: &Value, info: &ContainerTypeInfo) -> Option<String> {
    match target.view() {
        ValueView::Array(_, _) => Some(format!(
            "Array[{}]",
            crate::value::type_arg_display_name(&info.value_type)
        )),
        ValueView::Hash(_) => Some(match &info.key_type {
            // The `:{...}` / classify shape (of = Mu, no declared value
            // type): rakudo parameterizes it as Hash[Mu,Mu,Any] -- the third
            // argument is the (Any) default that differs from the Mu of-type.
            Some(key_type) if info.value_type.is_empty() => format!("Hash[Mu,{},Any]", key_type),
            Some(key_type) => format!(
                "Hash[{},{}]",
                crate::value::type_arg_display_name(&info.value_type),
                crate::value::type_arg_display_name(key_type)
            ),
            None => format!(
                "Hash[{}]",
                crate::value::type_arg_display_name(&info.value_type)
            ),
        }),
        _ => None,
    }
}

/// The parameterized type name of a typed Array or Hash (`my Int @a` ->
/// `Array[Int]`), read from the metadata the container carries itself, or
/// `None` for an untyped container or any other value. Shared by `.WHAT`
/// and `.isa(Array[Int])`.
// Cost: O(1) plus the length of the type names.
pub(crate) fn embedded_container_type_name(target: &Value) -> Option<String> {
    let info = match target.view() {
        ValueView::Array(items, ..) if items.has_type_meta() => ContainerTypeInfo {
            value_type: items.value_type.clone().unwrap_or_default(),
            key_type: items.key_type.clone(),
            declared_type: items.declared_type.clone(),
        },
        ValueView::Hash(items) => Interpreter::hashdata_type_info(&items)?,
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            return Some(crate::value::quanthash_render::quanthash_type_name(target)?)
                .filter(|name| name.contains('['))
                .map(String::from);
        }
        _ => return None,
    };
    match info.declared_type.clone() {
        Some(declared) => Some(declared),
        None => parameterized_container_name(target, &info),
    }
}

/// Whether `target` is one candidate of a multi rather than its dispatcher.
// Cost: O(1).
fn is_multi_candidate(target: &Value) -> bool {
    match target.view() {
        ValueView::Sub(sub_data) => {
            sub_data.env.get("__mutsu_multi_index").is_some()
                || sub_data.env.get("__mutsu_lookup_candidate_idx").is_some()
        }
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .get("__mutsu_lookup_candidate_idx")
            .is_some(),
        _ => false,
    }
}

impl Interpreter {
    /// Dispatch .WHAT method
    pub(crate) fn dispatch_what(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A `VarRef` is a transient binder wrapper, not a type of its own:
        // introspect the variable's value.
        if let ValueView::VarRef { value, .. } = target.view() {
            let inner = value.clone();
            return self.dispatch_what(&inner, args);
        }
        if let Some(current) = self.composed_routine_view(target) {
            return self.dispatch_what(&current, args);
        }
        if let Some(array) = self.described_array(target) {
            return self.dispatch_what(&array, args);
        }
        self.dispatch_own_what(target, args)
    }

    /// [`Self::dispatch_what`] without the roles mixed into a routine: the type
    /// they were mixed into.
    // Cost: as `dispatch_what`.
    pub(super) fn dispatch_own_what(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(info) = self.types.container_type_metadata(target) {
            if let Some(declared) = info.declared_type {
                return Ok(Value::package(Symbol::intern(&declared)));
            }
            if let Some(name) = parameterized_container_name(target, &info) {
                return Ok(Value::package(Symbol::intern(&name)));
            }
        }
        // A return type reblesses a code object into `Base+{Callable[T]}`
        // (#20251, #20260).
        if matches!(target.view(), ValueView::Sub(_) | ValueView::Routine { is_regex: false, .. })
            && let base = value_type_name(target)
            && crate::runtime::methods_sub_return_type_what::return_type_composes_callable(base)
            && let Some(what) = self.code_composed_what(target, base, args.clone())
        {
            return what;
        }
        if let Some(what) = self.method_object_composed_what(target, args.clone()) {
            return what;
        }
        let type_name: &str = match target.view() {
            ValueView::VarRef { .. } => unreachable!("unwrapped above"),
            // `Buf`/`Blob` element storage never surfaces as a Raku-level value:
            // it lives in the buffer instance's attribute cell and only
            // `value::value_buf` reads it. Answer as the buffer it backs.
            ValueView::BufStorage(_) => "Buf",
            ValueView::RakuAst(node) => node.class.printed_name(),
            ValueView::Int(_) => "Int",
            ValueView::BigInt(_) => "Int",
            ValueView::Num(_) => "Num",
            ValueView::Str(_) => "Str",
            ValueView::Bool(_) => "Bool",
            ValueView::Range(_, _) => "Range",
            ValueView::RangeExcl(_, _)
            | ValueView::RangeExclStart(_, _)
            | ValueView::RangeExclBoth(_, _)
            | ValueView::GenericRange { .. } => "Range",
            // A row of a multi-dimensional shaped array (#19282).
            ValueView::Array(items, _) if items.row_view => "Array::ShapedView",
            ValueView::Array(_, kind) if kind.is_real_array() => "Array",
            ValueView::Array(_, _) => "List",
            // `value_type_name` is the single oracle for what Raku type a
            // `LazyList` presents as (ADR-0038 S2) — defer to it instead of
            // keeping a third, drifted copy of the same context-marker table.
            ValueView::LazyList(_) => crate::runtime::value_type_name(target),
            ValueView::Hash(_) => "Hash",
            ValueView::Rat(_, _) => "Rat",
            ValueView::FatRat(_, _) => "FatRat",
            ValueView::BigRat(_, _) if target.is_bigfatrat() => "FatRat",
            ValueView::BigRat(_, _) => "Rat",
            ValueView::Complex(_, _) => "Complex",
            ValueView::Set(_, false) => "Set",
            ValueView::Set(_, true) => "SetHash",
            ValueView::Bag(_, false) => "Bag",
            ValueView::Bag(_, true) => "BagHash",
            ValueView::Mix(_, false) => "Mix",
            ValueView::Mix(_, true) => "MixHash",
            ValueView::Pair(_, _) | ValueView::ValuePair(_, _) => "Pair",
            ValueView::Enum { enum_type, .. } => {
                let resolved = enum_type.resolve();
                // An anonymous enum (`enum <one two>`) has no type name: raku's
                // `.WHAT` is the empty type object `()`.
                let visible = if crate::value::is_nameless_anon_type_name(&resolved) {
                    ""
                } else {
                    &resolved
                };
                return Ok(Value::package(Symbol::intern(visible)));
            }
            // `Nil.WHAT` IS the Nil type object — the same object the `Nil`
            // term denotes (`Nil.WHAT === Nil` is True), not a Package wrapper.
            ValueView::Nil => return Ok(Value::NIL),
            ValueView::Package(name) => {
                let resolved = name.resolve();
                let visible = if crate::value::is_nameless_anon_type_name(&resolved) {
                    ""
                } else {
                    &resolved
                };
                return Ok(Value::package(Symbol::intern(visible)));
            }
            ValueView::Routine { is_regex: true, .. } => "Regex",
            // Keep in sync with `value_type_name`: a builtin-method lookup
            // handle (package = owning type) is a Method, otherwise a Sub.
            ValueView::Routine { package, .. } if !crate::qualified::is_global_package(package) => {
                "Method"
            }
            ValueView::Routine { name, .. } => crate::value::type_name::routine_type_name(name),
            // Keep in sync with `runtime::utils::value_type_name`: a bare/pointy
            // block (`{...}`, `-> {...}`) is a `Block`, not a `Sub`. `.WHAT`/`.^name`
            // previously reported `Sub` for these even though smartmatch already
            // treated them as `Block` (via `value_type_name`).
            ValueView::Sub(data) => match data.env.get("__mutsu_callable_type").map(Value::view) {
                Some(ValueView::Str(kind)) if kind.as_str() == "Method" => "Method",
                Some(ValueView::Str(kind)) if kind.as_str() == "Submethod" => "Submethod",
                Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode" => "WhateverCode",
                Some(ValueView::Str(kind)) if kind.as_str() == "Block" => "Block",
                _ if data.is_bare_block => "Block",
                _ => crate::value::type_name::routine_type_name(data.name),
            },
            ValueView::WeakSub(_) => crate::value::type_name::value_type_name(target),
            ValueView::Instance { class_name, .. } => {
                if crate::runtime::attribute_identity::is_bootstrapattr(target) {
                    return Ok(Value::package(crate::sym!("BOOTSTRAPATTR")));
                }
                let resolved = class_name.resolve();
                let visible = if crate::value::is_nameless_anon_type_name(&resolved) {
                    ""
                } else {
                    &resolved
                };
                return Ok(Value::package(Symbol::intern(visible)));
            }
            ValueView::Junction { .. } => "Junction",
            ValueView::Regex(_) | ValueView::RegexWithAdverbs { .. } => "Regex",
            ValueView::Version { .. } => "Version",
            ValueView::Slip(_) => "Slip",
            // See the matching `value_type_name` arm — `.cache`/`.List` can
            // return a `List`-tagged handle over a not-yet-reified body.
            ValueView::Seq(_) => crate::runtime::value_type_name(target),
            ValueView::HyperSeq(_) => "HyperSeq",
            ValueView::RaceSeq(_) => "RaceSeq",
            // A Promise carries its own (possibly subclassed, e.g. `class
            // Meows is Promise {}`) class name, set at construction time by
            // the factory methods (`promise_class_name` in
            // `socket_inet_proc.rs`). `.WHAT`/`.WHAT.^name` must honour it,
            // not hardcode the base "Promise".
            ValueView::Promise(p) => {
                return Ok(Value::package(p.class_name()));
            }
            ValueView::Channel(_) => "Channel",
            ValueView::Whatever => "Whatever",
            ValueView::HyperWhatever => "HyperWhatever",
            ValueView::Capture { .. } => "Capture",
            ValueView::Uni(u) => {
                if u.form.is_empty() {
                    "Uni"
                } else {
                    &u.form
                }
            }
            ValueView::Mixin(inner, mixins) => {
                if let Some(allo) = crate::value::types::allomorph_type_name(inner, mixins) {
                    // A bare allomorph is its allomorph type; one with a role
                    // mixed in (`<42> but R`) is the composed `IntStr+{R}`
                    // like any other role mixin below.
                    if !crate::value::types::has_role_composition(mixins) {
                        return Ok(Value::package(Symbol::intern(&allo)));
                    }
                }
                // A role-mixed value's `.WHAT` is a distinct anonymous type
                // object per (base type, role set, role type-arguments)
                // composition — permanently cached and shared by every value
                // with that exact composition (ADR-0060), not the shared base
                // type and not forked per instance.
                return self.mixin_what_value(inner, mixins, &args);
            }
            ValueView::Proxy {
                subclass: Some((name, _)),
                ..
            } => {
                return Ok(Value::package(*name));
            }
            ValueView::Proxy { .. } => "Proxy",
            ValueView::CustomType(c) => {
                let named = self.custom_type_how_name(target)?;
                return Ok(Value::package(match named {
                    Some(name) => Symbol::intern(&name),
                    None => c.name,
                }));
            }
            ValueView::CustomTypeInstance(d) => {
                return Ok(Value::package(d.type_name));
            }
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => {
                let name = crate::value::parametric_role_name(base_name.as_str(), type_args);
                return Ok(Value::package(Symbol::intern(&name)));
            }
            ValueView::Scalar(inner) => {
                return self.dispatch_what(inner, args.clone());
            }
            ValueView::LazyThunk(thunk_data) => {
                let cache = thunk_data.cache.lock().unwrap();
                if let Some(ref cached) = *cache {
                    return self.dispatch_what(&cached.clone(), args.clone());
                }
                "Scalar"
            }
            ValueView::HashEntryRef { .. } => {
                return self.dispatch_what(&target.hash_entry_read(), args);
            }
            ValueView::ContainerRef(_) => {
                return target.with_deref(|inner| self.dispatch_what(inner, args));
            }
            ValueView::ContainerView(cell) => crate::value::container_view_class(&cell),
        };
        let visible_type_name = if crate::value::is_nameless_anon_type_name(type_name) {
            ""
        } else {
            type_name
        };
        Ok(Value::package(Symbol::intern(visible_type_name)))
    }



    /// Dispatch .HOW method
    ///
    /// A type's `.HOW` must be identity-stable: Rakudo mints one metaclass
    /// instance per type and hands out the *same* object on every access, so
    /// a mutation applied directly to it (`Foo.HOW does R`, or an attribute
    /// set straight on the instance) is visible on the next access. Every
    /// branch below that mints a fresh metaobject therefore caches it into
    /// `class_how_values` (the same store `does`/EXPORTHOW custom-HOW
    /// installs already persist into — see `eval_does_values` and
    /// `install_custom_class_how`), keyed by the string that identifies the
    /// type the HOW describes, so a later `.HOW` call for the same type finds
    /// it via the lookup below instead of minting again.
    pub(crate) fn dispatch_how(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if !args.is_empty() {
            return Err(RuntimeError::new(
                "X::Syntax::Argument::MOPMacro: HOW does not take arguments",
            ));
        }
        // Return custom HOW for CustomType/CustomTypeInstance
        // Check rebless map first for reblessed instances
        if let ValueView::CustomTypeInstance(d) = target.view()
            && let Some(new_how) = self.types.rebless_map.get(&d.id).cloned()
        {
            return Ok(new_how);
        }
        if let Some(how) = target.custom_how() {
            return Ok(how.clone());
        }
        // The metaobject classes themselves (`Metamodel::ClassHOW`) are NQP
        // classes in Rakudo, so their metaobject is an `NQPClassHOW`, not a
        // Raku `ClassHOW` (`Metamodel::ClassHOW.HOW ~~ Metamodel::ClassHOW` is
        // False, which AttrX::Mooish relies on to refuse `Metamodel::ClassHOW
        // but R`).
        if let ValueView::Package(name) = target.view() {
            let resolved = name.resolve();
            if resolved.starts_with("Metamodel::") && resolved.ends_with("HOW") {
                return Ok(native_how_instance("NQPClassHOW", &resolved));
            }
        }
        // A role attribute's `.package` before composition: the role's generic
        // `$?CLASS` placeholder (#18215).
        if let ValueView::Package(name) = target.view()
            && name.as_str() == crate::runtime::GENERIC_CLASS_TYPE
        {
            return Ok(native_how_instance(
                "Metamodel::GenericHOW",
                crate::runtime::GENERIC_CLASS_TYPE,
            ));
        }
        // Return CurriedRoleHOW for parameterized roles
        if let ValueView::ParametricRole {
            base_name,
            type_args,
        } = target.view()
        {
            let full_name = crate::value::parametric_role_name(base_name.as_str(), type_args);
            if let Some(how_val) = self.types.registry().class_how_values.get(&full_name) {
                return Ok(how_val.clone());
            }
            let mut attrs = HashMap::new();
            attrs.insert("name".to_string(), Value::str(full_name.clone()));
            let how =
                Value::make_instance(crate::sym!("Metamodel::CurriedRoleHOW"), attrs);
            self.types.registry_mut()
                .class_how_values
                .insert(full_name, how.clone());
            return Ok(how);
        }
        // A role whose method's `is` trait is being dispatched (declaration
        // time): not registered yet, but its metaobject is a
        // `ParametricRoleHOW` (not cached; the registered role takes over).
        if let ValueView::Package(name) = target.view() {
            let resolved = name.resolve();
            if self.types.registry().roles_in_trait_dispatch.contains(&resolved) {
                return Ok(native_how_instance(
                    "Metamodel::ParametricRoleHOW",
                    &resolved,
                ));
            }
        }
        // Check for persistent HOW values (set by `$c.HOW does Role`, an
        // EXPORTHOW custom-HOW install, or a previous mint by this function).
        //
        // A role's bare name is overloaded (ADR-0047: type identity is a
        // declaration site, not a registry name): `Package("R")` is the role
        // GROUP's own metaobject (`ParametricRoleGroupHOW`), while an
        // `Instance` whose `class_name` is that same bare string — a punned
        // class instance (wrapped in a `Mixin` marker, see
        // `mark_punned_role_instance`), or one of the candidate objects
        // `.^candidates` hands out — is a genuinely different metaobject that
        // merely shares the display name. Give those a disambiguated cache
        // key so they never collide with the group's own cache entry (or
        // each other).
        let how_lookup_name = match target.view() {
            ValueView::Package(name) => Some(name.resolve()),
            ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
            ValueView::Mixin(inner, _) => match inner.as_ref().view() {
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                // `Class.^mixin(R)` is the type object of the mixin class
                // `Class+{R}`: its metaobject is the one a role's
                // `specialize` hook mixed into (`obj.HOW does ...`).
                ValueView::Package(_) => {
                    // The mixin class of a lexical base (`my class C`) is
                    // registered under its mangled name (`C\0<id>+{R}`).
                    let display = crate::value::types::what_type_name(target);
                    let registry = self.types.registry();
                    registry
                        .class_how_values
                        .keys()
                        .find(|key| {
                            key.contains('+')
                                && crate::value::user_facing_type_name(key) == display.as_str()
                        })
                        .cloned()
                }
                _ => None,
            },
            _ => None,
        };
        let how_cache_key = how_lookup_name.as_ref().map(|name| {
            let is_package = matches!(target.view(), ValueView::Package(_));
            if !is_package
                && (self.types.registry().roles.contains_key(name)
                    || crate::runtime::types::is_builtin_role_name(name))
            {
                match target.view() {
                    ValueView::Instance { attributes, .. } => {
                        match attributes.as_map().get(crate::sym!("__mutsu_role_candidate_idx")) {
                            Some(idx) => format!("{name}\u{0}candidate{}", idx.to_string_value()),
                            None => format!("{name}\u{0}punned"),
                        }
                    }
                    // A punned instance (`R.new`): an `Instance` wrapped in a
                    // `Mixin` marker, never carrying candidate metadata.
                    _ => format!("{name}\u{0}punned"),
                }
            } else {
                name.clone()
            }
        });
        if let Some(ref key) = how_cache_key
            && let Some(how_val) = self.types.registry().class_how_values.get(key)
            && !self.types.individual_role_how_lags_group(target, how_lookup_name.as_deref(), how_val)
        {
            return Ok(how_val.clone());
        }
        // An INDIVIDUAL parametric role — one `role` declaration, as opposed to
        // the same-named role *group* the installed name resolves to — reports
        // `ParametricRoleHOW`. Two shapes carry that identity: the type object a
        // role declaration expression evaluates to (`(role R {...})`, a
        // candidate-keyed `Package`), and the candidate objects `.^candidates`
        // hands out.
        // A definiteness-constrained type object (`Int:D`, `Any:U`) is an
        // ordinary type object whose name carries the smiley (ADR-0069). Its
        // metaclass is `DefiniteHOW` wrapping the base type's, not the base
        // type's own `ClassHOW`.
        if let ValueView::Package(name) = target.view() {
            let resolved = name.resolve();
            // `:_` asserts nothing and folds back to the plain type (`Int:_` is
            // `Int`), so only `:D`/`:U` get a `DefiniteHOW`.
            if matches!(
                crate::runtime::types::strip_type_smiley(&resolved).1,
                Some(":D" | ":U")
            ) {
                let how = native_how_instance("Metamodel::DefiniteHOW", &resolved);
                self.types.registry_mut()
                    .class_how_values
                    .insert(resolved, how.clone());
                return Ok(how);
            }
        }
        // A candidate object whose declaration was built with a superseding
        // role HOW (`EXPORTHOW::SUPERSEDE`): that HOW is installed under the
        // declaration's candidate key.
        if let ValueView::Instance { attributes, .. } = target.view()
            && let (Some(ValueView::Int(idx)), Some(ValueView::Str(base))) = (
                attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_role_candidate_idx"))
                    .map(Value::view),
                attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_role_base_name"))
                    .map(Value::view),
            )
        {
            let registry = self.types.registry();
            let role_id = registry
                .role_candidates
                .get(base.as_str())
                .and_then(|cands| cands.get(idx as usize))
                .map(|cand| cand.role_def.role_id)
                .or_else(|| registry.roles.get(base.as_str()).map(|r| r.role_id));
            if let Some(role_id) = role_id
                && role_id != 0
                && let Some(how) = registry
                    .class_how_values
                    .get(&crate::runtime::types::role_candidate_type_name(&base, role_id))
            {
                return Ok(how.clone());
            }
        }
        if self.types.is_individual_role_type_object(target) {
            let display = self.role_type_object_display_name(target);
            let mut how =
                native_how_instance("Metamodel::ParametricRoleHOW", &display);
            // A role-declaration trait (`role Nom is description(...) { }`)
            // dispatches `trait_mod:<is>` with the role GROUP's own `Package`
            // as `$c` (mutsu has no other type object to hand it at that
            // point -- see `vm_typedecl_ops.rs`), so `$c.HOW does Something`
            // mixes the role into the group's cached HOW, keyed by the bare
            // group name. rakudo still shows that composition from
            // `.^candidates[0].HOW` (`roast/S14-traits/package.t`), so carry
            // over whatever was mixed into the group before minting this
            // candidate's own (differently-typed) metaobject.
            let group_key = how_lookup_name
                .as_ref()
                .map(|n| self.types.role_group_name(n))
                .unwrap_or_else(|| display.clone());
            let visible_key = how_lookup_name
                .as_deref()
                .map(|n| n.split('\u{0}').next().unwrap_or(n).to_string())
                .unwrap_or_else(|| group_key.clone());
            let group_how = {
                let registry = self.types.registry();
                registry
                    .class_how_values
                    .get(&group_key)
                    .or_else(|| registry.class_how_values.get(&visible_key))
                    .cloned()
            };
            if let Some(ValueView::Mixin(_, group_mixins)) = group_how.as_ref().map(Value::view) {
                how = Value::mixin(how, group_mixins.overrides().clone());
            }
            // `is_individual_role_type_object` only matches a `Package` or
            // `Instance` target, so `how_cache_key` is always `Some` here.
            if let Some(key) = how_cache_key {
                // `HOW does R` persists under the HOW's `__mutsu_how_target`;
                // an anonymous role's display name (`<anon|N>`) is not the key
                // its `.HOW` is looked up by, so name the cache key.
                // A named role keeps the group name: its traits mix into the
                // group's entry (see above).
                if key.contains("__ANON_ROLE_")
                    && let ValueView::Instance { attributes, .. } = how.view()
                {
                    attributes.insert("__mutsu_how_target", Value::str(key.clone()));
                }
                self.types.registry_mut()
                    .class_how_values
                    .insert(key, how.clone());
            }
            return Ok(how);
        }
        // Return a meta-object (ClassHOW) for any value
        let type_name = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            // An enum VALUE (`Solid`, not the `Fuel` type object) has its own
            // dedicated representation, not `Instance` — falling through to
            // the catch-all below reported `Mu` (hence `ClassHOW`) for every
            // enum value's `.HOW`, while the type object's own `.HOW` (a
            // `Package`) already resolved correctly via `enum_types` below.
            // ASN::BER's `Serializer.serialize`/`Parser.parse` both dispatch
            // on `$value.HOW ~~ Metamodel::EnumHOW` to tell an enum value
            // apart from a plain `Int`, so a wrong `ClassHOW` here silently
            // picked the `Int` multi candidate instead.
            ValueView::Enum { enum_type, .. } => enum_type.resolve(),
            ValueView::Mixin(inner, _) => match inner.as_ref().view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                ValueView::Enum { enum_type, .. } => enum_type.resolve(),
                _ => value_type_name(target).to_string(),
            },
            _ => {
                // Get type name via WHAT logic
                let tn = match target.view() {
                    ValueView::Int(_) | ValueView::BigInt(_) => "Int",
                    ValueView::Num(_) => "Num",
                    ValueView::Str(_) => "Str",
                    ValueView::Bool(_) => "Bool",
                    ValueView::Rat(_, _) | ValueView::BigRat(_, _) => "Rat",
                    ValueView::FatRat(_, _) => "FatRat",
                    ValueView::Complex(_, _) => "Complex",
                    ValueView::Hash(_) if target.is_immutable_map() => "Map",
                    ValueView::Hash(_) => "Hash",
                    ValueView::Array(_, kind) if kind.is_real_array() => "Array",
                    ValueView::Array(_, _) => "List",
                    ValueView::Nil => "Nil",
                    // A value has the metaobject of its type (`(1..2).HOW` is
                    // `Range.HOW`).
                    _ => value_type_name(target),
                };
                tn.to_string()
            }
        };
        // The cache key to read/write below: the disambiguated
        // `how_cache_key` computed above when the target was a `Package` or
        // `Instance` (so a punned role instance keeps its own slot, distinct
        // from the role group's), or plain `type_name` otherwise -- which
        // covers targets `how_cache_key` couldn't (e.g. a raw `Int`/`Str`
        // value, not a `Package` or `Instance`, but still sharing
        // `Int`/`Str`'s metaobject).
        let how_cache_key = how_cache_key.unwrap_or_else(|| type_name.clone());
        if let Some(how_val) = self.types.registry().class_how_values.get(&how_cache_key) {
            return Ok(how_val.clone());
        }
        // A role name only reports a role metaclass for the *type object*. An
        // INSTANCE of a role is an instance of the class the role was punned
        // into (`R.new` builds an anonymous class that does `R`), and an
        // ordinary class instance's metaclass is `ClassHOW` — the role group
        // lives on the name, not on the values made from it.
        let is_type_object = matches!(target.view(), ValueView::Package(_));
        // Use appropriate HOW metaclass for each type kind
        let how_name: String =
            if let Some(native) = self.types.registry().declared_native_how.get(&type_name).cloned() {
                // Minted at runtime by `Metamodel::<X>HOW.new_type(...)`; the
                // metaclass it was minted through is its metaclass.
                native
            } else if let Some(kind) = self.types.registry().package_kinds.get(&type_name) {
                // A bare `package`/`module`/`grammar` reports its own metaclass
                // rather than the default `ClassHOW`.
                match kind {
                    crate::ast::PackageKind::Package => "Metamodel::PackageHOW",
                    crate::ast::PackageKind::Module => "Metamodel::ModuleHOW",
                    crate::ast::PackageKind::Grammar => "Metamodel::GrammarHOW",
                }
                .to_string()
            } else if is_type_object && crate::rakuast::type_object_is_role(&type_name) {
                // A RakuAST role (`RakuAST::Code`, `RakuAST::Sinkable`), as
                // measured from rakudo (`src/rakuast/hierarchy.tsv`).
                "Metamodel::ParametricRoleHOW".to_string()
            } else if is_type_object
                && (crate::qualified::is_global_package(Symbol::intern(&type_name)) || crate::rakuast::type_object_is_package(&type_name))
            {
                "Metamodel::PackageHOW".to_string()
            } else if is_type_object
                && !self.types.registry().classes.contains_key(&type_name)
                && !self.types.registry().roles.contains_key(&type_name)
                && !self.types.registry().enum_types.contains_key(&type_name)
                && !self.types.registry().subsets.contains_key(&type_name)
                && !crate::runtime::Interpreter::is_builtin_type(&type_name)
                && self.package_namespace_exists(&type_name)
            {
                // A package created implicitly rather than declared: `my $foo::bar
                // = 1` brings the package `foo` into being with no `package`
                // statement, so it has no `package_kinds` entry, but it is still a
                // package and reports `PackageHOW`, not the default `ClassHOW`.
                "Metamodel::PackageHOW".to_string()
            } else if is_type_object
                && type_name
                    .split_once('[')
                    .is_some_and(|(base, _)| crate::runtime::types::is_builtin_role_name(base))
            {
                // `Blob[uint8]`, `Callable[Int]`: a core role curried with its
                // arguments reports `CurriedRoleHOW` like a declared one.
                "Metamodel::CurriedRoleHOW".to_string()
            } else if is_type_object
                && (self.types.registry().roles.contains_key(&type_name) && !type_name.contains('[')
                // The core roles mutsu models natively have no `RoleDef`; ask the
                // single core-role oracle rather than keeping a private copy of
                // the list here (which had drifted: it omitted `Blob`/`Buf`/
                // `Sequence`/`QuantHash`/`Scheduler`, so those reported `ClassHOW`).
                || crate::runtime::types::is_builtin_role_name(&type_name))
            {
                "Metamodel::ParametricRoleGroupHOW".to_string()
            } else if self.types.registry().enum_types.contains_key(&type_name)
                // `Bool` is the core enumeration (`Bool.^name` is `Bool`, its HOW
                // `EnumHOW`), though mutsu keeps it as a builtin class.
                || type_name == "Bool"
            {
                "Metamodel::EnumHOW".to_string()
            } else if self.types.registry().subsets.contains_key(&type_name)
                || matches!(type_name.as_str(), "UInt" | "NativeInt")
            {
                "Metamodel::SubsetHOW".to_string()
            } else if crate::runtime::types::parse_coercion_type(&type_name).is_some() {
                "Metamodel::CoercionHOW".to_string()
            } else if self.class_is_grammar(&type_name) {
                "Metamodel::GrammarHOW".to_string()
            } else if is_type_object && is_native_type_name(&type_name) {
                "Metamodel::NativeHOW".to_string()
            } else {
                "Metamodel::ClassHOW".to_string()
            };
        let anonymous_mixin_layers = match type_name.as_str() {
            "Array" => 2,
            "Hash" | "Set" | "Bag" | "Mix" => 1,
            _ => 0,
        };
        let mut attrs = HashMap::new();
        attrs.insert("name".to_string(), Value::str(type_name.clone()));
        attrs.insert("__mutsu_how_target".to_string(), Value::str(type_name));
        let mut how = Value::make_instance(Symbol::intern(&how_name), attrs);

        // Rakudo composes anonymous implementation roles into the metaobjects
        // for the mutable built-in collection classes.  Preserve that actual
        // MOP shape instead of special-casing `.^name`: wrapping the HOW in
        // ordinary mixin layers lets WHAT, name, identity, and method dispatch
        // all observe the same composed metaobject.
        for _ in 0..anonymous_mixin_layers {
            let mut mixins = ValueMap::default();
            mixins.insert("__mutsu_role__<anon>".to_string(), Value::TRUE);
            how = Value::mixin(how, mixins);
        }
        self.types.registry_mut()
            .class_how_values
            .insert(how_cache_key, how.clone());
        Ok(how)
    }

    /// Dispatch .WHO method
    pub(crate) fn dispatch_who(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        // A stash `nqp::setwho` put on the type replaces the package's own.
        if !self.types.registry().who_overrides.is_empty()
            && let Some(key) = crate::runtime::nqp_ops_object::who_override_key(target)
            && let Some(stash) = self.types.registry().who_overrides.get(&key).cloned()
        {
            return Ok(stash);
        }
        if let ValueView::Package(name) = target.view() {
            return Ok(self.package_stash_value(name.as_str()));
        }
        // For instances, WHO returns the stash of their class
        if let ValueView::Instance { class_name, .. } = target.view() {
            return Ok(self.package_stash_value(class_name.as_str()));
        }
        if let ValueView::CustomType(c) = target.view() {
            let name = match self.custom_type_how_name(target)? {
                Some(name) => name,
                None => c.name.resolve(),
            };
            return Ok(self.package_stash_value(&name));
        }
        // Builtin values (Int, Str, Array, ...) also answer .WHO with their
        // type's Stash, same as the type object (raku: 42.WHO.^name is Stash).
        Ok(self.package_stash_value(value_type_name(target)))
    }

    /// The name a `create_type` type object's own metaobject answers to, or
    /// `None` when that metaobject has no `name` method to ask.
    ///
    /// This is Rakudo's `.^name` protocol taken literally: `.^name` is
    /// `$type.HOW.name($type)`, and `Metamodel::Naming` -- which is where a
    /// custom HOW gets `name`/`set_name` from -- keeps the name as state on the
    /// *metaobject*, not on the type. So a rename made through
    /// `$meta.set_name($type, $name)` is visible from every copy of the type
    /// object (they share the HOW) and, faithfully, only from the metaobject
    /// that was told: a second `WithStashHOW.new` names nothing, the same way
    /// it answers the empty string in Rakudo.
    ///
    /// `None` (rather than a name) for a HOW that composes no naming role, so
    /// the caller keeps whatever name the type was minted with. The type object
    /// itself is passed as the argument, matching the role's
    /// `method name($obj)` signature.
    pub(super) fn custom_type_how_name(&mut self, type_val: &Value) -> Result<Option<String>, RuntimeError> {
        let ValueView::CustomType(c) = type_val.view() else {
            return Ok(None);
        };
        let how = (*c.how).clone();
        if self.built_in_how_answers(&how, "name") {
            return Ok(self.types.custom_type_data.get(&c.id).map(|data| data.name.clone()));
        }
        if !self.value_can_method(&how, "name") {
            return Ok(None);
        }
        // Whatever the metaobject answers is the name, the empty string
        // included: an un-named `create_type` type object reports `""` under
        // `raku` too, not a placeholder. `None` here means only "this HOW has
        // no name to give", which is a different thing.
        let named = self.call_method_with_values(how, "name", vec![type_val.clone()])?;
        Ok(Some(named.to_string_value()))
    }

    /// Whether `how.method(...)` is the method of the built-in
    /// `Metamodel::ClassHOW`, which answers for a `create_type` type from what
    /// this interpreter stores for it. Asking the metaobject again would only
    /// come back to the same question.
    // Cost: O(m), m = the metaobject's MRO.
    pub(super) fn built_in_how_answers(&mut self, how: &Value, method: &str) -> bool {
        let ValueView::Instance { class_name, .. } = how.view() else {
            return false;
        };
        let class = class_name.as_str();
        !self.types.class_has_method(class, method)
            && (class == "Metamodel::ClassHOW"
                || self
                    .types
                    .class_mro(class)
                    .iter()
                    .any(|c| c.as_str() == "Metamodel::ClassHOW"))
    }

    /// `Mu.set_why($pod)`: attach documentation to the invocant's type, the
    /// same store `.^set_why` writes, so `.WHY` on any instance of that type
    /// (or the type object) reads it back. Rakudo forwards `Mu.set_why` to
    /// the metaclass, so an instance call is type-wide, not per-object.
    // Cost: O(1) amortized -- one metadata map insert.
    pub(crate) fn dispatch_mu_set_why(
        &mut self,
        target: &Value,
        why: Value,
    ) -> Result<Value, RuntimeError> {
        let name = self.mop_receiver_owner(target);
        self.types.type_metadata_mut(name)
            .insert("__set_why__".to_string(), why.clone());
        Ok(why)
    }

    /// True when `target` is a Metamodel HOW object, whose own `set_why`
    /// takes the meta-level route (`Documenting.set_why`).
    // Cost: O(1) -- one class-name check.
    pub(crate) fn is_how_receiver(&self, target: &Value) -> bool {
        matches!(target.view(), ValueView::Instance { class_name, .. }
            if Self::is_metamodel_how(&class_name)
                || self.is_metamodel_how_class(class_name.as_str()))
    }

    /// Dispatch .WHY method — returns a Pod::Block::Declarator instance
    pub(crate) fn dispatch_why(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        // A pod attached with `set_why` on the type (or an instance of it)
        // wins over a declarator comment.
        if !matches!(target.view(), ValueView::Package(_) | ValueView::Sub(_)) {
            let owner = self.mop_receiver_owner(target);
            if let Some(why) = self
                .types
                .type_metadata
                .get(&owner)
                .and_then(|m| m.get("__set_why__"))
            {
                return Ok(why.clone());
            }
        }
        let object_id = match target.view() {
            ValueView::Sub(data) => Some(data.id),
            ValueView::WeakSub(data) => data.upgrade().map(|data| data.id),
            ValueView::Instance { id, .. } => Some(id),
            _ => None,
        };
        if let Some(object_id) = object_id
            && let Some(pod) = self.declarator_docs.why_object_cache.get(&object_id)
        {
            return Ok(pod.clone());
        }
        // An anonymous routine or block carries the documentation the parser
        // attached to it on its code object (ADR-0136); remember the
        // declarator block under the closure's identity so every `.WHY` on it
        // is the same object.
        if let ValueView::Sub(sub_data) = target.view()
            && let Some(doc) = sub_data
                .compiled_code
                .as_ref()
                .and_then(|code| code.declarator_doc.get().cloned())
        {
            let pod = make_pod_declarator(&doc, target.clone());
            self.declarator_docs
                .why_object_cache
                .insert(sub_data.id, pod.clone());
            return Ok(pod);
        }
        // The types of sibling blocks share a name and a comment key.
        let lexical_doc = self.lexical_type_doc(target);
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
            && matches!(lexical_doc, LineDoc::Unknown)
            && crate::value::attribute_class::is_attribute_class(class_name)
        {
            let am = attributes.as_map();
            let owner = am.get("__mutsu_attr_owner").map(Value::to_string_value);
            let name = am.get("name").map(Value::to_string_value);
            drop(am);
            if let (Some(owner), Some(name)) = (owner, name)
                && let Some(pod) = self.attribute_why_set_docee(target, &owner, &name)
            {
                return Ok(pod);
            }
        }
        // A pod object attached at the meta level with `.^set_why`
        // (`Metamodel::Documenting`) is what the type object's own `.WHY`
        // reports too -- `Documented.HOW.WHY` and `Documented.WHY` are the
        // same answer in Rakudo.
        if let ValueView::Package(name) = target.view()
            && let Some(why) = self
                .types
                .type_metadata
                .get(name.as_str())
                .and_then(|m| m.get("__set_why__"))
        {
            return Ok(why.clone());
        }
        match lexical_doc {
            LineDoc::Documented(at) => return Ok(self.listed_doc_why(at, target)),
            LineDoc::Undocumented => return Ok(Value::NIL),
            LineDoc::Unknown => {}
        }
        // Return declarator doc comment attached to this type/package/sub
        let mut keys: Vec<String> = match target.view() {
            ValueView::Package(name) => vec![name.resolve()],
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                // ADR-0019 Phase F box F1: `.^lookup`/`.^find_method`/
                // `.^methods` return a Method/Submethod `Instance` now
                // instead of a `Sub` (`todo/tickets/classhow-lookup-returns-
                // sub-not-method-instance.md`) -- mirror the `ValueView::Sub`
                // arm's doc-comment key shape below using the same
                // `__mutsu_lookup_class`/`__mutsu_lookup_method` attributes
                // `.wrap` already reads, so `Class.^find_method(name).WHY`
                // keeps finding the `#|` comment on the method declaration
                // (roast integration/advent2011-day10.t).
                if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") {
                    let am = attributes.as_map();
                    let method_name = am.get("__mutsu_lookup_method").map(|v| v.to_string_value());
                    let owner = am
                        .get("__mutsu_lookup_class")
                        .map(|v| v.to_string_value())
                        .or_else(|| {
                            am.get("package").and_then(|v| match v.view() {
                                ValueView::Package(p) => Some(p.resolve()),
                                _ => None,
                            })
                        });
                    let mut k = Vec::new();
                    // A specific multi candidate (`.candidates[N]`) has its
                    // own `#|` comment, distinct from its sibling candidates
                    // and the dispatcher itself -- try the
                    // `/multi.{idx}`-suffixed key first, mirroring the
                    // `ValueView::Sub` arm's `multi_idx` handling above. A
                    // non-multi method also carries `candidate_idx=0` (see
                    // `make_method_object_with_owner_ex`), but no doc comment
                    // is ever recorded under that suffixed key, so the lookup
                    // below just falls through to the plain key for it.
                    if let Some(ValueView::Int(idx)) =
                        am.get("__mutsu_lookup_candidate_idx").map(Value::view)
                        && let (Some(owner), Some(name)) = (&owner, &method_name)
                    {
                        k.push(format!("{}::{}/multi.{}", owner, name, idx));
                        k.push(format!("&{}/multi.{}", name, idx));
                    }
                    if let (Some(owner), Some(name)) = (&owner, &method_name) {
                        k.push(
                            crate::qualified::qualified_text(owner, name)
                                .as_str()
                                .to_string(),
                        );
                    }
                    if let Some(name) = &method_name {
                        k.push(format!("&{}", name));
                        k.push(name.clone());
                    }
                    k
                }
                // Role candidate with index metadata
                else if let Some(ValueView::Int(idx)) = attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_role_candidate_idx"))
                    .map(Value::view)
                {
                    let base_name = attributes
                        .as_map()
                        .get(crate::sym!("__mutsu_role_base_name"))
                        .and_then(|v| match v.view() {
                            ValueView::Str(s) => Some(s.to_string()),
                            _ => None,
                        })
                        .unwrap_or_else(|| class_name.resolve());
                    let mut k = Vec::new();
                    if idx > 0 {
                        k.push(format!("{}/role.{}", base_name, idx));
                    }
                    k.push(base_name);
                    k
                } else if crate::value::attribute_class::is_attribute_class(class_name) {
                    // Attribute objects: look up by "ClassName::$!attrname"
                    let mut k = Vec::new();
                    if let Some(ValueView::Str(attr_name)) =
                        attributes.as_map().get(crate::sym!("name")).map(Value::view)
                    {
                        // Try __mutsu_attr_owner first, then package
                        let owner = attributes
                            .as_map()
                            .get(crate::sym!("__mutsu_attr_owner"))
                            .and_then(|v| match v.view() {
                                ValueView::Str(s) => Some(s.to_string()),
                                _ => None,
                            })
                            .or_else(|| {
                                attributes
                                    .as_map()
                                    .get(crate::sym!("package"))
                                    .and_then(|v| match v.view() {
                                        ValueView::Package(p) => Some(p.resolve()),
                                        ValueView::Str(s) => Some(s.to_string()),
                                        _ => None,
                                    })
                            });
                        if let Some(owner) = owner {
                            k.push(
                                crate::qualified::qualified_text(&owner, attr_name.as_str())
                                    .as_str()
                                    .to_string(),
                            );
                        }
                        k.push(attr_name.to_string());
                    }
                    k
                } else if class_name == crate::sym!("Parameter") {
                    // Parameter objects: look up by "owner_sub::param_name"
                    let mut k = Vec::new();
                    let param_name = attributes
                        .as_map()
                        .get(crate::sym!("name"))
                        .and_then(|v| match v.view() {
                            ValueView::Str(s) => Some(s.to_string()),
                            _ => None,
                        })
                        .unwrap_or_default();
                    let sigil = attributes
                        .as_map()
                        .get(crate::sym!("sigil"))
                        .and_then(|v| match v.view() {
                            ValueView::Str(s) => Some(s.to_string()),
                            _ => None,
                        })
                        .unwrap_or_default();
                    if let Some(ValueView::Str(owner)) = attributes
                        .as_map()
                        .get(crate::sym!("__mutsu_owner_sub"))
                        .map(Value::view)
                    {
                        // Try scoped key with param name
                        if !param_name.is_empty() {
                            k.push(
                                crate::qualified::qualified_text(owner.as_str(), &param_name)
                                    .as_str()
                                    .to_string(),
                            );
                        }
                        // For anonymous params, try with just the sigil
                        if param_name.is_empty() || !param_name.starts_with(&sigil) {
                            k.push(
                                crate::qualified::qualified_text(owner.as_str(), &sigil)
                                    .as_str()
                                    .to_string(),
                            );
                        }
                    }
                    // Fallback: try plain param name
                    if !param_name.is_empty() {
                        k.push(param_name);
                    }
                    k
                } else {
                    vec![class_name.resolve()]
                }
            }
            ValueView::Sub(sub_data) => {
                let mut k = Vec::new();
                // Check for multi candidate index (from .candidates or routine_candidate_subs)
                let multi_idx = sub_data
                    .env
                    .get("__mutsu_multi_index")
                    .or_else(|| sub_data.env.get("__mutsu_lookup_candidate_idx"))
                    .and_then(|v| match v.view() {
                        ValueView::Int(i) => Some(i),
                        _ => None,
                    });
                if let Some(idx) = multi_idx {
                    if !sub_data.package.is_empty() && !sub_data.name.is_empty() {
                        k.push(format!(
                            "{}::{}/multi.{}",
                            sub_data.package, sub_data.name, idx
                        ));
                    }
                    if !sub_data.name.is_empty() {
                        k.push(format!("&{}/multi.{}", sub_data.name.resolve(), idx));
                    }
                }
                if !sub_data.package.is_empty() && !sub_data.name.is_empty() {
                    k.push(
                        crate::qualified::qualified_text(sub_data.package, sub_data.name)
                            .as_str()
                            .to_string(),
                    );
                }
                if !sub_data.name.is_empty() {
                    // Try &-prefixed key first (to disambiguate from package names)
                    k.push(format!("&{}", sub_data.name.resolve()));
                    k.push(sub_data.name.resolve());
                }
                k
            }
            ValueView::Routine { package, name, .. } => {
                let mut k = Vec::new();
                if !package.is_empty() && !name.is_empty() {
                    k.push(
                        crate::qualified::qualified_text(package.resolve(), name.resolve())
                            .as_str()
                            .to_string(),
                    );
                }
                if !name.is_empty() {
                    k.push(format!("&{}", name.resolve()));
                    k.push(name.resolve());
                }
                k
            }
            _ => vec![],
        };
        // A lexical type, and what it declares, is documented under the name
        // it was declared with.
        let declared: Vec<String> = keys
            .iter()
            .filter_map(|key| declarator_docs::declared_key(key))
            .collect();
        keys.extend(declared);
        // A routine declared in a loaded module is documented by that module's
        // table, not by the running unit's: same-named declarations of the
        // two (`&inc`) are different declarations (#12037).
        let declaring_unit = match target.view() {
            ValueView::Sub(sub_data) => Some(self.io.unit_of_source_sym(sub_data.source_file)),
            _ => None,
        };
        if let Some(unit) = declaring_unit
            && let Some(pod) = self.loaded_module_why(Some(unit), &keys, target)
        {
            return Ok(pod);
        }
        // A routine of the running unit, or a parameter of one, is documented
        // by the comment on its own declaration: a same-named one of a sibling
        // block files its comment under the same key, so the key alone picks
        // the wrong one (CommandLine::Usage's per-block `multi my-main`).
        let (line, is_param) = match target.view() {
            ValueView::Sub(sub_data)
                if declaring_unit == Some(crate::runtime::main_unit())
                    && !sub_data.name.is_empty() =>
            {
                (sub_data.source_line.map(|line| line as usize), false)
            }
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") =>
            {
                (declarator_docs::line_attribute(target, "line"), false)
            }
            // A routine by its name alone: a regex, or the dispatcher of a
            // multi, which has the line of its first candidate.
            ValueView::Routine { package, name, .. } => {
                let (line, file) = self.routine_decl_location(package.as_str(), name.as_str());
                let file = file.map(|file| Symbol::intern(&file));
                let here = self.io.unit_of_source_sym(file) == crate::runtime::main_unit();
                (line.filter(|_| here).map(|line| line as usize), false)
            }
            _ => (declarator_docs::owner_line(target), true),
        };
        let mut in_running_unit = true;
        // The dispatcher of a multi, which is built with no line of its own,
        // has no comment but its `proto`'s. (A sub built from a tree has no
        // line either, and neither has its comment.)
        let mut only_proto = matches!(target.view(), ValueView::Sub(sub_data)
            if sub_data.source_line.is_none() && !sub_data.name.is_empty());
        if let Some(line) = line.filter(|line| *line > 0) {
            match self.declarator_docs.doc_on_line(line, |c| match c.kind {
                DocDeclKind::Param => is_param && keys.contains(&c.key),
                DocDeclKind::Sub | DocDeclKind::GrammarRule => {
                    !is_param && keys.contains(&c.wherefore_name)
                }
                _ => false,
            }) {
                LineDoc::Documented(at) => {
                    // A candidate's comment is not of the dispatcher, which
                    // reads the same name and line.
                    let of_candidate =
                        self.declarator_docs.doc_comment_list[at].key.contains("/multi.");
                    if of_candidate && !is_multi_candidate(target) {
                        only_proto = true;
                    } else {
                        return Ok(self.listed_doc_why(at, target));
                    }
                }
                LineDoc::Undocumented if declaring_unit.is_some() => return Ok(Value::NIL),
                LineDoc::Undocumented if matches!(target.view(), ValueView::Routine { .. }) => {
                    only_proto = true;
                }
                // It may still be of a loaded module, which names no file here.
                LineDoc::Undocumented => in_running_unit = false,
                LineDoc::Unknown => {}
            }
        }
        // Try to find matching doc comment, checking cache first for each key
        for key in keys.iter().filter(|_| in_running_unit).cloned() {
            if only_proto
                && self
                    .declarator_docs
                    .doc_comments
                    .get(&key)
                    .is_none_or(|doc| !doc.is_proto && doc.line != 0)
            {
                continue;
            }
            if let Some(cached) = self.declarator_docs.why_cache.get(&key) {
                return Ok(declarator_docs::documenting(cached.clone(), target));
            }
            if let Some(doc) = self.declarator_docs.doc_comments.get(&key) {
                let pod = make_pod_declarator(&doc.doc, target.clone());
                self.declarator_docs.why_cache.insert(key, pod.clone());
                return Ok(pod);
            }
        }
        // A type object (or any target that names no declaring file) may be
        // documented by any module that was loaded.
        if declaring_unit.is_none()
            && let Some(pod) = self.loaded_module_why(None, &keys, target)
        {
            return Ok(pod);
        }
        Ok(Value::NIL)
    }

    /// `.WHY` from the docs a loaded module kept (see
    /// `DeclaratorDocs::loaded_units`), cached under the module's unit so
    /// that every `.WHY` on one declaration is the same object.
    // Cost: O(u * k + |doc|), u = loaded units consulted, k = keys.
    fn loaded_module_why(
        &mut self,
        unit: Option<Symbol>,
        keys: &[String],
        target: &Value,
    ) -> Option<Value> {
        let (found_unit, key, doc) = self.declarator_docs.loaded_doc(unit, keys)?;
        let cache_key = format!("{}\u{0}{}", found_unit.resolve(), key);
        let doc = doc.doc.clone();
        if let Some(cached) = self.declarator_docs.why_cache.get(&cache_key) {
            return Some(cached.clone());
        }
        let pod = make_pod_declarator(&doc, target.clone());
        self.declarator_docs
            .why_cache
            .insert(cache_key, pod.clone());
        Some(pod)
    }

    /// The declarator block of the comment at `at` in `doc_comment_list`, the
    /// same object however often it is asked for.
    // Cost: O(|doc|).
    fn listed_doc_why(&mut self, at: usize, target: &Value) -> Value {
        let cache_key = declarator_docs::listed_key(at);
        if let Some(cached) = self.declarator_docs.why_cache.get(&cache_key) {
            return declarator_docs::documenting(cached.clone(), target);
        }
        let pod = make_pod_declarator(&self.declarator_docs.doc_comment_list[at].doc, target.clone());
        self.declarator_docs.why_cache.insert(cache_key, pod.clone());
        pod
    }

    /// Dispatch .^name method
    pub(crate) fn dispatch_caret_name(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        if let Some(current) = self.composed_routine_view(target) {
            return self.dispatch_caret_name(&current);
        }
        // A method object declared `--> T` is named by its composition
        // (`Method+{Callable[T]}`, #20260).
        if let Some(Ok(what)) = self.method_object_composed_what(target, Vec::new()) {
            return self.dispatch_caret_name(&what);
        }
        Ok(Value::str(match target.view() {
            ValueView::Package(name) => {
                let resolved = name.resolve();
                // `.^set_name` on a `Package` value (a user-declared class's
                // own type object, or a builtin's shared type object like
                // `Hash`/`Array`) persists a display-name override in
                // `type_metadata` (see `dispatch_classhow_method`'s
                // "set_name" handler); a plain `.^name` fast path must
                // consult it too, or the rename never becomes visible. For a
                // builtin type this is a genuine process-wide rename,
                // matching real Rakudo (`Hash.^set_name(...)` renames `Hash`
                // for every hash in the program, not just the caller's).
                self.types
                    .type_metadata
                    .get(&resolved)
                    .and_then(|m| m.get("__set_name__"))
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| crate::value::user_facing_type_name(&resolved).to_string())
            }
            ValueView::Instance { class_name, .. } => {
                if crate::runtime::attribute_identity::is_bootstrapattr(target) {
                    return Ok(Value::str("BOOTSTRAPATTR".to_string()));
                }
                let resolved = class_name.resolve();
                let base = self
                    .types
                    .type_metadata
                    .get(&resolved)
                    .and_then(|m| m.get("__set_name__"))
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| crate::value::user_facing_type_name(&resolved).to_string());
                // A typed NativeCall `Pointer[T]` keeps `T` in an `of`
                // attribute, not in its class name (ADR-0056), so the
                // parameterisation has to be re-attached for the human-facing
                // name — which `.raku`/`.gist` are then derived from.
                match crate::runtime::nativecall::pointer_display_suffix(target) {
                    Some(suffix) => format!("{base}{suffix}"),
                    None => base,
                }
            }
            // An enum VALUE names its enum type (`Bob.^name` is `Names`), not the
            // underlying storage type — `value_type_name` reports "Int" for the
            // int-backed representation, which is only the `.WHICH`/`.Int` view.
            // An anonymous enum (`enum <one two>`) has no name: raku reports "".
            ValueView::Enum { enum_type, .. } => {
                let n = enum_type.resolve();
                if crate::value::is_internal_anon_type_name(&n) {
                    String::new()
                } else {
                    // A package-scoped enum reports its declared name (#9654).
                    crate::value::user_facing_type_name(&n).into_owned()
                }
            }
            // `.^set_name`, whether called directly on a role-mixed value
            // (`$obj.^set_name(...)`) or on its `.WHAT`
            // (`Hash::Restricted`'s `v.var.WHAT.^set_name(...)`), writes into
            // the SAME composition-keyed shared node (ADR-0060) — so the fast
            // `.^name` path resolves that same node here before falling back
            // to the synthesized `Base+{Role,...}` name.
            ValueView::Mixin(inner, mixins) => {
                let name = self.mixin_instance_type_name(target, inner, mixins)?;
                // A role mixed into a typed container keeps the container's
                // parameterization (`my %h{Str} does R` is
                // `Hash[Any,Str]+{R}`): rename the bare `Hash` base.
                match (inner.view(), name.strip_prefix("Hash+")) {
                    (ValueView::Hash(_), Some(suffix)) => {
                        let base = self.dispatch_caret_name(inner)?.to_string_value();
                        format!("{base}+{suffix}")
                    }
                    _ => name,
                }
            }
            // `p.class_name()` is the raw internal storage name, which for a
            // lexical Promise subclass (`my class Meows is Promise {}`)
            // carries an ADR-0047 mangling suffix (`Meows\u{0}<decl-id>`),
            // same as `ValueView::Instance`'s `class_name` above — strip it
            // for display the same way.
            ValueView::Promise(p) => {
                crate::value::user_facing_type_name(&p.class_name().resolve()).to_string()
            }
            // A `Metamodel::Primitives.create_type` type object gets its name
            // from its own metaobject, exactly as Rakudo's `.^name` does
            // (`$type.HOW.name($type)`): the name is state on the HOW, not on
            // the type. A HOW that does not compose `Metamodel::Naming` has no
            // name to give, and the type reports its minted one.
            ValueView::CustomType(c) => match self.custom_type_how_name(target)? {
                Some(name) => name,
                None => {
                    let minted = c.name.resolve();
                    if minted.is_empty() {
                        "CustomType".to_string()
                    } else {
                        minted
                    }
                }
            },
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => crate::value::parametric_role_display_name(base_name.as_str(), type_args),
            ValueView::Sub(data) => {
                let base = value_type_name(target);
                // A return type reblesses a `Sub`, `Method`, `Submethod` or
                // `Block` into `Base+{Callable[T]}`, as rakudo does (#20260; a
                // declarator's `WHEREFORE` included). The name is the
                // composition's own (#20251), so a constant return (`--> 42`)
                // names its value's type, `Callable[Int]`.
                let composes = crate::runtime::methods_sub_return_type_what::return_type_composes_callable(base)
                    && !data.env.contains_key("__mutsu_compose_left");
                if composes
                    && let Some(Ok(what)) = self.code_composed_what(target, base, Vec::new())
                {
                    return self.dispatch_caret_name(&what);
                } else if composes
                    && let Some(ValueView::Str(ret)) =
                        data.env.get("__mutsu_return_type").map(Value::view)
                {
                    format!("{}+{{Callable[{}]}}", base, *ret)
                } else {
                    base.to_string()
                }
            }
            ValueView::Routine { is_regex: false, .. } => {
                let base = value_type_name(target);
                match self.code_composed_what(target, base, Vec::new()) {
                    Some(Ok(what)) => return self.dispatch_caret_name(&what),
                    _ => base.to_string(),
                }
            }
            // A Proxy subclass is named like an ordinary instance of the class:
            // its storage name (a lexical class's mangled name) is not shown.
            ValueView::Proxy {
                subclass: Some((name, _)),
                ..
            } => crate::value::user_facing_type_name(name.as_str()).to_string(),
            _ => {
                // Check container type metadata for typed Hash/Array
                if let Some(info) = self.types.container_type_metadata(target) {
                    // A declared type (e.g. an immutable `Map`) names the value
                    // directly, mirroring `.WHAT`.
                    if let Some(ref declared) = info.declared_type {
                        // A NativeCall type is reported package-qualified
                        // (`NativeCall::Types::CArray[Str]`), as it is for an
                        // instance of the same class.
                        return Ok(Value::str(
                            crate::value::user_facing_type_name(declared).into_owned(),
                        ));
                    }
                    match target.view() {
                        ValueView::Hash(_) => {
                            if let Some(ref key_type) = info.key_type {
                                // See dispatch_what: the `:{...}` shape (no
                                // declared value type) is Hash[Mu,Mu,Any].
                                if info.value_type.is_empty() {
                                    return Ok(Value::str(format!(
                                        "Hash[Mu,{},Any]",
                                        crate::value::type_arg_display_name(key_type)
                                    )));
                                }
                                return Ok(Value::str(format!(
                                    "Hash[{},{}]",
                                    crate::value::type_arg_display_name(&info.value_type),
                                    crate::value::type_arg_display_name(key_type)
                                )));
                            } else if info.value_type != "Any" && info.value_type != "Mu" {
                                return Ok(Value::str(format!(
                                    "Hash[{}]",
                                    crate::value::type_arg_display_name(&info.value_type)
                                )));
                            }
                        }
                        ValueView::Array(_, kind)
                            if kind.is_real_array()
                                && info.value_type != "Any"
                                && info.value_type != "Mu" =>
                        {
                            return Ok(Value::str(format!(
                                    "Array[{}]",
                                    crate::value::type_arg_display_name(&info.value_type)
                                )));
                        }
                        _ => {}
                    }
                }
                self.types.builtin_display_name(value_type_name(target))
            }
        }))
    }

}

/// A meta-object for one of the native `Metamodel::*HOW` classes,
/// tagged with the type it describes.
fn native_how_instance(how_name: &str, type_name: &str) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("name".to_string(), Value::str(type_name.to_string()));
    attrs.insert(
        "__mutsu_how_target".to_string(),
        Value::str(type_name.to_string()),
    );
    Value::make_instance(Symbol::intern(how_name), attrs)
}

/// Create a Pod::Block::Declarator instance documenting `wherefore`.
pub(crate) fn make_pod_declarator(doc: &crate::decl_doc::DeclDoc, wherefore: Value) -> Value {
    let mut attrs = HashMap::new();
    let leading = doc.leading_text();
    attrs.insert(
        "leading".to_string(),
        if let Some(ref leading) = leading {
            Value::str(leading.clone())
        } else {
            Value::NIL
        },
    );
    attrs.insert(
        "trailing".to_string(),
        if let Some(ref trailing) = doc.trailing {
            Value::str(trailing.clone())
        } else {
            Value::NIL
        },
    );
    attrs.insert("WHEREFORE".to_string(), wherefore);
    attrs.insert("config".to_string(), Value::hash(ValueMap::default()));
    // contents is leading + trailing joined by newline
    let contents = match (leading, &doc.trailing) {
        (Some(l), Some(t)) => format!("{l}\n{t}"),
        (Some(l), None) => l,
        (None, _) => doc.contents(),
    };
    attrs.insert(
        "contents".to_string(),
        Value::real_array(vec![Value::str(contents)]),
    );
    Value::make_instance(crate::sym!("Pod::Block::Declarator"), attrs)
}

/// The native types rakudo's `NativeHOW` governs (`int8`, `num32`, `str`, ...);
/// not `bit` or the NativeCall aliases (`long`), which are ordinary classes.
// Cost: O(1).
fn is_native_type_name(name: &str) -> bool {
    matches!(
        name,
        "int" | "int8" | "int16" | "int32" | "int64"
            | "uint" | "uint8" | "uint16" | "uint32" | "uint64"
            | "byte" | "atomicint" | "num" | "num32" | "num64" | "str"
    )
}

impl crate::runtime::type_state::TypeState {
    /// Resolve a builtin type's `.^name` display name, honoring a global
    /// rename made via `Foo.^set_name(...)` on that type's shared `Package`
    /// value. `base` is the type's internal name (e.g. `"Hash"`), the same
    /// key `dispatch_classhow_method`'s `"set_name"` handler writes
    /// `__set_name__` under for a `ValueView::Package` — including builtins,
    /// since real Rakudo genuinely renames a builtin type process-wide when
    /// `.^set_name` is called directly on its shared type object (verified
    /// against `raku`: `Hash.^set_name("X")` makes every `%h.^name` report
    /// `"X"`, not just `Hash.^name` itself). Values whose `.^name` is
    /// resolved elsewhere (`Package`, `Instance`, `Mixin`, ...) have their
    /// own overrides and never reach this helper.
    pub(super) fn builtin_display_name(&self, base: &'static str) -> String {
        self.type_metadata
            .get(base)
            .and_then(|m| m.get("__set_name__"))
            .map(Value::to_string_value)
            .unwrap_or_else(|| base.to_string())
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `cached`, the metaobject cached for an individual role type
    /// object, misses a mixin applied to the role GROUP's metaobject since it
    /// was minted. A `$*PACKAGE.HOW does Role` inside a `trait_mod:<is>` mixes
    /// into the group's entry (`HowTarget` is the bare group name), and the
    /// next `.HOW` of the same type object must see it, not the stale cache.
    // Cost: O(1) lookups, plus the individual-role check.
    fn individual_role_how_lags_group(
        &self,
        target: &Value,
        lookup_name: Option<&str>,
        cached: &Value,
    ) -> bool {
        let Some(name) = lookup_name else {
            return false;
        };
        if !self.is_individual_role_type_object(target) {
            return false;
        }
        let group_key = self.role_group_name(name);
        let registry = self.registry();
        // A lexical role (`my role R`, stored as `R\0N`) is mixed into under
        // the name the program sees.
        let visible = name.split('\u{0}').next().unwrap_or(name);
        let Some(group_how) = registry
            .class_how_values
            .get(&group_key)
            .or_else(|| registry.class_how_values.get(visible))
        else {
            return false;
        };
        let ValueView::Mixin(_, group_mixins) = group_how.view() else {
            return false;
        };
        match cached.view() {
            ValueView::Mixin(_, mixins) => mixins.overrides().len() < group_mixins.overrides().len(),
            _ => true,
        }
    }
}
