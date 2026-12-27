use super::attribute_core_traits::AttrCoreTraitEffects;
use super::registration_class_body::PendingAttrCompose;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

impl Interpreter {
    pub(crate) fn collect_attribute_objects(
        &self,
        class_name: &str,
        local_only: bool,
    ) -> Vec<Value> {
        // RakuAST classes live in the native model registry, not the ordinary
        // class registry. Their fields still participate in Attribute
        // introspection so callers can walk the model uniformly.
        if let Some(attributes) = crate::runtime::rakuast_attributes::collect_rakuast_attribute_objects(class_name, local_only) {
            return attributes;
        }
        // For Attribute itself, return BOOTSTRAPATTR instances for its well-known attributes
        if class_name == "Attribute" && !self.types.registry().classes.contains_key("Attribute") {
            return crate::runtime::attribute_identity::make_bootstrapattr_list();
        }
        // Built-in types have no registry entry; serve their modelled
        // attributes (e.g. Rat's $!numerator/$!denominator). They are declared
        // on the leaf type itself, so :local and the MRO walk agree.
        if !self.types.registry().classes.contains_key(class_name) {
            let builtin =
                crate::builtins::builtin_type_methods::builtin_type_attributes(class_name);
            if !builtin.is_empty() {
                return builtin
                    .iter()
                    .map(|(name, type_name)| {
                        crate::runtime::attribute_identity::make_builtin_attribute_object(name, type_name, class_name)
                    })
                    .collect();
            }
        }
        if local_only && class_name == "Exception" {
            return exception_attribute_objects();
        }
        if local_only {
            if let Some(class_def) = self.types.registry().classes.get(class_name) {
                class_def
                    .attributes
                    .iter()
                    .map(|attr| self.make_attribute_object(attr, class_name))
                    .collect()
            } else {
                Vec::new()
            }
        } else {
            let mro = if let Some(class_def) = self.types.registry().classes.get(class_name)
                && !class_def.mro.is_empty()
            {
                class_def.mro.clone()
            } else {
                [crate::symbol::Symbol::intern(class_name)].into()
            };
            let mut result = Vec::new();
            let mut seen_names = std::collections::HashSet::new();
            for cn in mro.iter().map(|s| s.as_str()) {
                if cn == "Any" || cn == "Mu" {
                    continue;
                }
                if cn == "Exception" {
                    result.extend(exception_attribute_objects());
                }
                if let Some(cd) = self.types.registry().classes.get(cn) {
                    // Every class of a hierarchy has its own attribute of a
                    // name; the catalogue's Pod classes repeat what they
                    // inherit to give the order.
                    let repeats = cn.starts_with("Pod::");
                    for attr in &cd.attributes {
                        if seen_names.insert((attr.name.clone(), attr.sigil)) || !repeats {
                            result.push(self.make_attribute_object(attr, cn));
                        }
                    }
                }
            }
            result
        }
    }


    /// The storage name a lexical (`my class P`) type is registered under,
    /// when `name` is that type's short name bound in the current scope:
    /// `.type` must be the type object itself (`=== P`, with its attributes),
    /// not a fresh package of the bare spelling (JSON::Unmarshal's
    /// `$attr.type.^attributes` saw an empty list). A class another module
    /// exported and this scope imported under its short name
    /// (`use A::ES` binds `JsonLineParser` to `A::ES::JsonLineParser`) is
    /// named by its full name too: the scope that maps the short spelling is
    /// the declaring module's, which the code that later checks a value
    /// against the attribute (a `.new` from another unit) does not see.
    // Cost: O(n), n = length of `name`, plus a few env probes per type in it.
    pub(crate) fn lexical_type_storage_name(&self, name: String) -> String {
        if let Some(own) = self.package_type_behind_lexical(&name) {
            return own.resolve();
        }
        // The type arguments of `Array[P]` name types of this scope too.
        if let Some(open) = name.find('[')
            && name.ends_with(']')
            && !name.contains(['(', '{', ':'])
        {
            let args: Vec<String> = name[open + 1..name.len() - 1]
                .split_inclusive([',', '[', ']'])
                .map(|piece| {
                    let word = piece.trim_end_matches([',', '[', ']']);
                    let suffix = &piece[word.len()..];
                    let bare = word.trim_start();
                    let lead = &word[..word.len() - bare.len()];
                    if bare.is_empty() || suffix.starts_with('[') {
                        return piece.to_string();
                    }
                    format!("{lead}{}{suffix}", self.lexical_type_storage_name(bare.to_string()))
                })
                .collect();
            return format!("{}[{}]", &name[..open], args.concat());
        }
        if let Some(bound) = self.env().get(&name)
            && let ValueView::Package(sym) = bound.view()
        {
            let storage = sym.resolve();
            // A `my subset Int` of a class body is stored under the class's
            // name (`C::Int`), which the check of the core name never asks for.
            let spelled = storage.split('\u{0}').next().unwrap_or_default();
            if storage != name
                && (spelled == name
                    || (storage.contains('\u{0}')
                        && crate::ast::core_named_type::is_core_type_name(&name)
                        && crate::qualified::unqualified_part(Symbol::intern(spelled)).as_str()
                            == name))
            {
                return storage.to_string();
            }
        }
        if !name.contains([':', '[', '(', '{', ' '])
            && let Some(term) = self.imported_type_term(&name)
            && let ValueView::Package(sym) = term.view()
            && sym.as_str() != name
            && crate::qualified::unqualified_part(sym).as_str() == name
            && self.types.registry().classes.contains_key(sym.as_str())
        {
            return sym.resolve().to_string();
        }
        name
    }

    /// Attribute objects for the attributes declared by the role `role`, as a
    /// run-time mixin of it exposes them.
    // Cost: O(a), a = attributes declared on the role.
    pub(super) fn role_mixin_attribute_objects(&self, role: &str) -> Vec<Value> {
        match self.types.registry().roles.get(role) {
            Some(role_def) => role_def
                .attributes
                .iter()
                .map(|attr| self.make_attribute_object(attr, role))
                .collect(),
            None => Vec::new(),
        }
    }

    /// The Attribute meta-object of `attr`: an instance of the declarator's
    /// `<kw>-attr` class when `owner` was declared with an `EXPORTHOW::DECLARE`
    /// keyword that has one, a plain `Attribute` otherwise.
    // Cost: O(a), a = the attribute's meta-object keys.
    pub(super) fn make_attribute_object(&self, attr: &super::ClassAttributeDef, owner: &str) -> Value {
        let object = self.make_plain_attribute_object(attr, owner);
        let Some(attr_class) = self.types.registry().declare_attribute_classes.get(owner).cloned() else {
            return object;
        };
        match object.view() {
            ValueView::Instance { attributes, .. } => Value::make_instance(
                Symbol::intern(&attr_class),
                attributes.as_map().clone(),
            ),
            _ => object,
        }
    }

    pub(super) fn make_plain_attribute_object(&self, attr: &super::ClassAttributeDef, owner: &str) -> Value {
        let attr_name = &attr.name;
        let is_public = attr.is_public;
        let default = &attr.default;
        let is_rw = attr.is_rw;
        let is_required = &attr.is_required;
        let sigil = attr.sigil;
        // A custom trait_mod:<is> was applied to this attribute at class
        // registration: serve the SAME meta-object it mutated (role mixins,
        // values like JSON::Name's `$.json-name`), topped up below with the
        // standard keys the ephemeral trait-time object lacks. Returning a
        // fresh object instead would silently drop the trait's work.
        let stored = self
            .types.registry()
            .class_attribute_trait_objects
            .get(&(owner.to_string(), attr_name.clone()))
            .cloned();
        let full_name = format!("{}!{}", sigil, attr_name);
        // Resolve a short declared type against the owner's package chain: a
        // nested class (`class META6 { class Support {…}; has Support $.support }`)
        // registers as `META6::Support`, and `.type` must report that resolved
        // type (rakudo does) — JSON::Unmarshal constructs nested typed
        // attributes from it.
        let raw_type_name = attr
            .type_constraint
            .clone()
            .or_else(|| {
                let registry = self.types.registry();
                let class_def = registry.classes.get(owner)?;
                let collides = class_def
                    .attributes
                    .iter()
                    .any(|other| other.name == *attr_name && other.sigil != sigil);
                (!collides)
                    .then(|| class_def.attribute_types.get(attr_name).cloned())
                    .flatten()
            })
            .map(|t| self.resolve_type_name_for_owner(owner, t))
            .map(|t| self.lexical_type_storage_name(t));
        // A type parameter of a composed parametric role (`has T $.attr` in
        // `role R[::T]`, class `does R[Bar]`) reports the argument it is bound
        // to for this class.
        let raw_type_name = raw_type_name.map(|t| {
            let bound = self
                .types.registry()
                .class_role_param_bindings
                .get(owner)
                .and_then(|bindings| bindings.get(&t))
                .and_then(|v| match v.view() {
                    ValueView::Package(name) => Some(name.as_str().to_string()),
                    _ => None,
                });
            bound.unwrap_or(t)
        });
        // `has Int:D %.h`: the element type keeps its smiley (`Associative[Int:D]`).
        let raw_type_name = match raw_type_name {
            Some(t) if matches!(sigil, '@' | '%') => {
                let smiley = self
                    .types.registry()
                    .classes
                    .get(owner)
                    .and_then(|cd| cd.attribute_smileys.get(attr_name).cloned())
                    .unwrap_or_else(|| "_".to_string());
                Some(Self::join_constraint_smiley(&t, &smiley))
            }
            other => other,
        };
        let type_name = match sigil {
            '@' | '%' => {
                let container = self
                    .types.registry()
                    .class_attribute_is_types
                    .get(&(owner.to_string(), attr_name.clone()))
                    .cloned();
                aggregate_type_name(sigil, container.as_deref(), raw_type_name.as_deref())
            }
            // A code attribute's type is the `Callable` of what it holds.
            '&' => raw_type_name.map_or_else(
                || "Callable".to_string(),
                |held| format!("Callable[{held}]"),
            ),
            _ => {
                // `has Int:D $.x`: the attribute's type is the definite type
                // object (`Int:D`, a `DefiniteHOW`), not `Int`
                // (AttrX::Mooish asks `.type.HOW.archetypes.definite`).
                let smiley = self
                    .types.registry()
                    .classes
                    .get(owner)
                    .and_then(|cd| cd.attribute_smileys.get(attr_name).cloned());
                match (raw_type_name, smiley.as_deref()) {
                    (Some(t), Some(sm @ ("D" | "U"))) => format!("{t}:{sm}"),
                    (Some(t), _) => t,
                    (None, _) => "Mu".to_string(),
                }
            }
        };
        let mut meta = HashMap::new();
        meta.insert("name".to_string(), Value::str(full_name));
        meta.insert(
            "__mutsu_attr_name".to_string(),
            Value::str(attr_name.clone()),
        );
        meta.insert(
            "__mutsu_attr_owner".to_string(),
            Value::str(owner.to_string()),
        );
        // An attribute of an uncomposed role belongs to the role's generic
        // `$?CLASS` (a `GenericHOW` type object) until the role is composed
        // into a class (#18215); the owner key stays the role for lookups.
        if self.types.registry().roles.contains_key(owner) && !self.types.registry().classes.contains_key(owner)
        {
            meta.insert(
                "__mutsu_attr_package".to_string(),
                Value::str(crate::runtime::GENERIC_CLASS_TYPE.to_string()),
            );
        }
        meta.insert("is_public".to_string(), Value::truth(is_public));
        meta.insert("is_rw".to_string(), Value::truth(is_rw));
        meta.insert("sigil".to_string(), Value::str(sigil.to_string()));
        // A `C[T]` whose `C` declares `^parameterize` denotes the type object that
        // meta-method built (evaluated when the attribute was declared).
        let declared_type = attr
            .type_constraint
            .as_deref()
            .filter(|_| matches!(sigil, '$' | '&'))
            .and_then(|tc| self.caches.cached_meta_parameterized_type(tc));
        meta.insert(
            "type".to_string(),
            declared_type.unwrap_or_else(|| Value::package(Symbol::intern(&type_name))),
        );
        meta.insert("has_accessor".to_string(), Value::truth(is_public));
        if let Some(message) = self.types.class_attribute_deprecated(owner, attr_name) {
            meta.insert("DEPRECATED".to_string(), Value::str(message));
        }
        // `is_built`: whether `.new` initializes the attribute from a named
        // arg — true for public attrs, false for `has $!x` privates, and
        // overridable by the `is built(...)` trait (rakudo; JSON::Marshal's
        // `_marshal` probes it to include `has $!half-priv is built`).
        let is_built = self
            .types.registry()
            .classes
            .get(owner)
            .and_then(|cd| {
                cd.attribute_built.get(attr_name).copied().or_else(|| {
                    cd.attributes
                        .builtin_is_built(attr_name)
                        .then_some(crate::ast::BuiltTrait::Yes)
                })
            })
            .map_or(is_public, crate::ast::BuiltTrait::is_built);
        meta.insert("is_built".to_string(), Value::truth(is_built));
        // `is required` introspection: `.required` returns the type object `Mu`
        // when not required, `1` for a bare `is required`, and the reason string
        // for `is required("reason")` (rakudo).
        meta.insert(
            "required".to_string(),
            required_meta_value(is_required),
        );
        // A seeded default (the parser's type-object seed for `has Int $.id`)
        // is not a user-written initializer: `.build` stays `Mu` for it, as
        // for the value of an `is default(...)` trait with no initializer.
        if let Some(default_arg) = default
            .as_ref()
            .filter(|_| !attr.default_is_seed && !attr.default_is_trait)
        {
            meta.insert("__mutsu_has_build".to_string(), Value::TRUE);
            if let Some(v) = default_arg.literal() {
                meta.insert("build".to_string(), v.into_owned());
            } else {
                // Wrap the default expression in a Sub closure so .build returns Code.
                // A `Compiled` chunk (ADR-0019 D2c-4) carries its own bytecode
                // directly — no AST reconstruction (`.as_expr()`, which panics
                // on `Compiled`) is needed for that case. `is_decl_expr_thunk`
                // tells dispatch this `compiled_code` is a standalone
                // declaration-expression chunk, not closure bytecode — see its
                // doc comment. An `Ast` chunk still wraps the raw expression
                // as a body statement, unchanged.
                let (body, compiled_code, compiled_fns, is_decl_expr_thunk) = match default_arg {
                    crate::opcode::DeclTraitArg::Compiled(chunk) => (
                        Vec::new(),
                        Some(chunk.code.clone()),
                        Some(chunk.fns.clone()),
                        true,
                    ),
                    _ => (
                        vec![crate::ast::Stmt::Expr(default_arg.as_expr())],
                        None,
                        None,
                        false,
                    ),
                };
                // Rakudo's `Attribute.build` hands out a `Method` (it takes the
                // object being built as its invocant).
                let mut build_env = self.env().clone();
                build_env.insert(
                    "__mutsu_callable_type".to_string(),
                    Value::str_from("Method"),
                );
                let sub_data = crate::value::SubData {
                    fixtures: None,
                    package: crate::sym!("GLOBAL"),
                    name: crate::sym!("<attribute-build>"),
                    params: crate::value::empty_params(),
                    param_defs: crate::value::empty_param_defs(),
                    body: std::sync::Arc::new(body),
                    is_rw: false,
                    is_raw: false,
                    env: build_env,
                    assumed_positional: Vec::new(),
                    assumed_named: ValueMap::default(),
                    id: crate::value::next_instance_id(),
                    is_direct_code: false,
                    is_rebuilt: false,
                    loop_label: None,
                    empty_sig: false,
                    is_bare_block: false,
                    compiled_code,
                    compiled_fns,
                    is_decl_expr_thunk,
                    compiled_routine: None,
                    source_line: None,
                    // The thunk is lexical to the unit that declared the attribute, wherever
                    // `.build` is later called from (a Red `Dirtable` method calls it).
                    source_file: self.current_source_file_sym(),
                    owned_captures: Vec::new(),
                    authoritative_captures: Vec::new(),
                    own_cell_captures: Vec::new(),
                    upvalues: Vec::new(),
                    captured_fatal_mode: false,
                    param_name_syms_cache: std::sync::OnceLock::new(),
                    _state_scope_guard: None,
                    captured_readonly: None,
                    routine_cell: Default::default(),
                    routine_ctx: Default::default(),
                };
                meta.insert(
                    "build".to_string(),
                    Value::sub_value(crate::gc::Gc::new(sub_data)),
                );
            }
        }
        match stored {
            Some(stored) => {
                // Top up the trait-time object with the standard keys it lacks
                // (build, is_rw, ...) without overwriting anything the trait
                // set, and return THAT object so its mixins/values survive.
                // The stored value is a Mixin when the trait did `$a does R`;
                // its inner Instance shares the original attr cell.
                let inner = match stored.view() {
                    ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                    _ => stored.clone(),
                };
                if let ValueView::Instance { attributes, .. } = inner.view() {
                    for (k, v) in meta {
                        attributes.insert_if_absent(k, v);
                    }
                }
                stored
            }
            None => super::attribute_identity::attribute_meta_object(
                super::attribute_identity::AttributeIdentity {
                    owner: Symbol::intern(owner),
                    sigil,
                    name: Symbol::intern(attr_name),
                },
                meta,
            ),
        }
    }

    /// Build a minimal Attribute introspection object for a `has` declaration
    /// that is being processed at class-registration time, so it can be passed
    /// to a user-defined `trait_mod:<is>`. Unlike `make_attribute_object`, this
    /// does not require the owning class to already be present in `self.registry().classes`.
    pub(crate) fn make_trait_attribute_object(
        &self,
        attr_name: &str,
        owner: &str,
        decl: &crate::opcode::CompiledAttrDecl,
    ) -> Value {
        let sigil = decl.sigil;
        let is_public = decl.is_public;
        // A public attribute of an `is rw` class is rw too (#22512): the class
        // body registered it with that effective flag before its traits run.
        let is_rw = decl.is_rw
            || self
                .types.registry()
                .classes
                .get(owner)
                .and_then(|class| class.attributes.iter().find(|a| a.name == attr_name))
                .is_some_and(|attr| attr.is_rw);
        let type_constraint = decl.type_constraint.as_deref();
        let smiley = decl.type_smiley.as_deref();
        let full_name = format!("{}!{}", sigil, attr_name);
        // Same owner-chain resolution as `make_attribute_object`: a nested
        // class's short name must resolve to its qualified registration.
        let type_constraint =
            type_constraint.map(|t| self.resolve_type_name_for_owner(owner, t.to_string()));
        let type_name = match sigil {
            '@' | '%' => {
                aggregate_type_name(sigil, decl.is_type.as_deref(), type_constraint.as_deref())
            }
            '&' => type_constraint
                .map(|t| format!("Callable[{t}]"))
                .unwrap_or_else(|| "Callable".to_string()),
            // `has Int:D $.x`: the type is the definite type object.
            _ => match (type_constraint, smiley) {
                (Some(t), Some(sm @ ("D" | "U"))) => format!("{t}:{sm}"),
                (Some(t), _) => t,
                (None, _) => "Mu".to_string(),
            },
        };
        let mut meta = HashMap::new();
        meta.insert("name".to_string(), Value::str(full_name));
        meta.insert(
            "__mutsu_attr_name".to_string(),
            Value::str(attr_name.to_string()),
        );
        meta.insert(
            "__mutsu_attr_owner".to_string(),
            Value::str(owner.to_string()),
        );
        meta.insert("is_public".to_string(), Value::truth(is_public));
        // `has $.x is rw is custom` — CORE's `is rw` is already applied when
        // the custom trait runs, so the handler sees `$attr.rw` (Trait::Enum
        // adds its writer candidates only for an rw attribute).
        meta.insert("is_rw".to_string(), Value::truth(is_rw));
        meta.insert("has_accessor".to_string(), Value::truth(is_public));
        meta.insert("is_built".to_string(), Value::truth(is_public));
        meta.insert("required".to_string(), Value::package(crate::sym!("Mu")));
        meta.insert("sigil".to_string(), Value::str(sigil.to_string()));
        meta.insert(
            "type".to_string(),
            Value::package(Symbol::intern(&type_name)),
        );
        Value::make_instance(crate::sym!("Attribute"), meta)
    }

    /// The packages to dispatch a declaration's `name` trait as, in order: every
    /// package on the `current_package` `::` chain with a local proto or multi
    /// candidates for `name` (innermost first), then the loading module's own
    /// package, then the current package when only GLOBAL has a handler. Empty
    /// when nothing has a handler.
    ///
    /// A package nearer the declaration can hold unrelated candidates of the
    /// same trait (`HTML::Component` holds some, while the `is html-attr` that
    /// `HTML::Component::Tag::META-CHARSET` uses was imported by its module
    /// `HTML::Component::Tag::META`), so the caller tries each in turn until
    /// one dispatches.
    ///
    /// Cost: O(d), d = `::` segments of the current package.
    pub(super) fn trait_handler_packages(&mut self, name: &str) -> Vec<String> {
        let base_keys = self.fn_keys_for_base(name);
        let current = self.current_package();
        let mut found: Vec<String> = Vec::new();
        let has_local = |this: &Self, pkg: &str| {
            let pkg_sym = Symbol::intern(pkg);
            let proto_key = crate::qualified::qualified(pkg_sym, Symbol::intern(name));
            this.types.routines().proto_subs_contains(proto_key.as_str())
                || this
                    .types.routines()
                    .has_multi_function(Some(&base_keys), &[pkg_sym], name)
        };
        // Local candidates only at each level — has_proto/has_multi_candidates
        // also match GLOBAL. The dispatch probes {pkg}:: AND GLOBAL:: anyway,
        // so dispatching as a local package still sees imported candidates.
        let mut pkg = current.as_str();
        loop {
            if has_local(self, pkg) {
                found.push(pkg.to_string());
            }
            match crate::qualified::split_qualified(crate::qualified::known_symbol(pkg))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                Some((parent, _)) => pkg = parent,
                None => break,
            }
        }
        // A namespaced module's imports are recorded under the module's own
        // package (`runtime_module_exports.rs`, `module_import_pkg`), which a
        // class it declares need not be nested in: `HTML::Component::Tag::META`
        // declares `class HTML::Component::Tag::META-CHARSET` with the
        // `is html-attr` trait it imported.
        if let Some(unit_pkg) = self.module.module_load_stack.last().cloned()
            && !found.contains(&unit_pkg)
            && has_local(self, &unit_pkg)
        {
            found.push(unit_pkg);
        }
        if found.is_empty() {
            let global = [crate::sym!("GLOBAL")];
            if self.types.routines().has_proto("GLOBAL", name)
                || self
                    .types.routines()
                    .has_multi_candidates(Some(&base_keys), &global, name)
            {
                found.push(current);
            }
        }
        found
    }

    /// Whether a `does`-mixin value carries a non-private `compose` method on
    /// any role it mixes in — the "does this need a deferred `compose` hook
    /// call" test shared by both the attribute-level and `$class.HOW`-level
    /// paths in [`Interpreter::apply_attribute_traits`].
    pub(crate) fn mixin_has_compose_hook(&self, value: &Value) -> bool {
        self.mixin_has_hook(value, "compose")
    }



    /// Whether `value` is a HOW with a role mixed in that defines a public
    /// method called `method_name`.
    pub(crate) fn mixin_has_hook(&self, value: &Value, method_name: &str) -> bool {
        match value.view() {
            ValueView::Mixin(_, mixins) => mixins.keys().any(|key| {
                key.strip_prefix("__mutsu_role__").is_some_and(|role_name| {
                    self.types.role_def_for_mixin_role(mixins, role_name)
                        .is_some_and(|role| {
                            role.methods
                                .get(method_name)
                                .is_some_and(|defs| defs.iter().any(|def| !def.is_private))
                        })
                })
            }),
            // An `Attribute` reblessed by `$attr does R`: the mixin type
            // composed the role's methods.
            // A user-class HOW reblessed by `$how does R` (`CustomClassHOW`
            // superseding `class`): the mixin type composed the role's methods.
            ValueView::Instance { class_name, .. }
                if crate::value::attribute_class::is_composed_meta_object(value)
                    || is_how_mixin_instance(value) =>
            {
                self.types.registry()
                    .user_method_overloads(class_name.as_str(), method_name)
                    .is_some_and(|defs| defs.iter().any(|def| !def.is_private))
            }
            _ => false,
        }
    }

    /// Dispatch unknown attribute traits to user-defined `trait_mod:<...>` subs,
    /// or raise X::Comp::Trait::Unknown if no handler is registered. Called at
    /// class registration for each `has` declaration that carries unknown traits.
    ///
    /// `pending_composes` collects, for every mixin whose `compose` hook must
    /// fire (see the call site below), which object it must fire on — either
    /// the attribute itself or the composing class's `.HOW` — instead of
    /// invoking it inline: `run_class_body` drains it once the whole class
    /// body has registered (#8845).
    pub(super) fn apply_attribute_traits(
        &mut self,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name_str: &str,
        owner: &str,
        pending_composes: &mut Vec<PendingAttrCompose>,
    ) -> Result<AttrCoreTraitEffects, RuntimeError> {
        // A trait handler sees the package being declared as `$*PACKAGE`
        // (AttrX::Mooish reads `$*PACKAGE.HOW`), as a method trait's does.
        if decl.unknown_traits.is_empty() {
            return self.apply_attribute_traits_inner(decl, attr_name_str, owner, pending_composes);
        }
        let saved_package_var = self.bind_trait_package(owner);
        let result = self.apply_attribute_traits_inner(decl, attr_name_str, owner, pending_composes);
        self.restore_trait_package(saved_package_var);
        result
    }

    fn apply_attribute_traits_inner(
        &mut self,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name_str: &str,
        owner: &str,
        pending_composes: &mut Vec<PendingAttrCompose>,
    ) -> Result<AttrCoreTraitEffects, RuntimeError> {
        let is_public = decl.is_public;
        let mut container_type = None;
        for (kind, trait_name, trait_arg) in &decl.unknown_traits {
            // `has $.x does Foo` — record the role so construction mixes it into
            // the attribute's value (its container does the role). Not a
            // `trait_mod:<does>` dispatch.
            let does = kind == "does";
            if does && !self.has_trait_mod_handler(crate::ast::var_does::HANDLER) {
                // A `my role` is registered under its declaration-site storage
                // name (ADR-0047, #9894); resolve the spelling here, where the
                // declaring scope's env binding is still visible.
                let role = self.lexical_env_remap_name(trait_name);
                self.types.registry_mut()
                    .class_attribute_does_roles
                    .entry((owner.to_string(), attr_name_str.to_string()))
                    .or_default()
                    .push(role);
                continue;
            }
            if kind == "will"
                && trait_name == crate::ast::will_complain::COMPLAIN
                && let Some(block) = trait_arg
            {
                let block = self.eval_decl_trait_arg(block)?;
                self.declare_attribute_complaint(owner, attr_name_str, block);
                continue;
            }
            // `is box_target` is CORE's own attribute trait. The declaration
            // site already recorded it (`runtime::box_target`); no handler runs.
            if kind == "is" && trait_name == "box_target" {
                continue;
            }
            let trait_mod_name = format!("trait_mod:<{}>", kind);
            // The trait multi may be declared in an ENCLOSING package's body:
            // META6 declares `multi sub trait_mod:<is>(Attribute, Optionality
            // :$specification!)` in `class META6`'s own body and uses it inside
            // nested classes (current_package "META6::Support"). Multi lookup
            // probes current_package + GLOBAL only, so walk up the package
            // chain to the nearest package that has a handler and dispatch as
            // that package.
            let mut dispatch_pkgs = self.trait_handler_packages(&trait_mod_name);
            let registry_handler = !dispatch_pkgs.is_empty();
            // A `&trait_mod:<is>` a custom `sub EXPORT` installed (Trait::Env)
            // is a handler too, though no registry row names it.
            if !registry_handler && self.imported_trait_dispatcher(&trait_mod_name).is_some() {
                dispatch_pkgs.push(self.current_package());
            }
            let has_handler = !dispatch_pkgs.is_empty();
            if has_handler {
                // Reuse the Attribute meta-object across every trait applied to
                // this attr, and store it in the registry: instance attrs are a
                // shared cell, so whatever the trait sub does to `$a`
                // (`$a does NamedAttribute; $a.json-name = $v` — JSON::Name)
                // lands in this object, and `^attributes` serves it back.
                let attr_key = (owner.to_string(), attr_name_str.to_string());
                let attr_obj = if let Some(existing) = self
                    .types.registry()
                    .class_attribute_trait_objects
                    .get(&attr_key)
                    .cloned()
                {
                    existing
                } else {
                    let fresh = self.make_trait_attribute_object(attr_name_str, owner, decl);
                    self.types.registry_mut()
                        .class_attribute_trait_objects
                        .insert(attr_key, fresh.clone());
                    fresh
                };
                let trait_arg_val = if let Some(arg_expr) = trait_arg {
                    Some(self.eval_decl_trait_arg(arg_expr)?)
                } else {
                    None
                };
                // A parameterized role may bind a value under the same name
                // as an attribute trait (XML::Class[xml-element => ...] with
                // `is xml-element`).  That binding can be a type object due
                // to its declared constraint, but it is still a role argument
                // rather than a trait type and must not turn named dispatch
                // into positional dispatch.
                let mut role_owner = owner;
                let mut is_role_argument = false;
                loop {
                    if self
                        .types.registry()
                        .class_role_param_bindings
                        .get(role_owner)
                        .is_some_and(|bindings| bindings.contains_key(trait_name))
                    {
                        is_role_argument = true;
                        break;
                    }
                    let Some((outer, _)) = crate::qualified::split_qualified(
                        crate::qualified::known_symbol(role_owner),
                    )
                    .map(|(head, tail)| (head.as_str(), tail.as_str())) else {
                        break;
                    };
                    role_owner = outer;
                }
                let type_obj = (!is_role_argument)
                    .then(|| self.resolve_type_object(trait_name))
                    .flatten();
                let mut args = vec![attr_obj];
                if kind == "will" {
                    // `will name { ... }` passes the block positionally and
                    // the trait name as a named argument:
                    // `trait_mod:<will>($attr, { ... }, :name)`. A `will`
                    // trait without a block keeps the named-only spelling.
                    if let Some(arg_val) = trait_arg_val {
                        args.push(arg_val);
                    }
                    args.push(Value::pair(trait_name.clone(), Value::TRUE));
                } else if let Some(type_val) = type_obj {
                    args.push(type_val);
                    if let Some(arg_val) = trait_arg_val {
                        args.push(arg_val);
                    }
                } else {
                    let named_val =
                        Value::pair(trait_name.clone(), trait_arg_val.unwrap_or(Value::TRUE));
                    args.push(named_val);
                }
                // `$a does SomeRole` inside the trait produces a Mixin wrapper
                // bound only to the trait sub's local `$a` — arm the same
                // writeback DoesVar uses for `&sub` trait targets (see
                // registration_sub.rs) and store the captured Mixin as this
                // attribute's meta-object, so the mixin's methods/values
                // survive to `^attributes` (JSON::Name's `is json-name`).
                let saved_wb_key = self.types.trait_capture.key.take();
                self.types.trait_capture.key =
                    Some(MetaNs::AttrTrait.owned_key_pair_for_strs(owner, attr_name_str));
                let saved_attr_wb_value = self.types.trait_capture.attr_value.take();
                let saved_pkg = self.current_package();
                let mut call_result = Ok(Value::NIL);
                for pkg in &dispatch_pkgs {
                    if *pkg != saved_pkg {
                        self.set_current_package(pkg.clone());
                    }
                    call_result = self.at_trait_time(|interp| {
                        match interp.try_imported_trait_mod(&trait_mod_name, &args) {
                            Some(result) => result,
                            None if registry_handler => {
                                interp.call_function(&trait_mod_name, args.clone())
                            }
                            None => Err(RuntimeError::new(format!(
                                "Cannot resolve caller {trait_mod_name}"
                            ))),
                        }
                    });
                    self.set_current_package(saved_pkg.clone());
                    if !matches!(&call_result, Err(err) if Self::is_trait_mod_no_candidate(err)) {
                        break;
                    }
                }
                self.types.trait_capture.key = saved_wb_key;
                // The attribute's OWN resulting mixin (from `$attr does
                // SomeRole` specifically, never from a `$class.HOW` mixin
                // elsewhere in the same handler — see
                // `TraitWritebackCapture::attr_value`'s doc comment), cached as
                // this attribute's `^attributes` meta-object. Read before the
                // `compose` hook call below, which can itself perform further
                // `does` mixins and would otherwise overwrite this slot.
                let attr_mixin_val = std::mem::replace(
                    &mut self.types.trait_capture.attr_value,
                    saved_attr_wb_value,
                );
                // Store the attribute's own mixin BEFORE the `compose` hook
                // below runs, not after: `compose` (AttrX::Lazy's
                // `LazyAttributeContainerHOW.compose`, among others) typically
                // reads `type.^attributes` right away to find attributes that
                // did a role the trait just mixed in (`$attr does
                // LazyAttribute`), and `^attributes` serves this very
                // registry entry (`make_attribute_object`'s `stored` lookup).
                // Storing it only after `compose` returned left `^attributes`
                // seeing the pre-mixin object while `compose` ran, so a
                // `.grep(LazyAttribute)` inside `compose` always came back
                // empty and the lazy accessor was never installed (#8815).
                //
                // It is also, independently, one of the two places a
                // `compose` hook itself can live (Attribute::Lazy's `Builder`
                // role: `$attr does Builder[$block]`, with no `$class.HOW`
                // involved at all -- real Rakudo's `Attribute` has a native
                // no-op `compose(Mu $package)` that every attribute's own
                // mixed-in override polymorphically replaces). Queue it the
                // same deferred way as the `$class.HOW` mixin below, so
                // `run_pending_attr_composes` fires it once the whole class
                // body has registered.
                if let Some(attr_mixin_val) = &attr_mixin_val {
                    self.types.registry_mut().class_attribute_trait_objects.insert(
                        (owner.to_string(), attr_name_str.to_string()),
                        attr_mixin_val.clone(),
                    );
                    if self.mixin_has_compose_hook(attr_mixin_val) {
                        pending_composes.push(PendingAttrCompose::Attribute(
                            owner.to_string(),
                            attr_name_str.to_string(),
                        ));
                    }
                }
                if let Some(mixin_val) = self.types.trait_capture.value.take() {
                    // Attribute traits may compose a role whose `compose`
                    // method edits the declaring class's method table. This
                    // is how AttrX::Lazy installs its lazy accessor: a role is
                    // mixed into `$class.HOW`, then its compose hook is
                    // called with the owning class. `mixin_val` is whichever
                    // `does` ran LAST in the handler, not necessarily the
                    // attribute's own value -- see `attr_mixin_val` above for
                    // that (and for the direct-on-the-attribute mechanism).
                    // Only a `$class.HOW` mixin belongs here: an
                    // attribute-own mixin was already queued above, and
                    // queuing it again here (it can also be `mixin_val` when
                    // no HOW `does` followed it in the same handler) would
                    // fire its `compose` hook twice.
                    if let Some(how_owner) = Self::how_target_from_value(&mixin_val)
                        && self.mixin_has_compose_hook(&mixin_val)
                    {
                        // Do NOT call `compose` here: at this point in the
                        // class-body walk, statements after this `has`
                        // declaration (in particular later `method`
                        // declarations) have not registered yet, so a
                        // `compose` hook that inspects
                        // `type.^private_method_table`/`.^method_table`
                        // (AttrX::Lazy's conflict/existence checks) sees an
                        // incomplete class -- source-order-sensitive, unlike
                        // Rakudo (#8845). Queue the owner instead; the caller
                        // (`run_class_body`) drains this once every
                        // class-body statement has run, re-reading the
                        // owner's current HOW from the registry so a compose
                        // that runs after further mixins still sees the
                        // fully-composed HOW.
                        pending_composes.push(PendingAttrCompose::How(how_owner));
                    }
                }
                // Raku dispatches `trait_mod:<is>` as an ordinary multi: the
                // built-in candidates and any user-declared one (e.g.
                // Test.rakumod's own `trait_mod:<is>(Routine:D $r,
                // :$test-assertion!)`, exported into scope by `use Test`)
                // share one multi, so a user candidate whose signature does
                // not match THIS trait's shape simply does not claim it --
                // dispatch falls through to the unknown-trait diagnosis
                // below, exactly like the sibling variable-trait path
                // (`is_trait_mod_no_candidate`, `vm_var_trait_ops.rs`,
                // `news/2026-08/user-trait-mod-does-not-consume-every-trait.md`).
                // An error raised from *inside* a handler that DID match is a
                // real error and still propagates.
                match call_result {
                    Ok(_) => continue,
                    // CORE mixes the role into the attribute's container.
                    Err(err) if does && Self::is_trait_mod_no_candidate(&err) => {
                        let mut args = args.into_iter();
                        let (attribute, role) = (args.next(), args.next());
                        self.apply_trait_mod_does(
                            attribute.unwrap_or(Value::NIL),
                            role.unwrap_or(Value::NIL),
                        )?;
                        continue;
                    }
                    Err(err) if Self::is_trait_mod_no_candidate(&err) => {}
                    Err(err) => return Err(err),
                }
            }
            // `has $.x is Buf` names the container of the attribute, which
            // starts out as that type object, an initializer or not.
            if kind == "is"
                && trait_arg.is_none()
                && decl.sigil == '$'
                && let Some(type_obj) = self.scalar_container_trait_type(trait_name)
            {
                container_type = Some(type_obj);
                continue;
            }
            if kind == "is" && trait_name == "leading_docs" {
                continue;
            }
            return Err(super::unknown_traits::unknown_trait_error(kind, trait_name, "an attribute"));
        }
        // A handler that re-dispatched to CORE's `:rw` / `:built` candidates
        // left the result on the attribute's meta-object.
        let mut effects = self
            .types.registry()
            .class_attribute_trait_objects
            .get(&(owner.to_string(), attr_name_str.to_string()))
            .map(|obj| {
                if let Some(type_obj) = &container_type {
                    super::attribute_core_traits::record_core_default(obj, type_obj);
                }
                AttrCoreTraitEffects::read(obj, is_public)
            })
            .unwrap_or_default();
        if container_type.is_some() {
            effects.default = container_type;
        }
        Ok(effects)
    }

    /// The type `name` names in an `is NAME` trait: a declared one or a CORE
    /// one.
    // Cost: O(1) lookups.
    fn scalar_container_trait_type(&self, name: &str) -> Option<Value> {
        self.resolve_type_object(name).or_else(|| {
            crate::known_types::is_known_type_constraint(name)
                .then(|| {
                    let canonical = crate::known_types::buf_type_alias(name)
                        .filter(|_| !name.starts_with("utf"));
                    Value::package(Symbol::intern(canonical.unwrap_or(name)))
                })
        })
    }
}

/// Map an attribute's `is required` state to the value `.required` reports:
/// `Mu` (not required), `1` (bare `is required`), or the reason string
/// (`is required("reason")`).
fn required_meta_value(is_required: &Option<Option<String>>) -> Value {
    match is_required {
        None => Value::package(crate::sym!("Mu")),
        Some(None) => Value::int(1),
        Some(Some(reason)) => Value::str(reason.clone()),
    }
}

/// Whether `value` is an instance of a mixin class (`Class+{R}`): a HOW of
/// a user class that `does R` reblessed rather than wrapped.
// Cost: O(len of the class name).
pub(crate) fn is_how_mixin_instance(value: &Value) -> bool {
    matches!(value.view(), ValueView::Instance { class_name, .. } if class_name.as_str().contains("+{"))
}

/// Whether `value` is a HOW with a role mixed in: a `Mixin` wrapper, or the
/// instance of a mixin class.
// Cost: O(len of the class name).
pub(crate) fn is_how_with_role_mixed_in(value: &Value) -> bool {
    matches!(value.view(), ValueView::Mixin(..)) || is_how_mixin_instance(value)
}

/// The private attributes of `Exception`, which every exception class
/// inherits: the VM's exception and the backtrace. mutsu keeps both on the
/// raised error itself, so no instance has a slot for them.
// Cost: O(1).
fn exception_attribute_objects() -> Vec<Value> {
    ["ex", "bt"]
        .iter()
        .map(|name| {
            crate::runtime::attribute_identity::make_builtin_attribute_object(name, "Mu", "Exception")
        })
        .collect()
}

/// The type of an `@` or `%` attribute that holds `inner`: the class an
/// `is Array` trait names as its `container`, or the role of its sigil.
// Cost: O(n), n = length of the names.
fn aggregate_type_name(sigil: char, container: Option<&str>, inner: Option<&str>) -> String {
    let container = match (container, sigil) {
        (Some(written), _) if written.contains('[') => return written.to_string(),
        (Some(name), _) => name,
        (None, '@') => "Positional",
        (None, _) => "Associative",
    };
    let Some(inner) = inner else {
        return container.to_string();
    };
    match crate::ast::keyed_hash::split(inner) {
        Some((value, key)) => format!("{container}[{value},{key}]"),
        None => format!("{container}[{inner}]"),
    }
}
