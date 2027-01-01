//! In-place role mixin: Raku's `does` retags *the object*, not one variable.
//!
//! Rakudo implements `$obj does R` by creating the type `C+{R}` — a class that
//! inherits from `C` and composes `R` — and reblessing the object into it. Every
//! reference to that object then sees the mixin, which is exactly what
//! distinguishes `does` (mutating) from `but` (copying).
//!
//! mutsu's older mechanism wrapped the value in a `ValueRepr::Mixin`, which
//! cannot be shared by the object's other aliases. This module implements the
//! Rakudo mechanism for `Instance` values, whose type tag lives in the shared
//! `InstanceAttrs` node and so *can* be mutated in place. Non-instance values
//! (an `Int`, a `Str`) have no such node and keep the wrapper.

use super::*;
use crate::runtime::registration_class::ClassDeclModifiers;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {

    /// Ensure the mixin type `base+{roles}` is registered and return its name.
    /// `base` may itself already be a mixin type, in which case the new roles are
    /// appended to the ones it already composes (`C+{A}` + `B` -> `C+{A,B}`).
    pub(crate) fn ensure_mixin_class(
        &mut self,
        base_class: &str,
        new_roles: &[String],
    ) -> Result<String, RuntimeError> {
        self.ensure_mixin_class_with_args(base_class, new_roles, &[])
    }


    /// [`Self::ensure_mixin_class`] where some roles are parameterized:
    /// `role_args[i]`, when present, holds the evaluated arguments of
    /// `new_roles[i]` (a key from [`crate::runtime::types::role_mixin_class::parameterized_mixin_role_key`]),
    /// and the role is composed with them.
    // Cost: O(r) for r roles once the type exists; composing it the first
    // time is a class declaration.
    pub(crate) fn ensure_mixin_class_with_args(
        &mut self,
        base_class: &str,
        new_roles: &[String],
        role_args: &[Option<Vec<Value>>],
    ) -> Result<String, RuntimeError> {
        // The roles of *this* `does` are composed together into one new type, but
        // that type INHERITS from `base_class`. So a second `does` on an already
        // mixed-in object stacks a type on the previous one (`C+{A}+{B}`, exactly
        // how Rakudo names it) instead of re-composing everything side by side:
        // successive `does` calls are legal even when the roles declare the same
        // method (the later one wins), whereas one composition of both would be
        // X::Role::Composition::Conflict. A role the base already does gets a
        // level of its own too (`D does R; D.new but R` is `D+{R}`, and
        // `$o does R; $o does R` is `C+{R}+{R}`, as in Rakudo, #17890).
        // A role's own pun (`R.^pun`, the class named `R`) already is that
        // role: mixing it into its pun again adds nothing.
        let root = base_class.split("+{").next().unwrap_or(base_class);
        // A parametric role's pun is named `Box\0default[Any]` / `Box[Int]`.
        let root = root.split(['[', '\0']).next().unwrap_or(root);
        let is_pun_root = self.types.registry().roles.contains_key(root);
        let mut fresh: Vec<String> = Vec::new();
        let mut fresh_args: Vec<Option<Vec<Value>>> = Vec::new();
        for (i, role) in new_roles.iter().enumerate() {
            if is_pun_root && role == root {
                continue;
            }
            fresh.push(role.clone());
            fresh_args.push(role_args.get(i).cloned().flatten());
        }
        if fresh.is_empty() {
            return Ok(base_class.to_string());
        }
        // From the "already registered?" check below to the publication at
        // the end, no other thread composes a mixin type: it would otherwise
        // find this type registered but not yet composed (#18266).
        let _compose = super::mixin_compose_lock::MixinComposeGuard::acquire()?;
        let name = format!("{}+{{{}}}", base_class, fresh.join(","));
        let role_ids: Vec<Option<u64>> = fresh
            .iter()
            .map(|role| self.types.registry().roles.get(role).map(|r| r.role_id))
            .collect();
        let recomposed = self.types.registry().classes.contains_key(&name);
        if recomposed
            && self
                .types
                .published_mixins
                .lookup(&name)
                .is_none_or(|recipe| recipe.role_ids == role_ids)
        {
            // The type may have been composed before its base was declared
            // `is repr('CArray')` (a parse-time `CA[Str]` inside the class
            // body), so the REPR is carried on every request.
            if self.types.is_carray_repr_class(base_class) && !self.types.is_carray_repr_class(&name) {
                self.types.register_carray_class(&name);
            }
            return Ok(name);
        }
        // `register_class_decl` walks a single `parents` list and uses
        // `does_parents` only to tell which entries are composed roles rather
        // than inheritance parents, so the roles appear in both.
        let mut parents = vec![base_class.to_string()];
        parents.extend(fresh.iter().cloned());
        // A parameterized role's arguments arrive evaluated: they are handed
        // to the composition as literal declaration arguments, never re-read
        // from the key's text.
        let literal_args: Vec<Option<Vec<crate::opcode::DeclTraitArg>>> = std::iter::once(None)
            .chain(fresh_args.iter().map(|args| {
                args.as_ref().map(|args| {
                    args.iter()
                        .cloned()
                        .map(crate::opcode::DeclTraitArg::Literal)
                        .collect()
                })
            }))
            .collect();
        let parent_pre_args: Vec<Option<&[crate::opcode::DeclTraitArg]>> =
            literal_args.iter().map(|args| args.as_deref()).collect();
        let has_args = fresh_args.iter().any(Option::is_some);
        let language_version = crate::parser::current_language_version();
        let modifiers = ClassDeclModifiers {
            type_traits: None,
            is_grammar: false,
            class_is_rw: false,
            is_hidden: false,
            is_lexical: false,
            hidden_parents: &[],
            body_parents: &[],
            does_parents: &fresh,
            language_version: &language_version,
            is_stub: false,
            trusts: &[],
            own_attribute_names: &[],
            attr_decls: &[],
            attr_type_aliases: &[],
            method_name_chunks: &[],
            method_decls: &[],
            declared_static_names: &[],
            body_names: &Default::default(),
            nested_decl_names: &[],
            parent_pre_args: if has_args { &parent_pre_args } else { &[] },
            compiled_fns: &crate::opcode::CompiledFns::default(),
            body_plan: &[],
            is_hoisted_shell: crate::runtime::HoistedShell::No,
            traits_ran_in_shell: false,
        };
        // What a class declaration reports at compile time, a mixin reports
        // when it runs.
        self.register_class_decl(&name, &parents, modifiers)
            .map_err(|err| match err.exception.as_deref().map(Value::view) {
                Some(ValueView::Instance { class_name, .. })
                    if class_name.as_str() == "X::Comp::AdHoc" =>
                {
                    RuntimeError::typed_msg("X::AdHoc", err.message.clone())
                }
                _ => err,
            })?;
        // A mixin keeps its base's representation (rakudo: `CArray[Str].REPR`
        // is `CArray`), while a plain subclass does not, so the CArray REPR
        // is carried here rather than through inheritance.
        if self.types.is_carray_repr_class(base_class) {
            self.types.register_carray_class(&name);
        }
        self.compose_mixin_role_submethods(&name, &fresh);
        self.compose_mixin_class_how(&name)?;
        // A mixin type is synthesized, not written by the user: it must inherit
        // the base's accessor authority rather than claim its own. Marked
        // user-declared (which `register_class_decl` does for everything), a
        // `Parameter+{Query}` would answer `.named` with X::Method::NotFound,
        // because a built-in base contributes no *declared* attribute list.
        if !self.types.user_declared_classes.contains(base_class) {
            self.types.user_declared_classes.remove(&name);
        }
        // The object about to be reblessed may be reachable from other
        // threads, whose registries do not have this type (#11456).
        let body_lexicals: Vec<(String, Value)> = self
            .lexicals
            .package_lexicals.read()
            .get(&name)
            .map(|store| store.iter().map(|(k, v)| (k.clone(), v.clone())).collect())
            .unwrap_or_default();
        let recipe = crate::runtime::published_mixins::MixinRecipe {
            base: base_class.to_string(),
            roles: fresh,
            role_args: fresh_args,
            body_lexicals,
            role_ids,
        };
        if recomposed {
            self.types.published_mixins.republish(&name, recipe);
        } else {
            self.types.published_mixins.publish(&name, recipe);
        }
        Ok(name)
    }

    /// Compose the mixin type `class_name` into this interpreter's registry
    /// when another thread created it (see `crate::runtime::published_mixins`).
    /// Returns whether the type is registered afterwards. Called where an
    /// object's class name misses the registry.
    // Cost: O(1) when no mixin type was ever published or the name is
    // registered or not a mixin name; otherwise one class composition per
    // missing level of a stacked `C+{A}+{B}`.
    pub(crate) fn adopt_published_mixin(&mut self, class_name: &str) -> bool {
        // A type `new_type` minted on another thread (#17697).
        if self.adopt_published_minted_type(class_name) {
            return true;
        }
        if self.types.published_mixins.may_hold_pun(class_name) {
            return self.adopt_published_pun(class_name);
        }
        if !self.types.published_mixins.may_hold(class_name) {
            return false;
        }
        if self.types.registry().classes.contains_key(class_name) {
            return true;
        }
        let Some(recipe) = self.types.published_mixins.lookup(class_name) else {
            return false;
        };
        // Composing the type may itself resolve names; never start composing
        // the same type twice on one thread.
        if self.types.adopting_mixins.iter().any(|n| n == class_name) {
            return false;
        }
        // A stacked type inherits from the mixin type below it, which this
        // thread may not have either.
        if !self.types.registry().classes.contains_key(&recipe.base)
            && !crate::runtime::registration_class_decl::BUILTIN_PARENT_TYPES
                .contains(&recipe.base.as_str())
            && !self.adopt_published_mixin(&recipe.base)
        {
            return false;
        }
        if recipe
            .roles
            .iter()
            .any(|role| !self.types.registry().roles.contains_key(role))
        {
            return false;
        }
        // The creating thread already ran the role bodies of this
        // composition; Rakudo runs them once per composed type, not once per
        // thread. Mark them composed so the registration below skips them, and
        // bind the lexicals they left, whose scalars are cells shared with the
        // creator (#12825).
        for role in &recipe.roles {
            self.types.registry_mut()
                .composed_role_bodies
                .insert(format!("class:{class_name}:{role}"));
        }
        self.types.adopting_mixins.push(class_name.to_string());
        let composed =
            self.ensure_mixin_class_with_args(&recipe.base, &recipe.roles, &recipe.role_args);
        self.types.adopting_mixins.retain(|n| n != class_name);
        if !recipe.body_lexicals.is_empty() {
            self.lexicals.class_body_static_names.write(|t| {
    let marks = t.entry(class_name.to_string()).or_default();
    for (bare, _) in &recipe.body_lexicals {
        marks.insert(bare.clone());
    }
});
            self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(class_name.to_string()).or_default();
                for (bare, value) in recipe.body_lexicals {
                    store.insert(bare, value);
                }
            });
        }
        matches!(composed, Ok(name) if name == class_name)
    }

    /// Compose the parametric-role pun `class_name` (`Conc::Maybe[Any]`) into
    /// this interpreter's registry when another thread created it. The
    /// creating thread published the role and its type-object arguments; the
    /// same role declaration composes the same pun here.
    // Cost: O(1) when the name is registered or unpublished; otherwise one
    // pun composition.
    fn adopt_published_pun(&mut self, class_name: &str) -> bool {
        if self.types.registry().classes.contains_key(class_name) {
            return true;
        }
        let Some(recipe) = self.types.published_mixins.lookup_pun(class_name) else {
            return false;
        };
        if self.types.adopting_mixins.iter().any(|n| n == class_name)
            || !self.types.registry().roles.contains_key(&recipe.base_name)
        {
            return false;
        }
        let type_args: Vec<Value> = recipe
            .type_args
            .iter()
            .map(|n| Value::package(Symbol::intern(n)))
            .collect();
        self.types.adopting_mixins.push(class_name.to_string());
        // A recipe without type arguments is a plain role's pun.
        let composed = if type_args.is_empty() {
            self.ensure_plain_role_pun_class(&recipe.base_name)
        } else {
            self.ensure_parametric_role_pun_class_for(
                &recipe.base_name,
                &type_args,
                recipe.from_defaults,
            )
        };
        self.types.adopting_mixins.retain(|n| n != class_name);
        matches!(composed, Ok(Some(name)) if name == class_name)
    }


    /// `$obj does R` where `$obj` is a real object: rebless it into `C+{R}` in
    /// place. Returns `None` when the value is not an instance (an `Int`, a
    /// `Str`, an already-wrapped `Mixin`), leaving those to the wrapper path.
    ///
    /// Each role comes as `extract_role_application` gives it: its name, its
    /// arguments, and whether those are type arguments (`R[Int]`) rather than
    /// the initializer of the role's one public attribute (`R(5)`).
    pub(crate) fn does_rebless_instance(
        &mut self,
        left: &Value,
        roles: &[(String, Vec<Value>, bool)],
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = left.view()
        else {
            return Ok(None);
        };
        // The internal descriptor objects keep the wrapper path: their consumers
        // (`record_attr_container_mixin`, `set_var_meta_value`, the `.HOW`
        // persistence in `eval_does_values`) read the composed result's mixin map
        // rather than the object itself.
        const WRAPPER_ONLY_MARKERS: [&str; 3] = [
            "__mutsu_attr_container_owner",
            "__mutsu_how_target",
            "__mutsu_var_target",
        ];
        {
            let map = attributes.as_map();
            if WRAPPER_ONLY_MARKERS
                .iter()
                .any(|marker| map.contains_key(*marker))
            {
                return Ok(None);
            }
        }
        let base = class_name.resolve();
        // The mixin type inherits from the object's class, so the class has to be
        // something a declaration may name as a parent. `Attribute` is one: the
        // reblessed meta-object keeps answering its own methods (the
        // `Attribute` dispatch shape covers `Attribute+{R}`, see
        // `value::attribute_class`), and only rebless makes a role a trait
        // handler mixes in visible to the handler that called it (#13263).
        // `ObjAt` / `ValueObjAt` (what `.WHICH` answers) are the same: a value
        // class caches its identity object, and `$which does R` has to be seen
        // by every holder of it (ValueClass's `$!WHICH`).
        // Another built-in type with no registry entry keeps the wrapper path.
        if !self.types.registry().classes.contains_key(base.as_str())
            && !crate::runtime::registration_class_decl::BUILTIN_PARENT_TYPES
                .contains(&base.as_str())
            && base != "Attribute"
            && !matches!(base.as_str(), "ObjAt" | "ValueObjAt")
        {
            return Ok(None);
        }
        // The roles have to exist as *registered* roles for the class
        // declaration to compose them; a builtin-role name (`Positional`) has no
        // RoleDef, so those keep the wrapper path.
        if roles
            .iter()
            .any(|(name, _, _)| !self.types.registry().roles.contains_key(name))
        {
            return Ok(None);
        }
        // A parameterised mixin (`$o does R[Int]`, `$h does R[:reset]`) is
        // the type `C+{R[Int]}`, R composed with those arguments; an object
        // mixed with other arguments gets another type of the same name. An
        // initializer (`$o does R(5)`) is the value of the role's one public
        // attribute, which the mixed-in object holds like any other (#13528):
        // a `Parameter` a trait mutated keeps `HasMCPType($mcp-type)`'s value
        // that way.
        let mut initializers: Vec<(String, Value)> = Vec::new();
        let mut role_keys: Vec<String> = Vec::with_capacity(roles.len());
        let mut role_args: Vec<Option<Vec<Value>>> = Vec::with_capacity(roles.len());
        for (name, args, parametric) in roles {
            match (args.as_slice(), parametric) {
                ([], _) => {
                    self.check_role_mixed_in_bare(left, name)?;
                    role_keys.push(name.clone());
                    role_args.push(None);
                }
                ([value], false) => match self.types.role_single_public_attribute(name) {
                    Some(attr) => {
                        let value = self.role_supplied_attr_value(name, &attr, None, value)?;
                        initializers.push((attr.name, value));
                        role_keys.push(name.clone());
                        role_args.push(None);
                    }
                    None => return Ok(None),
                },
                (_, true) => {
                    role_keys.push(parameterized_mixin_role_key(name, args));
                    role_args.push(Some(args.clone()));
                }
                _ => return Ok(None),
            }
        }
        let role_names: Vec<String> = roles.iter().map(|(name, _, _)| name.clone()).collect();
        // `ensure_mixin_class` below composes each fresh role into the
        // synthesized `base+{roles}` type via `register_class_decl`, which
        // runs each role's deferred body exactly once per (class, role) --
        // there is no separate direct run here. A prior version of this
        // path also called `run_mixin_role_body` here, which duplicated
        // that run: a single `$obj does R` executed R's deferred body
        // TWICE (once from this call, once from the class composition
        // inside `ensure_mixin_class`), diverging from `raku` (see the
        // case table in
        // news/2026-08/role-composition-memo-key-raku-case-table.md).
        let mixin_class = self.ensure_mixin_class_with_args(&base, &role_keys, &role_args)?;
        let mixin_sym = Symbol::intern(&mixin_class);
        attributes.rebless(mixin_sym);
        // Lay the object out by the mixin type's own layout, which declares
        // the roles' attributes as well: seeded into the old class's layout
        // they would land outside it, and every accessor and `$!x` read of
        // the object would take the keyed path (and miss the call-site
        // caches, which only replay a fully laid-out object).
        if self.types.registry().classes.contains_key(mixin_class.as_str()) {
            let layout = self.native_ctor_plan(mixin_sym).layout.clone();
            attributes.with_map_mut(|map| {
                if map.layout().is_none_or(|l| l.id() != layout.id()) {
                    *map = map.relayout(layout);
                }
            });
        }
        let reblessed = Value::instance_sharing_cell(
            &attributes,
            mixin_sym,
            attributes.instance_id(),
        );
        // Seed the composed roles' own attributes. The object already exists, so
        // no constructor runs for them: give each declared attribute its default
        // (or the sigil-appropriate empty container) unless the object carries it
        // already.
        for name in &role_names {
            let registry = self.types.registry();
            if let Some(role) = registry.roles.get(name)
                && let Some(refused) = role.missing_required_attribute(|attr| {
                    initializers.iter().any(|(given, _)| *given == attr.name)
                })
            {
                return Err(refused);
            }
        }
        self.seed_mixin_role_attributes(&attributes, &role_names, &reblessed, &mixin_class)?;
        for (attr, value) in initializers {
            attributes.insert(attr.as_str(), value);
        }
        // The attributes of a class the roles inherit from start unset: rakudo
        // runs no default of theirs on an object that exists already.
        for attr in self.types.collect_class_attributes(&mixin_class) {
            if !attributes.contains_key(attr.name.as_str()) {
                let unset = self.unset_attr_value(attr.sigil, attr.type_constraint.as_deref());
                attributes.insert(attr.name.as_str(), unset);
            }
        }
        self.run_mixin_buildplan(&reblessed, &mixin_class)?;
        // 6.e runs a composed role's BUILD/TWEAK on the object it was mixed into.
        for name in &role_names {
            self.run_mixin_role_build(&reblessed, &attributes, name, &mixin_class)?;
        }
        Ok(Some(reblessed))
    }


    /// Copy the composed roles' submethods onto the mixin type.
    ///
    /// `register_class_decl` composes a role's submethods only under the 6.c
    /// class-declaration rule, but a *runtime* mixin brings them along whatever
    /// the language revision — `$fh does File::Temp::AutoUnlink` has to make the
    /// role's `submethod DESTROY` callable on `$fh`. The mixin type is the
    /// object's own class, so a submethod declared on it is found by ordinary
    /// resolution (submethods are only excluded when inherited).
    ///
    /// `BUILD`/`TWEAK` are left out: they run once, on the object being mixed
    /// into, via `run_mixin_role_build`.
    fn compose_mixin_role_submethods(&mut self, class_name: &str, role_names: &[String]) {
        let mut composed: Vec<(String, Vec<MethodDef>)> = Vec::new();
        for role_name in role_names {
            let Some(role) = self.types.registry().roles.get(role_name).cloned() else {
                continue;
            };
            for (method_name, defs) in role.methods.iter() {
                if method_name == "BUILD" || method_name == "TWEAK" {
                    continue;
                }
                let submethods: Vec<MethodDef> = defs
                    .iter()
                    .filter(|d| d.is_my)
                    .map(|d| {
                        let mut d = d.clone();
                        if d.original_role.is_none() {
                            d.original_role = d.role_origin.clone();
                        }
                        d.role_origin = Some(role_name.clone());
                        d
                    })
                    .collect();
                if !submethods.is_empty() {
                    composed.push((method_name.clone(), submethods));
                }
            }
        }
        if composed.is_empty() {
            return;
        }
        self.caches.clear_private_zeroarg_method_cache();
        let mut registry = self.types.registry_mut();
        if !registry.classes.contains_key(class_name) {
            return;
        }
        let owner = Symbol::intern(class_name);
        for (method_name, defs) in composed {
            let method_sym = Symbol::intern(&method_name);
            for def in defs {
                registry.push_user_method(owner, method_sym, def);
            }
        }
        drop(registry);
        // These submethods are added after register_class_decl has compiled the
        // synthesized mixin class, so compile the completed declaration once.
        self.compile_class_methods(class_name);
    }

    /// Run `eval`, the evaluation of an attribute's default, with `$_` being
    /// `topic`, what the attribute holds before it is initialized: the caller's
    /// topic is not in sight there (#25252).
    // Cost: O(1) beyond `eval`.
    pub(super) fn with_attr_topic<T>(
        &mut self,
        topic: Value,
        eval: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let name = crate::symbol::wk::topic();
        let around = self.env.get_sym(name).cloned();
        self.env.insert_sym(name, topic);
        let result = eval(self);
        match around {
            Some(value) => {
                self.env.insert_sym(name, value);
            }
            None => {
                self.env.remove_sym(name);
            }
        }
        result
    }

    /// What an attribute without a default holds.
    // Cost: O(1) expected.
    pub(super) fn unset_attr_value(&self, sigil: char, constraint: Option<&str>) -> Value {
        match sigil {
            '@' => Value::real_array(Vec::new()),
            '%' => Value::hash_with_data(Value::hash_arc(ValueMap::default())),
            _ => match constraint {
                Some(constraint) => {
                    Value::package(Symbol::intern(&self.attr_type_object_name(constraint)))
                }
                None if sigil == '&' => Value::package(crate::sym!("Callable")),
                None => Value::package(crate::symbol::wk::any()),
            },
        }
    }

    /// Give each newly composed role attribute its declared default on an
    /// already-constructed object.
    fn seed_mixin_role_attributes(
        &mut self,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        role_names: &[String],
        target: &Value,
        mixin_class: &str,
    ) -> Result<(), RuntimeError> {
        // A default may name the role's parameters (`role H[&f] { has &.g =
        // &f }`): they are bound as the mixin type composed them.
        let bindings = self.types.registry().get_role_param_bindings(mixin_class);
        // An attribute default may reference `self` (`has $.builder = "build_"
        // ~ self.base-name`, or simply another attribute's accessor). `target`
        // shares this same `attributes` cell, so an earlier attribute's value
        // -- inserted below -- is visible to a later default through `self`
        // without needing to re-bind it per attribute (contrast
        // `compose_role_on_value`'s wrapper path, which mixes into an
        // immutable map snapshot and must refresh `self` after every insert).
        let fixtures_mark = self.begin_scoped_invocant(target.clone());
        let result = (|| {
            for role_name in role_names {
                let Some(role) = self.types.registry().roles.get(role_name).cloned() else {
                    continue;
                };
                let saved_env = (role.captured_env.is_some()
                    || bindings.as_ref().is_some_and(|b| !b.is_empty()))
                .then(|| {
                    let saved = self.env.clone();
                    if let Some(captured) = role.captured_env.as_ref() {
                        for (k, v) in captured.iter() {
                            if !self.env.contains_key_sym(*k) {
                                self.env.insert_sym(*k, v.clone());
                            }
                        }
                    }
                    if let Some(bindings) = bindings.as_ref() {
                        for (name, value) in bindings {
                            self.env.insert(name.clone(), value.clone());
                        }
                    }
                    saved
                });
                // As in `compose_role_on_value`: a default reads the lexicals
                // and types of the role body, kept under the role.
                let mut saved_statics = Vec::new();
                if role.attributes.iter().any(|attr| attr.default.is_some()) {
                    self.inject_class_body_statics_saving(role_name, &mut saved_statics);
                }
                let mut refused = None;
                for attr in &role.attributes {
                    let attr_name = &attr.name;
                    // The mixin type's attribute has the default in the scope
                    // that the body ran in for this type.
                    let composed = self.types.registry().classes.get(mixin_class).and_then(|class| {
                        let mut own = class.attributes.iter();
                        own.find(|a| a.name == *attr_name && a.sigil == attr.sigil)
                            .cloned()
                    });
                    let composed = composed.unwrap_or_else(|| attr.clone());
                    let sigil = &attr.sigil;
                    // An attribute of the same name a class below the mixin
                    // declares is a separate attribute (#17890): as for a
                    // subclass shadowing its parent's, each declaring class
                    // keeps its own copy under `Class\0name`, and the bare key
                    // -- what the mixin type's accessor reads -- becomes the
                    // role's. Otherwise an existing value stays.
                    let shadowing: Vec<String> = if attributes.contains_key(attr_name.as_str()) {
                        let declaring: Vec<String> = self
                            .per_class_attrs_shared(mixin_class)
                            .iter()
                            .filter(|(owner, a)| a.name == *attr_name && owner != mixin_class)
                            .map(|(owner, _)| owner.clone())
                            .collect();
                        if declaring.is_empty() {
                            continue;
                        }
                        declaring
                    } else {
                        Vec::new()
                    };
                    if !shadowing.is_empty() {
                        let current = attributes.as_map().get(attr_name.as_str()).cloned();
                        if let Some(current) = current {
                            for owner in &shadowing {
                                let key = format!("{owner}\0{attr_name}");
                                if !attributes.contains_key(key.as_str()) {
                                    attributes.insert(key.as_str(), current.clone());
                                }
                            }
                        }
                    }
                    let constraint = self.get_attr_type_constraint(mixin_class, attr_name);
                    let unset = self.unset_attr_value(*sigil, constraint.as_deref());
                    let given = match &composed.default {
                        Some(arg) => {
                            let held = attributes.as_map().clone();
                            self.eval_attr_default_expr(
                                mixin_class,
                                Symbol::intern(mixin_class),
                                arg,
                                target,
                                &held,
                                crate::runtime::attr_build_defaults::AttrDeclScope::of(&composed),
                            )
                        }
                        None => Ok(unset),
                    };
                    let value = match given {
                        Ok(value) if matches!(sigil, '@' | '%') => {
                            self.role_default_container(role_name, attr, constraint, value)
                        }
                        Ok(value) if composed.default.is_some() => {
                            self.role_scalar_default(mixin_class, &composed, constraint.as_deref(), value)
                        }
                        given => given,
                    };
                    let value = match value {
                        Ok(value) => value,
                        Err(error) => {
                            refused = Some(error);
                            break;
                        }
                    };
                    let value = self.with_role_element_default(role_name, attr, value);
                    if !shadowing.is_empty() {
                        let key = format!("{mixin_class}\0{attr_name}");
                        attributes.insert(key.as_str(), value.clone());
                    }
                    attributes.insert(attr_name.as_str(), value);
                }
                self.restore_class_body_statics(saved_statics.into_iter());
                if let Some(saved) = saved_env {
                    self.env = saved;
                }
                if let Some(error) = refused {
                    return Err(error);
                }
            }
            Ok(())
        })();
        self.end_scoped_fixtures(fixtures_mark);
        result
    }

    /// Run a freshly composed role's `BUILD` / `TWEAK` submethods on the object.
    /// A submethod is not inherited, so it cannot be reached by an ordinary
    /// method call on the mixin type — run the role's own definition directly,
    /// with the object as the invocant. The role's parameters are bound as the
    /// mixin type composed them (`$h does R` over `role R[:$reset = True]`
    /// gives the submethod `$reset` = `True`, as its methods see it).
    // Cost: O(p) for the p role-parameter bindings, plus the submethod calls.
    fn run_mixin_role_build(
        &mut self,
        target: &Value,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        role_name: &str,
        mixin_class: &str,
    ) -> Result<(), RuntimeError> {
        let Some(role) = self.types.registry().roles.get(role_name).cloned() else {
            return Ok(());
        };
        let class_bindings: Option<std::sync::Arc<Vec<(String, Value)>>> = self
            .types.registry()
            .get_role_param_bindings(mixin_class)
            .filter(|bindings| !bindings.is_empty())
            .map(|bindings| std::sync::Arc::new(bindings.into_iter().collect()));
        for submethod in ["BUILD", "TWEAK"] {
            let Some(def) = role
                .methods
                .get(submethod)
                .and_then(|defs| defs.iter().find(|d| d.is_my))
                .cloned()
            else {
                continue;
            };
            let mut def = def;
            if def.role_param_bindings.is_none() {
                def.role_param_bindings = class_bindings.clone();
            }
            let (_, updated) = self.run_resolved_method_compiled_or_treewalk(
                role_name,
                role_name,
                submethod,
                def,
                attributes.to_map(),
                Vec::new(),
                Some(target.clone()),
            )?;
            attributes.commit_attrs(updated);
        }
        Ok(())
    }

    /// Type-check `value` against a constraint naming a `constant` bound to a
    /// mixin type object (`constant StrType = Str but Type; sub f(StrType:D $x)`).
    /// The constant names the type `Str+{Type}`, so a value matches when it
    /// matches the base type and does every mixed-in role; a `:D`/`:U` smiley
    /// constrains definiteness as usual. `None` when `constraint` names no such
    /// constant.
    // Cost: O(r), r = roles mixed into the constant's type object (one env
    // lookup for the name, then one role check each).
    pub(crate) fn mixin_type_constant_matches(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Option<bool> {
        let (name, smiley) = crate::runtime::types::strip_type_smiley(constraint);
        if crate::runtime::utils::is_known_type_constraint(name) {
            return None;
        }
        let bound = self.type_name_binding(name)?;
        let ValueView::Mixin(inner, overrides) = bound.view() else {
            return None;
        };
        let ValueView::Package(base) = inner.view() else {
            return None;
        };
        let roles: Vec<String> = overrides
            .keys()
            .filter_map(|k| k.strip_prefix("__mutsu_role__"))
            .map(str::to_string)
            .collect();
        let is_type_object = match value.view() {
            ValueView::Package(_) => true,
            ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Package(_)),
            _ => false,
        };
        match smiley {
            Some(":D") if is_type_object => return Some(false),
            Some(":U") if !is_type_object => return Some(false),
            _ => {}
        }
        if !self.type_matches_value(base.as_str(), value) {
            return Some(false);
        }
        Some(
            roles
                .iter()
                .all(|role| self.type_matches_value(role, value)),
        )
    }
}

/// The name a parameterized role takes inside a mixin type, and the
/// arguments that compose it: `$o does R[1, :x]` composes `R` with
/// `(1, :x)` and spells it `R[Int]` as rakudo does (a positional
/// argument by its type, a named one not at all; `R` when every argument
/// is named). The registry key carries the arguments' identity after a
/// NUL, so `R[1]` and `R[2]` are distinct types with the same name.
// Cost: O(a), a = the arguments (each one's `WHICH` key).
pub(crate) fn parameterized_mixin_role_key(role: &str, args: &[Value]) -> String {
    let positional: Vec<String> = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
        .map(crate::value::types::what_type_name)
        .collect();
    let mut key = if positional.is_empty() {
        format!("{role}[]")
    } else {
        format!("{role}[{}]", positional.join(","))
    };
    // The identity is hex-encoded so it never adds a `,`, `[` or `}` to
    // the mixin type's name, which is split on those.
    key.push('\u{0}');
    for arg in args {
        for byte in crate::value::which_key::value_which_key(arg).bytes() {
            key.push_str(&format!("{byte:02x}"));
        }
        key.push('.');
    }
    key
}

impl crate::runtime::type_state::TypeState {
    /// The registered mixin class of the type object `Class.^mixin(R)` /
    /// `(Class but R)` (a `Mixin` over a `Package`), by its `Class+{R}` name.
    /// The class of a lexical base (`my class C`) is registered under the
    /// base's mangled name, so the display name is matched, not built.
    /// `None` for any other value, or while the mixin class was not made.
    // Cost: O(c), c = registered classes.
    pub(crate) fn mixin_class_of_type_object(&self, value: &Value) -> Option<String> {
        let ValueView::Mixin(inner, _) = value.view() else {
            return None;
        };
        if !matches!(inner.as_ref().view(), ValueView::Package(_)) {
            return None;
        }
        let registry = self.registry();
        let word = value.nanbox_bits();
        if let Some((_, key)) = registry
            .mixin_class_by_type_object
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .get(&word)
            && registry.classes.contains_key(key.as_str())
        {
            return Some(key.clone());
        }
        let found = Self::mixin_class_by_display(&registry, value);
        if let Some(key) = &found {
            registry
                .mixin_class_by_type_object
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .insert(word, (value.clone(), key.clone()));
        }
        found
    }

    /// [`Self::mixin_class_of_type_object`] through the display-name index.
    // Cost: O(n) to render the display name, n = its chars; the index as there.
    fn mixin_class_by_display(
        registry: &crate::runtime::registry::Registry,
        value: &Value,
    ) -> Option<String> {
        let display = crate::value::types::what_type_name(value);
        // Cost: O(1) amortized: the display-name index is rebuilt (one scan of the
        // class table) only when the table's key set changed since it was built.
        let mut index = registry
            .mixin_display_index
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        if let Some(key) = index.1.get(display.as_str())
            && registry.classes.contains_key(key.as_str())
        {
            return Some(key.clone());
        }
        let stamp = registry.classes.key_generation();
        if index.0 != stamp {
            let mut rebuilt = HashMap::default();
            for key in registry.classes.keys() {
                if key.contains("+{") {
                    rebuilt
                        .entry(crate::value::user_facing_type_name(key).to_string())
                        .or_insert_with(|| key.clone());
                }
            }
            *index = (stamp, rebuilt);
            return index.1.get(display.as_str()).cloned();
        }
        None
    }

    /// Whether `class_name` is a routine meta-object class (`Method`,
    /// `Submethod`, `Regex`) or a synthesized mixin type over one
    /// (`Method+{R}` after `$method does R`, see [`crate::runtime::Interpreter::ensure_mixin_class`]):
    /// the object still carries the base's stored meta attributes, so `.wrap`,
    /// `.unwrap` and `CALL-ME` apply to it unchanged.
    // Cost: O(1) for the bare classes; O(d) for a mixin type, d = its MRO
    // length.
    pub(crate) fn is_method_object_class(&mut self, class_name: &str) -> bool {
        const BASES: [&str; 3] = ["Method", "Submethod", "Regex"];
        if BASES.contains(&class_name) {
            return true;
        }
        !self.user_declared_classes.contains(class_name)
            && self.registry().classes.contains_key(class_name)
            && self
                .class_mro(class_name)
                .iter()
                .any(|c| BASES.contains(&c.as_str()))
    }

    /// Whether the type `name` is a role, no class of the name beside it, that
    /// has a public attribute `attr` of its own or from a role it does.
    // Cost: O(r * a), r = the roles it does, a = the attributes of one.
    pub(crate) fn role_has_accessor(&self, name: &str, attr: &str) -> bool {
        // The pun of a parameterized role is registered under its name.
        if !name.contains('[') && self.user_declared_classes.contains(name) {
            return false;
        }
        let registry = self.registry();
        let mut open = vec![name.to_string()];
        let mut seen = std::collections::HashSet::new();
        while let Some(role) = open.pop() {
            let role = role.split('[').next().unwrap_or(&role).to_string();
            let Some(def) = registry.roles.get(role.as_str()) else {
                continue;
            };
            if def.attributes.iter().any(|a| a.is_public && a.name == attr) {
                return true;
            }
            if let Some(parents) = registry.role_parents.get(role.as_str())
                && seen.insert(role)
            {
                open.extend(parents.iter().map(ToString::to_string));
            }
        }
        false
    }

    /// `role`'s one public attribute, which `$obj does R(value)`
    /// initializes; `None` when it has none or several.
    // Cost: O(a), a = the role's attributes.
    fn role_single_public_attribute(&self, role: &str) -> Option<ClassAttributeDef> {
        let registry = self.registry();
        let mut public = registry.roles.get(role)?.attributes.iter().filter(|a| a.is_public);
        let attr = public.next()?;
        public.next().is_none().then(|| attr.clone())
    }
}
