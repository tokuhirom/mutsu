//! `Metamodel::*HOW` methods, part 2 (ADR-11276 slice 3G): one Interpreter method per
//! metamethod. The rows that reach them are `method_table/ctors_mop/class_how.rs`.

use super::*;

impl Interpreter {
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_refinee(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            // A user subset's base, or a builtin subset's (`UInt` refines `Int`).
            let Some(base) = self
                .types.registry()
                .subsets
                .get(&name)
                .map(|subset| subset.base.clone())
                .or_else(|| {
                    crate::value::signature::builtin_subset_base(&name).map(str::to_string)
                })
            else {
                let how = self.dispatch_how(&args[0], &[])?;
                let how_name = match how.view() {
                    ValueView::Instance { class_name, .. } => class_name.resolve(),
                    _ => "Mu".to_string(),
                };
                return Err(crate::runtime::did_you_mean::method_not_found(
                    "refinee", &how_name,
                ));
            };
            Ok(Value::package(Symbol::intern(&base)))
    }

        // `$obj.^mixin_base`: the type a role mixin was composed onto
        // (`(A | B) but R` -> Junction). MUGS::Util::StructureValidator's
        // `Optional.ACCEPTS` delegates to it.
        // Cost: O(k) + the base's `.WHAT`, k = number of mixin override keys.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_mixin_base(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            if let ValueView::Mixin(inner, mixins) = args[0].view() {
                return self.mixin_base_what(inner, mixins, &[]);
            }
            let how = self.dispatch_how(&args[0], &[])?;
            let how_name = match how.view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => "Mu".to_string(),
            };
            Err(crate::runtime::did_you_mean::method_not_found(
                "mixin_base",
                &how_name,
            ))
    }

    // Cost: O(n + v), n = type name bytes, v = declared version value size.
    pub(crate) fn mop_ver(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `PseudoStash` is the one core class 6.e redefines: its
            // version is the revision that defines it (`CORE::v6e::PseudoStash`,
            // or a stash 6.e code built).
            if let Some(is_6e) = args.first().and_then(crate::runtime::methods_call_dispatch::pseudo_stash_revision) {
                return Ok(Value::str_from(if is_6e { "6.e" } else { "6.c" }));
            }
            let name = self.mop_receiver_owner(&args[0]);
            if matches!(
                self.types.registry().package_kinds.get(&name),
                Some(crate::ast::PackageKind::Package)
            ) {
                return Err(RuntimeError::meta_method_not_found("ver", &name));
            }
            // The class a role is punned to has the version of the language,
            // whatever the role declares.
            // Its storage name is `R\0pun<id>`, or `R[Int]` for an object of it.
            let of_role = match super::role_plain_pun::plain_role_pun_source(&name) {
                Some(_) => true,
                None => {
                    !matches!(args[0].view(), ValueView::Package(_) | ValueView::ParametricRole { .. })
                        && self.types.is_role(name.split('[').next().unwrap_or(&name))
                }
            };
            if of_role
            {
                let letter = self.mop_language_revision(args)?.to_string_value();
                return Ok(Value::str(format!("6.{letter}")));
            }
            if let Some(meta) = self.types.type_metadata.get(&name)
                && let Some(value) = meta.get("ver").cloned()
            {
                return Ok(Self::version_from_value(value));
            }
            // Core-setting language versions surface as plain Strs
            // (`Int.^ver.WHAT` is Str in Rakudo); only a declared
            // `:ver(...)` adverb (the type_metadata path above) is a
            // real Version object.
            if let Some(subset) = self.types.registry().subsets.get(&name) {
                return Ok(Value::str(subset.version.clone()));
            }
            if name == "Grammar" {
                return Ok(Value::str_from("6.e"));
            }
            // Core setting types report the language version they were
            // declared in (`Int.^ver` is v6.c). Checked before the class
            // registry so an add_method stub for a builtin doesn't turn
            // this into Mu.
            if Self::is_builtin_type(&name) {
                return Ok(Value::str_from("6.c"));
            }
            // A class/module/role/enum with no declared version: `.^ver` is
            // `Mu` (an undefined type object), not an error -- matching
            // Rakudo. Reached e.g. when the `:ver(...)` adverb is an
            // expression mutsu does not evaluate at registration
            // (`unit class C:ver($?DISTRIBUTION.meta<ver>)`), or a plain
            // unversioned declaration.
            // TODO: evaluate expression-form `:ver(...)` adverbs at class
            // registration and store the result in type_metadata.
            if self.types.registry().classes.contains_key(&name)
                || self.types.registry().roles.contains_key(&name)
                || self.types.registry().enum_types.contains_key(&name)
                || self.types.registry().package_kinds.contains_key(&name)
            {
                return Ok(Value::package(crate::sym!("Mu")));
            }
            Err(RuntimeError::meta_method_not_found("ver", &name))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_auth(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            // A bare `package` uses PackageHOW, which has no `.^auth`.
            if matches!(
                self.types.registry().package_kinds.get(&name),
                Some(crate::ast::PackageKind::Package)
            ) {
                return Err(RuntimeError::meta_method_not_found("auth", &name));
            }
            // A type with no declared `:auth` has an empty-string auth
            // (`class C {}; C.^auth` eq ""), so default to "" rather than
            // throwing -- same shape as `.^api` below.
            if let Some(value) = self
                .types
                .type_metadata
                .get(&name)
                .and_then(|meta| meta.get("auth").cloned())
            {
                return Ok(Value::str(value.to_string_value()));
            }
            Ok(Value::str(String::new()))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_api(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            // A bare `package` uses PackageHOW, which has no `.^api`.
            if matches!(
                self.types.registry().package_kinds.get(&name),
                Some(crate::ast::PackageKind::Package)
            ) {
                return Err(RuntimeError::meta_method_not_found("api", &name));
            }
            // A declared `:api(...)` is stored in type_metadata; a type with no
            // `:api` has an empty-string api in Rakudo (`class C {}; C.^api` eq
            // ""), so default to "" rather than throwing.
            if let Some(value) = self
                .types
                .type_metadata
                .get(&name)
                .and_then(|meta| meta.get("api").cloned())
            {
                return Ok(Value::str(value.to_string_value()));
            }
            Ok(Value::str(String::new()))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_isa(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `.^isa` answers with an Int 1/0 (Rakudo surfaces the nqp
            // boolean directly), not a Bool.
            // Allow calling .^isa on an instance: use the instance's class.
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                ValueView::RakuAst(node) => node.class.printed_name().to_string(),
                // Concrete builtin values do not have a Package view, but
                // their dispatch owner chain carries the same nominal
                // ancestry as the corresponding type object.  Use that
                // chain instead of treating every concrete receiver as an
                // unrelated type.
                _ => self.mop_receiver_owner(&args[0]),
            };
            let other_name = match args[1].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                ValueView::RakuAst(node) => node.class.printed_name().to_string(),
                _ => return Ok(Value::int(0)),
            };
            // Nothing derives from a role, not even the role itself.
            if matches!(args[1].view(), ValueView::Package(_))
                && self.types.is_role_type_name(other_name.split('[').next().unwrap_or(&other_name))
            {
                return Ok(Value::int(0));
            }
            let is_same = class_name == other_name;
            if is_same {
                return Ok(Value::int(1));
            }
            let class_resolved = class_name;
            let other_resolved = other_name;
            if class_resolved.starts_with("RakuAST::")
                && other_resolved.starts_with("RakuAST::")
            {
                return Ok(Value::int(crate::rakuast::type_object_isa(
                    &class_resolved,
                    &other_resolved,
                ) as i64));
            }
            // Clone the base out per step so the registry read guard never spans
            // iterations (recursive read locks may deadlock).
            if let Some(mut base) = self
                .types.registry()
                .subsets
                .get(&class_resolved)
                .map(|s| s.base.clone())
            {
                loop {
                    if base == other_resolved {
                        return Ok(Value::int(1));
                    }
                    let Some(parent_base) =
                        self.types.registry().subsets.get(&base).map(|s| s.base.clone())
                    else {
                        break;
                    };
                    if parent_base == base {
                        break;
                    }
                    base = parent_base;
                }
            }
            let mro = self.types.class_mro(&class_resolved);
            if mro.iter().any(|p| p.as_str() == other_resolved) {
                return Ok(Value::int(1));
            }
            // A concrete built-in value (`$x.VAR`, a `Scalar`) has no class
            // entry of its own; its ancestry is the chain `.^mro` reports.
            let chain = self.classhow_mro_names_without_does_roles(&args[0]);
            Ok(Value::int(
                chain.iter().any(|p| p.as_str() == other_resolved) as i64
            ))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_mro(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let mut include_roles = false;
            let mut include_concretizations = false;
            for arg in &args[1..] {
                match arg.view() {
                    ValueView::Pair(k, v) if k == "roles" => {
                        include_roles = v.truthy();
                    }
                    ValueView::Pair(k, v) if k == "concretizations" => {
                        include_concretizations = v.truthy();
                    }
                    _ => {}
                }
            }
            if include_roles || include_concretizations {
                let mro = self.classhow_mro_with_roles(&args[0], include_concretizations)?;
                Ok(Value::array(mro))
            } else {
                let mro = self.classhow_mro_names_without_does_roles(&args[0]);
                let mut values = self.mro_names_to_values(mro)?;
                // The head of an MRO is the invocant's own type object
                // (`C.^mro[0] === C`, `$o.^mro[0] === $o.WHAT`). Naming it
                // by the class name is only equivalent while the name has
                // exactly one type object behind it — it does not for a
                // role that has been punned (`R.new`: the name `R` is the
                // role *group*, while the instance's type is the punned
                // class) nor for a role-mixed value (`(1 but R)`, whose
                // type is `Int+{R}`, not `Int`). Take the type object from
                // `.WHAT`, which already answers all three correctly.
                let mut head_levels = 1;
                if !matches!(args[0].view(), ValueView::Package(_))
                    && !values.is_empty()
                {
                    let what = self.dispatch_what(&args[0], Vec::new())?;
                    // A sub declared `--> T` is no mixin, but its type is one
                    // (`Sub+{Callable[T]}`) on top of the named type.
                    let own_level = usize::from(
                        !what.is_mixin_value() || matches!(args[0].view(), ValueView::Mixin(..)),
                    );
                    let below = self.mixin_type_levels_below(&what);
                    head_levels += below.len();
                    values.splice(..own_level, std::iter::once(what).chain(below));
                }
                // A role mixed in again is a layer of its own (#20004): each
                // inner layer is an MRO level of its own between the head and
                // the base type (`Int+{R}+{R}`, `Int+{R}`, `Int`, ...).
                if matches!(args[0].view(), ValueView::Mixin(..)) {
                    let (core, layers) = crate::value::peel_mixins(&args[0]);
                    let mut inner_levels = Vec::new();
                    let mut level = (*core).clone();
                    for layer in &layers[..layers.len().saturating_sub(1)] {
                        level = Value::mixin_parts(std::sync::Arc::new(level), layer.clone());
                        let what = self.dispatch_what(&level, Vec::new())?;
                        inner_levels.extend(self.mixin_type_levels_below(&what).into_iter().rev());
                        inner_levels.push(what);
                    }
                    for (offset, what) in inner_levels.into_iter().rev().enumerate() {
                        values.insert((head_levels + offset).min(values.len()), what);
                    }
                }
                Ok(Value::array(values))
            }
    }

        // `Metamodel::TypePretense`: the chain a role type object pretends
        // to belong to. Rakudo mixes it into the three role metaclasses
        // only, so a `ClassHOW`/`EnumHOW`/`SubsetHOW` receiver must keep
        // throwing X::Method::NotFound. Ask the metaobject itself (the same
        // shape the `trusts` arm above uses) rather than re-deriving the
        // taxonomy, so a new HOW kind cannot silently gain the method.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_pretending_to_be(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // The receiver may be the role group (`R`), an individual
            // candidate's declaration-site key, or a curried role
            // (`R[Int]`, which arrives as a `ParametricRole` rather than a
            // `Package`). All three carry TypePretense; a class/enum/subset
            // does not.
            let type_name = match args[0].view() {
                ValueView::ParametricRole { base_name, .. } => base_name.resolve(),
                _ => self.mop_receiver_owner(&args[0]),
            };
            let base = type_name
                .split_once('[')
                .map_or(type_name.as_str(), |(base, _)| base);
            if !self.types.is_role_type_name(base) {
                let how = self.dispatch_how(&args[0], &[])?;
                let how_name = match how.view() {
                    ValueView::Instance { class_name, .. } => class_name.resolve(),
                    _ => "Mu".to_string(),
                };
                return Err(crate::runtime::did_you_mean::method_not_found(
                    "pretending_to_be",
                    &how_name,
                ));
            }
            Ok(Value::array(
                crate::runtime::types::ROLE_PRETENDS_TO_BE
                    .iter()
                    .map(|n| Value::package(Symbol::intern(n)))
                    .collect(),
            ))
    }

    /// The class of the metaobject of `target`, without what is mixed into it.
    // Cost: O(1) once the type's metaobject is made.
    pub(crate) fn metaclass_of(&mut self, target: &Value) -> Result<Symbol, RuntimeError> {
        let mut how = self.dispatch_how(target, &[])?;
        while let ValueView::Mixin(inner, _) = how.view() {
            let inner = inner.as_ref().clone();
            how = inner;
        }
        Ok(match how.view() {
            ValueView::Instance { class_name, .. } => class_name,
            _ => Symbol::intern("Metamodel::ClassHOW"),
        })
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_archetypes(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let invocant_name = self.mop_receiver_owner(&args[0]);
            let base_name = invocant_name
                .split_once('[')
                .map(|(base, _)| base)
                .unwrap_or(invocant_name.as_str());
            let is_role = self.types.registry().roles.contains_key(base_name);
            let is_subset = self.types.registry().subsets.contains_key(base_name);
            // A coercion type (`Str(Int)`) carries parens in its name. Use
            // the strict form check — a bare `contains('(')` also fires on
            // parens embedded in a where-clause of a `T{K}` key-typed hash
            // (`Associative[Str{subset ... where any("a", "b")}]`).
            let is_coercive = crate::runtime::types::is_coercion_constraint(&invocant_name);
            // A definite type (`Int:D` / `Int:U`) wraps its base type
            // (rakudo: nominal=False, nominalizable=True, definite=True).
            let is_definite = invocant_name.ends_with(":D") || invocant_name.ends_with(":U");
            // `T` of a `::T` capture stands for a type nobody has bound yet.
            let is_generic = !is_role
                && !is_subset
                && !self.types.registry().classes.contains_key(base_name)
                && crate::type_captures::is_capture(base_name)
                || (invocant_name.len() > base_name.len()
                    && crate::type_captures::mentions_capture(&invocant_name));
            // What the metaobject itself says; a wrapper (`Int:D`, `Str(Int)`)
            // and a capture have the flags read off their name alone.
            let how = if is_subset || is_coercive || is_definite || is_generic {
                None
            } else {
                Some(self.metaclass_of(&args[0])?)
            };
            let kind = how.map_or("", |how| how.as_str().trim_start_matches("Metamodel::"));
            let is_role = kind.contains("Role") || is_role && !is_definite && !is_coercive;
            let is_enum = kind == "EnumHOW";
            let is_subset = is_subset || kind == "SubsetHOW";
            let is_package = matches!(kind, "PackageHOW" | "ModuleHOW");
            // A class, a grammar, or a type of the program's own metaclass.
            let is_class =
                how.is_some() && !is_role && !is_enum && !is_subset && !is_package && kind != "NativeHOW";
            // In `HOW_FLAGS` order: composable, nominal, nominalizable,
            // generic, coercive, definite, inheritable, inheritalizable,
            // composalizable, parametric, augmentable.
            Ok(crate::builtins::method_table::shared_how_archetypes([
                is_role,
                // Classes, enums, and roles are nominal; subsets, coercion
                // types, and definite types are not (JSON::Unmarshal's
                // ClassLike subset — rakudo reports roles as nominal too).
                !is_subset && !is_coercive && !is_definite && !is_package,
                // Subsets, coercion types, and definite types can be
                // nominalized (^nominalize).
                is_subset || is_coercive || is_definite,
                is_generic,
                is_coercive,
                is_definite,
                is_class,
                is_role,
                is_enum,
                is_role,
                is_class || is_enum,
            ]))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_nominalize(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let invocant_name = self.mop_receiver_owner(&args[0]);
            let nominal = self.types.nominalize_type_name(&invocant_name);
            // A nominal type's metaobject has no such method.
            if nominal == invocant_name {
                let how = self.dispatch_how(&args[0], &[])?;
                let how = match how.view() {
                    ValueView::Instance { class_name, .. } => class_name.resolve().to_string(),
                    _ => "Metamodel::ClassHOW".to_string(),
                };
                return Err(super::methods_signature_errors::make_method_not_found_error(
                    "nominalize", &how, false,
                ));
            }
            Ok(Value::package(Symbol::intern(&nominal)))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_mro_unhidden(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let mut include_roles = false;
            let mut include_concretizations = false;
            for arg in &args[1..] {
                match arg.view() {
                    ValueView::Pair(k, v) if k == "roles" => {
                        include_roles = v.truthy();
                    }
                    ValueView::Pair(k, v) if k == "concretizations" => {
                        include_concretizations = v.truthy();
                    }
                    _ => {}
                }
            }
            if include_roles || include_concretizations {
                let mro = self.classhow_mro_with_roles(&args[0], include_concretizations)?;
                let filtered = self.filter_mro_unhidden(&args[0], mro);
                Ok(Value::array(filtered))
            } else {
                let mro = self.classhow_mro_unhidden_names(&args[0]);
                Ok(Value::array(self.mro_names_to_values(mro)?))
            }
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_can(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let invocant = &args[args.len() - 2];
            // The method name is always the last argument. When called via ^can,
            // the args may be [Package, target, method_name] due to Package insertion.
            let method_name = args.last().unwrap().to_string_value();
            let parent = self.asked_past_accessor(invocant, &method_name);
            let results =
                self.collect_can_methods_memo(parent.as_ref().unwrap_or(invocant), &method_name);
            Ok(Value::array(results))
    }

    /// [`Self::collect_can_methods`], memoized for a class receiver.
    ///
    /// rakudo's `.^can` hands back the class's own Method objects, the same
    /// ones every time; building them here (attribute map, Signature,
    /// callable) cost ~100k Ir per call (Red's `Red::Column.gist` asks
    /// `$model.HOW.^can("as")` for every column it renders). A class or
    /// instance receiver's answer is a function of (class, method) and the
    /// registry, so it is kept under the method generation, exactly like
    /// `.^lookup`'s (`classhow_lookup`). A mixin, an enum value or any other
    /// value but a plain scalar derives its owner from the value and is not memoized, and
    /// neither is a call while a multi of that name is still being declared.
    // Cost: O(1) amortized on a hit; `collect_can_methods`' cost on a miss.
    pub(crate) fn collect_can_methods_memo(&mut self, invocant: &Value, method_name: &str) -> Vec<Value> {
        let class_sym = match invocant.view() {
            ValueView::Package(name) => name,
            // An `Attribute` answers `DEPRECATED` from its own trait state.
            ValueView::Instance { class_name, .. }
                if !crate::value::attribute_class::is_attribute_class(class_name) =>
            {
                class_name
            }
            // Every value of a built-in scalar type has the methods of its
            // type, declared or not.
            _ => match invocant.builtin_scalar_type() {
                Some(class) => class,
                None => return self.collect_can_methods(invocant, method_name),
            },
        };
        // A built-in opaque value (an iterator) answers by its own shape: an
        // array-backed iterator is a `PredictiveIterator`, an unending one is
        // not, under one class name.
        if crate::builtins::method_table::opaque_owners_of(invocant).is_some() {
            return self.collect_can_methods(invocant, method_name);
        }
        if self.can_hides_pending_multi(invocant, method_name) {
            return Vec::new();
        }
        self.refresh_method_caches_for_generation();
        let key = (class_sym, Symbol::intern(method_name));
        if let Some(hit) = self.caches.classhow_can_cache.get(&key) {
            return hit.clone();
        }
        let found = self.collect_can_methods(invocant, method_name);
        // Collecting may itself register something; only an answer computed
        // at the current generation is stored.
        if self.types.registry().method_generation == self.caches.method_cache_generation {
            self.caches.classhow_can_cache.insert(key, found.clone());
        }
        found
    }
}
