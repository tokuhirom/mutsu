use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::AttrMap;
use crate::value::ValueView;

impl Interpreter {
    /// Returns `true` if `class_name` (and every user class in its MRO) can be
    /// default-constructed (`Foo.new(...)`) without running any user code:
    /// no BUILD/TWEAK/BUILDALL/custom-new and no custom per-attribute build
    /// closure, no native methods, and only public attributes that are either a
    /// `$`-scalar (optionally with a simple `type_matches_value`-checkable class
    /// constraint) or an untyped `@`/`%` without an `is Type` trait, none of
    /// them required or `where`-constrained. Parents must themselves be
    /// `Any`/`Mu`/`Cool` or another such simple class (so a plain inheritance
    /// chain like `Dog is Animal` still qualifies). Construction is then pure
    /// data: assign (sigil-coerced) named args to attributes and evaluate
    /// attribute defaults.
    pub(crate) fn is_native_default_constructible(&self, cn_resolved: &str) -> bool {
        self.is_native_default_constructible_with(cn_resolved, false)
    }

    /// [`Self::is_native_default_constructible`], optionally disregarding user
    /// `new` candidates: with `allow_user_new`, a class qualifies when the
    /// default constructor is the one that runs once no user `new` candidate
    /// accepts the call (see [`Self::user_new_declines`]).
    pub(crate) fn is_native_default_constructible_with(
        &self,
        cn_resolved: &str,
        allow_user_new: bool,
    ) -> bool {
        // A parametric type name (`Hash[Int,Str]`, `array[int]`) needs the
        // interpreter's parametric construction machinery -- except the pun of
        // a user parametric role whose type arguments are all type objects
        // (`R[Int].^pun`): its attribute constraints are substituted in the
        // plan (`role_bound_attribute_constraints`) and nothing else about its
        // construction reads the bindings.
        // A registered mixin class (`R[Int]+{M}`, what `.new` on a
        // `pun but M` type object builds) is judged by its root base: the
        // roles mixed onto it are vetted with the rest of the MRO below.
        let parametric_name = mixin_root_base(cn_resolved);
        if parametric_name.contains('[') && !self.role_pun_native_constructible(parametric_name) {
            return false;
        }
        // A `::`-namespaced name is allowed: built-in exception types
        // (`X::AdHoc`, `X::TypeCheck::Binding`) and user `A::B` classes are pure
        // attribute-bag data assembly just like a non-namespaced class, so they
        // pass through the same eligibility checks below. (§D state-ownership: the
        // VM constructs them natively instead of bouncing to `dispatch_new`.) The
        // exception-`message` materialization that the interpreter applies after
        // `dispatch_new` is reproduced at the native call sites via
        // `materialize_exception_message_in_result`, so behavior stays identical.
        if !self.types.registry().classes.contains_key(cn_resolved) {
            return false;
        }
        // A CArray-REPR class (a CArray mixin such as upstream NativeCall's
        // `CArray[Str]` included) gets its element storage from
        // `dispatch_new`'s REPR step (`install_carray_storage`).
        if self.types.is_carray_repr_class(cn_resolved) {
            return false;
        }
        // A grammar's built-in ancestors (`Grammar is Match is Capture`) are
        // not registered classes and declare nothing the default constructor
        // builds: a grammar instance is an instance of its class made an empty
        // `Match`, which
        // `dispatch_new` assembles the same way. (A `class M is Match` is not
        // a grammar and keeps its Match-shaped construction.)
        let grammar_bases = self.class_is_grammar(cn_resolved);
        let builtin_base = |name: &str| {
            matches!(name, "Any" | "Mu" | "Cool")
                || (grammar_bases && matches!(name, "Grammar" | "Match" | "Capture"))
        };
        // A same-named attribute redeclared across the hierarchy (Parent and Child
        // both `has $.x`) needs per-class private storage (`"Class\0attr"` keys),
        // which only the full constructor path builds. Such classes are rare, so
        // fall through to the interpreter rather than duplicate that logic here.
        {
            let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
            for cls in self.types.mro_readonly(cn_resolved) {
                if let Some(cd) = self.types.registry().classes.get(&cls) {
                    for attr in &cd.attributes {
                        if !seen.insert(attr.name.clone()) {
                            return false;
                        }
                    }
                }
            }
        }
        // A `has $.x does Role` attribute is allowed: the native builder mixes
        // the declared role(s) into the attribute value via the shared
        // `apply_attribute_does_role_mixins` helper (same approximation as the
        // full constructor), as a post-assembly phase.
        let mut has_attribute = false;
        // A built-in exception type (`X::AdHoc`, `X::TypeCheck::Binding`, ...) is
        // registered with NO declared attributes — its named constructor args
        // (`payload`, `got`, `expected`, ...) are stored as a generic attribute
        // bag via `is_attribute_buildable`'s undeclared-name `true` fallback, which
        // `build_native_default_instance` already honours identically to the
        // interpreter. So such a class is native-constructible even though
        // `has_attribute` stays false; track that here.
        let mut is_exception = false;
        // Every class of the MRO (past `Any`/`Mu`/`Cool`) is one the program
        // declared.
        let mut all_user_declared = true;
        // A Baggy/Setty class stores its elements in a QuantHash, which only
        // the full constructor builds (`construct_baggy_instance`).
        if self.types.class_does_baggy_or_setty(cn_resolved) {
            return false;
        }
        // `Mu.new` is `self.bless(|%attrinit)`: a class declaring (or
        // composing) its own `bless` must run it for `.new`, which only the
        // full constructor does (`dispatch_new_unallocated`).
        {
            let registry = self.types.registry();
            if self
                .types
                .mro_readonly(cn_resolved)
                .iter()
                .any(|cls| registry.user_method_overloads(cls, "bless").is_some())
            {
                return false;
            }
        }
        for cls in self.types.mro_readonly(cn_resolved) {
            if cls == "Exception" {
                is_exception = true;
            }
            if builtin_base(cls.as_str()) {
                continue;
            }
            // Single guard for the whole eligibility check (used by both the
            // class_def lookup and the nested parent contains_key — avoids a
            // same-thread recursive read lock). No user-code re-entry here.
            let registry = self.types.registry();
            let Some(class_def) = registry.classes.get(&cls) else {
                // A composed user role is in the MRO too; the class it is
                // composed into already carries its attributes and
                // submethods (see the `parents` check below).
                if native_ctor_composable_role(&registry, &cls) {
                    continue;
                }
                // Any other non-class entry — be conservative.
                return false;
            };
            // `TWEAK` and `BUILD` submethods are allowed: the native path
            // assembles the instance as usual (defaults first, matching the
            // interpreter's `.new` which also applies defaults before BUILD),
            // then runs the BUILD and TWEAK phases via the shared
            // `run_build_phase` / `run_tweak_phase` helpers (same ordering /
            // dispatch / `fail` semantics as the full constructor). A custom
            // `POPULATE` (replaces the whole build plan) or custom `new` still
            // fall through. A class with an unprovided `is required` or unset
            // class-typed attribute also falls through at build time (it may be
            // set by BUILD, which the conservative native path does not assume).
            let simple = registry.user_method_overloads(&cls, "POPULATE").is_none()
                && (allow_user_new
                    || (registry.user_method_overloads(&cls, "new").is_none()
                        // A `proto method new` owns the dispatch, body or not.
                        && registry.method_entry_proto(&cls, "new").is_none()))
                && class_def.native_methods.is_empty()
                // An `is built(Bool)` trait only flips whether an attribute is
                // assigned from a named arg — the native builder already honours
                // it through `is_attribute_buildable` in the named-arg loop (an
                // `is built(False)` attribute is simply skipped and then gets its
                // default in the fill loop), so it stays native. A MOP
                // `Attribute.set_build` closure, however, *replaces* plain data
                // assignment with user code and must run through the full
                // constructor.
                && !registry
                    .attribute_build_overrides
                    .keys()
                    .any(|(owner, _)| owner == &cls)
                // A composed user role is a `parents` entry too. Its
                // attributes, accessors and BUILD/TWEAK submethods are already
                // part of the class shape the native builder reads (the
                // composed attribute defs, `NativeCtorPlan::build_steps`); what
                // only the full constructor does for a role -- binding a
                // parametric role's type arguments, the Baggy/Setty storage --
                // is refused below and before the loop.
                && class_def.parents.iter().all(|p| {
                    builtin_base(p)
                        || registry.classes.contains_key(p)
                        || native_ctor_composable_role(&registry, p)
                        // The parametric role a pun is composed from: its type
                        // arguments are this class's bindings, vetted below.
                        || (registry.class_role_param_bindings.contains_key(&cls)
                            && p.split_once('[')
                                .is_some_and(|(base, _)| registry.roles.contains_key(base)))
                })
                && (!registry.class_role_param_bindings.contains_key(&cls)
                    || crate::runtime::methods_object_role_pun_ctor::role_bindings_native_ok(&registry, &cls, class_def))
                && class_def.attributes.iter().all(
                    |attr| {
                        let name = &attr.name;
                        let sigil = &attr.sigil;
                        // A constructible sigil/type shape:
                        // - `$`: a type constraint (if any) is validated by the
                        //   blanket `attribute_types.values().all(...)` check
                        //   below, which applies the exact same
                        //   `is_simple_native_ctor_constraint` /
                        //   `native_scalar_default` / `is_native_coercion_ctor_constraint`
                        //   test to every typed attribute regardless of sigil —
                        //   so a `$` attribute needs no separate gate here.
                        //   (A previous version of this branch read
                        //   `attr.is_required` here instead — a mismatch carried
                        //   over unchanged from the old positional-tuple
                        //   `ClassAttributeDef` shape, ADR-0019 D2 — which wrongly
                        //   disqualified any `is required` scalar from the native
                        //   path even though required-ness is deliberately allowed
                        //   through, see below.)
                        // - `@`/`%`: only untyped with no `is Type` trait — typed
                        //   elements need container type metadata and `is Type`
                        //   builds a typed container, both interpreter-owned.
                        // `is required` is allowed through: the native builder
                        // raises `X::Attribute::Required` itself for an unprovided
                        // required attribute (before defaults when there is no
                        // BUILD, or after BUILD when there is one).
                        // A `where` clause is allowed: the native builder runs
                        // `enforce_attribute_where_constraints` as a post-assembly
                        // phase (same predicate dispatch as the full constructor).
                        match sigil {
                                '$' => true,
                                '@' | '%' => {
                                    // An `is Type` container (`has @.a is Buf`)
                                    // builds a special typed container — keep the
                                    // interpreter. Otherwise: untyped is fine, and
                                    // a typed element is allowed only when it is a
                                    // plain `type_matches_value`-checkable class
                                    // type (`has Int @.nums`); a native element
                                    // (`has int @.x` -> packed `array[int]`) or a
                                    // parametric/coercion element keeps the
                                    // interpreter's richer construction.
                                    if registry
                                        .class_attribute_is_types
                                        .contains_key(&(cls.clone(), name.clone()))
                                    {
                                        false
                                    } else {
                                        match class_def.attribute_types.get(name) {
                                            None => true,
                                            Some(et) => is_simple_native_ctor_constraint(et),
                                        }
                                    }
                                }
                                // An untyped `&` attribute holds the code
                                // object as given, no Scalar and no check: the
                                // builder stores it as the full constructor
                                // does (`store_ctor_named_value`).
                                '&' => !class_def.attribute_types.contains_key(name),
                                _ => false,
                            }
                    },
                )
                && class_def.attribute_types.values().all(|tc| {
                    // A typed scalar `$` constraint: a plain class type
                    // (`type_matches_value`-checkable), a native scalar type
                    // (`int`/`num`/`str`, defaulting to a native zero rather than a
                    // type object), or a built-in-target coercion type (`Int()`).
                    // Typed `@`/`%` containers are already rejected by the
                    // per-attribute sigil branch above.
                    // A subset of a coercion type converts what it is given,
                    // the full constructor's.
                    (is_simple_native_ctor_constraint(tc)
                        && self.types.coercion_of(tc).is_none())
                        || native_scalar_default(tc).is_some()
                        || is_native_coercion_ctor_constraint(tc)
                });
            // A definedness smiley (`:D`/`:U`/`:_`) on an attribute is allowed:
            // the native builder runs `enforce_attribute_smiley_constraints`
            // (the same predicate the full constructor uses) post-assembly and
            // again after BUILD, matching the full path's enforcement points. A
            // bare `:D` with no default and no `is required` is already a
            // parse-time error (`X::Syntax::Variable::MissingInitializer`), so it
            // never reaches here.
            if !simple {
                return false;
            }
            has_attribute |= !class_def.attributes.is_empty();
            all_user_declared &= self.types.user_declared_classes.contains(cls.as_str());
        }
        // A class the program declared with no attribute is constructed like
        // one with attributes, when its whole MRO is the program's own; a
        // built-in type registered without any (an `IterationBuffer` base,
        // say) is not assumed to be plain data.
        has_attribute || is_exception || all_user_declared
    }

    /// True if any class in `cn`'s MRO declares a `BUILD` or `TWEAK` submethod.
    /// The native construction path (`build_native_default_instance`) runs those
    /// phases via `run_build_phase`/`run_tweak_phase`, and such a submethod body
    /// can mutate a *captured-outer* caller lexical (`my $n; submethod TWEAK {
    /// $n++ }`). So a construction of such a class is NOT env-pure — the caller's
    /// slot must be reconciled at the call site (Slice F). Used by the VM `.new`
    /// dispatch to set `method_dispatch_pure` correctly.
    ///
    /// Answered from the class's cached [`super::NativeCtorPlan`], whose
    /// `has_build`/`has_tweak` also count a role submethod the construction
    /// phases run. Walking the MRO with two registry probes per level on every
    /// `.new` was ~4,100 instructions of each construction (#9291).
    // Cost: O(1) on a cached plan.
    pub(crate) fn mro_has_build_or_tweak(&mut self, cn: Symbol) -> bool {
        let plan = self.native_ctor_plan(cn);
        plan.has_build || plan.has_tweak
    }

    /// Compute (or fetch the memoized) per-class plan for the native default
    /// constructor. The eligibility gate, the MRO-collected attribute defs, the
    /// attribute type constraints, and the BUILD/TWEAK/smiley probes are all
    /// pure functions of the registry's class shape, yet they were re-derived
    /// (with Vec/HashMap clones and multiple MRO walks) on EVERY construction.
    /// The cache is invalidated with the method-dispatch caches at every
    /// registry/type mutation site plus the MOP class-shape mutators, and (ADR-0019
    /// F5) also self-refreshes here on `Registry::method_generation` — mirroring
    /// `resolve_method_cached`/`try_compiled_method_or_interpret_inner`'s own
    /// `refresh_method_caches_for_generation()` call, which this read site lacked.
    /// Without it, a `Registry::method_generation` bump (e.g. `sync_user_method_entries`
    /// from `.^add_method`) that is not paired with an explicit
    /// `native_ctor_plan_cache.clear()` at its call site could serve a plan computed
    /// from the class's pre-mutation shape.
    pub(crate) fn native_ctor_plan(
        &mut self,
        class_name: Symbol,
    ) -> std::sync::Arc<super::NativeCtorPlan> {
        self.refresh_method_caches_for_generation();
        if let Some(plan) = self.caches.native_ctor_plan_cache.get(&class_name) {
            return plan.clone();
        }
        let cn_resolved = class_name.as_str();
        let registered = self.types.registry().classes.contains_key(cn_resolved);
        // A built-in type with a native constructor (`ValueObjAt`, `Date`,
        // ...) is not a registered class, so its plan is not frozen below;
        // it is kept here instead, valid while the name stays unregistered
        // (Red's `ValueObjAt.new` rebuilt it on every call, ~4k Ir).
        let builtin_ctor = !registered && super::native_ctor::has_native_ctor(cn_resolved);
        if builtin_ctor && let Some(plan) = self.caches.native_ctor_plan_builtin.get(&class_name) {
            return plan.clone();
        }
        let boxing_base = self.types.boxing_base(cn_resolved);
        let eligible =
            boxing_base.is_none() && self.is_native_default_constructible(cn_resolved);
        let eligible_when_user_new_declines =
            boxing_base.is_none() && !eligible && self.is_native_default_constructible_with(cn_resolved, true);
        // The class shape (attribute defs, BUILD/TWEAK/smiley probes) is
        // computed for EVERY registered class, not just natively-constructible
        // ones: `dispatch_bless` consumes it too, and bless has no
        // native-eligibility gate (a custom `new` doesn't disqualify bless).
        let (
            class_attrs,
            type_constraints,
            has_build,
            has_tweak,
            has_smiley,
            has_custom_bless,
            has_container_defaults,
            attrs_fully_known,
            user_populate,
        ) = if registered {
            let class_attrs = std::sync::Arc::new(self.types.collect_class_attributes(cn_resolved));
            let collected = self.collect_attribute_type_constraints(cn_resolved);
            let type_constraints =
                std::sync::Arc::new(self.role_bound_attribute_constraints(cn_resolved, collected));
            let mro = self.types.mro_readonly(cn_resolved);
            let registry = self.types.registry();
            let mut has_build = mro
                .iter()
                .any(|cls| registry.user_method_overloads(cls, "BUILD").is_some());
            let mut has_tweak = mro
                .iter()
                .any(|cls| registry.user_method_overloads(cls, "TWEAK").is_some());
            let has_smiley = mro.iter().any(|cls| {
                registry
                    .classes
                    .get(cls)
                    .is_some_and(|cd| !cd.attribute_smileys.is_empty())
            });
            drop(registry);
            // Role submethods are composed into the class's own method table
            // only when both class and role are 6.c (`compose_submethods`); a
            // 6.e role's BUILD/TWEAK is still run by the construction phases
            // via `ordered_role_submethods_for_class`, so probe the composed
            // roles too — otherwise the has_build/has_tweak gates would skip
            // those phases for such classes.
            if !has_build {
                has_build = mro.iter().any(|cls| {
                    !self
                        .ordered_role_submethods_for_class(cls, "BUILD")
                        .is_empty()
                });
            }
            if !has_tweak {
                has_tweak = mro.iter().any(|cls| {
                    !self
                        .ordered_role_submethods_for_class(cls, "TWEAK")
                        .is_empty()
                });
            }
            let has_custom_bless = self.has_user_method(cn_resolved, "bless");
            let user_populate = self.types.registry().builds_through_user_populate(&mro);
            // See `NativeCtorPlan::attrs_fully_known`. Roles are flattened into
            // `ClassDef::attributes` at composition time, so only the MRO's
            // classes need to be registered for the attribute set to be complete.
            // Extra guards keep built-in attribute-bag classes permissive:
            // an `Exception` anywhere in the MRO (`message`/`payload`/`got`/… are
            // not declared anywhere), and a class that declares no attribute at
            // all (every built-in `X::…` type is registered with an empty
            // attribute list and used purely as a bag). A class whose whole
            // MRO the program declared, with no attribute, is not such a bag:
            // its attribute set is known to be empty. `IO::Handle` has a declared default path
            // but still accepts native option attributes.
            let attrs_fully_known = (!class_attrs.is_empty()
                || mro.iter().all(|cls| {
                    matches!(cls.as_str(), "Any" | "Mu" | "Cool")
                        || self.types.user_declared_classes.contains(cls.as_str())
                }))
                && !mro.iter().any(|cls| cls == "IO::Handle")
                && {
                    let registry = self.types.registry();
                    mro.iter().all(|cls| {
                        cls != "Exception"
                            && (matches!(cls.as_str(), "Any" | "Mu" | "Cool")
                            || registry.classes.contains_key(cls)
                            // A composed role shows up in the MRO; its attributes
                            // are flattened into `class_attrs`, so a known role is
                            // just as complete as a known class.
                                || registry.roles.contains_key(cls)
                            // A parametric role composes under its instance name
                            // (`Q[2]`); the role itself is registered by base name.
                            || (cls.ends_with(']')
                                && cls
                                    .split_once('[')
                                    .is_some_and(|(base, _)| registry.roles.contains_key(base))))
                    })
                };
            // Does an `@`/`%` attribute carry an `is default(...)` element
            // default? `apply_container_attribute_defaults` walks exactly these
            // attributes and looks each default up under the class of the MRO
            // that declared it (an ancestor's included, #22886), so this is
            // the condition for it to do work. A scalar attribute's default
            // (`has Bool $.x is default(False)`) lives in the same table but is
            // never touched there.
            let registry = self.types.registry();
            let has_container_defaults = class_attrs.iter().any(|a| {
                matches!(a.sigil, '@' | '%')
                    && mro.iter().any(|cls| {
                        registry
                            .class_attribute_defaults
                            .get(cls.as_str(), &a.name)
                            .is_some()
                            || registry
                                .class_attribute_default_exprs
                                .get(cls.as_str(), &a.name)
                                .is_some()
                    })
            });
            drop(registry);
            (
                class_attrs,
                type_constraints,
                has_build,
                has_tweak,
                has_smiley,
                has_custom_bless,
                has_container_defaults,
                attrs_fully_known,
                user_populate,
            )
        } else {
            (
                std::sync::Arc::new(Vec::new()),
                std::sync::Arc::new(HashMap::new()),
                false,
                false,
                false,
                false,
                false,
                false,
                false,
            )
        };
        let attr_syms = std::sync::Arc::new(
            class_attrs
                .iter()
                .map(|a| super::attribute_storage_key(class_attrs.as_ref(), &a.name, a.sigil))
                .collect::<Vec<_>>(),
        );
        let attr_descriptor_names = std::sync::Arc::new(
            class_attrs
                .iter()
                .map(|a| matches!(a.sigil, '@' | '%').then(|| format!("{}!{}", a.sigil, a.name)))
                .collect::<Vec<_>>(),
        );
        // MRO-resolved `is Type` container traits for every declared attribute
        // (usually empty — the registry map is keyed by declaring class).
        let attr_is_types = std::sync::Arc::new(
            class_attrs
                .iter()
                .filter_map(|a| {
                    self.types
                        .attribute_is_type_in_mro(cn_resolved, &a.name)
                        .map(|t| (a.name.clone(), t))
                })
                .collect::<HashMap<String, String>>(),
        );
        // Pre-derive the BUILD/TWEAK phase step lists and the attribute-name
        // probe skeleton (runtime/ctor_phase_plan.rs) — pure class-shape data
        // the construction phases otherwise re-derive per construction.
        let build_steps = std::sync::Arc::new(if registered && has_build {
            self.build_construction_phase_steps(cn_resolved, "BUILD")
        } else {
            Vec::new()
        });
        let tweak_steps = std::sync::Arc::new(if registered && has_tweak {
            self.build_construction_phase_steps(cn_resolved, "TWEAK")
        } else {
            Vec::new()
        });
        // Attribute name -> index, and the per-attribute no-initializer seed.
        // Both are pure class shape that `dispatch_bless` / the native default
        // constructor otherwise re-derive on every single construction (a
        // linear name scan per named argument, and a
        // `nominal_type_object_name_for_constraint` + `Symbol::intern` per
        // unfilled attribute).
        let attr_index = std::sync::Arc::new({
            let mut m: rustc_hash::FxHashMap<Box<str>, u32> =
                rustc_hash::FxHashMap::with_capacity_and_hasher(
                    class_attrs.len(),
                    Default::default(),
                );
            // First-wins, matching the `iter().position(..)` scan this replaces:
            // an MRO can collect two same-named attributes (a child re-declaring
            // a parent's), and the earlier entry is the one construction used.
            for (i, a) in class_attrs.iter().enumerate() {
                m.entry(a.name.as_str().into()).or_insert(i as u32);
            }
            m
        });
        let attr_seeds = std::sync::Arc::new(
            class_attrs
                .iter()
                .map(|a| {
                    if a.sigil == '@' || a.sigil == '%' {
                        return super::AttrSeed::Container;
                    }
                    match type_constraints.get(&a.name).map(String::as_str) {
                        Some(
                            "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8"
                            | "uint16" | "uint32" | "uint64" | "byte" | "atomicint",
                        ) => super::AttrSeed::NativeInt,
                        Some("num" | "num32" | "num64") => super::AttrSeed::NativeNum,
                        Some("str") => super::AttrSeed::NativeStr,
                        Some(tc) => {
                            let nominal = self.attr_type_object_name(tc);
                            super::AttrSeed::TypeObject(crate::symbol::Symbol::intern(&nominal))
                        }
                        // A `&`-sigil attribute with no type holds the `Callable`
                        // type object, which a `&param` accepts (`has &.cb`).
                        None if a.sigil == '&' => {
                            super::AttrSeed::TypeObject(crate::sym!("Callable"))
                        }
                        None => super::AttrSeed::TypeObject(crate::symbol::wk::any()),
                    }
                })
                .collect::<Vec<_>>(),
        );
        let attr_constraints: std::sync::Arc<[Option<String>]> = class_attrs
            .iter()
            .map(|a| super::attribute_type_constraint(&class_attrs, a, &type_constraints))
            .collect();
        let attr_buildable: std::sync::Arc<[bool]> = class_attrs
            .iter()
            .map(|a| self.types.is_attribute_buildable(cn_resolved, &a.name))
            .collect();
        let attr_binds = class_attrs
            .iter()
            .map(|attr| self.attribute_binds_in_mro(cn_resolved, attr))
            .collect();
        let probe_skeleton = std::sync::Arc::new(
            attr_syms
                .iter()
                .map(|s| (*s, Value::NIL))
                .collect::<crate::value::AttrMap>(),
        );
        // What a `$!x = <scalar>` store has to check, per layout slot (first
        // declaration wins for a repeated key, like the layout itself). Anything
        // the kind cannot describe exactly declines to the general store.
        let store_kinds = {
            // A `:D`/`:U` on one attribute says nothing about the others.
            let mro = self.types.mro_readonly(cn_resolved);
            let registry = self.types.registry();
            let smiley = |name: &str| {
                mro.iter().filter(|_| has_smiley).find_map(|cls| {
                    registry.classes.get(cls)?.attribute_smileys.get(name)
                })
            };
            let smileyed = |name: &str| smiley(name).is_some();
            let mut seen = rustc_hash::FxHashSet::default();
            let mut kinds = Vec::with_capacity(attr_syms.len());
            for (i, (a, sym)) in class_attrs.iter().zip(attr_syms.iter()).enumerate() {
                if !seen.insert(*sym) {
                    continue;
                }
                kinds.push(
                    if a.sigil == '@'
                        && a.where_constraint.is_none()
                        && !smileyed(&a.name)
                        && !attr_is_types.contains_key(&a.name)
                        && a.declared_shape.is_none()
                        && !a.default_is_trait
                    {
                        crate::value::AttrStoreKind::classify_array(attr_constraints[i].as_deref())
                    } else if a.sigil == '%'
                        && attr_constraints[i].is_none()
                        && a.where_constraint.is_none()
                        && !smileyed(&a.name)
                        && !attr_is_types.contains_key(&a.name)
                        && !a.default_is_trait
                    {
                        crate::value::AttrStoreKind::PlainHash
                    } else if a.sigil != '$'
                        || a.where_constraint.is_some()
                        || attr_is_types.contains_key(&a.name)
                    {
                        crate::value::AttrStoreKind::Decline
                    } else {
                        let kind =
                            crate::value::AttrStoreKind::classify(attr_constraints[i].as_deref());
                        match smiley(&a.name).map(String::as_str) {
                            None => kind,
                            Some("D") => kind.with_definite_smiley(),
                            Some(_) => crate::value::AttrStoreKind::Decline,
                        }
                    },
                );
            }
            kinds
        };
        // What `for OBJ.new` iterates: a class doing `Iterable`, or one
        // inheriting from a built-in list or map type.
        let iterable = self.class_does_role(cn_resolved, "Iterable")
            || self.types.class_mro(cn_resolved).iter().any(|cls| {
                matches!(
                    cls.as_str(),
                    "List" | "Array" | "Map" | "Hash" | "Seq" | "Range"
                )
            });
        let layout = std::sync::Arc::new(
            crate::value::ClassLayout::new(attr_syms.iter().copied()).with_store_kinds(store_kinds)
                .with_iterable(iterable),
        );
        let create_slots = std::sync::Arc::new(if registered {
            self.create_default_attr_slots(cn_resolved, &layout)
        } else {
            crate::value::AttrMap::new()
        });
        let seed_defaults = (0..class_attrs.len())
            .map(|_| std::sync::OnceLock::new())
            .collect();
        let has_subset_attr = type_constraints
            .values()
            .any(|tc| self.types.constraint_is_user_subset(tc));
        let deferred_seeds = (0..class_attrs.len())
            .map(|_| std::sync::OnceLock::new())
            .collect();
        let store_check_needed = (0..class_attrs.len())
            .map(|_| std::sync::OnceLock::new())
            .collect();
        let container_elem_types = (0..class_attrs.len())
            .map(|_| std::sync::OnceLock::new())
            .collect();
        let has_build_overrides = registered
            && self
                .types
                .registry()
                .attribute_build_overrides
                .keys()
                .any(|(owner, _)| owner == cn_resolved);
        let early_tweaks = super::ctor_early_tweaks::early_tweaks(
            &self.types.class_mro(cn_resolved),
            &build_steps,
            &tweak_steps,
            &class_attrs,
            |package| self.attr_default_own_class(Symbol::intern(cn_resolved), package.as_str()),
            has_build_overrides,
        );
        let is_proc_subclass = cn_resolved != "Proc"
            && self
                .types
                .class_mro(cn_resolved)
                .contains(&crate::sym!("Proc"));
        // The streams are made beside the default constructor.
        let eligible = eligible && !is_proc_subclass;
        let eligible_when_user_new_declines = eligible_when_user_new_declines && !is_proc_subclass;
        let is_match_class = self.class_is_grammar(cn_resolved)
            || cn_resolved != "Match"
                && self
                    .types
                    .class_mro(cn_resolved)
                    .iter()
                    .any(|name| *name == crate::sym!("Match"));
        let plan = std::sync::Arc::new(super::NativeCtorPlan {
            seed_defaults,
            deferred_seeds,
            store_check_needed,
            container_elem_types,
            eligible,
            eligible_when_user_new_declines,
            noarg_user_new_declines: std::sync::OnceLock::new(),
            is_match_class,
            is_proc_subclass,
            new_candidates: std::sync::OnceLock::new(),
            named_user_new_declines: Default::default(),
            smiley_rules: std::sync::OnceLock::new(),
            per_class_attrs: std::sync::OnceLock::new(),
            quanthash_base: std::sync::OnceLock::new(),
            class_attrs,
            attr_syms,
            attr_descriptor_names,
            type_constraints,
            has_build,
            has_tweak,
            has_build_overrides,
            boxing_base,
            has_smiley,
            has_subset_attr,
            attrs_fully_known,
            has_custom_bless,
            has_container_defaults,
            attr_is_types,
            attr_index,
            attr_seeds,
            attr_constraints,
            attr_buildable,
            attr_binds,
            build_steps,
            tweak_steps,
            early_tweaks,
            probe_skeleton,
            user_populate,
            create_slots,
            layout,
            ctor_kernels: Default::default(),
            ctor_kernel_class_ok: std::sync::OnceLock::new(),
            proxy_slots: std::sync::OnceLock::new(),
        });
        // Don't freeze a plan for a class that is not (yet) registered: e.g. a
        // role punned to a class on first use would otherwise keep a stale
        // negative plan without passing any invalidation site.
        if registered {
            self.caches
                .native_ctor_plan_cache
                .insert(class_name, plan.clone());
        } else if builtin_ctor {
            self.caches
                .native_ctor_plan_builtin
                .insert(class_name, plan.clone());
        }
        plan
    }

    /// Attribute names declared by an MRO layer that has its OWN `BUILD`
    /// (class submethod or role-composed). Raku's BUILDALL runs one build step
    /// per class: a custom BUILD replaces the default named-arg → attribute
    /// auto-assignment only for the attributes of the layer that declares it —
    /// a parent class without its own BUILD still auto-assigns
    /// (X::DBDish::DBError::Pg computes `$!sqlstate` in its BUILD while its
    /// parent's `$.native-message is required` arrives as an ordinary named
    /// arg; gating on "any BUILD in the MRO" mis-raised X::Attribute::Required
    /// for it).
    pub(crate) fn build_owning_attr_names(
        &mut self,
        classes: &[String],
    ) -> std::collections::HashSet<String> {
        let mut owned = std::collections::HashSet::new();
        let mro: Vec<Symbol> = classes.iter().map(|c| Symbol::intern(c)).collect();
        for cls in classes {
            if cls == "Any" || cls == "Mu" {
                continue;
            }
            // A `method BUILD` an ancestor declares is this class's BUILD too
            // (rakudo's BUILDPLAN finds it on every class of the MRO), so it
            // takes over this layer's attributes as well (#21182).
            let has_own_build = self
                .types
                .registry()
                .user_method_overloads(cls, "BUILD")
                .is_some()
                || !self
                    .ordered_role_submethods_for_class(cls, "BUILD")
                    .is_empty()
                || self.types.inherits_phase_method(&mro, cls, "BUILD");
            if !has_own_build {
                continue;
            }
            let registry = self.types.registry();
            if let Some(cd) = registry.classes.get(cls) {
                for a in cd.attributes.iter() {
                    owned.insert(a.name.clone());
                }
            }
        }
        owned
    }

    /// Default-construct `class_name` natively when it is eligible (see
    /// `is_native_default_constructible`). Returns `None` for ineligible
    /// classes so callers fall through to the full constructor dispatch.
    /// This is the construction fast path shared by `dispatch_new` and the VM.
    pub(crate) fn try_native_default_construct(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A class whose BUILDPLAN the MOP replaced runs that plan when the
        // default constructor is the one called (ADR-14162 §4).
        if self.types.buildplan_replaced_in_mro(class_name)
            && (!self.types.mro_declares_user_new(class_name)
                || match self.user_new_declines(class_name, args) {
                    Ok(declines) => declines,
                    Err(e) => return Some(Err(e)),
                })
        {
            return self.construct_by_buildplan(class_name, args);
        }
        let plan = self.native_ctor_plan(class_name);
        if !(plan.eligible
            || plan.eligible_when_user_new_declines
                && if args.is_empty() {
                    match plan.noarg_user_new_declines.get() {
                        Some(&d) => d,
                        None => {
                            let d = match self.user_new_declines(class_name, args) {
                                Ok(d) => d,
                                Err(e) => return Some(Err(e)),
                            };
                            let _ = plan.noarg_user_new_declines.set(d);
                            d
                        }
                    }
                } else {
                    match self.user_new_declines_memo(&plan, class_name, args) {
                        Ok(d) => d,
                        Err(e) => return Some(Err(e)),
                    }
                })
        {
            return None;
        }
        // A plain class's construction from these argument keys, planned once
        // (`runtime/ctor_kernel.rs`).
        if let Some(result) = self.try_ctor_kernel(class_name, &plan, args) {
            return Some(result);
        }
        // The class's own `new` declined these arguments, so the VM left a
        // named `.map`/`.grep`/gather Seq unread for it (a user method binds
        // the Seq itself). The default constructor that runs instead is a
        // built-in one: it fills an `@`/`%` attribute from the elements.
        if !plan.eligible
            && let Err(e) = self.reify_ctor_seq_args(class_name, args)
        {
            return Some(Err(e));
        }
        // A `Proxy` named argument is FETCHed as it lands in the attribute's
        // Scalar (ADR-0040 §9); the builder reads plain values.
        let fetched;
        let args = if args
            .iter()
            .any(crate::runtime::proxy_store::arg_carries_store_proxy)
        {
            match self.fetch_bound_ctor_proxy_args(args, &plan) {
                Ok(v) => {
                    fetched = v;
                    &fetched[..]
                }
                Err(e) => return Some(Err(e)),
            }
        } else {
            args
        };
        let result =
            self.constructing(|this| this.build_native_default_instance(class_name, class_name.as_str(), args, &plan));
        // The REPR step of construction: an `is repr('CStruct')` object gets
        // its native body (ADR-11209), as `dispatch_new` and `bless` give it.
        if let Some(Ok(instance)) = &result {
            self.install_cstruct_storage(instance);
        }
        result
    }

    /// True when a `.new(args)` on the type object `class_name` would find no
    /// user `new` candidate that accepts `args` and so fall back to the
    /// default constructor (`Mu.new(*%attrinit)`, always the last candidate) —
    /// `dispatch_new`'s no-match fall-through, decided up front. Only the
    /// all-named argument shape falls back: a positional argument makes that
    /// fall-through die instead, and an explicit `proto method new` owns
    /// dispatch outright, so both keep the full path, as does a punned role.
    /// Text::CSV's
    /// `CSV::Field.new` (its one `new` candidate takes a `Str(Cool)`) is this
    /// shape, once per parsed field (#9494).
    // Cost: O(m * c), m = MRO length, c = `new` candidates (the resolution).
    fn user_new_declines(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        self.user_new_declines_uncached(class_name, args)
    }

    /// [`Self::user_new_declines`] for a call with arguments, answered from the
    /// plan's memo when every argument is a named one and the class's `new`
    /// candidates look at nothing but the argument type keys: the answer is
    /// then a function of the class shape (the plan's lifetime) and those keys,
    /// or of the class shape alone when every candidate requires a positional
    /// argument.
    // Cost: O(a) on a hit, a = arguments; a miss is the O(m * c) resolution.
    fn user_new_declines_memo(
        &mut self,
        plan: &NativeCtorPlan,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        if !args.iter().all(|a| matches!(a.view(), ValueView::Pair(..))) {
            return self.user_new_declines_uncached(class_name, args);
        }
        let candidates = plan
            .new_candidates
            .get_or_init(|| self.new_candidates_of(class_name));
        if let super::ctor_user_new::NewCandidates::PositionalOnly(answer) = candidates {
            if let Some(&declines) = answer.get() {
                return Ok(declines);
            }
            let declines = self.user_new_declines_uncached(class_name, args)?;
            return Ok(*answer.get_or_init(|| declines));
        }
        // The dispatch runs the value checks itself, once, and falls back to
        // the default constructor when they all refuse.
        if candidates.value_checks_decide(args) {
            return Ok(false);
        }
        let keys = if matches!(candidates, super::ctor_user_new::NewCandidates::TypeKeyed) {
            self.multi_arg_type_keys_with_named(args)
        } else {
            None
        };
        let Some(keys) = keys else {
            return self.user_new_declines_uncached(class_name, args);
        };
        if let Some(&d) = plan.named_user_new_declines.lock().unwrap().get(&keys) {
            return Ok(d);
        }
        let d = self.user_new_declines_uncached(class_name, args)?;
        plan.named_user_new_declines.lock().unwrap().insert(keys, d);
        Ok(d)
    }

    fn user_new_declines_uncached(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let cn = class_name.as_str();
        // A punned role constructs through `dispatch_new`'s pun path, which
        // marks the instance as its role's pun; keep it there.
        Ok(!self.types.is_role(cn)
            && args
                .iter()
                .all(|a| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            && self.lookup_proto_method(cn, "new").is_none()
            && self.types.has_visible_user_method(cn, "new")
            && self
                .resolve_method_with_owner_invocant(cn, "new", args, &Value::package(class_name))?
                .is_none())
    }

    /// Coerce a provided constructor value to an `is Type` container attribute
    /// (`has @.a is Buf` / `has %.h is BagHash` / `has @.x is Array[Int]`). A
    /// parameterized array type (`Array[T]`) is built as pure data (typed array +
    /// element-type metadata + element type-check); any other container type is
    /// produced by dispatching to that type's `.new`, mirroring the uninitialized
    /// `is Type` path. A value that already matches the declared type is kept.
    /// Resolve an `is Type` name that is (or aliases to) a subclass of `Array[T]`
    /// to its concrete class name and element type. Handles a per-composition
    /// alias (`has @.a is G::A` where `G::A` resolves to `R::G::A[Int]`, itself a
    /// subclass of `Array[Int]`), so such an attribute type-checks its elements
    /// exactly like a literal `is Array[Int]`. Returns `None` for a literal
    /// `Array[...]` (handled directly) or a non-array type.
    fn is_type_array_subclass_element(&mut self, type_name: &str) -> Option<(String, String)> {
        if type_name.starts_with("Array[") || type_name.starts_with("array[") {
            return None;
        }
        // A bare/aliased name may map to a concrete parameterized class through
        // the env (the composition alias `G::A` -> `R::G::A[Int]`).
        let resolved = match self.env.get(type_name).map(|v| v.view()) {
            Some(ValueView::Package(name)) => name.resolve(),
            _ => type_name.to_string(),
        };
        if !self.types.registry().classes.contains_key(&resolved) {
            return None;
        }
        for anc in self.types.class_mro(&resolved).iter() {
            let anc = anc.resolve();
            if let Some(inner) = anc.strip_prefix("Array[").and_then(|s| s.strip_suffix(']')) {
                return Some((resolved, inner.trim().to_string()));
            }
        }
        None
    }

    pub(crate) fn coerce_value_to_is_type(
        &mut self,
        type_name: &str,
        sigil: char,
        value: Value,
        initialize: bool,
    ) -> Result<Value, RuntimeError> {
        // The attribute stores its caller's value, not a `Proxy` standing for
        // it (ADR-0040): a value class's `clone` hands over the `get_value` of
        // attributes it holds behind a `Proxy`.
        let value = self.fetch_proxy_for_store(value)?;
        // A buffer copies what it is given, another buffer included.
        if crate::known_types::is_known_type_constraint(type_name)
            && crate::runtime::utils::is_buf_or_blob_class(type_name)
        {
            // `utf8` is a class of its own; `buf8` is a spelling of `Buf[uint8]`.
            let class = match crate::known_types::buf_type_alias(type_name) {
                Some(canonical) if !type_name.starts_with("utf") => canonical,
                _ => type_name,
            };
            let elems = self.buf_new_elements(class, std::slice::from_ref(&value))?;
            return Ok(crate::value::value_buf::make_buf(Symbol::intern(class), elems));
        }
        // A Hash is a subtype of `Map`, but an `is Map` attribute owns a Map.
        if type_name == "Map" {
            let given = value.deref_container();
            let is_map = matches!(given.view(), ValueView::Hash(data)
                if data.declared_type.as_deref() == Some("Map"));
            if is_map {
                return Ok(given);
            }
            if !given.is_nil() {
                return self.map_of_assigned(given);
            }
        }
        // A parameterized `Array[T]` is handled below even when the provided
        // value leniently matches (an untyped array whose current elements
        // happen to be `T`): it must be rebuilt as a genuinely typed array so
        // `.^name` is `Array[T]` and later element assignments are checked.
        let is_parametric_array =
            type_name.starts_with("Array[") || type_name.starts_with("array[");
        let array_subclass = self.is_type_array_subclass_element(type_name);
        let already_declared_container = match type_name {
            // `Array` is a subtype of `List` for dispatch, but an `is List`
            // attribute owns a List container specifically. Keep an existing
            // List and rebuild an Array supplied by a caller (Raku's
            // `has @.x is List` does not silently change its declared shape).
            "List" => matches!(
                value.view(),
                ValueView::Array(_, crate::value::ArrayKind::List)
            ),
            _ => self.type_matches_value(type_name, &value),
        };
        if array_subclass.is_none() && !is_parametric_array && already_declared_container {
            return Ok(value);
        }
        if let Some(stored) = self.store_into_user_container(type_name, &value, initialize) {
            return stored;
        }
        // The declared container name (for `.^name`) and the element type: a
        // literal `Array[T]`, or a resolved subclass of `Array[T]`.
        let array_target = type_name
            .strip_prefix("Array[")
            .or_else(|| type_name.strip_prefix("array["))
            .and_then(|s| s.strip_suffix(']'))
            .map(|inner| (type_name.to_string(), inner.trim().to_string()))
            .or(array_subclass);
        if let Some((declared, inner)) = array_target {
            let coerced = crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, '@');
            let items = if let ValueView::Array(items, _) = coerced.view() {
                (**items).clone()
            } else {
                crate::value::ArrayData::new(vec![coerced])
            };
            if inner.starts_with(char::is_uppercase) {
                for it in &items {
                    if !it.is_nil() && !self.declared_type_accepts(&inner, it)? {
                        return Err(self.type_check_element_failure("", &inner, it));
                    }
                }
            }
            let items = self.coerced_elements(&inner, items.into_items())?;
            let mut arr = Value::real_array(items);
            arr = self.tag_container_metadata(
                arr,
                super::ContainerTypeInfo {
                    value_type: inner,
                    key_type: None,
                    declared_type: Some(declared),
                },
            );
            Ok(arr)
        } else if let Some((base, element)) = typed_quanthash(type_name) {
            // `is SetHash[Str]`, or `is SetHash` of a typed attribute.
            let untyped = self.coerce_value_to_is_type(base, sigil, value, initialize)?;
            let checked = self.typed_quanthash_elements(untyped, element)?;
            let arguments = Some(vec![element.to_string()]);
            Ok(self.tag_quanthash_type(checked, type_name, base, &arguments))
        } else if let Some(base) =
            if crate::runtime::methods_quanthash_ctor::is_quanthash_ctor_type(type_name) {
                Some(type_name)
            } else {
                self.quanthash_base_kind(type_name)
            }
        {
            // An `is BagHash` attribute is a coercion boundary, not a call to
            // `BagHash.new`: the latter treats a supplied Hash's pairs as
            // elements, while the attribute trait treats its values as bag
            // weights.  Build the native QuantHash first, then wrap it in a
            // user subclass such as AccountableBagHash so its protocol methods
            // remain available.
            let storage = match base {
                "Set" | "SetHash" => crate::builtins::quanthash_coerce::to_set(value, base)?,
                "Bag" | "BagHash" => crate::builtins::quanthash_coerce::to_bag(value, base)?,
                "Mix" | "MixHash" => crate::builtins::quanthash_coerce::to_mix(value, base)?,
                _ => {
                    return Err(RuntimeError::new(format!(
                        "unsupported QuantHash type {base}"
                    )));
                }
            };
            let storage = if matches!(base, "SetHash" | "BagHash" | "MixHash") {
                storage.quanthash_with_mutability(true)
            } else {
                storage
            };
            if type_name == base {
                Ok(storage)
            } else {
                let instance = self.dispatch_bless(
                    &Value::package(crate::symbol::Symbol::intern(type_name)),
                    Vec::new(),
                )?;
                if let ValueView::Instance { attributes, .. } = instance.view() {
                    attributes.insert("__baggy_data__", storage);
                }
                Ok(instance)
            }
        } else if type_name == "List" {
            // `List.new(@values)` treats `@values` as one positional argument,
            // but an `is List` attribute receives its caller's list contents.
            // Convert an Array's contents directly so `:x(@values)` does not
            // become a one-element List containing the Array. This also
            // de-itemizes the Array wrapper produced when a named hash is
            // slurped with `|%args`; Rakudo treats that wrapper's contents as
            // the values for an `is List` attribute.
            let items = match value.view() {
                ValueView::Array(items, _) => items.clone(),
                _ => {
                    let coerced =
                        crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, '@');
                    match coerced.view() {
                        ValueView::Array(items, _) => items.clone(),
                        _ => crate::gc::Gc::new(crate::value::ArrayData::new(vec![coerced])),
                    }
                }
            };
            Ok(Value::array_with_kind(items, crate::value::ArrayKind::List))
        } else {
            // A non-Array container type (Buf, BagHash, ...): dispatch to its
            // `.new` with the provided (sigil-coerced) value, just like the
            // uninitialized `is Type` path builds an empty one with `.new`.
            let arg = match value.deref_container() {
                // `Map.new` would take a QuantHash as a key without a value.
                given if sigil == '%' && given.is_quanthash() => {
                    crate::builtins::map_hash_coerce::to_map(given)?
                }
                _ => crate::runtime::methods_signature::coerce_attr_value_by_sigil(
                    value.clone(),
                    sigil,
                ),
            };
            let type_obj = Value::package(crate::symbol::Symbol::intern(type_name));
            // `is M[Any,Int]` keeps the keys of the pairs it is given.
            if sigil == '%' && self.types.typed_container_parent(type_name, "Hash").is_some() {
                let container = self.call_method_with_values(type_obj, "new", Vec::new())?;
                return self.try_compiled_method_or_interpret(container, "STORE", vec![value]);
            }
            self.call_method_with_values(type_obj, "new", vec![arg])
        }
    }

    /// `value` stored into a new container of the user's class or role
    /// `type_name` (`has @.b is Lines`) through its own `STORE`, as a variable
    /// declared `is Lines` stores its initializer. A class with no `STORE`
    /// anywhere is immutable. `None` for a container whose storage is built in.
    // Cost: O(m) for the MRO probe, m = its length, plus `new` and `STORE`.
    fn store_into_user_container(
        &mut self,
        type_name: &str,
        value: &Value,
        initialize: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.registry().classes.contains_key(type_name)
            && !self.types.registry().roles.contains_key(type_name)
        {
            return None;
        }
        let own_store = self.has_user_method_including_role(type_name, "STORE");
        if !own_store {
            let user_only = self.types.class_mro(type_name).iter().all(|name| {
                matches!(
                    name.as_str(),
                    "Any" | "Mu" | "Positional" | "Associative" | "Iterable"
                ) || !crate::known_types::is_known_type_constraint(name.as_str())
            });
            if !user_only || !self.types.registry().classes.contains_key(type_name) {
                return None;
            }
        }
        let type_obj = Value::package(Symbol::intern(type_name));
        let container = match self.call_method_with_values(type_obj, "new", Vec::new()) {
            Ok(container) => container,
            Err(err) => return Some(Err(err)),
        };
        if !own_store {
            return Some(Err(self.assignment_ro_error_for(container)));
        }
        let mut args = vec![value.clone()];
        if initialize {
            args.push(Value::pair("INITIALIZE".to_string(), Value::TRUE));
        }
        Some(
            self.try_compiled_method_or_interpret(container.clone(), "STORE", args)
                .map(|_| container),
        )
    }
}

/// `SetHash[Str]` as its `QuantHash` class and element type; `None` for any
/// other type name.
// Cost: O(n), n = length of the name.
fn typed_quanthash(type_name: &str) -> Option<(&str, &str)> {
    let (base, element) = crate::ast::keyed_hash::split_last_arguments(type_name)?;
    crate::runtime::methods_quanthash_ctor::is_quanthash_ctor_type(base).then_some((base, element))
}

/// The class a mixin class name (`Base+{R}+{S}`) is built on, past every
/// `+{...}` suffix; any other name as it is.
// Cost: O(n), n = length of the name.
fn mixin_root_base(name: &str) -> &str {
    let mut base = name;
    while base.ends_with('}')
        && let Some(at) = base.rfind("+{")
        && at > 0
    {
        base = &base[..at];
    }
    base
}

/// A role whose composition the native default constructor serves: a user
/// role, not parametric (`R[T]` binds type arguments only the full
/// constructor installs) nor a builtin one, and with no MOP
/// `Attribute.set_build` override on its attributes.
// Cost: O(o), o = registered attribute build overrides.
fn native_ctor_composable_role(registry: &super::Registry, name: &str) -> bool {
    registry.roles.contains_key(name)
        && !name.contains('[')
        && !crate::runtime::types::is_builtin_role_name(name)
        && !registry
            .attribute_build_overrides
            .keys()
            .any(|(owner, _)| owner == name)
}

/// A type constraint the native default constructor can enforce with a plain
/// `type_matches_value` check: a normal class/role/subset type (starts
/// uppercase). Excludes native lowercase types (`int`/`num`/`str` — they
/// coerce and default to `0`/`""`, not a type object), coercion types
/// (`Int()`), and parametric types (`Positional[Int]`). Everything excluded
/// keeps the interpreter's richer construction semantics.
pub(crate) fn is_simple_native_ctor_constraint(tc: &str) -> bool {
    tc.starts_with(char::is_uppercase) && !tc.contains('(') && !tc.contains('[')
}

/// A coercion-type constraint (`Int()`, `Int(Str)`) whose target is a
/// built-in scalar type the native constructor can coerce to without running
/// user-defined code. A user-class coercion target (with a `COERCE` method)
/// keeps the interpreter, which runs that method. Coercion itself is routed
/// through the shared `coerce_value_for_constraint`, so a native-coerced value
/// is identical to the interpreter's.
pub(crate) fn is_native_coercion_ctor_constraint(tc: &str) -> bool {
    match crate::runtime::types::parse_coercion_type(tc) {
        Some((target, _src)) => matches!(
            target,
            "Int" | "Num" | "Rat" | "FatRat" | "Complex" | "Str" | "Bool" | "Numeric" | "Real"
        ),
        None => false,
    }
}

/// The default value for an uninitialized native-typed scalar attribute
/// (`has int $.x`, `has num $.y`, `has str $.z`): the native zero/empty,
/// not a type object. Mirrors the interpreter's `bless` default logic in
/// `methods_dispatch_new.rs`. Returns `None` for non-native types so the
/// caller can distinguish a native scalar constraint from a class one.
pub(crate) fn native_scalar_default(tc: &str) -> Option<Value> {
    match tc {
        "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16" | "uint32"
        | "uint64" | "byte" | "atomicint" => Some(Value::int(0)),
        "num" | "num32" | "num64" => Some(Value::num(0.0)),
        "str" => Some(Value::str(String::new())),
        _ => None,
    }
}

impl crate::runtime::type_state::TypeState {
    /// Apply `has $.x does Role` attribute traits: mix each declared role into
    /// the attribute's value so `$o.x` does the role and `$o.x.method` dispatches
    /// into it. (raku mixes into the Scalar *container*; mutsu has no
    /// per-attribute container, so the value carries the mixin — enough for
    /// method dispatch. This is a documented, pre-existing approximation; the
    /// native and interpreter constructors share this helper so they stay
    /// byte-identical.) Mixins are keyed `__mutsu_role__<Name>` with a marker
    /// value; method dispatch resolves the role from the registry by that name.
    pub(crate) fn apply_attribute_does_role_mixins(
        &mut self,
        class_key: &str,
        attrs: &mut AttrMap,
    ) {
        let mro = self.class_mro(class_key);
        let does_attrs: Vec<(String, Vec<String>)> = self
            .registry()
            .class_attribute_does_roles
            .iter()
            .filter(|((c, _), _)| mro.iter().any(|s| s.as_str() == c.as_str()))
            .map(|((_, a), roles)| (a.clone(), roles.clone()))
            .collect();
        for (attr_name, roles) in does_attrs {
            let Some(base) = attrs.get(&attr_name).cloned() else {
                continue;
            };
            let mut mixins = ValueMap::default();
            for role in &roles {
                mixins.insert(MetaNs::Role.owned_key_for_str(role), Value::TRUE);
                mixins.insert(
                    MetaNs::RoleSeq.owned_key_for_str(role),
                    Value::int(crate::value::next_instance_id() as i64),
                );
            }
            attrs.insert(attr_name, Value::mixin(base, mixins));
        }
        // Container role mixins recorded by a custom `trait_mod:<is>` that did
        // `$attr.container.VAR does Role(...)`. Each recorded override map already
        // carries `__mutsu_role__X` / `__mutsu_attr__X` keys; overlay them onto
        // the attribute value so `$o.attr.VAR does Role` (and the role's
        // accessors) resolve on the instance.
        let container_mixins: Vec<(String, Vec<rustc_hash::FxHashMap<String, Value>>)> = self
            .registry()
            .class_attribute_container_mixins
            .iter()
            .filter(|((c, _), _)| mro.iter().any(|s| s.as_str() == c.as_str()))
            .map(|((_, a), maps)| (a.clone(), maps.clone()))
            .collect();
        for (attr_name, override_maps) in container_mixins {
            let Some(base) = attrs.get(&attr_name).cloned() else {
                continue;
            };
            let (inner, mut mixins) = match base.view() {
                crate::value::ValueView::Mixin(inner, existing) => {
                    (inner.as_ref().clone(), (**existing).clone())
                }
                _ => (base.clone(), ValueMap::default().into()),
            };
            for map in &override_maps {
                for (k, v) in map {
                    mixins.insert(k.clone(), v.clone());
                }
            }
            attrs.insert(attr_name, Value::mixin_with_state(inner, mixins));
        }
    }

    /// The `is Type` trait declared on an `@`/`%` attribute (`has @.a is Buf`),
    /// searched across the class's MRO so an inherited typed-container attribute
    /// is found. Returns the declared type name (e.g. `Buf`, `Array[Int]`).
    pub(crate) fn attribute_is_type_in_mro(&self, class_name: &str, attr: &str) -> Option<String> {
        for cls in self.mro_readonly(class_name) {
            if let Some(t) = self
                .registry()
                .class_attribute_is_types
                .get(&(cls.clone(), attr.to_string()))
            {
                return Some(t.clone());
            }
        }
        None
    }
}
