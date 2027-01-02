use super::ctor_phase_plan::PhaseResult;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueMap;

mod bless_arity;
mod bless_number;

impl Interpreter {
    /// `Range.new($min, $max)`, with the `:excludes-min` / `:excludes-max`
    /// adverbs: the same range `$min..$max` builds, spelled as a constructor.
    // Cost: O(a), a = arguments of the call, plus `range_between`.
    pub(crate) fn range_new_late(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let adverb = |key: &str| {
            args.iter().any(|a| match a.view() {
                ValueView::Pair(k, v) => k == key && v.truthy(),
                ValueView::ValuePair(k, v) => k.to_string_value() == key && v.truthy(),
                _ => false,
            })
        };
        let positional: Vec<Value> = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            .cloned()
            .collect();
        if positional.len() != 2 {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                &Value::package(crate::sym!("Range")),
                "new",
                args,
            ));
        }
        self.range_between(
            positional[0].clone(),
            positional[1].clone(),
            adverb("excludes-min"),
            adverb("excludes-max"),
        )
    }

    /// `IO::ArgFiles.new(@files)`: a cat handle over an explicit file list,
    /// `$*ARGFILES`'s class (#17754).
    // Cost: O(f), f = files named, plus the first file's open.
    pub(crate) fn argfiles_new_late(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.build_io_cathandle(crate::sym!("IO::ArgFiles"), args)
    }

    /// `Failure.handled`: read the handled state, or set it
    /// (`$failure.handled = value`). `None` for more arguments.
    // Cost: O(1).
    pub(crate) fn failure_handled_late(target: &Value, args: &[Value]) -> Option<Value> {
        match args {
            [] => Some(Value::truth(target.is_failure_handled())),
            [value] => {
                let val = value.truthy();
                if let ValueView::Instance { id, .. } = target.view() {
                    crate::value::set_failure_handled(id, val);
                }
                Some(Value::truth(val))
            }
            _ => None,
        }
    }

    /// Handle new-from-pairs: creates a Set/Bag/Mix from Pair arguments.
    /// Pair keys become element keys, Pair values become weights/counts.
    /// Duplicate keys have weights summed. Zero-weight entries are removed.
    pub(crate) fn dispatch_new_from_pairs(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // An instance's call builds a fresh value of its type, as rakudo's
        // `nqp::create(self)` does (`mix(...).new-from-pairs(...)`, Clifford's
        // `self.new-from-pairs: $_` in an `is Mix` method, #21554).
        let type_name = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => crate::value::quanthash_render::quanthash_type_name(target)
                .unwrap_or_else(|| crate::value::type_name::value_type_name(target).into())
                .to_string(),
        };
        let (base, type_args) = match Self::parse_parametric_type_name(&type_name) {
            Some((base, args)) => (base, Some(args)),
            None => (type_name.clone(), None),
        };
        // A user `is BagHash`/`is MixHash`/... subclass builds its base's
        // QuantHash from the pairs and carries it as its storage (#21579).
        let builtin = crate::runtime::methods_quanthash_ctor::is_quanthash_ctor_type(&base);
        if !builtin
            && self.quanthash_base_kind(&type_name).is_some()
            && let Some(built) = self.quanthash_subclass_new_from_pairs(&type_name, args.clone())
        {
            return built;
        }
        // Check for lazy iterables
        for arg in &args {
            if Self::is_lazy_for_set_ops(arg) {
                let what = type_name.split('[').next().unwrap_or(&type_name);
                let mut err = RuntimeError::new(format!("Cannot .{} a lazy list", what));
                err.exception = Some(Box::new(Value::make_instance(
                    crate::sym!("X::Cannot::Lazy"),
                    [("what".to_string(), Value::str(what.to_string()))]
                        .into_iter()
                        .collect::<AttrMap>(),
                )));
                return Err(err);
            }
        }
        // Flatten a single list argument
        let items: Vec<Value> = if args.len() == 1 {
            Self::value_to_list(&args[0])
        } else {
            args
        };
        if !builtin {
            return self
                .quanthash_subclass_new_from_pairs(&type_name, items)
                .unwrap_or_else(|| {
                    Err(RuntimeError::new(format!(
                        "new-from-pairs not supported on {type_name}"
                    )))
                });
        }
        self.warm_which_identity_all(&items);
        // The weights are read as the `.Set` / `.Bag` / `.Mix` coercions read
        // them; an Array hands over each of its elements whole.
        let pairs = Value::array(self.pairs_with_element_type(&type_args, items)?);
        use crate::builtins::quanthash_coerce::{to_bag, to_mix, to_set};
        let coerced = match base.as_str() {
            "Set" | "SetHash" => to_set(pairs, &base)?,
            "Bag" | "BagHash" => to_bag(pairs, &base)?,
            _ => to_mix(pairs, &base)?,
        };
        let built = crate::runtime::utils::with_set_mutability(coerced, base.ends_with("Hash"));
        Ok(self.tag_quanthash_type(built, &type_name, &base, &type_args))
    }

    /// Compose the roles a mixin type object (`Base but R`, a `Mixin(Package,
    /// ..)`) carries onto `instance`, a freshly constructed `Base`, exactly as
    /// `$instance but R` does (running the roles' BUILD/TWEAK submethods and
    /// giving them fresh attribute defaults). Shared by `.new` and `.bless`.
    // Cost: O(r), r = number of mixed-in roles (each composition is one `does`).
    pub(super) fn compose_mixin_type_roles(
        &mut self,
        instance: Value,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<Value, RuntimeError> {
        let mut result = instance;
        for (role_name, args) in Self::mixin_role_applications(mixins) {
            if already_composed(&result, &role_name) {
                continue;
            }
            // The instance is the fresh `Base` this construction made, so the
            // role is composed into it (a rebless into the mixin class, which
            // runs the mixin class's own BUILDPLAN), not into a copy. A
            // parameterized role keeps the wrapper the type object itself is,
            // so an instance shares that type object's identity and a
            // `.^set_name` on it.
            result = match args {
                Some(args) => {
                    let role = Value::parametric_role(Symbol::intern(&role_name), args);
                    self.eval_does_values(result, role)?
                }
                None => {
                    let role = Value::package(Symbol::intern(&role_name));
                    self.eval_does_values_mutating(result, role)?
                }
            };
        }
        Ok(result)
    }

    /// [`Self::compose_mixin_type_roles`] for `nqp::create` / `.CREATE`: the
    /// roles are composed onto `instance` but nothing runs -- no role
    /// `BUILD`/`TWEAK`, as `create` is a bare REPR allocation (#11209).
    // Cost: O(r), r = number of mixed-in roles.
    pub(crate) fn compose_mixin_type_roles_unbuilt(
        &mut self,
        instance: Value,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<Value, RuntimeError> {
        let mut result = instance;
        for (role_name, args) in Self::mixin_role_applications(mixins) {
            if already_composed(&result, &role_name) {
                continue;
            }
            let is_param = args.is_some();
            let args = args.unwrap_or_default();
            result = self.compose_role_on(result, &role_name, &args, is_param, false)?;
            result = self.types.stamp_role_application_group(result, std::slice::from_ref(&role_name));
        }
        Ok(result)
    }


    /// The roles a mixin carries, as `(role name, type arguments)`, in a
    /// deterministic (sorted) order. Composed role names are recorded as
    /// `__mutsu_role__<name>` markers in the mixin map, and a parameterised
    /// role's arguments under its `RoleTypeargs` key (`None` for a role
    /// applied without brackets).
    // Cost: O(k log k), k = keys of the mixin map.
    pub(crate) fn mixin_role_applications(
        mixins: &crate::value::MixinOverrides,
    ) -> Vec<(String, Option<Vec<Value>>)> {
        let mut role_names: Vec<String> = mixins
            .keys()
            .filter_map(|k| k.strip_prefix("__mutsu_role__").map(str::to_string))
            .collect();
        role_names.sort();
        role_names
            .into_iter()
            .map(|role_name| {
                let args = match mixins
                    .get(&MetaNs::RoleTypeargs.owned_key_for_str(&role_name))
                    .map(Value::view)
                {
                    Some(ValueView::Array(args, _)) => Some(args.to_vec()),
                    _ => None,
                };
                (role_name, args)
            })
            .collect()
    }

    /// Handle the "bless" method: creates a new instance with attributes from named args.
    // Cost: O(a + c) excluding user BUILD/TWEAK, a = arguments and c = class attributes.
    pub(crate) fn dispatch_bless(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.dispatch_bless_with(target, args, None)
    }

    /// The build `Mu.POPULATE` performs: [`Self::dispatch_bless`] into the
    /// already allocated `object`, whose user `POPULATE` is the caller or
    /// absent. An attribute the object already holds a value for is left alone
    /// when `args` do not name it, as `nqp::attrinited` decides in Rakudo.
    // Cost: as `dispatch_bless`.
    pub(crate) fn populate_object(
        &mut self,
        class_name: Symbol,
        object: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.dispatch_bless_with(&Value::package(class_name), args, Some(object))
    }

    // Cost: as `dispatch_bless`.
    fn dispatch_bless_with(
        &mut self,
        target: &Value,
        args: Vec<Value>,
        into: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // An `is repr<Uninstantiable>` type has no instances.
        if let ValueView::Package(name) = target.view()
            && let Some(err) = self.types.uninstantiable_error(name.as_str())
        {
            return Err(err);
        }
        if let ValueView::Package(name) = target.view()
            && self.types.is_subset_type_name(name.as_str())
        {
            return Err(RuntimeError::constrained_type_instantiation(
                &crate::value::user_facing_type_name(name.as_str()),
            ));
        }
        let blessed_value = match target.view() {
            ValueView::Package(name) if into.is_none() => self.blessed_value(name, &args),
            _ => None,
        };
        if let (Some(blessed), ValueView::Package(name)) = (&blessed_value, target.view())
            && let Some(bare) = blessed.bare(name)
        {
            return Ok(bare);
        }
        let match_args = self.match_class_args(target, &args);
        let mut args = args;
        let proc_streams = self.take_proc_stream_options(target, &mut args, true)?;
        let mut instance =
            self.constructing(|this| this.dispatch_bless_unallocated(target, args, into))?;
        if let Some(blessed) = blessed_value {
            blessed.store_in(&instance);
        }
        // `self.bless` inside a role's method, called on the role's type
        // object: the pun class already exists (the method call made it), so
        // the pun branch below is skipped and the instance is a bare class
        // instance without the role markers -- it would not match the roles
        // the role itself does (`R ~~ Key` for `role R does Key[...]`).
        if let ValueView::Package(name) = target.view() {
            let cn = name.resolve();
            let is_pun = self.types.registry().roles.contains_key(cn.as_str())
                && self
                    .types.registry()
                    .class_composed_roles
                    .get(cn.as_str())
                    .is_some_and(|composed| composed.contains(&cn));
            if is_pun {
                instance = self.types.mark_punned_role_instance(name, instance, ValueMap::default());
            }
        }
        // `bless` allocates through the REPR, as `nqp::create` does: an
        // `is repr('CArray')` instance gets its element storage, typed by the
        // blessed type -- a mixin's roles included (#11209).
        self.install_carray_storage(target, &instance)?;
        self.install_cstruct_storage(&instance);
        self.complete_match_instance(&instance, match_args);
        Self::complete_proc_instance(&instance, proc_streams);
        Ok(instance)
    }

    /// [`Self::dispatch_bless`] without the REPR storage step.
    // Cost: O(a + c) excluding user BUILD/TWEAK, a = arguments and c = class attributes.
    fn dispatch_bless_unallocated(
        &mut self,
        target: &Value,
        args: Vec<Value>,
        into: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        crate::alloc_scope!("bless");
        // self.bless(:attr1($val1), :attr2($val2), ...)
        // Creates a new instance of the invocant's class with attributes from named args
        let class_name = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            // `self.bless` inside a user `method new` invoked on a mixin type
            // object (`(Color but CSS::Units[...]).new(...)`): bless the base
            // class, then compose the mixed-in roles, as `.new` does.
            ValueView::Mixin(inner, mixins) if matches!(inner.view(), ValueView::Package(_)) => {
                let base_instance = self.dispatch_bless_unallocated(inner.as_ref(), args, into)?;
                return self.compose_mixin_type_roles(base_instance, mixins);
            }
            // `self.bless` on an object that carries roles (a role pun's
            // instance, `$obj but R`): a fresh object of the same type, so
            // the base class is blessed and the roles composed again, as on
            // the mixin type object above. Future's `$f.bless`, on an object
            // made from `Future.bless` in a role with defaulted parameters.
            ValueView::Mixin(inner, mixins) if matches!(inner.view(), ValueView::Instance { .. }) => {
                let base_type = match inner.view() {
                    ValueView::Instance { class_name, .. } => Value::package(class_name),
                    _ => inner.as_ref().clone(),
                };
                let base_instance = self.dispatch_bless_unallocated(&base_type, args, into)?;
                return self.compose_mixin_type_roles(base_instance, mixins);
            }
            // `self.bless` inside a role's own `method new`, called on a
            // parameterised role (`Heap[-*].new(...)`): the role puns to the
            // class composed from `R[args]`, and that class is what is blessed.
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => {
                let base = base_name.resolve();
                let type_args = type_args.clone();
                if let Some(punned) = self.ensure_parametric_role_pun_class(&base, &type_args)? {
                    return self.dispatch_bless_unallocated(
                        &Value::package(Symbol::intern(&punned)),
                        args,
                        into,
                    );
                }
                return Err(RuntimeError::new(
                    "bless can only be called on a class or instance",
                ));
            }
            _ => {
                return Err(RuntimeError::new(
                    "bless can only be called on a class or instance",
                ));
            }
        };
        if matches!(
            class_name.as_str(),
            "Sub" | "Routine" | "Method" | "Code" | "Block"
        ) {
            return Err(RuntimeError::new(
                "getcodename requires a concrete code object",
            ));
        }
        // `.bless` on a ROLE type object puns the role, exactly like `.new`
        // does — Cro's composer builds its service as
        // `$service-type.bless(:@components)` with the `Cro::Service` role as
        // the default service type, and without the pun the instance carried
        // the role's name but none of its methods (`.start` missing).
        {
            let cn = class_name.resolve();
            if !self.types.registry().classes.contains_key(cn.as_str())
                && self.types.registry().roles.contains_key(cn.as_str())
            {
                // A plain role blesses its one persistent pun class (#20789).
                if let Some(pun) = self.ensure_plain_role_pun_class(&cn)? {
                    return self.dispatch_bless_unallocated(
                        &Value::package(Symbol::intern(&pun)),
                        args,
                        into,
                    );
                }
                // The pun is withdrawn after the bless and the instance marked
                // as the role's, exactly as `.new`'s pun does: a class left
                // registered under the role's name is what a later `R[...]`
                // pun then composed from -- a role-declared `method new`
                // calling `self.bless` on `Heap` made every later
                // `Heap[-*].new` run with the default comparator.
                self.ensure_role_punned_to_class(&cn)?;
                let constructed = self.dispatch_bless_unallocated(target, args, into);
                self.withdraw_role_pun(&cn);
                return Ok(self.types.mark_punned_role_instance(
                    class_name,
                    constructed?,
                    crate::value::ValueMap::default(),
                ));
            }
        }
        // Initialize with default attribute values. The attribute defs and the
        // BUILD/TWEAK probes come from the cached per-class NativeCtorPlan
        // (shape-only data, invalidated with the dispatch caches) instead of
        // being re-collected on every bless.
        let plan = self.native_ctor_plan(class_name);
        if into.is_none() && plan.user_populate {
            return self.build_through_user_populate(class_name, args);
        }
        // A plain class's construction from these argument keys, planned once
        // (`runtime/ctor_kernel.rs`).
        if into.is_none()
            && matches!(target.view(), ValueView::Package(_))
            && let Some(result) = self.try_ctor_kernel(class_name, &plan, &args)
        {
            return result;
        }
        if let Some(built) = self.construct_by_layer(
            class_name, &args, super::ctor_phase_plan::ConstructionPhase::BlessBuild,
            into,
        ) {
            return built;
        }
        crate::alloc_scope_named!(_sc_defaults, "bless:attr-defaults");
        let cn_resolved = class_name.as_str();
        let mut attributes = AttrMap::with_layout(plan.layout.clone());
        let mut deferred_defaults: Vec<super::attr_build_defaults::DeferredAttrDefault> =
            Vec::new();
        // The object under construction, made on the first initializer that can
        // observe `self` (see the default loop below).
        let mut early_inv: Option<Value> = into.cloned();
        let held = into.and_then(Self::self_instance_attrs).map(|cell| cell.to_map());
        // Resolve every named argument to its declared-attribute index ONCE (a
        // hash lookup each) instead of re-scanning `class_attrs` linearly per
        // argument below, and per `@`/`%` attribute in the seed loop.
        // A custom BUILD takes over the named-arg -> attribute mapping for the
        // attributes of the layer declaring it (Raku's BUILDALL runs one build
        // step per class): `bless(:address(...))` hands the value to
        // `submethod BUILD(:@address)`, it is not also stored into the attribute
        // (where a typed `has Int @.address` would reject it before BUILD runs).
        let build_owned_attrs = if plan.has_build {
            let mro_names: Vec<String> = self
                .types.class_mro(cn_resolved)
                .iter()
                .map(|s| s.as_str().to_string())
                .collect();
            self.build_owning_attr_names(&mro_names)
        } else {
            Default::default()
        };
        let arg_attr_idx: Vec<Option<u32>> = args
            .iter()
            .map(|a| match a.view() {
                ValueView::Pair(key, _) if build_owned_attrs.contains(key.as_str()) => None,
                // A private attribute (`has @!tools`) is not built from a named
                // argument: only `$.x` / `is built` ones are (BUILDALL).
                ValueView::Pair(key, _) => plan
                    .attr_index
                    .get(key.as_str())
                    .copied()
                    .filter(|&i| plan.attr_buildable[i as usize]),
                _ => None,
            })
            .collect();
        // `self.bless(:$buffer, ...)` binds named arguments before evaluating
        // attribute initializers.  A default may therefore read an attribute
        // supplied by the caller (for example, `has Int $!size = $!buffer.elems`).
        // Seed those supplied attributes first; the existing override pass
        // below keeps the final assignment semantics and handles unknown names.
        let provided_attrs = self.constructor_provided_attrs(cn_resolved, &args, &plan, &arg_attr_idx)?;
        // All of them come before the first initializer: a role's attributes
        // follow the class's own, whose initializers may read them (#24428).
        for (i, provided) in provided_attrs.iter().enumerate() {
            if let Some(provided) = provided {
                let mut value = provided.value.clone();
                if let Some(name) = plan.attr_descriptor_names[i].as_deref() {
                    value.stamp_descriptor_name(name);
                }
                attributes.insert(plan.attr_syms[i], value);
            }
        }
        // What the object to fill holds already, without an argument for it. A
        // read makes a slot `is_inited` too, so a slot with an initializer
        // counts only once it differs from its seed.
        let keeps_held = |i: usize| {
            held.as_ref().is_some_and(|held| {
                let sym = plan.attr_syms[i];
                held.is_inited(sym)
                    && (plan.class_attrs[i].default.is_none()
                        || held.get(sym) != plan.create_slots.get(sym))
            })
        };
        for (i, &attr_sym) in plan.attr_syms.iter().enumerate() {
            if let Some(held) = &held
                && keeps_held(i)
                && !attributes.contains_key(attr_sym)
                && let Some(value) = held.get(attr_sym)
            {
                attributes.insert(attr_sym, value.clone());
            }
        }
        // Without a BUILD only an argument supplies a required attribute, so the
        // check comes before the initializers and TWEAK, as in `.new`.
        if !plan.defers_initializers() {
            for (i, attr) in plan.class_attrs.iter().enumerate() {
                if let Some(reason) = &attr.is_required
                    && !arg_attr_idx.contains(&Some(i as u32))
                    && !attributes.contains_key(plan.attr_syms[i])
                {
                    // An argument that does not fit its attribute comes first.
                    for (arg, idx) in args.iter().zip(&arg_attr_idx) {
                        if let (ValueView::Pair(_, value), Some(idx)) = (arg.view(), idx) {
                            let given = &plan.class_attrs[*idx as usize];
                            let constraint = plan.attr_constraints[*idx as usize].as_deref();
                            let value = self.attr_assignment_source(
                                cn_resolved, &given.name, given.sigil, value.clone())?;
                            self.checked_attr_initial_value(
                                cn_resolved, &given.name, given.sigil, constraint, value)?;
                        }
                    }
                    return Err(RuntimeError::attribute_required(
                        &format!("{}!{}", attr.sigil, attr.name),
                        reason.as_deref(),
                    ));
                }
            }
        }
        for (i, (attr, &attr_sym)) in plan
            .class_attrs
            .iter()
            .zip(plan.attr_syms.iter())
            .enumerate()
        {
            if provided_attrs[i].is_some() || keeps_held(i) {
                continue;
            }
            let attr_name = &attr.name;
            let default = &attr.default;
            let sigil = &attr.sigil;
            let attr_type_constraint = &plan.attr_constraints[i];
            // A `@`/`%` attribute with no declared default that a bless named
            // argument provides would get an empty container here only for the
            // override loop below to immediately replace it — skip the throwaway
            // allocation (and the GC-candidate churn its drop incurs). The args
            // scan is cheap (bless calls carry few named args) relative to a
            // HashData/ArrayData allocation per unfilled construction.
            if default.is_none()
                && (*sigil == '@' || *sigil == '%')
                && arg_attr_idx.contains(&Some(i as u32))
            {
                continue;
            }
            // With a BUILD phase the initializer runs AFTER BUILD and only where
            // BUILD left the attribute alone, so the slot is seeded with the
            // no-initializer value now (runtime/attr_build_defaults.rs).
            // A MOP `Attribute.set_build` closure replaces the initializer,
            // exactly as in `.new` (Red's `%!___DIRTY_COLS_DATA___` builds a
            // `SetHash`; through `self.bless` it was left an empty Hash,
            // #18463).
            let build_override = plan
                .has_build_overrides
                .then(|| self.types.attribute_build_override(cn_resolved, attr_name))
                .flatten();
            let built_by_override = build_override.is_some();
            // An `is default(...)` value is no initializer: the container
            // holds it before BUILD.
            let is_deferred = plan.defers_initializers()
                && (default.is_some() && !attr.default_is_trait || built_by_override);
            let val = if !is_deferred && let Some(build) = build_override.clone() {
                // Rakudo calls the closure as `(object, type)`: the instance
                // built so far and the attribute's type object.
                let early = early_inv
                    .get_or_insert_with(|| Value::make_instance(class_name, attributes.clone()));
                if let Some(cell) = Self::self_instance_attrs(early) {
                    cell.commit_attrs(attributes.clone());
                }
                let early = early.clone();
                let attr_type = self
                    .types.class_attribute_default(cn_resolved, attr_name)
                    .unwrap_or_else(|| match plan.attr_seeds[i] {
                        super::AttrSeed::TypeObject(sym) => Value::package(sym),
                        _ => Value::package(crate::symbol::wk::any()),
                    });
                let built = self.call_sub_value(build, vec![early, attr_type])?;
                let built = self.list_attr_value(built, *sigil)?;
                // What the closure returns is the container, a SetHash included.
                crate::runtime::methods_signature::coerce_attr_value_by_sigil(built, *sigil)
            } else if !is_deferred
                && let Some(lit_val) = default
                    .as_ref()
                    .and_then(|a| a.literal())
                    .filter(|value| super::literal_needs_no_type_check(*sigil, value, attr_type_constraint.as_deref()))
            {
                // Fast path: simple literal defaults (e.g. native type
                // defaults like Int(0)) don't need interpretation. A `Nil`
                // initializer (`has $.n = Nil`) resets the Scalar to its
                // default, as `.new` does.
                let val = self.attr_initial_value(cn_resolved, attr_name, *sigil, lit_val.into_owned())?;
                if *sigil == '$' && val.is_nil() {
                    self.attr_store_nil_default(cn_resolved, attr_name, '$', val)
                } else {
                    val
                }
            } else if !is_deferred
                && attr.default_is_seed
                && let Some(zero) = attr_type_constraint
                    .as_deref()
                    .and_then(crate::runtime::methods_object::native_scalar_default)
            {
                // An alias of a native type spells its seed as a type name.
                zero
            } else if !is_deferred
                && attr.default_is_seed
                && let Some(seed) = plan.seed_defaults.get(i).and_then(|m| m.get())
            {
                // The parser's synthesized type-object default (`has Str $.x`)
                // already evaluated for this class: the same memo `.new`'s
                // native constructor reads (`NativeCtorPlan::seed_defaults`).
                crate::runtime::methods_signature::coerce_attr_value_by_sigil(seed.clone(), *sigil)
            } else if !is_deferred && let Some(arg) = default {
                // Bind `self`/`?CLASS`/the already-set attributes and switch
                // to the class package for class-scoped sub lookups — the
                // shared per-default env-setup (ADR-0019 D2c-5) also used by
                // `dispatch_new` and the native default-ctor fast path.
                // `.bless` needs this exactly like `.new` does: a default
                // expression referencing a class-scoped `sub` or a bare
                // nested-class type name resolves the same way either way.
                // `self` in an initializer IS the object being blessed
                // (see `dispatch_new`), kept current with the attributes
                // settled so far.
                let early = early_inv
                    .get_or_insert_with(|| Value::make_instance(class_name, attributes.clone()));
                if let Some(cell) = Self::self_instance_attrs(early) {
                    cell.commit_attrs(attributes.clone());
                }
                let early = early.clone();
                let val = self.eval_attr_default_expr(
                    cn_resolved,
                    class_name,
                    arg,
                    &early,
                    &attributes,
                    crate::runtime::attr_build_defaults::AttrDeclScope::of(attr),
                )?;
                let val = self.list_attr_value(val, *sigil)?;
                // Remember a seed default's type object for the next
                // construction, under the condition `.new`'s native
                // constructor memoizes it: the value is a type object that
                // passes the attribute's type check.
                if attr.default_is_seed
                    && matches!(val.view(), ValueView::Package(_))
                    && attr_type_constraint
                        .as_deref()
                        .is_none_or(|c| self.type_matches_value(c, &val))
                    && let Some(cell) = plan.seed_defaults.get(i)
                {
                    let _ = cell.set(val.clone());
                }
                let val = self.attr_initial_value(cn_resolved, attr_name, *sigil, val)?;
                if *sigil == '$' && val.is_nil() {
                    self.attr_store_nil_default(cn_resolved, attr_name, '$', val)
                } else {
                    val
                }
            } else if *sigil == '@' || *sigil == '%' {
                // An `is Type` container trait (`has %.h is TypeConverter`)
                // builds an instance of that type, exactly like `dispatch_new`'s
                // `seed_attr_value` — a plain empty container here would strip
                // the type (DBIish's `has %.Converter is DBDish::TypeConverter`
                // lost its STORE/convert-function surface through bless).
                if let Some(type_name) = plan.attr_is_types.get(attr_name).cloned() {
                    self.build_is_type_container(&type_name, *sigil)
                } else if let Some(dims) = &attr.declared_shape {
                    self.shaped_attr_value(cn_resolved, attr_name, dims, None)?
                } else if *sigil == '@' {
                    // A `@`-sigil attribute with no default is an empty Array,
                    // not Nil (matches `dispatch_new`). Leaving it Nil makes
                    // `@!attr.elems` return 1 (Any.elems) and corrupts guards.
                    let mut arr = Value::real_array(Vec::new());
                    if let Some(tc) = attr_type_constraint.clone() {
                        arr = self.tag_container_metadata(
                            arr,
                            super::ContainerTypeInfo {
                                declared_type:
                                    crate::native_types::native_array_declared_type('@', &tc),
                                value_type: tc,
                                key_type: None,
                            },
                        );
                    }
                    arr
                } else {
                    // A `%`-sigil attribute with no default is an empty Hash.
                    Value::hash(ValueMap::default())
                }
            } else {
                // Native types have zero/empty defaults instead of Nil.
                // The plan's type_constraints carry the same MRO-wide map
                // `get_attr_type_constraint` would walk per attribute.
                // A non-native attribute with no default seeds its nominal
                // type object (`has $!z` reads as Any, `has Int $!x` as Int),
                // matching raku — not Nil.
                // The seed is pure class shape, precomputed in the plan: this
                // used to re-run a `type_constraints` lookup, a
                // `nominal_type_object_name_for_constraint` walk and a
                // `Symbol::intern` for EVERY unfilled attribute of EVERY bless.
                match plan.attr_seeds[i] {
                    // BUILD sees the `is default(...)` value (#26014).
                    _ if is_deferred
                        && let Some(held) = self.types.class_attribute_default(cn_resolved, attr_name) => held,
                    super::AttrSeed::NativeInt => Value::int(0),
                    super::AttrSeed::NativeNum => Value::num(0.0),
                    super::AttrSeed::NativeStr => Value::str(String::new()),
                    super::AttrSeed::TypeObject(sym) => Value::package(sym),
                    // `@`/`%` attributes never reach here (the container arm
                    // above handles them); seed defensively as raku's `Any`.
                    super::AttrSeed::Container => Value::package(crate::symbol::wk::any()),
                }
            };
            if is_deferred {
                deferred_defaults.push(super::attr_build_defaults::DeferredAttrDefault {
                    name: attr_name.clone(),
                    sigil: *sigil,
                    default: default.clone(),
                    captured_env: attr.captured_env.clone(),
                    captured_unit: attr.captured_unit,
                    declaring_package: attr.declaring_package,
                    role_param_bindings: attr.role_param_bindings.clone(),
                    build_override,
                    seed: val.clone(),
                    default_is_seed: attr.default_is_seed,
                    default_is_trait: attr.default_is_trait,
                    plan_index: Some(i),
                });
            }
            // What no initializer wrote is the slot's seed: an attribute with
            // no initializer, the parser's synthesized type-object default,
            // and one whose initializer waits for BUILD (`nqp::attrinited`).
            // A `set_build` closure is an initializer the program supplied.
            let seeds = (default.is_none() || attr.default_is_seed) && !built_by_override;
            let val = if seeds || is_deferred {
                val
            } else {
                self.checked_attr_initial_value(
                    cn_resolved,
                    attr_name,
                    *sigil,
                    attr_type_constraint.as_deref(),
                    val,
                )?
            };
            let mut val = Self::itemize_attr_store_value(*sigil, val);
            if let Some(name) = plan.attr_descriptor_names[i].as_deref() {
                val.stamp_descriptor_name(name);
            }
            if seeds || is_deferred {
                attributes.insert_seed(attr_sym, val);
            } else if plan.attr_binds[i] {
                crate::runtime::constructor_binding::bind_constructor_attribute(&mut attributes, attr_sym, attr_name, val);
            } else {
                attributes.insert(attr_sym, val);
            }
        }
        crate::alloc_scope_end!(_sc_defaults);
        crate::alloc_scope_named!(_sc_named, "bless:named-args");
        // Override with named args from bless call. A key that names a declared
        // attribute reuses its pre-interned Symbol (the common case — `|%_`
        // passthrough in a user `new`); anything else interns as before.
        // `bless(*%attrinit)` binds its named arguments into a hash, so of
        // several arguments naming one attribute only the last is ever
        // assigned (`self.bless(|%_, :v(3))` overrides a caller's `:v<bad>`
        // without type-checking it).
        let mut last_arg_for_attr: Vec<Option<usize>> = vec![None; plan.class_attrs.len()];
        for (arg_idx, attr_idx) in arg_attr_idx.iter().enumerate() {
            if let Some(i) = attr_idx {
                last_arg_for_attr[*i as usize] = Some(arg_idx);
            }
        }
        for (arg_idx, (arg, attr_idx)) in args.iter().zip(arg_attr_idx.iter()).enumerate() {
            if let ValueView::Pair(key, value) = arg.view() {
                if build_owned_attrs.contains(key.as_str()) {
                    continue;
                }
                match attr_idx.map(|i| i as usize) {
                    Some(i) if last_arg_for_attr[i] != Some(arg_idx) => None,
                    Some(i) => {
                        if plan.attr_binds[i] {
                            let needs_check = match plan.store_check_needed.get(i) {
                                Some(memo) => *memo.get_or_init(|| {
                                    self.attr_store_has_constraint(cn_resolved, key)
                                }),
                                None => true,
                            };
                            if needs_check {
                                self.check_bound_attr_value(cn_resolved, key, '$', value)?;
                            }
                            crate::runtime::constructor_binding::bind_constructor_attribute(
                                &mut attributes, plan.attr_syms[i], key, value.clone(),
                            );
                            deferred_defaults.retain(|d| d.name.as_str() != &**key);
                            continue;
                        }
                        let sigil = plan.class_attrs[i].sigil;
                        // The argument that seeded the attribute above was
                        // coerced there already: reuse that value instead of
                        // coercing (a `%` attribute: building a Hash) again.
                        let seeded = provided_attrs[i]
                            .as_ref()
                            .filter(|p| p.arg_idx == arg_idx);
                        let mut value = value.deref_container();
                        // A Proxy is FETCHed as it lands in the attribute's
                        // Scalar, as in `.new`.
                        if seeded.is_none() && sigil == '$' && value.is_proxy_value() {
                            value = self.auto_fetch_proxy(&value)?;
                        }
                        // Sigil-coerce like `dispatch_new` does: a `%`-attribute
                        // provided as a (list of) Pair(s) becomes a Hash, a
                        // `@`-attribute provided as a List becomes an Array
                        // (META6's `multi method new(*%items) { self.bless(|%items) }`
                        // passes `provides => ("Test::META" => "lib/...",)`).
                        let coerced = if let Some(seeded) = seeded {
                            seeded.value.clone()
                        } else if let Some(type_name) = plan.attr_is_types.get(key.as_str())
                        {
                            // An `is Type` container is owned by its declared
                            // container type, not by the generic sigil
                            // assignment. In particular, `has @.x is List`
                            // must keep a supplied List as a List when
                            // `self.bless(|%args)` is used by a custom `new`.
                            self.coerce_value_to_is_type(type_name, sigil, value.clone(), true)?
                        } else {
                            let value =
                                self.attr_assignment_source(cn_resolved, key, sigil, value.clone())?;
                            crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(value, sigil)
                        };
                        let coerced = match plan.attr_constraints[i].as_ref() {
                            Some(tc)
                                if seeded.is_none() && sigil == '$' =>
                            {
                                self.attr_converted_value(key, tc, coerced)?
                            }
                            _ => coerced,
                        };
                        // Raku: assigning `Nil` to a scalar container resets it
                        // to the container's declared type default (see the
                        // matching seed in `provided_attrs` above).
                        let coerced = if let Some(seeded) = seeded.filter(|p| p.from_nil) {
                            seeded.value.clone()
                        } else if seeded.is_none() && sigil == '$' && coerced.is_nil() {
                            self.attr_store_nil_default(
                                cn_resolved,
                                &plan.class_attrs[i].name,
                                '$',
                                coerced,
                            )
                        } else {
                            // The attribute's type (a `subset` included) and
                            // `where` clause hold for a blessed value as they
                            // do for an assigned one, as in `.new`.
                            // Skipped when the attribute has neither a type nor
                            // a `where` (memoized on the plan): the check would
                            // return the value unchanged.
                            let needs_check = sigil == '&'
                                || sigil == '$'
                                && match plan.store_check_needed.get(i) {
                                    Some(memo) => *memo.get_or_init(|| {
                                        self.attr_store_has_constraint(
                                            cn_resolved,
                                            &plan.class_attrs[i].name,
                                        )
                                    }),
                                    None => true,
                                };
                            let checked = if needs_check {
                                self.check_attr_store_type(
                                    cn_resolved,
                                    &plan.class_attrs[i].name,
                                    sigil,
                                    coerced,
                                )?
                            } else {
                                coerced
                            };
                            Self::itemize_attr_store_value(sigil, checked)
                        };
                        attributes.insert(plan.attr_syms[i], coerced)
                    }
                    // Raku's default BUILDALL ignores a named argument that names
                    // no attribute; storing it would make `eqv` compare a key the
                    // object is not supposed to have. See
                    // `NativeCtorPlan::attrs_fully_known`.
                    None if plan.attrs_fully_known => None,
                    None => attributes.insert(key.clone(), value.clone()),
                };
                // An attribute the caller supplied never gets its initializer;
                // a private one is not supplied by a name alone.
                if attr_idx.is_some() || !plan.attrs_fully_known {
                    deferred_defaults.retain(|d| d.name.as_str() != &**key);
                }
            }
        }
        crate::alloc_scope_end!(_sc_named);
        crate::alloc_scope_named!(_sc_container, "bless:container-subclass");
        // Array-subclass construction: an `is Array` subclass reaches the base
        // `Array.new(1, 2, 3)` semantics through `nextwith(|@values)` in its own
        // `new`, which lands here as `bless` with positional (non-Pair) args.
        // Those positional args become the elements of the backing array
        // storage (which `Array` methods on the instance delegate to). Only
        // touch the storage when there are positional args, so a plain
        // named-args `bless` keeps the empty storage seeded by `dispatch_new`.
        // The MRO is read once for the container-subclass checks and the
        // native payload seeding below.
        let class_mro = self.types.class_mro(cn_resolved);
        if class_mro
            .iter()
            .any(|n| *n == crate::sym!("Array") || *n == crate::sym!("List"))
        {
            // ADR-0054 S4: a `Slip` value always flattens into a slurpy
            // positional list context, regardless of call-site `|` syntax.
            // `nextwith(|@values)` already spreads at the call site, but a
            // plain (non-`|`) Slip-valued arg reaching `bless` directly
            // (e.g. `self.bless($existing.Slip)`) must still flatten here,
            // mirroring `builtin_map`/`builtin_grep`.
            let elems: Vec<Value> = args
                .iter()
                .flat_map(|a| -> Vec<Value> {
                    if let ValueView::Slip(items) = a.view() {
                        items
                            .iter()
                            .filter(|i| !i.is_string_pair_value())
                            .cloned()
                            .collect()
                    } else if !a.is_string_pair_value() {
                        vec![a.clone()]
                    } else {
                        vec![]
                    }
                })
                .collect();
            if !elems.is_empty() || !attributes.contains_key(crate::symbol::wk::array_storage()) {
                let storage = self.positional_subclass_storage(cn_resolved, elems)?;
                attributes.insert("__mutsu_array_storage", storage);
            }
        }
        // Hash-subclass construction: an `is Hash`/`is Map` subclass gets its
        // backing storage here. `bless`'s named arguments only initialize
        // attributes and feed BUILD/TWEAK (Rakudo's `bless(*%attrinit)`), so
        // they never become hash entries: PDF's `PDF::COS::Dict.new` calls
        // `self.bless(:$dict, :$seen-lock, |c)`, and every Dict carried
        // `dict` and `seen-lock` keys (#13087). `Hash.new(a => 1)` on a
        // subclass stores its pairs through `dispatch_new` instead.
        // Bare positional args are folded as alternating key/value entries.
        if class_mro
            .iter()
            .any(|n| *n == crate::sym!("Hash") || *n == crate::sym!("Map"))
        {
            let hash_args: Vec<Value> = args
                .iter()
                .filter(|a| !matches!(a.view(), ValueView::Pair(..)))
                .cloned()
                .collect();
            if !hash_args.is_empty() || !attributes.contains_key(crate::symbol::wk::hash_storage()) {
                let storage = self.associative_subclass_storage(cn_resolved, hash_args)?;
                attributes.insert("__mutsu_hash_storage", storage);
            }
        }
        let mut positional_args: Vec<Value> = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .cloned()
            .collect();
        self.int_payload_argument(&class_mro, &mut positional_args)?;
        super::seed_native_subclass_payloads(&mut attributes, &class_mro, &args, &positional_args);
        self.seed_iteration_buffer_storage(cn_resolved, &mut attributes, &class_mro);
        self.seed_concurrency_payload(&mut attributes, &class_mro, &args);
        self.seed_failure_payload(&mut attributes, &class_mro, &positional_args)?;
        self.seed_repository_state(&mut attributes, &class_mro, &args);
        // `bless` can receive a typed `@`/`%` attribute through a custom
        // constructor (`self.bless(|%args)`).  Apply the same element checks
        // and container metadata as the native `.new` path before the
        // attribute map becomes the instance's backing storage.
        for ((attr, &attr_sym), elem_type) in plan
            .class_attrs
            .iter()
            .zip(plan.attr_syms.iter())
            .zip(plan.attr_constraints.iter())
        {
            if !matches!(attr.sigil, '@' | '%') {
                continue;
            }
            let Some(elem_type) = elem_type else {
                continue;
            };
            if let Some(value) = attributes.get(attr_sym).cloned() {
                // `has Str:D @.e` is an `Array[Str:D]`; the smiley is recorded
                // apart from the type constraint (`attribute_smileys`).
                let elem_type =
                    self.attribute_reported_constraint(cn_resolved, &attr.name, elem_type);
                let tagged =
                    self.finalize_typed_container_attr(
                        attr.declaring_package,
                        &attr.name,
                        attr.sigil,
                        &elem_type,
                        value,
                    )?;
                attributes.rewrite(attr_sym, tagged);
            }
        }
        // See `quanthash_subclass`: a `Set`/`Bag`/`Mix` (or `*Hash`) subclass
        // keeps its entries in `__baggy_data__`.
        self.seed_quanthash_storage(class_name, &mut attributes, &positional_args)?;
        // Embed `is default(...)` element defaults into `@`/`%` containers.
        self.apply_container_attribute_defaults(class_name, &mut attributes);
        crate::alloc_scope_end!(_sc_container);
        // Build the instance BEFORE the BUILD/TWEAK phases and thread its shared
        // attribute cell through them (raku semantics: `self` inside BUILD/TWEAK
        // IS the constructed object — same identity, mutations through a stored
        // `self` alias stay visible). This also drops the former per-phase-step
        // AttrMap clones + phantom intermediate instances (each of which was
        // queued for DESTROY).
        crate::alloc_scope_named!(_sc_mk, "bless:make-instance");
        let inv = match early_inv {
            Some(inv) => {
                if let Some(cell) = Self::self_instance_attrs(&inv) {
                    cell.commit_attrs(attributes);
                }
                inv
            }
            None => Value::make_instance(class_name, attributes),
        };
        crate::alloc_scope_end!(_sc_mk);
        // The REPR allocates before BUILD/TWEAK run, as rakudo's `CREATE`
        // does: an `is repr('CStruct')` `self` there already has its native
        // body, so a native call can take it (#20178).
        self.install_cstruct_storage(&inv);
        // Run BUILD/TWEAK submethods in MRO order (base-first). The whole BUILD
        // walk (per-MRO-class registry probes + role-submethod ordering) is
        // skipped when the plan says no class or composed role declares one.
        if plan.defers_initializers() {
            crate::alloc_scope!("bless:build-phase");
            self.push_build_write_frame(&inv);
            self.stage_ancestor_attr_defaults(cn_resolved, class_name, &inv, &deferred_defaults);
            let build_result = self.run_bless_build_phase(class_name, &inv, &args);
            let build_writes = self.types.pop_build_write_frame();
            // `fail` inside an ancestor's TWEAK: the Failure is the result.
            if let Err(failure) = build_result? {
                return Ok(failure);
            }
            self.enforce_required_attributes_after_build(class_name, &inv, &args, &build_writes)?;
            // Now that BUILD has had its say, apply the initializers it left
            // untouched (raku's order; see runtime/attr_build_defaults.rs).
            if !deferred_defaults.is_empty() {
                self.apply_post_build_attr_defaults(
                    cn_resolved,
                    class_name,
                    &inv,
                    &deferred_defaults,
                    &build_writes,
                    Some(&plan),
                )?;
                self.type_deferred_containers(cn_resolved, &plan, &inv, &deferred_defaults)?;
            }
        }
        // A definite type (`has Int:D $.x`) holds before TWEAK runs, as in the
        // default constructor.
        if plan.has_smiley
            && let Some(cell) = Self::self_instance_attrs(&inv)
        {
            let attrs = cell.to_map();
            self.enforce_attribute_smiley_constraints(cn_resolved, &attrs, None)?;
        }
        // `bless` passes its named arguments through to BUILD and TWEAK (as
        // `BUILDALL` does), so a `submethod BUILD(:$!attr!)` with a required named
        // parameter binds -- the args are also pre-folded into `attributes` above
        // for the common no-explicit-BUILD case.
        if plan.has_tweak {
            crate::alloc_scope!("bless:tweak-phase");
            match self.run_tweak_phase(class_name, &inv, &args)? {
                Ok(()) => {}
                // `fail` inside TWEAK: return the Failure instead of the instance.
                Err(failure) => return Ok(failure),
            }
        }
        Ok(inv)
    }

    /// Give the arrays and hashes that the postponed initializers `deferred`
    /// left in `inv` the declared element type, which their elements must fit:
    /// `has Int @.a = 1, 2` is an `Array[Int]` beside a `BUILD` too (#26014).
    // Cost: O(d * (a + e)), d = such initializers, a = attributes, e = the
    // elements of one.
    fn type_deferred_containers(
        &mut self,
        class: &str,
        plan: &NativeCtorPlan,
        inv: &Value,
        deferred: &[super::attr_build_defaults::DeferredAttrDefault],
    ) -> Result<(), RuntimeError> {
        let Some(cell) = Self::self_instance_attrs(inv) else {
            return Ok(());
        };
        for d in deferred.iter().filter(|d| matches!(d.sigil, '@' | '%')) {
            let Some(i) = d.plan_index else {
                continue;
            };
            let Some(element) = &plan.attr_constraints[i] else {
                continue;
            };
            let key = plan.attr_syms[i];
            let Some(value) = cell.as_map().get(key).cloned() else {
                continue;
            };
            if plan.attr_binds[i] || self.types.has_container_type_metadata(&value) {
                continue;
            }
            let element = self.attribute_reported_constraint(class, &d.name, element);
            let typed = self.finalize_typed_container_attr(
                d.declaring_package, &d.name, d.sigil, &element, value,
            )?;
            cell.with_map_mut(|map| map.rewrite(key, typed));
        }
        Ok(())
    }

    /// Fail unless every `is required` attribute of `class_key` has a value on
    /// the freshly built `inv`. The counterpart of the post-BUILD check the
    /// default constructor runs (`methods_object_dispatch_new.rs`), and it
    /// reads "unset" the same way: `Nil`, absent, or the `Any` type object the
    /// pre-BUILD seed leaves on an untyped attribute.
    pub(crate) fn enforce_required_attributes_after_build(
        &mut self,
        class_sym: crate::symbol::Symbol,
        inv: &Value,
        args: &[Value],
        build_writes: &std::collections::HashSet<Symbol>,
    ) -> Result<(), RuntimeError> {
        self.enforce_required_attributes_through(class_sym, inv, args, build_writes, None)
    }

    /// [`Self::enforce_required_attributes_after_build`] for the attributes of
    /// the class `through` and of its ancestors only; `None`: for all.
    // Cost: O(a * (a + m)), a = attributes, m = MRO length; O(a) when none is
    // required.
    pub(crate) fn enforce_required_attributes_through(
        &mut self,
        class_sym: crate::symbol::Symbol,
        inv: &Value,
        args: &[Value],
        build_writes: &std::collections::HashSet<Symbol>,
        through: Option<Symbol>,
    ) -> Result<(), RuntimeError> {
        // The attribute list is class shape: the cached per-class plan holds
        // it (dropped with the dispatch caches at every class-shape mutation),
        // so a construction does not re-collect it from the MRO. The class
        // arrives interned: a by-name key would re-intern it on every
        // construction.
        let plan = self.native_ctor_plan(class_sym);
        let class_attrs_info = &*plan.class_attrs;
        if !class_attrs_info.iter().any(|a| a.is_required.is_some()) {
            return Ok(());
        }
        let ValueView::Instance { attributes, .. } = inv.view() else {
            return Ok(());
        };
        let attrs = attributes.as_map();
        // An argument for an attribute whose class has a BUILD goes to BUILD.
        let build_owned_attrs = if plan.has_build {
            self.build_owning_attr_names(&self.types.mro_readonly(class_sym.as_str()))
        } else {
            Default::default()
        };
        for (i, attr) in class_attrs_info.iter().enumerate() {
            let Some(reason) = &attr.is_required else {
                continue;
            };
            if let Some(through) = through {
                let mro = self.types.class_mro(class_sym.as_str());
                let position = |c: Symbol| mro.iter().position(|m| *m == c).unwrap_or(0);
                let owner = attr
                    .declaring_package
                    .map(|p| self.attr_default_own_class(class_sym, p.as_str()));
                if owner.map_or(0, position) < position(through) {
                    continue;
                }
            }
            // A named argument naming the attribute settles it, whatever it
            // carries: `C.new(:x(Int))` really did supply a value, and it is a
            // type object.
            if plan.attr_buildable[i]
                && !build_owned_attrs.contains(&attr.name)
                && args.iter().any(|a| match a.view() {
                    ValueView::Pair(k, _) => *k == attr.name,
                    _ => false,
                })
            {
                continue;
            }
            let key = super::attribute_storage_key(class_attrs_info, &attr.name, attr.sigil);
            // Unset is: absent, `Nil`, or still holding a TYPE OBJECT -- which
            // is what the pre-BUILD seed leaves (`Any` for an untyped
            // attribute, the declared type for `has Str $.key is required`).
            // Checking only for `Any` is why a TYPED required attribute went
            // unnoticed.
            // What BUILD assigned counts, undefined or not; an `@` or `%`
            // attribute nobody has touched holds its empty seed.
            let is_unset = match attrs.get(key).map(Value::view) {
                Some(ValueView::Nil | ValueView::Package(_)) | None => {
                    self.types
                        .required_attr_unset_after_build(class_sym.as_str(), &attrs, &attr.name, key, build_writes)
                        || !build_writes.contains(&key)
                }
                Some(ValueView::Array(..) | ValueView::Hash(_)) => {
                    !attrs.is_inited(key) && !build_writes.contains(&key)
                }
                Some(_) => false,
            };
            if is_unset {
                return Err(RuntimeError::attribute_required(
                    &format!("{}!{}", attr.sigil, attr.name),
                    reason.as_deref(),
                ));
            }
        }
        Ok(())
    }

    /// Build an object of `class_sym` through the `POPULATE` its class declares
    /// (`Mu.bless` is `nqp::create(self).POPULATE(%attrinit)`): the object is
    /// allocated only, the method gets the named arguments as one hash, and
    /// what it answers is what the constructor answers. The native build is
    /// `Mu.POPULATE`, which its `callsame` reaches (`mu_base.rs`).
    ///
    /// Positional arguments are what a built-in ancestor's constructor hands
    /// its own payload in (`class D is Date`); that object is built first, and
    /// `Mu.POPULATE` answers it as it is.
    // Cost: O(a + c) excluding the user method, a = arguments and c = class attributes.
    fn build_through_user_populate(
        &mut self,
        class_sym: Symbol,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class = Value::package(class_sym);
        let object = self.create_instance(class_sym);
        self.install_cstruct_storage(&object);
        let mut attrinit = ValueMap::default();
        for arg in &args {
            if let ValueView::Pair(key, value) = arg.view() {
                attrinit.insert(key.to_string(), value.clone());
            }
        }
        let prebuilt = args
            .iter()
            .any(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        if prebuilt {
            self.dispatch_bless_unallocated(&class, args, Some(&object))?;
            if let Some(cell) = Self::self_instance_attrs(&object) {
                self.types
                    .prebuilt_cells
                    .push(crate::gc::Gc::as_ptr(&cell) as usize);
            }
        }
        // The user method itself, or its proto: `call_method_with_values`
        // finds `Mu`'s own row first.
        let init = [Value::hash_bare_values(attrinit)];
        let answer = self
            .try_proto_method_body(&object, "POPULATE", &init)
            .or_else(|| self.try_dispatch_compiled_method_direct(&object, "POPULATE", &init))
            .unwrap_or_else(|| {
                self.call_method_with_values(object, "POPULATE", init.to_vec())
            });
        if prebuilt {
            self.types.prebuilt_cells.pop();
        }
        answer
    }

    /// Whether `instance` was built before its user `POPULATE` runs (see
    /// [`Self::build_through_user_populate`]).
    // Cost: O(d), d = nested user `POPULATE` calls in flight on such objects.
    pub(crate) fn is_prebuilt(&self, instance: &Value) -> bool {
        Self::self_instance_attrs(instance).is_some_and(|c| {
            let addr = crate::gc::Gc::as_ptr(&c) as usize;
            self.types.prebuilt_cells.contains(&addr)
        })
    }

    /// Native `bless` entry for the VM: dispatch straight to `dispatch_bless`,
    /// skipping the interpreter's generic method-dispatch scan (lever A).
    /// Only a registered class with no user-defined (or role-composed) `bless`
    /// override qualifies; everything else returns `None` and falls back to
    /// the interpreter, whose scan handles user overrides / builtin receivers.
    pub(crate) fn try_native_bless(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        self.native_bless_applies(target)
            .then(|| self.dispatch_bless_call(target, args.to_vec()))
    }

    /// Whether [`Self::try_native_bless`] answers for `target`: a registered
    /// class (or its instance) with no user or role-composed `bless`. A caller
    /// that owns its argument list asks this, then hands the list to
    /// [`Self::dispatch_bless`] without the copy.
    // Cost: O(1): a registry probe and the class's cached plan flag.
    pub(crate) fn native_bless_applies(&mut self, target: &Value) -> bool {
        let class_name = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return false,
        };
        // The user-`bless`-override probe is cached in the per-class plan (an
        // MRO + registry scan otherwise paid on every construction).
        self.types.registry().classes.contains_key(class_name.as_str())
            && !self.native_ctor_plan(class_name).has_custom_bless
    }

    /// The BUILD phase of `bless`: invoke every BUILD submethod (own and
    /// role-composed) across the MRO in base-first order against `inv`'s shared
    /// attribute cell (every step sees and mutates the same live object), with
    /// the early TWEAK steps in between (`ctor_early_tweaks`). Unlike
    /// `run_build_phase`, a `fail` inside BUILD propagates as an error here; a
    /// `fail` inside an early TWEAK is `Ok(Err(failure))`.
    fn run_bless_build_phase(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        args: &[Value],
    ) -> PhaseResult {
        let phase = super::ctor_phase_plan::ConstructionPhase::BlessBuild;
        self.run_build_and_early_tweaks(class_name, inv, args, phase)
    }

    /// Run the TWEAK phase of construction: invoke every TWEAK submethod (own and
    /// role-composed) across the MRO in base-first order against `inv`'s shared
    /// attribute cell (every step sees — and mutates — the same live object).
    /// `tweak_args` are the constructor's named arguments, passed through to each
    /// TWEAK so a `submethod TWEAK(:$y)` signature binds them (the `.new` path
    /// passes the original args; `self.bless` passes none). Extracted so the
    /// native default constructor can reuse the exact same TWEAK
    /// ordering/dispatch instead of duplicating it (Track A ③ ctor: a class whose
    /// only non-simple feature is TWEAK is native-default constructible, then
    /// runs TWEAK here).
    pub(crate) fn run_tweak_phase(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        tweak_args: &[Value],
    ) -> PhaseResult {
        // `fail` inside TWEAK yields a Failure `.new` returns, not an error
        // (Raku: the Failure only throws when the object is used).
        // The TWEAK steps that ran inside the BUILD phase are over.
        let plan = self.native_ctor_plan(class_name);
        self.run_construction_phase_steps(
            class_name,
            inv,
            tweak_args,
            super::ctor_phase_plan::ConstructionPhase::Tweak,
            plan.early_tweaks.len()..plan.tweak_steps.len(),
        )
    }

    /// Run the BUILD phase of construction: invoke every BUILD submethod (own and
    /// role-composed) across the MRO in base-first order against `inv`'s shared
    /// attribute cell, passing the constructor's named args. Mirrors the BUILD
    /// loop in the full `.new` path, including its `fail` semantics: a `fail`
    /// inside BUILD does not propagate as an error but yields a `Failure`
    /// instance to return from `.new`. The result is therefore `Ok(Ok(()))` on
    /// success, `Ok(Err(failure))` when a BUILD failed (the caller returns that
    /// `Failure` value), or `Err(e)` for a real error. Extracted so the native
    /// default constructor can reuse it (Track A ③ ctor).
    pub(crate) fn run_build_phase(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        build_args: &[Value],
    ) -> PhaseResult {
        // Historical asymmetry preserved: a role-submethod `fail` propagates as
        // an error, a class-step `fail` becomes the returned `Failure`.
        let phase = super::ctor_phase_plan::ConstructionPhase::Build;
        self.run_build_and_early_tweaks(class_name, inv, build_args, phase)
    }


    /// Dispatch the CREATE method for CustomType and Package targets.
    /// `Mu.CREATE`, the row's answer (ADR-11276 §9.223): a bare allocation
    /// of the receiver's class. An `is repr<Uninstantiable>` type object dies
    /// as `.new` and `.bless` do, and an `is repr('CStruct')` object gets its
    /// zeroed native body, as `nqp::create` gives it (ADR-11209). `None` for a
    /// receiver that is not an object.
    // Cost: O(d * a), d = ancestors of the class, a = its attributes (the
    // default slots, built once per class).
    pub(crate) fn mu_create(&mut self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        if let ValueView::Package(name) = target.view()
            && let Some(err) = self.types.uninstantiable_error(name.as_str())
        {
            return Some(Err(err));
        }
        if let ValueView::Package(name) = target.view()
            && self.types.is_subset_type_name(name.as_str())
        {
            return Some(Err(RuntimeError::constrained_type_instantiation(
                &crate::value::user_facing_type_name(name.as_str()),
            )));
        }
        let result = self.dispatch_create(target)?;
        if let Ok(instance) = &result {
            self.install_cstruct_storage(instance);
        }
        Some(result)
    }

    pub(crate) fn dispatch_create(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        match target.view() {
            ValueView::CustomType(c) => Some(Ok(Value::custom_type_instance(
                c.id,
                c.how.clone(),
                c.repr.clone(),
                c.name,
                std::sync::Arc::new(ValueMap::default()),
                crate::value::next_instance_id(),
            ))),
            ValueView::Package(class_name) => Some(Ok(self.create_instance(class_name))),
            // `Mu.CREATE` is `nqp::create(self)`: on a defined invocant it
            // allocates a fresh, uninitialised object of the same class
            // (`self.CREATE!SET-SELF(...)` inside a `clone` override).
            ValueView::Instance { class_name, .. } => Some(Ok(self.create_instance(class_name))),
            ValueView::Mixin(..) => self.nqp_create_mixin(target),
            _ => None,
        }
    }

    /// Build the attribute map for a freshly `CREATE`d instance: every declared
    /// attribute keyed by its bare name with a type-default empty value (native
    /// numerics → 0, `str` → "", everything else → its nominal type object —
    /// `Any` when untyped). Unlike `bless`, this does not evaluate
    /// `has $.x = EXPR` default expressions. Built once per class, into
    /// `NativeCtorPlan::create_slots`.
    // Cost: O(d * a), d = ancestors of the class, a = its attributes.
    pub(super) fn create_default_attr_slots(
        &mut self,
        class_name: &str,
        layout: &std::sync::Arc<crate::value::ClassLayout>,
    ) -> AttrMap {
        if !self.types.registry().classes.contains_key(class_name) {
            return AttrMap::new();
        }
        let class_attrs = self.types.collect_class_attributes(class_name);
        let mut attributes = AttrMap::with_layout(layout.clone());
        for attr in class_attrs {
            let attr_name = attr.name;
            let type_constraint = self.get_attr_type_constraint(class_name, &attr_name);
            // `has %.h is SetHash` holds the type until something builds it.
            let is_type = self
                .types
                .registry()
                .class_attribute_is_types
                .get(&(class_name.to_string(), attr_name.clone()))
                .cloned();
            if let Some(is_type) = is_type {
                attributes.insert(attr_name, Value::package(Symbol::intern(&is_type)));
                continue;
            }
            // `is default(4)` belongs to the container, not to an initializer.
            if attr.default_is_trait
                && attr.sigil == '$'
                && let Some(value) = attr.default.as_ref().and_then(|default| default.literal())
            {
                attributes.insert(attr_name, value.into_owned());
                continue;
            }
            // A `@`/`%` attribute is an empty container, never its element
            // type's default (`has int @!a` must not seed `0`).
            if attr.sigil == '@' {
                let mut arr = Value::real_array(Vec::new());
                if let Some(tc) = type_constraint {
                    // With the smiley: `has Str:D @.e` starts as `Array[Str:D]`.
                    let tc = self.attribute_reported_constraint(class_name, &attr_name, &tc);
                    arr = self.tag_container_metadata(
                        arr,
                        super::ContainerTypeInfo {
                            declared_type: crate::native_types::native_array_declared_type(
                                '@', &tc,
                            ),
                            value_type: tc,
                            key_type: None,
                        },
                    );
                }
                attributes.insert(attr_name, arr);
                continue;
            }
            if attr.sigil == '%' {
                // The container `bless` seeds (`seed_attr_value`): the declared
                // value type and, for `has %!h{Mu}`, an object hash's key type
                // (#22441, Algorithm::Dijkstra's `self.CREATE`).
                let h = Value::hash(ValueMap::default());
                let seed = match type_constraint {
                    Some(tc) => {
                        let tc = self.attribute_reported_constraint(class_name, &attr_name, &tc);
                        let (value_type, key_type) =
                            crate::runtime::types::split_object_hash_constraint(&tc);
                        self.tag_container_metadata(
                            h,
                            super::ContainerTypeInfo {
                                value_type: value_type.to_string(),
                                key_type: key_type.map(str::to_string),
                                declared_type: None,
                            },
                        )
                    }
                    None => h,
                };
                attributes.insert(attr_name, seed);
                continue;
            }
            let val = match type_constraint.as_deref() {
                Some(
                    "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16"
                    | "uint32" | "uint64" | "byte" | "atomicint",
                ) => Value::int(0),
                Some("num" | "num32" | "num64") => Value::num(0.0),
                Some("str") => Value::str("".to_string()),
                Some(tc) => {
                    let nominal = self.attr_type_object_name(tc);
                    Value::package(crate::symbol::Symbol::intern(&nominal))
                }
                None if attr.sigil == '&' => Value::package(crate::sym!("Callable")),
                None => Value::package(crate::symbol::wk::any()),
            };
            attributes.insert(attr_name, val);
        }
        // `CREATE` runs no initializer at all: every slot holds only its seed
        // (`nqp::attrinited`, ADR-0121 D4).
        attributes.mark_all_seeded();
        attributes
    }

    /// Dispatch the "now" method for DateTime subclasses.
    pub(crate) fn dispatch_datetime_now(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Package(class_name) = target.view() else {
            return None;
        };
        if !self
            .types.class_mro(class_name.as_str())
            .iter()
            .any(|name| *name == crate::sym!("DateTime"))
        {
            return None;
        }
        use crate::builtins::methods_0arg::temporal;
        // Default timezone comes from $*TZ (the dynamic local timezone variable).
        let default_tz = self
            .env
            .get("*TZ")
            .map(Value::deref_container)
            .and_then(|v| {
                if let ValueView::Int(n) = v.view() {
                    Some(n)
                } else {
                    None
                }
            })
            .unwrap_or(0i64);
        let mut timezone = default_tz;
        let mut formatter: Option<Value> = None;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "timezone" => timezone = value.to_f64() as i64,
                    "formatter" => formatter = Some(value.clone()),
                    _ => {}
                }
            }
        }
        let now = Value::num(crate::value::current_time_secs_f64());
        let dt = temporal::make_datetime(temporal::posix_to_datetime(now, timezone));
        let formatter_arg = formatter.clone();
        let dt = temporal::with_formatter(dt, formatter);
        if class_name.as_str() != "DateTime" {
            // Like Rakudo's `self.new(now, :$timezone, :&formatter)`: a subclass's
            // own `new` sees an Instant plus the named arguments.
            let mut new_args = vec![
                Value::make_instant_now(),
                Value::pair("timezone".to_string(), Value::int(timezone)),
            ];
            if let Some(f) = formatter_arg {
                new_args.push(Value::pair("formatter".to_string(), f));
            }
            return Some(self.call_method_with_values(target.clone(), "new", new_args));
        }
        Some(Ok(dt))
    }
}

/// `Enumeration.new` takes no positional argument.
// Cost: O(a), a = arguments.
pub(super) fn refuse_enum_positionals(args: &[Value]) -> Result<(), RuntimeError> {
    let given = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .count();
    if given == 0 {
        return Ok(());
    }
    // The invocant counts.
    Err(RuntimeError::new(
        crate::runtime::types::arity_message::too_many_positionals(1, 1, given + 1),
    ))
}

/// Whether the freshly constructed `instance` already carries `role` (a
/// role pun's instance is built doing it): constructing the type is not a
/// second application, which would layer the role again (#20004).
// Cost: O(1).
fn already_composed(instance: &Value, role: &str) -> bool {
    matches!(instance.view(), ValueView::Mixin(_, overrides)
        if overrides.contains_key(&crate::meta_ns::MetaNs::Role.owned_key_for_str(role)))
}

impl crate::runtime::type_state::TypeState {
    /// Dispatch Enum .new — should throw X::Constructor::BadType.
    /// Returns Some(err) if target is an enum, None otherwise.
    pub(super) fn dispatch_enum_new_check(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let enum_name = match target.view() {
            ValueView::Package(name) if name == crate::sym!("Bool") => Some("Bool".to_string()),
            ValueView::Bool(_) => Some("Bool".to_string()),
            ValueView::Package(name)
                if self.registry().enum_types.contains_key(name.as_str()) =>
            {
                Some(name.resolve())
            }
            ValueView::Enum { enum_type, .. } => Some(enum_type.resolve()),
            _ => None,
        };
        if let Some(ename) = enum_name {
            // `Bool.new` takes any arguments to refuse.
            if ename != "Bool"
                && let Err(err) = refuse_enum_positionals(args)
            {
                return Some(Err(err));
            }
            return Some(Err(crate::runtime::enum_not_instantiable_error(&ename)));
        }
        None
    }
}
