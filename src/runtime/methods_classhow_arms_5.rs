//! `Metamodel::*HOW` methods, part 5 (ADR-11276 slice 3G): one Interpreter method per
//! metamethod. The rows that reach them are `method_table/ctors_mop/class_how.rs`.

use super::methods_classhow_dispatch::{unwrap_method_instance_callable};
use super::*;

impl Interpreter {
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_add_multi_method(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // Same as add_method but marks the method as multi
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => {
                    return Err(RuntimeError::new(
                        "add_multi_method target must be a type object",
                    ));
                }
            };
            let method_name = args[1].to_string_value();
            let method_value = unwrap_method_instance_callable(&args[2]);
            let ValueView::Sub(sub_data) = method_value.view() else {
                return Ok(Value::NIL);
            };
            // The same definition `^add_method` builds (the implicit invocant
            // dropped, a declared `my method`'s bytecode taken from its
            // routine), marked as a multi candidate: building it here by hand
            // kept the invocant and an empty body, so the candidate answered
            // Nil when called (#18797).
            let def = self.method_def_from_code(&sub_data, false, true, &class_name);
            // A type object with no `ClassDef` yet (an `enum` declared in the
            // same `BEGIN`, a built-in) gets one, as `^add_method` gives it:
            // OEIS::Keywords adds an `ACCEPTS` candidate to its enum that way.
            // A bare name string still has to name a registered class.
            if matches!(args[0].view(), ValueView::Package(_))
                && !self.types.registry().roles.contains_key(&class_name)
            {
                self.types.ensure_stub_class_def(&class_name);
            }
            if self.types.registry().classes.contains_key(&class_name) {
                if self.types.registry().composed_classes.contains(&class_name) {
                    // A composed class keeps the candidate aside until its
                    // next `^compose`, as rakudo's `multi_methods_to_incorporate`
                    // does: dispatch must not see it before then.
                    self.types.registry_mut()
                        .deferred_multi_methods
                        .push((class_name, method_name, def));
                    return Ok(Value::NIL);
                }
                self.types.registry_mut().push_user_method(
                    Symbol::intern(&class_name),
                    Symbol::intern(&method_name),
                    def,
                );
                self.types.registry_mut()
                    .pending_multi_methods
                    .insert((class_name.clone(), method_name.clone()));
                self.caches.native_ctor_plan_cache.clear();
                self.caches.native_ctor_plan_builtin.clear();
                return Ok(Value::NIL);
            }
            Err(RuntimeError::new(format!(
                "Unknown class for add_multi_method: {}",
                class_name
            )))
    }


        // Cost: O(d), d = target type's MRO depth.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_compose(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // ^compose recomposes the class (e.g. after add_method)
            // Rebuild the MRO for the class
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => return Ok(Value::NIL),
            };
            // The roles a class HOW `compose` override held back specialize
            // here, inside its `nextsame` (#18145).
            if !self.types.registry().pending_role_specialize.is_empty() {
                self.drive_role_how_specialize(&class_name)?;
            }
            self.compose_deferred_roles(&class_name)?;
            // A `Metamodel::GrammarHOW.new_type` type given no parent
            // composes as a `Grammar` (rakudo's GrammarHOW default parent
            // type), so `.parse` and `~~ Grammar` work on it.
            let is_grammar_how = self
                .types.registry()
                .declared_native_how
                .get(&class_name)
                .is_some_and(|how| how == "Metamodel::GrammarHOW");
            if is_grammar_how
                && let Some(class_def) = self.types.registry_mut().classes.get_mut(&class_name)
                && class_def.parents.is_empty()
            {
                class_def.parents.push("Grammar".to_string());
                class_def.mro = [].into();
            }
            let mro = self.types.class_mro(&class_name);
            if let Some(class_def) = self.types.registry_mut().classes.get_mut(&class_name) {
                class_def.mro = mro;
            }
            if !self.types.registry().composed_classes.contains(&class_name) {
                let mut registry = self.types.registry_mut();
                let methods = registry.owner_method_names(&class_name).len();
                registry.methods_at_compose.insert(class_name.clone(), methods);
                registry.composed_classes.insert(class_name.clone());
            }
            self.types.registry_mut()
                .pending_multi_methods
                .retain(|(class, _)| class != &class_name);
            self.types.install_deferred_multi_methods(&class_name);
            // This is the native step a custom `compose` hook's
            // `callsame` reaches: from here on the class's auto-generated
            // accessors count as installed (`classes_composing_accessors`).
            self.types.classes_composing_accessors.remove(&class_name);
            self.caches.native_ctor_plan_cache.clear();
            self.caches.native_ctor_plan_builtin.clear();
            // A sibling thread may meet this type through a shared value
            // without having it in its registry (#17697).
            self.publish_composed_minted_type(&class_name);
            // Rakudo returns the composed type object. MOP clients use
            // that result directly (for example Test::Mock calls
            // `$mocker.HOW.compose($mocker).CREATE`), so returning Nil
            // loses the freshly composed type and turns the following
            // call into an Any dispatch.
            Ok(args[0].clone())
    }


    /// `ClassHOW.is_composed`: 1 after a user class reaches its native
    /// compose step; built-in type objects are already composed by the
    /// runtime. The metaobject of a role, a subset or a package has no such
    /// method.
    // Cost: O(1), one registry membership check.
    pub(crate) fn mop_is_composed(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let Some(target) = args.first() else {
            return Ok(Value::FALSE);
        };
        let class_name = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Str(name) => name.to_string(),
            _ => return Ok(Value::FALSE),
        };
        let metaclass = self.metaclass_of(target)?;
        if matches!(
            metaclass.as_str().strip_prefix("Metamodel::"),
            Some("ParametricRoleGroupHOW" | "ParametricRoleHOW" | "CurriedRoleHOW" | "SubsetHOW" | "PackageHOW" | "ModuleHOW")
        ) {
            return Err(super::methods_signature_errors::make_method_not_found_error(
                "is_composed",
                metaclass.as_str(),
                false,
            ));
        }
        let composed = {
            let registry = self.types.registry();
            registry.composed_classes.contains(&class_name)
                || (!registry.classes.contains_key(&class_name)
                    && Self::is_builtin_type(&class_name))
        };
        Ok(Value::int(i64::from(composed)))
    }

        // `$type.HOW.add_parent($type, $parent)` — the native ClassHOW
        // metamethod a user HOW (`class MyHOW is Metamodel::ClassHOW`) reaches
        // via `callsame`/`nextsame` or a direct fallback. Adds `$parent` to
        // `$type`'s parent list (idempotent — mutsu's `is Parent` already
        // installs it during declaration, so a trait-driven re-add must not
        // duplicate it) and recomputes the MRO.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_add_parent(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            if self.types.role_already_has_parent(&args) {
                return Ok(Value::NIL);
            }
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => return Ok(Value::NIL),
            };
            let parent_name = match args[1].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => return Ok(Value::NIL),
            };
            if self.types.registry().composed_classes.contains(&class_name) {
                return Err(RuntimeError::new(format!(
                    "Parents cannot be added to class '{}'after it has been composed",
                    crate::value::user_facing_type_name(&class_name)
                )));
            }
            let mut changed = false;
            if let Some(class_def) = self.types.registry_mut().classes.get_mut(&class_name)
                && !class_def.parents.contains(&parent_name)
            {
                // A class whose name shadows a catalog builtin starts with an
                // explicit `Any` parent. Keep dynamically added parents ahead
                // of that root, or C3 would order `Any` before the new class
                // parent and reject the linearization.
                if let Some(any_index) = class_def.parents.iter().position(|p| p == "Any") {
                    class_def.parents.insert(any_index, parent_name);
                } else {
                    class_def.parents.push(parent_name);
                }
                changed = true;
            }
            if changed {
                // `new_type` starts with an eagerly cached MRO. Adding a
                // parent must invalidate that cache before recomputing it,
                // otherwise the new parent is invisible to `^mro` and
                // role checks on instances of the dynamic type.
                if let Some(class_def) = self.types.registry_mut().classes.get_mut(&class_name) {
                    class_def.mro = [].into();
                }
                let mro = self.types.class_mro(&class_name);
                if let Some(class_def) = self.types.registry_mut().classes.get_mut(&class_name) {
                    class_def.mro = mro;
                }
                self.caches.native_ctor_plan_cache.clear();
                self.caches.native_ctor_plan_builtin.clear();
                // What was found through the old parents is no answer any more:
                // methods, and what `.isa` and `.does` said.
                self.types.registry_mut().bump_method_generation();
            }
            Ok(Value::NIL)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_add_attribute(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // ^add_attribute($type, $attr)
            // Adds an Attribute object to a dynamically created class
            let role_target = self.types.role_declaration_target(&args[0]);
            let class_name = match args[0].view() {
                _ if let Some((group, _)) = &role_target => group.clone(),
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => return Ok(Value::NIL),
            };
            // `$attr does Role` makes a mixin value: the Attribute proper is its
            // inner instance, and the whole mixin is what `.^attributes` must
            // hand back (Red's `.grep(Red::Attr::Column)` depends on it).
            let attr_value = match args[1].view() {
                ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                _ => args[1].clone(),
            };
            // A synthesized `Attribute+{Role}` class marks a mixed-in attribute.
            let attr_is_mixin = matches!(args[1].view(), ValueView::Mixin(..))
                || matches!(attr_value.view(), ValueView::Instance { class_name, .. }
                    if class_name.as_str().contains('+'));
            if let ValueView::Instance {
                class_name: attr_class,
                attributes: attr_attrs,
                ..
            } = attr_value.view()
                && crate::value::attribute_class::is_attribute_class(attr_class)
            {
                let attr_name_raw = attr_attrs
                    .as_map()
                    .get("name")
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                // Strip sigil+twigil prefix to get bare name (e.g. "$!inner" -> "inner")
                let bare_name = attr_name_raw
                    .trim_start_matches(|c: char| "$.!@%&".contains(c))
                    .to_string();
                let has_accessor = attr_attrs
                    .as_map()
                    .get("has_accessor")
                    .map(|v| v.truthy())
                    .unwrap_or(false);
                let attr_map = attr_attrs.as_map();
                let is_rw = attr_map
                    .get("rw")
                    .or_else(|| attr_map.get("is_rw"))
                    .map(|v| v.truthy())
                    .unwrap_or(false);
                let sigil = attr_name_raw.chars().next().unwrap_or('$');
                let type_constraint =
                    attr_attrs
                        .as_map()
                        .get("type")
                        .and_then(|v| match v.view() {
                            ValueView::Package(name) => Some(name.resolve()),
                            _ => None,
                        })
                        .and_then(|tc| match sigil {
                            '@' | '%' => element_type_of_container(&tc),
                            _ => Some(tc),
                        });
                // A typed scalar starts as the type object, as a declared one
                // does; a native one starts at zero without a default.
                let seed = type_constraint
                    .as_deref()
                    .filter(|tc| {
                        sigil == '$'
                            && *tc != "Mu"
                            && crate::runtime::methods_object::native_scalar_default(tc).is_none()
                    })
                    .map(|tc| {
                        crate::opcode::DeclTraitArg::Literal(Value::package(Symbol::intern(tc)))
                    });
                let attribute = ClassAttributeDef {
                    name: bare_name.clone(),
                    // Composing a class gives its attributes their accessors;
                    // one added later gets none.
                    is_public: has_accessor
                        && !self.types.registry().composed_classes.contains(&class_name),
                    default_is_seed: seed.is_some(),
                    default: seed,
                    captured_env: None,
                    captured_unit: None,
                    role_param_bindings: None,
                    declaring_package: None,
                    is_rw,
                    is_required: None,
                    sigil,
                    type_constraint: type_constraint.clone(),
                    where_constraint: None,
                    declared_shape: None,
                    source_line: None,
                    source_file: None,
                    default_is_trait: false,
                };
                if let Some((group, role_id)) = role_target {
                    // The declaration's own attribute handed back (`callsame`
                    // in a HOW's `add_attribute` override) is there already.
                    self.types.edit_role_definitions(&group, Some(role_id), |role| {
                        if role.own_attribute_names.insert(bare_name.clone()) {
                            role.attributes.push(attribute.clone());
                        }
                    });
                } else if let Some(class_def) =
                    self.types.registry_mut().classes.get_mut(&class_name)
                {
                    // Add the attribute to the class definition
                    class_def.attributes.push(attribute);
                    if let Some(tc) = type_constraint {
                        class_def.attribute_types.insert(bare_name.clone(), tc);
                    }
                }
                if attr_is_mixin {
                    self.types.registry_mut()
                        .class_attribute_trait_objects
                        .insert((class_name.clone(), bare_name), args[1].clone());
                }
                // Attribute set changed — drop cached construction plans.
                self.caches.native_ctor_plan_cache.clear();
                self.caches.native_ctor_plan_builtin.clear();
            }
            Ok(Value::NIL)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_methods(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        self.dispatch_classhow_methods(&args)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_attributes(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let owner_class = self.mop_receiver_owner(&args[0]);
            let local_only = args[1..].iter().any(
                |a| matches!(a.view(), ValueView::Pair(k, v) if k == "local" && v.truthy()),
            );
            if let Some(candidate) = self.types.role_candidate_receiver(&args[0], &owner_class) {
                return Ok(Value::array(
                    self.role_candidate_own_attribute_objects(&owner_class, candidate),
                ));
            }
            // A mixin type object with its own class (`Class.^mixin(R)`) lists
            // the role attributes through that class; any other mixin through
            // the roles it carries.
            let mut values = if self.types.mixin_class_of_type_object(&args[0]).is_some() {
                Vec::new()
            } else {
                self.mixin_role_attribute_objects(&args[0], &owner_class)
            };
            if !(local_only && !values.is_empty()) {
                values.extend(self.listed_attribute_objects(Symbol::intern(&owner_class), local_only));
            }
            Ok(Value::array(values))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_attribute_table(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        Ok(self.classhow_attribute_table(&args[0]))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_get_attribute_for_usage(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            self.classhow_get_attribute_for_usage(&args[0], &args[1])
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_parents(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        // A role has no parents: those its `is` names are its classes'.
        if let Some(ValueView::Package(name)) = args.first().map(Value::view)
            && self.types.is_role(name.as_str())
        {
            return Ok(Value::array(Vec::new()));
        }
        self.dispatch_classhow_parents(&args)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_pun(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // A curried role (`R[Int,Str].^pun`) puns to the same class its
            // `.new` constructs through, so an instance's `.WHAT` is `=:=`
            // its pun (Rake's tests check exactly that).
            let role = self.curried_role_of_spelling(&args[0]);
            if let ValueView::ParametricRole {
                base_name,
                type_args,
            } = role.as_ref().unwrap_or(&args[0]).view()
                && let Some(punned) =
                    self.ensure_parametric_role_pun_class(base_name.as_str(), type_args)?
            {
                return Ok(Value::package(Symbol::intern(&punned)));
            }
            let role_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => args[0].to_string_value(),
            };
            // `buf8`/`blob8`... are the native-sized spellings of `Buf[uint8]`
            // / `Blob[uint8]`, whose pun is that parameterised class itself
            // (`nqp::create(buf8.^pun)` in path-utils).
            let canonical = crate::runtime::utils::normalize_buf_type_name(&role_name);
            if canonical != role_name
                || matches!(
                    role_name.as_str(),
                    "Buf[uint8]"
                        | "Buf[uint16]"
                        | "Buf[uint32]"
                        | "Buf[uint64]"
                        | "Blob[uint8]"
                        | "Blob[uint16]"
                        | "Blob[uint32]"
                        | "Blob[uint64]"
                )
            {
                return Ok(Value::package(Symbol::intern(&canonical)));
            }
            self.punned_role_type_object(&role_name)
    }

    /// The curried role a type object that only carries its spelling stands
    /// for (`S[Int]` in the `.^roles` of a role that does it), unless a class
    /// has that name.
    // Cost: O(n), n = bytes of the name, plus the lookup of its arguments.
    fn curried_role_of_spelling(&self, role: &Value) -> Option<Value> {
        let name = role.package_symbol()?;
        let (base, args) = name.as_str().split_once('[')?;
        let args = args.strip_suffix(']')?;
        if !self.types.registry().role_candidates.contains_key(base)
            || self.types.has_class(name.as_str())
        {
            return None;
        }
        let args = crate::runtime::split_balanced_comma_list(args);
        let values = args.iter().map(|arg| self.type_arg_value_from_name(arg.trim()));
        Some(Value::parametric_role(Symbol::intern(base), values.collect()))
    }

    /// The role a punned object (`R.new`, `R.^pun`) was made from.
    // Cost: O(k), k = mixin keys of the object.
    fn pun_source_role(&self, obj: &Value) -> Option<String> {
        match obj.view() {
            ValueView::Instance { class_name, .. } => {
                if let Some(role) = crate::runtime::role_plain_pun::plain_role_pun_source(class_name.as_str()) {
                    return self.types.registry().roles.contains_key(role).then(|| role.to_string());
                }
                let name = class_name.resolve();
                (self.types.registry().roles.contains_key(&name)
                    && self.types.registry().classes.contains_key(&name))
                .then_some(name)
            }
            // A method called on a role type object (`R.m`) runs on the role's
            // pun (`R\0pun`, `role_plain_pun.rs`): `self.^is_pun` is True
            // there and `self.^pun_source` is the role (PDF's
            // `PDF::COS::Tie.induce`). The role type object itself answers
            // the same.
            ValueView::Package(name) => {
                let name = name.as_str();
                let role = crate::runtime::role_plain_pun::plain_role_pun_source(name).unwrap_or(name);
                self.types.registry().roles.contains_key(role).then(|| role.to_string())
            }
            ValueView::Mixin(_, overrides) => overrides.keys().find_map(|key| {
                let role = key.strip_prefix("__mutsu_role__")?;
                self.types.registry().roles.contains_key(role).then(|| role.to_string())
            }),
            _ => None,
        }
    }

    // Cost: O(k), k = mixin keys of the object.
    pub(crate) fn mop_is_pun(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        Ok(Value::int(i64::from(
            args.first().is_some_and(|a| self.pun_source_role(a).is_some()),
        )))
    }

    // Cost: O(k), k = mixin keys of the object.
    pub(crate) fn mop_pun_source(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        Ok(args
            .first()
            .and_then(|a| self.pun_source_role(a))
            .map_or(Value::NIL, |role| Value::package(Symbol::intern(&role))))
    }

    /// `C.^hidden`: 1 for a class declared `is hidden`, else 0.
    // Cost: O(1).
    pub(crate) fn mop_hidden(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let hidden = args.first().is_some_and(|invocant| {
            let name = self.mop_receiver_owner(invocant);
            self.types.registry().is_hidden_class(&name)
        });
        Ok(Value::int(i64::from(hidden)))
    }

    /// `C.^hides`: the parents `C` was declared with `hides`, in source order.
    // Cost: O(p), p = parents of the class.
    pub(crate) fn mop_hides(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let Some(invocant) = args.first() else {
            return Ok(Value::array(Vec::new()));
        };
        let name = self.mop_receiver_owner(invocant);
        let registry = self.types.registry();
        let hidden = registry
            .classes
            .get(&name)
            .map(|class| class.parents.iter())
            .into_iter()
            .flatten()
            .filter(|parent| registry.is_hidden_defer_parent(&name, parent.as_ref()))
            .map(|parent| Value::package(Symbol::intern(parent.as_ref())))
            .collect();
        Ok(Value::array(hidden))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_roles(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        self.dispatch_classhow_roles(&args)
    }

    /// `.^role_typecheck_list`: the roles a value of the type does, as a List.
    // Cost: that of `^roles`.
    pub(crate) fn mop_role_typecheck_list(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let roles = self.dispatch_classhow_roles(&args[..1])?;
        Ok(Value::array(crate::runtime::value_to_list(&roles)))
    }


}

impl crate::runtime::type_state::TypeState {
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_add_fallback(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // ^add_fallback($type, &condition, &calculator): register a
            // dynamic method fallback. When a method is not found on a value
            // of this class, `&condition($obj, $name)` is checked; the first
            // that returns True has `&calculator($obj, $name)` produce the
            // method body, which is then invoked with the invocant.
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => {
                    return Err(RuntimeError::new(
                        "add_fallback target must be a type object",
                    ));
                }
            };
            let condition = args[1].clone();
            let calculator = args[2].clone();
            crate::runtime::cow_table_mut(&mut self.method_fallbacks)
                .entry(class_name)
                .or_default()
                .push((condition, calculator));
            Ok(Value::NIL)
    }

    /// Install the candidates `^add_multi_method` held back for the composed
    /// class `class_name` (see `Registry::deferred_multi_methods`), in the
    /// order they were added.
    // Cost: O(d), d = held-back candidates of every class.
    fn install_deferred_multi_methods(&mut self, class_name: &str) {
        if self.registry().deferred_multi_methods.is_empty() {
            return;
        }
        let mut ready = Vec::new();
        self.registry_mut().deferred_multi_methods.retain(|(class, method, def)| {
            if class == class_name {
                ready.push((method.clone(), def.clone()));
                false
            } else {
                true
            }
        });
        let owner = Symbol::intern(class_name);
        for (method, def) in ready {
            self.registry_mut()
                .push_user_method(owner, Symbol::intern(&method), def);
        }
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_candidates(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let base_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::ParametricRole { base_name, .. } => base_name.resolve(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => args[0]
                    .to_string_value()
                    .trim_start_matches('(')
                    .trim_end_matches(')')
                    .to_string(),
            };
            if let Some(candidates) = self.registry().role_candidates.get(&base_name) {
                let values = candidates
                    .iter()
                    .enumerate()
                    .map(|(idx, cand)| {
                        // Create Instance values with candidate index so
                        // .WHY can look up per-candidate doc comments
                        let mut attrs = std::collections::HashMap::new();
                        attrs.insert(
                            "__mutsu_role_candidate_idx".to_string(),
                            Value::int(idx as i64),
                        );
                        attrs.insert(
                            "__mutsu_role_base_name".to_string(),
                            Value::str(base_name.clone()),
                        );
                        // Embed per-candidate language revision
                        let revision: String =
                            if let Some(letter) = cand.language_version.strip_prefix("6.") {
                                letter.chars().next().unwrap_or('c').to_string()
                            } else {
                                "c".to_string()
                            };
                        attrs.insert(
                            "__mutsu_language_revision".to_string(),
                            Value::str(revision),
                        );
                        Value::make_instance(Symbol::intern(&base_name), attrs)
                    })
                    .collect::<Vec<_>>();
                return Ok(Value::array(values));
            }
            if self.registry().roles.contains_key(&base_name) {
                return Ok(Value::array(vec![Value::package(Symbol::intern(
                    &base_name,
                ))]));
            }
            // A core role modelled natively (`Blob`, `Positional`) has no
            // `RoleDef`, but in rakudo it is a role group with one
            // `ParametricRoleHOW` candidate: hand out the same candidate
            // object a declared role would.
            if crate::runtime::types::is_builtin_role_name(&base_name) {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("__mutsu_role_candidate_idx".to_string(), Value::int(0));
                attrs.insert(
                    "__mutsu_role_base_name".to_string(),
                    Value::str(base_name.clone()),
                );
                return Ok(Value::array(vec![Value::make_instance(
                    Symbol::intern(&base_name),
                    attrs,
                )]));
            }
            Ok(Value::array(Vec::new()))
    }

    /// Whether `candidates` applies to these arguments (the arm's own guard).
    // Cost: O(1).
    pub(crate) fn mop_candidates_applies(&self, args: &[Value]) -> bool {
        self.is_role_reference_value(&args[0])
    }
}

/// The element type that the `:type` of a `@`/`%` attribute built by hand
/// (`Attribute.new(:name<%!h>, :type(Hash))`) asks for: it names the container,
/// as `Attribute.type` of a declared one does (`has Int %.h` answers
/// `Associative[Int]`), and any other type is taken as the element's.
// Cost: O(n), n = length of the name.
fn element_type_of_container(container: &str) -> Option<String> {
    let (base, element) = match container.split_once('[') {
        Some((base, rest)) => (base, rest.strip_suffix(']')),
        None => (container, None),
    };
    match base {
        "Hash" | "Map" | "Associative" | "Array" | "List" | "Positional" => {
            element.map(str::to_string)
        }
        _ => Some(container.to_string()),
    }
}
