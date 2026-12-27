use crate::value::ItemValueExt;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::ValueView;

fn is_datetime_constructor_named_arg(key: &str) -> bool {
    matches!(
        key,
        "year" | "month" | "day" | "hour" | "minute" | "second" | "timezone" | "date" | "formatter"
    )
}

fn is_normalized_datetime_subclass_ctor_args(args: &[Value]) -> bool {
    if !matches!(
        args.first().map(Value::view),
        Some(ValueView::Instance { class_name, .. }) if class_name == crate::sym!("DateTime")
    ) {
        return false;
    }
    args.iter()
        .skip(1)
        .all(|arg| matches!(arg.view(), ValueView::Pair(key, _) if !is_datetime_constructor_named_arg(key)))
}

/// Whether a class with this MRO builds from positional arguments through
/// its default constructor: a subclass of a builtin whose `new` takes them
/// (`class A is Array`, `class I is Int`). Every other class's `Mu.new` takes
/// named arguments only.
// Cost: O(m), m = the MRO's length.
pub(crate) fn default_new_accepts_positionals(class_mro: &[Symbol]) -> bool {
    class_mro.iter().any(|n| {
        *n == crate::sym!("Array") || *n == crate::sym!("List") || *n == crate::sym!("Int") || *n == crate::sym!("Num") || crate::sym_in!(*n, "Rat" | "FatRat" | "Complex") || *n == crate::sym!("Hash") || *n == crate::sym!("Map")
            // The QuantHash types take their elements positionally
            // (`Mix.new(4, 4, 5)`), so a subclass's `new` that defers with
            // `callwith 4` reaches that constructor (#21554, Clifford).
            || crate::sym_in!(*n, "Set" | "Bag" | "Mix" | "SetHash" | "BagHash" | "MixHash")
            // A RakuAST node class takes its children positionally
            // (`Term::Declaration.new($declaration)`); its native constructor,
            // which builds the subclass's node (ADR-9761), checks them.
            || n.as_str().starts_with("RakuAST::")
    })
}

/// The facts `Attribute.new(:name, :type, :package, ...)` records on the
/// metaobject, as the attribute entries of the instance: the `Attribute`
/// rows read them (`method_table::ctors_mop::attribute`). A user subclass of
/// `Attribute` records the same facts next to its own attributes
/// (`seed_native_subclass_payloads`).
// Cost: O(a), a = arguments.
pub(crate) fn attribute_facts_from_args(args: &[Value]) -> impl Iterator<Item = (String, Value)> + '_ {
    args.iter().flat_map(|arg| {
        let ValueView::Pair(key, value) = arg.view() else {
            return Vec::new();
        };
        // A named argument given as a variable arrives as its container
        // (`:package(minted)`, #16230): record the value it holds.
        let value = &value.deref_container();
        match key.as_str() {
            "name" => {
                // Storage key is the BARE name (sigil+twigil stripped),
                // matching `^add_attribute`'s class slots and every other
                // Attribute builder — so `get_value`/`set_value` read and
                // write the instance's actual attribute slot.
                let bare = value
                    .to_string_value()
                    .trim_start_matches(|c: char| "$.!@%&".contains(c))
                    .to_string();
                vec![
                    ("name".to_string(), value.clone()),
                    ("__mutsu_attr_name".to_string(), Value::str(bare)),
                ]
            }
            "package" => vec![("__mutsu_attr_owner".to_string(), value.clone())],
            other => vec![(other.to_string(), value.clone())],
        }
    })
}

/// Build a typed `X::Constructor::Positional` for a default constructor that
/// was handed positional arguments (e.g. `Mu.new(1)`). The `type` attribute is
/// the type object so the test matcher `type => Foo` accepts it.
pub(crate) fn constructor_positional_error(class_name: &str) -> RuntimeError {
    let msg = format!(
        "Default constructor for '{}' only takes named arguments",
        crate::value::user_facing_type_name(class_name)
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert(
        "type".to_string(),
        Value::package(Symbol::intern(class_name)),
    );
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Constructor::Positional"),
        attrs,
    )));
    err
}

impl Interpreter {
    /// Try `.new` candidates a user `augment class` (MONKEY-TYPING) added to a
    /// builtin native class (Date/DateTime). Returns `Ok(Some(v))` when a user
    /// candidate matched, `Ok(None)` when there are no user candidates or none
    /// matched (caller falls through to the native ctor), and `Err` for a real
    /// error raised by the matched candidate.
    pub(super) fn try_augmented_builtin_new(
        &mut self,
        class_key: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if !self.has_user_method(class_key, "new") {
            return Ok(None);
        }
        // ADR-0019 F6: VM-level direct-dispatch path first (see
        // `try_dispatch_compiled_method_direct`'s doc comment).
        let target = Value::package(Symbol::intern(class_key));
        let dispatched =
            if let Some(result) = self.try_dispatch_compiled_method_direct(&target, "new", args) {
                result
            } else {
                let empty_attrs = AttrMap::new();
                self.run_instance_method_at(
                    "newdispatch",
                    class_key,
                    empty_attrs,
                    "new",
                    args.to_vec(),
                    None,
                )
                .map(|(v, _updated)| v)
            };
        match dispatched {
            Ok(result) => Ok(Some(result)),
            Err(e) if e.is_multi_no_match() => Ok(None),
            Err(e) => Err(e),
        }
    }

    /// Materialize a user `message` *method* into the `message` attribute of a
    /// freshly-constructed exception. raku computes `Exception.message` lazily,
    /// but mutsu's interpreter-less stringification (`join`, `sprintf "%s"`, `~`,
    /// interpolation -> `to_string_value`) cannot dispatch a user method, so such
    /// an exception would stringify as "X::Foo with no message" outside an
    /// explicit `.Str`/`.gist` call. Running the (conventionally pure) message
    /// method once at construction and caching the result keeps every
    /// stringification path coherent. Scoped to exceptions that define `message`
    /// as a method and have no `message` attribute, so built-in and
    /// attribute-message exceptions are unaffected. Errors in the message method
    /// are swallowed (the exception is still returned un-materialized).
    pub(crate) fn materialize_exception_message_in_result(
        &mut self,
        result: Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        let Ok(inst) = result else {
            return result;
        };
        let (class_name, attributes, id) = match inst.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => (class_name, attributes.clone(), id),
            _ => return Ok(inst),
        };
        let cn = class_name.resolve();
        let is_exc = cn == "Exception" || cn.starts_with("X::") || cn.starts_with("CX::");
        if !is_exc
            || attributes.as_map().contains_key(crate::sym!("message"))
            || !self.has_user_method(&cn, "message")
        {
            return Ok(Value::instance_parts(class_name, attributes, id));
        }
        let instance = Value::instance_parts(class_name, attributes.clone(), id);
        if let Ok(msg) = self.call_method_with_values(instance.clone(), "message", vec![]) {
            let msg_str = msg.to_string_value();
            if !msg_str.is_empty() {
                let mut attrs = attributes.as_map().clone();
                attrs.insert("message".to_string(), Value::str(msg_str));
                return Ok(Value::make_instance(class_name, attrs));
            }
        }
        Ok(instance)
    }


    /// Withdraw the class a role was punned to for one construction, so the name
    /// goes back to being a role.
    ///
    /// Dropping the `ClassDef` is not enough: the pun made the name look like an
    /// ordinary class, and a *construction plan* for it was cached under that
    /// name. Left behind, the next `R.new` matched the stale plan on the native
    /// fast path and built a plain instance — no role mixin markers, so every
    /// method call on it failed with "No such method". Only the first
    /// construction in a program worked.
    pub(crate) fn withdraw_role_pun(&mut self, role_name: &str) {
        self.types.registry_mut().classes.remove(role_name);
        self.types.registry_mut().hidden_classes.remove(role_name);
        self.types.registry_mut().class_composed_roles.remove(role_name);
        // ADR-0019 F4c-5: calls the mutator API directly instead of
        // `sync_user_method_entries(role_name)` -- equivalent today (with
        // `classes.remove` just above, that call would only take its
        // "pure clear" early-return path, which is exactly
        // `clear_user_methods_for_owner` + `sync_accessor_entries` per the
        // F4c-2 rewrite), and forward-looking for F4c-9b's eventual
        // deletion of `sync_user_method_entries` itself.
        let owner = Symbol::intern(role_name);
        self.types.registry_mut().clear_user_methods_for_owner(owner);
        self.types.registry_mut().sync_accessor_entries(owner);
        self.caches.clear_private_zeroarg_method_cache();
        self.caches.native_ctor_plan_cache.clear();
        self.caches.native_ctor_plan_builtin.clear();
    }

    /// Bind a parameterised role's type arguments to its type parameters and
    /// return the resulting name -> value map, for `class_role_param_bindings`.
    ///
    /// This is signature binding, not a positional zip: `role R[@l]` slurps its
    /// arguments into `@l` and `role R[%d]` takes a hash whole, so `R[[1, 2]]`
    /// must see `@l` as `[1, 2]` rather than as its first element. Running the
    /// real binder — the same one the candidate search used to decide this
    /// candidate matches — is what gets that right. It runs against a scratch
    /// env that is restored afterwards; a candidate with no parameter defs (or
    /// one that fails to bind, which the search should already have excluded)
    /// falls back to the positional pairing.
    fn bind_role_type_params(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        param_names: &[String],
        type_args: &[Value],
    ) -> rustc_hash::FxHashMap<String, Value> {
        let mut bindings: rustc_hash::FxHashMap<String, Value> = Default::default();
        if !param_defs.is_empty() {
            let names: Vec<String> = param_defs.iter().map(|pd| pd.name.clone()).collect();
            let saved_env = self.env.clone();
            let bound = self
                .bind_function_args_values(param_defs, &names, type_args)
                .is_ok();
            if bound {
                for (i, name) in names.iter().enumerate() {
                    // A sigilless parameter bound its term key (ADR-12441).
                    let Some(value) = self.env.get(&param_defs[i].storage_name()).cloned() else {
                        continue;
                    };
                    // Key by the role's declared parameter spelling, which is
                    // what consumers of `class_role_param_bindings` put back
                    // into the env for the role body to read. It is not always
                    // the signature parameter's own name, so both are recorded
                    // when they differ.
                    // A sigilless one (`role R[\u]`) is a term: it is
                    // recorded under its term key alone, so a same-named `$u`
                    // parameter of the role keeps its own binding (#13551).
                    if param_defs[i].sigilless {
                        bindings.insert(param_defs[i].storage_name().into_owned(), value);
                        continue;
                    }
                    bindings.insert(param_names.get(i).unwrap_or(name).clone(), value.clone());
                    bindings.insert(name.clone(), value);
                }
            }
            self.env = saved_env;
            if bound {
                return bindings;
            }
        }
        for (name, arg) in param_names.iter().cloned().zip(type_args.iter().cloned()) {
            bindings.insert(name, arg);
        }
        bindings
    }

    pub(crate) fn dispatch_new(
        &mut self,
        target: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.dispatch_new_ex(target, args, false)
    }

    /// The core type's own constructor on `target`, never a user `new` of the
    /// class: what `Map.^lookup('new')(VM, |c)` and `self.Pair::new(|c)` mean
    /// from inside `VM`'s own `method new` (virtual dispatch re-enters it).
    pub(super) fn dispatch_native_new(
        &mut self,
        target: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.dispatch_new_ex(target, args, true)
    }

    pub(super) fn dispatch_new_ex(
        &mut self,
        target: Value,
        args: Vec<Value>,
        skip_user_new: bool,
    ) -> Result<Value, RuntimeError> {
        let match_args = self.match_class_args(&target, &args);
        let instance = self.dispatch_new_unallocated(target.clone(), args, skip_user_new)?;
        // `.new` allocates through the REPR (#11209): see
        // `install_carray_storage`.
        self.install_carray_storage(&target, &instance)?;
        self.install_cstruct_storage(&instance);
        self.complete_match_instance(&instance, match_args);
        Ok(instance)
    }

    /// A copy of the constructor arguments when `target` is a class whose
    /// objects are `Match`es, for [`Self::complete_match_instance`].
    // Cost: O(1) once the class's constructor plan is cached, plus O(k), k =
    // arguments, for such a class.
    pub(super) fn match_class_args(&mut self, target: &Value, args: &[Value]) -> Option<Vec<Value>> {
        let class = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        (self.types.has_class(class.as_str()) && self.native_ctor_plan(class).is_match_class)
            .then(|| args.to_vec())
    }

    /// Give `instance` its `Match` side when it was built without one.
    // Cost: O(1) for any other object, else as `complete_match`.
    pub(super) fn complete_match_instance(&mut self, instance: &Value, args: Option<Vec<Value>>) {
        if let Some(args) = args
            && let ValueView::Instance { class_name, .. } = instance.view()
            && !instance.is_match_instance()
        {
            let plan = self.native_ctor_plan(class_name);
            if plan.is_match_class {
                super::methods_object_default_ctor_phases::complete_match(instance, &args, &plan);
            }
        }
    }

    /// [`Self::dispatch_new`] without the REPR storage step.
    fn dispatch_new_unallocated(
        &mut self,
        target: Value,
        args: Vec<Value>,
        skip_user_new: bool,
    ) -> Result<Value, RuntimeError> {
        let target = self.types.normalize_role_type_object(&target);
        // A role with defaulted type parameters materialises to its default
        // parameterisation before constructing — but not while it is already
        // constructing through its own pun, where re-materialising would send
        // the delegation below straight back here forever.
        if let ValueView::Package(name) = target.view()
            && !self
                .types
                .role_pun_construction
                .iter()
                .any(|n| n == name.as_str())
            && let Some(punned) = self.default_parametric_role_pun(&target)?
        {
            return self.dispatch_new(punned, args);
        }
        // A positional base supplies the constructor and the backing store.
        // Keep the composed pun class as the instance's class so subsequent
        // positional operations can reach that store via ordinary dispatch.
        if let ValueView::Package(name) = target.view()
            && self
                .types.registry()
                .role_pun_mro(name.as_str())
                .is_some_and(|mro| {
                    mro.iter().any(|&parent| parent == crate::sym!("Array") || parent == crate::sym!("List"))
                })
            && let Some(pun) = self.ensure_plain_role_pun_class(name.as_str())?
        {
            return self.dispatch_new_unallocated(
                Value::package(Symbol::intern(&pun)),
                args,
                skip_user_new,
            );
        }
        // `Foo[T].new(...)` on a user subclass of Array or Hash (`class Foo is Array`).
        if let ValueView::Package(name) = target.view()
            && let Some(result) = self.construct_parameterized_container_subclass(name, &args, skip_user_new)
        {
            return result;
        }
        // Collation.new — create a Collation instance with default settings
        if let ValueView::Package(name) = target.view()
            && name == crate::sym!("Collation")
        {
            return Ok(Self::make_collation_instance(1, 1, 1, 1));
        }
        // The `Systemic` classes (`Compiler`, `VM`, `Distro`, `Kernel`) default
        // every attribute from the running process, so `Compiler.new.name` is
        // what `$*RAKU.compiler.name` is (META::constants relies on it). Like
        // Rakudo, `Compiler`/`VM` constructor arguments do not override them.
        // Cost: O(a), a = attribute count of the process instance.
        if let ValueView::Package(name) = target.view()
            && let Some(base) = match name.as_str() {
                "Compiler" => Some(Self::compiler_instance()),
                "VM" => Some(crate::runtime::io_env::cached_vm_instance()),
                "Distro" => Some(crate::runtime::io_env::cached_distro_instance()),
                "Kernel" => Some(crate::runtime::io_env::cached_kernel_instance()),
                _ => None,
            }
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = base.view()
        {
            let mut attrs = attributes.as_map().clone();
            // `Distro` takes its attributes from the arguments
            // (`Distro.new(:name<win32>).name`); `Compiler` and `VM` ignore
            // them. A `Distro` built from arguments leaves the rest unset
            // (type objects, `name`/`auth` "unknown"), as in Rakudo; only the
            // argument-less `Distro.new` mirrors the process.
            // `Kernel.new(:name<k>)` honours its arguments too, over the
            // attributes the process gives it.
            let named: Vec<(String, Value)> = args
                .iter()
                .filter_map(|arg| match arg.view() {
                    ValueView::Pair(key, value) => Some((key.to_string(), value.clone())),
                    _ => None,
                })
                .collect();
            let class = class_name.resolve();
            if !named.is_empty() && class == "Distro" {
                attrs = crate::runtime::io_sysinfo::blank_distro_attributes().into();
                for (key, value) in named {
                    attrs.insert(key, value);
                }
                let is_win = attrs
                    .get("name")
                    .is_some_and(|n| n.to_string_value() == "mswin32");
                attrs.insert("is-win".to_string(), Value::truth(is_win));
            } else if class == "Kernel" {
                for (key, value) in named {
                    attrs.insert(key, value);
                }
            }
            return Ok(Value::make_instance(class_name, attrs));
        }
        // Calling .new() on an instance delegates to the class constructor
        if let ValueView::Instance { class_name, .. } = target.view() {
            return self.dispatch_new(Value::package(class_name), args);
        }
        // ... and so does an immutable collection: `bag(1).new(2)` is a `Bag`.
        if matches!(
            target.view(),
            ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
        ) {
            let class = self.dispatch_owner_name(&target);
            if matches!(class, "List" | "Map" | "Set" | "Bag" | "Mix") {
                return self.dispatch_new(Value::package(Symbol::intern(class)), args);
            }
        }
        // ... and any other core value: `$seq.new` is `Seq.new`.
        if matches!(
            target.view(),
            ValueView::Seq(_)
                | ValueView::Slip(_)
                | ValueView::Whatever
                | ValueView::HyperWhatever
                | ValueView::Sub(_)
        ) || target.is_regex_shape()
        {
            let class = crate::value::types::what_type_name(&target);
            return self.dispatch_new(Value::package(Symbol::intern(&class)), args);
        }
        // Calling .new() on a Mixin(Instance{..}, ..) delegates to the class constructor
        if let ValueView::Mixin(inner, _) = target.view()
            && let ValueView::Instance { class_name, .. } = inner.as_ref().view()
        {
            return self.dispatch_new(Value::package(class_name), args);
        }
        // Calling .new() on a Mixin(Package, roles) — a *type object* with roles
        // mixed in via `TypeObject but Role` (`(Base but R).new`, which produces a
        // `Base+{R}` subtype). Construct the base instance, then compose each
        // mixed-in role onto it, exactly as `$instance but Role` does (this runs
        // the roles' BUILD/TWEAK submethods and gives them fresh attribute
        // defaults on the new instance).
        if let ValueView::Mixin(inner, mixins) = target.view()
            && let ValueView::Package(_) = inner.as_ref().view()
        {
            // `Base.^mixin(R[T])` registered the real class `Base+{R[T]}`: build
            // through it, so an Array/Hash base keeps its constructor and the
            // role's own composition (not a by-value wrapper) types the object.
            // Limited to bases whose default `new` takes positionals (Array, Hash,
            // ...): the by-value mixin below loses their constructor, while for
            // every other base it carries the composition identity (`.gist`,
            // `===` against the renamed type object) the class route does not.
            let base_takes_positionals = match inner.as_ref().view() {
                ValueView::Package(base) => {
                    default_new_accepts_positionals(&self.types.class_mro(base.as_str()))
                }
                _ => false,
            };
            if base_takes_positionals
                && let Some(mixin_class) = self.types.mixin_class_of_type_object(&target)
            {
                return self.dispatch_new(Value::package(Symbol::intern(&mixin_class)), args);
            }
            if let Some(mixin_class) = self.mixin_type_object_class(inner.as_ref(), mixins)? {
                return self.dispatch_new(Value::package(Symbol::intern(&mixin_class)), args);
            }
            let base_instance = self.dispatch_new(inner.as_ref().clone(), args)?;
            return self.compose_mixin_type_roles(base_instance, mixins);
        }
        // Calling .new() on a concrete Array delegates to the type constructor.
        // If the array has type metadata (e.g. array[str]), use the declared type.
        if let ValueView::Array(..) = target.view() {
            let type_name = if let Some(info) = self.types.container_type_metadata(&target) {
                if let Some(ref dt) = info.declared_type {
                    dt.clone()
                } else if info.value_type != "Any" && info.value_type != "Mu" {
                    // Construct the parametric type name from value_type
                    format!("array[{}]", info.value_type)
                } else {
                    "Array".to_string()
                }
            } else {
                "Array".to_string()
            };
            return self.dispatch_new(Value::package(Symbol::intern(&type_name)), args);
        }
        // Calling .new() on a concrete object hash (`%h{KeyType}`) produces a
        // new object hash of the same key/value type, not a plain Hash — mirror
        // the typed-Array `.new` path above.
        if let ValueView::Hash(_) = target.view()
            && let Some(info) = self.types.container_type_metadata(&target)
            && let Some(kt) = info.key_type.clone()
        {
            let vt = if info.value_type.is_empty() {
                "Any".to_string()
            } else {
                info.value_type
            };
            let pkg = format!("Hash[{},{}]", vt, kt);
            return self.dispatch_new(Value::package(Symbol::intern(&pkg)), args);
        }
        // Calling .new() on a concrete Hash/Bag/Mix delegates to the type constructor
        {
            let type_pkg = match target.view() {
                ValueView::Hash(_) => Some("Hash"),
                ValueView::Bag(_, _) => Some("BagHash"),
                ValueView::Mix(_, _) => Some("MixHash"),
                _ => None,
            };
            if let Some(type_name) = type_pkg {
                return self.dispatch_new(Value::package(Symbol::intern(type_name)), args);
            }
        }
        if let ValueView::Str(name) = target.view()
            && self.types.registry().enum_types.contains_key(name.as_str())
        {
            return Err(crate::runtime::enum_not_instantiable_error(&name));
        }
        // Calling `.new(...)` on a concrete builtin scalar / Pair instance delegates
        // to that type's constructor (raku: `$pair.new(:key<k>, :value<v>)`,
        // `42.new` => Int.new => 0, `"x".new` => Str.new => ""). Placed after the
        // enum-name `Str` check above so a Str holding an enum type name still
        // throws X::Constructor::BadType rather than delegating to Str.new.
        {
            let type_pkg = match target.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => Some("Pair"),
                ValueView::Int(_) | ValueView::BigInt(_) => Some("Int"),
                ValueView::Num(_) => Some("Num"),
                ValueView::Rat(..) => Some("Rat"),
                ValueView::FatRat(..) => Some("FatRat"),
                ValueView::Complex(..) => Some("Complex"),
                ValueView::Str(_) => Some("Str"),
                _ => None,
            };
            if let Some(type_name) = type_pkg {
                return self.dispatch_new(Value::package(Symbol::intern(type_name)), args);
            }
        }
        if let ValueView::ParametricRole {
            base_name,
            type_args,
        } = target.view()
        {
            // `Buf[T]`/`Blob[T]` type objects use the same ParametricRole
            // representation as user roles, but their `.new` is a native byte
            // buffer constructor. In particular, `Buf[uint8].new` arrives here
            // as the canonical `Blob[uint8]` role object and must not fall
            // through to the generic role-punning path.
            let type_args_name = type_args
                .iter()
                .map(|arg| match arg.view() {
                    ValueView::Package(name) => name.resolve().to_string(),
                    _ => arg.to_string_value(),
                })
                .collect::<Vec<_>>()
                .join(",");
            let parametric_name = format!("{}[{}]", base_name.resolve(), type_args_name);
            if crate::runtime::utils::is_buf_or_blob_class(&parametric_name) {
                let class_name = Symbol::intern(&parametric_name);
                return self.build_native_buf_value(class_name, &args);
            }
            let base_name_str = base_name.resolve();
            // Punning a *parameterised* role: build a real class that composes
            // the concrete parameterisation and construct through it, exactly as
            // `class C does R[Int] { }` does. Composition is what runs the role's
            // deferred body statements with the type parameters bound and pulls
            // in its `BUILD`/`new`; the ad-hoc mixin instance built below has
            // neither, so `R[Int].new` used to skip `BUILD` entirely.
            if let Some(punned) =
                self.ensure_parametric_role_pun_class(&base_name_str, type_args)?
            {
                return self.dispatch_new(Value::package(Symbol::intern(&punned)), args);
            }
            self.ensure_role_punned_to_class(&base_name_str)?;
            let mut selected_role = self.types.registry().roles.get(&base_name_str).map(|r| crate::runtime::RoleDef::clone(r));
            let mut matched_lang_version: Option<String> = None;
            // The matched candidate's parameter *signature*, not just the names:
            // binding the type arguments is real signature binding (a `@l`
            // parameter slurps, `%d` takes the hash whole), so the pun below
            // re-runs the same binder the candidate search used rather than
            // zipping names to arguments positionally.
            let mut selected_param_defs: Vec<crate::ast::ParamDef> = Vec::new();
            let mut selected_param_names = self
                .types.registry()
                .role_type_params
                .get(&base_name_str)
                .cloned()
                .unwrap_or_default();
            // Hoist clone to a `let` so the guard drops before the filter_map
            // closure re-enters (&mut self).
            let candidates = self.types.registry().role_candidates.get(&base_name_str).cloned();
            if let Some(candidates) = candidates {
                let mut matching: Vec<(super::RoleCandidateDef, i32, usize)> = candidates
                    .into_iter()
                    .enumerate()
                    .filter_map(|(idx, candidate)| {
                        let candidate_param_names = candidate
                            .type_param_defs
                            .iter()
                            .map(|pd| pd.name.clone())
                            .collect::<Vec<_>>();
                        let positional_params = candidate
                            .type_param_defs
                            .iter()
                            .filter(|pd| !pd.named)
                            .collect::<Vec<_>>();
                        let has_positional_slurpy = positional_params
                            .iter()
                            .any(|pd| pd.slurpy && !pd.name.starts_with('%'));
                        let required = positional_params
                            .iter()
                            .filter(|pd| !pd.slurpy && pd.default.is_none() && !pd.optional_marker)
                            .count();
                        let arity_ok = if candidate.type_param_defs.is_empty() {
                            type_args.is_empty()
                        } else {
                            type_args.len() >= required
                                && (has_positional_slurpy
                                    || type_args.len() <= positional_params.len())
                        };
                        let ok = if arity_ok {
                            let saved_env = self.env.clone();
                            let ok = self
                                .bind_function_args_values(
                                    &candidate.type_param_defs,
                                    &candidate_param_names,
                                    type_args,
                                )
                                .is_ok();
                            self.env = saved_env;
                            ok
                        } else {
                            false
                        };
                        if ok {
                            let score = candidate
                                .type_param_defs
                                .iter()
                                .filter(|pd| !pd.named)
                                .map(|pd| {
                                    let mut s = if let Some(tc) = pd.type_constraint.as_deref() {
                                        if crate::qualified::is_type_capture(tc)
                                            || tc == "Any"
                                            || tc == "Mu"
                                        {
                                            1
                                        } else {
                                            5
                                        }
                                    } else if pd.captured_type_name().is_some() {
                                        // A bare `::T` type parameter is generic (#7984).
                                        1
                                    } else {
                                        0
                                    };
                                    if pd.where_constraint.is_some() {
                                        s += 20;
                                    }
                                    if pd.literal_value.is_some() {
                                        s += 30;
                                    }
                                    s
                                })
                                .sum();
                            Some((candidate, score, idx))
                        } else {
                            None
                        }
                    })
                    .collect();
                matching.sort_by(|a, b| b.1.cmp(&a.1).then(b.2.cmp(&a.2)));
                if let Some((candidate, _, _)) = matching.into_iter().next() {
                    selected_param_names = candidate.type_params.clone();
                    selected_param_defs = candidate.type_param_defs.clone();
                    matched_lang_version = Some(candidate.language_version.clone());
                    selected_role = Some(candidate.role_def);
                }
            }
            if let Some(role) = selected_role {
                let role_id = role.role_id;
                let mut mixins = ValueMap::default();
                mixins.insert(MetaNs::Role.owned_key(base_name), Value::TRUE);
                mixins.insert(
                    MetaNs::RoleSeq.owned_key(base_name),
                    Value::int(crate::value::next_instance_id() as i64),
                );
                mixins.insert(
                    MetaNs::RoleTypeargs.owned_key(base_name),
                    Value::array(type_args.clone()),
                );
                if role_id != 0 {
                    mixins.insert(
                        MetaNs::RoleId.owned_key(base_name),
                        Value::int(role_id as i64),
                    );
                }
                for (param_name, type_arg) in selected_param_names.iter().zip(type_args.iter()) {
                    mixins.insert(
                        MetaNs::RoleParam.owned_key_for_str(param_name),
                        type_arg.clone(),
                    );
                }
                // Embed language revision in mixin metadata so
                // ^language-revision on the punned instance returns
                // the revision of the matched candidate.
                if let Some(ref ver) = matched_lang_version {
                    let revision: String = if let Some(letter) = ver.strip_prefix("6.") {
                        letter.chars().next().unwrap_or('c').to_string()
                    } else {
                        "c".to_string()
                    };
                    mixins.insert(
                        "__mutsu_language_revision".to_string(),
                        Value::str(revision),
                    );
                }
                // Construct through the *base* role's pun class, with the
                // matched candidate's type parameters bound for the duration, so
                // this arrives at the same construction path as every other pun
                // — attribute seeding, defaults and the BUILD/TWEAK phases.
                //
                // `ensure_parametric_role_pun_class` above is the better route
                // and handles most parameterisations, but it is name-driven and
                // gives up when an argument has no faithful spelling in a type
                // name. A Hash argument is exactly that case, and it is the one
                // that matters: `Cro::Policy::Timeout[%(...)]` fills its
                // `%.phases` from the parameter inside `BUILD`, so before this
                // the pun answered `Any` for every phase.
                let pre_existing_class = self.types.registry().classes.contains_key(&base_name_str);
                self.ensure_role_punned_to_class(&base_name_str)?;
                let saved_bindings = self
                    .types.registry()
                    .class_role_param_bindings
                    .get(&base_name_str)
                    .cloned();
                let bindings = self.bind_role_type_params(
                    &selected_param_defs,
                    &selected_param_names,
                    type_args,
                );
                self.types.registry_mut()
                    .class_role_param_bindings
                    .insert(base_name_str.clone(), bindings);
                self.types.role_pun_construction.push(base_name_str.clone());
                let constructed = self.dispatch_new(Value::package(base_name), args.clone());
                self.types.role_pun_construction.pop();
                match saved_bindings {
                    Some(saved) => {
                        self.types.registry_mut()
                            .class_role_param_bindings
                            .insert(base_name_str.clone(), saved);
                    }
                    None => {
                        self.types.registry_mut()
                            .class_role_param_bindings
                            .remove(&base_name_str);
                    }
                }
                if !pre_existing_class {
                    self.withdraw_role_pun(&base_name_str);
                }
                return Ok(self.types.mark_punned_role_instance(base_name, constructed?, mixins));
            }
        }

        if let ValueView::Package(class_name) = target.view() {
            let class_name = &class_name;
            let cn_resolved = class_name.resolve();
            // Fast path: user-defined class with no BUILD/TWEAK/custom new,
            // only simple parents (Any/Mu/Cool), only $-sigiled attributes,
            // and no native methods. Shared with the VM so `Foo.new(...)` for
            // such classes is constructed without entering the generic method
            // dispatch machinery (see `VM::try_native_default_construct`).
            if let Some(result) = self.try_native_default_construct(*class_name, &args) {
                return result;
            }
            let parametric = Self::parse_parametric_type_name(&cn_resolved);
            let (base_class_name, type_args) = if let Some((base, args)) = &parametric {
                (base.as_str(), Some(args.clone()))
            } else {
                (cn_resolved.as_str(), None)
            };
            // Backtrace::Frame is a VM-provided value rather than a user
            // registered class, but Raku exposes its four-field constructor
            // to code such as JSON::Class's custom backtrace unmarshaller.
            // Keep the same instance shape as frames created by the VM and
            // accept both the documented positional form and named fields.
            if cn_resolved == "Backtrace::Frame" {
                let mut attrs = HashMap::new();
                attrs.insert("file".to_string(), Value::str(String::new()));
                attrs.insert("line".to_string(), Value::int(0));
                attrs.insert("code".to_string(), Value::package(crate::sym!("Code")));
                attrs.insert("subname".to_string(), Value::str(String::new()));
                let mut positional = args.iter().filter(|arg| {
                    !matches!(arg.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                });
                for key in ["file", "line", "code", "subname"] {
                    if let Some(value) = positional.next() {
                        attrs.insert(key.to_string(), value.clone());
                    }
                }
                for arg in &args {
                    if let ValueView::Pair(key, value) = arg.view() {
                        attrs.insert(key.clone(), value.clone());
                    }
                }
                return Ok(Value::make_instance(*class_name, attrs));
            }
            // `IO::Path::Parts` is a parts container, not an `IO::Path` subclass —
            // build it directly before the `IO::Path::`-prefix rule below would
            // register it with an `IO::Path` parent and route `.new` through path
            // assembly (which mis-derives volume/dirname/basename).
            if cn_resolved == "IO::Path::Parts" {
                return Ok(crate::runtime::methods_object_native_ctors_io::build_io_path_parts_instance(&args));
            }
            if cn_resolved.starts_with("IO::Path::")
                && !self.types.registry().classes.contains_key(&cn_resolved)
            {
                self.types.registry_mut().classes.insert(
                    cn_resolved.clone(),
                    ClassDef {
                        parents: vec!["IO::Path".to_string()],
                        attributes: Default::default(),
                        native_methods: std::collections::HashSet::new(),
                        mro: [].into(),
                        attribute_types: HashMap::new(),
                        attribute_smileys: HashMap::new(),
                        attribute_built: HashMap::new(),
                        embedded_attributes: HashSet::new(),
                        wildcard_handles: Vec::new(),
                        class_level_attrs: ValueMap::default(),
                    }.into(),
                );
            }
            // IO::Spec::* types: create an IO::Spec instance with the spec name
            if cn_resolved.starts_with("IO::Spec::") {
                let attrs = HashMap::new();
                return Ok(Value::make_instance(Symbol::intern(&cn_resolved), attrs));
            }
            let class_key = if self.types.registry().classes.contains_key(&cn_resolved) {
                cn_resolved.as_str()
            } else {
                base_class_name
            };
            // A user declaration shadows a same-named builtin. Keep the
            // original base name for the generic class path below, but bypass
            // this builtin-constructor match so `class Set is Hash {}` creates
            // a Set instance rather than an immutable builtin QuantHash.
            let constructor_dispatch_name =
                if self.types.user_declared_classes.contains(&cn_resolved) {
                    "__mutsu_user_class__"
                } else {
                    base_class_name
                };
            // `D.new($prefix)` of a user subclass of `Distribution::Path` (or
            // `D.new(%meta, :$prefix)` of one of `Distribution::Hash`;
            // CompUnit::Repository::Lib's `Distribution::Lib`, #21914): the
            // parent's positional constructor reads the distribution, and the
            // subclass is then built from those attributes by name, so its own
            // attributes, `BUILD` and `TWEAK` run.
            if let Some(dist_parent) = self.types.distribution_parent_class(class_key, &cn_resolved)
                && !self.has_user_method(class_key, "new")
                && args.iter().any(|arg| !matches!(arg.view(), ValueView::Pair(_, _)))
            {
                let is_path = dist_parent == "Distribution::Path";
                let (parent_args, named): (Vec<Value>, Vec<Value>) =
                    args.iter().cloned().partition(|arg| match arg.view() {
                        ValueView::Pair(key, _) => !is_path && key == "prefix",
                        _ => true,
                    });
                let parent =
                    self.dispatch_new(Value::package(Symbol::intern(dist_parent)), parent_args)?;
                let mut normalized = Vec::new();
                if let ValueView::Instance { attributes, .. } = parent.view() {
                    let map = attributes.as_map();
                    for key in ["prefix", "meta", "files"] {
                        if let Some(value) = map.get(key) {
                            normalized.push(Value::pair(key.to_string(), value.clone()));
                        }
                    }
                    if is_path && let Some(prefix) = map.get("prefix") {
                        let meta_file = self.call_method_with_values(
                            prefix.clone(),
                            "add",
                            vec![Value::str("META6.json".to_string())],
                        )?;
                        normalized.push(Value::pair("meta-file".to_string(), meta_file));
                    }
                }
                normalized.extend(named);
                return self.dispatch_new(target.clone(), normalized);
            }
            let is_datetime_subclass = cn_resolved != "DateTime"
                && self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("DateTime"));
            // A user-declared `new` receives the raw arguments (Rakudo's `now`
            // calls `self.new(now, :$timezone, :&formatter)`), like the Date branch below.
            if is_datetime_subclass
                && !is_normalized_datetime_subclass_ctor_args(&args)
                && !self.has_user_method(class_key, "new")
            {
                let positional_args: Vec<Value> = args
                    .iter()
                    .filter(|arg| !matches!(arg.view(), ValueView::Pair(_, _)))
                    .cloned()
                    .collect();
                let mut datetime_ctor_args = Vec::new();
                // Only the six-positional candidate spells out components;
                // any other count goes to `DateTime.new` as it is, which takes
                // one positional and refuses the rest (#18944).
                if positional_args.len() == 6 {
                    datetime_ctor_args
                        .push(Value::pair("year".to_string(), positional_args[0].clone()));
                    datetime_ctor_args
                        .push(Value::pair("month".to_string(), positional_args[1].clone()));
                    datetime_ctor_args
                        .push(Value::pair("day".to_string(), positional_args[2].clone()));
                    if let Some(hour) = positional_args.get(3) {
                        datetime_ctor_args.push(Value::pair("hour".to_string(), hour.clone()));
                    }
                    if let Some(minute) = positional_args.get(4) {
                        datetime_ctor_args.push(Value::pair("minute".to_string(), minute.clone()));
                    }
                    if let Some(second) = positional_args.get(5) {
                        datetime_ctor_args.push(Value::pair("second".to_string(), second.clone()));
                    }
                    for arg in &args {
                        if let ValueView::Pair(key, _) = arg.view()
                            && is_datetime_constructor_named_arg(key)
                        {
                            datetime_ctor_args.push(arg.clone());
                        }
                    }
                } else {
                    datetime_ctor_args = args.clone();
                }
                let datetime = self.dispatch_new(
                    Value::package(crate::sym!("DateTime")),
                    datetime_ctor_args,
                )?;
                let mut normalized_args = vec![datetime];
                for arg in &args {
                    if let ValueView::Pair(key, _) = arg.view()
                        && !is_datetime_constructor_named_arg(key)
                    {
                        normalized_args.push(arg.clone());
                    }
                }
                return self.dispatch_new(target.clone(), normalized_args);
            }
            // Date subclass handling: delegate Date-specific constructor logic
            // then merge custom attributes via the generic constructor.
            let is_date_subclass = cn_resolved != "Date"
                && self.types.class_mro(class_key).iter().any(|name| *name == crate::sym!("Date"));
            // Only delegate if the args don't already contain Date attrs
            // (prevents infinite recursion on second call)
            let has_date_named_args = args.iter().any(|a| {
                matches!(a.view(), ValueView::Pair(k, _) if k == "year" || k == "month" || k == "day")
            });
            if is_date_subclass && !has_date_named_args && !self.has_user_method(class_key, "new") {
                // Build Date first to extract year/month/day/formatter
                let date =
                    self.dispatch_new(Value::package(crate::sym!("Date")), args.clone())?;
                if let ValueView::Instance { attributes, .. } = date.view() {
                    // Now build the subclass instance with all Date attrs plus any custom named attrs
                    let mut new_args = Vec::new();
                    for (k, v) in attributes.as_map().iter() {
                        // The construction of the subclass marks it itself.
                        if k.as_str() != crate::value::temporal_core::DATE_MARK {
                            new_args.push(Value::pair(k.resolve(), v.clone()));
                        }
                    }
                    // Add any non-Date named args from the original call
                    for arg in &args {
                        if let ValueView::Pair(key, _) = arg.view()
                            && !attributes.contains_key(key.as_str())
                        {
                            new_args.push(arg.clone());
                        }
                    }
                    return self.dispatch_new(target.clone(), new_args);
                }
            }
            let is_io_path_like = base_class_name == "IO::Path"
                || self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("IO::Path"));
            if is_io_path_like && !self.has_user_method(class_key, "new") {
                // Pure path-string assembly (registry reads only) — shared with the
                // VM's `try_native_io_path_construct`.
                let args = self.fetch_proxy_ctor_args(&args)?;
                return self.build_io_path_instance(*class_name, &cn_resolved, &args);
            }
            // A user subclass of IO::CatHandle (e.g. `class Foo is IO::CatHandle {}`)
            // inherits the native `.new`, returning an instance of the subclass.
            let is_cathandle_like = base_class_name == "IO::CatHandle"
                || self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("IO::CatHandle"));
            if is_cathandle_like && !self.has_user_method(class_key, "new") {
                return self.build_io_cathandle(*class_name, &args);
            }
            // A Proc::Async subclass inherits its slurpy command constructor.
            // Carry the native state through the normal subclass constructor
            // so its own attributes and BUILD methods are initialized too.
            let is_proc_async_like = cn_resolved != "Proc::Async"
                && self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("Proc::Async"));
            let has_proc_async_state = args.iter().any(|arg| {
                matches!(arg.view(), ValueView::Pair(key, _) if key == "__mutsu_proc_async_state")
            });
            if is_proc_async_like
                && !has_proc_async_state
                && !self.has_user_method(class_key, "new")
            {
                self.require_named_encoding(&args)?;
                let native = crate::runtime::methods_object_native_ctors_io::build_native_proc_async_value(
                    crate::sym!("Proc::Async"),
                    &args,
                )?;
                let ValueView::Instance {
                    attributes: native_attributes,
                    ..
                } = native.view()
                else {
                    unreachable!("Proc::Async constructor returns an instance")
                };
                let marker = Value::pair("__mutsu_proc_async_state".to_string(), Value::TRUE);
                let instance = self.dispatch_new(target.clone(), vec![marker])?;
                let ValueView::Instance { attributes, .. } = instance.view() else {
                    unreachable!("Proc::Async subclass construction returns an instance")
                };
                for (key, value) in native_attributes.as_map().iter() {
                    attributes.insert(key.as_str(), value.clone());
                }
                attributes.insert("__mutsu_proc_async_state", Value::TRUE);
                return Ok(instance);
            }
            // A user subclass of Version (`class MyVer is Version {}`) inherits
            // the native positional-string constructor. `Version`'s own
            // `ValueView::Version` representation carries no class-name tag (#8070),
            // so unlike the constructor_dispatch_name-matched exact-"Version" arm
            // below, a genuine subclass is built as an ordinary tagged Instance —
            // the same `__mutsu_*_value` native-payload convention `is Int`/`is Str`
            // subclasses already use (`seed_native_subclass_payloads`,
            // `display.rs`/`gist.rs`/`methods_instance_ops.rs`) — carrying the
            // built Version under `__mutsu_version_value`. This gives the instance
            // its own method table (so `Version::Raku`'s/`Version::Nginx`'s own
            // added methods resolve normally) while `.Str`/`.raku`/`.gist` and any
            // other unimplemented-on-the-subclass method fall through to the real
            // Version's behavior via the same native-payload delegation.
            let is_version_like = base_class_name == "Version"
                || self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("Version"));
            if is_version_like
                && cn_resolved != "Version"
                && !self.has_user_method(class_key, "new")
            {
                let arg = args.first().cloned().unwrap_or(Value::NIL);
                let mut attrs = HashMap::new();
                attrs.insert(
                    "__mutsu_version_value".to_string(),
                    Self::version_from_value(arg),
                );
                return Ok(Value::make_instance(*class_name, attrs));
            }
            // `Duration.new($tai)` makes a plain `Duration` in every subclass,
            // and an `Instant` is not made by `new` at all (#24805).
            if cn_resolved != "Duration"
                && args.iter().filter(|arg| !matches!(arg.view(), ValueView::Pair(..))).count() == 1
                && self.types.class_mro(class_key).contains(&crate::sym!("Duration"))
                && (skip_user_new || !self.has_user_method(class_key, "new"))
            {
                let tai: Vec<Value> = args
                    .into_iter()
                    .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                    .collect();
                return crate::runtime::methods_object_native_ctors_temporal::build_native_duration_value(&tai);
            }
            if cn_resolved != "Instant"
                && self.types.class_mro(class_key).contains(&crate::sym!("Instant"))
                && (skip_user_new || !self.has_user_method(class_key, "new"))
            {
                return Err(super::native_ctor::arguments::cannot_new(*class_name));
            }
            // A user subclass of Pair (`class ValuePair is Pair`, also reached
            // through `self.Pair::new(...)` from its own `new`) is a tagged
            // Instance carrying the built Pair under `__mutsu_pair_value`, the
            // same native-payload convention as the Version subclass above.
            let is_pair_subclass = cn_resolved != "Pair"
                && self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("Pair"));
            if is_pair_subclass && (skip_user_new || !self.has_user_method(class_key, "new")) {
                let mut attrs = HashMap::new();
                attrs.insert(
                    "__mutsu_pair_value".to_string(),
                    crate::runtime::methods_object_native_ctors_buf_num::build_native_pair_value(&args)?,
                );
                return Ok(Value::make_instance(*class_name, attrs));
            }
            // A user subclass of Range (`class Q is Range {}`, #14015) is the
            // same: `Range.new($min, $max, :excludes-min, :excludes-max)`
            // builds the range it carries under `__mutsu_range_value`, and the
            // native-base redirect answers `Range`'s methods on it.
            let is_range_subclass = cn_resolved != "Range"
                && self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|name| *name == crate::sym!("Range"));
            if is_range_subclass && (skip_user_new || !self.has_user_method(class_key, "new")) {
                let mut attrs = HashMap::new();
                attrs.insert(
                    crate::builtins::native_base::RANGE_PAYLOAD.to_string(),
                    self.range_new_late(&args)?,
                );
                return Ok(Value::make_instance(*class_name, attrs));
            }
            // A user subclass of Seq (`unit class Gauge is Seq`) carries the
            // Seq `Seq.new($iterator)` builds under `__mutsu_seq_value`, as a
            // Range subclass does; `Seq`'s methods answer on it.
            let is_seq_subclass = cn_resolved != "Seq"
                && self.types.class_mro(class_key).iter().any(|name| *name == crate::sym!("Seq"));
            if is_seq_subclass && (skip_user_new || !self.has_user_method(class_key, "new")) {
                let seq = self.dispatch_new(Value::package(crate::sym!("Seq")), args)?;
                let mut attrs = HashMap::new();
                attrs.insert(
                    crate::builtins::native_base::SEQ_PAYLOAD.to_string(),
                    seq,
                );
                return Ok(Value::make_instance(*class_name, attrs));
            }
            if let Some(result) = self.try_native_objat_subclass_construct(*class_name, &args) {
                return result;
            }
            // The native constructor of a builtin class (`native_ctor`): the
            // arms of what used to be a `match` on this name. A user
            // declaration of the same name bypassed it (`constructor_dispatch_name`).
            if let Some(ctor) = super::native_ctor::lookup(constructor_dispatch_name) {
                let call = super::native_ctor::CtorCall {
                    class_name: *class_name,
                    class_key,
                    base_class_name,
                    type_args: &type_args,
                };
                if let Some(result) = self.run_native_ctor(&ctor, &call, args.clone()) {
                    return result;
                }
            }
            // Not `if let ... else`: the role branch is skipped entirely while
            // this very role is constructing through its own pun (see the
            // delegation at the end of the branch), so the re-entry falls
            // through to the class path below instead of looping here.
            let role = if self
                .types
                .role_pun_construction
                .iter()
                .any(|n| n == &cn_resolved)
            {
                None
            } else {
                self.types.registry().roles.get(&cn_resolved).cloned()
            };
            if let Some(role) = role {
                // Check for attribute conflicts detected during role composition
                if let Some((attr_name, role_a, role_b)) = role.attribute_conflicts.first() {
                    return Err(crate::runtime::types::attribute_conflict_error(
                        attr_name,
                        &class_name.resolve(),
                        role_a,
                        role_b,
                    ));
                }
                // A plain role constructs through its one persistent pun, the
                // `R\0pun` class `R.^pun` and `R.m` answer with (#20789), so
                // `R.new.WHAT === R.^pun`. A role group without a
                // zero-parameter candidate, or a stub, has no such pun and
                // keeps the transient pun below.
                if let Some(pun) = self.ensure_plain_role_pun_class(&cn_resolved)? {
                    return self.dispatch_new(Value::package(Symbol::intern(&pun)), args);
                }
                if role.methods.contains_key("new") {
                    let role_name = class_name.resolve();
                    self.ensure_role_punned_to_class(&role_name)?;
                    // ADR-0019 F6: VM-level direct-dispatch path first (see
                    // `try_dispatch_compiled_method_direct`'s doc comment).
                    // `target` is the role's own type object, freshly punned
                    // to a class above, so it already carries the right
                    // `Package` symbol for resolution.
                    let dispatched = if let Some(result) =
                        self.try_dispatch_compiled_method_direct(&target, "new", &args)
                    {
                        result.map(|v| (v, AttrMap::new()))
                    } else {
                        self.run_instance_method_at(
                            "newdispatch",
                            class_name.as_str(),
                            AttrMap::new(),
                            "new",
                            args.clone(),
                            None,
                        )
                    };
                    self.withdraw_role_pun(&role_name);
                    match dispatched {
                        Ok((result, _)) => {
                            if let ValueView::Instance {
                                class_name: result_class,
                                attributes,
                                ..
                            } = result.view()
                                && result_class.as_str() == role_name
                            {
                                let mut mixins = ValueMap::default();
                                mixins.insert(
                                    MetaNs::Role.owned_key_for_str(&role_name),
                                    Value::TRUE,
                                );
                                // Mirror `mark_punned_role_instance`'s role-id
                                // marker so this instance's `.WHAT` keys to
                                // the same composition-cache entry `^pun`
                                // does (`punned_role_type_object`).
                                let role_id = self
                                    .types.registry()
                                    .roles
                                    .get(&role_name)
                                    .map_or(0, |r| r.role_id);
                                if role_id != 0 {
                                    mixins.insert(
                                        MetaNs::RoleId.owned_key_for_str(&role_name),
                                        Value::int(role_id as i64),
                                    );
                                }
                                mixins.insert(
                                    MetaNs::RoleSeq.owned_key_for_str(&role_name),
                                    Value::int(crate::value::next_instance_id() as i64),
                                );
                                for (name, value) in attributes.as_map().iter() {
                                    mixins.insert(
                                        MetaNs::Attr.owned_key_for_str(name.resolve()),
                                        value.clone(),
                                    );
                                }
                                return Ok(Value::mixin(result, mixins));
                            }
                            return Ok(result);
                        }
                        Err(e) if e.is_multi_no_match() => {}
                        Err(e) => return Err(e),
                    }
                }
                if args
                    .iter()
                    .any(|a| !matches!(a.view(), ValueView::Pair(..)))
                {
                    return Err(constructor_positional_error(&cn_resolved));
                }
                // Punning constructs through the ordinary *class* path: compose
                // the role into a class of the same name and re-enter `.new` on
                // it, so attribute seeding, `is required`, coercion-typed
                // attributes and -- the reason this delegation exists -- the
                // BUILD and TWEAK phases behave exactly as they do for
                // `class C does R { }`.
                //
                // Reproducing construction here instead had drifted from the
                // class path it was a copy of: BUILD and TWEAK were never run at
                // all, so a role that initialises its attributes in BUILD punned
                // to an object with them unset. `Cro::Policy::Timeout` fills its
                // `%.phases` from a role parameter that way and is instantiated
                // as a pun, which is how this was found.
                //
                // The pun is withdrawn afterwards unless the name was already a
                // class, so the role stays a role -- the same bookkeeping the
                // `new`-declaring branch above performs.
                // The attribute-less stand-in an `is R` header left under the
                // role's name is set aside while the role's real pun builds
                // the object, and put back afterwards (#20516).
                let stand_in = self.types.registry().role_pun_stand_ins.contains(&cn_resolved)
                    && self.types.registry().classes.contains_key(&cn_resolved);
                let stand_in_snapshot = stand_in.then(|| {
                    let snapshot =
                        super::registration_class_validate::ClassRegSnapshot::capture(self, &cn_resolved);
                    self.withdraw_role_pun(&cn_resolved);
                    snapshot
                });
                let pre_existing_class = self.types.registry().classes.contains_key(&cn_resolved);
                self.ensure_role_punned_to_class(&cn_resolved)?;
                self.types.role_pun_construction.push(cn_resolved.clone());
                let constructed = self.dispatch_new(target.clone(), args.clone());
                self.types.role_pun_construction.pop();
                if !pre_existing_class {
                    self.withdraw_role_pun(&cn_resolved);
                }
                if let Some(snapshot) = stand_in_snapshot {
                    snapshot.restore(self, &cn_resolved);
                    self.caches.native_ctor_plan_cache.clear();
                    self.caches.native_ctor_plan_builtin.clear();
                }
                return Ok(self.types.mark_punned_role_instance(
                    *class_name,
                    constructed?,
                    ValueMap::default(),
                ));
            }
            // Auto-pun role to class if needed (e.g., role COERCE calling self.new)
            if !self.types.registry().classes.contains_key(&cn_resolved)
                && self.types.registry().roles.contains_key(&cn_resolved)
            {
                self.ensure_role_punned_to_class(&cn_resolved)?;
            }
            if self.types.registry().classes.contains_key(&cn_resolved)
                || type_args
                    .as_ref()
                    .is_some_and(|_| self.types.registry().classes.contains_key(base_class_name))
            {
                let class_key = if self.types.registry().classes.contains_key(&cn_resolved) {
                    cn_resolved.as_str()
                } else {
                    base_class_name
                };
                // Check if this class is a Proxy subclass
                {
                    let mro = self.types.class_mro(class_key);
                    if mro.iter().any(|c| *c == crate::sym!("Proxy")) {
                        return self.construct_proxy_subclass(class_key, &args);
                    }
                }
                // Semaphore takes a positional permits argument; build the
                // instance directly using the semaphore registry.
                if class_key == "Semaphore" {
                    let permits = args
                        .first()
                        .map(|v| match v.view() {
                            ValueView::Int(i) => i,
                            ValueView::Num(f) => f as i64,
                            _ => v.to_string_value().parse::<i64>().unwrap_or(1),
                        })
                        .unwrap_or(1)
                        .max(0);
                    let mut attrs = HashMap::new();
                    attrs.insert("permits".to_string(), Value::int(permits));
                    attrs.insert(
                        "semaphore-id".to_string(),
                        Value::int(super::native_methods::next_semaphore_id(permits) as i64),
                    );
                    return Ok(Value::make_instance(*class_name, attrs));
                }
                // An explicit `proto method new` owns dispatch. When there are
                // no multi candidates it is registered only as a proto (so
                // `has_user_method` is false), yet `.new` must still run the
                // proto body: `proto method new() { 42 }` returns 42, while a
                // pure forwarder `proto method new($) {*}` with no candidates
                // surfaces X::Multi::NoMatch. Route through the proto runner
                // instead of falling back to the default constructor.
                if !skip_user_new
                    && !self.has_user_method(class_key, "new")
                    && let Some((owner, proto)) =
                        self.lookup_proto_method(class_name.as_str(), "new")
                {
                    // A pure `{*}` forwarder proto with no multi candidates can
                    // never dispatch, so running it would recurse forever via
                    // `__PROTO_DISPATCH__` re-entering `.new`. Short-circuit to
                    // X::Multi::NoMatch. A proto with a real body (no `{*}`)
                    // runs normally and returns its value.
                    if proto
                        .body
                        .iter()
                        .any(|s| matches!(s, Stmt::Expr(Expr::Whatever)))
                    {
                        let cn = class_name.resolve();
                        return Err(self.user_method_no_match(&target, &cn, "new", &args));
                    }
                    let cn = class_name.resolve();
                    return self.run_proto_method(
                        target.clone(),
                        &cn,
                        &owner,
                        "new",
                        args.clone(),
                        proto,
                    );
                }
                // Check for user-defined .new method first
                if !skip_user_new && self.has_user_method(class_key, "new") {
                    // ADR-0019 F6: VM-level direct-dispatch path first (see
                    // `try_dispatch_compiled_method_direct`'s doc comment).
                    // `target` is `Package(class_name)` here (see the
                    // destructure above), matching the class name this site
                    // has always dispatched against.
                    let dispatched = if let Some(result) =
                        self.try_dispatch_compiled_method_direct(&target, "new", &args)
                    {
                        result.map(|v| (v, AttrMap::new()))
                    } else {
                        let cn = class_name.resolve();
                        // No user `new` candidate taking these arguments, and no
                        // explicit proto owning dispatch: the `Err` arm below
                        // falls through to the default constructor and drops the
                        // error. Hand it the plain no-match error instead of
                        // letting the dispatcher format every candidate signature
                        // and the argument profile into a message nobody reads
                        // (#9494: Text::CSV's `CSV::Field.new`, whose only
                        // candidate takes a `Str(Cool)`, once per parsed field).
                        if self.lookup_proto_method(&cn, "new").is_none()
                            && self.types.has_visible_user_method(&cn, "new")
                            && self
                                .resolve_method_with_owner_invocant(
                                    &cn,
                                    "new",
                                    &args,
                                    &Value::package(*class_name),
                                )?
                                .is_none()
                        {
                            Err(super::methods_signature_errors::multi_no_match_signal("new"))
                        } else {
                            self.run_instance_method_at(
                                "newdispatch",
                                &cn,
                                AttrMap::new(),
                                "new",
                                args.clone(),
                                None,
                            )
                        }
                    };
                    match dispatched {
                        Ok((result, _updated)) => return Ok(result),
                        Err(e) => {
                            // If multi dispatch failed (no matching candidate),
                            // fall through to the built-in Mu.new default constructor.
                            // This matches Raku's behavior where Mu.new(*%attrinit) is
                            // always available as a fallback multi candidate.
                            if !e.is_multi_no_match() {
                                return Err(e);
                            }
                            // An explicit `proto method new` OVERRIDES the inherited
                            // Mu.new proto, so it owns dispatch entirely: a no-match
                            // must surface as X::Multi::NoMatch rather than falling
                            // back to the default constructor (which would wrongly
                            // give X::Constructor::Positional).
                            let cn = class_name.resolve();
                            if self.lookup_proto_method(&cn, "new").is_some() {
                                if e.exception.as_deref().is_some_and(|ex| {
                                    matches!(ex.view(), ValueView::Instance { class_name, .. }
                                        if class_name.as_str() == "X::Multi::NoMatch")
                                }) {
                                    return Err(e);
                                }
                                return Err(self.user_method_no_match(&target, &cn, "new", &args));
                            }
                            // Mu.new only accepts named arguments. If the call
                            // had positional args and no multi candidate matched,
                            // die like Raku does.
                            let has_positional = args.iter().any(|a| {
                                !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                            });
                            if has_positional {
                                // Check if this class composes Baggy/Setty role;
                                // if so, redirect to Bag-like construction
                                let cn = class_name.resolve();
                                if self.types.class_does_baggy_or_setty(&cn) {
                                    return self.construct_baggy_instance(&cn, &args);
                                }
                                // The inherited constructor multis of a builtin
                                // temporal ancestor stay candidates next to the
                                // subclass's own (`class Workdate is Date` with
                                // only some `multi method new`): `Workdate.new($date)`
                                // reaches `Date.new($date)`, blessed as the subclass.
                                if let Some(built) =
                                    self.construct_via_temporal_ancestor(&cn, &args)
                                {
                                    return built;
                                }
                                return Err(constructor_positional_error(class_name.as_str()));
                            }
                            // Fall through to the default constructor below:
                            // a built-in one, which reads a named
                            // `.map`/`.grep`/gather Seq the user `new` was
                            // handed unread.
                            self.reify_ctor_seq_args(*class_name, &args)?;
                        }
                    }
                }
                // `Mu.new` is `self.bless(|%attrinit)`: a class (or composed
                // role) that declares its own `bless` has it run for `.new`
                // (ValueTypeCache's cache keyed on the `new` arguments). Its
                // `self.Mu::bless(|%_)` reaches `dispatch_bless` directly, so
                // this cannot recurse. Positional arguments keep the
                // `Mu.new` rejection below.
                if self.native_ctor_plan(Symbol::intern(class_key)).has_custom_bless
                    && args
                        .iter()
                        .all(|a| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
                {
                    // The user method itself: `call_method_with_values` finds
                    // `Mu.bless`'s late table row first and would skip it.
                    let dispatched = if let Some(result) =
                        self.try_dispatch_compiled_method_direct(&target, "bless", &args)
                    {
                        result.map(|v| (v, AttrMap::new()))
                    } else {
                        self.run_instance_method_at(
                            "newdispatch",
                            class_key,
                            AttrMap::new(),
                            "bless",
                            args.clone(),
                            None,
                        )
                    };
                    return dispatched.map(|(result, _updated)| result);
                }
                // Laid out like every other construction path (ADR-0121 D2):
                // the slots also record which attributes hold only their seed
                // (`nqp::attrinited`, D4).
                let mut attrs = AttrMap::with_layout(
                    self.native_ctor_plan(Symbol::intern(class_key))
                        .layout
                        .clone(),
                );
                let mut positional_ctor_args: Vec<Value> = Vec::new();
                let saved_default_env = self.env.clone();
                let role_bindings = {
                    let registry = self.types.registry();
                    registry
                        .class_role_param_bindings
                        .get(class_key)
                        .or_else(|| {
                            registry
                                .class_role_param_bindings
                                .get(class_name.as_str())
                        })
                        .cloned()
                };
                if let Some(role_bindings) = &role_bindings {
                    for (name, value) in role_bindings {
                        self.env.insert(name.clone(), value.clone());
                    }
                }
                let role_binding_symbols = role_bindings.as_ref().map(|bindings| {
                    bindings
                        .keys()
                        .flat_map(|name| {
                            [
                                Symbol::intern(name),
                                Symbol::intern(name.trim_start_matches([':', '$', '@', '%', '&'])),
                            ]
                        })
                        .collect::<HashSet<_>>()
                });
                let class_attrs_info = self.types.collect_class_attributes(class_key);
                // Check required attributes BEFORE evaluating defaults
                // (required attributes are checked before defaults run)
                let provided_attr_names = crate::runtime::ProvidedNamed(&args);
                // If a BUILD phase runs, BUILD may set the attribute, so the
                // check waits until after it (below). A `submethod BUILD` that
                // a parametric role composed in is not a method of the class
                // (`class_has_method`), but the plan counts it (#20484).
                let has_build = class_attrs_info.iter().any(|attr| attr.is_required.is_some())
                    && (self.types.class_has_method(class_key, "BUILD") || {
                        let plan = self.native_ctor_plan(Symbol::intern(class_key));
                        plan.has_build && !plan.new_skips_phases
                    });
                for attr in &class_attrs_info {
                    if let Some(reason) = &attr.is_required
                        && !has_build
                        && !provided_attr_names.contains(attr.name.as_str())
                    {
                        // A positional argument is refused before any attribute.
                        if args.iter().any(|arg| !matches!(arg.view(), ValueView::Pair(..)))
                            && !self.types.class_does_baggy_or_setty(class_name.as_str())
                            && !default_new_accepts_positionals(&self.types.class_mro(class_key))
                        {
                            return Err(constructor_positional_error(class_name.as_str()));
                        }
                        let attr_full_name = format!("{}!{}", attr.sigil, attr.name);
                        return Err(RuntimeError::attribute_required(
                            &attr_full_name,
                            reason.as_deref(),
                        ));
                    }
                }
                // Build a sigil map for later coercion
                // A sigil-colliding name (`has %!d; has $.d`) maps to the
                // public declaration: only it can be bound from a named arg.
                let mut sigil_map: HashMap<String, char> = class_attrs_info
                    .iter()
                    .map(|attr| (attr.name.clone(), attr.sigil))
                    .collect();
                for attr in class_attrs_info.iter().filter(|attr| attr.is_public) {
                    sigil_map.insert(attr.name.clone(), attr.sigil);
                }
                // Attribute type constraints (MRO-wide), used to coerce a provided
                // value for a coercion-typed attribute (`has Int() $.x`).
                let attr_type_constraints = self.attribute_type_constraints_shared(class_key);
                // Raku's default BUILDALL ignores a named argument that names no
                // attribute; storing it would make `eqv` compare a key the object
                // is not supposed to have. Only when the class's attribute set is
                // fully known — see `NativeCtorPlan::attrs_fully_known`.
                let ctor_plan = self.native_ctor_plan(crate::symbol::Symbol::intern(class_key));
                let attrs_fully_known = ctor_plan.attrs_fully_known;
                // First, collect constructor args into attrs
                self.env = saved_default_env.clone();
                let class_mro = self.types.class_mro(class_key);
                // When BUILD is defined, it controls attribute initialization,
                // so we skip automatic named-arg-to-attribute mapping.
                let any_build = !ctor_plan.new_skips_phases && class_mro.iter().map(|s| s.as_str()).any(|cn| {
                    cn != "Any"
                        && cn != "Mu"
                        && self.types.registry().user_method_overloads(cn, "BUILD").is_some()
                });
                // Role-composed BUILD submethods count as a BUILD phase too, for
                // the attribute-initializer ordering below (not for the
                // named-arg mapping above, which only a class BUILD takes over).
                // The plan's `has_build` counts them, from the class shape
                // (re-ordering every role's submethods per construction was
                // most of a `.new`, #12917).
                let has_build_phase =
                    any_build || (ctor_plan.defers_initializers() && !ctor_plan.new_skips_phases);
                // A custom BUILD takes over named-arg → attribute mapping only
                // for the attributes of the MRO layer declaring it; other
                // layers still auto-assign (see `build_owning_attr_names`).
                let build_owned_attrs = if has_build_phase {
                    let mro_names: Vec<String> =
                        class_mro.iter().map(|s| s.as_str().to_string()).collect();
                    self.build_owning_attr_names(&mro_names)
                } else {
                    Default::default()
                };
                let mut deferred_defaults: Vec<super::attr_build_defaults::DeferredAttrDefault> =
                    Vec::new();
                // S1: a plain (non-`|`) Slip is ONE argument, even an empty
                // one -- Mu.new's "positional args were passed" rejection
                // below must fire for `Foo.new(Empty)` exactly as it does for
                // any other bare positional value, even though the SAME
                // Slip flattens to zero elements in `positional_ctor_args`
                // (S4, for an Array/List-derived subclass's slurpy backing
                // storage). Tracked separately so the empty-Slip case can't
                // silently skip the rejection just because it contributed no
                // elements to the flattened list.
                let mut saw_bare_positional_arg = false;
                for val in &args {
                    match val.view() {
                        ValueView::Pair(k, v) => {
                            if !build_owned_attrs.contains(k.as_str())
                                && self.types.is_attribute_buildable(class_key, k)
                                && (!attrs_fully_known || sigil_map.contains_key(k.as_str()))
                            {
                                self.store_ctor_named_value(
                                    class_key, &ctor_plan, &mut attrs,
                                    (k, sigil_map.get(k).copied().unwrap_or('$')), v.clone(),
                                )?;
                            }
                            // When BUILD exists, named args are passed to BUILD
                            // which controls attribute initialization directly
                        }
                        ValueView::Instance {
                            class_name: src_class,
                            attributes: src_attrs,
                            ..
                        } if class_mro.contains(&src_class) => {
                            for (attr, value) in src_attrs.as_map().iter() {
                                attrs.insert(*attr, value.clone());
                            }
                        }
                        // ADR-0054 S4: a `Slip` value always flattens into a
                        // slurpy positional list context, regardless of
                        // call-site `|` syntax -- this is Mu.new's default
                        // constructor, which for an `is Array`/`is List`
                        // subclass without its own `new` (e.g. Cro::HTTP's
                        // `Cro::HTTP::MultiValue is List`) treats
                        // `positional_ctor_args` as that subclass's `*@values`
                        // slurpy backing storage below. An ordinary
                        // (non-`|`) Slip-valued arg here (e.g.
                        // `MultiValue.new($existing.Slip, $p.value)`) must
                        // still flatten, mirroring `builtin_map`/
                        // `builtin_grep`. `saw_bare_positional_arg` (S1) is
                        // set regardless of how many elements the Slip
                        // flattens into, so an EMPTY Slip still counts as one
                        // positional argument for the rejection check below
                        // (`Foo.new(Empty)` errors in raku exactly like
                        // `Foo.new(42)` does), even though it contributes zero
                        // elements to an Array/List subclass's backing store.
                        ValueView::Slip(items) => {
                            saw_bare_positional_arg = true;
                            positional_ctor_args.extend(items.iter().cloned());
                        }
                        _ => {
                            saw_bare_positional_arg = true;
                            positional_ctor_args.push(val.clone());
                        }
                    }
                }
                // Mu.new only accepts named arguments. If positional args
                // were passed and this is not a subclass that accepts them,
                // reject -- keyed on `saw_bare_positional_arg` rather than
                // `positional_ctor_args.is_empty()` so a bare `Empty` (S1: one
                // argument, even though it flattens to zero elements) still
                // triggers the rejection, matching raku's
                // `Foo.new(Empty)` -> "only takes named arguments".
                if saw_bare_positional_arg {
                    // Check if this class composes Baggy/Setty role;
                    // if so, redirect to Bag-like construction
                    let cn = class_name.resolve();
                    if self.types.class_does_baggy_or_setty(&cn) {
                        return self.construct_baggy_instance(&cn, &args);
                    }
                    if !default_new_accepts_positionals(&class_mro) {
                        return Err(constructor_positional_error(class_name.as_str()));
                    }
                    // A number's subclass takes what the number's `new` takes.
                    for base in ["Rat", "FatRat", "Complex"] {
                        if class_mro.contains(&crate::symbol::Symbol::intern(base))
                            && let Some(refused) = self.native_ctor_refusal(base, &args)
                        {
                            return Err(refused);
                        }
                    }
                }
                // A `|@x` slip (or a `Seq`) passed to an `@`-sigiled attribute
                // (`:backends(|@x)`) arrives as a `Slip`/`Seq`. Assigning a list to a
                // `@` container flattens it (just like `my @a = |@x` yields an
                // `Array`, not a `Slip`), so materialize it into a plain mutable
                // `Array` here. Without this the attribute keeps a `Slip` whose
                // `.^name` is `Slip` and whose re-iteration differs from raku's `Array`.
                for attr in &class_attrs_info {
                    let attr_name = &attr.name;
                    let storage_key =
                        super::attribute_storage_key(&class_attrs_info, attr_name, attr.sigil);
                    let flat_items = if attr.sigil == '@' {
                        match attrs.get(storage_key).map(Value::view) {
                            Some(ValueView::Slip(items)) => Some(items.to_vec()),
                            Some(ValueView::Seq(items)) => Some(items.to_vec()),
                            _ => None,
                        }
                    } else {
                        None
                    };
                    if let Some(items) = flat_items {
                        let flattened = Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                            ArrayKind::Array,
                        );
                        attrs.insert(storage_key, flattened);
                    }
                }
                // A value for an `@` attribute with a declared shape is
                // assigned into that shape.
                for attr in &class_attrs_info {
                    if attr.sigil == '@'
                        && let Some(dims) = &attr.declared_shape
                        && let storage_key =
                            super::attribute_storage_key(&class_attrs_info, &attr.name, attr.sigil)
                        && let Some(value) = attrs.get(storage_key).cloned()
                    {
                        let stored =
                            self.shaped_attr_value(class_key, &attr.name, dims, Some(&value))?;
                        attrs.insert(storage_key, stored);
                    }
                }
                self.enforce_attribute_where_constraints(class_key, &class_attrs_info, &attrs)?;
                self.enforce_attribute_smiley_constraints(class_key, &attrs, None)?;
                // A type object cannot seed a numeric base's payload; an
                // `is Array` / `is List` element can be any value (`Any`).
                if matches!(
                    positional_ctor_args.first().map(Value::view),
                    Some(ValueView::Package(_))
                ) && !class_mro.iter().any(|n| *n == crate::sym!("Array") || *n == crate::sym!("List"))
                {
                    return Err(RuntimeError::new("Cannot convert type object to Int"));
                }
                if class_mro.iter().any(|n| *n == crate::sym!("Array") || *n == crate::sym!("List"))
                    && !attrs.contains_key(crate::symbol::wk::array_storage())
                    && !positional_ctor_args.is_empty()
                {
                    let mut elems = positional_ctor_args.clone();
                    // `Array.new($seq)` iterates its one Seq, which consumes it.
                    if let [only] = elems.as_mut_slice()
                        && !only.is_item_seq()
                        && class_mro.iter().any(|n| *n == crate::sym!("Array"))
                    {
                        *only = self.own_seq_for_store(only.clone(), '@')?;
                    }
                    let elems = self.types.positional_new_onearg_spread(class_key, elems);
                    let storage = self.positional_subclass_storage(class_key, elems)?;
                    attrs.insert("__mutsu_array_storage".to_string(), storage);
                }
                let mut payload_args = positional_ctor_args.clone();
                self.int_payload_argument(&class_mro, &mut payload_args)?;
                super::seed_native_subclass_payloads(
                    &mut attrs,
                    &class_mro,
                    &args,
                    &payload_args,
                );
                self.seed_iteration_buffer_storage(class_key, &mut attrs, &class_mro);
                self.seed_concurrency_payload(&mut attrs, &class_mro, &args);
                self.seed_repository_state(&mut attrs, &class_mro, &args);
                // `class C is BagHash { }` and its Set/Mix siblings keep their
                // entries in `__baggy_data__`, the same way the `is Hash` and
                // `is Array` blocks above use their own backing attributes.
                self.seed_quanthash_storage(crate::symbol::Symbol::intern(class_key), &mut attrs, &positional_ctor_args)?;
                // Then evaluate defaults for attributes not provided by args,
                // binding `self` so default expressions like `self.x` work.
                // Restore role parameter bindings so that default expressions
                // referencing role type parameters (e.g., `has $.x = $a`) work.
                // Also add class-qualified versions (e.g., `AP_2::a`) so that
                // bindings resolve correctly when current_package is the class.
                let role_bindings = {
                    let registry = self.types.registry();
                    registry
                        .class_role_param_bindings
                        .get(class_key)
                        .or_else(|| {
                            registry
                                .class_role_param_bindings
                                .get(class_name.as_str())
                        })
                        .cloned()
                };
                if let Some(role_bindings) = role_bindings {
                    for (name, value) in &role_bindings {
                        self.env.insert(name.clone(), value.clone());
                        self.env.insert(
                            crate::qualified::qualified_text(class_key, name)
                                .as_str()
                                .to_string(),
                            value.clone(),
                        );
                    }
                }
                // The object under construction exists from here on: an
                // initializer's `self` IS the object `new` returns, not a
                // snapshot of it. A closure an initializer creates keeps that
                // `self`, and has to see the attributes set after it ran — and
                // the same identity (FINALIZER's `has &!finalizer =
                // FINALIZER.register: { self.finalize() }`, whose block later
                // calls `&!finalizer()` through `self`).
                let inv = Value::make_instance(*class_name, attrs.clone());
                let inv_cell = Self::self_instance_attrs(&inv)
                    .expect("a freshly built instance has an attribute cell");
                // The inherited native node must exist before attribute
                // initializers and BUILD/TWEAK observe this instance.
                if let Some(native_parent) = class_mro
                    .iter()
                    .map(Symbol::resolve)
                    .find(|name| name.starts_with("RakuAST::"))
                    && let Some(node) = crate::rakuast_model::construct::construct(&crate::scope::NameScope::default(), &native_parent, "new", &args)?
                {
                    inv_cell.set_rakuast_base(node.to_value());
                }
                for attr in class_attrs_info.clone() {
                    let binding = self.attribute_binds_in_mro(class_key, &attr).then(|| attr.clone());
                    let attr_type_constraint = super::attribute_type_constraint(
                        &class_attrs_info,
                        &attr,
                        &attr_type_constraints,
                    );
                    let ClassAttributeDef {
                        name: attr_name,
                        default,
                        captured_env,
                        captured_unit,
                        role_param_bindings,
                        declaring_package,
                        sigil,
                        default_is_seed,
                        default_is_trait,
                        ..
                    } = attr;
                    let storage_key =
                        super::attribute_storage_key(&class_attrs_info, &attr_name, sigil);
                    let descriptor_name = ctor_plan
                        .layout
                        .slot_of(storage_key)
                        .and_then(|slot| ctor_plan.attr_descriptor_names[slot].as_deref());
                    if attrs.contains_key(storage_key) {
                        continue;
                    }
                    let seeds = default.is_none() || default_is_seed;
                    // Clone the override out and drop the registry guard before
                    // call_sub_value re-enters user code (RwLock is not reentrant).
                    let build_override = self.types.attribute_build_override(class_key, &attr_name);
                    // With a BUILD phase the initializer runs AFTER BUILD and
                    // only if BUILD left the attribute alone, so seed the slot
                    // now and postpone the initializer (see attr_build_defaults).
                    // An `is default(...)` value is not an initializer: it belongs to
                    // the attribute's container, so it holds before BUILD runs.
                    if has_build_phase
                        && !(default_is_trait && build_override.is_none())
                        && (build_override.is_some() || default.is_some())
                    {
                        let mut seed = self.seed_attr_value(
                            class_key,
                            &attr_name,
                            sigil,
                            &attr_type_constraints,
                        );
                        if let Some(dims) = class_attrs_info
                            .iter()
                            .find(|attr| attr.sigil == '@' && attr.name == attr_name)
                            .and_then(|attr| attr.declared_shape.as_deref())
                        {
                            seed = self.shaped_attr_value(class_key, &attr_name, dims, None)?;
                        }
                        if let Some(name) = descriptor_name {
                            seed.stamp_descriptor_name(name);
                        }
                        deferred_defaults.push(super::attr_build_defaults::DeferredAttrDefault {
                            name: attr_name.clone(),
                            sigil,
                            default,
                            captured_env,
                            captured_unit,
                            declaring_package,
                            role_param_bindings,
                            build_override,
                            seed: seed.clone(),
                            default_is_seed,
                            plan_index: None,
                        });
                        attrs.insert_seed(storage_key, seed);
                        continue;
                    }
                    if let Some(binding) = binding.filter(|_| !seeds && build_override.is_none()) {
                        inv_cell.commit_attrs(attrs.clone());
                        let value = self.bound_constructor_default(*class_name, &binding, &inv, &attrs)?;
                        crate::runtime::constructor_binding::bind_constructor_attribute(&mut attrs, storage_key, &attr_name, value);
                        continue;
                    }
                    // An `is built(&code)` override is an initializer the
                    // source wrote; only a missing or synthesized one seeds.
                    let seeds = seeds && build_override.is_none();
                    let val = if let Some(build_override) = build_override {
                        // Rakudo calls the closure as `(object, type)`: the
                        // instance built so far and the attribute's type object.
                        inv_cell.commit_attrs(attrs.clone());
                        let attr_type = self
                            .types.class_attribute_default(class_key, &attr_name)
                            .unwrap_or_else(|| {
                                self.seed_attr_value(
                                    class_key,
                                    &attr_name,
                                    sigil,
                                    &attr_type_constraints,
                                )
                            });
                        let val =
                            self.call_sub_value(build_override, vec![inv.clone(), attr_type])?;
                // A `.map`/`.grep` result is still deferred; the attribute
                // owns its elements, so pull them now (ADR-0058).
                self.reify_map_grep_seq(&val)?;
                        // What the closure returns is the container, a SetHash included.
                        crate::runtime::methods_signature::coerce_attr_value_by_sigil(val, sigil)
                    } else if default_is_seed
                        && attr_type_constraint
                            .as_deref()
                            .is_some_and(|tc| {
                                crate::runtime::methods_object::native_scalar_default(tc).is_some()
                                    || tc.contains('[') && !tc.contains('(')
                                    || self.type_object_spelling(tc).is_some()
                                    // The storage name of a `my` class.
                                    || tc.contains('\u{0}')
                            })
                    {
                        // The seed of a parameterized type (`has CA2[uint16] $.k`)
                        // is its type object; evaluating the spelling as a bare
                        // word cannot see a `constant CA2 = CArray` alias, and
                        // may see a caller's lexical type (#23111).
                        self.seed_attr_value(class_key, &attr_name, sigil, &attr_type_constraints)
                    } else if let Some(arg) = default {
                        // Fast path: simple literal defaults (e.g. from native types
                        // like `has uint32 $.a` which generate `default: Int(0)`)
                        // don't need env manipulation or self-binding.
                        if let Some(lit_val) = arg
                            .literal()
                            .filter(|value| super::literal_needs_no_type_check(sigil, value))
                        {
                            self.attr_initial_value(class_key, &attr_name, sigil, lit_val.into_owned())?
                        } else {
                            // Before BUILD the evaluation context is the
                            // instance itself, carrying the attributes settled
                            // so far.
                            inv_cell.commit_attrs(attrs.clone());
                            let val = self.eval_attr_default_expr(
                                class_key,
                                *class_name,
                                &arg,
                                &inv,
                                &attrs,
                                super::attr_build_defaults::AttrDeclScope {
                                    env: captured_env.as_ref(),
                                    unit: captured_unit,
                                    package: declaring_package.map(|p| p.as_str()),
                                    role: role_param_bindings.as_ref(),
                                },
                            )?;
                            let val = self.list_attr_value(val, sigil)?;
                            self.attr_initial_value(class_key, &attr_name, sigil, val)?
                        }
                    } else {
                        self.seed_attr_value(class_key, &attr_name, sigil, &attr_type_constraints)
                    };
                    // A coercion-typed attribute (`has Int() $.x = "42"`) coerces
                    // its evaluated default through the target type, just like a
                    // provided value. (The bare type-object default for an
                    // uninitialized coercion attribute coerces to itself.)
                    let val = if sigil == '$'
                        && !seeds
                        && let Some(tc) = attr_type_constraint.as_ref()
                    {
                        self.attr_converted_value(tc, val)?
                    } else {
                        val
                    };
                    let mut val = Self::itemize_attr_store_value(sigil, val);
                    if let Some(name) = descriptor_name {
                        val.stamp_descriptor_name(name);
                    }
                    if seeds {
                        attrs.insert_seed(storage_key, val);
                    } else {
                        attrs.insert(storage_key, val);
                    }
                }
                // Embed `is default(...)` element defaults into `@`/`%` containers
                // (evaluating any role-deferred expression while type params are
                // still bound in `self.env`).
                self.apply_container_attribute_defaults(crate::symbol::Symbol::intern(class_key), &mut attrs);
                // An attribute whose initializer is deferred still holds its seed
                // here, so it is exempt from both checks — they run again on the
                // final attributes after the BUILD phase (a deferred initializer
                // implies a BUILD phase, so that pass always happens).
                self.enforce_pre_build_attr_constraints(
                    class_key,
                    &class_attrs_info,
                    &attrs,
                    &deferred_defaults,
                    true,
                    // With a BUILD submethod the pre-BUILD attrs are not final;
                    // the provided-and-undefined `:D` check must wait.
                    Some((!any_build).then_some(provided_attr_names)),
                )?;
                // Restore env after default evaluation, but preserve side effects
                // on variables that already existed in the caller environment.
                // Role type parameters are temporary bindings for this
                // construction, not side effects. A caller may already have a
                // lexical with the same name (`$type` is the common case), so
                // copying the temporary value back would silently rebind the
                // caller's receiver after `R[T]` is materialized.
                let mut restored_env = saved_default_env;
                for (key, value) in self.env.iter() {
                    if restored_env.contains_key_sym(*key)
                        && role_binding_symbols
                            .as_ref()
                            .is_none_or(|symbols| !symbols.contains(key))
                    {
                        restored_env.insert_sym(*key, value.clone());
                    }
                }
                self.env = restored_env;
                // Build the instance BEFORE the BUILD/TWEAK phases and thread its
                // shared attribute cell through them (raku semantics: `self`
                // inside BUILD/TWEAK IS the constructed object). The MRO walk,
                // submethod visibility, 6.c/6.e role-submethod rules, and the
                // fail-in-BUILD -> Failure contract all live in the shared
                // `run_build_phase` / `run_tweak_phase` (formerly duplicated
                // inline here).
                inv_cell.commit_attrs(attrs);
                // The REPR allocates before BUILD/TWEAK run, as rakudo's
                // `CREATE` does: an `is repr('CStruct')` `self` there already
                // has its native body, so a native call can take it (#20178).
                self.install_cstruct_storage(&inv);
                self.push_build_write_frame(&inv);
                self.stage_ancestor_attr_defaults(
                    class_key,
                    *class_name,
                    &inv,
                    &deferred_defaults,
                );
                let build_result = if ctor_plan.new_skips_phases {
                    Ok(Ok(()))
                } else {
                    self.run_build_phase(*class_name, &inv, &args)
                };
                let build_writes = self.types.pop_build_write_frame();
                match build_result? {
                    Ok(()) => {}
                    Err(failure) => return Ok(failure),
                }
                // Now that BUILD has had its say, apply the initializers it left
                // untouched (raku's order; see runtime/attr_build_defaults.rs).
                if !deferred_defaults.is_empty() {
                    self.apply_post_build_attr_defaults(
                        class_key,
                        *class_name,
                        &inv,
                        &deferred_defaults,
                        &build_writes,
                        None,
                    )?;
                }
                // Check required attributes after all BUILDs have run
                if has_build_phase {
                    let attrs = inv_cell.to_map();
                    for attr in &class_attrs_info {
                        let attr_name = &attr.name;
                        if let Some(reason) = &attr.is_required {
                            let key = super::attribute_storage_key(
                                &class_attrs_info,
                                attr_name,
                                attr.sigil,
                            );
                            if self.types.required_attr_unset_after_build(class_key, &attrs, attr_name, key, &build_writes) {
                                let attr_full_name = format!("{}!{}", attr.sigil, attr_name);
                                return Err(RuntimeError::attribute_required(
                                    &attr_full_name,
                                    reason.as_deref(),
                                ));
                            }
                        }
                    }
                    self.enforce_attribute_where_constraints(class_key, &class_attrs_info, &attrs)?;
                    self.enforce_attribute_smiley_constraints(class_key, &attrs, None)?;
                }
                // A class or role-composed TWEAK anywhere in the MRO, from the
                // class shape (see `has_build_phase`).
                if ctor_plan.has_tweak && !ctor_plan.new_skips_phases {
                    // `fail` inside TWEAK yields a Failure `.new` returns.
                    if let Err(failure) = self.run_tweak_phase(*class_name, &inv, &args)? {
                        return Ok(failure);
                    }
                    // Re-check `where` after the TWEAK phase (formerly checked
                    // after each TWEAK step; a violation surfaces identically —
                    // rakudo enforces `where` at assignment time, so the
                    // phase-granular check remains an approximation either way).
                    self.enforce_attribute_where_constraints(
                        class_key,
                        &class_attrs_info,
                        &inv_cell.to_map(),
                    )?;
                }
                let mut attrs = inv_cell.to_map();
                // Initialize per-class private attributes: when a parent and child
                // both declare an attribute with the same name, each class gets its
                // own copy stored under a qualified key ("ClassName\0attrName").
                // Methods access $!attr via the qualified key for their owner class.
                {
                    let per_class_attrs = self.per_class_attrs_shared(class_key);
                    // Named-arg keys explicitly passed to the constructor. In Raku
                    // each class's BUILD binds its own same-named attribute from the
                    // named args (a provided named arg wins over the class's own
                    // default), so EVERY declaring class's private copy gets that
                    // value — not just the most-derived one. The most-derived value
                    // already lives in the bare key, so reuse it.
                    let provided_keys: std::collections::HashSet<String> = args
                        .iter()
                        .filter_map(|a| match a.view() {
                            ValueView::Pair(k, _) => Some(k.clone()),
                            _ => None,
                        })
                        .collect();
                    // The most-derived declaration's copy *is* the bare entry
                    // the public accessor reads: a second one would go stale
                    // when a method writes `$!attr`. A declaration of another
                    // sigil under the same name keeps its own key, and so does
                    // a mixin type's, which is looked up level by level.
                    let bare_is_own = |index: usize, class: &str, name: &str, sigil: char| {
                        !class.contains("+{")
                            && per_class_attrs.iter().enumerate().all(|(i, (_, other))| {
                                other.name != name || (other.sigil == sigil && i >= index)
                            })
                    };
                    for (index, (declaring_class, attr)) in
                        per_class_attrs.iter().cloned().enumerate()
                    {
                        let ClassAttributeDef {
                            name: attr_name,
                            default,
                            captured_env,
                            captured_unit,
                            role_param_bindings,
                            declaring_package,
                            sigil,
                            ..
                        } = attr;
                        let qualified_key = format!("{}\0{}", declaring_class, attr_name);
                        if attrs.contains_key(&qualified_key)
                            || (attrs.contains_key(&attr_name)
                                && bare_is_own(index, &declaring_class, &attr_name, sigil))
                        {
                            continue;
                        }
                        // Constructor named arg provided → initialize this class's
                        // copy from it (per-class BUILD), regardless of which class
                        // in the hierarchy declared it.
                        if provided_keys.contains(&attr_name)
                            && let Some(val) = attrs.get(&attr_name)
                        {
                            attrs.insert(qualified_key, val.clone());
                            continue;
                        }
                        // Use the unqualified value if it was provided via constructor args
                        // and this is the most-derived class declaring this attribute
                        if declaring_class == class_key
                            && let Some(val) = attrs.get(&attr_name)
                        {
                            attrs.insert(qualified_key, val.clone());
                            continue;
                        }
                        // Evaluate the default expression for this class's attribute
                        let val = if let Some(lit_val) = default
                            .as_ref()
                            .and_then(|a| a.literal())
                            .filter(|value| super::literal_needs_no_type_check(sigil, value))
                        {
                            // Fast path: simple literal defaults
                            self.attr_initial_value(&declaring_class, &attr_name, sigil, lit_val.into_owned())?
                        } else if let Some(arg) = default {
                            // `self` is the constructed object itself, holding
                            // the attributes settled so far.
                            inv_cell.commit_attrs(attrs.clone());
                            let fixtures_mark = self.begin_scoped_invocant(inv.clone());
                            let shadowed =
                                self.install_attribute_role_arguments(role_param_bindings.as_ref());
                            let result = self.eval_decl_trait_arg_with_captured_context(
                                &arg,
                                captured_env.as_ref(),
                                captured_unit.or_else(|| {
                                    declaring_package
                                        .and_then(|p| {
                                            self.module
                                                .world
                                                .class_declaring_units
                                                .read()
                                                .get(p.as_str())
                                                .copied()
                                        })
                                }),
                            );
                            for (key, old) in shadowed.into_iter().rev() {
                                match old {
                                    Some(old) => self.env.insert_sym(key, old),
                                    None => self.env.remove_sym(key),
                                };
                            }
                            self.end_scoped_fixtures(fixtures_mark);
                            match result {
                                Ok(v) => self.attr_initial_value(&declaring_class, &attr_name, sigil, v)?,
                                Err(_) => Value::NIL,
                            }
                        } else {
                            // Check for `is Type` trait on this attribute
                            let is_type_val = self
                                .types.registry()
                                .class_attribute_is_types
                                .get(&(declaring_class.clone(), attr_name.clone()))
                                .cloned();
                            if let Some(type_name) = is_type_val {
                                // `is Array[T]`: build the empty array with type
                                // metadata directly (a Package built from the string
                                // name loses its type parameter on `.new`).
                                if let Some(inner) = type_name
                                    .strip_prefix("Array[")
                                    .or_else(|| type_name.strip_prefix("array["))
                                    .and_then(|s| s.strip_suffix(']'))
                                {
                                    let mut arr = Value::real_array(Vec::new());
                                    arr = self.tag_container_metadata(
                                        arr,
                                        super::ContainerTypeInfo {
                                            value_type: inner.trim().to_string(),
                                            key_type: None,
                                            declared_type: Some(type_name.clone()),
                                        },
                                    );
                                    arr
                                } else {
                                    let type_obj =
                                        Value::package(crate::symbol::Symbol::intern(&type_name));
                                    self.call_method_with_values(type_obj, "new", vec![])
                                        .unwrap_or_else(|_| match sigil {
                                            '@' => Value::real_array(Vec::new()),
                                            '%' => Value::hash(ValueMap::default()),
                                            _ => Value::NIL,
                                        })
                                }
                            } else {
                                match sigil {
                                    '@' => Value::real_array(Vec::new()),
                                    '%' => Value::hash(ValueMap::default()),
                                    // An untyped attribute starts as `Any`;
                                    // a typed one takes its type object below.
                                    _ if self.types.registry().classes.get(&declaring_class).is_some_and(
                                        |class| !class.attribute_types.contains_key(&attr_name),
                                    ) =>
                                    {
                                        Value::package(crate::sym!("Any"))
                                    }
                                    _ => Value::NIL,
                                }
                            }
                        };
                        attrs.insert(qualified_key, Self::itemize_attr_store_value(sigil, val));
                    }
                }
                // If the class inherits from Array or List, add backing storage
                if self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|n| *n == crate::sym!("Array") || *n == crate::sym!("List"))
                    && !attrs.contains_key(crate::symbol::wk::array_storage())
                {
                    let storage = self.positional_subclass_storage(class_key, Vec::new())?;
                    attrs.insert("__mutsu_array_storage".to_string(), storage);
                }
                // If the class inherits from Hash or Map, add backing storage
                // populated from constructor args that do not name a declared
                // attribute (mirrors the Array/List block above). Positional
                // args are Hash.new-style alternating key/value entries; when
                // positional args are present, call-site named Pairs are not
                // part of the slurpy hash data.
                // Raku's `Hash.new(a => 1, b => 2)` populates the hash's own
                // key/value storage, not generic "attributes" — but the named-arg
                // loop above (shared with every other class, including the
                // attribute-bag classes like `X::AdHoc`) already stored every
                // such Pair as a generic attribute since Bar/`class Bar is Hash {}`
                // declares no attributes of its own, so those bogus entries are
                // removed here in favor of real storage.
                if self
                    .types.class_mro(class_key)
                    .iter()
                    .any(|n| *n == crate::sym!("Hash") || *n == crate::sym!("Map"))
                    && !attrs.contains_key(crate::symbol::wk::hash_storage())
                {
                    let has_positional = args.iter().any(|a| !a.is_string_pair_value());
                    let hash_args: Vec<Value> = args
                        .iter()
                        .filter(|a| match a.view() {
                            ValueView::Pair(..) => !has_positional,
                            _ => true,
                        })
                        .cloned()
                        .collect();
                    // `Hash.new(*%)` stores every pair as an entry and never
                    // initializes an attribute from it, even one the subclass
                    // declares (#13182).
                    for pair in &hash_args {
                        let ValueView::Pair(k, _) = pair.view() else {
                            continue;
                        };
                        // A declared attribute keeps its uninitialized seed
                        // (no default runs: `Hash.new` does not `bless`).
                        if let Some(attr) = class_attrs_info.iter().find(|a| a.name == k.as_str()) {
                            let key =
                                super::attribute_storage_key(&class_attrs_info, &attr.name, attr.sigil);
                            let seed = self.seed_attr_value(
                                class_key,
                                &attr.name,
                                attr.sigil,
                                &attr_type_constraints,
                            );
                            attrs.insert_seed(key, seed);
                        } else {
                            attrs.remove(k.as_str());
                        }
                    }
                    let storage = self.associative_subclass_storage(class_key, hash_args)?;
                    attrs.insert("__mutsu_hash_storage".to_string(), storage);
                }
                // Tag typed `@`/`%` attributes (`has Int @.nums`) with
                // element-type metadata and type-check their elements (the
                // variable path `my Int @a` does the same). The element type
                // lives in `attribute_types`; `is Type` containers carry their
                // own metadata and are skipped. Done here against the final
                // `attrs` so the Arc-pointer-keyed metadata survives into the
                // instance (a clone shares the same backing Arc).
                for attr in &class_attrs_info {
                    let (attr_name, sigil) = (&attr.name, attr.sigil);
                    if !matches!(sigil, '@' | '%') {
                        continue;
                    }
                    let Some(elem_type) = super::attribute_type_constraint(
                        &class_attrs_info,
                        attr,
                        &attr_type_constraints,
                    ) else {
                        continue;
                    };
                    // Plain class element types (`has Int @.nums`) and native
                    // ones (`has int @.x = 1, 2` is an `array[int]`, #21394;
                    // the uninitialized seed is tagged where it is built).
                    // A coercion type converts the elements (#23338).
                    // Parametric elements keep their pre-existing
                    // construction. A lowercase user `subset` (`has ne @.r`)
                    // is a plain predicate check, like an uppercase class
                    // element.
                    if !crate::runtime::methods_object::is_simple_native_ctor_constraint(&elem_type)
                        && !self.types.converts_contents(
                            &elem_type, sigil,
                        )
                        && !self.types.constraint_is_user_subset(&elem_type)
                        && self.types.coercion_of(&elem_type).is_none()
                        && !(sigil == '@'
                            && crate::runtime::native_types::is_native_array_element_type(
                                &elem_type,
                            ))
                    {
                        continue;
                    }
                    if self
                        .types.registry()
                        .class_attribute_is_types
                        .contains_key(&(class_key.to_string(), attr_name.clone()))
                    {
                        continue;
                    }
                    let storage_key =
                        super::attribute_storage_key(&class_attrs_info, attr_name, sigil);
                    if let Some(val) = attrs.get(storage_key).cloned() {
                        // The smiley is recorded apart from the type
                        // (`attribute_smileys`); `has Str:D @.e` is an
                        // `Array[Str:D]`, as `my Str:D @e` is.
                        let elem_type =
                            self.attribute_reported_constraint(class_key, attr_name, &elem_type);
                        let tagged =
                            self.finalize_typed_container_attr(
                                Some(crate::symbol::Symbol::intern(class_key)),
                                attr_name,
                                sigil,
                                &elem_type,
                                val,
                            )?;
                        attrs.insert(storage_key, tagged);
                    }
                }
                // Apply `has $.x does Role` attribute traits (shared with the
                // native default constructor).
                self.types.apply_attribute_does_role_mixins(class_key, &mut attrs);
                // Commit the post-phase attribute surgery (per-class qualified
                // keys, Array backing storage, container tagging, mixins) into
                // the live cell and return the SAME instance BUILD/TWEAK saw.
                inv_cell.commit_attrs(attrs);
                let mut instance = inv;
                if let Some(type_args) = type_args.as_ref() {
                    if self.types.class_mro(class_key).iter().any(|n| *n == crate::sym!("Array")) {
                        let value_type = type_args
                            .first()
                            .cloned()
                            .unwrap_or_else(|| "Any".to_string());
                        instance = self.tag_container_metadata(
                            instance,
                            crate::runtime::ContainerTypeInfo {
                                value_type,
                                key_type: None,
                                declared_type: Some(class_name.resolve()),
                            },
                        );
                    } else if self.types.class_mro(class_key).iter().any(|n| *n == crate::sym!("Hash")) {
                        let value_type = type_args
                            .first()
                            .cloned()
                            .unwrap_or_else(|| "Any".to_string());
                        let key_type = type_args.get(1).cloned();
                        instance = self.tag_container_metadata(
                            instance,
                            crate::runtime::ContainerTypeInfo {
                                value_type,
                                key_type,
                                declared_type: Some(class_name.resolve()),
                            },
                        );
                    }
                }
                // A user BUILDALL/POPULATE (typically installed through a
                // custom HOW's `add_method` — OO::Monitors seeds the monitor
                // lock there) runs after the native build; its `callsame`
                // resolves to the already-built instance as the base
                // candidate (`native_mu_base`).
                // TODO: Rakudo's BUILDALL *replaces* the build plan (a user
                // BUILDALL that never calls back skips attribute
                // initialization entirely); running it post-build is an
                // additive approximation.
                self.run_user_buildall_hook(crate::symbol::Symbol::intern(class_key), &instance, &args)?;
                return Ok(instance);
            }
        }
        // Fallback .new on basic types
        match target.view() {
            ValueView::Package(name) if name == crate::sym!("CallFrame") => {
                // CallFrame.new(depth) — equivalent to callframe(depth)
                let depth = args
                    .first()
                    .and_then(|v| match v.view() {
                        ValueView::Int(i) => Some(i as usize),
                        ValueView::Num(f) => Some(f as usize),
                        _ => None,
                    })
                    .unwrap_or(0);
                self.builtin_callframe(&args, depth)
            }
            ValueView::Package(name) => {
                // RakuAST construction (Phase 4): `RakuAST::IntLiteral.new(42)`.
                let resolved = name.resolve();
                if resolved.starts_with("RakuAST::")
                    && let Some(node) = crate::rakuast_model::construct::construct(&crate::scope::NameScope::default(), &resolved, "new", &args)?
                {
                    return Ok(node.to_value());
                }
                // Built-in type objects: .new creates a default defined instance
                match resolved.as_str() {
                    "Bool" => Ok(Value::FALSE),
                    "Attribute" => {
                        // Attribute.new(:name<...>, :type(Int), :package<Foo>)
                        let attrs: HashMap<String, Value> =
                            attribute_facts_from_args(&args).collect();
                        Ok(Value::make_instance(crate::sym!("Attribute"), attrs))
                    }
                    "Semaphore" => {
                        let permits = args
                            .first()
                            .map(|v| match v.view() {
                                ValueView::Int(i) => i,
                                ValueView::Num(f) => f as i64,
                                _ => v.to_string_value().parse::<i64>().unwrap_or(1),
                            })
                            .unwrap_or(1)
                            .max(0);
                        let mut attrs = HashMap::new();
                        attrs.insert("permits".to_string(), Value::int(permits));
                        attrs.insert(
                            "semaphore-id".to_string(),
                            Value::int(super::native_methods::next_semaphore_id(permits) as i64),
                        );
                        Ok(Value::make_instance(name, attrs))
                    }
                    // `Metamodel::ClassHOW.new` is a HOW instance (RedFactory:
                    // `Metamodel::ClassHOW.new.new_type: :name(..)`); the
                    // metamethods resolve on it as on the type object.
                    // Cost: O(1).
                    n if n.starts_with("Metamodel::") && n.ends_with("HOW") =>
                    {
                        Ok(Value::make_instance(name, HashMap::new()))
                    }
                    // `CX::Warn.new(message => "x")`, a hand-built control
                    // exception: its named arguments are its attributes.
                    n if n.starts_with("CX::") && super::exception_control::is_control_class(n) =>
                    {
                        let mut attrs = HashMap::new();
                        for arg in &args {
                            if let ValueView::Pair(key, value) = arg.view() {
                                attrs.insert(key.to_string(), value.clone());
                            }
                        }
                        Ok(Value::make_instance(name, attrs))
                    }
                    _ => {
                        // A qualified type nobody ever declared (`Foo::Bar.new`
                        // where `Foo` was never a class/role/module/package)
                        // auto-vivifies as a bare `Package` value at the term
                        // resolution site rather than failing there, so this
                        // `.new` dispatch is the first place that can tell it
                        // apart from a genuinely unknown *method* on a real
                        // type -- raku reports the former as a missing global
                        // symbol, not a missing method (#9795).
                        // A pun another thread composed (`Conc::Maybe[Any]`
                        // reached through a type cached in a shared Map) is
                        // composed here from its published recipe first.
                        if self.adopt_published_mixin(name.as_str()) {
                            return self.dispatch_new(target.clone(), args);
                        }
                        if let Some(pkg_prefix) = crate::qualified::package_parent(name)
                            && !self.types.is_known_package(pkg_prefix.as_str())
                        {
                            let short = crate::qualified::unqualified_part(name);
                            return Err(
                                self.types.no_such_qualified_symbol(pkg_prefix.as_str(), short.as_str())
                            );
                        }
                        // An abstract built-in (`Cool`, `Numeric`, `Real`,
                        // `Stringy`, `Callable`, ...) with no native
                        // constructor: `Mu.new` builds a defined, attribute-less
                        // instance of it, as it does for `Any` (rakudo:
                        // `Cool.new.defined` is True, `.raku` is `Cool.new`).
                        // A subset, `UInt` among them, cannot be instantiated.
                        // Rakudo also refuses `Code` and its subclasses
                        // (`Sub`, `Block`, `Method`, `Regex`, ...), `Junction`
                        // and `Failure`: they have no useful empty instance.
                        if resolved == "UInt" || self.types.is_subset_type_name(&resolved) {
                            // `Mu.new` is found first, and refuses a positional.
                            let base = self.types.resolve_subset_base_type(&resolved);
                            let default_new = matches!(base.as_str(), "Any" | "Mu")
                                || (self.types.has_class(&base)
                                    && !crate::core_type_names::contains(&base)
                                    && !self.types.class_declares_user_new(&base));
                            if default_new && args.iter().any(|arg| !arg.is_string_pair_value()) {
                                return Err(constructor_positional_error(
                                    &crate::value::user_facing_type_name(&resolved),
                                ));
                            }
                            return Err(RuntimeError::constrained_type_instantiation(
                                &crate::value::user_facing_type_name(&resolved),
                            ));
                        }
                        let mro = crate::builtin_types::catalog::builtin_type_mro_syms(&resolved);
                        let refused = resolved == "Junction"
                            || resolved == "Failure"
                            || mro.as_ref().is_some_and(|m| m.iter().any(|c| *c == crate::sym!("Code")));
                        if !refused
                            && (mro.is_some()
                                || crate::runtime::types::is_builtin_role_name(&resolved))
                        {
                            return Ok(Value::make_instance(name, HashMap::new()));
                        }
                        Err(crate::runtime::did_you_mean::method_not_found(
                            "new", &resolved,
                        ))
                    }
                }
            }
            ValueView::Str(_) => Ok(Value::str(String::new())),
            ValueView::Int(_) => Ok(Value::int(0)),
            ValueView::Num(_) => Ok(Value::num(0.0)),
            ValueView::Bool(_) => Ok(Value::FALSE),
            ValueView::Nil => Ok(Value::NIL),
            // `.new` is inherited from `Mu`, so calling it on a concrete
            // QuantHash VALUE (e.g. `$set .= new` where `$set` already holds
            // a populated `SetHash`, not its type object) must build a fresh
            // instance of the SAME declared type, exactly like calling it on
            // the type object does. Falls back to the mutable/immutable base
            // name when the value carries no `declared_type` (e.g. a plain
            // `SetHash.new.SetHash` round-trip stripped it).
            ValueView::Set(data, mutable) => {
                let type_name = data
                    .declared_type
                    .clone()
                    .unwrap_or_else(|| if mutable { "SetHash" } else { "Set" }.to_string());
                self.try_native_quanthash_construct_for_package(Symbol::intern(&type_name), &args)
                    .unwrap_or_else(|| {
                        Err(crate::runtime::did_you_mean::method_not_found(
                            "new", &type_name,
                        ))
                    })
            }
            ValueView::Bag(data, mutable) => {
                let type_name = data
                    .declared_type
                    .clone()
                    .unwrap_or_else(|| if mutable { "BagHash" } else { "Bag" }.to_string());
                self.try_native_quanthash_construct_for_package(Symbol::intern(&type_name), &args)
                    .unwrap_or_else(|| {
                        Err(crate::runtime::did_you_mean::method_not_found(
                            "new", &type_name,
                        ))
                    })
            }
            ValueView::Mix(data, mutable) => {
                let type_name = data
                    .declared_type
                    .clone()
                    .unwrap_or_else(|| if mutable { "MixHash" } else { "Mix" }.to_string());
                self.try_native_quanthash_construct_for_package(Symbol::intern(&type_name), &args)
                    .unwrap_or_else(|| {
                        Err(crate::runtime::did_you_mean::method_not_found(
                            "new", &type_name,
                        ))
                    })
            }
            _ => Err(super::methods_signature_errors::method_not_found_for_value(
                "new", &target,
            )),
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Tag a freshly constructed punned-role instance with the mixin markers the
    /// rest of the runtime keys off: `__mutsu_role__<role>` (this instance does
    /// the role) and one `__mutsu_attr__<name>` per attribute, plus the role's
    /// language revision. The markers are seeds — the instance's own attribute
    /// cell stays the store of record, and the accessor / "is this a role mixin"
    /// paths refresh from it — so they are taken after construction, with
    /// whatever BUILD and TWEAK left behind.
    ///
    /// A value that is not an instance of the punned role (a `Failure` from a
    /// failing TWEAK, say) is passed through untouched. `extra` carries the
    /// markers only a *parameterised* pun needs (the type arguments, the matched
    /// candidate's role id and its bound parameters).
    pub(super) fn mark_punned_role_instance(
        &mut self,
        role: Symbol,
        value: Value,
        extra: ValueMap,
    ) -> Value {
        let role_name = role.resolve();
        let attrs: Vec<(String, Value)> = match value.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name.as_str() == role_name => attributes
                .as_map()
                .iter()
                .map(|(name, attr)| (name.resolve(), attr.clone()))
                .collect(),
            _ => return value,
        };
        let mut mixins = extra;
        mixins.insert(MetaNs::Role.owned_key_for_str(&role_name), Value::TRUE);
        // A parameterised pun's `extra` already carries the matched
        // candidate's own role id (its `role_def.role_id`, which may differ
        // from the bare `registry().roles` entry below when several
        // candidates share a name) — only fill it in here for the bare,
        // non-parametric pun path, so `R.new.WHAT` keys to the same
        // composition-cache entry `R.^pun` does
        // (`Interpreter::punned_role_type_object`,
        // `methods_mixin_what_cache.rs`).
        if let std::collections::hash_map::Entry::Vacant(e) =
            mixins.entry(MetaNs::RoleId.owned_key_for_str(&role_name))
        {
            let role_id = self
                .registry()
                .roles
                .get(&role_name)
                .map_or(0, |r| r.role_id);
            if role_id != 0 {
                e.insert(Value::int(role_id as i64));
            }
        }
        // See todo/tickets/mixin-role-order-not-tracked.md: stamp this
        // application's order so a later `does`/`but` chained onto the
        // resulting pun can resolve a method-name collision by later-wins,
        // not alphabetically.
        mixins.insert(
            MetaNs::RoleSeq.owned_key_for_str(&role_name),
            Value::int(crate::value::next_instance_id() as i64),
        );
        for (name, attr) in attrs {
            mixins.insert(MetaNs::Attr.owned_key_for_str(&name), attr);
        }
        // The language revision comes from the parameterless candidate (this is
        // bare role punning) so `^language-revision` reports the revision of the
        // module the role was declared in, not the last-registered candidate's.
        // A parameterised pun has already supplied its *matched* candidate's
        // revision through `extra`, which must win over that.
        if mixins.contains_key("__mutsu_language_revision") {
            return Value::mixin(value, mixins);
        }
        let bare_lang_ver = self
            .registry()
            .role_candidates
            .get(&role_name)
            .and_then(|candidates| {
                candidates
                    .iter()
                    .find(|c| c.type_params.is_empty())
                    .map(|c| c.language_version.clone())
            })
            .or_else(|| {
                self
                    .type_metadata
                    .get(&role_name)
                    .and_then(|m| m.get("language-revision"))
                    .map(|v| format!("6.{}", v.to_string_value()))
            });
        if let Some(ver) = bare_lang_ver {
            let revision: String = if let Some(letter) = ver.strip_prefix("6.") {
                letter.chars().next().unwrap_or('c').to_string()
            } else {
                "c".to_string()
            };
            mixins.insert(
                "__mutsu_language_revision".to_string(),
                Value::str(revision),
            );
        }
        Value::mixin(value, mixins)
    }

    /// The core distribution class (`Distribution::Path` or
    /// `Distribution::Hash`) the user class `class_key` (`cn_resolved` as
    /// written) inherits from, if any (#21914).
    // Cost: O(m), m = the class's MRO length.
    fn distribution_parent_class(&self, class_key: &str, cn_resolved: &str) -> Option<&'static str> {
        if matches!(cn_resolved, "Distribution::Path" | "Distribution::Hash") {
            return None;
        }
        self.class_mro(class_key).iter().find_map(|name| {
            if *name == crate::sym!("Distribution::Path") {
                Some("Distribution::Path")
            } else if *name == crate::sym!("Distribution::Hash") {
                Some("Distribution::Hash")
            } else {
                None
            }
        })
    }
}
