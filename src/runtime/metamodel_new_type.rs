//! `Metamodel::<X>HOW.new_type` — the native metamethod that mints a type
//! object, shared by the direct call on a builtin metaclass and by the
//! `callsame`/`nextsame` base candidate a user HOW subclass's override reaches.
//!
//! Split out of `metamodel.rs` only to keep that file under the 500-line limit.

use super::*;

/// Bit set in the decl-id suffix of a type `new_type` minted under a name an
/// earlier type already used: far above any id the declaration counter reaches.
const MINTED_TYPE_ID_BIT: u64 = 1u64 << 40;

/// Whether `name` is the storage identity of a type `Metamodel::*HOW.new_type`
/// minted under a name another type already held (`Foo\u{0}<id>`). It is a
/// different type from the earlier `Foo`, so a source-written `Foo` must not
/// match it through the demangled name (#14711).
// Cost: O(|name|).
pub(crate) fn is_minted_type_name(name: &str) -> bool {
    name.split_once('\u{0}')
        .and_then(|(_, id)| id.parse::<u64>().ok())
        .is_some_and(|id| id & MINTED_TYPE_ID_BIT != 0)
}

/// `Metamodel::DefiniteHOW.new_type(base_type => Int, definite => True)`: the
/// type `Int:D`, or `Int:U` for a false `definite`. The base type of a definite
/// type is that of the type it is made of.
// Cost: O(a), a = arguments.
fn definite_type(args: &[Value]) -> Value {
    let named = |key: &str| {
        args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(k, v) if k == key => Some(v.clone().into_deref()),
            ValueView::ValuePair(k, v) if k.to_string_value() == key => Some(v.clone().into_deref()),
            _ => None,
        })
    };
    let base = match named("base_type").as_ref().map(Value::view) {
        Some(ValueView::Package(name)) => name,
        _ => crate::sym!("Mu"),
    };
    let base = crate::type_smiley::strip_type_smiley(base.as_str());
    let smiley = if named("definite").is_some_and(|v| v.truthy()) { "D" } else { "U" };
    Value::package(Symbol::intern(&format!("{base}:{smiley}")))
}

impl Interpreter {
    /// A `new_type` override on a user subclass of `Metamodel::SubsetHOW` for
    /// a type a DECLARE mapping has just registered (Protocol's `protocol
    /// Writer { ... }`): the override's `callwith :$name, :refinee, :refinement`
    /// reaches the native base, which only returns the type object under
    /// registration. The refinement is what makes the declared name a subset,
    /// so register it under the DECLARE'd name, as `subset Name of Base where
    /// ...` does.
    // Cost: O(a + m), a = arguments, m = MRO length of the HOW class.
    pub(crate) fn declare_subset_refinement(
        &mut self,
        type_obj: &Value,
        how_class: &str,
        args: &[Value],
    ) {
        let ValueView::Package(declared) = type_obj.view() else {
            return;
        };
        let is_subset_how = how_class == "Metamodel::SubsetHOW"
            || self
                .types.class_mro(how_class)
                .iter()
                .any(|c| *c == crate::sym!("Metamodel::SubsetHOW"));
        if !is_subset_how {
            return;
        }
        let named = |key: &str| {
            args.iter().find_map(|a| match a.view() {
                ValueView::Pair(k, v) if k == key => Some(v.clone()),
                ValueView::ValuePair(k, v) if k.to_string_value() == key => Some(v.clone()),
                _ => None,
            })
        };
        let Some(refinement) = named("refinement")
            .map(Value::into_deref)
            .filter(|v| !v.is_nil())
        else {
            return;
        };
        let base = named("refinee")
            .map(Value::into_deref)
            .map(|v| match v.view() {
                ValueView::Package(sym) => sym.resolve().to_string(),
                _ => v.to_string_value(),
            })
            .unwrap_or_else(|| "Any".to_string());
        let name = declared.resolve().to_string();
        self.register_minted_subset(&name, &base, Some(refinement));
    }

    /// Register the subset a metaclass's `new_type` makes. Its name is the
    /// whole name, whatever package the `new_type` override that asked for it
    /// was written in, so it is registered from `GLOBAL`.
    // Cost: O(1) beyond the registration.
    fn register_minted_subset(&mut self, name: &str, base: &str, refinement: Option<Value>) {
        let package = self.current_package_sym();
        self.set_current_package_sym(crate::sym!("GLOBAL"));
        self.register_subset_decl(name, base, None, refinement.clone(), refinement, "", false, 0);
        self.set_current_package_sym(package);
    }

    /// The native `new_type` metamethod: mint a type object named by the
    /// `:name` argument, register an empty class definition for it (so `.new`
    /// and the rest of the class protocol work on it), and record which
    /// metaclass it came from.
    ///
    /// `how_class` is the class the call was dispatched on. For a builtin
    /// (`Metamodel::ParametricRoleHOW.new_type(...)`) the new type's `.HOW` is
    /// that builtin, so `Metamodel::ModuleHOW` yields a `ModuleHOW` and not the
    /// default `ClassHOW`. For a USER subclass of one (`class MyHOW is
    /// Metamodel::ClassHOW`, the shape Test::Async's `BundleHOW` and
    /// OO::Monitors' `MonitorHOW` both use), rakudo's new type carries an
    /// instance of that subclass as its `.HOW`, so one is built here and
    /// installed — and the builtin ancestor is recorded too, so behaviour that
    /// keys off the metaclass *kind* still sees a role/class/module HOW.
    // Cost: O(a + d), a = call arguments, d = metaclass MRO depth.
    pub(crate) fn metamodel_new_type(
        &mut self,
        how_class: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if how_class == "Metamodel::DefiniteHOW" {
            return Ok(definite_type(args));
        }
        // `Metamodel::CoercionHOW.new_type(Int, Str)` is `Int(Str)`.
        if how_class == "Metamodel::CoercionHOW"
            && let [target, source] = args
            && let ValueView::Package(name) = target.view()
            && let Some(coercion) = super::type_invocation::coercion_type_literal(
                &crate::value::user_facing_type_name(name.as_str()),
                source,
            )
        {
            return Ok(coercion);
        }
        let name = args
            .iter()
            .find_map(|a| match a.view() {
                ValueView::Pair(k, v) if k == "name" => Some(v.to_string_value()),
                ValueView::ValuePair(k, v) if k.to_string_value() == "name" => {
                    Some(v.to_string_value())
                }
                _ => None,
            })
            .unwrap_or_else(|| "Anon".to_string());
        // A second type minted under a name an earlier `new_type` used is a
        // different type that merely shares the name (Red builds a fresh
        // `Model.new_type(:name($self.^name))` while `$self` is still in use).
        // A type declared with a custom HOW (`model LPR { ... }`) registers its
        // HOW under its name before it is composed, so it is not yet in
        // `classes`/`composed_classes`; detect it through `class_how_values` too,
        // or a later `new_type(:name('LPR'))` would keep the bare name and share
        // the declared type's package-name stash (#17481, Red t/104).
        let already_composed = self.types.registry().composed_classes.contains(&name)
            || self.types.registry().classes.contains_key(&name)
            || self.types.registry().class_how_values.contains_key(&name);
        let name = if self.types.registry_mut().minted_type_names.insert(name.clone()) && !already_composed
        {
            name
        } else {
            // Digits only, like a lexical declaration id, and far above the ids
            // the declaration counter reaches, so the two never collide.
            let n = crate::value::next_instance_id() | MINTED_TYPE_ID_BIT;
            format!("{name}\u{0}{n}")
        };
        self.types.registry_mut().minted_types.insert(name.clone());
        // The builtin metamodel class this call ultimately goes through: the
        // receiver itself when it is one, else the first one on its MRO.
        let native_how = if how_class.starts_with("Metamodel::") {
            Some(how_class.to_string())
        } else {
            self.types.class_mro(how_class)
                .iter()
                .map(|c| c.to_string())
                .find(|c| crate::runtime::accessors_state::is_metamodel_class_name(c))
        };
        let native_short = native_how.as_deref().map(|native| {
            native.strip_prefix("Metamodel::").unwrap_or(native)
        });
        // A subset metaclass mints a SUBSET: `:refinee` is the base type and
        // `:refinement` the predicate, registered like a `subset ... of ...
        // where ...` declaration so `~~`, parameter binding and `.^refinee`
        // see it.
        if native_short == Some("SubsetHOW") {
            let named = |key: &str| {
                args.iter().find_map(|a| match a.view() {
                    ValueView::Pair(k, v) if k == key => Some(v.clone()),
                    ValueView::ValuePair(k, v) if k.to_string_value() == key => Some(v.clone()),
                    _ => None,
                })
            };
            // A base held in a variable (`:refinee($refinee)`) arrives in its
            // Scalar, like the predicate below.
            let base = named("refinee")
                .map(Value::into_deref)
                .map(|v| match v.view() {
                    ValueView::Package(sym) => sym.resolve().to_string(),
                    _ => v.to_string_value(),
                })
                .unwrap_or_else(|| "Any".to_string());
            // Any Callable: a block, or an object with its own `CALL-ME` (Kind's
            // `Refine`), which the subset check invokes like a block.
            // A predicate held in a variable (`:refinement($refinement)`) arrives in
            // its Scalar; the subset check calls the predicate itself.
            let refinement = named("refinement")
                .map(Value::into_deref)
                .filter(|v| !v.is_nil());
            self.register_minted_subset(&name, &base, refinement);
        }
        // A role metaclass mints a ROLE: its methods, added with `.^add_method`,
        // must reach whatever composes it (`.^mixin`, `does`, `but`), and
        // composition reads a role's `RoleDef`, not a class definition.
        if matches!(native_short, Some("ParametricRoleHOW" | "ConcreteRoleHOW")) {
            self.types.register_metamodel_role(&name);
        } else {
            // An EnumHOW-minted type carries the value list and compose state
            // its `.^add_enum_value` / `.^compose_values` build up.
            if native_short == Some("EnumHOW") {
                self.types.registry_mut()
                    .how_enums
                    .insert(name.clone(), Default::default());
            }
            if native_short != Some("SubsetHOW") && !self.types.registry().classes.contains_key(&name) {
                self.types.registry_mut()
                    .classes
                    .insert(name.clone(), Default::default());
            }
        }
        if let Some(short) = native_short {
            self.types.registry_mut()
                .declared_native_how
                .insert(name.clone(), format!("Metamodel::{short}"));
        }
        if !how_class.starts_with("Metamodel::") && self.types.registry().classes.contains_key(how_class)
        {
            let how_type = Value::package(Symbol::intern(how_class));
            let instance = self.call_method_with_values(how_type, "new", Vec::new())?;
            // Names the type the metaobject describes, so `$type.HOW does Role`
            // persists the mixin under it (see `eval_does_values`).
            if let ValueView::Instance { attributes, .. } = instance.view() {
                attributes.insert("__mutsu_how_target", Value::str(name.clone()));
            }
            self.types.note_user_find_method_how(how_class, &name, &instance);
            self.types.registry_mut()
                .class_how_values
                .insert(name.clone(), instance);
        }
        let minted = Value::package(Symbol::intern(&name));
        Ok(minted)
    }
}
