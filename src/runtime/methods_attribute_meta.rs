//! The `Attribute` metaobject's methods that need the interpreter: `set_build`,
//! `build`, `get_value` and `set_value` (ADR-11276 §9.121). The rows are in
//! `builtins/method_table/ctors_mop/attribute.rs`; each calls one method here.

use crate::value::ItemValueExt;
use super::*;
use crate::value::InstanceAttrs;

/// The attribute `key` of an `Attribute` metaobject, as a string; empty when
/// it is not set.
// Cost: O(1), one hash probe.
/// [`meta_str`] without copying the string: the stored value (a refcount
/// bump), read through [`meta_str_of`]. `get_value` / `set_value` run on every
/// attribute access a MOP-driven module makes (AttrX::Mooish), so their two
/// name reads per call were two `String` allocations.
// Cost: O(1), one hash probe.
fn meta_value(meta: &InstanceAttrs, key: &str) -> Value {
    meta.as_map().get(key).cloned().unwrap_or(Value::NIL)
}

/// The text of a [`meta_value`]: borrowed for a `Str`, as `meta_str` would
/// render anything else.
// Cost: O(1) for a `Str`; O(n) to render another value.
fn meta_str_of(value: &Value) -> std::borrow::Cow<'_, str> {
    match value.as_str() {
        Some(s) => std::borrow::Cow::Borrowed(s),
        None if value.is_nil() => std::borrow::Cow::Borrowed(""),
        None => std::borrow::Cow::Owned(value.to_string_value()),
    }
}

fn meta_str(meta: &InstanceAttrs, key: &str) -> String {
    meta.as_map()
        .get(key)
        .map(|v| v.to_string_value())
        .unwrap_or_default()
}

/// The `(owner, attribute name)` key `set_build` records an override under.
// Cost: O(1), three hash probes.
fn build_override_key(meta: &InstanceAttrs) -> (String, String) {
    let map = meta.as_map();
    let owner = map
        .get("__mutsu_attr_owner")
        .map(crate::value::attribute_class::attr_owner_key)
        .unwrap_or_default();
    let attr_name = map
        .get("__mutsu_attr_name")
        .or_else(|| map.get("name"))
        .map(|v| v.to_string_value())
        .unwrap_or_default();
    (owner, attr_name)
}

/// The instance-map key an `Attribute` meta object reads or writes. A private
/// declaration whose bare name collides with another sigil's declaration is
/// stored under `<sigil>name` (see `attribute_storage_key`); the public one
/// and every non-colliding attribute keep the bare name.
// Cost: O(n) for the name's length n, and a few hash probes of the instance's
// attribute map.
fn attribute_meta_storage_key(
    meta: &InstanceAttrs,
    obj_attrs: &InstanceAttrs,
    attr_name: &str,
) -> Symbol {
    // A class whose attribute a derived class declares again keeps its own copy
    // under its own name.
    let owner = meta_value(meta, "__mutsu_attr_owner");
    let own_key = Symbol::intern(&format!("{}\0{attr_name}", meta_str_of(&owner)));
    if obj_attrs.as_map().contains_key(own_key) {
        return own_key;
    }
    let is_public = meta.as_map().get(crate::sym!("is_public")).is_some_and(|v| v.truthy());
    let sigil = meta_str(meta, "sigil");
    if !is_public && matches!(sigil.as_str(), "@" | "%" | "&" | "$") {
        let sigil_key = Symbol::intern(&format!("{sigil}{attr_name}"));
        if obj_attrs.as_map().contains_key(sigil_key) {
            return sigil_key;
        }
    }
    Symbol::intern(attr_name)
}

impl Interpreter {
    /// `Attribute.set_build(&build)`: the callback that builds the attribute's
    /// value replaces its initializer.
    // Cost: O(1) amortized: one hash insert and a cache clear.
    pub(crate) fn attribute_meta_set_build(
        &mut self,
        target: &Value,
        meta: &InstanceAttrs,
        build: &Value,
    ) -> Result<Value, RuntimeError> {
        let (owner, attr_name) = build_override_key(meta);
        if owner.is_empty() || attr_name.is_empty() {
            return Err(RuntimeError::new(
                "Attribute.set_build missing owner or attribute name",
            ));
        }
        self.types.registry_mut()
            .attribute_build_overrides
            .insert((owner, attr_name), build.clone());
        // A build override disqualifies the class from the native
        // default constructor — drop any cached plan for it.
        self.caches.native_ctor_plan_cache.clear();
        self.caches.native_ctor_plan_builtin.clear();
        Ok(target.clone())
    }




    /// `Attribute.set_value($obj, $value)`: writes the attribute's value in
    /// `$obj`.
    // Cost: O(1), a few hash probes.
    pub(crate) fn attribute_meta_set_value(
        &mut self,
        meta: &InstanceAttrs,
        obj: &Value,
        new_val: &Value,
    ) -> Result<Value, RuntimeError> {
        let attr_name_value = meta_value(meta, "__mutsu_attr_name");
        let attr_name = meta_str_of(&attr_name_value);
        // Write through a Scalar container wrapper: the shared
        // attribute cell of the underlying instance is what the
        // object's methods read (a silent no-op here loses e.g.
        // OO::Monitors' lock installation).
        let obj = obj.clone().deref_container();
        // An attribute a mixed-in role declares lives in the
        // mixin's own role cell, not in the wrapped object.
        if let ValueView::Mixin(_, mixins) = obj.view() {
            let owner_value = meta_value(meta, "__mutsu_attr_owner");
            let owner = meta_str_of(&owner_value);
            let bare = attr_name.trim_start_matches(['$', '@', '%', '&', '!', '.']);
            if mixins.role_attribute(&owner, bare).is_some()
                && mixins.set_role_attribute(&owner, bare, new_val.clone())
            {
                return Ok(new_val.clone());
            }
        }
        let obj = match obj.view() {
            ValueView::Mixin(inner, _) => Value::clone(inner),
            _ => obj.clone(),
        };
        if let ValueView::Instance {
            attributes: obj_attrs,
            ..
        } = obj.view()
        {
            let key = attribute_meta_storage_key(meta, &obj_attrs, &attr_name);
            // `set_value` BINDS the value into the slot: a scalar attribute
            // given a container-less value holds exactly that value, so a later
            // `$!a = ...` dies "Cannot assign to an immutable value" (as after
            // `$!a := 5`); ValueClass's TWEAK freezes attributes this way.
            // A native attribute holds the bare value, wrapped to its width
            // (Binary::Structured binds a `uint8` 255 into an `int8` attribute
            // and reads -1): it has no container, so it takes a copy and stays
            // assignable.
            let native = match meta.as_map().get(crate::sym!("type")).map(Value::view) {
                Some(ValueView::Package(ty)) => {
                    let held = new_val.hash_entry_read();
                    self.types.native_store_value(ty.as_str(), &held).transpose()?
                }
                _ => None,
            };
            let is_native = native.is_some();
            let bound = if let Some(native) = native {
                native
            } else if new_val.is_hash_entry_ref_value() {
                // An element that does not exist yet: the first store creates it.
                Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                    new_val.clone(),
                )))
            } else if meta_str_of(&meta_value(meta, "sigil")) == "$" {
                Self::readonly_value_binding(new_val.clone(), crate::ast::ReadonlyKind::Immutable)
            } else {
                new_val.clone()
            };
            // As after `$!a := ...`: a store through the accessor asks whether
            // the attribute has a container.
            if !is_native && meta_str_of(&meta_value(meta, "sigil")) == "$" {
                let bare = attr_name.trim_start_matches(['$', '!', '.']);
                let marker = crate::meta_ns::MetaNs::BoundAttr.key_for_str(bare);
                if new_val.is_container_ref()
                    || new_val.is_proxy_value()
                    || new_val.is_hash_entry_ref_value()
                {
                    crate::vm::vm_attr_bound_cell::note_attr_bound_to_container();
                    obj_attrs.with_map_mut(|map| map.remove(marker));
                }
            }
            let stored = obj_attrs.set_attribute_value(key, bound);
            // A `Parameter`'s `$!flags` word is what it binds by, and its
            // `optional` property is the word's `SIG_ELEM_IS_OPTIONAL` bit: a
            // trait that sets the bit through the MOP (Deps' `is injected`)
            // makes it optional for every reader, mixed-in roles included
            // (#20089).
            if key == crate::sym!("flags")
                && let ValueView::Instance { class_name, .. } = obj.view()
                && class_name == crate::sym!("Parameter")
                && let ValueView::Int(bits) = new_val.deref_container().view()
            {
                let optional = bits & crate::value::sig_elem_flags::IS_OPTIONAL != 0;
                obj_attrs.set_attribute_value(crate::sym!("optional"), Value::truth(optional));
            }
            // An `is repr('CStruct')` object that owns a native body keeps the
            // field in C memory too (ADR-11209).
            self.cstruct_store_through(&obj_attrs, key, new_val);
            return Ok(stored);
        }
        Ok(Value::NIL)
    }
}

impl crate::runtime::type_state::TypeState {
    /// The MOP `Attribute.set_build` closure registered for the attribute
    /// `attr_name` of `class_key`, if any: what `.new` and `.bless` run in
    /// place of the attribute's initializer.
    // Cost: O(1), one hash probe.
    pub(crate) fn attribute_build_override(&self, class_key: &str, attr_name: &str) -> Option<Value> {
        self.registry()
            .attribute_build_overrides
            .get(&(class_key.to_string(), attr_name.to_string()))
            .cloned()
    }

    /// `Attribute.build`: what builds the attribute's value (`set_build`
    /// replaces it); the type object `Mu` when it has no initializer.
    // Cost: O(1), a few hash probes.
    pub(crate) fn attribute_meta_build(&self, meta: &InstanceAttrs) -> Value {
        if let Some(over) = self
            .registry()
            .attribute_build_overrides
            .get(&build_override_key(meta))
        {
            return over.clone();
        }
        if let Some(build_val) = meta.as_map().get(crate::sym!("build")) {
            return build_val.clone();
        }
        if meta
            .as_map()
            .get(crate::sym!("__mutsu_has_build"))
            .is_some_and(|v| v.truthy())
        {
            return Value::TRUE;
        }
        // No initializer: the type object `Mu` (rakudo).
        Value::package(crate::sym!("Mu"))
    }

    /// `Attribute.get_value($obj)`: the attribute's value in `$obj`, and
    /// whether this read made the slot a container.
    // Cost: O(1), a few hash probes.
    pub(crate) fn attribute_meta_get_value(
        &self,
        meta: &InstanceAttrs,
        obj: &Value,
    ) -> Result<(Value, bool), RuntimeError> {
        // The object may arrive wrapped in a Scalar container
        // (a `$`-bound alias of the instance); read through it.
        let obj = obj.clone().deref_container();
        let attr_name_value = meta_value(meta, "__mutsu_attr_name");
        let attr_name = meta_str_of(&attr_name_value);
        // An attribute a mixed-in role declares lives in the
        // mixin's own role cell, not in the wrapped object.
        if let ValueView::Mixin(_, mixins) = obj.view() {
            let owner_value = meta_value(meta, "__mutsu_attr_owner");
            let owner = meta_str_of(&owner_value);
            let bare = attr_name.trim_start_matches(['$', '@', '%', '&', '!', '.']);
            if let Some(v) = mixins.role_attribute(&owner, bare) {
                return Ok((v.deref_container(), false));
            }
        }
        // A `$obj but Role` mixin keeps the object's attributes
        // on the value it wraps.
        let obj = match obj.view() {
            ValueView::Mixin(inner, _) => Value::clone(inner),
            _ => obj.clone(),
        };
        // A RakuAST node keeps its attributes as the node's fields (Red reads a
        // capture's `$!colonpairs` this way).
        if let ValueView::RakuAst(node) = obj.view() {
            return Ok((crate::rakuast::attribute_value(node, &attr_name).to_value(), false));
        }
        if let ValueView::Instance {
            attributes: obj_attrs,
            ..
        } = obj.view()
        {
            let key = attribute_meta_storage_key(meta, &obj_attrs, &attr_name);
            // The read first: an ABSENT slot is recorded as a pending lazy
            // initializer (`set_attribute_value`'s race rule), and answers
            // `Nil` rather than a container the slot does not have yet.
            let value = obj_attrs.get_attribute_value(key);
            let held = obj_attrs.as_map().get(key).cloned();
            // A scalar attribute's value is its Scalar container (Rakudo's
            // `get_value` hands that out, so `nqp::iscont` holds and a store
            // through it is the attribute's own); a Proxy bound there, or a
            // list/hash slot, is already its own container.
            if !attr_name.starts_with(['@', '%', '&'])
                && let Some(held) = held
                && !matches!(
                    value.view(),
                    ValueView::Array(..)
                        | ValueView::Hash(_)
                        | ValueView::Mixin(..)
                        | ValueView::Proxy { .. }
                )
            {
                let new_cell = !held.is_container_ref();
                return Ok((obj_attrs.promote_attr_to_container(key), new_cell));
            }
            return Ok((value, false));
        }
        // An attribute has no value on a type object.
        if let ValueView::Package(name) = obj.view()
            && self.registry().classes.contains_key(name.as_str())
        {
            return Err(RuntimeError::attributes_of_type_object(name.as_str()));
        }
        Ok((Value::NIL, false))
    }
}
