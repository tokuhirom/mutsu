use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// Whether an instance of `class` may have attributes no declaration shows:
    /// a built-in class, or one that inherits from such a class.
    // Cost: O(d), d = MRO depth.
    fn may_hide_attributes(&mut self, class: Symbol) -> bool {
        let mro = self.types.class_mro(class.as_str());
        mro.iter().any(|ancestor| {
            !matches!(ancestor.as_str(), "Any" | "Mu")
                && !self
                    .types
                    .user_declared_classes
                    .contains(ancestor.as_str())
                && !self.types.has_role(ancestor.as_str())
        })
    }

    /// The native attribute-copying clone of an `Instance` value, with `:attr(v)`
    /// twiddle args applied. Shared between the direct `.clone` dispatch arm and
    /// the `callsame` base candidate of a user `clone` override
    /// (`native_mu_base`). `None` when the value is not an
    /// Instance.
    // Cost: O(a) in the instance's attribute count.
    pub(crate) fn native_instance_clone_value(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        // The declarations tell what a twiddle is assigned to, and whether an
        // empty container is shared.
        let class_attrs_info = self.class_attributes_shared(class_name.as_str());
        let mut attrs = attributes.to_clone_map(&|name| {
            class_attrs_info
                .iter()
                .any(|attr| attr.name == name && attr.default.is_some() && matches!(attr.sigil, '@' | '%'))
        });
        // The elements of an `is Array` / `is Hash` instance are the clone's own:
        // a container a `:=` or a `for` made of one stays with the original.
        for key in [crate::symbol::wk::array_storage(), crate::symbol::wk::hash_storage()] {
            if let Some(copy) = attrs.get(key.as_str()).and_then(storage_without_cells) {
                attrs.insert(key.resolve(), copy);
            }
        }
        let mut bound = crate::vm::vm_attr_bound_cell::cloned_bound_cells(&attributes);
        for (name, container) in &bound {
            attrs.insert(name.as_str(), container.clone());
        }
        if args.is_empty() {
            return Some(Ok(Value::make_instance(class_name, attrs)));
        }
        // A later declaration of a name is the one a twiddle goes by.
        let sigil_of = |name: &str| {
            let declared = class_attrs_info.iter().rev().find(|attr| attr.name == name);
            declared.map(|attr| attr.sigil)
        };
        // An attribute that several classes of the hierarchy declare is one of
        // each: a twiddle goes to every one that has an accessor.
        let redeclared = self.per_class_attrs_shared(class_name.as_str());
        let ancestors = self.types.class_mro(class_name.as_str());
        // What the program's own exception classes declare: that comes before
        // the accessors of the core class above them.
        let own_declared: Vec<(String, bool)> = if ancestors.iter().any(|class| class.as_str() == "Exception") {
            let registry = self.types.registry();
            ancestors
                .iter()
                .filter(|class| self.types.user_declared_classes.contains(class.as_str()))
                .filter_map(|class| registry.classes.get(class.as_str()))
                .flat_map(|class| &class.attributes)
                .map(|attr| (attr.name.to_string(), attr.is_public))
                .collect()
        } else {
            Vec::new()
        };
        let is_public = |name: &str| {
            let mut own = own_declared.iter().filter(|(own, _)| own == name).peekable();
            if own.peek().is_some() {
                return own.any(|(_, public)| *public);
            }
            // The accessors of rakudo's exception classes are not all what the
            // declarations here say: some are built-in rows (`X::AdHoc`'s
            // `payload`), some stand for a method (`X::TypeCheck`'s `got`).
            if let Some(accessor) = ancestors.iter().find_map(|class| {
                crate::runtime::builtin_exception_attrs::has_accessor(class.as_str(), name)
            }) {
                return accessor;
            }
            let mut declared = class_attrs_info
                .iter()
                .chain(redeclared.iter().map(|(_, attr)| attr));
            declared.any(|attr| attr.is_public && attr.name == name)
        };
        let cn = class_name.resolve();
        // rakudo's `Mu.clone` takes two paths. Without twiddles only Scalar
        // containers are cloned, so an `@`/`%` attribute stays the very same
        // Array/Hash in both objects. With twiddles EVERY attribute is
        // `nqp::clone`d: two Array/Hash objects over one element buffer, so a
        // `push` shows through (JSON::RPC's `self.clone(:is_batch)`) while a
        // whole assignment detaches (Data::Dump::Tree's `self.clone(|%opts)`
        // + `@!renderings = ()`, #19617). Both objects keep the shared
        // container and get their slot marked: the next STORE through either
        // one gives that slot a container of its own (`src/vm/vm_attr_detach.rs`).
        let twiddled = args.iter().any(|a| matches!(a.view(), ValueView::Pair(..)));
        if twiddled {
            for name in class_attrs_info.iter().map(|attr| &attr.name) {
                // A twiddled attribute gets the twiddle's value: nothing shared.
                let twiddled_here = args.iter().any(
                    |a| matches!(a.view(), ValueView::Pair(k, _) if k.as_str() == name.as_str()),
                );
                if matches!(sigil_of(name), Some('@' | '%'))
                    && !twiddled_here
                    && attrs.get(name.as_str()).is_some_and(|v| {
                        matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_))
                    })
                {
                    attrs.mark_detach_on_store(name.as_str());
                    attributes.peek(|orig| orig.mark_detach_on_store(name.as_str()));
                }
            }
        }
        for arg in args {
            if let ValueView::Pair(key, boxed) = arg.view()
                // A twiddle goes by the accessor: `has $!a is built` has none.
                && (is_public(key)
                    || sigil_of(key).is_none()
                        && self.types.is_attribute_buildable(&cn, key)
                        && (attrs.contains_key(key.as_str())
                            || self.may_hide_attributes(class_name)))
            {
                let sigil = sigil_of(key).unwrap_or('$');
                // The clone's copy of a container that the attribute is bound
                // to takes the twiddle by its own rules.
                if let Some(at) = bound.iter().position(|(name, _)| name.with_str(|name| name == key.as_str())) {
                    let (_, container) = bound.swap_remove(at);
                    if matches!(container.view(), ValueView::ContainerRef(cell) if cell.is_readonly()) {
                        return Some(Err(RuntimeError::assignment_ro_value(
                            container.deref_container(),
                        )));
                    }
                    let incoming = boxed.deref_container();
                    match self.store_into_bound_attr_cell(Some(container), &cn, key, &incoming) {
                        Ok(_) => continue,
                        Err(err) => return Some(Err(err)),
                    }
                }
                // A container the declaration names (`has @.b is buf8`) takes
                // the twiddle as it takes an assignment.
                if matches!(sigil, '@' | '%')
                    && let Some(type_name) = self.types.attribute_is_type_in_mro(&cn, key)
                {
                    let incoming = boxed.deref_container();
                    match self.coerce_value_to_is_type(&type_name, sigil, incoming, false) {
                        Ok(value) => attrs.insert(key.clone(), value),
                        Err(err) => return Some(Err(err)),
                    };
                    continue;
                }
                // Each class that declares the attribute assigns the twiddle
                // to its own, by its own type. The bare name is the accessor's:
                // that of the nearest class with a public one (#26014).
                let accessors: Vec<(String, char)> = redeclared
                    .iter()
                    .filter(|(_, attr)| attr.is_public && attr.name == *key)
                    .map(|(class, attr)| (class.clone(), attr.sigil))
                    .collect();
                for (class, sigil) in &accessors {
                    let own = format!("{class}\0{key}");
                    if let Some(held) = attrs.get(&own).cloned() {
                        match self.twiddled_attr_value(class, key, *sigil, Some(&held), boxed) {
                            Ok(value) => attrs.insert(own, value),
                            Err(err) => return Some(Err(err)),
                        };
                    }
                }
                let (owner, sigil) = accessors
                    .first()
                    .map_or((&*cn, sigil), |(class, sigil)| (class.as_str(), *sigil));
                let held = attrs.get(key.as_str()).cloned();
                match self.twiddled_attr_value(owner, key, sigil, held.as_ref(), boxed) {
                    Ok(value) => attrs.insert(key.clone(), value),
                    Err(err) => return Some(Err(err)),
                };
            }
        }
        Some(Ok(Value::make_instance(class_name, attrs)))
    }

    /// What the attribute `key` of `class` holds after the twiddle `value` of a
    /// `clone`; `held` is what it holds before.
    // Cost: O(1) for a scalar besides its type check; O(e), e = elements, for
    // an array or a hash.
    fn twiddled_attr_value(
        &mut self,
        class: &str,
        key: &str,
        sigil: char,
        held: Option<&Value>,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        // A twiddle is an assignment to the attribute: a typed one
        // refuses a value of the wrong type (`X::TypeCheck::Assignment`).
        //
        // rakudo checks against the descriptor of the container already
        // in the slot. A slot holding a value that does NOT satisfy the
        // declared type got it through `Attribute.set_value`, which
        // binds without checking (a MOP-built attribute, RedFactory's
        // `Type.^add_attribute: Attribute.new(:type(Str), ...)` holding
        // a Block), so its container carries no such constraint and the
        // twiddle is not checked either.
        let incoming = value.deref_container();
        let untyped = sigil == '$' && !self.attr_store_has_constraint(class, key);
        let checked = if untyped {
            incoming
        } else {
            match self.check_attr_store_type(class, key, sigil, incoming.clone()) {
                Ok(value) => value,
                Err(err) => {
                    let slot_is_unchecked = sigil == '$'
                        && held.is_some_and(|existing| {
                            !existing.is_nil()
                                && self
                                    .check_attr_store_type(class, key, sigil, existing.deref_container())
                                    .is_err()
                        });
                    if !slot_is_unchecked {
                        return Err(err);
                    }
                    incoming
                }
            }
        };
        // `clone` binds an `@` attribute to an itemized Array as it is
        // (`.clone(tasks => $arr)`), where `new` would wrap the item
        // as one element. An itemized Seq is listed likewise.
        let checked = if sigil == '@' {
            match checked.view() {
                ValueView::Seq(_) => crate::value::flat::deitemize_flat_operand(&checked),
                _ => checked.deitemize_for_sigil_bind(),
            }
        } else {
            checked
        };
        // The twiddle is assigned into the clone's own container, as
        // `new` does: a later write through the clone's `@`/`%`
        // attribute must not reach the caller's Array/Hash (#21522).
        let checked = self.attr_assignment_source(class, key, sigil, checked)?;
        let coerced = crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(checked, sigil);
        let coerced = if coerced.is_nil() {
            self.attr_store_nil_default(class, key, sigil, coerced)
        } else {
            coerced
        };
        let constraint = matches!(sigil, '@' | '%')
            .then(|| self.get_attr_type_constraint(class, key))
            .flatten();
        match constraint {
            Some(constraint) => {
                let element = self.attribute_reported_constraint(class, key, &constraint);
                let owner = self
                    .class_attributes_shared(class)
                    .iter()
                    .find(|attr| attr.name == *key && attr.sigil == sigil)
                    .and_then(|attr| attr.declaring_package);
                self.finalize_typed_container_attr(owner, key, sigil, &element, coerced)
            }
            None => Ok(Self::itemize_attr_store_value(sigil, coerced)),
        }
    }
}

/// A copy of an instance's element storage with the values of its element
/// containers in their place; `None` when no element is held in one.
// Cost: O(e), e = elements.
fn storage_without_cells(storage: &Value) -> Option<Value> {
    match storage.view() {
        ValueView::Array(data, kind) if data.items().iter().any(Value::is_container_ref) => {
            let mut copy = (**data).clone();
            for i in 0..copy.len() {
                let value = copy.items()[i].deref_container();
                copy.replace_elem_raw(i, value);
            }
            Some(Value::array_with_kind(crate::gc::Gc::new(copy), kind))
        }
        ValueView::Hash(data) if data.map.values().any(Value::is_container_ref) => {
            let mut copy = (**data).clone();
            for value in copy.map.values_mut() {
                *value = value.deref_container();
            }
            Some(Value::hash(copy))
        }
        _ => None,
    }
}
