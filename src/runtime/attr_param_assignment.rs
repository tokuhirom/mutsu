//! What an attributive parameter (`:$!x`, `@!a`, `*%!h`) writes to its
//! attribute.
//!
//! Binding one is an assignment to the attribute: `submethod BUILD(:%!h) { }`
//! does what `submethod BUILD(:%h) { %!h = %h }` does. The value is therefore
//! coerced to the attribute's sigil and checked against its type, and a `Nil`
//! among the elements becomes the element default (#23327).
use super::*;

impl Interpreter {
    /// `value`, supplied for the parameter `name`, as the attribute takes it;
    /// unchanged when `name` is no attributive parameter or no object is being
    /// called on.
    // Cost: O(1) for a plain parameter; else as `attributive_param_value_of`.
    pub(crate) fn attributive_param_value(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if crate::value::attr_twigil_base(name).is_none() {
            return Ok(value);
        }
        let Some(owner) = self.attributive_param_owner() else {
            return Ok(value);
        };
        self.attributive_param_value_of(owner, name, value)
    }

    /// The class whose attributes the parameters of the running method write:
    /// the one declaring the method, or the invocant's for a role's method.
    /// `None` when no object is being called on.
    // Cost: O(1).
    pub(in crate::runtime) fn attributive_param_owner(&self) -> Option<Symbol> {
        let class = self.frame_invocant().and_then(|inv| match inv.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            _ => None,
        })?;
        Some(
            self.types
                .method_class_stack_top_sym()
                .filter(|owner| self.types.registry().classes.contains_key(owner.as_str()))
                .unwrap_or(class),
        )
    }

    /// What the omitted optional parameter `name` writes to its attribute:
    /// `value`, the parameter's type object, which the type of a `$` attribute
    /// may refuse (`has Int $.x; submethod BUILD(:$!x) { }` without an `x`).
    // Cost: as `attributive_param_value`.
    pub(crate) fn attributive_omitted_value(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if crate::value::attr_twigil_sigil(name) == Some('&') {
            return Ok(value);
        }
        self.attributive_param_value(name, value)
    }

    /// [`Self::attributive_param_value`] for a method of the class `owner`.
    // Cost: O(d + e), d = classes in the MRO, e = elements of an `@`/`%` value.
    pub(crate) fn attributive_param_value_of(
        &mut self,
        owner: Symbol,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some((bare, _)) = crate::value::attr_twigil_base(name) else {
            return Ok(value);
        };
        let class = owner.as_str();
        let value = value.deref_container();
        match crate::value::attr_twigil_sigil(name).unwrap_or('$') {
            sigil @ ('@' | '%') => {
                let role = if sigil == '@' {
                    "Positional"
                } else {
                    "Associative"
                };
                if !self.type_matches_value(role, &value) && !value.is_seq_value() {
                    return Err(self.typecheck_binding_parameter_failure(name, role, &value));
                }
                if let Some(type_name) = self.types.attribute_is_type_in_mro(class, bare) {
                    return self.coerce_value_to_is_type(&type_name, sigil, value, false);
                }
                let value = self.attr_assignment_source(class, bare, sigil, value)?;
                if crate::runtime::utils::shaped_array_shape(&value).is_some() {
                    return Ok(value);
                }
                let value = match (sigil, value.view()) {
                    ('@', _) => crate::runtime::types::attributive_array_param_value(value),
                    (_, ValueView::Hash(_)) => {
                        crate::runtime::types::attributive_hash_param_value(value)
                    }
                    (_, ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)) => {
                        crate::runtime::utils::coerce_to_hash(value)
                    }
                    _ => {
                        crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, sigil)
                    }
                };
                let constraint = self
                    .get_attr_type_constraint(class, bare)
                    .map(|tc| self.attribute_reported_constraint(class, bare, &tc));
                // The binder adds the element default
                // (`keep_attribute_element_default`).
                let value =
                    self.apply_attr_container_element_type_with(name, value, false, constraint)?;
                value.note_vivified();
                Ok(value)
            }
            // `&!f`: the parameter's own check has seen a Callable.
            '&' => Ok(value),
            sigil => {
                // The parameter assigns: a Proxy is FETCHed as it lands in the
                // attribute's Scalar.
                let value = if value.is_proxy_value() {
                    self.auto_fetch_proxy(&value)?
                } else {
                    value
                };
                let value = match self.get_attr_type_constraint(class, bare) {
                    Some(tc) => self.attr_converted_value(bare, &tc, value)?,
                    None => value,
                };
                if value.is_nil() {
                    return Ok(self.attr_store_nil_default(class, bare, sigil, value));
                }
                self.check_attr_store_type(class, bare, sigil, value)
            }
        }
    }
}
