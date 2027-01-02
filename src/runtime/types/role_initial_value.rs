//! The value `R(v)` gives to the one public attribute of the role `R` that a
//! `does` or `but` mixes in.
use super::*;
use crate::runtime::ClassAttributeDef;
use crate::meta_ns::MetaNs;
use crate::value::ValueView;

impl Interpreter {
    /// `arg` as the attribute `attr` of the role `role_name` stores it when a
    /// mixin supplies it (`1 but R(arg)`). It is assigned, so it is converted
    /// and checked as an assignment is (#24139): a `$` attribute takes the
    /// value itself, an `@` attribute gets it as its one element, and a `%`
    /// attribute is built from it.
    // Cost: O(1) expected for a `$` attribute of a nominal type, plus its
    // `where` clause; O(e) for a `%` attribute, e = entries of `arg`.
    pub(super) fn role_supplied_attr_value(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        mixins: Option<&crate::value::MixinOverrides>,
        arg: &Value,
    ) -> Result<Value, RuntimeError> {
        // A named initializer (`R(:attr(value))`) is a string-keyed Pair here:
        // its value is what the attribute stores.
        let arg = match arg.view() {
            ValueView::Pair(_, value) => value.clone(),
            _ => arg.clone(),
        };
        let constraint = mixed_in_constraint(attr, mixins);
        let sigil = attr.sigil;
        if !matches!(sigil, '@' | '%') {
            return self.checked_role_scalar(role_name, attr, constraint.as_deref(), arg);
        }
        let item = Self::itemize_scalar_store_value(arg.deref_container());
        let contents = if sigil == '@' {
            Value::real_array(vec![item])
        } else {
            let source = self.class_attr_assignment_source(constraint.as_deref(), sigil, item)?;
            crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(source, sigil)
        };
        match constraint {
            Some(constraint) => self.finalize_typed_container_attr(
                Some(Symbol::intern(role_name)),
                &attr.name,
                sigil,
                &constraint,
                contents,
            ),
            None => Ok(contents),
        }
    }

    /// [`Self::role_supplied_attr_value`] for a `$` or `&` attribute.
    // Cost: O(1) expected for a nominal type, plus the `where` clause.
    fn checked_role_scalar(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        constraint: Option<&str>,
        arg: Value,
    ) -> Result<Value, RuntimeError> {
        let constraint = constraint.or((attr.sigil == '&').then_some("Callable"));
        let refused = |interp: &mut Self, value: &Value| {
            let shown = crate::runtime::methods_object_attr_constraints::scalar_attr_display(
                attr.sigil, &attr.name,
            );
            interp.type_check_assignment_failure(&shown, "<anon>", value)
        };
        let value = match self.checked_attr_initial_value(
            role_name,
            &attr.name,
            attr.sigil,
            constraint,
            arg.clone(),
        ) {
            // A type with a `where` clause is one anonymous type.
            Err(_) if attr.where_constraint.is_some() => return Err(refused(self, &arg)),
            checked => checked?,
        };
        if let Some(predicate) = &attr.where_constraint
            && !value.is_nil()
        {
            let scope = self.module.attribute_decl_scope(attr, role_name);
            if !self.check_attribute_where_constraint(predicate, &value, scope)? {
                return Err(refused(self, &value));
            }
        }
        Ok(Self::itemize_attr_store_value(attr.sigil, value))
    }

    /// What the `$` or `&` attribute `attr` of the role `role_name` holds once
    /// its default gave `value`: an initializer is assigned, so it is
    /// converted and checked.
    // Cost: O(1) expected for a nominal type, plus the `where` clause.
    pub(super) fn role_scalar_default(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        constraint: Option<&str>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // The type object of the declaration, or the value of `is default`.
        if attr.default_is_seed || attr.default_is_trait {
            return Ok(value);
        }
        if value.is_nil() {
            return Ok(self
                .role_attr_cell_default(role_name, &attr.name)
                .unwrap_or_else(|| self.unset_attr_value(attr.sigil, constraint)));
        }
        if attr.type_constraint.is_none() && attr.where_constraint.is_none() {
            return Ok(Self::itemize_attr_store_value(attr.sigil, value));
        }
        self.checked_role_scalar(role_name, attr, constraint, value)
    }

    /// What the `@` or `%` attribute `attr` of the role `role_name` holds once
    /// its default gave `value`: an Array or a Hash of its own, of the declared
    /// element type `constraint`.
    // Cost: O(e), e = elements of `value`.
    pub(super) fn role_default_container(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        constraint: Option<String>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let sigil = attr.sigil;
        // The declaration made the array of a declared shape already.
        if attr.declared_shape.is_some() {
            return Ok(value);
        }
        let source = self.class_attr_assignment_source(constraint.as_deref(), sigil, value)?;
        let contents = crate::runtime::methods_signature::coerce_attr_value_by_sigil(source, sigil);
        match constraint {
            Some(constraint) => self.finalize_typed_container_attr(
                Some(Symbol::intern(role_name)),
                &attr.name,
                sigil,
                &constraint,
                contents,
            ),
            None => Ok(contents),
        }
    }

    /// `container`, which the `@` or `%` attribute `attr` of the role
    /// `role_name` is to hold, with the attribute's `is default(...)` for the
    /// elements it lacks. Any other value stays as it is.
    // Cost: O(1), plus the evaluation of a default that names a parameter.
    pub(super) fn with_role_element_default(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        container: Value,
    ) -> Value {
        if !matches!(attr.sigil, '@' | '%') {
            return container;
        }
        match self.role_attr_cell_default(role_name, &attr.name) {
            Some(default) => self.tag_container_default(container, default),
            None => container,
        }
    }

    /// `value` as an assignment to the accessor of the attribute `attr`, which
    /// the role `role_name` mixed in, stores it (`$n.x = value`).
    // Cost: as [`Self::role_supplied_attr_value`]; O(e) for an `@` attribute
    // too, e = elements.
    pub(in crate::runtime) fn role_assigned_attr_value(
        &mut self,
        role_name: &str,
        attr: &ClassAttributeDef,
        mixins: &crate::value::MixinOverrides,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let constraint = mixed_in_constraint(attr, Some(mixins));
        let sigil = attr.sigil;
        if !matches!(sigil, '@' | '%') {
            let constraint = constraint
                .map(|constraint| self.types.with_role_attr_smiley(role_name, &attr.name, &constraint));
            // `Nil` resets the attribute, which a `:D` type refuses.
            if value.is_nil() {
                if let Some(default) =
                    self.role_attr_cell_default(role_name, &attr.name)
                {
                    return Ok(default);
                }
                let name = constraint.as_deref().map_or("Any".to_string(), |constraint| {
                    self.attr_type_object_name(constraint)
                });
                let reset = Value::package(Symbol::intern(&name));
                if constraint
                    .as_deref()
                    .is_some_and(|constraint| self.constraint_refuses_nil(constraint))
                {
                    return self.checked_role_scalar(role_name, attr, constraint.as_deref(), reset);
                }
                return Ok(reset);
            }
            return self.checked_role_scalar(role_name, attr, constraint.as_deref(), value);
        }
        let source = self.class_attr_assignment_source(constraint.as_deref(), sigil, value)?;
        let contents =
            crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(source, sigil);
        let contents = match constraint {
            Some(constraint) => self.finalize_typed_container_attr(
                Some(Symbol::intern(role_name)),
                &attr.name,
                sigil,
                &constraint,
                contents,
            )?,
            None => contents,
        };
        Ok(self.with_role_element_default(role_name, attr, contents))
    }
}

impl crate::runtime::type_state::TypeState {
    /// `constraint`, the type of the attribute `attr` of the role `role_name`,
    /// with the `:D` / `:U` of the declaration.
    // Cost: O(1) expected.
    pub(crate) fn with_role_attr_smiley(
        &self,
        role_name: &str,
        attr: &str,
        constraint: &str,
    ) -> String {
        let base = role_name.split('[').next().unwrap_or(role_name);
        let registry = self.registry();
        match registry
            .role_attribute_smileys
            .get(&(base.to_string(), attr.to_string()))
            .filter(|smiley| matches!(smiley.as_str(), "D" | "U"))
        {
            Some(smiley) => Interpreter::join_constraint_smiley(constraint, smiley),
            None => constraint.to_string(),
        }
    }
}

impl RoleDef {
    /// The refusal to mix this role into an object without a value for an
    /// `is required` attribute that `supplied` does not name. An initializer
    /// does not count (#25505). A `BUILD` of the role may set the attribute.
    // Cost: O(a), a = attributes, plus `supplied` per required one.
    pub(super) fn missing_required_attribute(
        &self,
        supplied: impl Fn(&ClassAttributeDef) -> bool,
    ) -> Option<RuntimeError> {
        if self.methods.get("BUILD").is_some() {
            return None;
        }
        let missing = self
            .attributes
            .iter()
            .find(|attr| attr.is_required.is_some() && !supplied(attr))?;
        Some(RuntimeError::attribute_required(
            &format!("{}!{}", missing.sigil, missing.name),
            missing.is_required.as_ref()?.as_deref(),
        ))
    }
}

/// The declared type of the role attribute `attr`; for `has T $.x`, the type
/// the mixin bound to `T`.
// Cost: O(1) expected.
pub(crate) fn mixed_in_constraint(
    attr: &ClassAttributeDef,
    mixins: Option<&crate::value::MixinOverrides>,
) -> Option<String> {
    let constraint = attr.type_constraint.as_deref()?;
    let bound = mixins
        .and_then(|mixins| mixins.get(&MetaNs::RoleParam.owned_key_for_str(constraint)));
    Some(match bound.map(Value::view) {
        Some(ValueView::Package(name)) => name.resolve(),
        _ => constraint.to_string(),
    })
}
