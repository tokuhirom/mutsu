//! The class a mixin type object constructs.
//!
//! `Base but R` on a type object is, in Rakudo, the class `Base+{R}`: a class
//! that inherits from `Base` and composes `R`, built once. `.new` on it builds
//! an instance of that class, whose BUILDPLAN initializes the role's attributes
//! from the named arguments like any other attribute (`(B but R).new(:type<x>)`
//! sets R's `$.type`, #17539).
//!
//! mutsu used to construct the bare `Base` and then mix each role into the new
//! object (`compose_mixin_type_roles`): a rebless into the very same class plus
//! a second, per-instance role composition — so the named arguments never
//! reached the role's attributes, and every construction paid the composition
//! again (Monad builds every value as `(pun but Some).new(:$value)`, #17331).

use super::*;

impl Interpreter {
    /// The registered class `base+{R1}+{R2}...` a `.new` on the mixin type
    /// object `inner but roles` builds, composing it on first use; `None`
    /// when the composition is not one an instance rebless would make (an
    /// unregistered or built-in base, an unregistered role, a role
    /// parameterised by a value rather than a type object, or an initializer), which keeps the construct-then-compose path.
    ///
    /// The roles are stacked one at a time in the same (sorted) order
    /// `compose_mixin_type_roles` applies them, so the class is exactly the
    /// one that path reblesses the constructed object into.
    // Cost: O(r) registry probes, r = number of mixed-in roles, once the
    // class exists; composing it the first time is a class declaration.
    pub(crate) fn mixin_type_object_class(
        &mut self,
        inner: &Value,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<Option<String>, RuntimeError> {
        let ValueView::Package(base) = inner.view() else {
            return Ok(None);
        };
        let base = base.resolve();
        if !self.registry().classes.contains_key(base.as_str()) {
            return Ok(None);
        }
        let roles = Self::mixin_role_applications(mixins);
        if roles.is_empty() {
            return Ok(None);
        }
        // A role parameterized over type objects only (`S.^mixin(R[Int])`)
        // is composed by its specialized name, as
        // `ensure_type_object_mixin_class` composes it, so `.new` builds the
        // very class the type object names (#20753).
        let mut names = Vec::with_capacity(roles.len());
        {
            let registry = self.registry();
            for (role, args) in &roles {
                if !registry.roles.contains_key(role) {
                    return Ok(None);
                }
                match args {
                    None => names.push(role.clone()),
                    Some(args)
                        if !args.is_empty()
                            && role_declares_class_parent(&registry, role)
                            && args.iter().all(|a| matches!(a.view(), ValueView::Package(_))) =>
                    {
                        let spelled: Vec<String> = args
                            .iter()
                            .map(crate::runtime::registration_class::type_value_name)
                            .collect();
                        names.push(format!("{role}[{}]", spelled.join(",")));
                    }
                    Some(_) => return Ok(None),
                }
            }
        }
        let mut class = base.to_string();
        for role in names {
            class = self.ensure_mixin_class(&class, std::slice::from_ref(&role))?;
        }
        Ok(Some(class))
    }
}

impl Interpreter {
    /// Whether role `role` declares a class parent (`role R[::T] is Hash`):
    /// mixing it into a class makes a real subclass of that parent.
    // Cost: O(p), p = the role's parents.
    pub(crate) fn role_declares_class_parent(&self, role: &str) -> bool {
        role_declares_class_parent(&self.registry(), role)
    }
}

/// [`Interpreter::role_declares_class_parent`] on a registry already read.
// Cost: O(p), p = the role's parents.
fn role_declares_class_parent(registry: &crate::runtime::Registry, role: &str) -> bool {
    registry.role_parents.get(role).is_some_and(|parents| {
        parents.iter().any(|parent| {
            let base = parent.split_once('[').map_or(parent.as_str(), |(base, _)| base);
            !registry.roles.contains_key(base) && !crate::runtime::types::is_builtin_role_name(base)
        })
    })
}
