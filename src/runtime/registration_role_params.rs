//! Constraints that must be resolved in the scope of a role declaration.

use super::*;
use crate::ast::ParamDef;

impl Interpreter {
    /// Validate the role's own type-parameter list: a bare-type parameter
    /// (`role R[SomeType]`) must name a resolvable type, or a value.
    ///
    /// A bare name that is not a type but a value -- an enum key
    /// (`role Event[ASSIGN]`, #20468), or a term bound to one: an enum key the
    /// block imported (`use Types; role R[ASSET]`), which the running `use`
    /// binds as the block's own term (ADR-8751), or a `constant` -- selects a
    /// value-dispatched candidate. It is resolved here, in the declaring
    /// scope, as rakudo resolves it at compile time, and the parameter becomes
    /// a literal-value one: the scope that instantiates the role (`Amt[ASSET]`
    /// in another module) need not see the name at all (#20626).
    // Cost: O(p), p = the role's type parameters; copy only for a resolved constraint.
    pub(super) fn resolve_role_type_params<'p>(
        &mut self,
        type_param_defs: &'p [ParamDef],
    ) -> Result<std::borrow::Cow<'p, [ParamDef]>, RuntimeError> {
        let mut resolved = std::borrow::Cow::Borrowed(type_param_defs);
        for (i, param_def) in type_param_defs.iter().enumerate() {
            let Some(type_name) = param_def.type_constraint.as_deref() else {
                continue;
            };
            // A my enum has a site-specific registry key. Keep that identity
            // when the composing unit has no binding for the qualified name
            // or binds a different type of the same name (#25386).
            let (base, smiley) = crate::runtime::types::strip_type_smiley(type_name);
            if let Some(mut key) = self.resolve_enum_type_key(base)
                && key.contains('\0')
            {
                key.push_str(smiley.unwrap_or_default());
                resolved.to_mut()[i].type_constraint = Some(key);
                continue;
            }
            if !param_def.is_type_only()
                || crate::qualified::is_type_capture(type_name)
                || self.is_resolvable_type(type_name)
            {
                continue;
            }
            let boolean = match type_name {
                "True" => Some(Value::TRUE),
                "False" => Some(Value::FALSE),
                _ => None,
            };
            let value = boolean.or_else(|| self.enum_bare_value(type_name)).or_else(|| {
                self.names_value_constant(type_name)
                    .then(|| self.type_name_binding(type_name))
                    .flatten()
            });
            if let Some(value) = value {
                let pd = &mut resolved.to_mut()[i];
                pd.make_literal(crate::ast::Literal::from(value));
                continue;
            }
            {
                let mut attrs = ValueMap::default();
                attrs.insert("type".to_string(), Value::str(type_name.to_string()));
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!(
                        "Invalid type '{}' used in role parameter list",
                        type_name
                    )),
                );
                return Err(RuntimeError::typed("X::Parameter::InvalidType", attrs));
            }
        }
        Ok(resolved)
    }
}
