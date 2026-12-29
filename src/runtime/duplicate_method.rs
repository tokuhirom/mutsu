//! `^add_method` on a class that has a method of that name (#23977).

use super::*;

impl Interpreter {
    /// Refuse to add `method` as `name` to a class that has one already, as
    /// rakudo's `Metamodel::MethodContainer.add_method` does. A `multi`
    /// candidate takes the name too; an inherited method does not. The accessor
    /// of a public attribute is a method of a composed class.
    // Cost: O(a), a = attributes of the class; O(1) when the name is taken.
    pub(super) fn refuse_duplicate_method(
        &mut self,
        class_name: &str,
        name: &str,
        method: &Value,
        private: bool,
    ) -> Result<(), RuntimeError> {
        let class = Symbol::intern(class_name);
        if self.types.classes_adding_declared_methods.contains(&class) {
            return Ok(());
        }
        let declared = self
            .types
            .registry()
            .user_method_overloads(class_name, name)
            .is_some_and(|defs| {
                defs.iter().any(|def| {
                    def.is_private == private
                        // A stub from a role asks for the method; it is not one.
                        && !(def.role_origin.is_some()
                            && crate::runtime::registration::is_stub_method_def(def))
                })
            });
        let taken = declared
            || !private
                && (self.types.routines().token_defs.contains_key(
                    &crate::runtime::dispatch_key::qualified_intern(class_name, name),
                ) || self.types.registry().composed_classes.contains(class_name)
                    && self.has_own_accessor(class_name, name));
        if !taken {
            return Ok(());
        }
        let shown = crate::value::user_facing_type_name(class_name);
        if private {
            return Err(RuntimeError::new(format!(
                "Private method '{name}' already declared in package {shown}"
            )));
        }
        if let Some(meta) = name.strip_prefix('^') {
            return Err(RuntimeError::new(format!(
                "Package '{shown}' already has a meta-method '{meta}'"
            )));
        }
        let kind = crate::value::what_type_name(method).to_lowercase();
        Err(duplicate_method_error(class_name, &kind, name))
    }

    /// Whether `class_name` itself declares the public attribute `name`.
    // Cost: O(a), a = attributes of the class.
    fn has_own_accessor(&self, class_name: &str, name: &str) -> bool {
        self.types
            .registry()
            .classes
            .get(class_name)
            .is_some_and(|class| {
                class
                    .attributes
                    .iter()
                    .any(|attr| attr.is_public && attr.name == name)
            })
    }
}

/// `X::Method::Duplicate`: `class_name` has the `kind` (`method`) `name` already.
// Cost: O(1).
pub(super) fn duplicate_method_error(class_name: &str, kind: &str, name: &str) -> RuntimeError {
    let shown = crate::value::user_facing_type_name(class_name);
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Package '{shown}' already has a {kind} '{name}' (did you mean to declare a multi method?)"
        )),
    );
    attrs.insert("method".to_string(), Value::str_from(name));
    attrs.insert("method-type".to_string(), Value::str_from(kind));
    attrs.insert("typename".to_string(), Value::str_from(&shown));
    RuntimeError::typed("X::Method::Duplicate", attrs)
}
