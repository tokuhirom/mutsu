//! Types a class or role cannot name as its `is` parent although they exist: an enum
//! has no inheritance, and a role with required methods cannot be punned.

use crate::runtime::Interpreter;
use crate::value::RuntimeError;

/// The built-in roles registered without a body whose rakudo declaration
/// requires a method.
const REQUIRED_METHODS: &[(&str, &str)] = &[("Iterator", "pull-one"), ("Iterable", "iterator")];

impl Interpreter {
    /// The error for `class child is parent` (or `role child ...`: `kind` is
    /// `Class` or `Role`), when `parent` names an enum or a
    /// role with required methods; `None` when it can be inherited from.
    /// `parent` is the resolved name without type arguments.
    // Cost: O(1) lookups, plus O(m) over the m methods of a role parent.
    pub(super) fn refused_parent(
        &self,
        kind: &str,
        parent: &str,
        child: &str,
    ) -> Option<RuntimeError> {
        let registry = self.types.registry();
        // A user's class of that name (`class Order {}`) hides the core enum.
        // The entry an `augment` made for the enum itself is no such class,
        // and nothing composes it.
        let is_enum = parent == "Bool" || registry.enum_types.contains_key(parent);
        if registry.classes.contains_key(parent)
            && (!is_enum || registry.composed_classes.contains(parent))
        {
            return None;
        }
        if is_enum {
            return Some(
                crate::runtime::registration_class_parents::inheritance_unsupported_error(
                    &crate::value::user_facing_type_name(parent),
                    child,
                ),
            );
        }
        let role = registry.roles.get(parent)?;
        let core_requirement = REQUIRED_METHODS
            .iter()
            .find(|(name, _)| *name == parent && role.role_id == 0);
        let mut required: Vec<&str> = match core_requirement {
            Some((_, method)) => vec![method],
            None => role
                .methods
                .iter()
                .filter(|(_, defs)| {
                    defs.iter().all(|def| {
                        !def.is_multi && !def.is_private && Self::is_runtime_stub_method_def(def)
                    })
                })
                .map(|(name, _)| name.as_str())
                .collect(),
        };
        if required.is_empty() {
            return None;
        }
        required.sort_unstable();
        Some(RuntimeError::new(format!(
            "{kind} {child} can't pun role {} because it has required methods: {}. \
             Did you mean to use \"does\" instead?",
            crate::value::user_facing_type_name(parent),
            required.join(", "),
        )))
    }
}
