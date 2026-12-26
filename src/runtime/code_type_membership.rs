//! Whether a routine is of the type that `.WHAT` of a routine answers
//! (`&abs ~~ &abs.WHAT`, `&f.isa(&f.WHAT)`, #24603).
//!
//! A declared return type and the core `is` traits make rakudo rebless a code
//! object into a composition: `Sub+{Callable[Int]}+{is-pure}`. Each step is a
//! subclass of the one before, so a routine is of every type its own
//! composition went through. The traits are no declared roles in mutsu, which
//! is why the general mixin check, asking for each role, cannot find them.

use super::*;

/// A role's name and its type arguments.
type RoleApplication = (String, Option<Vec<Value>>);

/// The base types whose objects compose a return type or a trait.
// Cost: O(1).
fn is_code_type(name: &str) -> bool {
    methods_sub_return_type_what::return_type_composes_callable(name) || name == "Routine"
}

impl Interpreter {
    /// Whether `left`, a code object or the type object of one, is of the
    /// type `right`; `None` unless `right` is a composition on a code type
    /// and `left` a code object.
    ///
    /// The traits of a routine are kept without their written order, so a
    /// routine with two of them is also of the type of one with only the later
    /// one, which rakudo denies.
    // Cost: that of `left.WHAT`, plus O(r^2), r = roles of both compositions.
    pub(crate) fn code_is_of_type(&mut self, left: &Value, right: &Value) -> Option<bool> {
        let (base, wanted) = Self::code_composition(right)?;
        let own = if Self::code_composition(left).is_some() {
            left.clone()
        } else if Self::is_code_object(left) {
            self.dispatch_what(left, Vec::new()).ok()?
        } else {
            return None;
        };
        let Some((own_base, own_roles)) = Self::code_composition(&own) else {
            return Some(false);
        };
        let return_type = |roles: &[RoleApplication]| {
            roles.iter().find(|(name, _)| name == "Callable").cloned()
        };
        let wants_trait = wanted.iter().any(|(name, _)| declared_traits::is_trait_role(name));
        Some(
            own_base == base
                && wanted.iter().all(|role| own_roles.contains(role))
                // The return type is composed first: a type with a trait and no
                // return type is not on the way to one that has both.
                && (!wants_trait || return_type(&wanted) == return_type(&own_roles)),
        )
    }

    /// The base type and the roles of a type object composed on a code type.
    // Cost: O(k log k), k = keys of the mixin map.
    fn code_composition(value: &Value) -> Option<(Symbol, Vec<RoleApplication>)> {
        let ValueView::Mixin(base, mixins) = value.view() else {
            return None;
        };
        let ValueView::Package(name) = base.view() else {
            return None;
        };
        (is_code_type(name.as_str()) && Self::is_mixin_type_object(base.as_ref(), mixins))
            .then(|| (name, Self::mixin_role_applications(mixins)))
    }

    /// Whether `value` is a routine or a block, roles mixed into it or not.
    // Cost: O(d), d = mixins around it.
    fn is_code_object(value: &Value) -> bool {
        match value.view() {
            ValueView::Sub(_) | ValueView::Routine { .. } => true,
            ValueView::Instance { class_name, .. } => {
                crate::sym_in!(class_name, "Method" | "Submethod")
            }
            ValueView::Mixin(inner, _) => Self::is_code_object(inner.as_ref()),
            _ => false,
        }
    }
}
