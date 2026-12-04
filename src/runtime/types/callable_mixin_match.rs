//! `Callable[T]` against a value or type object that composed `Callable[T]`
//! by a mixin (#20251).
//!
//! `sub {} but Callable[Int]`, `Sub but Callable[Int]`, and the
//! `Sub+{Callable[Int]}` type object a `Sub` declared `--> Int` answers for
//! `.WHAT` carry the role's type arguments in their composition markers. A
//! `Callable[T]` constraint compares those arguments, as it does for a user
//! parametric role's mixin. The general `Callable` arm only knows a routine's
//! own declared return type.

use super::*;

impl Interpreter {
    /// Whether `value` composed `Callable[A]` by a mixin, and if so whether `A`
    /// satisfies `inner` (the constraint's type argument): `None` when `value`
    /// is not such a mixin.
    // Cost: O(1) marker lookup plus one type-argument subtype check.
    pub(super) fn callable_mixin_matches(&self, value: &Value, inner: &str) -> Option<bool> {
        let ValueView::Mixin(_, mixins) = value.view() else {
            return None;
        };
        let key = MetaNs::RoleTypeargs.str_key_for_str("Callable");
        let Some(ValueView::Array(actual, ..)) = mixins.get(key).map(Value::view) else {
            return None;
        };
        let [actual] = actual.items() else {
            return Some(false);
        };
        let expected = self.type_arg_value_from_name(inner);
        Some(self.parametric_arg_subtypes(actual, &expected))
    }
}
