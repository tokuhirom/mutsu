//! `$junction ~~ $matcher`, when the matcher takes the junction itself.
//!
//! `~~` calls `$matcher.ACCEPTS($junction)`. The `ACCEPTS` candidates of `Mu`
//! and of the built-in types bind their topic as `Any`, so the call threads
//! over the junction's eigenstates. Two matchers take it whole instead: a type
//! that is `Junction` underneath (`Junction`, `Junction:D`, a subset of it),
//! and an object whose own `ACCEPTS` has a parameter a junction binds to.

use super::super::*;

impl Interpreter {
    /// The answer of `left ~~ right` for a junction `left` that `right` takes
    /// whole, or `None` when the match threads over `left`'s eigenstates.
    // Cost: O(s) for a type, s = its subset chain's length, plus the type
    // check of a type over `Junction`; for a user `ACCEPTS`, that call.
    pub(crate) fn junction_topic_match(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<bool>, RuntimeError> {
        let class = match right.view() {
            ValueView::Package(name) => {
                if self.type_is_over_junction(name.as_str()) {
                    return self.type_object_accepts_checked(left, name).map(Some);
                }
                // A role's type object is matched nominally, whatever
                // `ACCEPTS` the role declares.
                if self.types.registry().roles.contains_key(name.as_str()) {
                    return Ok(None);
                }
                Some(name)
            }
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Mixin(..) if self.types.mixin_composes_method(right, "ACCEPTS") => None,
            ValueView::Enum { .. } if self.types.enum_composes_role_method(right, "ACCEPTS") => None,
            _ => return Ok(None),
        };
        if let Some(class) = class
            && !(self.has_user_method_of(class, crate::symbol::wk::accepts_method())
                && self.user_accepts_applies(class.as_str(), right, left)?)
        {
            return Ok(None);
        }
        // An ordinary call: its own parameters decide whether it threads.
        let answer = self.call_method_with_values(right.clone(), "ACCEPTS", vec![left.clone()])?;
        self.eval_truthy_result(&answer).map(Some)
    }

    /// Whether the type `name` is `Junction`, with or without a smiley, or a
    /// subset built on it.
    // Cost: O(s), s = the subset chain's length: one registry probe per link.
    pub(crate) fn type_is_over_junction(&self, name: &str) -> bool {
        let (base, _) = super::super::types::strip_type_smiley(name);
        if base == "Junction" {
            return true;
        }
        if !self.types.registry().subsets.contains_key(base) {
            return false;
        }
        let root = self.types.resolve_subset_base_type(base);
        let (root, smiley) = super::super::types::strip_type_smiley(&root);
        // A smiley hides the next link of the chain from the walk above.
        root == "Junction" || (smiley.is_some() && self.type_is_over_junction(root))
    }
}
