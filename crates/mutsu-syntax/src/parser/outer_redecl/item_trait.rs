//! `is item` on a parameter. Only an `@` or `%` parameter takes it, or one
//! without a sigil: `sub f($a is item)` is `X::Comp::Trait::Invalid`.

use super::{Ctx, ScopeDiagnostic};
use crate::ast::ParamDef;

impl Ctx {
    /// Judges the `is item` of a parameter.
    // Cost: O(t), t = traits; O(n) for a refused one, n = length of its name.
    pub(super) fn check_item_trait(&mut self, param: &ParamDef) {
        if self.found.is_some() || param.sigilless || !param.has_trait("item") {
            return;
        }
        let (sigil, name) = crate::ast::param_display::sigil_and_name(param);
        if matches!(sigil, '$' | '&') {
            self.found = Some(ScopeDiagnostic::ItemTrait(
                format!("{sigil}{name}"),
                self.line,
            ));
        }
    }
}
