//! The role rakudo mixes into a routine the first time it is wrapped.
//!
//! `&f.wrap(...)` runs `self does Wrapped` on a routine that is not wrapped
//! yet, so `&f.^name` is `Sub+{Routine::Wrapped}` from then on, also after the
//! last `.unwrap`. mutsu keeps the wrappers on the routine's cell; the role
//! only shows in the type. Programs cannot name it (`Routine::Wrapped` is a
//! `my role` of the setting), so it is not in `BUILTIN_ROLE_NAMES`.

use super::*;
use crate::meta_ns::MetaNs;

/// The name of the role, as `.^name` of a wrapped routine shows it.
pub(crate) const WRAPPED_ROLE: &str = "Routine::Wrapped";

impl Interpreter {
    /// Mix [`WRAPPED_ROLE`] into the routine `target`, on which `.wrap` was
    /// just called, unless it has the role already.
    // Cost: O(1) for a routine wrapped before, plus the lookup of a method's or
    // a regex's cell (`declaration_cell_of`); else one role composition.
    pub(crate) fn compose_wrapped_role(&mut self, target: &Value) -> Result<(), RuntimeError> {
        let Some(cell) = crate::runtime::routine_identity::routine_cell_of(target)
            .or_else(|| self.declaration_cell_of(target))
        else {
            return Ok(());
        };
        let key = MetaNs::Role.owned_key_for_str(WRAPPED_ROLE);
        let wrapped = cell.get().is_some_and(|roles| roles.contains_key(&key))
            || cell.layers().iter().any(|roles| roles.contains_key(&key));
        if wrapped {
            return Ok(());
        }
        self.does_on_method_object(&cell, target.clone(), |interp, view| {
            interp.compose_role_on_value(view, WRAPPED_ROLE, &[], false)
        })?;
        Ok(())
    }
}
