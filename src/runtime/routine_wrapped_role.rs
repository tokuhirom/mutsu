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
            .or_else(|| self.declaration_cell_for_mixin(target))
        else {
            return Ok(());
        };
        if has_wrapped_role(&cell) {
            return Ok(());
        }
        self.does_on_method_object(&cell, target.clone(), |interp, view| {
            interp.compose_role_on_value(view, WRAPPED_ROLE, &[], false)
        })?;
        Ok(())
    }

    /// `Routine::Wrapped.WRAPPERS`: the wrappers of the code object `target`,
    /// the outermost first, and last the routine as it was before the first
    /// one. `None` for a routine that was never wrapped, which has no such
    /// method.
    // Cost: O(w), w = wrappers, plus a clone of the routine.
    pub(crate) fn routine_wrappers(&mut self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        let routine = crate::value::peel_mixins(target).0;
        let declared = crate::runtime::routine_identity::routine_cell_of(&routine)
            .or_else(|| self.declaration_cell_of(&routine))?;
        if !has_wrapped_role(&declared) {
            return None;
        }
        let chain = match routine.view() {
            ValueView::Sub(data) => self.wrap_cell_of(&data).wrappers(),
            ValueView::Instance { .. } => declared.wrappers(),
            _ => self.regex_value_wrap_chain(&routine).map(|chain| chain.2),
        };
        let original = if routine.is_regex_shape() {
            Ok(self.regex_below_wrappers(&routine))
        } else {
            self.unwrapped_clone(&routine)
        };
        let original = match original {
            Ok(original) => original,
            Err(error) => return Some(Err(error)),
        };
        let wrappers = chain
            .unwrap_or_default()
            .into_iter()
            .rev()
            .filter(|(handle, _)| *handle != super::code_do_attr::DO_BODY_HANDLE)
            .map(|(_, wrapper)| wrapper)
            .chain(std::iter::once(original))
            .collect();
        Some(Ok(Value::iteration_buffer_view(crate::gc::Gc::new(
            crate::value::ArrayData::new(wrappers),
        ))))
    }

    /// A clone of the sub or method object `routine` without its wrappers and
    /// without what the program mixed into it.
    // Cost: that of `Mu.clone`.
    fn unwrapped_clone(&mut self, routine: &Value) -> Result<Value, RuntimeError> {
        let clone = self.call_method_with_values_unviewed(routine.clone(), "clone", Vec::new())?;
        let cell = match clone.view() {
            ValueView::Instance { attributes, .. } => {
                super::dispatcher_wrap::method_object_cell(&attributes.as_map())
            }
            _ => crate::runtime::routine_identity::routine_cell_of(&clone),
        };
        if let Some(cell) = cell {
            cell.edit_wrappers(Vec::clear);
            cell.restore_declared_composition();
        }
        Ok(crate::value::peel_mixins(&clone).0.as_ref().clone())
    }
}

/// Whether the routine of `cell` was ever wrapped.
// Cost: O(l), l = composition layers.
fn has_wrapped_role(cell: &crate::value::RoutineCell) -> bool {
    let key = MetaNs::Role.owned_key_for_str(WRAPPED_ROLE);
    cell.get().is_some_and(|roles| roles.contains_key(&key))
        || cell.layers().iter().any(|roles| roles.contains_key(&key))
}
