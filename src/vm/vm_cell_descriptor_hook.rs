//! The store protocol of a Scalar container with a custom descriptor
//! (ADR-20492).
//!
//! Rakudo's Scalar `store` (`setup_scalar_contspec` in the bootstrap) asks
//! its descriptor: a `Nil` becomes `$desc.default`, the value is checked
//! against `$desc.of` (failing with `X::TypeCheck::Assignment` naming
//! `$desc.name`), the value is bound, and then, for any descriptor that is
//! not one of the standard classes, `$desc.assigned($cont)` runs and the
//! container's descriptor becomes `$desc.next`.
//!
//! mutsu keeps a standard descriptor's facts on the cell, where
//! `coerce_container_cell_store` checks them; a custom descriptor is the
//! cell's descriptor hook, and that same chokepoint hands it here.

use super::*;

impl Interpreter {
    /// Store `val` into `cell`, whose custom descriptor is `hook`, by the
    /// descriptor protocol, and return the value stored.
    ///
    /// The value is bound before `assigned` runs, as rakudo does, so the
    /// descriptor sees the container holding it. The caller of
    /// [`Self::coerce_container_cell_store`] then stores the returned value
    /// again, which leaves the cell as it is.
    // Cost: the Raku calls of the descriptor's `of`, `assigned` and `next`
    // (plus `default` for a `Nil` and `name` on a failed check), plus the type
    // check of `val`.
    pub(crate) fn cell_store_descriptor_hook(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        hook: Value,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let val = if val.is_nil() {
            self.try_compiled_method_or_interpret(hook.clone(), "default", vec![])?
        } else {
            val
        };
        let of = self.try_compiled_method_or_interpret(hook.clone(), "of", vec![])?;
        if let ValueView::Package(of) = of.view()
            && !crate::sym_in!(of, "Mu" | "Any")
            && !val.is_nil()
            && !self.type_matches_value_checked(of.as_str(), &val)?
        {
            let name = self.try_compiled_method_or_interpret(hook.clone(), "name", vec![])?;
            let name = name.to_string_value();
            return Err(self.typecheck_assignment_failure(of.as_str(), &val, Some(&name)));
        }
        Value::store_through_cell(cell, &val);
        self.try_compiled_method_or_interpret(
            hook.clone(),
            "assigned",
            vec![Value::container_ref(cell.clone())],
        )?;
        let next = self.try_compiled_method_or_interpret(hook.clone(), "next", vec![])?;
        if !next.same_binding(&hook) {
            match next.view() {
                ValueView::Instance { class_name, .. }
                    if crate::runtime::nqp_scalar_descriptor::is_standard_descriptor_class(
                        class_name,
                    ) =>
                {
                    Self::write_back_standard_scalar_descriptor(cell, &next);
                }
                ValueView::Instance { .. } => {
                    crate::value::cell_descriptor_hook::set_descriptor_hook(cell, next);
                }
                _ => crate::value::cell_descriptor_hook::clear_descriptor_hook(cell),
            }
        }
        Ok(val)
    }
}
