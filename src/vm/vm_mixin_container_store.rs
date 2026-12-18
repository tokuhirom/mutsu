//! `%h = ...` / `@a = ...` on a variable whose container has a role mixed in
//! (`%h does R`, a `Hash::Restricted` `is restricted` trait).
//!
//! In raku the assignment is the container's own `STORE`: a role that
//! declares one sees it (and can `callsame` into the native one), and the
//! container keeps its identity, mixin included. Replacing the variable's
//! value with a fresh plain Hash/Array dropped the role.

use super::*;

impl Interpreter {
    /// Route an assignment to the `@`/`%` variable `name` (local slot `slot`,
    /// or its env binding) through `STORE` when the variable holds a mixed-in
    /// container. Leaves the container on the stack, as an assignment does.
    /// `None` (stack untouched) for every other target.
    // Cost: O(n) plus the role's STORE, n = number of values stored.
    pub(super) fn maybe_mixin_container_store(
        &mut self,
        slot: Option<usize>,
        name: &str,
    ) -> Result<Option<()>, RuntimeError> {
        if !name.starts_with(['%', '@'])
            || self.bind_context().get()
            || self.scalar_bind_context().get()
        {
            return Ok(None);
        }
        let held = slot
            .and_then(|s| self.locals.get(s).cloned())
            .and_then(|v| mixin_container(&v))
            .or_else(|| {
                self.get_env_with_main_alias(name)
                    .and_then(|v| mixin_container(&v))
            })
            // An `@`/`%` attribute (`%!h does R` in a TWEAK) lives in `self`'s
            // attribute cell, not in `env` (#16014).
            .or_else(|| {
                crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(name)
                    .then(|| self.read_self_attr_cell(name))
                    .flatten()
                    .and_then(|v| mixin_container(&v))
            });
        let Some(container) = held else {
            return Ok(None);
        };
        let rhs = self.stack.pop().unwrap_or(Value::NIL);
        // `STORE` gets the right-hand side as it is: `@a = 3` passes `3`,
        // `@a = 1, 2` the List `(1, 2)`, `@a = @b` the Array (#21609).
        // The declaration's own initializer (`my %h does R = ...`) is marked by
        // the compiler; it is the container's initialization, not a re-store.
        let mut args = vec![rhs];
        if self.explicit_initializer_context().get() {
            self.explicit_initializer_context().set(false);
            args.push(Value::pair("INITIALIZE".to_string(), Value::TRUE));
        }
        self.try_compiled_method_or_interpret(container.clone(), "STORE", args)?;
        self.stack.push(container);
        Ok(Some(()))
    }
}

/// The `Mixin` over a native Hash/Array that `value` holds, if any: a
/// wrapper, or the view of a node a `does` composed onto.
fn mixin_container(value: &Value) -> Option<Value> {
    let value = value.deref_container();
    match value.view() {
        ValueView::Mixin(inner, _)
            if matches!(inner.view(), ValueView::Hash(_) | ValueView::Array(..)) =>
        {
            Some(value.clone())
        }
        // `does` put the role on the shared node itself (ADR-20967).
        ValueView::Hash(_) | ValueView::Array(..) => {
            crate::runtime::Interpreter::aggregate_current_view(&value)
        }
        _ => None,
    }
}
