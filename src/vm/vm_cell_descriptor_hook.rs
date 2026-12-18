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
                    crate::runtime::nqp_scalar_descriptor::write_back_standard_scalar_descriptor(
                        cell, &next,
                    );
                }
                ValueView::Instance { .. } => {
                    crate::value::cell_descriptor_hook::set_descriptor_hook(cell, next);
                }
                _ => crate::value::cell_descriptor_hook::clear_descriptor_hook(cell),
            }
        }
        Ok(val)
    }

    /// Give the scalar `name` a Scalar container of its own before a user
    /// `trait_mod:<is>` handler runs on it at run time (#21391). The parser
    /// runs the traits of a statement-level declaration against a celled
    /// variable; one it does not run (a declaration inside an expression,
    /// `f(my $x is traced)`) reaches the handler here, and the handler's
    /// `$v.var` must be a container for `nqp::bindattr` of its
    /// `'$!descriptor'` to hook (ADR-20492 §5.3). Slot and env share the cell
    /// from here on.
    // Cost: O(1): two slot reads, plus one cell allocation for a plain scalar.
    pub(super) fn cell_scalar_for_user_trait(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) {
        // Scalars are keyed sigil-less; a `&` variable is a Scalar container
        // too, including the static cell the BEGIN prologue lifts it into.
        if name.starts_with(['@', '%'])
            || (!name.starts_with('&') && !crate::env::is_plain_user_lexical(name))
        {
            return;
        }
        let Some(idx) = self.resolve_local_slot(code, slot, name) else {
            return;
        };
        let current = self.locals[idx].clone();
        let celled = if current.is_container_ref() {
            current
        } else if let Some(stashed) = self.our_trait_target_container(name) {
            // An `our` variable's container is its package stash's: a trait
            // applied again when a split package body's run-time part runs
            // (`begin_prologue::package_body`) hooks that container, which the
            // body's statements store into, not a fresh copy (#21872).
            stashed
        } else {
            let fresh = current.into_container_ref();
            // The declaration's type and default stay the container's.
            self.register_container_cell_constraint_for_name(&fresh, name);
            self.mark_fresh_cell_declared_untyped(&fresh, name);
            fresh
        };
        self.locals[idx] = celled.clone();
        self.env_mut().insert(name.to_string(), celled);
    }

    /// The package-stash container of `name` when the trait being applied
    /// is an `our` declaration's (`$*SCOPE` is `our`); `None` otherwise or
    /// when the stash holds no container for it.
    // Cost: O(1): one env probe and one stash lookup.
    fn our_trait_target_container(&self, name: &str) -> Option<Value> {
        let scope = self.env().get("*SCOPE")?;
        if scope.to_string_value() != "our" {
            return None;
        }
        let key = format!("{}::{name}", self.current_package());
        self.get_our_var(&key).filter(Value::is_container_ref)
    }

    /// `$v.var.VAR does R` in a variable trait handler, where `.var` is the
    /// variable's cell `cell` (ADR-20492 §5.3) holding a type object: the
    /// role mixes into the Scalar container, not into the type object.
    /// mutsu keeps a container's roles on the variable's `.VAR` reflection,
    /// so the `does` composes onto that reflection and the trait writeback
    /// relay carries it back to the variable. `None` outside a trait
    /// handler, or for a cell holding an instance (that `does` composes onto
    /// the value through the cell, as `$obj.attr.VAR does R` does).
    // Cost: O(1), plus one `.VAR` reflection inside a trait handler.
    pub(super) fn trait_variable_reflection(
        &mut self,
        cell: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(name) = self.types.trait_capture.key.clone() else {
            return Ok(None);
        };
        let inner = cell.deref_container();
        if name.starts_with(['@', '%', '&'])
            || !matches!(inner.view(), ValueView::Nil | ValueView::Package(_))
        {
            return Ok(None);
        }
        let reflection = loan_env!(
            self,
            call_method_mut_with_values(&name, inner, "VAR", vec![])
        )?;
        Ok(Some(reflection))
    }

    /// `VarTraitCtl::CloneDescriptor`: the variable `name`, just declared from
    /// its static cell `from`, takes that cell's custom descriptor, if it has
    /// one (ADR-20492 §5.4). Its container becomes a cell of its own, holding
    /// the value the declaration gave it, so each entry of the scope hooks a
    /// fresh container, as rakudo's per-entry clone of the static Scalar does.
    // Cost: O(1): two slot reads, plus one cell allocation for a hooked one.
    pub(super) fn clone_static_descriptor(
        &mut self,
        code: &CompiledCode,
        from: &str,
        from_slot: Option<u32>,
        name: &str,
        slot: Option<u32>,
    ) {
        let Some(static_cell) = self
            .read_local_slot_or_name(code, from_slot, from)
            .filter(Value::is_container_ref)
            .or_else(|| self.get_env_with_main_alias(from))
        else {
            return;
        };
        let ValueView::ContainerRef(bound) = static_cell.view() else {
            return;
        };
        // A closure that captures the static cell after the prologue rebound
        // it (the lifted trait body binds the cell to the container the
        // parse-time trait hooked) reads it through a binding cell
        // (`Self::binding_cell_of`, #9207): the descriptor is on the container
        // at the end of that chain (#21532).
        let source = Self::value_cell_of(&bound);
        let static_value_cell = Value::container_ref(source.clone());
        if !source.may_have_side_edges() {
            return;
        }
        let Some(hook) = crate::value::cell_descriptor_hook::descriptor_hook(&source) else {
            return;
        };
        // The variable's own cell: the slot's, or the one its env binding
        // already holds (a closure's capture reads that one); never the
        // static cell it was copied from.
        let own_cell = |v: Option<Value>| {
            v.filter(|v| {
                v.is_container_ref()
                    && !v.same_binding(&static_cell)
                    && !v.same_binding(&static_value_cell)
            })
        };
        let current = self.read_local_slot_or_name(code, slot, name);
        let celled = match own_cell(current.clone())
            .or_else(|| own_cell(self.env().get(name).cloned()))
        {
            Some(cell) => cell,
            None => {
                let value = current
                    .or_else(|| self.get_env_with_main_alias(name))
                    .unwrap_or(Value::NIL)
                    .deref_container();
                Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(value)))
            }
        };
        let ValueView::ContainerRef(container) = celled.view() else {
            return;
        };
        let container = container.clone();
        // Slot and env share the one cell from here on.
        self.write_local_slot_or_name(code, slot, name, celled.clone());
        self.env_mut().insert(name.to_string(), celled);
        crate::value::cell_descriptor_hook::set_descriptor_hook(&container, hook);
    }
}
