//! Checked writes through a shared scalar or element container.

use super::*;

impl Interpreter {
    /// The element type check of a store into a typed `Array` / `Hash` that
    /// an expression computed (`T.new.h<a> = v`, `f()[0] = v`), whose
    /// declared element type `value_type` the container carries (#22483). The
    /// container has no variable name here, so a refusal reads "in
    /// assignment" unless the container carries a descriptor name, as
    /// rakudo's anonymous `Hash[Int].new<a> = "x"` does. A coercion type is
    /// left to the stores that coerce.
    // Cost: O(1) plus the type check of `val` against `value_type`.
    pub(super) fn check_computed_element_store(
        &mut self,
        value_type: Option<&str>,
        descriptor_name: Option<&str>,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(ty) = value_type else {
            return Ok(());
        };
        if matches!(ty, "" | "Any" | "Mu") || ty.ends_with(')') || val.is_nil() {
            return Ok(());
        }
        if self.declared_type_accepts(ty, val)? {
            return Ok(());
        }
        Err(match descriptor_name {
            Some(name) => self.type_check_element_failure(name, ty, val),
            None => self.typecheck_assignment_failure(ty, val, None),
        })
    }

    /// [`Self::unit_scope_lexical_write`] for a `SetGlobal` store: a value
    /// written to a compunit lexical's cell from one of its routines goes by
    /// that cell's checks and custom descriptor first (ADR-20492, #21329), as a
    /// store from the declaring frame does. A rebind is stored as it is.
    // Cost: O(1) plus [`Self::coerce_container_cell_store`] for a celled store.
    pub(super) fn unit_scope_lexical_checked_write(
        &mut self,
        name: &str,
        name_sym: Symbol,
        val: &Value,
        is_rebind: bool,
    ) -> Result<bool, RuntimeError> {
        let checked = match self.unit_lexical_slot(name, Some(name_sym)) {
            Some(slot) if !is_rebind && !val.is_container_ref() => match slot.view() {
                ValueView::ContainerRef(cell) => {
                    self.coerce_container_cell_store(&cell, val.clone())?
                }
                _ => return Ok(false),
            },
            _ => val.clone(),
        };
        Ok(self.unit_scope_lexical_write(name, Some(name_sym), &checked))
    }

    /// Prepare `val` for a write-through into a `ContainerRef` cell (`$ref = v`
    /// on a `:=`-bound typed slot — a typed rw attribute accessor bind, a
    /// `my T $` anonymous typed scalar, or a promoted array/hash element),
    /// returning the value to store. Mirrors the Pair.value enforcement in
    /// `methods_mut_method_lvalue.rs`.
    ///
    /// A native constraint coerces the value first, exactly as a direct store
    /// does (`wrap_native_int_by_constraint`): `my uint8 @u; my $q := @u[0];
    /// $q = 257` stores 1, like `@u[0] = 257` (#11233). Then the registered
    /// `of`-type is enforced.
    // Cost: O(1 + c) plus the type check of `val` against the constraint, c = binding
    // cells in front of the container (0 or 1 in practice).
    pub(crate) fn coerce_container_cell_store(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        // An element bound to a bare value (`%h.BIND-KEY($k, 42)`) has no
        // container to assign into.
        if let Some(kind) = cell.readonly_kind() {
            let bound = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            return Err(crate::vm::vm_check_read_only::readonly_binding_error(
                kind, &bound,
            ));
        }
        // A custom descriptor bound onto the cell runs the descriptor
        // protocol instead of the checks below (ADR-20492); only a cell with a
        // noted side edge can carry one.
        if cell.may_have_side_edges()
            && let Some(hook) = crate::value::cell_descriptor_hook::descriptor_hook(cell)
        {
            return self.cell_store_descriptor_hook(cell, hook, val);
        }
        // A mutable QuantHash's `.values` weight cell: the store is a weight
        // change of the QuantHash it came from (a zero weight removes the
        // key), whichever assignment path reached the cell (#20890).
        if cell.may_have_side_edges()
            && let Some(weight) = crate::value::quanthash_weight_ref(cell)
        {
            Self::quanthash_set_weight_in_cell(&weight.source, &weight.key, &val)?;
        }
        // The constraint is shared out of the lock (a reference-count bump),
        // not copied: its two `String`s cost an allocation pair per store. A
        // constraint that checks nothing (`of Any`, no `where`) is decided
        // under the lock and not taken at all.
        let Some(c) = crate::value::lookup_cell_constraint_unless_trivial(cell) else {
            // A binding cell (`binding_cell_of`, #9237) has no checks of its
            // own: the store lands in the container it holds, so that
            // container's constraint and custom descriptor decide it (#21329).
            // Read without waiting: an atomic-lane caller holds this cell's
            // slot while it stores, and such a cell is never a binding cell.
            if let Some(held) = cell.try_load()
                && let ValueView::ContainerRef(target) = held.view()
                && !held.container_ref_is_itemized()
            {
                return self.coerce_container_cell_store(&target, val);
            }
            return Ok(val);
        };
        let val = if c.ty.ends_with(')') && !val.is_nil() {
            self.try_coerce_value_for_constraint(&c.ty, val)?
        } else {
            val
        };
        // Type-check before narrowing: a user `subset int8 of Int where ...`
        // shares its name with a native width, and wrapping first would turn
        // an out-of-range value into an in-range one that then passes (the
        // native check accepts any `Int`, so the order is free for natives).
        if !matches!(c.ty.as_str(), "Any" | "Mu")
            && !val.is_nil()
            && !self.declared_type_accepts(&c.ty, &val)?
        {
            // An ELEMENT's cell blames the container, exactly as a direct
            // `@a[0] = v` store does ("Type check failed for an element of
            // @a"); a plain typed scalar's cell keeps the assignment wording.
            return Err(match &c.element_of {
                Some(owner) => self.type_check_element_failure(owner, &c.ty, &val),
                // `assign_to` is the name the cell was promoted from, so a write
                // arriving through an alias or from another frame still reads
                // "in assignment to $a" like rakudo's descriptor-carried wording.
                None => self.typecheck_assignment_failure(&c.ty, &val, c.assign_to.as_deref()),
            });
        }
        if let Some(check) = &c.where_check
            && !val.is_nil()
        {
            let scope = crate::runtime::AttrWhereScope {
                unit: check.unit,
                package: check.package,
            };
            if !self.check_attribute_where_constraint(&check.pred, &val, scope) {
                // The type with a `where` clause is an anonymous subset.
                return Err(self.typecheck_assignment_failure(
                    "<anon>",
                    &val,
                    c.assign_to.as_deref(),
                ));
            }
        }
        Self::wrap_native_int_by_constraint(&c.ty, val)
    }
}
