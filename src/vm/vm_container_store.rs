//! Checked writes through a shared scalar or element container.

use super::*;

impl Interpreter {
    /// The element type check of a store into a typed `Array` / `Hash` that
    /// an expression computed (`T.new.h<a> = v`, `f()[0] = v`), whose
    /// declared element type `value_type` the container carries (#22483). The
    /// container has no variable name here, so a refusal reads "in
    /// assignment" unless the container carries a descriptor name, as
    /// rakudo's anonymous `Hash[Int].new<a> = "x"` does. Answers the value to
    /// store, which a coercion type converts.
    // Cost: O(1) plus the type check of `val` against `value_type`.
    pub(crate) fn checked_computed_element(
        &mut self,
        value_type: Option<&str>,
        container: Option<&Value>,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(ty) = value_type else {
            return Ok(val);
        };
        if matches!(ty, "" | "Any" | "Mu") || val.is_nil() {
            return Ok(val);
        }
        if self.declared_type_accepts(ty, &val)? {
            return self.coerced_element(ty, val);
        }
        Err(self.element_refusal(container, None, ty, &val, false, None))
    }

    /// The error for `val`, which `container` (of element type `ty`) does not
    /// take as an element. A store blames the variable the container was
    /// declared as, else `var_name`, the variable subscripted, when that is an
    /// `@` or `%` one; a `:=` is refused by the method that would bind. `index`
    /// is the one position a store of a single element writes.
    // Cost: O(v), v = env bindings searched for the container's name.
    pub(super) fn element_refusal(
        &mut self,
        container: Option<&Value>,
        var_name: Option<&str>,
        ty: &str,
        val: &Value,
        bind: bool,
        index: Option<&Value>,
    ) -> RuntimeError {
        let container = container.map(Value::deref_container);
        let container = container.as_ref().map(Value::descalarize);
        if !bind && !matches!(container.map(Value::view), Some(ValueView::Hash(_))) {
            let index = index
                .and_then(crate::vm::vm_var_multidim_helpers::index_to_usize)
                .filter(|_| {
                    container.is_none_or(|array| {
                        crate::runtime::utils::shaped_array_shape(array).is_none()
                    })
                });
            if let Some(refusal) = self.native_element_refusal(ty, val, index) {
                return refusal;
            }
        }
        if bind {
            return match container.map(Value::view) {
                Some(ValueView::Array(..)) => self.bind_pos_refusal(container, val),
                _ => self.typecheck_binding_parameter_failure("value", ty, val),
            };
        }
        let owner = match container.map(Value::view) {
            Some(ValueView::Array(items, _)) => match &items.descriptor_name {
                Some(name) => Some(name.to_string()),
                None => Some(self.array_binding_name(&items)),
            },
            Some(ValueView::Hash(map)) => match &map.descriptor_name {
                Some(name) => Some(name.to_string()),
                None => Some(self.hash_binding_name(&map)),
            },
            _ => None,
        };
        let aggregate = |name: &&str| name.starts_with(['@', '%']);
        match owner
            .as_deref()
            .filter(aggregate)
            .or(var_name.filter(aggregate))
        {
            Some(name) => self.type_check_element_failure(name, ty, val),
            None => self.typecheck_assignment_failure(ty, val, None),
        }
    }

    /// No `BIND-POS` candidate of the typed array `container` takes `val`.
    // Cost: O(1) plus the message's length.
    fn bind_pos_refusal(&self, container: Option<&Value>, val: &Value) -> RuntimeError {
        let array = match container.and_then(|c| self.bound_container_element_constraint(Some(c))) {
            Some(ty) => format!("Array[{ty}]"),
            None => "Array".to_string(),
        };
        let val = &val.deref_container();
        let val = val.descalarize();
        let smiley = if !crate::runtime::types::value_is_defined(val) {
            "U"
        } else {
            "D"
        };
        let got = crate::value::types::what_type_name(val);
        RuntimeError::typed_msg(
            "X::Multi::NoMatch",
            format!(
                "Cannot resolve caller BIND-POS({array}:D: Int:D, {got}:{smiley}); none of \
                 these signatures matches:"
            ),
        )
    }

    /// Refuse to bind `val` as an element of a typed `container` that does
    /// not take it (`%h<a>[1] := "x"` where `%h<a>` is an `Array[Int]`).
    /// `Some` is what a coercion element type binds in place of `val`.
    // Cost: O(1) for an untyped container; else one type check, plus the
    // coercion.
    pub(crate) fn check_bound_element(
        &mut self,
        container: &Value,
        val: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let inner = container.deref_container();
        let Some(ty) = self.bound_container_element_constraint(Some(inner.descalarize())) else {
            return Ok(None);
        };
        let bound = val.deref_container();
        if self.declared_type_accepts(&ty, &bound)? {
            return self.coerced_bound_element(&ty, &bound);
        }
        Err(self.element_refusal(Some(container), None, &ty, &bound, true, None))
    }

    /// What `:=` binds to an element of type `ty` in place of `val`, which
    /// `ty` accepts: a coercion type binds the converted value itself, no
    /// longer an alias of the source (`my Int() @a; @a[0] := $str`). `None`
    /// when `val` is of the target type already and is bound as it is.
    // Cost: O(n) in the type's name, plus the coercion.
    pub(super) fn coerced_bound_element(
        &mut self,
        ty: &str,
        val: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(coercion) = self.types.coercion_of(ty) else {
            return Ok(None);
        };
        let Some((target, _)) = crate::type_smiley::split_coercion(&coercion) else {
            return Ok(None);
        };
        let val = val.deref_container();
        if self.declared_type_accepts(target, &val)? {
            return Ok(None);
        }
        self.coerced_element(ty, val).map(Some)
    }

    /// The element a container of element type `ty` stores for `val`, which
    /// `ty` accepts: a coercion type (`Array[Int()]`) converts it, a native one
    /// takes the number or string in it.
    // Cost: O(1), plus the coercion.
    pub(crate) fn coerced_element(&mut self, ty: &str, val: Value) -> Result<Value, RuntimeError> {
        if val.is_nil() {
            return Ok(val);
        }
        let Some(coercion) = self.types.coercion_of(ty) else {
            return Ok(self
                .types
                .native_value_in_object(ty, val.descalarize())
                .unwrap_or(val));
        };
        // An element is stored itemized; the coercion is of the value itself.
        self.coerced_item(&coercion, val.descalarize().clone().deitemize_element())
    }

    /// `val` converted to `constraint` as a scalar container holds it: a
    /// conversion that builds an Array or a Hash (`my Array() $x`) is one item.
    // Cost: O(1), plus the coercion.
    pub(crate) fn coerced_item(
        &mut self,
        constraint: &str,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let coerced = loan_env!(self, try_coerce_value_for_constraint(constraint, val))?;
        Ok(
            if crate::type_smiley::split_coercion(constraint).is_some() {
                Self::itemize_value_for_element_store(coerced)
            } else {
                coerced
            },
        )
    }

    /// `container` with its elements converted by the coercion type `ty`; any
    /// other type leaves it alone.
    // Cost: O(1) for a type that is no coercion; else O(n) coercions, n =
    // elements.
    pub(crate) fn coerce_container_elements(
        &mut self,
        ty: &str,
        container: Value,
    ) -> Result<Value, RuntimeError> {
        if self.types.coercion_of(ty).is_none() {
            return Ok(container);
        }
        Ok(match container.view() {
            ValueView::Array(items, kind) if !kind.is_shaped() => {
                let mut data = (**items).clone();
                for (i, item) in items.iter().enumerate() {
                    let coerced = self.coerced_element(ty, item.deref_container())?;
                    data.replace_elem_raw(i, coerced);
                }
                Value::array_with_kind(crate::gc::Gc::new(data), kind)
            }
            ValueView::Hash(map) => {
                let mut data = (**map).clone();
                for value in data.map.values_mut() {
                    *value = self.coerced_element(ty, value.deref_container())?;
                }
                Value::hash_with_data(crate::gc::Gc::new(data))
            }
            _ => container,
        })
    }

    /// [`Self::coerced_element`] for each of `values`, in the width of a native
    /// element type (`300` is `44` in an `int8` array).
    // Cost: O(1) for a type that is neither native nor a coercion; else O(v)
    // conversions, v = values.
    pub(crate) fn coerced_elements(
        &mut self,
        ty: &str,
        values: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if ty.starts_with(|c: char| c.is_ascii_lowercase()) {
            return values
                .into_iter()
                .map(|value| Self::wrap_native_int_by_constraint(ty, value))
                .collect();
        }
        if self.types.coercion_of(ty).is_none() {
            return Ok(values);
        }
        values
            .into_iter()
            .map(|value| self.coerced_element(ty, value))
            .collect()
    }

    /// [`Self::unit_scope_lexical_write`] for a `SetGlobal` store: a value
    /// written to a compunit lexical's cell from one of its routines goes by
    /// that cell's checks and custom descriptor first (ADR-20492, #21329), as a
    /// store from the declaring frame does. With `as_is`, a rebind or a value that
    /// is converted already, nothing is checked.
    // Cost: O(1) plus [`Self::coerce_container_cell_store`] for a celled store.
    pub(super) fn unit_scope_lexical_checked_write(
        &mut self,
        name: &str,
        name_sym: Symbol,
        val: &Value,
        as_is: bool,
    ) -> Result<bool, RuntimeError> {
        let checked = match self.unit_lexical_slot(name, Some(name_sym)) {
            Some(slot) if !as_is && !val.is_container_ref() => match slot.view() {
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
            let val = self.settle_weight(&weight.source.deref_container(), val)?;
            Self::quanthash_set_weight_in_cell(&weight.source, &weight.key, &val)?;
            return Ok(val);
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
            // A cell that stands for an element of a typed container that
            // does not exist yet (`my Array of Int @a; my $l = (@a[0][0], 1)`):
            // the containers on its way are made here, under their types.
            if let Some(held) = cell.try_load()
                && held.is_missing_element()
                && let Some(terminal) = self.entry_terminal(&held)?
                && let Some((ty, owner)) = terminal.element_constraint()
            {
                let element = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
                crate::value::register_element_constraint(&element, &ty, &owner);
                return self.coerce_container_cell_store(&element, val);
            }
            return Ok(val);
        };
        if !matches!(c.ty.as_str(), "" | "Any" | "Mu")
            && let Some(refused) = self.types.native_store_unbox_refusal(&c.ty, &val)
        {
            return Err(refused);
        }
        let val = match self.types.coercion_of(&c.ty) {
            Some(coercion) if !val.is_nil() => {
                let failed = crate::value::failure_class::is_failure_value(&val);
                // `Int(Str)` takes a Str or an Int, nothing else.
                if !failed && !self.declared_type_accepts(&coercion, &val)? {
                    return Err(self.cell_store_refusal(cell, &c, &val));
                }
                let coerced = self.coerced_item(&coercion, val)?;
                // `my Int(Str) $x = 'q'` holds the Failure the coercion answered.
                if !failed && crate::value::failure_class::is_failure_value(&coerced) {
                    return Ok(coerced);
                }
                coerced
            }
            _ => val,
        };
        let val = self
            .types
            .native_value_in_object(&c.ty, &val)
            .unwrap_or(val);
        // Type-check before narrowing: a user `subset int8 of Int where ...`
        // shares its name with a native width, and wrapping first would turn
        // an out-of-range value into an in-range one that then passes (the
        // native check accepts any `Int`, so the order is free for natives).
        if !matches!(c.ty.as_str(), "Any" | "Mu")
            && !val.is_nil()
            && !self.declared_type_accepts(&c.ty, &val)?
        {
            // A native slot is written through a reference, which unboxes.
            if let Some(refusal) = self.native_element_refusal(&c.ty, &val, None) {
                return Err(refusal);
            }
            return Err(self.cell_store_refusal(cell, &c, &val));
        }
        if let Some(check) = &c.where_check
            && !val.is_nil()
        {
            let scope = crate::runtime::AttrWhereScope {
                unit: check.unit,
                package: check.package,
            };
            if !self.check_attribute_where_constraint(&check.pred, &val, scope)? {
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

    /// The `X::TypeCheck::Assignment` for storing `val` into a cell with the
    /// constraint `c`. An ELEMENT's cell blames the container, exactly as a
    /// direct `@a[0] = v` store does ("Type check failed for an element of
    /// @a"); a plain typed scalar's cell keeps the assignment wording.
    // Cost: O(1) plus the `.raku` of `val`.
    fn cell_store_refusal(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        c: &crate::value::CellConstraint,
        val: &Value,
    ) -> RuntimeError {
        match &c.element_of {
            Some(owner) => self.type_check_element_failure(owner, &c.ty, val),
            // `assign_to` is the name the cell was promoted from, so a write
            // arriving through an alias or from another frame still reads
            // "in assignment to $a" like rakudo's descriptor-carried wording.
            None => {
                let named = c.assign_to.clone().or_else(|| {
                    let name = cell.descriptor_name()?;
                    Some(name.as_str().to_owned())
                });
                self.typecheck_assignment_failure(&c.ty, val, named.as_deref())
            }
        }
    }
}
