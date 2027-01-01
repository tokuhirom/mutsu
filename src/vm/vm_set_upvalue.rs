//! `SetUpvalue`: a closure's `$x = <scalar>` to a captured plain scalar,
//! written through the shared cell its upvalue array froze (ADR-18244 stage
//! B, #18274).
//!
//! A closure that assigns an outer `my $x` compiled the store to
//! `SetGlobal("x")`, which resolves the name on every execution and walks
//! the whole by-name store cascade (~3.5k instructions) to reach the one
//! branch that matters for it: the write through the `ContainerRef` cell the
//! creator boxed the variable into when the closure captured it. The
//! upvalue array (`capture_upvalues`) freezes exactly that cell, the same one
//! the closure's env binds the name to, so `compute_upvalues` rewrites such a
//! store to `SetUpvalue { index, name_idx }` and this lane writes the cell
//! directly.
//!
//! The lane answers only the stores whose by-name path would come down to
//! that write, asked of the same predicates the slot-cell store lane
//! (`vm_cell_scalar_store.rs`) asks, plus the by-name path's own readonly
//! check. Anything else returns `Ok(false)` with nothing consumed, and the
//! dispatch arm runs the store as `SetGlobal(name_idx)`.
use super::vm_cell_scalar_store::is_inert_cell_payload;
use super::*;

impl Interpreter {
    /// Store the value on top of the stack through the cell upvalue `index`
    /// holds, when the by-name store of `name_idx` would do exactly that.
    ///
    /// Declines (`Ok(false)`, the stack untouched) when:
    /// - the upvalue array is not this closure's, or the entry is not a
    ///   plain (non-itemized) cell holding a plain scalar;
    /// - a store mark is pending (a bind, a declaration, an array share);
    /// - the payload is not inert (`is_inert_cell_payload`: an aggregate, a
    ///   Proxy to fetch, a lazy value, `Nil` and its default);
    /// - the name may carry by-name metadata the cascade acts on: an
    ///   escaping `our` capture, a package `our` scalar, a pending alias
    ///   bind, an atomic variable, a type the value is not exactly of, a
    ///   sigilless alias or
    ///   readonly marker, a recorded alias of the name, fatal mode.
    // Cost: O(1).
    pub(super) fn exec_set_upvalue_cell_store(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
    ) -> Result<bool, RuntimeError> {
        // A frame that did not install this closure's upvalue array (a
        // control handler, a phaser) may still see another closure's.
        if self.upvalues.len() != code.upvalue_syms.len() {
            return Ok(false);
        }
        let sym = code.const_sym(name_idx);
        if code.upvalue_syms.get(index as usize) != Some(&sym) {
            return Ok(false);
        }
        let Some(Some(cell)) = self.upvalues.get(index as usize) else {
            return Ok(false);
        };
        let cell = cell.clone();
        self.store_captured_scalar_cell(code, &cell, name_idx, false)
    }

    /// The store half of [`Self::exec_set_upvalue_cell_store`], for any cell
    /// the caller knows to be the running frame's binding of `name_idx`: a
    /// closure's upvalue, or the cell a routine-nested sub selected at call
    /// entry (`vm_lexsub_free_store`). Declines for the conditions listed
    /// there. With `keep`, the stored value stays on the stack, as the value of
    /// an assignment expression.
    // Cost: O(1).
    pub(super) fn store_captured_scalar_cell(
        &mut self,
        code: &CompiledCode,
        cell: &Value,
        name_idx: u32,
        keep: bool,
    ) -> Result<bool, RuntimeError> {
        let sym = code.const_sym(name_idx);
        if cell.container_ref_is_itemized() {
            return Ok(false);
        }
        let ValueView::ContainerRef(arc) = cell.view() else {
            return Ok(false);
        };
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !self.mark_ctx.store_flags_clear() {
            return Ok(false);
        }
        if !self.stack.last().is_some_and(is_inert_cell_payload) {
            return Ok(false);
        }
        // A type the name may carry is this cell's own (ADR-19693 D1) when the
        // cell records one that the value is exactly of. Any other value may
        // be coerced or refused, which the by-name store words.
        let constraint = crate::value::lookup_cell_constraint_unless_trivial(&arc);
        if !self.captured_name_is_plain_but_for_type(name, sym)
            || (crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym)
                && !(self.types.subsets_keep_core_names()
                    && constraint
                        .as_deref()
                        .is_some_and(|c| self.stack.last().is_some_and(|v| is_exactly_of(c, v)))))
        {
            return Ok(false);
        }
        let plain_content = match arc.published_value() {
            Some(inner) => inner.is_plain_scalar_store_slot(),
            None => {
                let _cross_thread =
                    crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&arc);
                arc.lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .is_plain_scalar_store_slot()
            }
        };
        if !plain_content {
            return Ok(false);
        }
        // -- committed: the by-name store's readonly check, then the write --
        // The binding the by-name check resolves the name to is this cell
        // (`free_var_nonlocal_decision`), so its decision is asked of the
        // cell directly.
        let arc = arc.clone();
        #[cfg(debug_assertions)]
        let binding = arc.clone();
        let decision = if crate::value::readonly_binding_cells_possible() {
            crate::vm::vm_check_read_only_binding::binding_chain_decision(cell.clone())
        } else {
            None
        };
        match decision {
            Some(crate::vm::vm_check_read_only::FreeVarBinding::Readonly(kind, bound)) => {
                return Err(crate::vm::vm_check_read_only::readonly_binding_error(
                    kind, &bound,
                ));
            }
            Some(crate::vm::vm_check_read_only::FreeVarBinding::Writable) => {}
            None => self.check_readonly_for_modify_sym(name, sym)?,
        }
        #[cfg(debug_assertions)]
        self.debug_assert_upvalue_cell_is_binding(name, sym, &binding);
        let v = self.stack.pop().unwrap_or(Value::NIL);
        let v = if arc.readonly_kind().is_none() && constraint.is_none() {
            v
        } else {
            self.coerce_container_cell_store(&arc, v)?
        };
        Value::store_through_cell(&arc, &v);
        if keep {
            self.stack.push(v);
        }
        Ok(true)
    }

    /// Debug builds: the binding the by-name store would resolve `name` to,
    /// in the order `free_var_nonlocal_decision` resolves it, is the cell
    /// this lane writes.
    #[cfg(debug_assertions)]
    pub(super) fn debug_assert_upvalue_cell_is_binding(
        &self,
        name: &str,
        sym: Symbol,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
    ) {
        // A closure run without a frame of its own: the by-name readers answer
        // for the code around it.
        let Some(code) = self
            .running_code()
            .filter(|code| code.upvalue_syms.contains(&sym))
        else {
            return;
        };
        let binding = match self.unit_lexical_slot(name, Some(sym)) {
            Some(v) => Some(v.clone()),
            None => match self.our_package_scalar_cell(name) {
                Some((_, c)) => Some(Value::container_ref(c)),
                None => self
                    .package_scope_lexical_in(code, name)
                    .filter(Value::is_container_ref)
                    .or_else(|| self.env().get_sym(sym).cloned()),
            },
        };
        let same = binding.as_ref().is_some_and(
            |b| matches!(b.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, cell)),
        );
        debug_assert!(
            same,
            "captured cell store: the by-name binding of `{name}` is not the captured cell"
        );
    }
}

/// Whether `value` is of exactly the type `constraint` names, a builtin value
/// type or a class, with nothing else to check: storing it changes nothing.
// Cost: O(n), n = the length of the type's name.
pub(super) fn is_exactly_of(constraint: &crate::value::CellConstraint, value: &Value) -> bool {
    if constraint.where_check.is_some() || constraint.hook.is_some() {
        return false;
    }
    match constraint.ty.as_str() {
        "int" | "int64" => value.as_int().is_some(),
        "num" | "num64" => value.as_num().is_some(),
        "str" => value.is_str_value(),
        ty => {
            super::vm_var_assign_set_local::builtin_value_type_exact_named(ty, value)
                || value
                    .plain_instance_class()
                    .is_some_and(|class| class.with_str(|name| name == ty))
        }
    }
}
