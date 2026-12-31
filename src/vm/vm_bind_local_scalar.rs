//! `OpCode::BindLocalScalar` (ADR-9291 D3): `$t := $u` between two plain,
//! untyped scalar locals of the routine.
//!
//! The general bind store (`exec_set_local_op_store`) resolves both names
//! through the env, the unit-lexical world and the alias tables, and mirrors
//! the result into every by-name home the two variables could have. When
//! neither slot has a name-based reader (`CompiledCode::needs_env_sync`), the
//! slots are the variables' only homes. A rebound target's slot holds a
//! binding cell (`Interpreter::binding_cell_of`), and the general store
//! rebinds by seating the source's container inside that cell
//! (`reseat_binding_cell`); any other target's slot just takes the source's
//! container. When the source holds a writable cell, the slot path does
//! exactly that and nothing else. Anything else -- a source holding a plain
//! value or a readonly binding, a readonly binding cell in the target --
//! runs the six ops the compiler fused, so that store keeps deciding
//! everything it decides.
//!
//! A `lex_free` bind (`$t := $w`, `$w` a variable the chunk does not own,
//! ADR-9291 D11) takes its source container from the variable's `GetLexFree`
//! slot, when finalize gave it one: the binding of the declaring activation
//! that slot holds for the call, served only while the op's guards hold
//! (`lex_free_slot_served`), and only for a cell with no type constraint of
//! its own. No slot (`source == u32::MAX`), an empty slot or a failed guard
//! runs the fused ops: the read (`GetGlobal`, or `GetLexFree` with a slot)
//! and a by-name `WrapVarRef`.

use super::*;

impl Interpreter {
    /// Run `BindLocalScalar { target, source, name_idx, lex_free }`.
    // Cost: O(1) on the slot path (two slot reads, one cell write; a
    // `lex_free` source adds the `GetLexFree` guards, O(l), l = running
    // `for` parameter names); otherwise the general bind store's cost.
    pub(super) fn exec_bind_local_scalar_op(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
        lex_free: bool,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        let parts = if lex_free {
            self.lex_free_source_served(code, source, name_idx)
                .then(|| {
                    self.slot_bind_parts(code, target as usize, source as usize, Some(name_idx))
                })
                .flatten()
        } else {
            self.slot_bind_parts(code, target as usize, source as usize, None)
        };
        let Some((binding, container)) = parts else {
            return self.run_general_local_bind(code, target, source, name_idx, lex_free, ip);
        };
        #[cfg(debug_assertions)]
        let expected =
            self.debug_general_bind_outcome(code, target, source, name_idx, lex_free, ip)?;
        match binding {
            Some(binding) => seat_writable(&binding, container),
            None => self.locals[target as usize] = container,
        }
        #[cfg(debug_assertions)]
        debug_assert!(
            expected == bind_outcome(&self.locals[target as usize]),
            "BindLocalScalar: the slot path left a different binding than the general store"
        );
        Ok(())
    }

    /// The target's binding cell, if it holds one, and the source's
    /// container, when the slot path applies: neither slot has a name-based
    /// reader, neither is `state` or `our`, a binding cell the target holds
    /// is writable, and the source holds a writable container (its binding
    /// cell, if any, is bound through, as the general store does).
    ///
    /// A target with no binding cell has not been captured by a closure: a
    /// capture of a rebound slot (`CompiledCode::rebound_slots`) always gives
    /// it one (`box_captured_lexicals`). The general store then leaves the
    /// source's container itself in the slot.
    // Cost: O(s + o), s = the chunk's `state` locals, o = its `our` locals
    // (both almost always empty).
    ///
    /// For a `lex_free` source (`lex_free_name` its name constant), the
    /// source slot is the `GetLexFree` slot: no env mirror, its readonly
    /// verdict is under the variable's own name, and its cell must carry no
    /// type constraint.
    fn slot_bind_parts(
        &self,
        code: &CompiledCode,
        target: usize,
        source: usize,
        lex_free_name: Option<u32>,
    ) -> Option<(Option<crate::gc::Gc<crate::value::ContainerCell>>, Value)> {
        let synced = |i: usize| code.needs_env_sync.get(i).copied().unwrap_or(true);
        let hit = |s: usize| s == target || s == source;
        if synced(target)
            || (lex_free_name.is_none() && synced(source))
            || code.state_locals.iter().any(|(s, _)| hit(*s))
            || code.our_locals.iter().any(|(s, _)| hit(*s))
        {
            return None;
        }
        // The readonly registry (keyed by the bare name) records the verdict
        // of the variable's current binding: after `$t := 5` it says `$t` is
        // immutable, and the general store's container rebind clears that.
        // The slot path writes no registry entry, so either name having one
        // sends the bind to the general store.
        if !self.lexicals.no_readonly_vars() {
            let registered = |i: usize| {
                code.locals_sym
                    .get(i)
                    .is_none_or(|&sym| self.lexicals.is_readonly_sym(sym))
            };
            let source_registered = match lex_free_name {
                Some(n) => self.lexicals.is_readonly_sym(code.const_sym(n)),
                None => registered(source),
            };
            if registered(target) || source_registered {
                return None;
            }
        }
        let binding = Self::binding_cell_of(self.locals.get(target)?);
        if binding
            .as_ref()
            .is_some_and(|b| b.readonly_kind().is_some())
        {
            return None;
        }
        let held = self.locals.get(source)?;
        if !held.is_container_ref() {
            return None;
        }
        let container = super::vm_var_assign_set_local::innermost_container(held.clone());
        let writable = match container.view() {
            ValueView::ContainerRef(c) => {
                c.readonly_kind().is_none()
                    && (lex_free_name.is_none()
                        || crate::value::lookup_container_constraint(&c).is_none())
                    && !binding
                        .as_ref()
                        .is_some_and(|b| crate::gc::Gc::ptr_eq(&c, b))
            }
            _ => false,
        };
        writable.then_some((binding, container))
    }

    /// Whether a `lex_free` bind's `GetLexFree` slot serves its binding now.
    // Cost: as `lex_free_slot_served`.
    fn lex_free_source_served(&self, code: &CompiledCode, source: u32, name_idx: u32) -> bool {
        self.lex_free_slot_served(code, source, name_idx, crate::opcode::LexFreeKind::Scalar)
    }

    /// The six ops `BindLocalScalar` fused, run in order.
    // Cost: the general bind store's.
    fn run_general_local_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
        lex_free: bool,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        self.scalar_bind_context().set(true);
        self.rebind_context().set(true);
        if lex_free {
            // The read looks at the op at its `ip` (this bind, neither
            // `GetGlobal` form) and steps it; the caller steps the bind.
            let mut scratch = ip;
            if source == u32::MAX {
                // No `GetLexFree` slot: the `GetGlobal` the compiler fused.
                self.exec_get_global_op(code, name_idx, &mut scratch)?;
            } else {
                self.exec_get_lex_free_op(
                    code,
                    source,
                    name_idx,
                    crate::opcode::LexFreeKind::Scalar,
                    &mut scratch,
                )?;
            }
        } else {
            self.exec_get_local_op(code, source)?;
        }
        // `ContainerizePair`: a Pair source binds a Pair with a container
        // value, as the unfused sequence does.
        if let Some(val) = self.stack.pop() {
            let val = if val.is_any_pair_value()
                && let ValueView::Pair(k, v) = val.view()
            {
                Value::value_pair(Value::str(k.clone()), v.clone())
            } else {
                val
            };
            self.stack.push(val);
        }
        let wrap_slot = if lex_free { u32::MAX } else { source };
        if let Some(cell) = lex_free
            .then(|| self.outer_store_bind_source(code, name_idx))
            .flatten()
        {
            self.stack.pop();
            self.stack.push(cell);
        } else {
            self.exec_wrap_var_ref_op_fetching(
                code,
                (name_idx, wrap_slot, u32::MAX),
                false,
                false,
                false,
            )?;
        }
        self.exec_set_local_op(code, target)?;
        self.publish_state_local(code, target);
        Ok(())
    }

    /// Debug builds: what the general store leaves in the target slot, run
    /// on the live slots and then undone (the slots, and the content and
    /// decision of the target's binding cell, which the store reseats in
    /// place).
    // Cost: the general bind store's (debug builds only).
    #[cfg(debug_assertions)]
    fn debug_general_bind_outcome(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
        lex_free: bool,
        ip: usize,
    ) -> Result<BindOutcome, RuntimeError> {
        let saved_target = self.locals[target as usize].clone();
        let saved_source = self.locals[source as usize].clone();
        let binding = Self::binding_cell_of(&saved_target);
        let saved_cell = binding.as_ref().map(|b| {
            let content = b
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            (b.clone(), content, b.binding_decision())
        });
        self.run_general_local_bind(code, target, source, name_idx, lex_free, ip)?;
        let outcome = bind_outcome(&self.locals[target as usize]);
        // The slot path writes no readonly registry entry, so the general
        // store must not have written one either.
        debug_assert!(
            code.locals_sym
                .get(target as usize)
                .is_some_and(|&sym| !self.lexicals.is_readonly_sym(sym)),
            "BindLocalScalar: the general store left a readonly verdict the slot path would not"
        );
        if let Some((b, content, decision)) = saved_cell {
            *b.lock().unwrap_or_else(std::sync::PoisonError::into_inner) = content;
            match decision {
                Some(kind) => b.set_binding_decision(kind),
                None => b.set_binding_decision(None),
            }
        }
        self.locals[target as usize] = saved_target;
        self.locals[source as usize] = saved_source;
        Ok(outcome)
    }
}

/// Seat `container` inside the binding cell `binding` as a writable binding,
/// as `seat_in_binding_cell` does for a container source with no readonly
/// verdict.
// Cost: O(1).
fn seat_writable(binding: &crate::gc::Gc<crate::value::ContainerCell>, container: Value) {
    binding.set_binding_decision(None);
    *binding
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = container;
}

/// What a scalar bind left in a slot, compared by identity: the slot's cell,
/// the container at the end of its chain and the cell's readonly verdict.
#[cfg(debug_assertions)]
#[derive(PartialEq, Eq, Debug)]
struct BindOutcome {
    slot_cell: usize,
    innermost: usize,
    readonly: Option<crate::ast::ReadonlyKind>,
}

/// [`BindOutcome`] of a slot value.
// Cost: O(c), c = binding cells chained in the slot.
#[cfg(debug_assertions)]
fn bind_outcome(v: &Value) -> BindOutcome {
    let addr = |v: &Value| match v.view() {
        ValueView::ContainerRef(c) => crate::gc::Gc::as_ptr(&c) as usize,
        _ => 0,
    };
    let readonly = match v.view() {
        ValueView::ContainerRef(c) => c.readonly_kind(),
        _ => None,
    };
    BindOutcome {
        slot_cell: addr(v),
        innermost: addr(&super::vm_var_assign_set_local::innermost_container(
            v.clone(),
        )),
        readonly,
    }
}
