//! `OpCode::BindLocalScalar` (ADR-9291 D3): `$t := $u` between two plain,
//! untyped scalar locals of the routine.
//!
//! The general bind store (`exec_set_local_op_store`) resolves both names
//! through the env, the unit-lexical world and the alias tables, and mirrors
//! the result into every by-name home the two variables could have. When
//! neither slot has a name-based reader (`CompiledCode::needs_env_sync`), the
//! slots are the variables' only homes. If the source slot already holds its
//! cell, the bind is then: put that cell into the target slot, which is what
//! the general store leaves there. Anything else, the first bind of a source
//! that still holds a plain value included, runs the six ops the compiler
//! fused, so that store keeps deciding everything it decides.

use super::*;

impl Interpreter {
    /// Run `BindLocalScalar { target, source, name_idx }`.
    // Cost: O(1) on the slot path (two slot reads, one cell clone); otherwise
    // the general bind store's cost.
    pub(super) fn exec_bind_local_scalar_op(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if let Some(cell) = self.slot_bindable_cell(code, target as usize, source as usize) {
            #[cfg(debug_assertions)]
            self.debug_check_slot_bind(code, target, source, name_idx, &cell)?;
            self.locals[target as usize] = cell;
            return Ok(());
        }
        self.run_general_local_bind(code, target, source, name_idx)
    }

    /// The container the source slot binds through to, when the slot path
    /// applies: neither slot has a name-based reader, neither is `state` or
    /// `our`, and the source holds a cell (its binding cell, if any, is
    /// bound through, as the general store does).
    // Cost: O(s + o), s = the chunk's `state` locals, o = its `our` locals
    // (both almost always empty).
    fn slot_bindable_cell(
        &self,
        code: &CompiledCode,
        target: usize,
        source: usize,
    ) -> Option<Value> {
        let synced = |i: usize| code.needs_env_sync.get(i).copied().unwrap_or(true);
        if synced(target)
            || synced(source)
            || code
                .state_locals
                .iter()
                .any(|(s, _)| *s == target || *s == source)
            || code
                .our_locals
                .iter()
                .any(|(s, _)| *s == target || *s == source)
        {
            return None;
        }
        let held = self.locals.get(source)?;
        if !held.is_container_ref() {
            return None;
        }
        let cell = super::vm_var_assign_set_local::innermost_container(held.clone());
        cell.is_container_ref().then_some(cell)
    }

    /// The six ops `BindLocalScalar` fused, run in order.
    // Cost: the general bind store's.
    fn run_general_local_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        self.scalar_bind_context().set(true);
        self.rebind_context().set(true);
        self.exec_get_local_op(code, source)?;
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
        self.exec_wrap_var_ref_op_fetching(code, name_idx, source, false, false, false)?;
        self.exec_set_local_op(code, target)?;
        self.publish_state_local(code, target);
        Ok(())
    }

    /// Debug builds: the general store, run on a scratch copy of the two
    /// slots, must leave the same cell in the target slot as the slot path.
    // Cost: the general bind store's (debug builds only).
    #[cfg(debug_assertions)]
    fn debug_check_slot_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: u32,
        cell: &Value,
    ) -> Result<(), RuntimeError> {
        let saved_target = self.locals[target as usize].clone();
        let saved_source = self.locals[source as usize].clone();
        self.run_general_local_bind(code, target, source, name_idx)?;
        let general = self.locals[target as usize].clone();
        let same = match (general.view(), cell.view()) {
            (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) => {
                crate::gc::Gc::ptr_eq(&a, &b)
            }
            _ => false,
        };
        debug_assert!(
            same,
            "BindLocalScalar: the slot path bound a different cell than the general store"
        );
        self.locals[target as usize] = saved_target;
        self.locals[source as usize] = saved_source;
        Ok(())
    }
}
