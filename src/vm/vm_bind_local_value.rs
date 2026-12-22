//! `OpCode::BindLocalValue` (ADR-9291 D3, stage K0): the store of
//! `$t := <value>` for a plain, untyped scalar local of the routine.
//!
//! For a statement-level rebind of a `$` variable to a value with no
//! container (an `Int`, a `Str`, an instance), the general store
//! (`exec_set_local_op_store`) does four things the slot path also does:
//! it consumes the bind marks, records the name as immutable in the readonly
//! registry, seats the value in a readonly binding cell in the slot, and
//! mirrors that cell into the frame's env (a bind always does, so a closure
//! reading the name finds the new binding).
//! Everything else it does is keyed by facts that the slot path requires to
//! be absent: a name-based reader of the slot (`needs_env_sync`), `state` or
//! `our`, a binding cell a closure shares (`box_captured_lexicals`), any
//! other pending mark. When one of
//! them is present, or the value is a container, a type object, an aggregate
//! or a Pair, the op runs the general store, as the unfused
//! `ContainerizePair; SetLocal` did.

use super::*;
use crate::ast::ReadonlyKind;

impl Interpreter {
    /// Run `BindLocalValue { target }`.
    // Cost: O(1) on the slot path (one registry insert, one cell); otherwise
    // the general bind store's cost.
    pub(super) fn exec_bind_local_value_op(
        &mut self,
        code: &CompiledCode,
        target: u32,
        marks_folded: bool,
    ) -> Result<(), RuntimeError> {
        let idx = target as usize;
        // The slot path also needs a target that holds no binding cell a
        // closure shares; a reseatable own cell (checked first, as it is the
        // repeated-bind case) is never one.
        let applies = self.value_bind_applies(code, idx, marks_folded);
        if applies
            && self.own_readonly_cell_reseatable(code, idx)
            && self.refill_own_readonly_cell(code, target, marks_folded)?
        {
            return Ok(());
        }
        if !applies || Self::binding_cell_of(&self.locals[idx]).is_some() {
            if marks_folded {
                self.scalar_bind_context().set(true);
                self.rebind_context().set(true);
            }
            return self.run_general_value_bind(code, target);
        }
        let value = self.stack.pop().unwrap_or(Value::NIL);
        #[cfg(debug_assertions)]
        let expected = self.debug_general_value_bind(code, target, &value, marks_folded)?;
        let _ = self.mark_ctx.consume_for_store();
        let sym = code.locals_sym[idx];
        self.lexicals
            .mark_readonly_sym_with(sym, ReadonlyKind::Immutable);
        let bound = Self::readonly_value_binding(value, ReadonlyKind::Immutable);
        self.locals[idx] = bound.clone();
        // A bind keeps the env mirror in step even for a slot-authoritative
        // local: a closure that reads the name from this frame's env sees
        // the new binding. An env entry that is a cell another name shares
        // is replaced, not written through (#9207).
        // A plain name: `insert_sym` is `insert` without the key's intern.
        if matches!(
            self.env().get_sym(sym).map(Value::view),
            Some(ValueView::ContainerRef(_))
        ) {
            self.env_mut().insert_sym(sym, bound);
        } else {
            self.set_env_plain_lexical(code.locals[idx].as_str(), Some(sym), bound);
        }
        #[cfg(debug_assertions)]
        debug_assert!(
            expected == value_bind_outcome(&self.locals[idx], self.lexicals.readonly_kind_sym(sym)),
            "BindLocalValue: the slot path left a different binding than the general store"
        );
        Ok(())
    }

    /// Whether the slot path serves this store: see the module docs.
    // Cost: O(s + o), s = the chunk's `state` locals, o = its `our` locals
    // (both almost always empty).
    fn value_bind_applies(&self, code: &CompiledCode, idx: usize, marks_folded: bool) -> bool {
        use super::vm_value_binding as vb;
        let marks_ok = if marks_folded {
            self.mark_ctx.no_store_marks()
        } else {
            self.mark_ctx.only_scalar_rebind_marks()
        };
        if !marks_ok
            || !code.is_plain_local(idx)
            || code.needs_env_sync.get(idx).copied().unwrap_or(true)
            || code.locals_sym.get(idx).is_none()
            || code.state_locals.iter().any(|(s, _)| *s == idx)
            || code.our_locals.iter().any(|(s, _)| *s == idx)
            || self.locals.get(idx).is_none()
        {
            return false;
        }
        let Some(v) = self.stack.last() else {
            return false;
        };
        !v.is_any_pair_value()
            && vb::bind_source_has_no_container(v)
            && !vb::bind_source_is_type_object(v)
            && !vb::bind_source_is_non_scalar_container(v)
            && !vb::bind_source_is_itemized_aggregate(v)
            && vb::binding_cell_keeps_value_semantics(v)
    }

    /// The two ops `BindLocalValue` fused, run in order.
    // Cost: the general bind store's.
    fn run_general_value_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
    ) -> Result<(), RuntimeError> {
        // `ContainerizePair`: a Pair value binds a Pair with a container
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
        self.exec_set_local_op(code, target)?;
        self.publish_state_local(code, target);
        Ok(())
    }

    /// When the slot already holds an immutable readonly binding cell that
    /// only the slot and this frame's env mirror reference (an earlier
    /// `$t := <value>` of this name, never captured or bound elsewhere) and
    /// that holds a value, replace its content in place with the value on
    /// the stack: nothing else can observe the cell, so this is the same as
    /// seating a fresh one, without the allocation, the old cell's release,
    /// the env write and the registry insert (that cell's name is already
    /// recorded immutable). False, with nothing changed, when the cell is a
    /// binding cell (its content is another container, as for a name a
    /// closure captured), which the general store reseats instead.
    // Cost: O(1) (one lock).
    fn refill_own_readonly_cell(
        &mut self,
        code: &CompiledCode,
        target: u32,
        marks_folded: bool,
    ) -> Result<bool, RuntimeError> {
        let idx = target as usize;
        #[cfg(debug_assertions)]
        let expected = {
            let holds_value = matches!(
                self.locals[idx].view(),
                ValueView::ContainerRef(c) if !c
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .is_container_ref()
            );
            let Some(value) = self.stack.last().cloned().filter(|_| holds_value) else {
                return Ok(false);
            };
            self.debug_general_value_bind(code, target, &value, marks_folded)?
        };
        #[cfg(not(debug_assertions))]
        let _ = (code, marks_folded);
        let ValueView::ContainerRef(cell) = self.locals[idx].view() else {
            return Ok(false);
        };
        let mut slot = cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if slot.is_container_ref() {
            return Ok(false);
        }
        let Some(value) = self.stack.pop() else {
            return Ok(false);
        };
        let old = std::mem::replace(&mut *slot, value);
        drop(slot);
        drop(old);
        let _ = self.mark_ctx.consume_for_store();
        #[cfg(debug_assertions)]
        {
            let sym = code.locals_sym[idx];
            let got = value_bind_outcome(&self.locals[idx], self.lexicals.readonly_kind_sym(sym));
            debug_assert!(
                expected == got,
                "BindLocalValue: the refilled cell differs from the general store's binding: {expected:?} vs {got:?}"
            );
        }
        Ok(true)
    }

    /// Whether the slot holds an immutable readonly binding cell that only
    /// the slot and this frame's env mirror reference: see
    /// [`Self::refill_own_readonly_cell`].
    // Cost: O(1) (one env probe).
    fn own_readonly_cell_reseatable(&self, code: &CompiledCode, idx: usize) -> bool {
        let ValueView::ContainerRef(cell) = self.locals[idx].view() else {
            return false;
        };
        let Some(sym) = code.locals_sym.get(idx).copied() else {
            return false;
        };
        cell.readonly_kind() == Some(ReadonlyKind::Immutable)
            && crate::gc::Gc::strong_count_of(&cell) == 2
            && matches!(
                self.env().get_sym(sym).map(Value::view),
                Some(ValueView::ContainerRef(e)) if crate::gc::Gc::ptr_eq(&e, &cell)
            )
    }

    /// Debug builds: what the general store leaves (the slot's value and the
    /// name's registry verdict), run on the live state and then undone.
    // Cost: the general bind store's (debug builds only).
    #[cfg(debug_assertions)]
    fn debug_general_value_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        value: &Value,
        marks_folded: bool,
    ) -> Result<ValueBindOutcome, RuntimeError> {
        let idx = target as usize;
        let sym = code.locals_sym[idx];
        let saved_slot = self.locals[idx].clone();
        let saved_env = self.env().get_sym(sym).cloned();
        let saved_kind = self.lexicals.readonly_kind_sym(sym);
        let (flags, share) = self.mark_ctx.take_all();
        self.mark_ctx.restore_all(flags, share.clone());
        if marks_folded {
            self.scalar_bind_context().set(true);
            self.rebind_context().set(true);
        }
        self.stack.push(value.clone());
        self.run_general_value_bind(code, target)?;
        let outcome = value_bind_outcome(&self.locals[idx], self.lexicals.readonly_kind_sym(sym));
        self.locals[idx] = saved_slot;
        if let Some(e) = saved_env {
            self.env_mut().insert_sym(sym, e);
        }
        match saved_kind {
            Some(kind) => self.lexicals.mark_readonly_sym_with(sym, kind),
            None => self.lexicals.unmark_readonly_sym(sym),
        }
        self.mark_ctx.restore_all(flags, share);
        Ok(outcome)
    }
}

/// What a value bind left: the slot's value (compared by `raku` text, as
/// the slot path builds a fresh cell), its readonly kind, and the name's
/// registry verdict.
#[cfg(debug_assertions)]
#[derive(PartialEq, Eq, Debug)]
struct ValueBindOutcome {
    shape: String,
    cell_kind: Option<ReadonlyKind>,
    registry: Option<ReadonlyKind>,
}

/// The `shape` text of a bound value. An instance is compared by identity:
/// its attributes can change between the simulated general store and the
/// real one, as another thread may be running a method on it (#22969: a
/// `ParaSeq`'s worker threads advance its source iterator), so its `Debug`
/// text differs although both stores bound the same object.
#[cfg(debug_assertions)]
fn outcome_shape(v: &Value) -> String {
    match v.view() {
        ValueView::Instance { id, .. } => format!("instance#{id}"),
        _ => format!("{v:?}"),
    }
}

/// [`ValueBindOutcome`] of a slot value.
// Cost: O(n), n = the value's debug text (debug builds only).
#[cfg(debug_assertions)]
fn value_bind_outcome(v: &Value, registry: Option<ReadonlyKind>) -> ValueBindOutcome {
    let (shape, cell_kind) = match v.view() {
        ValueView::ContainerRef(c) => {
            let inner = c
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            (
                format!("cell({})", outcome_shape(&inner)),
                c.readonly_kind(),
            )
        }
        _ => (outcome_shape(v), None),
    };
    ValueBindOutcome {
        shape,
        cell_kind,
        registry,
    }
}
