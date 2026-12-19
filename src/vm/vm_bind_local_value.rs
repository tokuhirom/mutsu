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
//! `our`, a cell some other holder shares (a closure's capture, an alias),
//! any other pending mark. When one of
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
    ) -> Result<(), RuntimeError> {
        let idx = target as usize;
        if !self.value_bind_applies(code, idx) {
            return self.run_general_value_bind(code, target);
        }
        let value = self.stack.pop().unwrap_or(Value::NIL);
        #[cfg(debug_assertions)]
        let expected = self.debug_general_value_bind(code, target, &value)?;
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
        let name = code.locals[idx].as_str();
        if matches!(
            self.env().get(name).map(Value::view),
            Some(ValueView::ContainerRef(_))
        ) {
            self.env_mut().insert(name.to_string(), bound);
        } else {
            self.set_env_plain_lexical(name, Some(sym), bound);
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
    fn value_bind_applies(&self, code: &CompiledCode, idx: usize) -> bool {
        use super::vm_value_binding as vb;
        if !self.mark_ctx.only_scalar_rebind_marks()
            || !code.is_plain_local(idx)
            || code.needs_env_sync.get(idx).copied().unwrap_or(true)
            || code.locals_sym.get(idx).is_none()
            || code.state_locals.iter().any(|(s, _)| *s == idx)
            || code.our_locals.iter().any(|(s, _)| *s == idx)
            || self.locals.get(idx).is_none_or(|v| {
                // A cell another holder shares (a closure that captured the
                // variable, an alias bound to it) is the general store's: it
                // decides whether the new binding goes into that cell.
                matches!(v.view(), ValueView::ContainerRef(c) if crate::gc::Gc::strong_count_of(&c) > 1)
            })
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

    /// Debug builds: what the general store leaves (the slot's value and the
    /// name's registry verdict), run on the live state and then undone.
    // Cost: the general bind store's (debug builds only).
    #[cfg(debug_assertions)]
    fn debug_general_value_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        value: &Value,
    ) -> Result<ValueBindOutcome, RuntimeError> {
        let idx = target as usize;
        let sym = code.locals_sym[idx];
        let saved_slot = self.locals[idx].clone();
        let saved_kind = self.lexicals.readonly_kind_sym(sym);
        let (flags, share) = self.mark_ctx.take_all();
        self.mark_ctx.restore_all(flags, share.clone());
        self.stack.push(value.clone());
        self.run_general_value_bind(code, target)?;
        let outcome = value_bind_outcome(&self.locals[idx], self.lexicals.readonly_kind_sym(sym));
        self.locals[idx] = saved_slot;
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
            (format!("cell({inner:?})"), c.readonly_kind())
        }
        _ => (format!("{v:?}"), None),
    };
    ValueBindOutcome {
        shape,
        cell_kind,
        registry,
    }
}
