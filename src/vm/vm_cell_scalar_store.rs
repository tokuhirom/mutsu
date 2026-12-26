//! The plain `$x = <scalar>` store into a slot that holds its variable's own
//! `ContainerRef` cell (#7573).
//!
//! A `state $x` (named or the anonymous `$`) and a scalar a closure captured
//! both live in a cell, and the slot holds that cell. The scalar-store fast
//! path (`exec_set_local_scalar_fast`) only serves a slot holding a plain
//! value, so every such store ran the whole `exec_set_local_op_inner`
//! cascade -- ~2,200 instructions to reach the one branch that matters for it,
//! the write through the cell. `sub foo { $ = 42 }; for ^N { $ = foo }`
//! (roast S04-declarations/state.t) paid that twice per iteration.
//!
//! [`Interpreter::exec_set_local_cell_scalar_fast`] answers that store with
//! the same decisions the cascade makes for it, asked of the same predicates
//! the plain fast path asks, and declines everything else.
use super::*;

impl Interpreter {
    /// `SetLocal`'s store into a slot holding a plain (non-itemized)
    /// `ContainerRef` cell, for an inert scalar payload: write the value
    /// through the cell, exactly as the general store's "write through
    /// ContainerRef" branch does, without the cascade that precedes it.
    ///
    /// Returns `Ok(false)`, having consumed nothing, whenever any of the
    /// cascade's earlier branches could act on this store:
    /// - a pending bind/declaration/constant flavour, or any metadata lane the
    ///   plain fast path also refuses (the shared
    ///   `set_local_scalar_metadata_lanes_clear` list);
    /// - a type constraint the slot's name might carry (the cell's own
    ///   constraint is checked by `coerce_container_cell_store`, as the
    ///   cascade does);
    /// - a payload that is not inert ([`is_inert_cell_payload`]: an aggregate to itemize, a Proxy to
    ///   fetch, a lazy value, `Nil` and its default);
    /// - an itemized holder (an `=` value share, replaced rather than written
    ///   through), or a cell whose content is itself a cell, Proxy or deferred
    ///   hash entry (the nested-alias and `STORE` branches);
    /// - a same-named cell or Proxy in this frame's env overlay that the
    ///   cascade would adopt.
    // Cost: O(1).
    pub(super) fn exec_set_local_cell_scalar_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<bool, RuntimeError> {
        let idx = idx as usize;
        let Some(desc) = cell_scalar_store_desc(code, idx) else {
            return Ok(false);
        };
        if !self.mark_ctx.store_flags_clear() {
            return Ok(false);
        }
        // A native slot (`my int $i`) a `:=` alias boxed keeps its type on
        // the cell (#22399), whose own constraint check below answers it.
        // Any other possible constraint may be the name's alone.
        let native = match code.declared_constraint(idx) {
            _ if !crate::vm::vm_var_assign_set_local::slot_type_constraint_possible(code, idx) => {
                None
            }
            crate::binding_desc::DeclaredConstraint::NativeInt => Some(["int", "int64"]),
            crate::binding_desc::DeclaredConstraint::NativeNum => Some(["num", "num64"]),
            crate::binding_desc::DeclaredConstraint::NativeStr => Some(["str", "str"]),
            // `$x is copy`, `my Int $x`: the slot's own baked constraint, which
            // this very value satisfies unchanged. What the cell records is
            // checked below as for an untyped slot.
            crate::binding_desc::DeclaredConstraint::NonNative
                if self
                    .stack
                    .last()
                    .is_some_and(|v| self.native_typed_store_is_identity(code, idx, v)) =>
            {
                None
            }
            _ => return Ok(false),
        };
        if !self.stack.last().is_some_and(is_inert_cell_payload) {
            return Ok(false);
        }
        let Some(slot) = self.locals.get(idx) else {
            return Ok(false);
        };
        if slot.container_ref_is_itemized() {
            return Ok(false);
        }
        let ValueView::ContainerRef(arc) = slot.view() else {
            return Ok(false);
        };
        if let Some(names) = native
            && !crate::value::lookup_cell_constraint_unless_trivial(&arc).is_some_and(|c| {
                names.contains(&c.ty.as_str()) && c.where_check.is_none() && c.hook.is_none()
            })
        {
            return Ok(false);
        }
        // A tag probe of the content in place, under the locks `load` takes,
        // without `load`'s clone and release.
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
        // The metadata lanes, asked once the cell is known to hold a plain
        // scalar, which settles their bound-slice lane without a second deref.
        if !plain_content || !self.set_local_plain_cell_metadata_lanes_clear(code, idx, desc) {
            return Ok(false);
        }
        // The overlay probe of the plain fast path, for the same reason -- with
        // one difference: `StateVarInit` mirrors the variable's cell into the
        // overlay, and adopting the very cell the slot already holds changes
        // nothing, so only a DIFFERENT cell, or a Proxy, declines.
        let overlay_hit = match code.locals_sym.get(idx).copied() {
            Some(sym) => self.env().overlay_get_sym(sym),
            None => self.env().overlay_get(&code.locals[idx]),
        };
        if overlay_hit
            .is_some_and(|v| v.is_proxy_value() || (v.is_container_ref() && !v.same_binding(slot)))
        {
            return Ok(false);
        }
        // -- committed: from here the store cannot fall back --
        // A cell that is not readonly and checks no constraint stores the
        // value as is (`coerce_container_cell_store`'s two early answers), so
        // it is written through the slot's own handle: the handle clone and
        // its release cost more than the store (#7573).
        // A cell with a side edge may stand for something else, whose store
        // `coerce_container_cell_store` runs: a weight of a QuantHash
        // (`my $r := $bag-hash.pairs[0].value`).
        if arc.readonly_kind().is_none()
            && !arc.may_have_side_edges()
            && crate::value::lookup_cell_constraint_unless_trivial(&arc).is_none()
        {
            let v = self.stack.pop().unwrap_or(Value::NIL);
            Value::store_through_cell(&arc, &v);
        } else {
            let arc = arc.clone();
            let v = self.stack.pop().unwrap_or(Value::NIL);
            let v = self.coerce_container_cell_store(&arc, v)?;
            Value::store_through_cell(&arc, &v);
        }
        self.flush_local_to_env(code, idx);
        Ok(true)
    }

    /// The cell arm of [`Self::native_int_add_in_place`]: a proven `my int`
    /// slot that holds its variable's own cell, because a `:=` alias shares
    /// it (#22399). The cell's `int` constraint passes any `Int` in range
    /// unchanged, so the new value is written through the cell as the
    /// general store's "write through ContainerRef" branch would. `None`,
    /// with nothing changed, for anything else: an itemized or binding
    /// holder, a readonly or frozen cell, any other constraint (a `where`,
    /// a descriptor hook, a narrow width that wraps), a content that is not
    /// an `Int`, an `i64` overflow.
    // Cost: O(1).
    pub(super) fn native_int_cell_add(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        delta: i64,
    ) -> Option<(i64, i64)> {
        let holder = self.locals.get(slot)?;
        if holder.container_ref_is_itemized() || Self::binding_cell_of(holder).is_some() {
            return None;
        }
        let ValueView::ContainerRef(arc) = holder.view() else {
            return None;
        };
        if arc.readonly_kind().is_some() || crate::value::is_container_frozen(&arc) {
            return None;
        }
        let constraint = crate::value::lookup_cell_constraint_unless_trivial(&arc)?;
        if !matches!(constraint.ty.as_str(), "int" | "int64")
            || constraint.where_check.is_some()
            || constraint.hook.is_some()
        {
            return None;
        }
        let pair = {
            let mut inner = arc
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let ValueView::Int(old) = inner.view() else {
                return None;
            };
            let new = old.checked_add(delta)?;
            *inner = Value::int(new);
            (old, new)
        };
        self.flush_local_to_env(code, slot);
        Some(pair)
    }
}

/// Whether a `$` store writes `v` through its variable's cell as it is: a
/// plain scalar, or an object that has nothing to itemize (`$f = X.new`).
// Cost: O(1).
#[inline]
pub(super) fn is_inert_cell_payload(v: &Value) -> bool {
    (v.is_plain_scalar_store_payload() && v.is_inert_scalar_store_payload())
        || v.is_inert_instance_store_payload()
}

/// The descriptor of a slot whose plain stores this lane may serve: a
/// plain scalar lexical (`BindingFlags::simple_scalar_local`), or the
/// compiler-named slot of an anonymous `state` scalar (`$ = ...`,
/// `__ANON_STATE#<n>__`). The anonymous name is kept off the plain lane
/// only because its slot never holds a plain value; the name-derived
/// branches of the cascade that exclude `__ANON` names act on `@`/`%`
/// containers, which this lane never sees.
// Cost: O(1).
#[inline]
fn cell_scalar_store_desc(
    code: &CompiledCode,
    idx: usize,
) -> Option<&crate::binding_desc::BindingDesc> {
    code.simple_scalar_local_desc(idx).or_else(|| {
        code.locals
            .get(idx)
            .is_some_and(|name| name.starts_with(crate::ast::ANON_SCALAR_PARAM))
            .then(|| code.binding_descs.get(idx))
            .flatten()
    })
}
