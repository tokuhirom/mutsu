//! The declaration lanes of a routine's own untyped variables that live in the
//! frame's env as well as in their slot: a dynamic scalar (`my $*x = <value>`),
//! a code variable (`my &f = <Sub>`) and a scalar shared with a closure. `vm_decl_lane.rs` serves the plain
//! `my $x = <scalar>`, whose slot is its only home.
//!
//! The general store takes both through the whole scalar cascade and the
//! by-name env writer. What it leaves behind for the shapes below is little,
//! and is written here directly.
//!
//! For a dynamic scalar, which a callee finds by name on the caller chain:
//!
//! * the value in the slot, itemized as a `$` container itemizes it;
//! * the value under the twin spelling (`$*x` beside `*x`) in the env, which
//!   `say`, `put` and `print` read for the output handles;
//! * the slot boxed into its cell, in the slot and the env
//!   ([`Interpreter::box_decl_local_cell`]), its binding decided writable.
//!
//! The `SetVarDynamic` before it has already marked the name as this frame's
//! lexical dynamic, so there is no process-level binding to publish.
//!
//! For a code variable, the `Sub` in the slot and in the env.
//!
//! For a scalar that a closure or a nested routine shares
//! (`my $k = <value>; sub { $k }`), the itemized value in its cell, in the
//! slot and the env, as for a dynamic one but without the twin.
//!
//! The common shape: a declaration carrying only its own marks, in a routine
//! (whose own variable is never the compunit's of that name, #19887), of a
//! plain value, into a slot holding no cell, with every name-keyed lane of the
//! store clear and no thread or carrier following env writes by name.

use super::*;

/// The twin spelling a dynamic scalar is also stored under (`*x` -> `$*x`),
/// memoized per name symbol: the mapping never changes.
// Cost: O(1) expected; O(|name|) the first time a thread asks for the name.
fn dynamic_twin_sym(name_sym: Symbol) -> Symbol {
    thread_local! {
        static TWINS: std::cell::RefCell<rustc_hash::FxHashMap<Symbol, Symbol>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    if let Some(sym) = TWINS.with(|c| c.borrow().get(&name_sym).copied()) {
        return sym;
    }
    let twin = name_sym.with_str(|name| Symbol::intern(&format!("${name}")));
    TWINS.with(|c| c.borrow_mut().insert(name_sym, twin));
    twin
}

impl Interpreter {
    /// The common shape of the module documentation for the slot `idx`:
    /// its symbol when a lane may store the value on top of the stack.
    // Cost: O(1).
    fn mirrored_decl_slot(&mut self, code: &CompiledCode, idx: usize) -> Option<Symbol> {
        if !self.mark_ctx.only_declaration_marks() || !(code.is_routine || code.declared_in_routine)
        {
            return None;
        }
        let sym = *code.locals_sym.get(idx)?;
        let desc = code.binding_descs.get(idx)?;
        // The compiler records the type of plain scalars, `@` and `%` only, so
        // an untyped one of these is known by having no type record.
        let typed = crate::vm::vm_var_assign_set_local::slot_type_constraint_possible(code, idx)
            && self
                .slot_type_constraint_value(code, idx, &code.locals[idx], Some(sym))
                .is_some();
        if typed
            || code.self_capture_decl_locals.contains(&sym)
            || code.needs_cell_escaping_our_sub.contains(&sym)
            || self.threads.shared_vars_active
            || self.coherence.carrier_writes.is_some()
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
            || !self.locals.get(idx)?.is_plain_scalar_store_slot()
        {
            return None;
        }
        Some(sym)
    }

    /// The value on top of the stack is one the scalar lanes store as it is.
    /// An aggregate read from a variable is not: the full path shares it.
    // Cost: O(1).
    fn mirrored_decl_value_storable(&self) -> bool {
        let shares = self.array_share_context().get();
        self.stack.last().is_some_and(|v| {
            v.is_plain_scalar_store_payload() && (!shares || v.is_never_array_share_source())
        })
    }

    /// `my $*x = <scalar>` in a routine; see the module documentation.
    /// Declines (`false`, nothing consumed) for anything else, and the caller
    /// falls through to the full path.
    // Cost: O(1).
    pub(super) fn exec_set_local_decl_dynamic_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> bool {
        let idx = idx as usize;
        if code.dynamic_declared_sym.is_empty() || !code.locals[idx].starts_with('*') {
            return false;
        }
        let Some(sym) = self
            .mirrored_decl_slot(code, idx)
            .filter(|sym| code.dynamic_declared_sym.contains(sym))
        else {
            return false;
        };
        if !self.mirrored_decl_value_storable() {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let name = &code.locals[idx];
        let v = self.stack.pop().unwrap_or(Value::NIL);
        let v = if v.is_inert_scalar_store_payload() {
            v
        } else {
            Self::itemize_scalar_store(name, v)
        };
        self.mark_ctx.consume_for_store();
        self.clear_decl_name_markers(name, Some(sym));
        self.locals[idx] = v.clone();
        self.env_mut().insert_sym(dynamic_twin_sym(sym), v);
        self.box_decl_local_cell(code, idx);
        self.decide_declared_binding_writable(code, idx);
        true
    }

    /// `my $x = <scalar>` in a routine whose `$x` a closure or a nested
    /// routine shares; see the module documentation. Declines as
    /// [`Self::exec_set_local_decl_dynamic_fast`] does.
    // Cost: O(1).
    pub(super) fn exec_set_local_decl_captured_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> bool {
        let slot = idx as usize;
        if code.simple_scalar_local_desc(slot).is_none()
            || !code.locals_sym.get(slot).is_some_and(|sym| {
                code.needs_cell_ref_capture_slots.contains(&idx)
                    || code.needs_cell_named_sub.contains(sym)
            })
        {
            return false;
        }
        let Some(sym) = self.mirrored_decl_slot(code, slot) else {
            return false;
        };
        let name = &code.locals[slot];
        // Two variables of the name in one routine, `our`, and a hoisted
        // sub's cell all keep the general store's by-name bookkeeping.
        if code.dup_named_locals.get(slot).copied().unwrap_or(true)
            || code.our_locals.iter().any(|(s, ..)| *s == slot)
            || code.needs_cell_captured_containers.contains(&sym)
            || self.slot_holds_hoist_pending_cell(slot)
            || !self.env_free_name_checks(code, name, slot, (false, false))
            || !self.mirrored_decl_value_storable()
        {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        let v = if v.is_inert_scalar_store_payload() {
            v
        } else {
            Self::itemize_scalar_store(name, v)
        };
        self.mark_ctx.consume_for_store();
        self.clear_decl_name_markers(name, Some(sym));
        self.locals[slot] = v;
        self.box_decl_local_cell(code, slot);
        self.decide_declared_binding_writable(code, slot);
        true
    }

    /// `my &f = <Sub>` in a routine; see the module documentation. Declines
    /// as [`Self::exec_set_local_decl_dynamic_fast`] does.
    // Cost: O(1).
    pub(super) fn exec_set_local_decl_code_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let slot = idx as usize;
        let name = &code.locals[slot];
        if !name.starts_with('&')
            || !self.stack.last().is_some_and(Value::is_sub_value)
            || !crate::env_key_names::is_plain_code_lexical_name(name)
        {
            return false;
        }
        let Some(sym) = self.mirrored_decl_slot(code, slot) else {
            return false;
        };
        // A variable a nested routine shares gets its cell from the full path.
        if code.needs_cell_named_sub.contains(&sym)
            || code.needs_cell_ref_capture_slots.contains(&idx)
            || code.needs_cell_captured_containers.contains(&sym)
        {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        self.clear_decl_name_markers(name, Some(sym));
        self.locals[slot] = v.clone();
        self.set_env_plain_lexical(name, Some(sym), v);
        true
    }
}
