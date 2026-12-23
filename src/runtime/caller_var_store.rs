//! Storing into a scalar of a caller's frame: `$CALLER::x = v`,
//! `CALLERS::<$x> = v` (#23397).

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// `CALLERS::<$x> = v`: the variable [`Self::get_callers_var`] reads. A `*`
    /// name is searched in every caller from `depth` out; any other is one the
    /// frame at `depth` sees, its own or one of the scopes around it. A name
    /// none of them has reads `Nil`, which holds no container.
    // Cost: O(c * t), c = caller frames walked, t = each frame's tiers.
    pub(crate) fn set_callers_var(
        &mut self,
        name: &str,
        depth: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let missing = || RuntimeError::new("Cannot modify an immutable Nil value");
        let frames = self.callframe_stack.len();
        if depth == 0 || depth > frames {
            return Err(missing());
        }
        if name == "_" && depth == 1 {
            self.write_caller_topic(value);
            return Ok(());
        }
        let outward =
            name.starts_with('*') || crate::parser::current_language_version_starts_with("6.e");
        let last = if outward { frames } else { depth };
        for depth in depth..=last {
            let index = frames - depth;
            if self.frame_declares(index, name) {
                if outward && !self.is_var_dynamic_in(&self.callframe_stack[index].env, name) {
                    return Err(crate::runtime::utils::caller_not_dynamic_error(name));
                }
                return self.store_caller_frame_var(index, name, value);
            }
        }
        // A lexical of a scope around the frame.
        if !outward && self.callframe_stack[frames - depth].env.get(name).is_some() {
            let value = self.checked_for_frame_type(frames - depth, name, value)?;
            return self.set_caller_lexical_var(name, depth, value);
        }
        Err(missing())
    }

    /// Whether the frame the caller entry at `index` stands for has `name` as a
    /// variable of its own.
    // Cost: O(t + l), t = the frame's tiers, l = its locals.
    fn frame_declares(&self, index: usize, name: &str) -> bool {
        let entry = &self.callframe_stack[index];
        entry.env.get_sym_in_frame(Symbol::intern(name)).is_some()
            || self
                .calling_frame_local_names(entry)
                .is_some_and(|locals| locals.iter().any(|sym| sym.with_str(|s| s == name)))
    }

    /// Store `value` into the scalar `name` of the frame the caller entry at
    /// `index` stands for, checked against the type it was declared with.
    ///
    /// The frame's slot is written here and now, so a same-named variable of
    /// the running routine neither receives the value nor hides it.
    // Cost: O(t), t = the frame's tiers, plus the type check.
    pub(super) fn store_caller_frame_var(
        &mut self,
        index: usize,
        name: &str,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let sym = Symbol::intern(name);
        let value = self.checked_for_frame_type(index, name, value)?;
        let own_name = self.running_frame_declares(sym);
        let stored_in_slot = self.store_calling_slot(index, sym, &value);
        self.callframe_stack[index].env.insert_sym(sym, value.clone());
        // The running routine sees the caller's variable by name unless it has
        // one of its own.
        if !own_name && self.env.contains_key(name) {
            self.env.insert(name.to_string(), value);
        }
        if !stored_in_slot {
            // The owning slot is refreshed from `env` when control returns to
            // the frame that holds it (`apply_pending_caller_var_writeback`).
            self.record_caller_var_writeback(name);
        }
        Ok(())
    }

    /// `value` as the scalar `name` seen from the frame at `index` holds it:
    /// coerced to the type it was declared with, or refused.
    // Cost: O(t), t = the frame's tiers, plus the type check.
    fn checked_for_frame_type(
        &mut self,
        index: usize,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(constraint) = self.frame_type_constraint(index, Symbol::intern(name)) else {
            return Ok(value);
        };
        let value = self.try_coerce_value_for_constraint(&constraint, value)?;
        if value.is_nil() || self.declared_type_accepts(&constraint, &value)? {
            return Ok(value);
        }
        let symbol = format!("${name}");
        Err(self.typecheck_assignment_failure(&constraint, &value, Some(&symbol)))
    }

    /// The type the frame at `index` declared `name` with.
    // Cost: O(1) when no variable of that name is typed; else O(d), d = the
    // frame's env tiers.
    fn frame_type_constraint(&self, index: usize, name: Symbol) -> Option<String> {
        if !runtime_var_meta::env_type_constraint_seen_for(name) {
            return None;
        }
        let record = self.callframe_stack[index]
            .env
            .get_through_callers(runtime_var_meta::type_meta_key_for_sym(name).as_str())?;
        match runtime_var_meta::type_record_constraint(record)?.view() {
            ValueView::Str(constraint) => Some(constraint.as_str().to_owned()),
            _ => None,
        }
    }

    /// Whether the running code has a slot of its own for `name`.
    // Cost: O(1).
    fn running_frame_declares(&self, name: Symbol) -> bool {
        if self.current_code == 0 {
            return false;
        }
        // SAFETY: `current_code` is the address of the `CompiledCode` being
        // executed, which is alive while one of its ops runs.
        let code = unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) };
        !code.local_slots_of(name).is_empty()
    }

    /// Write `value` into the slot the calling frame of the entry at `index`
    /// keeps `name` in, and into the env that frame gets back on return.
    /// `false` when the frame's code was not recorded or the name does not
    /// settle one slot.
    // Cost: O(c), c = live call frames.
    fn store_calling_slot(&mut self, index: usize, name: Symbol, value: &Value) -> bool {
        let Some((code_addr, base)) = self.callframe_stack[index].flushed_frame else {
            return false;
        };
        if code_addr == 0 {
            return false;
        }
        // SAFETY: as in `calling_frame_local_names`: the frame waits for the
        // call the entry records, so its code is alive.
        let code = unsafe { &*(code_addr as *const crate::opcode::CompiledCode) };
        let &[slot] = code.local_slots_of(name) else {
            return false;
        };
        let slot = base + slot as usize;
        let Some(current) = self.locals.absolute_slot(slot) else {
            return false;
        };
        match current.view() {
            ValueView::ContainerRef(cell) => {
                cell.store(value.clone());
            }
            ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => return false,
            _ => *self.locals.absolute_slot_mut(slot) = value.clone(),
        }
        let saved = self.call_frames.iter_mut().rev().find(|frame| {
            frame.caller_code == code_addr
                && frame
                    .saved_locals_base
                    .as_ref()
                    .is_some_and(|saved| saved.base() == base)
        });
        if let Some(frame) = saved
            && let Some(held) = frame.saved_env.get_sym(name)
            && !matches!(held.view(), ValueView::ContainerRef(_))
        {
            frame.saved_env.insert_sym(name, value.clone());
        }
        true
    }
}
