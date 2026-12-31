//! The alias record of a `:=` (`__mutsu_sigilless_alias::x`) is keyed by name,
//! so a bind of an inner `my $x` writes the record an enclosing `$x` has. A
//! store into the enclosing `$x` after the inner scope followed it to the
//! variable the inner one was bound to and changed that one:
//! `my $x = 1; if $n { my $x; $x := $y }; $x++`. The declaration starts with no
//! record, and the exit of its scope puts back what was there.

use super::*;

impl Interpreter {
    /// `my $name` runs in the innermost loop body or branch: the record is of
    /// another variable. It is kept for the scope's exit and taken away.
    // Cost: O(1) for a name no bind recorded; else O(d) env probes, d = env
    // tiers.
    pub(super) fn forget_alias_record_at_declaration(&mut self, name: Symbol) {
        let key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name);
        if !crate::sigilless_alias_index::alias_key_possible(key) {
            return;
        }
        let Some(prior) = self.env().get_sym(key).cloned() else {
            return;
        };
        // A loop's condition declares in the scope around the loop.
        if !self.topic_state.loop_cond_active
            && let Some(saved) = self.topic_state.loop_local_saved_env.last_mut()
        {
            saved.entry(key).or_insert(Some(prior));
        }
        self.env_mut().remove_sym(key);
    }

    /// A `:=` of `name` is about to write its record: the scope that declares
    /// the variable, when that is an open loop body or branch, takes it back.
    // Cost: O(s), s = open loop bodies and branches of the routine, plus one
    // env probe the first time per scope.
    pub(super) fn note_alias_record_write(&mut self, name: Symbol, key: Symbol) {
        let declares = self
            .topic_state
            .loop_local_vars
            .iter()
            .rev()
            .position(|declared| declared.contains(&name));
        let Some(up) = declares else {
            return;
        };
        let prior = self.env().get_sym(key).cloned();
        if let Some(saved) = self
            .topic_state
            .loop_local_saved_env
            .iter_mut()
            .rev()
            .nth(up)
        {
            saved.entry(key).or_insert(prior);
        }
    }

    /// The scope of a rebound `my` has ended (`OpCode::ForgetSlot`). Its slot
    /// is emptied. What the bind left under the name (the container and the
    /// alias record) goes too, when no exit took it back: a slot-only variable
    /// (`env_free_decl_slot`) keeps no per-scope record, and a `once` body has
    /// no scope of its own.
    // Cost: O(1) for a name the env does not hold the container of; else O(d),
    // d = env tiers.
    pub(super) fn forget_slot(&mut self, code: &CompiledCode, slot: usize) {
        let Some(local) = self.locals.get_mut(slot) else {
            return;
        };
        let held = std::mem::replace(local, Value::NIL);
        let Some(&name) = code.locals_sym.get(slot) else {
            return;
        };
        if !held.is_container_ref()
            || !self
                .env()
                .get_sym(name)
                .is_some_and(|bound| bound.is_container_ref() && bound.same_binding(&held))
        {
            return;
        }
        let key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name);
        match code.shadowed_slot(slot as u32) {
            // The variable this one hid shows again. One that lives in its
            // slot alone has `Nil` in the env.
            Some(hidden) => {
                let hidden = hidden as usize;
                let shown = Some(hidden)
                    .filter(|&at| code.needs_env_sync.get(at).copied().unwrap_or(true))
                    .and_then(|at| self.locals.get(at).cloned())
                    .unwrap_or(Value::NIL);
                self.env_mut().insert_sym(name, shown);
                if crate::sigilless_alias_index::alias_key_possible(key) {
                    self.env_mut().remove_sym(key);
                }
            }
            // A variable outside this frame: its own env has it. The slot of a
            // declaration that did not run (`once` the second time, an `if`
            // not taken) holds that one, which the frame's entry put there,
            // and no bind left a record.
            None if crate::sigilless_alias_index::alias_key_possible(key)
                && self.env().get_sym(key).is_some() =>
            {
                self.env_mut().remove_overlay_sym(name);
                self.env_mut().remove_overlay_sym(key);
            }
            None => {}
        }
    }
}
