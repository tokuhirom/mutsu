//! Saving and restoring the binding a single named `for` parameter shadows,
//! split out of `vm_for_loop_body.rs`.

use super::*;

impl Interpreter {
    /// Put back the binding a single named loop parameter shadowed, when the
    /// loop exits without reaching its `RestoreForParam` op (`return`, an
    /// exception, an outer loop's `last`/`next`). Leaving the final
    /// iteration value bound leaks it out of the routine via
    /// `merge_method_env` when the CALLER has a same-named binding.
    // Cost: O(1).
    /// The prior binding of the loop parameter `name` (and of a placeholder
    /// parameter's bare alias), to restore when the loop is done.
    // Cost: O(d), d = env tiers searched for the names.
    pub(super) fn save_for_param(
        &mut self,
        name: &str,
        colliding_slot: Option<u32>,
    ) -> crate::runtime::topic_state::ForParamRestore {
        self.save_for_param_sym(Symbol::intern(name), colliding_slot)
    }

    /// [`Self::save_for_param`] for a name already interned (a compiled loop's
    /// parameter, `CompiledCode::const_sym`): no per-entry interning or
    /// `String` copy, which a lazy loop over a `gather` pays on every pull.
    // Cost: O(d), d = env tiers searched for the names.
    pub(super) fn save_for_param_sym(
        &mut self,
        name: Symbol,
        colliding_slot: Option<u32>,
    ) -> crate::runtime::topic_state::ForParamRestore {
        let alias = crate::runtime::topic_state::placeholder_alias(name.as_str()).map(|alias| {
            let alias = Symbol::intern(&alias);
            let saved = self.env().get_sym(alias).cloned();
            let in_overlay = self.env().overlay_get_sym(alias).is_some();
            (alias, saved, in_overlay)
        });
        // A readonly term of the same name (`my \x = 1`) left its marker, which
        // is not the parameter's.
        let alias = alias.or_else(|| {
            if !crate::env::sigilless_readonly_key_possible_for(name) {
                return None;
            }
            let marker = crate::runtime::sigilless_readonly_key(name.as_str());
            let saved = self.env().get_sym(marker).cloned()?;
            let in_overlay = self.env().overlay_get_sym(marker).is_some();
            self.env_mut().insert_sym_noting(marker, Value::FALSE);
            Some((marker, Some(saved), in_overlay))
        });
        crate::runtime::topic_state::ForParamRestore {
            name,
            saved: self.env().get_sym(name).cloned(),
            saved_in_overlay: self.env().overlay_get_sym(name).is_some(),
            colliding_slot,
            alias,
        }
    }

    /// Put back the bindings [`Self::save_for_param`] saved.
    // Cost: O(1) env writes.
    pub(crate) fn restore_saved_for_param(
        &mut self,
        entry: crate::runtime::topic_state::ForParamRestore,
    ) {
        let crate::runtime::topic_state::ForParamRestore {
            name,
            saved,
            saved_in_overlay,
            colliding_slot,
            alias,
        } = entry;
        if let Some(slot) = colliding_slot
            && (slot as usize) < self.locals.len()
        {
            self.locals[slot as usize] = saved.clone().unwrap_or(Value::NIL);
        }
        for (name, saved, in_overlay) in
            std::iter::once((name, saved, saved_in_overlay)).chain(alias)
        {
            match saved {
                Some(v) if in_overlay => {
                    self.env_mut().insert_sym_noting(name, v);
                }
                // The binding the loop shadowed belongs to an enclosing frame:
                // let it show through again rather than copying it into this one.
                Some(_) => self.env_mut().unshadow_sym(name),
                None => {
                    self.env_mut().remove_sym(name);
                }
            }
        }
    }
}
