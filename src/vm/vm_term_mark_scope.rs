//! The readonly marker of a sigilless term (`__mutsu_sigilless_readonly::\e`)
//! is keyed by name, so `my \e = 7` in a nested scope overwrites the one of an
//! enclosing `\e`. The scopes that run over the enclosing env put it back.

use super::*;

impl Interpreter {
    /// What the marker `key` is now, when the declaration of `slot`, which is
    /// about to write it, shadows a term. `None` when it shadows none.
    // Cost: O(d) env probes, d = env tiers, plus O(log s) for the shadowed slot.
    fn shadowed_term_mark(
        &self,
        code: &CompiledCode,
        key: Symbol,
        slot: u32,
    ) -> Option<Option<Value>> {
        let prior = self.env().get_sym(key).cloned();
        let shadows = prior.is_some()
            || code.shadowed_slot(slot).is_some()
            || key
                .as_str()
                .strip_prefix(crate::meta_ns::MetaNs::SigillessReadonly.prefix())
                .is_some_and(|term| self.env().contains_key_sym(Symbol::intern(term)));
        shadows.then_some(prior)
    }

    /// A term declaration that is about to write the marker `key` runs in the
    /// innermost loop body or branch, whose exit puts the marker back.
    // Cost: as `shadowed_term_mark`, the first time per scope; then O(1).
    pub(super) fn note_shadowed_term_mark(&mut self, code: &CompiledCode, key: Symbol, slot: u32) {
        let in_condition = self.topic_state.loop_cond_active;
        if self
            .topic_state
            .loop_local_saved_env
            .declaring(in_condition)
            .is_none_or(|saved| saved.contains_key(&key))
        {
            return;
        }
        if let Some(prior) = self.shadowed_term_mark(code, key, slot)
            && let Some(saved) = self
                .topic_state
                .loop_local_saved_env
                .declaring_mut(in_condition)
        {
            saved.insert(key, prior);
        }
    }
}
