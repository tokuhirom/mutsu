//! The readonly marker of a sigilless term (`__mutsu_sigilless_readonly::\e`)
//! is keyed by name, so `my \e = 7` in a nested scope overwrites the one of an
//! enclosing `\e`. The scopes that run over the enclosing env put it back.

use super::*;

/// Env names (markers and terms) and what each was before the scope: `None` = there was none.
pub(super) type PriorTermMarks = Vec<(Symbol, Option<Value>)>;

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
        if self.topic_state.loop_cond_active
            || self
                .topic_state
                .loop_local_saved_env
                .last()
                .is_none_or(|saved| saved.contains_key(&key))
        {
            return;
        }
        if let Some(prior) = self.shadowed_term_mark(code, key, slot)
            && let Some(saved) = self.topic_state.loop_local_saved_env.last_mut()
        {
            saved.insert(key, prior);
        }
    }

    /// The markers the term declarations in `[start, end)` will overwrite, and
    /// the env entries of the terms they shadow: a by-name read in a closure
    /// or an `EVAL` after the scope finds those (#25644). An entry that is
    /// neither a container nor marked as a value stays: a store to the
    /// enclosing term in the scope may replace it.
    // Cost: O(log m + k), m = term declarations of the chunk, k = those in the
    // range, each as `shadowed_term_mark`.
    pub(super) fn save_term_marks(
        &self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) -> PriorTermMarks {
        code.term_marks_in(start, end)
            .filter_map(|(key, slot)| {
                let mark = self.shadowed_term_mark(code, key, slot)?;
                let term = code.locals_sym[slot as usize];
                let held = self.env().get_sym(term).cloned();
                let settled = mark.as_ref().is_some_and(Value::truthy)
                    || held.as_ref().is_none_or(Value::is_container_ref);
                Some([Some((key, mark)), settled.then_some((term, held))])
            })
            .flatten()
            .flatten()
            .collect()
    }

    /// Put back what [`Self::save_term_marks`] saved.
    // Cost: O(k), k = the saved names.
    pub(super) fn restore_term_marks(&mut self, marks: PriorTermMarks) {
        // The first of several declarations of one name saw the same marker.
        for (key, prior) in marks {
            match prior {
                Some(prior) => {
                    self.env_mut().insert_sym_noting(key, prior);
                }
                None => {
                    self.env_mut().remove_sym(key);
                }
            }
        }
    }
}
