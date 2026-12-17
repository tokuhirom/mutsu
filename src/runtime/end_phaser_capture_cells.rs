//! Shared caller lexicals captured by an EVAL unit's END phaser.

use crate::runtime::Interpreter;
use crate::opcode::CompiledCode;
use crate::symbol::Symbol;

impl Interpreter {
    /// Give an EVAL END and its caller the same binding before the END's env
    /// is captured. Aggregates otherwise detach on mutation after the EVAL's
    /// import scope closes, leaving the caller's value unchanged.
    // Cost: O(v) amortized, v = visible lexical names.
    pub(super) fn promote_eval_end_captures(&mut self, code: &CompiledCode) {
        let keys = self
            .env
            .visible_keys_where(|name| {
                crate::env::is_plain_user_lexical(name)
                    && !name.starts_with(['&', '\\'])
            });
        for name in keys {
            let key = Symbol::intern(&name);
            if !code.local_slots_of(key).is_empty() {
                continue;
            }
            let Some(value) = self.env.get_sym(key).cloned() else {
                continue;
            };
            if value.is_container_ref() {
                continue;
            }
            self.env.insert_sym(key, value.into_container_ref());
            self.coherence.note_caller_env_write(&name);
        }
    }
}
