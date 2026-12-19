//! The memo-hit half of `OpCode::GetBareWord` (ADR-0121 D3), shared by the
//! interpreter's arm and the JIT's `vm_jit_bareword_step` shim.

use super::vm_bareword_site::chunk_declares_no_types;
use super::*;

impl Interpreter {
    /// The site memo's answer for the `GetBareWord` of `name_idx`, pushed when
    /// it still holds here; `false`, with the stack untouched, otherwise. The
    /// hit path of [`Self::exec_get_bare_word_op`], also taken by the JIT's
    /// `vm_jit_bareword_step` shim. It cannot fail.
    // Cost: O(1), as the memo hit of `exec_get_bare_word_op`.
    pub(super) fn push_bare_word_memo_hit(&mut self, code: &CompiledCode, name_idx: u32) -> bool {
        let Some(value) = self.bare_word_memo_answer(code, name_idx) else {
            return false;
        };
        // The sentinel is pushed as a fresh handle, not the shared memo's:
        // every thread running this chunk would otherwise bump one refcount.
        self.stack.push(if value.is_iteration_end() {
            Value::iteration_end()
        } else {
            value
        });
        true
    }

    /// The site memo's answer for the `GetBareWord` of `name_idx` when it
    /// still holds here (the generation, the running package context, the
    /// env and the visibility checks of [`Self::push_bare_word_memo_hit`]);
    /// `None` otherwise. Reads only.
    // Cost: O(1), as the memo hit of `exec_get_bare_word_op`.
    pub(super) fn bare_word_memo_answer(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        let generation = self.types.registry_write_generation();
        // A type object that holds under any running package, the common
        // answer, is one atomic load (#22816).
        let (value, context) = match code
            .bareword_sites
            .cached_package(name_idx as usize, generation)
        {
            Some(sym) => (Value::package(sym), None),
            None => {
                code.bareword_sites
                    .cached(code.constants.len(), name_idx as usize, generation)?
            }
        };
        if context.is_some_and(|context| context != self.running_package_context()) {
            return None;
        }
        let name_sym = code.const_sym(name_idx);
        let env_ok = match value.view() {
            ValueView::Package(sym) => {
                self.env_leaves_type_name_as(name_sym, sym)
                    && self.lexical_memo_still_in_scope(code, name_sym, sym)
            }
            ValueView::Enum { .. } if !crate::qualified::is_qualified(name_sym) => {
                (chunk_declares_no_types(code) || self.env_binds_name_to_value(name_sym, &value))
                    && self.env_answers_memo(name_sym, &value)
            }
            _ => self.env_answers_memo(name_sym, &value),
        };
        (env_ok && self.smiley_base_unbound(name_sym) && self.bare_name_visible_here(name_sym))
            .then_some(value)
    }

    /// Whether the memo of the `GetBareWord` of `name_idx` answers here as it
    /// answered where it was filled, for the light closure call, which runs a
    /// body on its caller's env: the memo holds on this env (the hit checks
    /// above, which refuse an env binding the name to anything else) and
    /// needs no package context, and no `my` type anywhere stores the name
    /// lexically. The memo itself was filled on the closure's own env, by
    /// the full entry.
    // Cost: O(1).
    pub(super) fn bare_word_memo_env_free(&self, code: &CompiledCode, name_idx: u32) -> bool {
        !crate::symbol::may_have_lexical_storage(code.const_sym(name_idx))
            && code
                .bareword_sites
                .cached(
                    code.constants.len(),
                    name_idx as usize,
                    self.types.registry_write_generation(),
                )
                .is_some_and(|(_, context)| context.is_none())
            && self.bare_word_memo_answer(code, name_idx).is_some()
    }
}
