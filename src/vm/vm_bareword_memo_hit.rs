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
        let generation = self.types.registry_write_generation();
        let sites = code.constants.len();
        let Some((value, context)) =
            code.bareword_sites
                .cached(sites, name_idx as usize, generation)
        else {
            return false;
        };
        if context.is_some_and(|context| context != self.running_package_context()) {
            return false;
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
        if !(env_ok && self.smiley_base_unbound(name_sym) && self.bare_name_visible_here(name_sym))
        {
            return false;
        }
        // The sentinel is pushed as a fresh handle, not the shared memo's:
        // every thread running this chunk would otherwise bump one refcount.
        self.stack.push(if value.is_iteration_end() {
            Value::iteration_end()
        } else {
            value
        });
        true
    }
}
