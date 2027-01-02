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

    /// Whether no import set of chain `chain_idx` binds the bare word constant
    /// `name_idx`, so that the `LexImportCall` before its `GetBareWord` does
    /// nothing. A miss that reads nothing but the import tables is remembered
    /// at the site for the tables' generation (#17876).
    // Cost: O(1) once remembered, else O(c) hash probes, c = enclosing
    // `use`-blocks.
    pub(super) fn imports_leave_bare_word(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        chain_idx: u32,
    ) -> bool {
        let generation = self.module.lexical_imports.generation();
        let sites = &code.bareword_sites;
        if sites.lexical_import_miss(name_idx as usize, chain_idx, generation) {
            return true;
        }
        let Some(chain) = code.lexical_import_chains.get(chain_idx as usize) else {
            return false;
        };
        let name = code.const_sym(name_idx);
        let (bound, tables_only) = self.lexical_import_binds_bare_word(chain, name);
        if !bound && tables_only {
            let constants = code.constants.len();
            sites.remember_lexical_import_miss(constants, name_idx as usize, chain_idx, generation);
        }
        !bound
    }

    /// The value of `chunk` when it is one bare word (`:$mode = slow`) whose
    /// site memo answers here: a type object, an enum value or another
    /// constant term, read without running the chunk. The first run of the
    /// chunk fills the memo. A key of a `my enum` has none and is found by the
    /// enum, as `exec_get_bare_word_op` does next.
    // Cost: O(1), as the memo hit of `exec_get_bare_word_op`; for a key of a
    // `my enum` as `enum_key_of_written_word`.
    pub(super) fn remembered_bare_word(
        &mut self,
        chunk: &crate::opcode::CompiledDeclExpr,
    ) -> Option<Value> {
        let code = &*chunk.code;
        let (name_idx, chain_idx) = chunk.bare_word_site()?;
        if let Some(chain_idx) = chain_idx
            && !self.imports_leave_bare_word(code, name_idx, chain_idx)
        {
            return None;
        }
        if self.push_bare_word_memo_hit(code, name_idx) {
            return self.stack.pop();
        }
        self.enum_key_of_written_word(code, name_idx)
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
        self.bare_word_memo_answer_where(code, name_idx, |context| {
            context == self.running_package_context()
        })
    }

    /// The type that a constant `name` of the running package, or of one around
    /// it, holds. The env may bind the name to a type of whoever called.
    // Cost: O(d), d = packages around the running one.
    pub(super) fn package_constant_type(&self, name: &str) -> Option<Value> {
        if self.current_package_is_global() {
            return None;
        }
        let term = crate::runtime::term_names::term_key_sym(Symbol::intern(name));
        self.package_chain_var_fallback(term)
            .filter(|held| matches!(held.view(), ValueView::Package(_)))
    }

    /// [`Self::bare_word_memo_answer`] for a compiled body (ADR-22989), which
    /// runs under its routine's package but pushes no frame. The routine's
    /// own frame filled the memo, and the packages a frame adds are fixed by
    /// the routine, except the class of a role's method: that one counts only
    /// where it is the running package itself.
    // Cost: O(1), as `bare_word_memo_answer`.
    pub(super) fn bare_word_memo_answer_in_body(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        let running = Some(self.current_package_sym());
        self.bare_word_memo_answer_where(code, name_idx, |[class, _, _, package, _]| {
            package == running && (class.is_none() || class == package)
        })
    }

    /// The memo's answer, when a context it was filled under `holds`.
    // Cost: O(1).
    fn bare_word_memo_answer_where(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        holds: impl FnOnce(crate::value::SiteContext) -> bool,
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
        if context.is_some_and(|context| !holds(context)) {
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
        (env_ok
            && self.smiley_base_unbound(name_sym, value.package_symbol())
            && self.bare_name_visible_here(name_sym))
        .then_some(value)
    }

    /// Whether the memo of the `GetBareWord` of `name_idx` answers here as it
    /// answered where it was filled, for the light closure call, which runs a
    /// body on its caller's env: the memo holds on this env (the hit checks
    /// above, which refuse an env binding the name to anything else) and
    /// needs no package context, and no `my` type anywhere stores the name
    /// lexically. The memo itself was filled on the closure's own env, by
    /// the full entry. An enum key the compiler placed needs no memo.
    // Cost: O(1).
    pub(super) fn bare_word_memo_env_free(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        closure_env: &Env,
    ) -> bool {
        if self.written_enum_key_env_free(code, name_idx, closure_env) {
            return true;
        }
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
