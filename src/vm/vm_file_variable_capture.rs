//! The variables of a module's file in a closure that one of its routines
//! makes (#26036).
//!
//! A routine of a module reads a file-level `my $n` from the module's store
//! (`unit_lexical_slot`) ahead of the env, whose `n` may be the program's. A
//! closure captures from the env, so it has to ask the same store: otherwise
//! it holds the program's variable once that one is a cell.

use super::*;

impl Interpreter {
    /// The variable `name` of the file that the running routine `code` is
    /// declared in, for its closure `cc`: unless a routine around them declares
    /// one of the name, and when the env shows a container under that name. A
    /// plain value there is never captured as a binding: the closure asks the
    /// store itself.
    // Cost: O(r), r = variables of the routines around it that the code reads;
    // O(1) more in a program whose files keep no variable or whose env has no
    // container of the name; else as `unit_lexical_slot`.
    pub(super) fn file_variable_of_routine(
        &self,
        code: &CompiledCode,
        cc: &CompiledCode,
        name: Symbol,
    ) -> Option<Value> {
        if code.is_routine_scoped_free(name)
            || cc.is_routine_scoped_free(name)
            || self.lexicals.unit_lexicals.read().is_empty()
            || !self.env_shows_container(name)
        {
            return None;
        }
        name.with_str(|bare| self.unit_lexical_slot(bare, Some(name)))
    }

    /// Put those variables into the capture `env` of the closure `cc`, for the
    /// closures that it makes in turn and for a look-up by name.
    // Cost: O(f), f = free variables of the closure, each as
    // `package_body_routine_read` and `file_variable_of_routine`.
    pub(super) fn inject_file_variables(
        &self,
        code: &CompiledCode,
        cc: &CompiledCode,
        env: &mut Env,
    ) {
        if self.lexicals.unit_lexicals.read().is_empty() && self.lexicals.our_vars_is_empty() {
            return;
        }
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            // The routine declares the variable itself.
            if matches!(cc.free_var_parent_slots.get(i), Some(Some(_)))
                || *sym == crate::symbol::wk::topic()
                || !self.env_shows_container(*sym)
            {
                continue;
            }
            // A package inside the file declares it nearer.
            let cell = sym
                .with_str(|name| self.package_body_routine_read(code, name))
                .filter(Value::is_container_ref)
                .or_else(|| self.file_variable_of_routine(code, cc, *sym))
                .or_else(|| {
                    self.our_container_to_capture(code, cc, cc.free_var_parent_slots.get(i), *sym)
                });
            if let Some(cell) = cell {
                env.insert_sym(*sym, cell);
            }
        }
    }

    // Cost: one look-up in the env, and one in the frame's own part of it.
    fn env_shows_container(&self, name: Symbol) -> bool {
        self.env()
            .get_sym(name)
            .is_some_and(Value::is_container_ref)
    }
}
