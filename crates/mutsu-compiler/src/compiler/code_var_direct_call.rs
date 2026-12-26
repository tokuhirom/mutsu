//! `&name(args)` on a routine the scope declares, compiled as `name(args)`.
//!
//! In Raku a call through `&name` and a call by `name` both look up the
//! same lexical `&name`: when that is a routine the program declares (not a
//! `my &name` variable, a parameter or an import), the two are the same
//! call. The by-name call has the call-site caches, the light lane and the
//! TRIR admission that the generic code-variable call does not, where each
//! call materialized the routine's code object and dispatched it as a value
//! (#9912: ~90x a direct call).

use super::{AmpBinding, Compiler};
use crate::symbol::Symbol;

impl Compiler {
    /// Whether `&name(...)` here calls exactly what `name(...)` calls: `name`
    /// is a plain identifier this or an enclosing scope declares as a routine,
    /// no `my &name` binding, `&name` parameter or local slot is visible, and
    /// no lexical import set is in scope.
    // Cost: O(s + r), s = scope frames, r = active routine declarations.
    pub(super) fn code_var_call_is_direct(&mut self, name: &str) -> bool {
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-' || b == b'\'')
            || !name.as_bytes()[0].is_ascii_alphabetic() && name.as_bytes()[0] != b'_'
            || Self::name_call_is_special(name)
            || self
                .local_map
                .contains_key(crate::symbol::amp_sym(Symbol::intern(name)).as_str())
            || self.amp_binding_state(name) != AmpBinding::None
        {
            return false;
        }
        let sym = Symbol::intern(name);
        // A routine of an enclosing block is read through its binding
        // (`block_lexsubs.rs`): the by-name call compiles back to `&name(...)`.
        if self.reads_enclosing_lexsub(sym) {
            return false;
        }
        // A `use` in scope may bind the name over the routine (a `sub EXPORT`
        // hook's routines are known only when it runs), and a by-name call
        // under an import set does not link a block-declared routine to its
        // activation the way the code-variable call does: keep that call.
        if !self.lexical_import_chain.is_empty() {
            return false;
        }
        self.inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .any(|&(_, decl)| decl == sym)
    }

    /// Whether a by-name call of `name` means something other than the
    /// routine of the name: a type's coercer (`Int('42')`, any capitalized
    /// name), a built-in routine or statement prefix whose call the compiler
    /// rewrites (`cas`, `start`, `dd`, the `atomic-*` family), or an internal
    /// name.
    // Cost: O(len(name)), one hash probe each.
    fn name_call_is_special(name: &str) -> bool {
        name.as_bytes()[0].is_ascii_uppercase()
            || name.starts_with("__")
            || name.starts_with("atomic-")
            || matches!(name, "cas" | "start" | "dd" | "EVAL" | "EVALFILE")
            || crate::builtin_functions::is_builtin_function(name)
            || crate::compile_shared::is_builtin_type(name)
    }
}
