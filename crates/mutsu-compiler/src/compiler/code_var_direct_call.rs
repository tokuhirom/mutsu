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
    /// and no `my &name` binding, `&name` parameter, local slot or lexical
    /// import that may bind `name` is visible.
    // Cost: O(s + r + c), s = scope frames, r = active routine declarations,
    // c = lexical import sets in scope.
    pub(super) fn code_var_call_is_direct(&mut self, name: &str) -> bool {
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-' || b == b'\'')
            || !name.as_bytes()[0].is_ascii_alphabetic() && name.as_bytes()[0] != b'_'
            || self.local_map.contains_key(format!("&{name}").as_str())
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
        // A block's `use` may bind the name over the routine (a `sub EXPORT`
        // hook's routines are known only when it runs).
        if self.lexical_import_chain_idx_where(sym, true).is_some() {
            return false;
        }
        self.inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .any(|&(_, decl)| decl == sym)
    }
}
