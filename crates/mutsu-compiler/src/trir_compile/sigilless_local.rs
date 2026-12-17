//! A sigilless local, `my \x := EXPR`, in a TRIR body (ADR-20992 B work:
//! JSON::Fast's `my \pairs := associative.list`).
//!
//! The declaration binds `x` to exactly the value `EXPR` produced, container
//! and all, and a sigilless name can never be rebound or assigned. So a
//! read-only slot holding that value IS the binding, and a read of it is
//! admitted anywhere -- unlike a sigilless PARAMETER, whose slot may hold
//! only the value of a container the caller still owns
//! (`compile/sigilless.rs`).

use super::TrirCompiler;
use crate::ast::Stmt;
use crate::trir_ir::TrKind;

impl TrirCompiler<'_> {
    /// Whether a non-lexical statement sequence is the parser's wrapping of
    /// one `my \x := EXPR`.
    // Cost: O(1).
    pub(super) fn is_sigilless_local_decl(stmts: &[Stmt]) -> bool {
        matches!(
            stmts,
            [Stmt::VarDecl {
                name,
                marks,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                type_constraint: None,
                where_constraint: None,
                bind: None,
                custom_traits,
                ..
            }] if marks.sigilless_decl
                && marks.bound
                && custom_traits.is_empty()
                && !name.starts_with(['$', '@', '%', '&'])
        )
    }

    /// Compile the declaration [`Self::is_sigilless_local_decl`] accepted.
    pub(super) fn compile_sigilless_local(&mut self, decl: &Stmt) -> Option<()> {
        let Stmt::VarDecl { name, expr, .. } = decl else {
            return None;
        };
        let k = self.compile_expr(expr)?;
        self.coerce(k, TrKind::Obj)?;
        let slot = self.alloc(&super::params::sigilless_local_key(name), TrKind::Obj);
        self.store(slot, TrKind::Obj);
        self.readonly_slots.push((slot, TrKind::Obj));
        Some(())
    }
}
