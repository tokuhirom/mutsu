//! Lexical pragmas declared ahead of a lifted BEGIN (ADR-0134, slice 2;
//! #10472).
//!
//! A pragma in an inner scope (`sub f { use strict; BEGIN ... }`) is lexical:
//! it applies to the rest of its scope, the BEGIN included. The lifted body's
//! block for that scope repeats it, as it repeats the scope's imports
//! ([`super::decls`]). Whether repeating one is sound depends on how mutsu
//! applies it, so each pragma is classified here:
//!
//! - **Scoped to the block** ([`Repeat::Anywhere`]). `strict` and `newline`
//!   set interpreter modes that the block's `ImportScope` region saves and
//!   restores, and the others are no-ops in mutsu. Repeating one cannot leak
//!   past the lifted block, and it affects nothing but the code that runs in
//!   it.
//! - **Applied to what is compiled after it.** `use fatal` sets a mode the
//!   region restores too, but it also marks a later routine as declared under
//!   it ([`Repeat::BeforeRoutines`]). `use variables` changes the constraint
//!   of a later typed declaration, and `use dynamic-scope` makes a later
//!   declaration dynamic ([`Repeat::BeforeDeclarations`]). The compiler
//!   restores each on block exit. The lifted block puts its repeated pragmas
//!   ahead of the copied declarations, though, so a copy would come under a
//!   pragma that its original precedes. A [`Guard`] records what the scope
//!   held at the pragma, and a BEGIN that would copy any of it is not lifted.
//! - **Anything else** keeps the scope blocked. `use if` acts beyond the
//!   block, as does a `use lib` the walker could not lift into the prologue
//!   itself (a lifted one is already in effect when a later BEGIN runs); `use attributes` is not restored on block exit; and a
//!   pragma mutsu does not implement fails at run time, which repeating it
//!   would move to startup.

use crate::ast::Stmt;
pub(super) use crate::parser::scope_pragma::{Repeat, repeat_of};

/// The declarations of a scope that precede a repeated [`Repeat::BeforeRoutines`]
/// or [`Repeat::BeforeDeclarations`] pragma: the first `bindings`, `routines`
/// and `types` of its frame. A lifted body's block must not copy any of them.
pub(super) struct Guard {
    /// `None` when the pragma does not affect variable declarations.
    pub(super) bindings: Option<usize>,
    pub(super) routines: usize,
    pub(super) types: usize,
}

impl super::Walker<'_> {
    /// A nested `use lib` extends the process-wide repository chain at BEGIN
    /// time, whether or not its scope ever runs (#10481). It is lifted like a
    /// BEGIN body and leaves its position: running it again there would
    /// re-promote its path over a later one. One that cannot be lifted stays
    /// in position and blocks its scope, as above.
    pub(super) fn lift_use_lib(&mut self, stmt: &Stmt, loc: Option<(usize, bool)>) {
        let body = [stmt.clone()];
        match loc {
            Some((index, _)) if self.lift(&body, None, &crate::ast::PhaserKind::Begin) => {
                self.current_frame()
                    .edits
                    .push((index, super::Edit::Remove));
            }
            _ => self.declare_type_or_import(stmt),
        }
    }
}

/// Whether `stmt` is a lexical pragma: a `use` or `no` of a lowercase name.
pub(super) fn is_pragma(stmt: &Stmt) -> bool {
    let (Stmt::Use { module, .. } | Stmt::No { module, .. } | Stmt::Need { module }) = stmt else {
        return false;
    };
    module.starts_with(|c: char| c.is_ascii_lowercase())
}
