//! A slang declarator's meta-object, minted at parse time and adopted by the
//! unit (ADR-19903).
//!
//! A slang that overrides `routine-declarator` runs its action at parse time,
//! in the program's interpreter (ADR-17558 §7.18). The action may work on the
//! routine the production declares (`$method.meta-object does Tagged`), which
//! mutsu installs only when the unit runs. So the node answers `meta-object`
//! with a stand-in routine it memoizes (`rakuast_node::routine_stand_in`, #17415),
//! and what the action does to it is stored in the stand-in's `RoutineCell`
//! (the roles composed into it, their attributes, its stable method-object ids).
//!
//! When the stand-in was minted by an in-process hook of the program's parse,
//! this module records its cell (`rakuast::minted`). Lowering then tags the
//! declaration with the stand-in (`MINTED_ROUTINE_TRAIT`), and the class body's
//! registration takes the stand-in's cell for the method instead of a fresh
//! one. The method the class installs is then the object the action worked
//! on.
//!
//! The record is per thread: the in-process hook, the lowering and the
//! registration of one program all run on its interpreter's thread. A stand-in
//! minted anywhere else (the activation interpreter, which a module's own
//! compile still uses until precompilation can carry minted objects,
//! ADR-19903 §2.5) is not recorded and is never adopted.

use super::*;
use crate::rakuast::minted::{MINTED_ROUTINE_TRAIT, record, routine_cell_of};

/// Record `stand_in` as minted, when an in-process hook of the program's
/// parse is running (see the module docs).
// Cost: O(1).
pub(crate) fn note_stand_in(stand_in: &Value) {
    if super::slang_host_inline::in_process_hook_running()
        && super::compile_time_begin::is_program_parse()
    {
        record(stand_in);
    }
}

/// The cell a declaration with `custom_traits` adopts: its minted stand-in's.
// Cost: O(t), t = the declaration's traits.
pub(crate) fn adopted_routine_cell(
    custom_traits: &[(String, Option<Expr>)],
) -> Option<crate::value::RoutineCell> {
    custom_traits
        .iter()
        .find(|(name, _)| name == MINTED_ROUTINE_TRAIT)
        .and_then(|(_, arg)| match arg.as_ref()? {
            Expr::Literal(stand_in) => routine_cell_of(stand_in),
            _ => None,
        })
}
