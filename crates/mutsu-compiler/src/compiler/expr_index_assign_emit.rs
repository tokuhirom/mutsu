//! Emitting a named element store (ADR-14632 §2.5).
//!
//! A target the compiler resolved to a local slot compiles to
//! `IndexAssignLocal { slot, .. }`, whose store operates on that slot when the
//! running code declares the variable. Any other target compiles to
//! `IndexAssignExprNamed`, which stores by name.

use super::*;

/// The flags an element store carries besides its target.
#[derive(Clone, Copy, Default)]
pub(super) struct IndexAssignFlags {
    pub(super) is_positional: bool,
    pub(super) index_first: bool,
    pub(super) concat_append: bool,
    pub(super) element_share: bool,
}

impl Compiler {
    /// Emit the element store into `name_idx`, held in `target_slot` when the
    /// compiler resolved the name to a local. `key` is the subscript.
    // Cost: O(1).
    pub(super) fn emit_index_assign_named(
        &mut self,
        name_idx: u32,
        target_slot: Option<u32>,
        flags: IndexAssignFlags,
        key: &Expr,
    ) {
        let IndexAssignFlags {
            is_positional,
            index_first,
            concat_append,
            element_share,
        } = flags;
        // A user `postcircumfix` candidate a block's `use` imported decides
        // which element the store addresses (`remap_index_through_user_postcircumfix`).
        self.emit_lex_import_subscript(is_positional);
        self.note_subscript_key(key, is_positional);
        let held_key = match key {
            Expr::Var(name)
                if !is_positional && name.starts_with(crate::opcode::STASH_KEY_SLOT) =>
            {
                self.local_map.get(name).copied()
            }
            _ => None,
        };
        self.code.emit(match target_slot {
            Some(slot) => OpCode::IndexAssignLocal {
                held_key,
                slot,
                name_idx,
                is_positional,
                index_first,
                concat_append,
                element_share,
            },
            None => OpCode::IndexAssignExprNamed {
                held_key,
                name_idx,
                is_positional,
                index_first,
                concat_append,
                element_share,
            },
        });
    }
}
