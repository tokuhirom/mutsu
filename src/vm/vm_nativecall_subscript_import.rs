//! Subscripts in a file that imports NativeCall's `postcircumfix:<[ ]>`.
//!
//! `use NativeCall` binds six candidates of `[ ]`, each of which takes a
//! `CArray:D` first. So every `@a[$i]` of the file is an operator site with a
//! live import (`OpCode::LexImportBuiltinOp`), although CORE answers it for
//! every built-in Array and List. Whether a site's family is the pinned
//! NativeCall's own is remembered per site and import-set generation.

use super::*;
use crate::value::ValueView;

impl crate::runtime::module_state::ModuleState {
    /// Whether the import sets of chain `chain_idx` bind nothing but the
    /// pinned NativeCall's `CArray` candidates to the operator `name_idx`, as
    /// the site's memo knows.
    // Cost: O(1), a few atomic loads.
    #[inline]
    pub(super) fn lex_import_site_takes_carrays_only(
        &self,
        code: &CompiledCode,
        chain_idx: u32,
        name_idx: u32,
    ) -> bool {
        self.builtin_op_fallback_depth == 0
            && code.lex_import_sites.operator_takes_carrays(
                name_idx as usize,
                self.lexical_imports.generation(),
                chain_idx,
            )
    }
}

impl Interpreter {
    /// Fill the memo of [`lex_import_site_takes_carrays_only`] for a site that
    /// found `dispatcher` under `generation`. A candidate added to a family
    /// later moves the generation (`add_dispatchee`).
    ///
    /// [`lex_import_site_takes_carrays_only`]: crate::runtime::module_state::ModuleState::lex_import_site_takes_carrays_only
    // Cost: O(1) for any other operator, else `subscript_family_is_pinned`'s.
    pub(super) fn note_carray_subscript_import(
        code: &CompiledCode,
        (chain_idx, name_idx): (u32, u32),
        generation: u64,
        dispatcher: &Value,
    ) {
        if code.const_sym(name_idx) == crate::sym!("postcircumfix:<[ ]>")
            && crate::runtime::nativecall_intrinsic::subscript_family_is_pinned(dispatcher)
        {
            code.lex_import_sites.remember_operator_takes_carrays(
                code.constants.len(),
                name_idx as usize,
                generation,
                chain_idx,
            );
        }
    }

    /// Whether the subscript op at `ip` has a built-in Array or List for its
    /// target, which no candidate that takes a `CArray` accepts.
    // Cost: O(1).
    pub(super) fn subscript_target_is_list(&self, code: &CompiledCode, ip: usize) -> bool {
        let target = match code.ops.get(ip) {
            Some(OpCode::Index {
                is_positional: true,
            }) => match self.stack.len().checked_sub(2) {
                Some(at) => &self.stack[at],
                None => return false,
            },
            Some(OpCode::IndexAssignLocal {
                slot,
                is_positional: true,
                ..
            }) => match self.locals.get(*slot as usize) {
                Some(target) => target,
                None => return false,
            },
            _ => return false,
        };
        target.with_deref(|v| matches!(v.view(), ValueView::Array(..)))
    }
}
