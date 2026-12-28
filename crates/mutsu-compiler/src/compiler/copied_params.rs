//! A block's `is copy` parameter that a named routine in the block writes:
//! `for 5 -> $x is copy { sub g { $x++ }; g; say $x }`.
//!
//! The routine writes the variable by name, so it needs the container the
//! block's own code reads. A `my` variable gets that shared cell from its
//! declaration's store; a block's parameter is bound by the call or the loop,
//! which knows nothing of the block's routines.

use super::*;
use crate::ast::ParamDef;
use crate::ast_visit::{Visit, walk_stmt};

/// Whether a named routine is declared anywhere in the visited code.
struct DeclaresRoutine(bool);

impl<'ast> Visit<'ast> for DeclaresRoutine {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.0 => {}
            Stmt::SubDecl { .. } => self.0 = true,
            _ => walk_stmt(self, stmt),
        }
    }
}

impl Compiler {
    /// Emit the ops that give each `$` parameter of `params` declared
    /// `is copy` a cell to share with the routines `body` declares.
    // Cost: O(p) for p parameters none of which is a copy, else O(p + n), n =
    // size of `body`'s AST.
    pub(super) fn box_copied_params<'p>(
        &mut self,
        params: impl Iterator<Item = &'p ParamDef>,
        body: &[Stmt],
    ) {
        let slots: Vec<u32> = params
            .filter(|def| {
                def.traits.iter().any(|t| t == "copy")
                    && !def.sigilless
                    && !def.name.starts_with(['@', '%', '&'])
            })
            .filter_map(|def| self.local_map.get(def.name.as_str()).copied())
            .collect();
        if slots.is_empty() {
            return;
        }
        let mut finder = DeclaresRoutine(false);
        for stmt in body {
            finder.visit_stmt(stmt);
        }
        if finder.0 {
            for slot in slots {
                self.code.emit(OpCode::BoxCopiedParam(slot));
            }
        }
    }
}
