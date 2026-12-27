//! A routine that the body of a class or role declares hides an imported one of
//! its name in the body: `use M; class C { sub f { 3 }; method m { f } }`
//! answers 3 where `M` exports an `f` too. The methods and the statements of the
//! body are compiled by compilers of their own; they are handed the routines
//! declared around them with the marks of the import sets
//! (`Compiler::lexical_set_decl_mark`), as a nested routine is.

use super::Compiler;
use crate::ast::Stmt;
use crate::symbol::Symbol;

impl Compiler {
    /// Enter the body of a class or role for `lexical_import_chain_idx`.
    /// Returns the length to cut `type_body_import_hiders` back to behind it.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn enter_type_body_routines(&mut self, body: &[Stmt]) -> usize {
        let around = self.type_body_import_hiders.len();
        self.type_body_import_hiders
            .extend(
                crate::ast::scope_members(body).filter_map(|stmt| match stmt {
                    // A `multi` without a `proto` adds to the imported family.
                    Stmt::SubDecl {
                        name, multi: false, ..
                    }
                    | Stmt::ProtoDecl {
                        name,
                        is_method: false,
                        ..
                    } => Some(*name),
                    Stmt::VarDecl { name, .. } => name.strip_prefix('&').map(Symbol::intern),
                    _ => None,
                }),
            );
        around
    }

    /// Hand `sub`, the compiler of a method or of a part of a type body, the
    /// routines declared around it, which hide the imports of the sets opened
    /// before them.
    // Cost: O(d + c), d = the routines around it, c = its import sets.
    pub(super) fn hand_down_import_hiders(&self, sub: &mut Compiler) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        let hiders = self.type_body_import_hiders.iter().map(|&name| (0, name));
        sub.inherited_scope_routine_decls = self
            .inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .copied()
            .chain(hiders)
            .collect();
        sub.lexical_set_decl_mark = self.lexical_set_decl_mark.clone();
        sub.unit_set_line = self.unit_set_line.clone();
        sub.unit_active_sets = self.unit_active_sets.clone();
    }
}
