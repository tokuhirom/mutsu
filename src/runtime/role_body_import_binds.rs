//! What the `use`s of a role's body import, for the declarations of the body
//! that run when the role is registered.
//!
//! An imported variable or constant is a `my` of the body, bound to the
//! module's (`rakuast::body_imports`), and runs with the rest of the body at a
//! composition. A `my constant` whose value the registration computes reads it
//! earlier (`use Color::Names::CSS3 :colors; my constant %C = do { ... COLORS
//! ... }`), so the binding has to run before it then as well.

use super::Interpreter;
use crate::ast::Stmt;
use crate::opcode::DeferredBodyOp;
use crate::value::{RuntimeError, Value};

/// The env bindings of some names, to put back later.
pub(super) type SavedBindings = Vec<(String, Option<Value>)>;

/// A statement of the body that binds imported names.
struct ImportBind<'a> {
    op: &'a DeferredBodyOp,
    /// As declared, and without their sigils.
    names: Vec<&'a str>,
    bare: Vec<String>,
}

/// The imports of a role's body that no declaration needed so far.
pub(super) struct RoleBodyImports<'a> {
    waiting: Vec<ImportBind<'a>>,
    saved: SavedBindings,
}

impl<'a> RoleBodyImports<'a> {
    // Cost: O(n), n = the statements of the body.
    pub(super) fn of(ops: &'a [DeferredBodyOp]) -> Self {
        let waiting = ops
            .iter()
            .filter_map(|op| {
                let names: Vec<&str> = crate::ast::scope_members(std::slice::from_ref(&op.raw))
                    .filter_map(|stmt| match stmt {
                        Stmt::VarDecl { name, marks, .. } if marks.imported_from.is_some() => {
                            Some(name.as_str())
                        }
                        _ => None,
                    })
                    .collect();
                let bare = names
                    .iter()
                    .map(|name| name.trim_start_matches(['$', '@', '%', '&']).to_string())
                    .collect();
                (!names.is_empty()).then_some(ImportBind { op, names, bare })
            })
            .collect();
        Self {
            waiting,
            saved: Vec::new(),
        }
    }
}

impl Interpreter {
    /// Bind the imports that `stmt`, a declaration about to run, mentions.
    // Cost: O(1) for a body that imports no variable; else O(i * n), i = the
    // imports not bound yet, n = size of `stmt`, plus one binding per import.
    pub(super) fn bind_role_body_imports(
        &mut self,
        imports: &mut RoleBodyImports<'_>,
        stmt: &Stmt,
    ) -> Result<(), RuntimeError> {
        if imports.waiting.is_empty() {
            return Ok(());
        }
        let (wanted, waiting) =
            std::mem::take(&mut imports.waiting)
                .into_iter()
                .partition(|import| {
                    super::registration_role_body_lexical::stmt_mentions_role_params(
                        stmt,
                        &import.bare,
                    )
                });
        imports.waiting = waiting;
        let wanted: Vec<ImportBind<'_>> = wanted;
        for import in wanted {
            for name in import.names {
                imports.saved.extend(self.save_constant_bindings(name));
            }
            self.run_eager_role_body_op(import.op)?;
        }
        Ok(())
    }

    /// Put back what the scope around the role had under the names bound.
    // Cost: O(b), b = the names bound.
    pub(super) fn unbind_role_body_imports(&mut self, imports: RoleBodyImports<'_>) {
        self.restore_constant_bindings(imports.saved);
    }
}
