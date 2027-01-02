//! The variables of a role's body while a composition runs the body.
//!
//! The statements of the body run one by one, and the variables reach the
//! store of the package only when the last one is done. Until then a
//! same-named `my` of the file that declares the role must not take a store or
//! answer a read of theirs.

use super::Interpreter;
use crate::symbol::Symbol;
use std::sync::Arc;

/// What [`Interpreter::role_body_declares`] asks.
#[derive(Clone)]
pub(crate) struct RoleBodyNames {
    names: Arc<[Symbol]>,
    /// The routine frames and module loads open when the body started: code
    /// further in is not the body's own.
    routines: usize,
    loads: usize,
}

impl Interpreter {
    /// Note that the role body of `ops` runs. Answers what to put back into
    /// `role_body_names` after it.
    // Cost: O(v), v = the variables the body declares.
    pub(super) fn enter_role_body_names(
        &mut self,
        ops: &[crate::opcode::DeferredBodyOp],
    ) -> Option<RoleBodyNames> {
        let names: Arc<[Symbol]> = ops
            .iter()
            .flat_map(|op| op.declared_vars.iter().copied())
            .collect();
        let entered = (!names.is_empty()).then(|| RoleBodyNames {
            names,
            routines: self.routine_stack.len(),
            loads: self.module.module_load_stack.len(),
        });
        std::mem::replace(&mut self.module.role_body_names, entered)
    }

    /// Whether the running code is a statement of a role's body, and the body
    /// declares the variable `name`.
    // Cost: O(1) outside a role's body; else O(v), v = its variables.
    pub(crate) fn role_body_declares(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        self.module.role_body_names.as_ref().is_some_and(|body| {
            body.routines == self.routine_stack.len()
                && body.loads == self.module.module_load_stack.len()
                && body
                    .names
                    .contains(&name_sym.unwrap_or_else(|| Symbol::intern(name)))
        })
    }
}
