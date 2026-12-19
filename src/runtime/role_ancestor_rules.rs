//! A parent role's rule does not replace a nearer one (#22773).
//!
//! Composing a role that does another role runs the parent role's body after
//! the nearer role's (`run_composed_role_ancestor_bodies`), and both register
//! their rules under the same composer. A `token x` in the parent then
//! replaced the nearer role's `token x` (or the composing grammar's own),
//! where rakudo keeps the nearer one: a role's methods are composed before
//! those of the roles it does, and a method of a role it does never replaces
//! one it already has. So a parent role's plain rule is skipped when the
//! composer already holds a rule under that key.

use crate::ast::Stmt;
use crate::opcode::{DeferredBodyOp, DeferredBodyOpKind};
use crate::runtime::Interpreter;

impl Interpreter {
    /// `ops` of a parent role's body without the plain (non-`multi`,
    /// non-`my`) rules `composer` already holds, or `None` when there are
    /// none to drop.
    // Cost: O(o), o = the body's ops, one registry probe per rule op.
    pub(crate) fn ancestor_ops_without_held_rules(
        &self,
        composer: &str,
        ops: &[DeferredBodyOp],
    ) -> Option<Vec<DeferredBodyOp>> {
        let held = |op: &DeferredBodyOp| {
            op.kind == DeferredBodyOpKind::TokenRule
                && match &op.raw {
                    Stmt::TokenDecl {
                        name,
                        multi: false,
                        is_my: false,
                        ..
                    }
                    | Stmt::RuleDecl {
                        name,
                        multi: false,
                        is_my: false,
                        ..
                    } => self.types.routines().token_defs.contains_key(
                        &crate::runtime::dispatch_key::qualified_intern(composer, name.as_str()),
                    ),
                    _ => false,
                }
        };
        ops.iter()
            .any(held)
            .then(|| ops.iter().filter(|op| !held(op)).cloned().collect())
    }
}
