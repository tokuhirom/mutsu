//! The CHECK-time refutation of an EVAL'd unit (#19985).

use crate::ast::Stmt;
use crate::value::RuntimeError;

use super::Interpreter;

impl Interpreter {
    /// [`Self::check_static_refutations`] for an EVAL'd unit (#19985): a
    /// call rakudo's optimizer refutes is the unit's compile error, and
    /// nothing in it runs. `source` is the EVAL'd text the statement spans
    /// index; a lowered `RakuAST::Node` has none to point into, and is left to
    /// the run-time check, as is a unit with a BEGIN or CHECK phaser, whose
    /// verdict rakudo reports after them.
    // Cost: as `check_static_refutations`, plus O(s), s = top-level
    // statements.
    pub(crate) fn check_eval_static_refutations(
        &mut self,
        stmts: &[Stmt],
        source: Option<&str>,
    ) -> Result<(), RuntimeError> {
        let check_phase = stmts.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Phaser {
                    kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
                    ..
                }
            )
        });
        match source {
            Some(source) if !check_phase => self.check_static_refutations(stmts, source),
            _ => Ok(()),
        }
    }
}
