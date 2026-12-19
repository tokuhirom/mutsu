//! Role body declarations registered without compiling them.
//!
//! A role body's statements run again at every composition, and its
//! declarations also run once when the role is registered. A statement with
//! no precompiled chunk fell back to `run_block_raw`/`run_role_body_stmt`,
//! which builds a compiler and compiles the statement each time (~50k
//! instructions). Two kinds compile to a single registration and are now
//! registered directly:
//!
//! - `proto token name {*}` compiles to one `RegisterDecl` whose only effect
//!   is [`Interpreter::register_proto_token_decl`] in the current package.
//! - `token`/`rule`/`regex` at role registration: the composition path already
//!   registers these with [`Interpreter::register_token_decl_from_stmt`],
//!   which also keeps the declaration's line.
//!
//! Lingua::NumericWordForms' base role has 54 protos and 81 tokens, and each
//! of its 19 language roles about 40 tokens, so loading the module compiled
//! ~800 statements and each composition another 54.

use crate::ast::Stmt;
use crate::runtime::{Interpreter, RuntimeError};

impl Interpreter {
    /// Register the `proto token` statement `stmt` in the current package,
    /// as its compiled `RegisterDecl` does. `None` when `stmt` is not one.
    // Cost: O(p), p = the proto's parameters; one registry write.
    pub(crate) fn register_role_body_proto_token(
        &mut self,
        stmt: &Stmt,
    ) -> Option<Result<(), RuntimeError>> {
        let Stmt::ProtoToken {
            name, param_defs, ..
        } = stmt
        else {
            return None;
        };
        self.register_proto_token_decl(name.as_str(), param_defs);
        Some(Ok(()))
    }

    /// Run a role body declaration that the role's registration runs eagerly
    /// in the role's own package: a `token`/`rule`/`regex` registers
    /// directly, as at composition; anything else compiles as a role body
    /// statement.
    // Cost: O(n), n = size of the statement.
    pub(crate) fn run_eager_role_body_op(
        &mut self,
        op: &crate::opcode::DeferredBodyOp,
    ) -> Result<(), RuntimeError> {
        if op.kind == crate::opcode::DeferredBodyOpKind::TokenRule
            && matches!(op.raw, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. })
        {
            return self.register_token_decl_from_stmt(
                &op.raw,
                op.source_line,
                &op.qq_thunk_chunks,
            );
        }
        self.run_role_body_stmt(&op.raw)
    }
}
