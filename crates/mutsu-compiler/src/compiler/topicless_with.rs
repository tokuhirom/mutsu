//! A `with X { ... }` whose block never names its topic.
//!
//! The statement binds `$_`, but a block that cannot observe it runs exactly
//! as an `if` branch does (its condition has already read the variable that
//! holds the topic). Leaving the topicalizer out saves its scope record
//! per execution, and lets the spec tier compile the enclosing routine
//! (ADR-22739): it has no operation for `GivenEnter`.

use super::given_topic_slot::topic_unused;
use crate::ast::Stmt;
use crate::opcode::OpCode;

impl super::Compiler {
    /// Compile the block of a `with` without its topic, leaving the block's
    /// value on the stack as every `given` does. `false`, with nothing
    /// emitted, when the block can observe `$_` or needs a scope of its own.
    /// `element_tagged`: the condition left the element-source tag that a
    /// topicalizer consumes; none runs here, so the tag is dropped.
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn compile_topicless_with_block(
        &mut self,
        body: &[Stmt],
        element_tagged: bool,
    ) -> bool {
        if !topic_unused(body)
            || self.given_binds_args
            || Self::inlined_body_binds_supplied_value(body)
            || Self::has_let_deep(body)
            || Self::has_block_leave_worthy_phasers(body)
            || Self::has_catch_or_control(body)
            || super::body_scans::declares_dynamic_local(body)
        {
            return false;
        }
        if element_tagged {
            self.code.emit(OpCode::ClearElementSource);
        }
        let block_local = Self::branch_declares_block_local(body).then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        let state_reset = self.emit_branch_state_reset(body, false);
        self.compile_block_inline(body);
        self.patch_nested_block_state_reset(state_reset);
        if let Some(idx) = block_local {
            self.code.patch_block_local_body_end(idx);
        }
        true
    }
}
