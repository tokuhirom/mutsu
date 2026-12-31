//! The body of a `gather`, and of a loop used as a sequence: a closure body
//! that a coroutine runs (ADR-23781, step 3).

use super::Compiler;
use crate::ast::Stmt;

impl Compiler {
    /// Compile `body` as the body of a `gather` and return its index in
    /// `closure_compiled_codes`. `wraps_construct` says that it is a lowering's
    /// wrap of one loop, whose scope is no block of the source.
    ///
    /// A closure body like any other, so its captures reach this frame's
    /// escape analysis: it pulls lazily after the frame has moved on, and a
    /// captured-and-mutated lexical has to become a shared cell.
    // Cost: O(n), n = size of `body`.
    pub(super) fn compile_gather_body(&mut self, body: &[Stmt], wraps_construct: bool) -> u32 {
        // The body runs for its `take`s: a lazy `Seq` it ends with is sunk, as
        // the callbacks of that `Seq` may `take`. Not where a `let` asks for
        // the value: rakudo leaves it unsunk there.
        let sunk = match Self::has_real_let_deep(body) {
            true => super::sunk_tail::body_after_loop(body),
            false => super::sunk_tail::sunk_body(body),
        };
        let mut body = sunk.unwrap_or_else(|| body.to_vec());
        // A `sub` the body declares ends with it, through the block's
        // `BlockScope`, which a suspended body leaves and enters again.
        let scoped = Self::stmts_declare_routines(&body);
        if scoped {
            body = vec![Stmt::Block(body)];
        }
        self.next_body_wraps_construct = wraps_construct || scoped;
        let code = self.compile_closure_body(&[], &[], &body);
        self.add_closure_code_baked(code, true)
    }
}
