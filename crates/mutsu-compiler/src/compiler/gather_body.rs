//! The body of a `gather`, and of a loop used as a sequence: a closure body
//! that a coroutine runs (ADR-23781, step 3).

use super::Compiler;
use crate::ast::{Expr, Literal, Stmt};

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
        let mut body = body.to_vec();
        // A trailing map/grep makes a lazy `Seq`, whose callbacks may `take`:
        // a statement after it sinks it.
        if body.last().is_some_and(yields_lazy_map_grep) {
            body.push(Stmt::Expr(Expr::Literal(Literal::NIL)));
        }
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

/// Whether `stmt` ends in a `.map`/`.grep` producer, looking through a
/// `try` body (`gather { try { (1..*).map: { take $_ } } }`): the Seq is
/// then the statement's value and must be sunk by the gather.
// Cost: O(d), d = nesting depth of `try` tails.
fn yields_lazy_map_grep(stmt: &Stmt) -> bool {
    // Peel `try` bodies down to the statement that supplies their value.
    let mut tail = stmt;
    while let Stmt::Expr(Expr::Try { body, .. }) = tail {
        let Some(last) = body.last() else {
            return false;
        };
        tail = last;
    }
    matches!(
        tail,
        Stmt::Expr(Expr::MethodCall { name, .. } | Expr::Call { name, .. })
            if matches!(name.as_str(), "map" | "grep")
    )
}
