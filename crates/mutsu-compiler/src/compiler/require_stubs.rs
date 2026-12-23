//! The compile-time placeholder of a statically named `require`.
//!
//! Rakudo declares `require Foo`'s target as a stub package in the lexical
//! scope the statement sits in while it parses the statement, so the name
//! resolves from the head of that scope on, and stays resolvable when the load
//! fails:
//!
//! ```raku
//! say ::('Foo').^name;      # Foo
//! try require Foo;          # no such module: the stub stays
//! ```
//!
//! A computed target (`require ::($name)`) names nothing until it runs, so it
//! gets no placeholder, and neither does a file path.
//!
//! mutsu hoists the same declaration to the entry of the owning scope, next to
//! the scope's hoisted routines ([`Compiler::hoist_sub_decls`]). The opcode it
//! emits ([`OpCode::DeclareRequireStub`]) binds the placeholder as a lexical,
//! like a `my package`, so it dies with a block that declared it and never
//! shadows a name that already resolves.

use super::Compiler;
use crate::ast::Stmt;
pub use crate::ast_visit::require_targets::{is_prefix_try_body, static_require_targets};
use crate::opcode::OpCode;
use crate::value::Value;

impl Compiler {
    /// Declare, on entry to the scope whose statements are `stmts`, the
    /// placeholder of every statically named `require` the scope makes (see the
    /// module doc comment).
    // Cost: O(n) to scan, n = size of the scope's own statements; the emitted
    // ops are one per distinct target.
    pub(super) fn hoist_require_stubs(&mut self, stmts: &[Stmt]) {
        for target in static_require_targets(stmts) {
            let name_idx = self.code.add_constant(Value::str(target));
            self.code.emit(OpCode::DeclareRequireStub { name_idx });
        }
    }

    /// Whether the body of a `try` owes a scope of its own for the lexical type
    /// names and routines it binds: a braced `try { ... }` that declares a `my
    /// class`/`my package`/`my role` or a routine, or makes a statically named `require` (whose stub
    /// [`Compiler::hoist_require_stubs`] declares on entry). A statement-prefix
    /// `try STMT` opens no scope, so its `require` belongs to the enclosing one.
    // Cost: O(n), n = size of the body's own statements (nested scopes
    // excluded).
    pub(super) fn try_body_binds_lexical_types(body: &[Stmt]) -> bool {
        !is_prefix_try_body(body)
            && (super::body_scans::declares_lexical_type(body)
                || Self::stmts_declare_routines(body)
                || !static_require_targets(body).is_empty())
    }
}
