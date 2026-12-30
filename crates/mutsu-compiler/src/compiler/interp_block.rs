//! The `{ ... }` block of a string, when it needs no scope of its own.
//!
//! `"a{$x + 1}b"` runs its block as `OpCode::DoBlockExpr`, which opens a scope
//! and reverts what the block declared or wrote by a special name. A block that
//! is one plain expression declares nothing and writes nothing by itself, and
//! a routine it calls writes in its own scope, so there is nothing to revert:
//! the expression is compiled in place, as in `"a" ~ ($x + 1) ~ "b"`.
//!
//! The proof is an allow-list: reads of variables and elements, literals,
//! the operators that write nothing, and calls whose arguments are of the same
//! forms. A match is not one of them (it sets `$/`), nor a name that asks about
//! the block it is in (`callframe`, `OUTER::`, a placeholder).

use super::for_topic_alias::{binding_observing_name, safe_binary, safe_unary};
use super::{Compiler, OpCode};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr};
use crate::token_kind::TokenKind;

struct PlainExpr(bool);

/// Whether reading the variable `name` (without its sigil) says nothing about
/// the block the read is in: no placeholder (`$^a`, `$:a`), no compile-time
/// variable (`$?LINE`), no pseudo-package (`$OUTER::x`), and no dynamic
/// variable, whose later declaration is an error only in the block that has
/// read it (`"{$*t}"; my $*t = 3`).
fn plain_variable(name: &str) -> bool {
    !name.starts_with(['^', ':', '?', '*']) && !name.contains("::")
}

impl<'ast> Visit<'ast> for PlainExpr {
    fn visit_stmt(&mut self, _: &'ast Stmt) {
        self.0 = false;
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.0 {
            return;
        }
        self.0 = match expr {
            Expr::Literal(_) | Expr::Grouped(_) | Expr::Ternary { .. } | Expr::Index { .. } => true,
            Expr::Var(name) => plain_variable(name),
            // (`@_` and `%_` make a signature for the block they are in.)
            Expr::ArrayVar(name) | Expr::HashVar(name) => name != "_" && plain_variable(name),
            Expr::BareWord(name) => name == "self",
            Expr::Unary { op, .. } => safe_unary(op),
            Expr::Binary { op, .. } => safe_binary(op) || matches!(op, TokenKind::FatArrow),
            Expr::Call { name, .. } => !asks_about_block(name.as_str()),
            Expr::MethodCall {
                name,
                modifier: None,
                quoted: false,
                ..
            } => !asks_about_block(name.as_str()),
            _ => false,
        };
        if self.0 {
            walk_expr(self, expr);
        }
    }
}

/// A routine or method that acts on the block it is called in.
fn asks_about_block(name: &str) -> bool {
    binding_observing_name(name)
        || matches!(
            name,
            "caller"
                | "leave"
                | "return"
                | "return-rw"
                | "succeed"
                | "proceed"
                | "next"
                | "last"
                | "redo"
                | "take"
                | "take-rw"
                | "emit"
                | "done"
        )
}

/// The value of `body`, the block of a string, when it is one plain expression.
// Cost: O(n), n = AST nodes of the block.
fn plain_block_value(body: &[Stmt]) -> Option<&Expr> {
    let ([Stmt::Expr(value)] | [Stmt::SetLine(..), Stmt::Expr(value)]) = body else {
        return None;
    };
    let mut scan = PlainExpr(true);
    scan.visit_expr(value);
    scan.0.then_some(value)
}

impl Compiler {
    /// Compile `part`, the block `body` of a string, to its value.
    // Cost: O(n), n = AST nodes of the block.
    pub(super) fn compile_interpolated_block(&mut self, part: &Expr, body: &[Stmt]) {
        // The block is its own Raku call frame (`"{callframe(0).code.^name}"`
        // is `Block`, the enclosing routine one level up), so count it like a
        // `for` body for the `callframe` call sites inside (see
        // `callframe_block_depth`).
        self.callframe_block_depth += 1;
        match plain_block_value(body) {
            Some(value) => {
                if let [line @ Stmt::SetLine(..), _] = body {
                    self.compile_stmt(line);
                }
                self.compile_expr(value);
            }
            None => self.compile_expr(part),
        }
        self.callframe_block_depth -= 1;
        // Each part is stringified as it is evaluated: a block part whose tail
        // is a variable yields that variable's container, and a later part
        // must not see its write.
        self.code.emit(OpCode::DerefContainer);
    }
}
