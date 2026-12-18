//! Whether a `with` / `without` can tell an aliased `$_` from a copy of its
//! topic's value.
//!
//! `with $x { ... }` / `X without $h<k>` bind `$_` to the topic's own
//! container, so the body can write the source through it. The compiler tags
//! the source (`TagContainerRef` / `TagElementSource`) for that. The tag also
//! moves the source variable off the env-free declaration lane: its
//! `my $x = ...` keeps its name-keyed bookkeeping and takes the general store.
//! MCP::Server::Tool::Web's memo helper does this on every call:
//!
//! ```raku
//! my $known = %memo{$needle};
//! if $known.defined && $known[0] <= $from {
//!     return Int without $known[1];
//! ```
//!
//! The alias is observable only through `$_`. The parser desugars `with` /
//! `without` to a `Given` whose body is one `if` testing `$_.defined`. When
//! the branches of that `if` never name the topic, nothing in the body can
//! observe whether `$_` is the source container. The topic test reads the
//! value before any branch runs.
//!
//! The block forms (`with $x { ... }`, `without $x { ... }`) wrap the block in
//! a `Given` of kind `BlockTopic` inside an `if` that already tested the
//! topic, so there the body itself is scanned.
//!
//! The proof is an allow-list, as `for_topic_alias.rs`'s is: the body may only
//! return, die, break out of a loop or evaluate literals, type names, plain
//! variable and element reads combined by plain operators, method calls on
//! such values, calls of named routines with arguments, and assignments and
//! increments of variables other than the topic. Anything else (a
//! regex that matches against `$_`, a block, a `when`, a declaration) keeps
//! the tag.
//!
//! A called routine cannot reach the block's `$_`: raku refuses
//! `CALLER::<$_>` and `$CALLER::_` ("not declared as dynamic"), and
//! `DYNAMIC::<$_>` does not see it either. Two calls are exceptions and keep
//! the tag: `EVAL`/`EVALFILE`, whose code runs in this scope, and a call with
//! no arguments, which may be a builtin that defaults to `$_`.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether `body`, the body of a `with` / `without` (`Stmt::Given` with a
/// `with_kind`), cannot observe that its `$_` aliases the topic's container.
// Cost: O(n), n = AST nodes of the body.
pub fn with_topic_alias_unobservable(
    body: &[Stmt],
    with_kind: crate::ast::GivenWithKind,
) -> bool {
    if with_kind == crate::ast::GivenWithKind::BlockTopic {
        let mut scan = BranchScan { ok: true };
        for stmt in body {
            scan.visit_stmt(stmt);
            if !scan.ok {
                return false;
            }
        }
        return true;
    }
    if with_kind == crate::ast::GivenWithKind::BlockTopicPointy {
        return false;
    }
    let mut stmts = body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
    let (
        Some(Stmt::If {
            cond,
            then_branch,
            else_branch,
            binding_var: None,
            ..
        }),
        None,
    ) = (stmts.next(), stmts.next())
    else {
        return false;
    };
    if !is_topic_defined_test(cond) {
        return false;
    }
    let mut scan = BranchScan { ok: true };
    for stmt in then_branch.iter().chain(else_branch.iter()) {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// `$_.defined` or `!$_.defined`: the test the parser builds for `with` /
/// `without`.
fn is_topic_defined_test(cond: &Expr) -> bool {
    let cond = match cond {
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            ..
        } => expr.as_ref(),
        other => other,
    };
    matches!(cond, Expr::MethodCall { target, name, args, modifier: None, .. }
        if matches!(target.as_ref(), Expr::Var(t) if t == "_")
            && args.is_empty()
            && name.with_str(|n| n == "defined"))
}

/// Whether a call of the named routine `name` with `arity` arguments cannot
/// reach the calling block's `$_` (see the module comment).
fn call_keeps_topic_private(name: crate::symbol::Symbol, arity: usize) -> bool {
    arity > 0 && name.with_str(|n| !matches!(n, "EVAL" | "EVALFILE"))
}

struct BranchScan {
    ok: bool,
}

/// A variable read that is not the topic (nor an attribute, whose read is a
/// method call on `self`).
fn plain_var(name: &str) -> bool {
    name != "_" && crate::value::attr_twigil_base(name).is_none()
}

impl<'ast> Visit<'ast> for BranchScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        let allowed = matches!(
            stmt,
            Stmt::SetLine(..)
                | Stmt::Return(_)
                | Stmt::Die(_)
                | Stmt::Next(_)
                | Stmt::Last(_)
                | Stmt::Expr(_)
        ) || matches!(stmt, Stmt::Call { name, args, .. } if call_keeps_topic_private(*name, args.len()))
            || matches!(stmt, Stmt::Assign { name, op: crate::ast::AssignOp::Assign, .. } if plain_var(name));
        if allowed {
            walk_stmt(self, stmt);
        } else {
            self.ok = false;
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        let allowed = match expr {
            Expr::Literal(_) | Expr::Grouped(_) => true,
            // A type name (`return Int without ...`); a lower-case bare word
            // may be a call of user code.
            Expr::BareWord(name) => name.starts_with(|c: char| c.is_ascii_uppercase()),
            Expr::Var(name) => plain_var(name),
            Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            Expr::Index { .. } => true,
            Expr::Binary { op, .. } => matches!(
                op,
                TokenKind::Plus
                    | TokenKind::Minus
                    | TokenKind::Star
                    | TokenKind::Tilde
                    | TokenKind::EqEq
                    | TokenKind::BangEq
                    | TokenKind::Lt
                    | TokenKind::Lte
                    | TokenKind::Gt
                    | TokenKind::Gte
                    | TokenKind::AndAnd
                    | TokenKind::OrOr
                    | TokenKind::SlashSlash
            ),
            Expr::Unary { op, .. } => matches!(
                op,
                TokenKind::Minus
                    | TokenKind::Bang
                    | TokenKind::PlusPlus
                    | TokenKind::MinusMinus
                    // The identity a compound assignment's expansion starts
                    // from (`$y += 2` is `$y = (+$y) + 2`).
                    | TokenKind::MetaAssignIdentity(_)
            ),
            // A write to a variable that is not the topic (`$hits++`,
            // `$s ~= $x`, `$n = 0`): its target is scanned below.
            Expr::PostfixOp { op, .. } => matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus),
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => plain_var(name),
            Expr::CompoundAssign { op, .. } => matches!(
                op.as_str(),
                "+=" | "-=" | "*=" | "~=" | "//=" | "||=" | "&&="
            ),
            // The target and the arguments are scanned below, so `$_.m` and
            // `.m` (whose target is `$_`) are refused there.
            Expr::MethodCall { modifier: None, .. } => true,
            Expr::Call { name, args, .. } => call_keeps_topic_private(*name, args.len()),
            _ => false,
        };
        if allowed {
            walk_expr(self, expr);
        } else {
            self.ok = false;
        }
    }
}
