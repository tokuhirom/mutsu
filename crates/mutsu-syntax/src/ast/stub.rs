//! The yada-yada stub operators, `...`, `!!!` and `???`.
//!
//! The parser spells each as a call of a reserved marker routine whose only
//! arguments are the message the source wrote (none when it wrote none, so
//! the RakuAST converter can tell `...` from `... "Stub code executed"`). A
//! routine whose body is nothing but one of these is a *stub* (`.yada`, a
//! role's required method, a forward declaration), so every place that asks
//! "is this a stub" goes through [`is_marker`].

use crate::ast::{Expr, Stmt};

/// `...`: fails with `X::StubCode` (a Failure to the caller).
pub const FAIL: &str = "__mutsu_stub_die";
/// `!!!`: dies with `X::StubCode`.
pub const DIE: &str = "__mutsu_stub_fatal";
/// `???`: warns.
pub const WARN: &str = "__mutsu_stub_warn";

/// The message a stub without one carries.
pub const DEFAULT_MESSAGE: &str = "Stub code executed";

/// Whether `name` is one of the stub markers.
// Cost: O(1).
pub fn is_marker(name: &str) -> bool {
    name == FAIL || name == DIE || name == WARN
}

/// Whether a class or module body is a stub: `{ ... }` alone. One with a
/// message (`{ ... "x" }`) or with another statement is a body that runs.
// Cost: O(m), m = markers before the first two statements.
pub fn is_stub_package_body(body: &[Stmt]) -> bool {
    is_stub_body(body)
        && body
            .iter()
            .any(|stmt| matches!(stmt, Stmt::Expr(Expr::Call { args, .. }) if args.is_empty()))
}

/// Whether a routine's body is a stub alone: `{...}`, `{!!!}` or `{???}`.
// Cost: O(m), m = markers before the first two statements.
pub fn is_stub_body(body: &[Stmt]) -> bool {
    let mut semantic = body.iter().filter(|stmt| !stmt.is_marker());
    matches!(
        (semantic.next(), semantic.next()),
        (Some(Stmt::Expr(Expr::Call { name, .. })), None) if is_marker(name.as_str())
    )
}
