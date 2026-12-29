//! The return type of a pointy block behind a statement keyword
//! (`do for @a -> $x --> Str { ... }`, `do if`, `with`, `while`).
//!
//! Such a block is compiled in line, so no closure holds its signature. The
//! type stands as an inert record at the head of the block's body; where the
//! statement gives a value, the compiler checks the block's value against it.
//! A sunk statement checks nothing.

use super::parsed::ParsedStmt;
use super::routine_trait::RoutineTrait;
use super::{Expr, Stmt};

/// The record of the return type `spec`, as it is written.
// Cost: O(1).
pub fn record(spec: String) -> Stmt {
    let record = vec![RoutineTrait::BlockReturns(spec)];
    Stmt::Ast(Box::new(ParsedStmt::RoutineTraits(record)))
}

/// Put the record of `spec` at the head of `body`, if there is one.
// Cost: O(n), n = statements of `body`.
pub fn attach(body: &mut Vec<Stmt>, spec: Option<String>) {
    if let Some(spec) = spec {
        body.insert(0, record(spec));
    }
}

// Cost: O(1).
fn spec_of(stmt: &Stmt) -> Option<&str> {
    let Stmt::Ast(node) = stmt else { return None };
    match node.as_ref() {
        ParsedStmt::RoutineTraits(record) => match record.as_slice() {
            [RoutineTrait::BlockReturns(spec)] => Some(spec),
            _ => None,
        },
        _ => None,
    }
}

/// The return type the block with these statements declares.
// Cost: O(n), n = statements of `body`.
pub fn declared(body: &[Stmt]) -> Option<&str> {
    body.iter().find_map(spec_of)
}

/// As [`declared`], for the branch of an `if` or `with`: the block of a
/// `with` stands in the `given` that sets its topic, and that of a branch
/// with declarations of its own may stand in a `do` that scopes them.
// Cost: O(n), n = statements of the branch and of that block.
pub fn of_branch(branch: &[Stmt]) -> Option<&str> {
    declared(branch).or_else(|| match branch.last()? {
        Stmt::Given {
            body,
            with_kind: Some(_),
            ..
        } => declared(body),
        Stmt::Expr(Expr::DoBlock { body, .. }) => declared(body),
        _ => None,
    })
}

/// Take the record out of `body`, for a lowering that moves the statements
/// into a block of their own.
// Cost: O(n), n = statements of `body`.
pub fn take(body: &mut Vec<Stmt>) -> Option<Stmt> {
    let at = body.iter().position(|stmt| spec_of(stmt).is_some())?;
    Some(body.remove(at))
}

/// `value` as the value of a block that returns `spec`, for a lowering that
/// hands the value over with a `take`.
// Cost: O(1) (the value is moved).
pub fn checked(spec: String, value: Expr) -> Expr {
    let body = vec![record(spec), Stmt::Expr(value)];
    Expr::DoStmt(Box::new(Stmt::SyntheticBlock(body)))
}
